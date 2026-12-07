# Enforce path-specific air-treatment capability limits before direct assembly.
hvac__validate_air_treatment_path <- function(treatment, path) {
    if (
        treatment$target_type != "None" &&
            nrow(treatment$controls) > 1L &&
            !path %in% c("multizone_cav", "multizone_vav")
    ) {
        abort(
            "Shared electric humidification requires a mapped multizone CAV or VAV system.",
            class = "destep_unsupported_hvac_humidity_control"
        )
    }
    if (
        treatment$supply_humidity_control == "ems_minimum_rh" &&
            path != "single_zone_cav"
    ) {
        abort(
            "Supply-RH lower control is currently mapped only for single-zone CAV electric humidification.",
            class = "destep_unsupported_hvac_humidity_control"
        )
    }
    if (
        treatment$dehumidification == "native_cooling_coil" &&
            !path %in% c("single_zone_cav", "multizone_cav")
    ) {
        abort(
            "VAV cooling-coil dehumidification is not yet supported; the native humidity override has unresolved convergence failures.",
            class = "destep_unsupported_hvac_dehumidification"
        )
    }
    if (
        treatment$heat_recovery$type != "None" &&
            path != "single_zone_cav"
    ) {
        abort(
            "Multizone heat recovery requires a mapped common exhaust stream, which is not yet supported.",
            class = "destep_unsupported_hvac_heat_recovery"
        )
    }
    invisible(treatment)
}

# Build one canonical conversion descriptor for every referenced DeST AC_SYS:
# list(system_id, path, system = <1-row dt>, zones = <n-row dt>, options,
#      water, water_phase, recovery, air_treatment, humidity_schedule_names,
#      supply_rh_schedule_name).
hvac__system_sources <- function(dest, options = NULL) {
    if (!isTRUE(options$water_boundary)) {
        options <- hvac__boundary_options(dest, options)
    }
    airside_plans <- hvac__plan_airside_systems(dest)
    sources <- lapply(airside_plans, function(plan) {
        system_id <- plan$system_id
        path <- plan$path
        source <- list(system = plan$system, zones = plan$zones)
        supply_bounds <- if (path == "single_zone_cav") {
            c(
                source$system$cooling_design_supply_temperature_c[[1L]],
                source$system$heating_design_supply_temperature_c[[1L]]
            )
        } else {
            NULL
        }
        resolved <- hvac__resolve_system_options(
            source,
            path,
            options$overrides,
            supply_bounds = supply_bounds
        )
        source <- resolved$source
        effective <- resolved$options
        water <- hvac__water_boundary_source(
            dest,
            source$system$ahu_id[[1L]]
        )
        air_treatment <- hvac__air_treatment_source(dest, system_id)
        hvac__validate_air_treatment_path(air_treatment, path)
        humidity_schedule_names <- if (
            air_treatment$target_type == "None" &&
                air_treatment$dehumidification != "native_cooling_coil"
        ) {
            character()
        } else {
            c(
                air_treatment$controls$HUMIDIFYING_SCHEDULE_NAME,
                air_treatment$controls$DEHUMIDIFYING_SCHEDULE_NAME
            )
        }
        supply_rh_schedule_name <- if (
            air_treatment$supply_humidity_control == "ems_minimum_rh"
        ) {
            air_treatment$supply_rh$name
        } else {
            NULL
        }

        list(
            system_id = system_id,
            path = path,
            system = source$system,
            zones = source$zones,
            options = effective,
            water = water,
            water_phase = hvac__two_pipe_phase(dest, system_id, water),
            recovery = air_treatment$heat_recovery,
            air_treatment = air_treatment,
            humidity_schedule_names = humidity_schedule_names,
            supply_rh_schedule_name = supply_rh_schedule_name
        )
    })

    # Reject unused or misspelled room allocations after all systems are known.
    terminal_sources <- sources[vapply(
        sources,
        function(descriptor) descriptor$path != "single_zone_cav",
        logical(1L)
    )]
    allocation <- options$overrides$zone_outdoor_air_flow_m3_s
    if (!length(terminal_sources) && !is.null(allocation)) {
        abort(
            "Outdoor-air allocation overrides require a multizone HVAC path.",
            class = "destep_unused_hvac_equipment_options"
        )
    }
    if (length(terminal_sources) > 0L && !is.null(allocation)) {
        room_ids <- unlist(
            lapply(
                terminal_sources,
                function(descriptor) {
                    as.character(hvac__descriptor_zones(descriptor)$room_id)
                }
            ),
            use.names = FALSE
        )
        assert_option(
            checkmate::check_set_equal(names(allocation), room_ids),
            paste0(
                "names(hvac_options$zone_outdoor_air_flow_m3_s); ",
                "use conditioned DeST ROOM.ID values"
            )
        )
    }

    # Reject VAV-only return-fan power coefficient overrides when no converted
    # system uses a variable-volume return fan.
    vav_sources <- sources[vapply(
        sources,
        function(descriptor) descriptor$path == "multizone_vav",
        logical(1L)
    )]
    supplied_vav_keys <- intersect(
        names(options$overrides),
        hvac__option_spec()$vav_only_fields
    )
    if (!length(vav_sources) && length(supplied_vav_keys) > 0L) {
        abort(
            paste(
                "Return-fan power coefficient overrides require a multizone VAV HVAC path:",
                paste(supplied_vav_keys, collapse = ", ")
            ),
            class = "destep_unused_hvac_equipment_options"
        )
    }

    # Keep stable expansion order; both paths now use equivalent water stages
    # and prescribed water boundaries rather than a user-selected heating plant.
    priority <- vapply(
        sources,
        function(descriptor) descriptor$path != "single_zone_cav",
        logical(1L)
    )
    ids <- vapply(
        sources,
        function(descriptor) descriptor$system_id,
        numeric(1L)
    )
    sources[order(priority, ids)]
}

# Apply a lowercase old -> new rename dictionary to a character vector. Trim
# surrounding whitespace before lookup because eplusr trims committed IDF object
# names while DeST NAME fields can carry leading/trailing spaces.
hvac__remap_names <- function(values, dictionary) {
    if (is.null(values) || length(values) == 0L || length(dictionary) == 0L) {
        return(values)
    }
    hit <- collapse::fmatch(tolower(trimws(values)), names(dictionary))
    found <- collapse::whichNA(hit, invert = TRUE)
    if (length(found) > 0L) {
        values[found] <- unname(dictionary[hit[found]])
    }
    values
}

# Normalize non-ASCII object names only when targeting EnergyPlus <= 9.0.1 by
# directly consuming the structured (class_name, object_id, old_name, new_name)
# table returned by conv__normalize_object_names(). Targets > 9.0.1 return an
# empty map immediately with zero object-snapshot overhead.
hvac__normalize_legacy_names <- function(model, sources, water) {
    renamed <- conv__normalize_object_names(model)
    if (nrow(renamed) == 0L) {
        return(list(
            sources = sources,
            water = water,
            name_map = list(zone = character(), schedule = character())
        ))
    }

    sched_classes <- c(
        "Schedule:Compact",
        "Schedule:Constant",
        "Schedule:File",
        "Schedule:Year"
    )
    zone_rows <- collapse::whichv(renamed$class_name, "Zone")
    sched_rows <- collapse::whichNA(
        collapse::fmatch(renamed$class_name, sched_classes),
        invert = TRUE
    )
    zone_map <- if (length(zone_rows) > 0L) {
        stats::setNames(
            renamed$new_name[zone_rows],
            tolower(renamed$old_name[zone_rows])
        )
    } else {
        character()
    }
    sched_map <- if (length(sched_rows) > 0L) {
        stats::setNames(
            renamed$new_name[sched_rows],
            tolower(renamed$old_name[sched_rows])
        )
    } else {
        character()
    }

    has_zone_map <- length(zone_map) > 0L
    has_sched_map <- length(sched_map) > 0L
    if (has_zone_map || has_sched_map) {
        for (index in seq_along(sources)) {
            descriptor <- sources[[index]]
            system <- hvac__descriptor_system(descriptor)
            zones <- hvac__descriptor_zones(descriptor)
            if (has_zone_map) {
                data.table::set(
                    zones,
                    NULL,
                    "zone_name",
                    hvac__remap_names(zones$zone_name, zone_map)
                )
            }
            if (has_sched_map) {
                data.table::set(
                    system,
                    NULL,
                    "availability_schedule",
                    hvac__remap_names(system$availability_schedule, sched_map)
                )
                if ("supply_temperature_schedule" %in% names(system)) {
                    data.table::set(
                        system,
                        NULL,
                        "supply_temperature_schedule",
                        hvac__remap_names(
                            system$supply_temperature_schedule,
                            sched_map
                        )
                    )
                }
                data.table::set(
                    zones,
                    NULL,
                    "availability_schedule",
                    hvac__remap_names(zones$availability_schedule, sched_map)
                )
                data.table::set(
                    zones,
                    NULL,
                    "heating_schedule",
                    hvac__remap_names(zones$heating_schedule, sched_map)
                )
                data.table::set(
                    zones,
                    NULL,
                    "cooling_schedule",
                    hvac__remap_names(zones$cooling_schedule, sched_map)
                )
                if (length(descriptor$humidity_schedule_names) > 0L) {
                    sources[[
                        index
                    ]]$humidity_schedule_names <- hvac__remap_names(
                        descriptor$humidity_schedule_names,
                        sched_map
                    )
                }
                if (!is.null(descriptor$supply_rh_schedule_name)) {
                    sources[[
                        index
                    ]]$supply_rh_schedule_name <- hvac__remap_names(
                        descriptor$supply_rh_schedule_name,
                        sched_map
                    )
                }
            }
        }
    }

    if (has_sched_map) {
        data.table::set(
            water,
            NULL,
            "schedule_name",
            hvac__remap_names(water$schedule_name, sched_map)
        )
    }

    list(
        sources = sources,
        water = water,
        name_map = list(zone = zone_map, schedule = sched_map)
    )
}

# Collect the exact SCHEDULE_YEAR IDs referenced by converted physical HVAC
# systems: active AHU water schedules, active EMS supply minimum-RH schedules
# (omitting inactive AC_SYS_MINF_SCH and unmapped AC_SYS_MAXF_SCH), multizone
# supply-temperature schedules, and active room availability, temperature, and
# humidity schedules. Separately returns `rh_schedule_ids` for ZoneControl:Humidistat
# so schedule__convert() scales only true room-RH consumers to 0-100 percent.
hvac__referenced_schedule_ids <- function(sources, water) {
    n_sys <- length(sources)
    parts <- vector("list", n_sys + 1L)
    rh_parts <- vector("list", n_sys)
    parts[[1L]] <- if (!is.null(water) && "schedule_id" %in% names(water)) {
        as.integer(water$schedule_id)
    } else {
        integer()
    }
    for (i in seq_len(n_sys)) {
        descriptor <- sources[[i]]
        system <- hvac__descriptor_system(descriptor)
        treatment <- descriptor$air_treatment
        controls <- treatment$controls
        has_humidity <- !identical(treatment$target_type, "None") ||
            identical(treatment$dehumidification, "native_cooling_coil")
        room_rh_ids <- if (has_humidity && !is.null(controls)) {
            c(controls$SET_RH_MIN_SCHEDULE, controls$SET_RH_MAX_SCHEDULE)
        } else {
            integer()
        }
        supply_rh_id <- if (
            identical(treatment$supply_humidity_control, "ems_minimum_rh")
        ) {
            treatment$supply_minimum_rh_schedule_id
        } else {
            integer()
        }
        sys_ids <- c(
            if ("supply_temperature_schedule_id" %in% names(system)) {
                system$supply_temperature_schedule_id
            },
            supply_rh_id,
            if (!is.null(controls)) {
                c(
                    controls$AC_SCHEDULE_ID,
                    controls$SET_T_MIN_SCHEDULE,
                    controls$SET_T_MAX_SCHEDULE
                )
            },
            room_rh_ids
        )
        parts[[i + 1L]] <- as.integer(sys_ids)
        rh_parts[[i]] <- as.integer(room_rh_ids)
    }
    list(
        schedule_ids = schedule_store__clean_ids(unlist(
            parts,
            recursive = FALSE,
            use.names = FALSE
        )),
        rh_schedule_ids = schedule_store__clean_ids(unlist(
            rh_parts,
            recursive = FALSE,
            use.names = FALSE
        ))
    )
}

# Resolve and validate physical HVAC system descriptors, shared water-loop
# boundaries, and the exact union of referenced SCHEDULE_YEAR IDs independently
# of any committed target IDF. Used by to_idf() on legacy <= 9.0.1 targets to
# drive demand-driven schedule compilation before base-model commit and reused
# by hvac__convert() without repeating source queries.
hvac__prepare_sources <- function(dest, options = NULL) {
    # Source schedules control operation; missing target-only inputs receive
    # per-system defaults instead of requiring a fictitious plant selection.
    boundary <- hvac__boundary_options(dest, options)
    sources <- hvac__system_sources(dest, boundary)
    water <- data.table::rbindlist(lapply(sources, `[[`, "water"))
    # Shared loops are valid only for identical operational boundaries.
    # Do not attach different AHU water schedules to one shared loop.
    if (
        any(
            collapse::fndistinct(
                water$schedule_id,
                water$role,
                na.rm = FALSE,
                use.g.names = FALSE
            ) !=
                1L
        )
    ) {
        abort(
            "Different AHU water schedules require independent water-loop ownership, which is not yet mapped.",
            class = "destep_unsupported_hvac_water_loop_mapping"
        )
    }
    water <- water[!collapse::fduplicated(water$role)]
    referenced <- hvac__referenced_schedule_ids(sources, water)
    list(
        boundary = boundary,
        sources = sources,
        water = water,
        schedule_ids = referenced$schedule_ids,
        rh_schedule_ids = referenced$rh_schedule_ids
    )
}

# Build the complete physical HVAC conversion output via the pure-R direct graph
# builder (no external ExpandObjects binary or HVACTemplate:* intermediates) as
# a unified conv__result() bundle (compiled objects when compile = TRUE, or
# unified deferred records when compile = FALSE, plus facts including
# schedule_ids and ems_provenance and audit metadata) with zero in-place
# mutations on `model` on modern targets (> 9.0.1).
hvac__convert <- function(
    dest,
    model,
    options = NULL,
    prepared = NULL,
    include_simulation_control = TRUE,
    compile = TRUE
) {
    checkmate::assert_flag(include_simulation_control)
    checkmate::assert_flag(compile)
    if (is.null(prepared)) {
        prepared <- hvac__prepare_sources(dest, options)
    }
    boundary <- prepared$boundary
    sources <- prepared$sources
    water <- prepared$water
    schedule_ids <- prepared$schedule_ids
    rh_schedule_ids <- prepared$rh_schedule_ids
    target_profile <- hvac_direct__target_profile(model, sources)

    # Guard <= 9.0.1 ASCII normalization behind the legacy version gate so
    # modern targets (>= 9.1.0) incur zero object-capture/refresh overhead.
    # All newly emitted HVAC names are ASCII templates + normalized zone names.
    normalized <- hvac__normalize_legacy_names(
        model = model,
        sources = sources,
        water = water
    )
    sources <- normalized$sources
    water <- normalized$water

    built <- hvac_direct__build(
        model = model,
        sources = sources,
        water = water,
        target_profile = target_profile,
        include_simulation_control = include_simulation_control,
        compile = compile
    )
    terminals <- data.table::rbindlist(
        lapply(sources, function(descriptor) {
            selected <- data.table::copy(hvac__descriptor_zones(descriptor))
            data.table::set(
                selected,
                NULL,
                "ac_system_id",
                rep(descriptor$system_id, nrow(selected))
            )
            selected
        })
    )
    effective_options <- lapply(sources, function(item) {
        origins <- stats::setNames(
            rep("target_representation_default", length(item$options)),
            names(item$options)
        )
        origins[intersect(
            names(boundary$overrides),
            names(origins)
        )] <- "user_override"
        origins[c(
            "chilled_water_design_setpoint_c",
            "hot_water_design_setpoint_c"
        )] <- "converter_sizing_assumption"
        origins[c(
            "heating_coil_type",
            "cooling_coil_type"
        )] <- "source_water_coil_equivalent_stages"
        origins["preheat_coil_type"] <- "no_verified_source_preheat"
        if (item$path == "single_zone_cav") {
            origins[c(
                "cooling_coil_design_setpoint_c",
                "heating_coil_design_setpoint_c"
            )] <- "source_constant_supply_air_bounds"
        }
        list(
            system_id = item$system_id,
            options = item$options,
            origins = origins,
            water = item$water
        )
    })
    air_treatment <- lapply(sources, `[[`, "air_treatment")
    ems_provenance <- built$facts$ems_provenance
    hvac__warn_terminal_defaults(terminals)

    conv__result(
        objects = built$objects,
        records = built$records,
        facts = list(
            systems = sources,
            terminals = terminals,
            water = water,
            schedule_ids = schedule_ids,
            rh_schedule_ids = rh_schedule_ids,
            ems_provenance = ems_provenance
        ),
        audit = list(
            systems = sources,
            terminals = terminals,
            water = water,
            air_treatment = air_treatment,
            effective_options = effective_options,
            ems_provenance = ems_provenance
        )
    )
}
