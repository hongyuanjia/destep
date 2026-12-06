# Load and validate the shared AC_SYS, AHU, ROOM, fresh-air, and terminal
# records common to single-zone CAV and multizone CAV/VAV airside sources.
hvac__read_airside_base <- function(
    dest,
    system_id,
    extra_fields = list(),
    allowed_types = DEST_AC_SYS_TYPE$supported,
    schema_context = "Physical HVAC conversion",
    type_context = "Physical HVAC conversion",
    single_room = FALSE
) {
    checkmate::assert_number(
        system_id,
        finite = TRUE,
        .var.name = "DeST AC_SYS_ID"
    )
    required <- list(
        AC_SYS = c(
            "AC_SYS_ID",
            "NAME",
            "AC_SYS_TYPE",
            "WATER_TYPE",
            "FRESH_AIR_TYPE",
            "MIN_FRESH_AIR_VOLUME",
            "MAX_FRESH_AIR_VOLUME",
            extra_fields$AC_SYS
        ),
        AHU = c("AHU_ID", "OF_AC_SYS", "HEATER", extra_fields$AHU),
        ROOM = c(
            "ID",
            "VOLUME",
            "SET_AIR_FLOWNUM_MAX",
            "SET_TERMINAL_MAX",
            "OF_ROOM_GROUP",
            extra_fields$ROOM
        )
    )
    for (table in names(required)) {
        if (
            !db_has_rows(dest, table) ||
                !db_has_fields(dest, table, required[[table]])
        ) {
            stop(
                sprintf(
                    "%s requires DeST table %s with fields: %s.",
                    schema_context,
                    table,
                    paste(required[[table]], collapse = ", ")
                ),
                call. = FALSE
            )
        }
    }

    controls <- hvac__conditioned_controls(dest)
    controls <- controls[controls$OF_AC_SYS == system_id]
    if (single_room) {
        checkmate::assert_data_table(
            controls,
            nrows = 1L,
            .var.name = paste("one conditioned room for AC_SYS", system_id)
        )
    } else {
        checkmate::assert_data_table(
            controls,
            min.rows = 1L,
            .var.name = paste("conditioned rooms for AC_SYS", system_id)
        )
    }

    systems <- hvac__read_table(dest, "AC_SYS")
    systems <- systems[systems$AC_SYS_ID == system_id]
    checkmate::assert_data_table(
        systems,
        nrows = 1L,
        .var.name = paste("one physical-HVAC AC_SYS", system_id)
    )
    hvac__assert_ac_sys_type(
        systems$AC_SYS_TYPE[[1L]],
        allowed = allowed_types,
        system_id = system_id,
        context = type_context
    )
    hvac__assert_fresh_air_type(
        systems$FRESH_AIR_TYPE[[1L]],
        system_id = system_id
    )

    air_handlers <- hvac__read_table(dest, "AHU")
    air_handlers <- air_handlers[air_handlers$OF_AC_SYS == system_id]
    checkmate::assert_data_table(
        air_handlers,
        nrows = 1L,
        .var.name = paste("one physical-HVAC AHU for AC_SYS", system_id)
    )

    rooms <- hvac__read_table(dest, "ROOM")
    room_index <- collapse::fmatch(controls$ROOM_ID, rooms$ID)
    checkmate::assert_integerish(
        room_index,
        len = nrow(controls),
        lower = 1L,
        any.missing = FALSE,
        .var.name = "conditioned ROOM references"
    )
    selected_rooms <- collapse::ss(rooms, room_index)

    outdoor_minimum <- hvac__flow_m3_h_to_m3_s(
        systems$MIN_FRESH_AIR_VOLUME[[1L]]
    )
    outdoor_maximum <- hvac__flow_m3_h_to_m3_s(
        systems$MAX_FRESH_AIR_VOLUME[[1L]]
    )
    checkmate::assert_number(
        outdoor_minimum,
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "AC_SYS minimum outdoor-air flow"
    )
    checkmate::assert_number(
        outdoor_maximum,
        lower = outdoor_minimum,
        finite = TRUE,
        .var.name = "AC_SYS maximum outdoor-air flow"
    )

    terminals <- hvac__room_terminal_source(dest, controls$ROOM_ID)
    zones <- data.table::data.table(
        room_id = controls$ROOM_ID,
        zone_name = controls$ROOM_NAME,
        availability_schedule = controls$AC_SCHEDULE_NAME,
        heating_schedule = controls$HEATING_SCHEDULE_NAME,
        cooling_schedule = controls$COOLING_SCHEDULE_NAME,
        volume_m3 = selected_rooms$VOLUME
    )
    for (field in setdiff(names(terminals), "room_id")) {
        data.table::set(zones, NULL, field, terminals[[field]])
    }

    list(
        controls = controls,
        system = systems,
        ahu = air_handlers,
        rooms = selected_rooms,
        terminals = terminals,
        zones = zones,
        outdoor_minimum = outdoor_minimum,
        outdoor_maximum = outdoor_maximum
    )
}

# Read source-backed fields for one single-zone type-0 air system onto the
# canonical list(system = <1-row dt>, zones = <1-row dt>) plan shape shared
# with multizone systems.
hvac__single_zone_cav_source <- function(dest, system_id) {
    base <- hvac__read_airside_base(
        dest,
        system_id,
        allowed_types = DEST_AC_SYS_TYPE$cav,
        schema_context = "Physical HVAC conversion",
        type_context = "Single-zone physical HVAC conversion",
        single_room = TRUE
    )
    systems <- base$system
    air_handlers <- base$ahu
    rooms <- base$rooms
    zones <- base$zones
    outdoor_minimum <- base$outdoor_minimum
    outdoor_maximum <- base$outdoor_maximum

    supply_flow <- hvac__flow_m3_h_to_m3_s(
        rooms$SET_AIR_FLOWNUM_MAX[[1L]] * rooms$VOLUME[[1L]]
    )
    checkmate::assert_number(
        supply_flow,
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "ROOM maximum supply-air flow"
    )
    checkmate::assert_true(
        supply_flow >= outdoor_minimum,
        .var.name = "supply flow not lower than outdoor-air flow"
    )

    if (
        zones$terminal_has_reheat[[1L]] &&
            zones$terminal_type[[1L]] != DEST_ROOM_REHEATER_TYPE$electric
    ) {
        abort(
            "Single-zone CAV hot-water terminal reheat requires a verified terminal water-loop mapping.",
            class = "destep_unsupported_hvac_terminal_type"
        )
    }

    data.table::set(zones, NULL, "supply_flow_m3_s", supply_flow)
    data.table::set(zones, NULL, "minimum_supply_flow_m3_s", supply_flow)
    data.table::set(zones, NULL, "maximum_supply_flow_m3_s", supply_flow)
    data.table::set(zones, NULL, "outdoor_air_flow_m3_s", outdoor_minimum)
    data.table::set(
        zones,
        NULL,
        "outdoor_air_allocation_origin",
        "source_single_zone_system_total"
    )

    list(
        system = data.table::data.table(
            ac_system_id = systems$AC_SYS_ID[[1L]],
            ac_system_name = systems$NAME[[1L]],
            ac_system_type = systems$AC_SYS_TYPE[[1L]],
            source_water_type = systems$WATER_TYPE[[1L]],
            outdoor_air_control_type = systems$FRESH_AIR_TYPE[[1L]],
            economizer_type = hvac__economizer_type(
                systems$FRESH_AIR_TYPE[[1L]]
            ),
            ahu_id = air_handlers$AHU_ID[[1L]],
            source_heater_id = air_handlers$HEATER[[1L]],
            availability_schedule = zones$availability_schedule[[1L]],
            supply_flow_m3_s = supply_flow,
            minimum_supply_flow_m3_s = supply_flow,
            maximum_supply_flow_m3_s = supply_flow,
            outdoor_air_flow_m3_s = outdoor_minimum,
            outdoor_air_capacity_m3_s = outdoor_maximum,
            return_air_flow_m3_s = supply_flow - outdoor_minimum,
            return_air_capacity_m3_s = supply_flow - outdoor_minimum
        ),
        zones = zones
    )
}

# Reconcile a small terminal-flow closure gap against minimum outdoor air.
hvac__reconcile_minimum_supply_flows <- function(
    minimum_supply_flows,
    minimum_outdoor_air_flow,
    relative_tolerance = 1e-4
) {
    checkmate::assert_numeric(
        minimum_supply_flows,
        min.len = 1L,
        lower = .Machine$double.eps,
        finite = TRUE
    )
    checkmate::assert_number(
        minimum_outdoor_air_flow,
        lower = .Machine$double.eps,
        finite = TRUE
    )
    checkmate::assert_number(
        relative_tolerance,
        lower = .Machine$double.eps,
        upper = 1,
        finite = TRUE
    )

    supply_total <- sum(minimum_supply_flows)
    deficit <- minimum_outdoor_air_flow - supply_total
    if (deficit <= 0) {
        return(minimum_supply_flows)
    }

    tolerance <- max(
        1e-8,
        minimum_outdoor_air_flow * relative_tolerance
    )
    if (deficit > tolerance) {
        abort(
            sprintf(
                paste0(
                    "ROOM minimum supply-air flows sum to %.9f m3/s, ",
                    "below the AC_SYS minimum outdoor-air flow %.9f m3/s ",
                    "by more than the %.4f%% reconciliation tolerance."
                ),
                supply_total,
                minimum_outdoor_air_flow,
                relative_tolerance * 100
            ),
            class = "destep_invalid_hvac_air_balance"
        )
    }

    # Preserve each zone's source share while closing the system air balance.
    reconciled <- minimum_supply_flows *
        minimum_outdoor_air_flow /
        supply_total
    reconciled[[length(reconciled)]] <- reconciled[[length(reconciled)]] +
        minimum_outdoor_air_flow -
        sum(reconciled)
    if (deficit > 1e-8) {
        warn(
            sprintf(
                paste0(
                    "ROOM minimum supply-air flows sum to %.9f m3/s, ",
                    "slightly below the AC_SYS minimum outdoor-air flow ",
                    "%.9f m3/s. Terminal minimum flows were scaled ",
                    "proportionally to close the air balance."
                ),
                supply_total,
                minimum_outdoor_air_flow
            ),
            class = "destep_normalized_hvac_minimum_flow"
        )
    }
    reconciled
}

# Read one supported multizone airside ownership and flow graph. Central AHU
# reheat and each ROOM terminal definition are independent source inputs.
hvac__multizone_airside_source <- function(dest, system_id) {
    base <- hvac__read_airside_base(
        dest,
        system_id,
        extra_fields = list(
            AC_SYS = c("SUPPLY_T_MIN", "SUPPLY_T_MAX"),
            AHU = "REHEAT_TYPE",
            ROOM = c("SET_AIR_FLOWNUM_MIN", "MIN_FRESH_FLOW_NUM")
        ),
        allowed_types = DEST_AC_SYS_TYPE$supported,
        schema_context = "Multizone physical HVAC conversion",
        type_context = "The current multizone physical HVAC path",
        single_room = FALSE
    )
    systems <- base$system
    air_handlers <- base$ahu
    rooms <- base$rooms
    zones <- base$zones
    outdoor_minimum <- base$outdoor_minimum
    outdoor_maximum <- base$outdoor_maximum

    supply_temperature <- hvac__supply_temperature_source(dest, systems)

    data.table::set(
        zones,
        NULL,
        "minimum_air_changes_per_hour",
        rooms$SET_AIR_FLOWNUM_MIN
    )
    data.table::set(
        zones,
        NULL,
        "maximum_air_changes_per_hour",
        rooms$SET_AIR_FLOWNUM_MAX
    )
    data.table::set(
        zones,
        NULL,
        "source_minimum_outdoor_air_flow_m3_s",
        hvac__flow_m3_h_to_m3_s(rooms$MIN_FRESH_FLOW_NUM)
    )
    data.table::setorderv(zones, "room_id")
    data.table::set(
        zones,
        NULL,
        "source_minimum_supply_flow_m3_s",
        hvac__flow_m3_h_to_m3_s(
            zones$minimum_air_changes_per_hour * zones$volume_m3
        )
    )
    data.table::set(
        zones,
        NULL,
        "maximum_supply_flow_m3_s",
        hvac__flow_m3_h_to_m3_s(
            zones$maximum_air_changes_per_hour * zones$volume_m3
        )
    )
    checkmate::assert_numeric(
        zones$source_minimum_supply_flow_m3_s,
        len = nrow(zones),
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "ROOM declared minimum supply-air flows"
    )
    checkmate::assert_numeric(
        zones$maximum_supply_flow_m3_s,
        len = nrow(zones),
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "ROOM maximum supply-air flows"
    )
    checkmate::assert_true(
        all(
            zones$maximum_supply_flow_m3_s >=
                zones$source_minimum_supply_flow_m3_s
        ),
        .var.name = "ROOM maximum flows not lower than minimum flows"
    )

    # Type 0 operates each terminal at its design flow; the stored ROOM minimum
    # does not describe the constant-flow operating limit observed in AE300.
    if (systems$AC_SYS_TYPE[[1L]] == DEST_AC_SYS_TYPE$cav) {
        data.table::set(
            zones,
            NULL,
            "minimum_supply_flow_m3_s",
            zones$maximum_supply_flow_m3_s
        )
    } else {
        data.table::set(
            zones,
            NULL,
            "minimum_supply_flow_m3_s",
            zones$source_minimum_supply_flow_m3_s
        )
    }
    availability <- unique(zones$availability_schedule)
    checkmate::assert_character(
        availability,
        len = 1L,
        min.chars = 1L,
        .var.name = "one shared multizone availability schedule"
    )

    supply_maximum <- sum(zones$maximum_supply_flow_m3_s)
    if (systems$AC_SYS_TYPE[[1L]] == DEST_AC_SYS_TYPE$vav) {
        data.table::set(
            zones,
            NULL,
            "minimum_supply_flow_m3_s",
            hvac__reconcile_minimum_supply_flows(
                zones$minimum_supply_flow_m3_s,
                outdoor_minimum
            )
        )
    }
    checkmate::assert_true(
        all(
            zones$maximum_supply_flow_m3_s >= zones$minimum_supply_flow_m3_s
        ),
        .var.name = "normalized minimum flows not above maximum flows"
    )
    supply_minimum <- sum(zones$minimum_supply_flow_m3_s)
    checkmate::assert_true(
        supply_minimum >= outdoor_minimum,
        .var.name = "minimum supply flow not lower than outdoor-air flow"
    )
    checkmate::assert_true(
        supply_maximum + 1e-8 >= outdoor_maximum,
        .var.name = "maximum supply flow not lower than outdoor-air capacity"
    )

    list(
        system = data.table::data.table(
            ac_system_id = systems$AC_SYS_ID[[1L]],
            ac_system_name = systems$NAME[[1L]],
            ac_system_type = systems$AC_SYS_TYPE[[1L]],
            source_water_type = systems$WATER_TYPE[[1L]],
            outdoor_air_control_type = systems$FRESH_AIR_TYPE[[1L]],
            economizer_type = hvac__economizer_type(
                systems$FRESH_AIR_TYPE[[1L]]
            ),
            ahu_id = air_handlers$AHU_ID[[1L]],
            source_heater_id = air_handlers$HEATER[[1L]],
            source_reheat_type = air_handlers$REHEAT_TYPE[[1L]],
            availability_schedule = availability[[1L]],
            minimum_supply_flow_m3_s = supply_minimum,
            maximum_supply_flow_m3_s = supply_maximum,
            outdoor_air_flow_m3_s = outdoor_minimum,
            outdoor_air_capacity_m3_s = outdoor_maximum,
            return_air_capacity_m3_s = supply_maximum - outdoor_minimum,
            supply_temperature_schedule_id = supply_temperature$supply_temperature_schedule_id,
            supply_temperature_schedule = supply_temperature$supply_temperature_schedule,
            cooling_design_supply_temperature_c = supply_temperature$cooling_design_supply_temperature_c
        ),
        zones = zones
    )
}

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
#      water, water_phase, recovery, air_treatment).
hvac__system_sources <- function(dest, options = NULL) {
    if (!isTRUE(options$water_boundary)) {
        options <- hvac__boundary_options(dest, options)
    }
    controls <- hvac__conditioned_controls(dest)
    systems <- hvac__read_table(dest, "AC_SYS")
    system_ids <- sort(unique(controls$OF_AC_SYS))
    hvac__assert_supported_fan_networks(dest, system_ids)
    sources <- lapply(system_ids, function(system_id) {
        system <- systems[systems$AC_SYS_ID == system_id]
        checkmate::assert_data_table(
            system,
            nrows = 1L,
            .var.name = paste("one referenced AC_SYS", system_id)
        )
        room_count <- length(collapse::whichv(controls$OF_AC_SYS, system_id))
        system_type <- system$AC_SYS_TYPE[[1L]]
        hvac__assert_ac_sys_type(
            system_type,
            allowed = DEST_AC_SYS_TYPE$supported,
            system_id = system_id
        )

        # A one-room type-0 system uses the dedicated constant-volume graph,
        # normalized onto the same list(system, zones) shape as multizone paths.
        # All three paths resolve and validate options uniformly.
        if (system_type == DEST_AC_SYS_TYPE$cav && room_count == 1L) {
            path <- "single_zone_cav"
            source <- hvac__single_zone_cav_source(dest, system_id)
            bounds <- hvac__single_supply_bounds(dest, system_id)
            resolved <- hvac__resolve_system_options(
                source,
                path,
                options$overrides,
                supply_bounds = bounds
            )
        } else {
            path <- if (system_type == DEST_AC_SYS_TYPE$cav) {
                "multizone_cav"
            } else {
                "multizone_vav"
            }
            source <- hvac__multizone_airside_source(dest, system_id)
            resolved <- hvac__resolve_system_options(
                source,
                path,
                options$overrides
            )
        }
        source <- resolved$source
        effective <- resolved$options
        water <- hvac__water_boundary_source(
            dest,
            source$system$ahu_id[[1L]]
        )
        air_treatment <- hvac__air_treatment_source(dest, system_id)
        hvac__validate_air_treatment_path(air_treatment, path)

        list(
            system_id = system_id,
            path = path,
            system = source$system,
            zones = source$zones,
            options = effective,
            water = water,
            water_phase = hvac__two_pipe_phase(dest, system_id, water),
            recovery = air_treatment$heat_recovery,
            air_treatment = air_treatment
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
        checkmate::assert_set_equal(
            names(allocation),
            room_ids,
            .var.name = paste0(
                "names(hvac_options$zone_outdoor_air_flow_m3_s); ",
                "use conditioned DeST ROOM.ID values"
            )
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

# Read (id, name) pairs for one or more existing classes in a single vectorized
# pass so <= 9.0.1 ASCII normalization never calls model$object() per reference.
hvac__class_object_names <- function(model, classes) {
    present <- intersect(classes, model$class_name())
    if (length(present) == 0L) {
        return(list(id = integer(), name = character()))
    }
    ids <- unlist(
        model$object_id(class = present, simplify = FALSE),
        use.names = FALSE
    )
    names_vec <- unlist(
        model$object_name(class = present, simplify = FALSE),
        use.names = FALSE
    )
    list(id = as.integer(ids), name = as.character(names_vec))
}

# Build a lowercase old -> new name dictionary for objects renamed by <= 9.0.1
# ASCII normalization.
hvac__rename_dictionary <- function(before, after) {
    if (length(before$id) == 0L) {
        return(character())
    }
    matched <- after$name[collapse::fmatch(before$id, after$id)]
    changed <- which(
        !is.na(before$name) & !is.na(matched) & before$name != matched
    )
    if (length(changed) == 0L) {
        return(character())
    }
    stats::setNames(matched[changed], tolower(before$name[changed]))
}

# Apply a lowercase old -> new rename dictionary to a character vector.
hvac__remap_names <- function(values, dictionary) {
    if (is.null(values) || length(values) == 0L || length(dictionary) == 0L) {
        return(values)
    }
    hit <- collapse::fmatch(tolower(values), names(dictionary))
    found <- collapse::whichNA(hit, invert = TRUE)
    if (length(found) > 0L) {
        values[found] <- unname(dictionary[hit[found]])
    }
    values
}

# Normalize non-ASCII object names only when targeting EnergyPlus <= 9.0.1 and
# non-ASCII names actually exist, remapping HVAC zone and schedule descriptors
# via pure old -> new dictionaries with zero model$object() calls on > 9.0.1.
hvac__normalize_legacy_names <- function(
    model,
    sources,
    water,
    humidity_names,
    supply_rh_names
) {
    needs_ascii <- as.numeric_version(model$version()) <=
        as.numeric_version(EP_VERSIONS$legacy_base)
    if (!needs_ascii) {
        return(list(
            sources = sources,
            water = water,
            humidity_names = humidity_names,
            supply_rh_names = supply_rh_names,
            name_map = list(zone = character(), schedule = character())
        ))
    }

    all_names <- unlist(model$object_name(simplify = FALSE), use.names = FALSE)
    has_non_ascii <- any(
        !is.na(all_names) & grepl("[^\\x01-\\x7f]", all_names, perl = TRUE)
    )
    if (!has_non_ascii) {
        return(list(
            sources = sources,
            water = water,
            humidity_names = humidity_names,
            supply_rh_names = supply_rh_names,
            name_map = list(zone = character(), schedule = character())
        ))
    }

    sched_classes <- c(
        "Schedule:Compact",
        "Schedule:Constant",
        "Schedule:File",
        "Schedule:Year"
    )
    zones_before <- hvac__class_object_names(model, "Zone")
    sched_before <- hvac__class_object_names(model, sched_classes)

    conv__normalize_object_names(model)

    zones_after <- hvac__class_object_names(model, "Zone")
    sched_after <- hvac__class_object_names(model, sched_classes)
    zone_map <- hvac__rename_dictionary(zones_before, zones_after)
    sched_map <- hvac__rename_dictionary(sched_before, sched_after)

    for (index in seq_along(sources)) {
        system <- hvac__descriptor_system(sources[[index]])
        zones <- hvac__descriptor_zones(sources[[index]])
        if (length(zone_map) > 0L) {
            data.table::set(
                zones,
                NULL,
                "zone_name",
                hvac__remap_names(zones$zone_name, zone_map)
            )
        }
        if (length(sched_map) > 0L) {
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
        }
    }

    if (length(sched_map) > 0L) {
        data.table::set(
            water,
            NULL,
            "schedule_name",
            hvac__remap_names(water$schedule_name, sched_map)
        )
        humidity_names <- lapply(
            humidity_names,
            hvac__remap_names,
            dictionary = sched_map
        )
        supply_rh_names <- lapply(
            supply_rh_names,
            hvac__remap_names,
            dictionary = sched_map
        )
    }

    list(
        sources = sources,
        water = water,
        humidity_names = humidity_names,
        supply_rh_names = supply_rh_names,
        name_map = list(zone = zone_map, schedule = sched_map)
    )
}

# Convert supported DeST air systems directly into native EnergyPlus HVAC
# objects via the pure-R direct graph builder (no external ExpandObjects binary
# or HVACTemplate:* intermediates). Returns list(model, result) so structured
# HVAC metadata never leaks as an undocumented attribute on user-facing Idf
# objects.
hvac__convert <- function(dest, model, options = NULL) {
    # Source schedules control operation; missing target-only inputs receive
    # per-system defaults instead of requiring a fictitious plant selection.
    boundary <- hvac__boundary_options(dest, options)
    sources <- hvac__system_sources(dest, boundary)
    treatment <- lapply(sources, `[[`, "air_treatment")
    humidity_names <- lapply(treatment, function(item) {
        if (
            item$target_type == "None" &&
                item$dehumidification != "native_cooling_coil"
        ) {
            return(character())
        }
        c(
            item$controls$HUMIDIFYING_SCHEDULE_NAME,
            item$controls$DEHUMIDIFYING_SCHEDULE_NAME
        )
    })
    supply_rh_names <- lapply(treatment, function(item) {
        if (item$supply_humidity_control != "ems_minimum_rh") {
            return(NULL)
        }
        item$supply_rh$name
    })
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
    available_classes <- hvac_direct__assert_capabilities(model, sources)

    # Guard <= 9.0.1 ASCII normalization behind the legacy version gate so
    # modern targets (>= 9.1.0) incur zero object-capture/refresh overhead.
    # All newly emitted HVAC names are ASCII templates + normalized zone names.
    normalized <- hvac__normalize_legacy_names(
        model = model,
        sources = sources,
        water = water,
        humidity_names = humidity_names,
        supply_rh_names = supply_rh_names
    )
    sources <- normalized$sources
    water <- normalized$water

    ems_provenance <- hvac_direct__build(
        model = model,
        sources = sources,
        water = water,
        humidity_names = normalized$humidity_names,
        supply_rh_names = normalized$supply_rh_names,
        available_classes = available_classes
    )
    direct <- model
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
        }),
        fill = TRUE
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
    result <- list(
        systems = sources,
        terminals = terminals,
        water = water,
        air_treatment = lapply(sources, `[[`, "air_treatment"),
        effective_options = effective_options,
        ems_provenance = ems_provenance
    )
    hvac__warn_terminal_defaults(terminals)
    list(model = direct, result = result)
}
