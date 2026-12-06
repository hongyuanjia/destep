# Read source-backed fields for one single-zone type-0 air system onto the
# canonical list(system = <1-row dt>, zones = <1-row dt>) plan shape shared
# with multizone systems.
hvac__single_zone_cav_source <- function(dest, system_id) {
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
            "MAX_FRESH_AIR_VOLUME"
        ),
        AHU = c("AHU_ID", "OF_AC_SYS", "HEATER"),
        ROOM = c(
            "ID",
            "VOLUME",
            "SET_AIR_FLOWNUM_MAX",
            "SET_TERMINAL_MAX",
            "OF_ROOM_GROUP"
        )
    )
    for (table in names(required)) {
        if (
            !db_has_rows(dest, table) ||
                !db_has_fields(dest, table, required[[table]])
        ) {
            stop(
                sprintf(
                    "Physical HVAC conversion requires DeST table %s with fields: %s.",
                    table,
                    paste(required[[table]], collapse = ", ")
                ),
                call. = FALSE
            )
        }
    }

    controls <- hvac__conditioned_controls(dest)
    controls <- controls[controls$OF_AC_SYS == system_id]
    checkmate::assert_data_table(
        controls,
        nrows = 1L,
        .var.name = paste("one conditioned room for AC_SYS", system_id)
    )

    rooms <- data.table::setDT(DBI::dbReadTable(dest, "ROOM"))
    rooms <- rooms[rooms$ID == controls$ROOM_ID[[1L]]]
    checkmate::assert_data_table(
        rooms,
        nrows = 1L,
        .var.name = "one physical-HVAC ROOM"
    )

    systems <- data.table::setDT(DBI::dbReadTable(dest, "AC_SYS"))
    systems <- systems[systems$AC_SYS_ID == system_id]
    checkmate::assert_data_table(
        systems,
        nrows = 1L,
        .var.name = paste("one physical-HVAC AC_SYS", system_id)
    )
    hvac__assert_ac_sys_type(
        systems$AC_SYS_TYPE[[1L]],
        allowed = DEST_AC_SYS_TYPE$cav,
        system_id = system_id,
        context = "Single-zone physical HVAC conversion"
    )
    hvac__assert_fresh_air_type(
        systems$FRESH_AIR_TYPE[[1L]],
        system_id = system_id
    )

    air_handlers <- data.table::setDT(DBI::dbReadTable(dest, "AHU"))
    air_handlers <- air_handlers[air_handlers$OF_AC_SYS == system_id]
    checkmate::assert_data_table(
        air_handlers,
        nrows = 1L,
        .var.name = paste("one physical-HVAC AHU for AC_SYS", system_id)
    )

    supply_flow <- hvac__flow_m3_h_to_m3_s(
        rooms$SET_AIR_FLOWNUM_MAX[[1L]] * rooms$VOLUME[[1L]]
    )
    outdoor_minimum <- hvac__flow_m3_h_to_m3_s(
        systems$MIN_FRESH_AIR_VOLUME[[1L]]
    )
    outdoor_maximum <- hvac__flow_m3_h_to_m3_s(
        systems$MAX_FRESH_AIR_VOLUME[[1L]]
    )
    checkmate::assert_number(
        supply_flow,
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "ROOM maximum supply-air flow"
    )
    checkmate::assert_number(
        outdoor_minimum,
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "AC_SYS minimum outdoor-air flow"
    )
    checkmate::assert_number(
        outdoor_maximum,
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "AC_SYS maximum outdoor-air flow"
    )
    checkmate::assert_true(
        outdoor_maximum >= outdoor_minimum,
        .var.name = "outdoor-air capacity not lower than fixed flow"
    )
    checkmate::assert_true(
        supply_flow >= outdoor_minimum,
        .var.name = "supply flow not lower than outdoor-air flow"
    )

    terminal <- hvac__room_terminal_source(dest, controls$ROOM_ID)
    if (
        terminal$terminal_has_reheat[[1L]] &&
            terminal$terminal_type[[1L]] != DEST_ROOM_REHEATER_TYPE$electric
    ) {
        abort(
            "Single-zone CAV hot-water terminal reheat requires a verified terminal water-loop mapping.",
            class = "destep_unsupported_hvac_terminal_type"
        )
    }

    zones <- data.table::data.table(
        room_id = controls$ROOM_ID[[1L]],
        zone_name = controls$ROOM_NAME[[1L]],
        availability_schedule = controls$AC_SCHEDULE_NAME[[1L]],
        heating_schedule = controls$HEATING_SCHEDULE_NAME[[1L]],
        cooling_schedule = controls$COOLING_SCHEDULE_NAME[[1L]],
        volume_m3 = rooms$VOLUME[[1L]],
        supply_flow_m3_s = supply_flow,
        minimum_supply_flow_m3_s = supply_flow,
        maximum_supply_flow_m3_s = supply_flow,
        outdoor_air_flow_m3_s = outdoor_minimum,
        outdoor_air_allocation_origin = "source_single_zone_system_total"
    )
    for (field in setdiff(names(terminal), "room_id")) {
        data.table::set(zones, NULL, field, terminal[[field]])
    }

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
            availability_schedule = controls$AC_SCHEDULE_NAME[[1L]],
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
            "SUPPLY_T_MIN",
            "SUPPLY_T_MAX"
        ),
        AHU = c("AHU_ID", "OF_AC_SYS", "HEATER", "REHEAT_TYPE"),
        ROOM = c(
            "ID",
            "VOLUME",
            "SET_AIR_FLOWNUM_MIN",
            "SET_AIR_FLOWNUM_MAX",
            "SET_TERMINAL_MAX",
            "MIN_FRESH_FLOW_NUM",
            "OF_ROOM_GROUP"
        )
    )
    for (table in names(required)) {
        if (
            !db_has_rows(dest, table) ||
                !db_has_fields(dest, table, required[[table]])
        ) {
            stop(
                sprintf(
                    "Multizone physical HVAC conversion requires DeST table %s with fields: %s.",
                    table,
                    paste(required[[table]], collapse = ", ")
                ),
                call. = FALSE
            )
        }
    }

    controls <- hvac__conditioned_controls(dest)
    controls <- controls[controls$OF_AC_SYS == system_id]
    checkmate::assert_data_table(
        controls,
        min.rows = 1L,
        .var.name = paste("conditioned rooms for AC_SYS", system_id)
    )

    systems <- data.table::setDT(DBI::dbReadTable(dest, "AC_SYS"))
    systems <- systems[systems$AC_SYS_ID == system_id]
    checkmate::assert_data_table(
        systems,
        nrows = 1L,
        .var.name = "one multizone physical-HVAC AC_SYS"
    )
    hvac__assert_ac_sys_type(
        systems$AC_SYS_TYPE[[1L]],
        allowed = DEST_AC_SYS_TYPE$supported,
        system_id = system_id,
        context = "The current multizone physical HVAC path"
    )
    hvac__assert_fresh_air_type(
        systems$FRESH_AIR_TYPE[[1L]],
        system_id = system_id
    )

    supply_temperature <- hvac__supply_temperature_source(dest, systems)

    air_handlers <- data.table::setDT(DBI::dbReadTable(dest, "AHU"))
    air_handlers <- air_handlers[air_handlers$OF_AC_SYS == system_id]
    checkmate::assert_data_table(
        air_handlers,
        nrows = 1L,
        .var.name = "one multizone physical-HVAC AHU"
    )

    rooms <- data.table::setDT(DBI::dbReadTable(dest, "ROOM"))
    room_index <- collapse::fmatch(controls$ROOM_ID, rooms$ID)
    checkmate::assert_integerish(
        room_index,
        len = nrow(controls),
        lower = 1L,
        any.missing = FALSE,
        .var.name = "conditioned ROOM references"
    )
    zones <- data.table::data.table(
        room_id = controls$ROOM_ID,
        zone_name = controls$ROOM_NAME,
        availability_schedule = controls$AC_SCHEDULE_NAME,
        heating_schedule = controls$HEATING_SCHEDULE_NAME,
        cooling_schedule = controls$COOLING_SCHEDULE_NAME,
        volume_m3 = rooms$VOLUME[room_index],
        minimum_air_changes_per_hour = rooms$SET_AIR_FLOWNUM_MIN[room_index],
        maximum_air_changes_per_hour = rooms$SET_AIR_FLOWNUM_MAX[room_index],
        source_minimum_outdoor_air_flow_m3_s = hvac__flow_m3_h_to_m3_s(
            rooms$MIN_FRESH_FLOW_NUM[room_index]
        )
    )
    terminals <- hvac__room_terminal_source(dest, zones$room_id)
    for (field in setdiff(names(terminals), "room_id")) {
        data.table::set(zones, NULL, field, terminals[[field]])
    }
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

    outdoor_minimum <- hvac__flow_m3_h_to_m3_s(
        systems$MIN_FRESH_AIR_VOLUME[[1L]]
    )
    outdoor_maximum <- hvac__flow_m3_h_to_m3_s(
        systems$MAX_FRESH_AIR_VOLUME[[1L]]
    )
    supply_maximum <- sum(zones$maximum_supply_flow_m3_s)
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
    systems <- data.table::setDT(DBI::dbReadTable(dest, "AC_SYS"))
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
        if (system_type == DEST_AC_SYS_TYPE$cav && room_count == 1L) {
            path <- "single_zone_cav"
            source <- hvac__single_zone_cav_source(dest, system_id)
            effective <- hvac__boundary_system_options(
                source,
                path,
                options$overrides
            )
            bounds <- hvac__single_supply_bounds(dest, system_id)
            effective$cooling_coil_design_setpoint_c <- bounds[[1L]]
            effective$heating_coil_design_setpoint_c <- bounds[[2L]]
        } else {
            path <- if (system_type == DEST_AC_SYS_TYPE$cav) {
                "multizone_cav"
            } else {
                "multizone_vav"
            }
            source <- hvac__multizone_airside_source(dest, system_id)
            effective <- hvac__boundary_system_options(
                source,
                path,
                options$overrides
            )
            source <- hvac__validate_terminal_options(effective, source)
        }
        hvac__assert_heater_source(
            source$system$source_heater_id[[1L]],
            system_id
        )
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

# Capture referenced schedule object identifiers before 9.0.1 ASCII name
# normalization so direct HVAC assembly always binds post-normalization names.
hvac__capture_source_schedule_ids <- function(model, sources) {
    lookup_ids <- function(names_vec) {
        if (length(names_vec) == 0L) {
            return(integer())
        }
        vapply(
            names_vec,
            function(name) model$object(name)$id(),
            integer(1L),
            USE.NAMES = FALSE
        )
    }
    lapply(sources, function(descriptor) {
        system <- hvac__descriptor_system(descriptor)
        zones <- hvac__descriptor_zones(descriptor)
        list(
            system_availability = lookup_ids(system$availability_schedule),
            system_supply_temp = if (
                "supply_temperature_schedule" %in% names(system)
            ) {
                lookup_ids(system$supply_temperature_schedule)
            } else {
                integer()
            },
            zone_availability = lookup_ids(zones$availability_schedule),
            zone_heating = lookup_ids(zones$heating_schedule),
            zone_cooling = lookup_ids(zones$cooling_schedule)
        )
    })
}

# Refresh normalized schedule names on canonical HVAC system descriptors after
# model-wide ASCII name normalization.
hvac__refresh_source_schedules <- function(model, sources, schedule_ids) {
    lookup_names <- function(ids) {
        if (length(ids) == 0L) {
            return(character())
        }
        vapply(
            ids,
            function(id) model$object(id)$name(),
            character(1L),
            USE.NAMES = FALSE
        )
    }
    for (index in seq_along(sources)) {
        ids <- schedule_ids[[index]]
        system <- hvac__descriptor_system(sources[[index]])
        zones <- hvac__descriptor_zones(sources[[index]])
        data.table::set(
            system,
            NULL,
            "availability_schedule",
            lookup_names(ids$system_availability)
        )
        if (length(ids$system_supply_temp)) {
            data.table::set(
                system,
                NULL,
                "supply_temperature_schedule",
                lookup_names(ids$system_supply_temp)
            )
        }
        data.table::set(
            zones,
            NULL,
            "availability_schedule",
            lookup_names(ids$zone_availability)
        )
        data.table::set(
            zones,
            NULL,
            "heating_schedule",
            lookup_names(ids$zone_heating)
        )
        data.table::set(
            zones,
            NULL,
            "cooling_schedule",
            lookup_names(ids$zone_cooling)
        )
    }
    sources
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
    humidity_ids <- lapply(treatment, function(item) {
        if (
            item$target_type == "None" &&
                item$dehumidification != "native_cooling_coil"
        ) {
            return(NULL)
        }
        names <- c(
            item$controls$HUMIDIFYING_SCHEDULE_NAME,
            item$controls$DEHUMIDIFYING_SCHEDULE_NAME
        )
        vapply(names, function(name) model$object(name)$id(), integer(1L))
    })
    supply_rh_ids <- lapply(treatment, function(item) {
        if (item$supply_humidity_control != "ems_minimum_rh") {
            return(NULL)
        }
        model$object(item$supply_rh$name)$id()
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
    water <- water[!duplicated(water$role)]
    water_ids <- vapply(
        water$schedule_name,
        function(name) model$object(name)$id(),
        integer(1L)
    )
    hvac_direct__assert_capabilities(model, sources)
    schedule_ids <- hvac__capture_source_schedule_ids(model, sources)
    zones_before <- hvac__zone_lookup(model)
    zone_ids <- lapply(sources, function(descriptor) {
        hvac__zone_object_ids(
            model,
            hvac__descriptor_zone_names(descriptor),
            zones = zones_before
        )
    })

    # Normalize the base model once (for <= 9.0.1 ASCII compliance) and refresh
    # all captured schedule and zone object names before assembling direct HVAC.
    conv__normalize_object_names(model)
    humidity_names <- lapply(humidity_ids, function(ids) {
        vapply(ids, function(id) model$object(id)$name(), character(1L))
    })
    supply_rh_names <- lapply(supply_rh_ids, function(id) {
        if (is.null(id)) {
            return(NULL)
        }
        model$object(id)$name()
    })
    zones_after <- hvac__zone_lookup(model)
    for (index in seq_along(sources)) {
        sources[[index]] <- hvac__refresh_system_zone_names(
            model,
            sources[[index]],
            zone_ids[[index]],
            zones = zones_after
        )
    }
    sources <- hvac__refresh_source_schedules(model, sources, schedule_ids)
    data.table::set(
        water,
        NULL,
        "schedule_name",
        vapply(
            water_ids,
            function(id) model$object(id)$name(),
            character(1L)
        )
    )
    ems_provenance <- hvac_direct__build(
        model = model,
        sources = sources,
        water = water,
        humidity_names = humidity_names,
        supply_rh_names = supply_rh_names
    )
    direct <- model

    conv__normalize_object_names(direct)
    checkmate::assert_true(
        direct$is_valid(),
        .var.name = "direct physical HVAC EnergyPlus model"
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
