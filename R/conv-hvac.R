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

# Add the temporary HVAC templates used to produce a complete direct graph.
hvac__add_single_zone_cav_template <- function(
    model,
    source,
    options,
    include_common = TRUE
) {
    checkmate::assert_class(model, "Idf")
    system <- hvac__descriptor_system(source)
    zone <- hvac__descriptor_zones(source)
    checkmate::assert_data_table(zone, nrows = 1L)
    checkmate::assert_flag(include_common)
    hvac__validate_options(options)

    # Keep generated system names ASCII and stable across DeST language packs.
    system_name <- hvac__system_name(system$ac_system_id[[1L]])
    zone_name <- zone$zone_name[[1L]]
    thermostat_name <- paste0(zone_name, " DeST HVAC Thermostat")
    availability <- system$availability_schedule[[1L]]
    maximum_outdoor_air_flow <- hvac__maximum_outdoor_air_flow(system)

    model$add(
        `HVACTemplate:System:ConstantVolume` = list(
            name = system_name,
            system_availability_schedule_name = availability,
            supply_fan_maximum_flow_rate = system$supply_flow_m3_s[[1L]],
            supply_fan_total_efficiency = options$supply_fan_total_efficiency,
            supply_fan_delta_pressure = options$supply_fan_delta_pressure_pa,
            supply_fan_motor_efficiency = options$supply_fan_motor_efficiency,
            supply_fan_motor_in_air_stream_fraction = options$supply_fan_motor_in_air_fraction,
            cooling_coil_type = "ChilledWater",
            cooling_coil_setpoint_control_type = "ControlZone",
            cooling_coil_control_zone_name = zone_name,
            cooling_coil_design_setpoint_temperature = options$cooling_coil_design_setpoint_c,
            heating_coil_type = options$heating_coil_type,
            heating_coil_availability_schedule_name = availability,
            heating_coil_setpoint_control_type = "ControlZone",
            heating_coil_control_zone_name = zone_name,
            heating_coil_design_setpoint = options$heating_coil_design_setpoint_c,
            preheat_coil_type = "None",
            maximum_outdoor_air_flow_rate = maximum_outdoor_air_flow,
            minimum_outdoor_air_flow_rate = system$outdoor_air_flow_m3_s[[1L]],
            economizer_type = system$economizer_type[[1L]],
            supply_fan_placement = "DrawThrough",
            heat_recovery_type = "None",
            dehumidification_control_type = "None",
            humidifier_type = "None",
            return_fan = "Yes",
            return_fan_total_efficiency = options$return_fan_total_efficiency,
            return_fan_delta_pressure = options$return_fan_delta_pressure_pa,
            return_fan_motor_efficiency = options$return_fan_motor_efficiency,
            return_fan_motor_in_air_stream_fraction = options$return_fan_motor_in_air_fraction
        ),
        `HVACTemplate:Thermostat` = list(
            name = thermostat_name,
            heating_setpoint_schedule_name = zone$heating_schedule[[1L]],
            cooling_setpoint_schedule_name = zone$cooling_schedule[[1L]]
        ),
        `HVACTemplate:Zone:ConstantVolume` = list(
            zone_name = zone_name,
            template_constant_volume_system_name = system_name,
            template_thermostat_name = thermostat_name,
            supply_air_maximum_flow_rate = zone$maximum_supply_flow_m3_s[[1L]],
            outdoor_air_method = "Flow/Zone",
            outdoor_air_flow_rate_per_zone = zone$outdoor_air_flow_m3_s[[1L]],
            reheat_coil_type = "None",
            baseboard_heating_type = "None"
        )
    )

    # Add shared sizing and plant templates only once across all air systems.
    if (include_common) {
        hvac__add_common_template_objects(model)
        hvac__add_boundary_plants(model, options)
    }
    invisible(model)
}

# Add temporary VAV templates with the source-selected terminal reheat state.
# Type-0 operation is imposed on the expanded direct objects below.
hvac__add_multizone_airside_template <- function(
    model,
    source,
    options,
    include_common = TRUE
) {
    checkmate::assert_class(model, "Idf")
    checkmate::assert_flag(include_common)
    source <- hvac__validate_terminal_options(options, source)
    system <- source$system
    zones <- source$zones
    system_name <- hvac__system_name(system$ac_system_id[[1L]])
    availability <- system$availability_schedule[[1L]]

    model$add(
        `HVACTemplate:System:VAV` = list(
            name = system_name,
            system_availability_schedule_name = availability,
            supply_fan_maximum_flow_rate = system$maximum_supply_flow_m3_s[[
                1L
            ]],
            supply_fan_minimum_flow_rate = system$minimum_supply_flow_m3_s[[
                1L
            ]],
            supply_fan_total_efficiency = options$supply_fan_total_efficiency,
            supply_fan_delta_pressure = options$supply_fan_delta_pressure_pa,
            supply_fan_motor_efficiency = options$supply_fan_motor_efficiency,
            supply_fan_motor_in_air_stream_fraction = options$supply_fan_motor_in_air_fraction,
            cooling_coil_type = options$cooling_coil_type,
            cooling_coil_setpoint_schedule_name = system$supply_temperature_schedule[[
                1L
            ]],
            cooling_coil_design_setpoint = system$cooling_design_supply_temperature_c[[
                1L
            ]],
            heating_coil_type = "HotWater",
            heating_coil_availability_schedule_name = availability,
            heating_coil_setpoint_schedule_name = system$supply_temperature_schedule[[
                1L
            ]],
            preheat_coil_type = "None",
            maximum_outdoor_air_flow_rate = hvac__maximum_outdoor_air_flow(
                system
            ),
            minimum_outdoor_air_flow_rate = system$outdoor_air_flow_m3_s[[1L]],
            minimum_outdoor_air_control_type = "FixedMinimum",
            economizer_type = system$economizer_type[[1L]],
            economizer_lockout = "NoLockout",
            supply_fan_placement = "DrawThrough",
            supply_fan_part_load_power_coefficients = "InletVaneDampers",
            heat_recovery_type = "None",
            cooling_coil_setpoint_reset_type = "None",
            heating_coil_setpoint_reset_type = "None",
            dehumidification_control_type = "None",
            humidifier_type = "None",
            return_fan = "Yes",
            return_fan_total_efficiency = options$return_fan_total_efficiency,
            return_fan_delta_pressure = options$return_fan_delta_pressure_pa,
            return_fan_motor_efficiency = options$return_fan_motor_efficiency,
            return_fan_motor_in_air_stream_fraction = options$return_fan_motor_in_air_fraction
        )
    )

    # Batch thermostat and VAV zone template additions once per system instead
    # of validating and mutating the IDF twice per zone. Add all thermostats
    # first so every template_thermostat_name reference resolves immediately.
    n_zones <- nrow(zones)
    if (n_zones > 0L) {
        thermostat_names <- paste0(
            "DeST ROOM ",
            zones$room_id,
            " HVAC Thermostat"
        )
        reheat_types <- data.table::fifelse(
            zones$terminal_has_reheat,
            "Electric",
            "None"
        )
        cooling_design_t <- system$cooling_design_supply_temperature_c[[1L]]
        thermostats <- lapply(seq_len(n_zones), function(index) {
            list(
                name = thermostat_names[[index]],
                heating_setpoint_schedule_name = zones$heating_schedule[[
                    index
                ]],
                cooling_setpoint_schedule_name = zones$cooling_schedule[[index]]
            )
        })
        do.call(
            model$add,
            stats::setNames(
                thermostats,
                rep("HVACTemplate:Thermostat", n_zones)
            )
        )
        vav_zones <- lapply(seq_len(n_zones), function(index) {
            list(
                zone_name = zones$zone_name[[index]],
                template_vav_system_name = system_name,
                template_thermostat_name = thermostat_names[[index]],
                supply_air_maximum_flow_rate = zones$maximum_supply_flow_m3_s[[
                    index
                ]],
                zone_minimum_air_flow_input_method = "FixedFlowRate",
                fixed_minimum_air_flow_rate = zones$minimum_supply_flow_m3_s[[
                    index
                ]],
                outdoor_air_method = "Flow/Zone",
                outdoor_air_flow_rate_per_zone = zones$outdoor_air_flow_m3_s[[
                    index
                ]],
                reheat_coil_type = reheat_types[[index]],
                reheat_coil_availability_schedule_name = availability,
                damper_heating_action = "Reverse",
                baseboard_heating_type = "None",
                zone_cooling_design_supply_air_temperature_input_method = "SupplyAirTemperature",
                zone_cooling_design_supply_air_temperature = cooling_design_t
            )
        })
        do.call(
            model$add,
            stats::setNames(vav_zones, rep("HVACTemplate:Zone:VAV", n_zones))
        )
    }

    # Add shared sizing and chilled-water templates only once across systems.
    if (include_common) {
        hvac__add_common_template_objects(model)
        hvac__add_boundary_plants(model, options)
    }
    invisible(model)
}

# Refine the expanded graph to preserve the verified single-zone flow balance.
hvac__refine_single_zone_cav <- function(model, source, options) {
    system <- hvac__descriptor_system(source)
    zone <- hvac__descriptor_zones(source)
    checkmate::assert_data_table(zone, nrows = 1L)
    system_name <- hvac__system_name(system$ac_system_id[[1L]])
    supply_flow <- system$supply_flow_m3_s[[1L]]
    outdoor_flow <- system$outdoor_air_flow_m3_s[[1L]]
    return_flow <- system$return_air_flow_m3_s[[1L]]
    supply_fan_name <- hvac__component_name(system_name, "Supply Fan")
    return_fan_name <- hvac__component_name(system_name, "Return Fan")
    zone_name <- zone$zone_name[[1L]]
    checkmate::assert_string(
        zone_name,
        min.chars = 1L,
        .var.name = "normalized physical-HVAC zone name"
    )
    availability <- conv__object_value(
        model$object(supply_fan_name),
        "availability_schedule_name"
    )
    checkmate::assert_string(
        availability,
        min.chars = 1L,
        .var.name = "normalized HVAC availability schedule"
    )
    lookup <- hvac__zone_equipment_lookup(
        model,
        zone_name,
        include_equipment_list = TRUE,
        unwrap_adu = TRUE
    )
    equipment_type <- lookup$equipment_1_type[[1L]]
    checkmate::assert_choice(
        equipment_type,
        c(
            "AirTerminal:SingleDuct:Uncontrolled",
            "ZoneHVAC:AirDistributionUnit"
        ),
        .var.name = paste(zone_name, "first equipment type")
    )
    terminal_type <- lookup$terminal_type[[1L]]
    terminal_name <- lookup$terminal_name[[1L]]
    # Newer ExpandObjects wraps the constant-volume terminal in an ADU.
    if (lookup$is_adu[[1L]]) {
        checkmate::assert_choice(
            terminal_type,
            "AirTerminal:SingleDuct:ConstantVolume:NoReheat",
            .var.name = paste(zone_name, "constant-volume terminal type")
        )
    }
    terminals <- model$to_table(
        class = terminal_type,
        wide = TRUE
    )
    terminal <- terminals[terminals[["Name"]] == terminal_name]
    checkmate::assert_data_table(
        terminal,
        nrows = 1L,
        .var.name = paste(zone_name, "constant-volume terminal")
    )
    terminal_id <- terminal$id[[1L]]

    # The return path carries supply flow minus the balanced outdoor-air flow.
    suppressMessages(model$del(return_fan_name, .force = TRUE))
    model$add(
        `Fan:VariableVolume` = list(
            name = return_fan_name,
            availability_schedule_name = availability,
            fan_total_efficiency = options$return_fan_total_efficiency,
            pressure_rise = options$return_fan_delta_pressure_pa,
            maximum_flow_rate = return_flow,
            fan_power_minimum_flow_rate_input_method = "Fraction",
            fan_power_minimum_flow_fraction = 0,
            motor_efficiency = options$return_fan_motor_efficiency,
            motor_in_airstream_fraction = options$return_fan_motor_in_air_fraction,
            fan_power_coefficient_1 = options$return_fan_power_coefficient_1,
            fan_power_coefficient_2 = options$return_fan_power_coefficient_2,
            fan_power_coefficient_3 = options$return_fan_power_coefficient_3,
            fan_power_coefficient_4 = options$return_fan_power_coefficient_4,
            fan_power_coefficient_5 = options$return_fan_power_coefficient_5,
            air_inlet_node_name = hvac__component_name(
                system_name,
                "Air Loop Inlet"
            ),
            air_outlet_node_name = hvac__component_name(
                system_name,
                "Return Fan Outlet"
            )
        ),
        NodeList = list(
            name = hvac__component_name(system_name, "Mixed Air Nodes"),
            node_1_name = hvac__component_name(
                system_name,
                "Cooling Coil Outlet"
            ),
            node_2_name = hvac__component_name(system_name, "Mixed Air Outlet")
        )
    )

    # Fix source-backed flow limits and order the two equivalent water stages.
    # No independent electric heater is synthesized from AHU.HEATER = -1.
    heating_coil_class <- "Coil:Heating:Water"
    mixed_air_outlet <- hvac__component_name(system_name, "Mixed Air Outlet")
    heating_coil_outlet <- hvac__component_name(
        system_name,
        "Heating Coil Outlet"
    )
    cooling_coil_outlet <- hvac__component_name(
        system_name,
        "Cooling Coil Outlet"
    )
    model$object(system_name)$set(
        design_supply_air_flow_rate = supply_flow
    )
    model$object(terminal_id)$set(maximum_air_flow_rate = supply_flow)
    model$object(supply_fan_name)$set(
        maximum_flow_rate = supply_flow,
        air_inlet_node_name = cooling_coil_outlet
    )
    main_branch <- model$object(hvac__component_name(
        system_name,
        "Main Branch"
    ))
    slots <- hvac__branch_slots(main_branch)
    ret_idx <- hvac__branch_find_slot(
        main_branch,
        hvac__component_name(system_name, "Return Fan")
    )
    fan_idx <- hvac__branch_find_slot(main_branch, supply_fan_name)
    cool_idx <- hvac__branch_find_slot(
        main_branch,
        hvac__component_name(system_name, "Cooling Coil")
    )
    heat_idx <- hvac__branch_find_slot(
        main_branch,
        hvac__component_name(system_name, "Heating Coil")
    )
    coil_lo <- min(cool_idx, heat_idx)
    coil_hi <- max(cool_idx, heat_idx)
    data.table::set(
        slots,
        i = ret_idx,
        j = "object_type",
        value = "Fan:VariableVolume"
    )
    data.table::set(
        slots,
        i = coil_lo,
        j = "object_type",
        value = heating_coil_class
    )
    data.table::set(
        slots,
        i = coil_lo,
        j = "name",
        value = hvac__component_name(system_name, "Heating Coil")
    )
    data.table::set(
        slots,
        i = coil_lo,
        j = "inlet_node",
        value = mixed_air_outlet
    )
    data.table::set(
        slots,
        i = coil_lo,
        j = "outlet_node",
        value = heating_coil_outlet
    )
    data.table::set(
        slots,
        i = coil_hi,
        j = "object_type",
        value = "Coil:Cooling:Water"
    )
    data.table::set(
        slots,
        i = coil_hi,
        j = "name",
        value = hvac__component_name(system_name, "Cooling Coil")
    )
    data.table::set(
        slots,
        i = coil_hi,
        j = "inlet_node",
        value = heating_coil_outlet
    )
    data.table::set(
        slots,
        i = coil_hi,
        j = "outlet_node",
        value = cooling_coil_outlet
    )
    data.table::set(
        slots,
        i = fan_idx,
        j = "inlet_node",
        value = cooling_coil_outlet
    )
    hvac__branch_write_slots(main_branch, slots)
    heating_coil <- model$object(hvac__component_name(
        system_name,
        "Heating Coil"
    ))
    heating_coil$set(
        air_inlet_node_name = mixed_air_outlet,
        air_outlet_node_name = heating_coil_outlet,
        rated_ratio_for_air_and_water_convection = options$heating_coil_rated_air_water_convection_ratio
    )
    model$object(hvac__component_name(system_name, "Cooling Coil"))$set(
        design_air_flow_rate = supply_flow,
        air_inlet_node_name = heating_coil_outlet,
        air_outlet_node_name = cooling_coil_outlet
    )

    # The constant-volume template creates a second mixed-air manager whose
    # fan inlet becomes invalid after the heating and cooling coils are
    # reordered. Keeping it causes the economizer to stop below full outdoor
    # air even while the cooling coil is active.
    stale_manager_name <- hvac__component_name(
        system_name,
        "Economizer Air Temp Manager"
    )
    mixed_air_managers <- un_list(
        model$object_name(class = "SetpointManager:MixedAir"),
        recursive = TRUE
    )
    if (stale_manager_name %in% mixed_air_managers) {
        suppressMessages(model$del(stale_manager_name, .force = TRUE))
    }
    model$object(hvac__component_name(
        system_name,
        "Cooling Coil Air Temp Manager"
    ))$set(
        fan_inlet_node_name = cooling_coil_outlet,
        setpoint_node_or_nodelist_name = hvac__component_name(
            system_name,
            "Mixed Air Nodes"
        )
    )
    model$object(hvac__component_name(system_name, "Controllers"))$set(
        controller_1_name = hvac__component_name(
            system_name,
            "Heating Coil Controller"
        ),
        controller_2_name = hvac__component_name(
            system_name,
            "Cooling Coil Controller"
        )
    )
    # Both native feedback managers respect the actual source air bounds,
    # rather than the unrelated template defaults of 12 C and 36 C.
    for (role in c("Heating", "Cooling")) {
        model$object(hvac__component_name(
            system_name,
            paste(role, "Supply Air Temp Manager")
        ))$set(
            minimum_supply_air_temperature = options$cooling_coil_design_setpoint_c,
            maximum_supply_air_temperature = options$heating_coil_design_setpoint_c
        )
    }

    hvac__refine_oa_and_exhaust(
        model = model,
        system_name = system_name,
        system_source = system,
        zone_names = zone_name,
        exhaust_flows = outdoor_flow,
        availability = availability,
        options = options,
        equipment_lookup = lookup
    )
    invisible(model)
}

# Replace the temporary variable-volume fans with type-0 constant-flow fans.
hvac__replace_multizone_constant_volume_fans <- function(
    model,
    system,
    options,
    availability
) {
    checkmate::assert_class(model, "Idf")
    checkmate::assert_data_table(system, nrows = 1L)
    checkmate::assert_string(availability, min.chars = 1L)

    system_name <- hvac__system_name(system$ac_system_id[[1L]])
    supply_fan_name <- hvac__component_name(system_name, "Supply Fan")
    return_fan_name <- hvac__component_name(system_name, "Return Fan")
    main_branch_name <- hvac__component_name(system_name, "Main Branch")
    suppressMessages(model$del(
        c(return_fan_name, supply_fan_name),
        .force = TRUE
    ))

    # Type 0 fixes both central fan paths at their source-backed design flows.
    air_loop_inlet <- hvac__component_name(system_name, "Air Loop Inlet")
    return_fan_outlet <- hvac__component_name(system_name, "Return Fan Outlet")
    supply_fan_outlet <- hvac__component_name(system_name, "Supply Fan Outlet")
    model$add(
        `Fan:ConstantVolume` = list(
            name = return_fan_name,
            availability_schedule_name = availability,
            fan_total_efficiency = options$return_fan_total_efficiency,
            pressure_rise = options$return_fan_delta_pressure_pa,
            maximum_flow_rate = system$return_air_capacity_m3_s[[1L]],
            motor_efficiency = options$return_fan_motor_efficiency,
            motor_in_airstream_fraction = options$return_fan_motor_in_air_fraction,
            air_inlet_node_name = air_loop_inlet,
            air_outlet_node_name = return_fan_outlet
        )
    )
    inlet <- hvac__component_name(system_name, "Heating Coil Outlet")
    model$add(
        `Fan:ConstantVolume` = list(
            name = supply_fan_name,
            availability_schedule_name = availability,
            fan_total_efficiency = options$supply_fan_total_efficiency,
            pressure_rise = options$supply_fan_delta_pressure_pa,
            maximum_flow_rate = system$maximum_supply_flow_m3_s[[1L]],
            motor_efficiency = options$supply_fan_motor_efficiency,
            motor_in_airstream_fraction = options$supply_fan_motor_in_air_fraction,
            air_inlet_node_name = inlet,
            air_outlet_node_name = supply_fan_outlet
        )
    )
    # Replace both fan type references atomically by dynamic slot lookup so
    # branch positions stay coupled to component names rather than fixed indices.
    main_branch <- model$object(main_branch_name)
    slots <- hvac__branch_slots(main_branch)
    ret_idx <- hvac__branch_find_slot(main_branch, return_fan_name)
    sup_idx <- hvac__branch_find_slot(main_branch, supply_fan_name)
    data.table::set(
        slots,
        i = ret_idx,
        j = "object_type",
        value = "Fan:ConstantVolume"
    )
    data.table::set(
        slots,
        i = ret_idx,
        j = "inlet_node",
        value = air_loop_inlet
    )
    data.table::set(
        slots,
        i = ret_idx,
        j = "outlet_node",
        value = return_fan_outlet
    )
    data.table::set(
        slots,
        i = sup_idx,
        j = "object_type",
        value = "Fan:ConstantVolume"
    )
    data.table::set(slots, i = sup_idx, j = "inlet_node", value = inlet)
    data.table::set(
        slots,
        i = sup_idx,
        j = "outlet_node",
        value = supply_fan_outlet
    )
    hvac__branch_write_slots(main_branch, slots)
    invisible(model)
}

# Set source-backed terminal limits, fan semantics, and balanced exhaust paths.
hvac__refine_multizone_airside <- function(model, source, options) {
    checkmate::assert_class(model, "Idf")
    source <- hvac__validate_terminal_options(options, source)
    system <- source$system
    zones <- source$zones
    system_name <- hvac__system_name(system$ac_system_id[[1L]])
    supply_fan_name <- hvac__component_name(system_name, "Supply Fan")
    return_fan_name <- hvac__component_name(system_name, "Return Fan")
    availability <- conv__object_value(
        model$object(supply_fan_name),
        "availability_schedule_name"
    )
    checkmate::assert_string(
        availability,
        min.chars = 1L,
        .var.name = "normalized multizone availability schedule"
    )

    # Template expansion leaves these source-backed design limits autosized.
    model$object(system_name)$set(
        design_supply_air_flow_rate = system$maximum_supply_flow_m3_s[[1L]]
    )
    if (system$ac_system_type[[1L]] == DEST_AC_SYS_TYPE$cav) {
        hvac__replace_multizone_constant_volume_fans(
            model,
            system,
            options,
            availability
        )
    } else {
        # Return-fan overrides must not change the supply fan's native
        # InletVaneDampers curve selected by its own HVAC template.
        model$object(supply_fan_name)$set(
            maximum_flow_rate = system$maximum_supply_flow_m3_s[[1L]],
            fan_power_minimum_flow_rate_input_method = "FixedFlowRate",
            fan_power_minimum_air_flow_rate = system$minimum_supply_flow_m3_s[[
                1L
            ]]
        )
        model$object(return_fan_name)$set(
            maximum_flow_rate = system$return_air_capacity_m3_s[[1L]],
            fan_power_minimum_flow_rate_input_method = "Fraction",
            fan_power_minimum_flow_fraction = 0,
            fan_power_coefficient_1 = options$return_fan_power_coefficient_1,
            fan_power_coefficient_2 = options$return_fan_power_coefficient_2,
            fan_power_coefficient_3 = options$return_fan_power_coefficient_3,
            fan_power_coefficient_4 = options$return_fan_power_coefficient_4,
            fan_power_coefficient_5 = options$return_fan_power_coefficient_5
        )
    }
    model$object(hvac__component_name(system_name, "Cooling Coil"))$set(
        design_air_flow_rate = system$maximum_supply_flow_m3_s[[1L]]
    )

    # Terminal classes vary per ROOM; an AHU code cannot select one class
    # for all zones. Resolve both classes before updating each named terminal.
    terminal_suffixes <- data.table::fifelse(
        zones$terminal_has_reheat,
        "VAV Reheat",
        "VAV"
    )
    terminal_classes <- intersect(
        c(
            "AirTerminal:SingleDuct:VAV:Reheat",
            "AirTerminal:SingleDuct:VAV:NoReheat"
        ),
        model$class_name()
    )
    terminals <- data.table::rbindlist(
        lapply(
            terminal_classes,
            function(class) model$to_table(class = class, wide = TRUE)
        ),
        fill = TRUE
    )
    # Restrict generated objects to this AC_SYS before checking cardinality.
    n_zones <- nrow(zones)
    lookup <- hvac__zone_equipment_lookup(
        model,
        zones$zone_name,
        include_equipment_list = TRUE
    )
    terminal_names <- paste(zones$zone_name, terminal_suffixes)
    terminals <- terminals[terminals[["Name"]] %in% terminal_names]
    checkmate::assert_data_table(terminals, nrows = n_zones)

    # Pre-index per-zone objects once via hash matching and batch additions and
    # updates instead of scanning tables and mutating the IDF per zone.
    extra_updates <- list()
    if (n_zones > 0L) {
        terminal_rows <- collapse::fmatch(terminal_names, terminals[["Name"]])
        terminal_ids <- terminals$id[terminal_rows]
        checkmate::assert_integerish(
            terminal_ids,
            len = n_zones,
            lower = 1L,
            any.missing = FALSE,
            unique = TRUE,
            .var.name = "VAV terminals"
        )
        terminal_updates <- stats::setNames(
            lapply(seq_len(n_zones), function(index) {
                list(
                    maximum_air_flow_rate = zones$maximum_supply_flow_m3_s[[
                        index
                    ]],
                    zone_minimum_air_flow_input_method = "FixedFlowRate",
                    fixed_minimum_air_flow_rate = zones$minimum_supply_flow_m3_s[[
                        index
                    ]]
                )
            }),
            paste0("..", terminal_ids)
        )

        coil_updates <- list()
        reheat_indices <- collapse::whichv(zones$terminal_has_reheat, TRUE)
        if (length(reheat_indices)) {
            # Source watts are the coil's actual nominal ceiling, not an
            # autosizing hint or a power density multiplied by zone area.
            coil_names <- terminals[["Reheat Coil Name"]][
                terminal_rows[reheat_indices]
            ]
            checkmate::assert_character(
                coil_names,
                len = length(reheat_indices),
                min.chars = 1L,
                any.missing = FALSE
            )
            coil_lookup_ids <- unname(model$object_id(
                class = "Coil:Heating:Electric",
                simplify = TRUE
            ))
            coil_lookup_names <- unname(model$object_name(
                class = "Coil:Heating:Electric",
                simplify = TRUE
            ))
            coil_rows <- collapse::fmatch(
                tolower(coil_names),
                tolower(coil_lookup_names)
            )
            checkmate::assert_integerish(
                coil_rows,
                len = length(reheat_indices),
                lower = 1L,
                any.missing = FALSE
            )
            coil_updates <- stats::setNames(
                lapply(
                    zones$terminal_capacity_w[reheat_indices],
                    function(capacity) list(nominal_capacity = capacity)
                ),
                paste0("..", coil_lookup_ids[coil_rows])
            )
        }
        extra_updates <- c(terminal_updates, coil_updates)
    }

    hvac__refine_oa_and_exhaust(
        model = model,
        system_name = system_name,
        system_source = system,
        zone_names = zones$zone_name,
        exhaust_flows = zones$outdoor_air_flow_m3_s,
        availability = availability,
        options = options,
        equipment_lookup = lookup,
        extra_updates = extra_updates
    )
    invisible(model)
}

# Enforce path-specific air-treatment capability limits before template assembly.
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

# Require the target objects used by the selected source paths. Tested release
# numbers describe evidence, not a compatibility whitelist. Object creation
# additionally validates every emitted field against this same target IDD.
hvac__assert_target_capabilities <- function(model, paths) {
    required <- c(
        "PlantComponent:TemperatureSource",
        "HVACTemplate:Thermostat",
        "HVACTemplate:Plant:ChilledWaterLoop",
        "HVACTemplate:Plant:Chiller",
        "HVACTemplate:Plant:HotWaterLoop",
        "HVACTemplate:Plant:Boiler",
        if ("single_zone_cav" %in% paths) {
            c(
                "HVACTemplate:System:ConstantVolume",
                "HVACTemplate:Zone:ConstantVolume"
            )
        },
        if (any(paths != "single_zone_cav")) {
            c("HVACTemplate:System:VAV", "HVACTemplate:Zone:VAV")
        }
    )
    missing <- setdiff(required, model$class_name(all = TRUE))
    if (length(missing)) {
        abort(
            paste0(
                "Physical HVAC requires target IDD classes missing from EnergyPlus ",
                model$version(),
                ": ",
                paste(missing, collapse = ", "),
                "."
            ),
            class = "destep_unsupported_hvac_target_capability"
        )
    }
    invisible(model)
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

# Convert supported DeST air systems into direct EnergyPlus HVAC objects.
# Defaults to the pure-R native direct graph builder (`expander = NULL`), which
# requires no external ExpandObjects binary or HVACTemplate:* objects. Pass
# `expander = hvac__expand_templates` (or a custom expander function) to run
# the legacy template-expansion path for side-by-side comparison.
# Returns list(model, result) so structured HVAC metadata never leaks as an
# undocumented attribute on user-facing Idf objects.
hvac__convert <- function(
    dest,
    model,
    options = NULL,
    expander = NULL
) {
    if (!is.null(expander)) {
        checkmate::assert_function(expander)
    }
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
    zone_ids <- vector("list", length(sources))
    zones_before <- hvac__zone_lookup(model)

    if (is.null(expander)) {
        hvac_direct__assert_capabilities(model, sources)
        schedule_ids <- hvac__capture_source_schedule_ids(model, sources)
        for (index in seq_along(sources)) {
            zone_ids[[index]] <- hvac__zone_object_ids(
                model,
                hvac__descriptor_zone_names(sources[[index]]),
                zones = zones_before
            )
        }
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
    } else {
        hvac__assert_target_capabilities(
            model,
            vapply(sources, `[[`, character(1L), "path")
        )
        for (index in seq_along(sources)) {
            descriptor <- sources[[index]]
            include_common <- index == 1L
            if (descriptor$path == "single_zone_cav") {
                hvac__add_single_zone_cav_template(
                    model,
                    descriptor,
                    descriptor$options,
                    include_common
                )
            } else {
                hvac__add_multizone_airside_template(
                    model,
                    descriptor,
                    descriptor$options,
                    include_common
                )
            }
            zone_ids[[index]] <- hvac__zone_object_ids(
                model,
                hvac__descriptor_zone_names(descriptor),
                zones = zones_before
            )
            hvac__configure_recovery_template(
                model,
                descriptor$system_id,
                descriptor$recovery
            )
        }

        # Normalize the base model and every HVAC template as one reference graph
        # before the template-expansion adapter expands the objects.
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
        direct <- expander(model)
        checkmate::assert_class(
            direct,
            "Idf",
            .var.name = "expanded HVAC model"
        )
        hvac__normalize_loop_volumes(direct)
        hvac__replace_boundary_plants(direct, water)
        for (descriptor in sources) {
            if (descriptor$path == "single_zone_cav") {
                hvac__refine_single_zone_cav(
                    direct,
                    descriptor,
                    descriptor$options
                )
                hvac__refine_single_terminal(direct, descriptor$zones)
            } else {
                hvac__refine_multizone_airside(
                    direct,
                    descriptor,
                    descriptor$options
                )
            }
        }
        hvac__apply_water_phase(direct, sources)
        ems_pieces <- vector("list", length(sources))
        for (index in seq_along(sources)) {
            descriptor <- sources[[index]]
            item_treatment <- descriptor$air_treatment
            # Source-control order may differ from the airside zone inventory.
            zone_source <- hvac__descriptor_zones(descriptor)
            humidity_zones <- zone_source$zone_name[collapse::fmatch(
                item_treatment$controls$ROOM_ID,
                zone_source$room_id
            )]
            hvac__refine_heat_recovery(
                direct,
                descriptor$system_id,
                descriptor$recovery,
                hvac__descriptor_zone_names(descriptor)
            )
            hvac__refine_room_humidity(
                direct,
                item_treatment,
                humidity_names[[index]],
                humidity_zones
            )
            if (item_treatment$target_type != "None") {
                hvac__refine_humidifier(
                    direct,
                    item_treatment,
                    humidity_zones
                )
                ems_pieces[[index]] <- hvac__refine_supply_humidity(
                    direct,
                    item_treatment,
                    supply_rh_names[[index]]
                )
            }
        }
        ems_pieces <- Filter(
            function(x) !is.null(x) && nrow(x) > 0L,
            ems_pieces
        )
        ems_provenance <- if (length(ems_pieces) > 0L) {
            data.table::rbindlist(ems_pieces)
        } else {
            hvac__empty_ems_provenance()
        }
    }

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
