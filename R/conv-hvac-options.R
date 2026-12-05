# List target representation fields used by the native fan graph. All receive
# defaults internally; this list is not a required user-input contract.
hvac__common_required_options <- function() {
    c(
        "supply_fan_total_efficiency",
        "supply_fan_delta_pressure_pa",
        "supply_fan_motor_efficiency",
        "supply_fan_motor_in_air_fraction",
        "return_fan_total_efficiency",
        "return_fan_delta_pressure_pa",
        "return_fan_motor_efficiency",
        "return_fan_motor_in_air_fraction",
        paste0("return_fan_power_coefficient_", seq_len(5L)),
        "zone_exhaust_fan_total_efficiency",
        "zone_exhaust_fan_pressure_rise_pa"
    )
}

# List remaining temporary-template parameters. Room reheat and zone outdoor
# air are read or derived from source inputs rather than required user values.
hvac__terminal_required_options <- function() {
    c("cooling_coil_type", "preheat_coil_type")
}

# Validate resolved internal fields for each supported target graph. Source
# technology is always water; no compatibility branch selects electric heat.
hvac__required_options <- function(
    path = c("single_zone_cav", "multizone_cav", "multizone_vav")
) {
    path <- match.arg(path)
    required <- hvac__common_required_options()
    if (path == "multizone_cav") {
        required <- setdiff(
            required,
            paste0("return_fan_power_coefficient_", seq_len(5L))
        )
    }
    if (path == "single_zone_cav") {
        c(
            required,
            "cooling_coil_design_setpoint_c",
            "heating_coil_design_setpoint_c",
            "heating_coil_type",
            "heating_coil_rated_air_water_convection_ratio"
        )
    } else {
        c(required, hvac__terminal_required_options())
    }
}

# Validate the external equipment parameters that DeST does not fully define.
hvac__validate_options <- function(
    options,
    path = c("single_zone_cav", "multizone_cav", "multizone_vav")
) {
    path <- match.arg(path)
    checkmate::assert_list(options, names = "unique")
    required <- hvac__required_options(path)
    checkmate::assert_names(
        names(options),
        must.include = required
    )

    bounded_zero_one <- c(
        "supply_fan_total_efficiency",
        "supply_fan_motor_efficiency",
        "supply_fan_motor_in_air_fraction",
        "return_fan_total_efficiency",
        "return_fan_motor_efficiency",
        "return_fan_motor_in_air_fraction",
        "zone_exhaust_fan_total_efficiency"
    )
    positive <- c(
        "supply_fan_total_efficiency",
        "supply_fan_motor_efficiency",
        "return_fan_total_efficiency",
        "return_fan_motor_efficiency",
        "zone_exhaust_fan_total_efficiency"
    )
    character_fields <- c(
        "cooling_coil_type",
        "preheat_coil_type",
        "heating_coil_type"
    )
    structured_fields <- "zone_outdoor_air_flow_m3_s"
    numeric_fields <- setdiff(
        required,
        c(character_fields, structured_fields)
    )
    for (field in numeric_fields) {
        checkmate::assert_number(
            options[[field]],
            finite = TRUE,
            .var.name = paste0("hvac_options$", field)
        )
    }
    for (field in intersect(bounded_zero_one, required)) {
        checkmate::assert_number(
            options[[field]],
            lower = 0,
            upper = 1,
            finite = TRUE,
            .var.name = paste0("hvac_options$", field)
        )
    }
    for (field in intersect(positive, required)) {
        checkmate::assert_true(
            options[[field]] > 0,
            .var.name = paste0("hvac_options$", field)
        )
    }
    for (field in intersect(
        c(
            "supply_fan_delta_pressure_pa",
            "return_fan_delta_pressure_pa",
            "zone_exhaust_fan_pressure_rise_pa"
        ),
        required
    )) {
        checkmate::assert_true(
            options[[field]] >= 0,
            .var.name = paste0("hvac_options$", field)
        )
    }
    for (field in intersect(
        character_fields,
        required
    )) {
        checkmate::assert_string(
            options[[field]],
            min.chars = 1L,
            .var.name = paste0("hvac_options$", field)
        )
    }

    if (path == "single_zone_cav") {
        checkmate::assert_choice(
            options$heating_coil_type,
            "HotWater",
            .var.name = "source main heating coil type"
        )
    }

    invisible(options)
}

# Validate external equipment values and source-selected reheat topology before
# temporary EnergyPlus templates can add zone equipment.
hvac__validate_terminal_options <- function(options, source) {
    checkmate::assert_list(source, names = "unique")
    checkmate::assert_names(
        names(source),
        must.include = c("system", "zones")
    )
    checkmate::assert_data_table(source$system, nrows = 1L)
    path <- if (source$system$ac_system_type[[1L]] == DEST_AC_SYS_TYPE$cav) {
        "multizone_cav"
    } else {
        "multizone_vav"
    }
    hvac__assert_heater_source(
        source$system$source_heater_id[[1L]],
        source$system$ac_system_id[[1L]]
    )
    hvac__validate_options(options, path)
    checkmate::assert_choice(options$cooling_coil_type, "ChilledWater")
    checkmate::assert_choice(options$preheat_coil_type, "None")
    if ("reheat_coil_type" %in% names(options)) {
        abort(
            "Do not supply hvac_options$reheat_coil_type; terminal capacity and type belong to source ROOM records.",
            class = "destep_conflicting_hvac_equipment_option"
        )
    }
    # AHU reheat is a central component, not permission for zone reheat.
    # Stop until that separate component has an independently verified mapping.
    hvac__assert_no_central_reheat(
        source$system$source_reheat_type[[1L]],
        system_id = source$system$ac_system_id[[1L]]
    )
    if (
        any(
            source$zones$terminal_has_reheat &
                source$zones$terminal_type == DEST_ROOM_REHEATER_TYPE$hot_water
        )
    ) {
        abort(
            "Source ROOM hot-water terminal reheat is not yet connected to a verified water loop.",
            class = "destep_unsupported_hvac_terminal_type"
        )
    }
    hvac__terminal_outdoor_air(source, options$zone_outdoor_air_flow_m3_s)
}

# Supply target representation defaults only after checking that no selected
# source plant would be lost. These are explicit EnergyPlus template defaults,
# not inferred DeST fan powers or source equipment ratings.
hvac__boundary_options <- function(dest, overrides = NULL) {
    selected <- hvac__read_model_plant(dest)
    if (any(vapply(selected, nrow, integer(1L)) > 0L)) {
        abort(
            "Selected source plant needs a verified ownership and equipment mapping; it cannot be replaced by a prescribed water boundary.",
            class = "destep_unsupported_hvac_plant_mapping"
        )
    }
    forbidden <- c(
        "chiller_type",
        "chiller_nominal_cop",
        "tower_type",
        "boiler_type",
        "boiler_efficiency",
        "boiler_fuel_type",
        "condenser_water_design_setpoint_c",
        "chilled_water_design_setpoint_c",
        "hot_water_design_setpoint_c",
        "heating_coil_type",
        "cooling_coil_type",
        "preheat_coil_type",
        "preheat_coil_design_setpoint_c",
        "cooling_coil_design_setpoint_c",
        "heating_coil_design_setpoint_c",
        "reheat_coil_type",
        "water_boundary"
    )
    if (is.null(overrides)) {
        overrides <- list()
    }
    checkmate::assert_list(overrides, names = "unique")
    if (any(names(overrides) %in% forbidden)) {
        abort(
            paste(
                "Source HVAC topology and water schedules cannot be overridden with:",
                paste(intersect(names(overrides), forbidden), collapse = ", ")
            ),
            class = "destep_conflicting_hvac_equipment_option"
        )
    }
    list(overrides = overrides, water_boundary = TRUE)
}

# Resolve defaults per system: a CAV system must not inherit VAV fan pressure.
# Zero-head balancing paths introduce no invented fan/pump electricity. Their
# representation is retained separately from actual selected equipment.
hvac__boundary_system_options <- function(source, path, overrides = list()) {
    variable <- path == "multizone_vav"
    defaults <- list(
        supply_fan_total_efficiency = 0.7,
        supply_fan_delta_pressure_pa = if (variable) 1000 else 600,
        supply_fan_motor_efficiency = 0.9,
        supply_fan_motor_in_air_fraction = 1,
        return_fan_total_efficiency = 0.7,
        return_fan_delta_pressure_pa = if (variable) 500 else 300,
        return_fan_motor_efficiency = 0.9,
        return_fan_motor_in_air_fraction = 1,
        return_fan_power_coefficient_1 = 0.35071223,
        return_fan_power_coefficient_2 = 0.30850535,
        return_fan_power_coefficient_3 = -0.54137364,
        return_fan_power_coefficient_4 = 0.87198823,
        return_fan_power_coefficient_5 = 0,
        zone_exhaust_fan_total_efficiency = 0.7,
        zone_exhaust_fan_pressure_rise_pa = 0,
        heating_coil_rated_air_water_convection_ratio = 0.5
    )
    if (length(overrides)) {
        checkmate::assert_names(
            names(overrides),
            subset.of = c(names(defaults), "zone_outdoor_air_flow_m3_s")
        )
    }
    effective <- utils::modifyList(defaults, overrides)
    effective$water_boundary <- TRUE
    effective$heating_coil_type <- "HotWater"
    effective$cooling_coil_type <- "ChilledWater"
    effective$preheat_coil_type <- "None"
    # Design water temperatures size the equivalent coils; operational values
    # always come from source schedules and may differ throughout the year.
    effective$chilled_water_design_setpoint_c <- 7
    effective$hot_water_design_setpoint_c <- 60
    effective$cooling_coil_design_setpoint_c <- 13
    effective$heating_coil_design_setpoint_c <- 35
    effective
}
