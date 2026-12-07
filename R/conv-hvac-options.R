# Single authoritative catalog of HVAC target-representation override keys,
# forbidden topology/water override keys, and static physical range groups.
# Shared by destep_opts() (construction-time fail-fast validation) and
# conversion-time option resolution so rules never drift across two places.
hvac__option_spec <- function() {
    list(
        forbidden = c(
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
        ),
        scalar_fields = c(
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
            "zone_exhaust_fan_pressure_rise_pa",
            "heating_coil_rated_air_water_convection_ratio"
        ),
        allocation_field = "zone_outdoor_air_flow_m3_s",
        bounded_zero_one = c(
            "supply_fan_total_efficiency",
            "supply_fan_motor_efficiency",
            "supply_fan_motor_in_air_fraction",
            "return_fan_total_efficiency",
            "return_fan_motor_efficiency",
            "return_fan_motor_in_air_fraction",
            "zone_exhaust_fan_total_efficiency"
        ),
        positive = c(
            "supply_fan_total_efficiency",
            "supply_fan_motor_efficiency",
            "return_fan_total_efficiency",
            "return_fan_motor_efficiency",
            "zone_exhaust_fan_total_efficiency",
            "heating_coil_rated_air_water_convection_ratio"
        ),
        nonnegative = c(
            "supply_fan_delta_pressure_pa",
            "return_fan_delta_pressure_pa",
            "zone_exhaust_fan_pressure_rise_pa"
        )
    )
}

# Validate scalar numeric types and physical bounds for a set of HVAC option
# fields against the single authoritative specification catalog.
hvac__validate_scalar_fields <- function(
    options,
    fields,
    spec = hvac__option_spec()
) {
    for (field in fields) {
        var_name <- paste0("hvac_options$", field)
        value <- options[[field]]
        if (field %in% spec$bounded_zero_one) {
            assert_option(
                checkmate::check_number(
                    value,
                    lower = 0,
                    upper = 1,
                    finite = TRUE
                ),
                var_name
            )
        } else if (field %in% spec$nonnegative) {
            assert_option(
                checkmate::check_number(
                    value,
                    lower = 0,
                    finite = TRUE
                ),
                var_name
            )
        } else {
            assert_option(
                checkmate::check_number(
                    value,
                    finite = TRUE
                ),
                var_name
            )
        }
        if (field %in% spec$positive) {
            assert_option(
                checkmate::check_true(value > 0),
                paste0(var_name, " > 0")
            )
        }
    }
    invisible(options)
}

# Authoritative static validation seam for user-supplied hvac_options overrides.
# Invoked eagerly by destep_opts() and defensively by HVAC boundary resolvers
# so unknown keys, all 17 forbidden topology/water keys, wrong types, and
# out-of-range physical values fail fast before touching a source model.
hvac__validate_option_overrides <- function(overrides) {
    if (is.null(overrides)) {
        return(invisible(NULL))
    }
    assert_option(
        checkmate::check_list(overrides, names = "unique"),
        "hvac_options"
    )
    if (length(overrides) == 0L) {
        return(invisible(overrides))
    }
    spec <- hvac__option_spec()
    # Check forbidden keys before unknown keys so topology/water overrides
    # always report the structured conflicting-equipment condition.
    bad_forbidden <- intersect(names(overrides), spec$forbidden)
    if (length(bad_forbidden) > 0L) {
        abort(
            paste(
                "Source HVAC topology and water schedules cannot be overridden with:",
                paste(bad_forbidden, collapse = ", ")
            ),
            class = "destep_conflicting_hvac_equipment_option"
        )
    }
    allowed <- c(spec$scalar_fields, spec$allocation_field)
    assert_option(
        checkmate::check_names(names(overrides), subset.of = allowed),
        "names(hvac_options)"
    )
    scalar_present <- intersect(names(overrides), spec$scalar_fields)
    hvac__validate_scalar_fields(overrides, scalar_present, spec)
    if (spec$allocation_field %in% names(overrides)) {
        assert_option(
            checkmate::check_numeric(
                overrides[[spec$allocation_field]],
                lower = 0,
                finite = TRUE,
                any.missing = FALSE,
                min.len = 1L,
                names = "unique"
            ),
            "hvac_options$zone_outdoor_air_flow_m3_s"
        )
    }
    invisible(overrides)
}

# List target representation fields used by the native fan graph. All receive
# defaults internally; this list is not a required user-input contract.
hvac__common_required_options <- function() {
    setdiff(
        hvac__option_spec()$scalar_fields,
        "heating_coil_rated_air_water_convection_ratio"
    )
}

# List numeric target-representation fields validated for each supported HVAC
# path. Hardcoded template coil labels (HotWater/ChilledWater/None) are fixed
# internally and forbidden as user overrides, so they are excluded here.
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
            "heating_coil_rated_air_water_convection_ratio"
        )
    } else {
        required
    }
}

# Validate the resolved external equipment parameters for one HVAC path against
# the shared physical bounds catalog.
hvac__validate_options <- function(
    options,
    path = c("single_zone_cav", "multizone_cav", "multizone_vav")
) {
    path <- match_choice(
        path,
        c("single_zone_cav", "multizone_cav", "multizone_vav"),
        name = "path",
        class = "destep_invalid_options"
    )
    assert_option(checkmate::check_list(options, names = "unique"), "options")
    required <- hvac__required_options(path)
    assert_option(
        checkmate::check_names(names(options), must.include = required),
        "names(options)"
    )
    hvac__validate_scalar_fields(options, required)
    invisible(options)
}

# Resolve and validate per-system HVAC options uniformly across single_zone_cav,
# multizone_cav, and multizone_vav so every path enforces the same equipment
# parameter bounds, heater ownership checks, and multizone terminal rules.
hvac__resolve_system_options <- function(
    source,
    path = c("single_zone_cav", "multizone_cav", "multizone_vav"),
    overrides = list(),
    supply_bounds = NULL
) {
    path <- match.arg(path)
    checkmate::assert_list(source, names = "unique")
    checkmate::assert_names(
        names(source),
        must.include = c("system", "zones")
    )
    checkmate::assert_data_table(source$system, nrows = 1L)
    checkmate::assert_data_table(source$zones, min.rows = 1L)
    effective <- hvac__boundary_system_options(source, path, overrides)
    if (path == "single_zone_cav" && !is.null(supply_bounds)) {
        checkmate::assert_numeric(
            supply_bounds,
            len = 2L,
            finite = TRUE,
            any.missing = FALSE,
            .var.name = "single-zone supply-air temperature bounds"
        )
        effective$cooling_coil_design_setpoint_c <- supply_bounds[[1L]]
        effective$heating_coil_design_setpoint_c <- supply_bounds[[2L]]
    }

    hvac__assert_heater_source(
        source$system$source_heater_id[[1L]],
        source$system$ac_system_id[[1L]]
    )
    hvac__validate_options(effective, path)

    if (path != "single_zone_cav") {
        # AHU reheat is a central component, not permission for zone reheat.
        # Stop until that separate component has an independently verified mapping.
        hvac__assert_no_central_reheat(
            source$system$source_reheat_type[[1L]],
            system_id = source$system$ac_system_id[[1L]]
        )
        if (
            any(
                source$zones$terminal_has_reheat &
                    source$zones$terminal_type ==
                        DEST_ROOM_REHEATER_TYPE$hot_water
            )
        ) {
            abort(
                "Source ROOM hot-water terminal reheat is not yet connected to a verified water loop.",
                class = "destep_unsupported_hvac_terminal_type"
            )
        }
        source <- hvac__terminal_outdoor_air(
            source,
            effective$zone_outdoor_air_flow_m3_s
        )
    }

    list(source = source, options = effective)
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
    if (is.null(overrides)) {
        overrides <- list()
    }
    hvac__validate_option_overrides(overrides)
    list(overrides = overrides, water_boundary = TRUE)
}

# Resolve defaults per system: a CAV system must not inherit VAV fan pressure.
# Zero-head balancing paths introduce no invented fan/pump electricity. Their
# representation is retained separately from actual selected equipment.
hvac__boundary_system_options <- function(source, path, overrides = list()) {
    if (is.null(overrides)) {
        overrides <- list()
    }
    hvac__validate_option_overrides(overrides)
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
