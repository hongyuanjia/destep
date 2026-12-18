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
            paste0("supply_fan_power_coefficient_", seq_len(5L)),
            "return_fan_total_efficiency",
            "return_fan_delta_pressure_pa",
            "return_fan_motor_efficiency",
            "return_fan_motor_in_air_fraction",
            paste0("return_fan_power_coefficient_", seq_len(5L)),
            "zone_exhaust_fan_total_efficiency",
            "zone_exhaust_fan_pressure_rise_pa",
            "heating_coil_rated_air_water_convection_ratio"
        ),
        vav_only_fields = c(
            paste0("supply_fan_power_coefficient_", seq_len(5L)),
            paste0("return_fan_power_coefficient_", seq_len(5L))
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

#' Configure physical HVAC equipment overrides
#'
#' Build a validated target-equipment override object for
#' `destep_opts(hvac_options = ...)`. Only explicitly supplied (non-`NULL`)
#' parameters override the source-derived fan parameters (when DeST `AHURES = 0`
#' and `AHU_POWER_OF_SUPPLY_FAN` / `AHU_POWER_OF_RETURN_FAN` are present) or
#' the disclosed EnergyPlus target representation defaults; omitted parameters
#' remain at their source-mapped or path-specific default values. Source HVAC
#' topology, coil technologies, water schedules, and plant selections cannot be
#' overridden here.
#'
#' @param ... Must be empty in [destep_hvac_opts()]; supply overrides by their
#'       full names. Unused in [print()].
#' @param supply_fan_total_efficiency \[number or NULL\] Supply fan total
#'       efficiency in `(0, 1]` (default `0.7`). When source
#'       `AHU_POWER_OF_SUPPLY_FAN` is mapped without an explicit
#'       `supply_fan_delta_pressure_pa` override, the derived pressure rise is
#'       recalculated with this efficiency so design fan power stays exact.
#' @param supply_fan_delta_pressure_pa \[number or NULL\] Supply fan pressure
#'       rise in Pa, `>= 0` (mapped from `AHU_POWER_OF_SUPPLY_FAN` when
#'       `AHURES = 0`; otherwise default `600` for CAV, `1000` for VAV).
#' @param supply_fan_motor_efficiency \[number or NULL\] Supply fan motor
#'       efficiency in `(0, 1]` (mapped to `1` when `AHU_POWER_OF_SUPPLY_FAN`
#'       is present with `AHURES = 0`; otherwise default `0.9`).
#' @param supply_fan_motor_in_air_fraction \[number or NULL\] Supply fan motor
#'       heat fraction in airstream in `[0, 1]` (mapped to `0` when
#'       `AHU_POWER_OF_SUPPLY_FAN` is present with `AHURES = 0`; otherwise
#'       default `1`).
#' @param supply_fan_power_coefficient_1 \[number or NULL\] Finite VAV supply
#'       fan part-load power coefficient 1 (mapped to `1` when
#'       `AHU_POWER_OF_SUPPLY_FAN` is present with `AHURES = 0`; otherwise
#'       cubic VFD default `0`). Applies only to multizone VAV systems;
#'       rejected on CAV-only models.
#' @param supply_fan_power_coefficient_2 \[number or NULL\] Finite VAV supply
#'       fan part-load power coefficient 2 (default `0`). Applies only to
#'       multizone VAV systems; rejected on CAV-only models.
#' @param supply_fan_power_coefficient_3 \[number or NULL\] Finite VAV supply
#'       fan part-load power coefficient 3 (default `0`). Applies only to
#'       multizone VAV systems; rejected on CAV-only models.
#' @param supply_fan_power_coefficient_4 \[number or NULL\] Finite VAV supply
#'       fan part-load power coefficient 4 (mapped to `0` when
#'       `AHU_POWER_OF_SUPPLY_FAN` is present with `AHURES = 0`; otherwise
#'       cubic VFD default `1`). Applies only to multizone VAV systems;
#'       rejected on CAV-only models.
#' @param supply_fan_power_coefficient_5 \[number or NULL\] Finite VAV supply
#'       fan part-load power coefficient 5 (default `0`). Applies only to
#'       multizone VAV systems; rejected on CAV-only models.
#' @param return_fan_total_efficiency \[number or NULL\] Return fan total
#'       efficiency in `(0, 1]` (default `0.7`). When source
#'       `AHU_POWER_OF_RETURN_FAN` is mapped without an explicit
#'       `return_fan_delta_pressure_pa` override, the derived pressure rise is
#'       recalculated with this efficiency so design fan power stays exact.
#' @param return_fan_delta_pressure_pa \[number or NULL\] Return fan pressure
#'       rise in Pa, `>= 0` (mapped from `AHU_POWER_OF_RETURN_FAN` when
#'       `AHURES = 0`; otherwise default `300` for CAV, `500` for VAV).
#' @param return_fan_motor_efficiency \[number or NULL\] Return fan motor
#'       efficiency in `(0, 1]` (mapped to `1` when `AHU_POWER_OF_RETURN_FAN`
#'       is present with `AHURES = 0`; otherwise default `0.9`).
#' @param return_fan_motor_in_air_fraction \[number or NULL\] Return fan motor
#'       heat fraction in airstream in `[0, 1]` (mapped to `0` when
#'       `AHU_POWER_OF_RETURN_FAN` is present with `AHURES = 0`; otherwise
#'       default `1`).
#' @param return_fan_power_coefficient_1 \[number or NULL\] Finite VAV return
#'       fan part-load power coefficient 1 (mapped to `1` when
#'       `AHU_POWER_OF_RETURN_FAN` is present with `AHURES = 0`; otherwise
#'       cubic VFD default `0`). Applies only to multizone VAV systems;
#'       rejected on CAV-only models.
#' @param return_fan_power_coefficient_2 \[number or NULL\] Finite VAV return
#'       fan part-load power coefficient 2 (default `0`). Applies only to
#'       multizone VAV systems; rejected on CAV-only models.
#' @param return_fan_power_coefficient_3 \[number or NULL\] Finite VAV return
#'       fan part-load power coefficient 3 (default `0`). Applies only to
#'       multizone VAV systems; rejected on CAV-only models.
#' @param return_fan_power_coefficient_4 \[number or NULL\] Finite VAV return
#'       fan part-load power coefficient 4 (mapped to `0` when
#'       `AHU_POWER_OF_RETURN_FAN` is present with `AHURES = 0`; otherwise
#'       cubic VFD default `1`). Applies only to multizone VAV systems;
#'       rejected on CAV-only models.
#' @param return_fan_power_coefficient_5 \[number or NULL\] Finite VAV return
#'       fan part-load power coefficient 5 (default `0`). Applies only to
#'       multizone VAV systems; rejected on CAV-only models.
#' @param zone_exhaust_fan_total_efficiency \[number or NULL\] Zone exhaust fan
#'       total efficiency in `(0, 1]` (default `0.7`).
#' @param zone_exhaust_fan_pressure_rise_pa \[number or NULL\] Zone exhaust fan
#'       pressure rise in Pa, `>= 0` (default `0`).
#' @param heating_coil_rated_air_water_convection_ratio \[number or NULL\]
#'       Positive finite rated ratio for air and water convection on
#'       `Coil:Heating:Water` (default `0.5`).
#' @param zone_outdoor_air_flow_m3_s \[named numeric vector or NULL\] Optional
#'       multizone outdoor-air design allocation in `m3/s`, named by conditioned
#'       DeST `ROOM.ID` values (`>= 0`, finite). Rejected on single-zone-only
#'       models.
#'
#' @return An object of class `destep_hvac_options`, accepted by
#'       `destep_opts(hvac_options = )`.
#' @seealso [destep_opts()], [to_idf()], [destep_audit()]
#' @examples
#' destep_hvac_opts()
#' destep_hvac_opts(
#'     supply_fan_delta_pressure_pa = 800,
#'     return_fan_delta_pressure_pa = 400
#' )
#' @export
destep_hvac_opts <- function(
    ...,
    supply_fan_total_efficiency = NULL,
    supply_fan_delta_pressure_pa = NULL,
    supply_fan_motor_efficiency = NULL,
    supply_fan_motor_in_air_fraction = NULL,
    supply_fan_power_coefficient_1 = NULL,
    supply_fan_power_coefficient_2 = NULL,
    supply_fan_power_coefficient_3 = NULL,
    supply_fan_power_coefficient_4 = NULL,
    supply_fan_power_coefficient_5 = NULL,
    return_fan_total_efficiency = NULL,
    return_fan_delta_pressure_pa = NULL,
    return_fan_motor_efficiency = NULL,
    return_fan_motor_in_air_fraction = NULL,
    return_fan_power_coefficient_1 = NULL,
    return_fan_power_coefficient_2 = NULL,
    return_fan_power_coefficient_3 = NULL,
    return_fan_power_coefficient_4 = NULL,
    return_fan_power_coefficient_5 = NULL,
    zone_exhaust_fan_total_efficiency = NULL,
    zone_exhaust_fan_pressure_rise_pa = NULL,
    heating_coil_rated_air_water_convection_ratio = NULL,
    zone_outdoor_air_flow_m3_s = NULL
) {
    dots <- list(...)
    if (length(dots) > 0L) {
        spec <- hvac__option_spec()
        dot_names <- names(dots)
        bad_forbidden <- if (!is.null(dot_names)) {
            intersect(dot_names, spec$forbidden)
        } else {
            character()
        }
        if (length(bad_forbidden) > 0L) {
            abort(
                paste(
                    "Source HVAC topology and water schedules cannot be overridden with:",
                    paste(bad_forbidden, collapse = ", ")
                ),
                class = "destep_conflicting_hvac_equipment_option"
            )
        }
        abort(
            "Unknown or unnamed HVAC options. Use full argument names in destep_hvac_opts().",
            class = "destep_invalid_options"
        )
    }

    raw <- list(
        supply_fan_total_efficiency = supply_fan_total_efficiency,
        supply_fan_delta_pressure_pa = supply_fan_delta_pressure_pa,
        supply_fan_motor_efficiency = supply_fan_motor_efficiency,
        supply_fan_motor_in_air_fraction = supply_fan_motor_in_air_fraction,
        supply_fan_power_coefficient_1 = supply_fan_power_coefficient_1,
        supply_fan_power_coefficient_2 = supply_fan_power_coefficient_2,
        supply_fan_power_coefficient_3 = supply_fan_power_coefficient_3,
        supply_fan_power_coefficient_4 = supply_fan_power_coefficient_4,
        supply_fan_power_coefficient_5 = supply_fan_power_coefficient_5,
        return_fan_total_efficiency = return_fan_total_efficiency,
        return_fan_delta_pressure_pa = return_fan_delta_pressure_pa,
        return_fan_motor_efficiency = return_fan_motor_efficiency,
        return_fan_motor_in_air_fraction = return_fan_motor_in_air_fraction,
        return_fan_power_coefficient_1 = return_fan_power_coefficient_1,
        return_fan_power_coefficient_2 = return_fan_power_coefficient_2,
        return_fan_power_coefficient_3 = return_fan_power_coefficient_3,
        return_fan_power_coefficient_4 = return_fan_power_coefficient_4,
        return_fan_power_coefficient_5 = return_fan_power_coefficient_5,
        zone_exhaust_fan_total_efficiency = zone_exhaust_fan_total_efficiency,
        zone_exhaust_fan_pressure_rise_pa = zone_exhaust_fan_pressure_rise_pa,
        heating_coil_rated_air_water_convection_ratio = heating_coil_rated_air_water_convection_ratio,
        zone_outdoor_air_flow_m3_s = zone_outdoor_air_flow_m3_s
    )
    overrides <- raw[!vapply(raw, is.null, logical(1L))]
    if (length(overrides) == 0L) {
        overrides <- list()
    } else {
        hvac__validate_option_overrides(overrides)
    }
    structure(overrides, class = "destep_hvac_options")
}

#' @rdname destep_hvac_opts
#' @param x A `destep_hvac_options` object returned by [destep_hvac_opts()].
#' @export
print.destep_hvac_options <- function(x, ...) {
    cat("<destep_hvac_options>\n")
    if (length(x) == 0L) {
        cat("  (no overrides; target representation defaults apply)\n")
        return(invisible(x))
    }
    nms <- names(x)
    for (i in seq_along(x)) {
        val <- x[[i]]
        formatted <- if (length(val) == 1L && is.null(names(val))) {
            format(val)
        } else if (!is.null(names(val))) {
            paste(
                sprintf("%s=%s", names(val), format(val)),
                collapse = ", "
            )
        } else {
            paste(format(val), collapse = ", ")
        }
        cat(sprintf("  %s: %s\n", nms[[i]], formatted))
    }
    invisible(x)
}

# List target representation fields common to all supported physical HVAC paths
# (single-zone CAV, multizone CAV, and multizone VAV). All receive defaults
# internally; this list is not a required user-input contract.
hvac__common_required_options <- function() {
    spec <- hvac__option_spec()
    setdiff(spec$scalar_fields, spec$vav_only_fields)
}

# List numeric target-representation fields validated for each supported HVAC
# path. Hardcoded template coil labels (HotWater/ChilledWater/None) are fixed
# internally and forbidden as user overrides, so they are excluded here.
hvac__required_options <- function(
    path = c("single_zone_cav", "multizone_cav", "multizone_vav")
) {
    path <- match.arg(path)
    required <- hvac__common_required_options()
    if (path == "multizone_vav") {
        c(required, hvac__option_spec()$vav_only_fields)
    } else if (path == "single_zone_cav") {
        c(
            required,
            "cooling_coil_design_setpoint_c",
            "heating_coil_design_setpoint_c"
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
        system <- data.table::copy(source$system)
        data.table::set(
            system,
            1L,
            "cooling_design_supply_temperature_c",
            supply_bounds[[1L]]
        )
        data.table::set(
            system,
            1L,
            "heating_design_supply_temperature_c",
            supply_bounds[[2L]]
        )
        source$system <- system
    }

    hvac__assert_heater_source(
        source$system$source_heater_id[[1L]],
        source$system$ac_system_id[[1L]]
    )
    # AHU reheat is a central component, not permission for zone reheat.
    # Stop until that separate component has an independently verified mapping.
    hvac__assert_no_central_reheat(
        source$system$source_reheat_type[[1L]],
        system_id = source$system$ac_system_id[[1L]]
    )
    hvac__validate_options(effective, path)

    if (path == "single_zone_cav") {
        zones <- data.table::copy(source$zones)
        data.table::set(
            zones,
            NULL,
            "outdoor_air_flow_m3_s",
            source$system$outdoor_air_flow_m3_s[[1L]]
        )
        data.table::set(
            zones,
            NULL,
            "outdoor_air_allocation_origin",
            "source_single_zone_system_total"
        )
        source$zones <- zones
    } else {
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
# not inferred DeST fan powers or source equipment ratings. Pre-validated
# destep_hvac_options objects skip redundant mid-pipeline re-validation.
hvac__boundary_options <- function(dest, overrides = NULL) {
    selected <- hvac__read_model_plant(dest)
    if (any(vapply(selected, nrow, integer(1L)) > 0L)) {
        abort(
            "Selected source plant needs a verified ownership and equipment mapping; it cannot be replaced by a prescribed water boundary.",
            class = "destep_unsupported_hvac_plant_mapping"
        )
    }
    if (is.null(overrides)) {
        overrides <- structure(list(), class = "destep_hvac_options")
    } else if (!inherits(overrides, "destep_hvac_options")) {
        hvac__validate_option_overrides(overrides)
        overrides <- structure(overrides, class = "destep_hvac_options")
    }
    list(overrides = overrides, water_boundary = TRUE)
}

# Evaluate source AHU fan-power mapping eligibility independently for one fan
# side ("supply" or "return"). Eligible only when AHURES = 0 (no active duct
# network), source fan power is finite and >= 0, and either power == 0 or the
# corresponding design airflow is strictly positive (guarding 100% OA zero
# return flow against Inf/NaN pressure rise).
hvac__source_fan_power_plan <- function(system, side = c("supply", "return")) {
    side <- match.arg(side)
    if (!is.data.frame(system) || nrow(system) < 1L) {
        return(list(
            eligible = FALSE,
            power_w = NA_real_,
            flow_m3_s = NA_real_
        ))
    }
    has_duct_network <- "source_ahu_has_duct_network" %in%
        names(system) &&
        isTRUE(system$source_ahu_has_duct_network[[1L]])
    power_col <- if (side == "supply") {
        "source_supply_fan_power_w"
    } else {
        "source_return_fan_power_w"
    }
    flow_col <- if (side == "supply") {
        "maximum_supply_flow_m3_s"
    } else {
        "return_air_capacity_m3_s"
    }
    power_w <- if (power_col %in% names(system)) {
        as.numeric(system[[power_col]][[1L]])
    } else {
        NA_real_
    }
    flow_m3_s <- if (flow_col %in% names(system)) {
        as.numeric(system[[flow_col]][[1L]])
    } else {
        NA_real_
    }
    has_power <- length(power_w) == 1L &&
        is.finite(power_w) &&
        power_w >= 0
    has_positive_flow <- length(flow_m3_s) == 1L &&
        is.finite(flow_m3_s) &&
        flow_m3_s > 0
    eligible <- !has_duct_network &&
        has_power &&
        (power_w == 0 || has_positive_flow)
    list(
        eligible = eligible,
        power_w = power_w,
        flow_m3_s = flow_m3_s
    )
}

# Return the option keys populated from source AHU fan power for one fan side
# ("supply" or "return"), adding the five VAV part-load coefficients when
# `variable` is TRUE. Shared by option resolution and audit provenance.
hvac__source_fan_power_side_keys <- function(side, variable = FALSE) {
    c(
        paste0(side, "_fan_delta_pressure_pa"),
        paste0(side, "_fan_motor_efficiency"),
        paste0(side, "_fan_motor_in_air_fraction"),
        if (isTRUE(variable)) {
            paste0(side, "_fan_power_coefficient_", seq_len(5L))
        }
    )
}

# List option keys derived from source AHU_POWER_OF_* properties under source
# AHU fan-power mapping for one system and path, shared by option resolution
# and audit provenance.
hvac__source_fan_power_keys <- function(system, path) {
    variable <- identical(path, "multizone_vav")
    sides <- c("supply", "return")
    chunks <- vector("list", 2L)
    for (i in seq_along(sides)) {
        side <- sides[[i]]
        if (hvac__source_fan_power_plan(system, side)$eligible) {
            chunks[[i]] <- hvac__source_fan_power_side_keys(side, variable)
        }
    }
    keys <- unlist(chunks, use.names = FALSE)
    if (is.null(keys)) character() else keys
}

# Resolve defaults per system: a CAV system must not inherit VAV fan pressure
# or VAV fan power coefficients. Under source AHU fan-power mapping (AHURES = 0
# with finite source AHU fan power), each fan side maps its source power
# independently to exact pressure rise with motor_efficiency = 1,
# motor_in_air_fraction = 0, and constant VAV curve [1, 0, 0, 0, 0]; absent or
# guarded sides retain target defaults and cubic VFD [0, 0, 0, 1, 0] on VAV.
# Pre-validated destep_hvac_options objects skip redundant mid-pipeline
# re-validation.
hvac__boundary_system_options <- function(source, path, overrides = list()) {
    if (is.null(overrides)) {
        overrides <- list()
    } else if (!inherits(overrides, "destep_hvac_options")) {
        hvac__validate_option_overrides(overrides)
    }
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
        zone_exhaust_fan_total_efficiency = 0.7,
        zone_exhaust_fan_pressure_rise_pa = 0,
        heating_coil_rated_air_water_convection_ratio = 0.5
    )
    if (variable) {
        defaults <- c(
            defaults,
            list(
                supply_fan_power_coefficient_1 = 0,
                supply_fan_power_coefficient_2 = 0,
                supply_fan_power_coefficient_3 = 0,
                supply_fan_power_coefficient_4 = 1,
                supply_fan_power_coefficient_5 = 0,
                return_fan_power_coefficient_1 = 0,
                return_fan_power_coefficient_2 = 0,
                return_fan_power_coefficient_3 = 0,
                return_fan_power_coefficient_4 = 1,
                return_fan_power_coefficient_5 = 0
            )
        )
    }
    # Drop overrides that do not apply to this system's path so CAV systems
    # never carry unused VAV fan coefficients (and single-zone CAV never
    # carries multizone outdoor-air allocations) in effective options.
    applied_overrides <- unclass(overrides)
    if (length(applied_overrides) > 0L) {
        spec <- hvac__option_spec()
        drop_keys <- character()
        if (!variable) {
            drop_keys <- c(drop_keys, spec$vav_only_fields)
        }
        if (path == "single_zone_cav") {
            drop_keys <- c(drop_keys, spec$allocation_field)
        }
        if (length(drop_keys) > 0L) {
            applied_overrides <- applied_overrides[setdiff(
                names(applied_overrides),
                drop_keys
            )]
        }
    }
    # Apply source AHU fan-power mapping independently per fan side using the
    # effective total efficiency (respecting any user efficiency override so
    # design fan power matches source power unless the user also overrides
    # delta_pressure_pa).
    sys <- if (is.list(source)) source$system else NULL
    for (side in c("supply", "return")) {
        fan_plan <- hvac__source_fan_power_plan(sys, side)
        if (!fan_plan$eligible) {
            next
        }
        eff_key <- paste0(side, "_fan_total_efficiency")
        eff <- if (eff_key %in% names(applied_overrides)) {
            applied_overrides[[eff_key]]
        } else {
            defaults[[eff_key]]
        }
        dp <- if (fan_plan$power_w == 0) {
            0
        } else {
            fan_plan$power_w * eff / fan_plan$flow_m3_s
        }
        side_keys <- hvac__source_fan_power_side_keys(side, variable)
        side_vals <- if (variable) {
            list(dp, 1, 0, 1, 0, 0, 0, 0)
        } else {
            list(dp, 1, 0)
        }
        defaults[side_keys] <- side_vals
    }
    effective <- utils::modifyList(defaults, applied_overrides)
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
