# Canonical EMS identifier prefix for AC startup-tolerance state controls.
STATE_CONTROLS_AC_STARTUP_PREFIX <- "DeST_AC_Startup_"

# Return a typed 0-row audit table for thermostat startup-tolerance diagnostics.
state_controls__empty_tolerance_audit <- function() {
    data.table::data.table(
        zone_name = character(),
        status = character(),
        reason = character(),
        ac_schedule = character(),
        ac_t_min_schedule = character(),
        ac_t_max_schedule = character(),
        ems_prefix = character(),
        availability_schedule = character(),
        coupled_ventilation = logical()
    )
}

# Build explicit target-state control EMS objects using structured conversion
# facts passed directly from upstream converters. Consumes no source simulation
# results, performs zero in-place IDF mutation, and returns an explicit
# conv__result(objects/records, facts, audit) ready for unified conv__commit_outputs().
state_controls__apply <- function(model, options, facts, compile = TRUE) {
    checkmate::assert_flag(compile)
    options <- conv__resolve_options(options)
    if (is.null(facts) || !is.list(facts)) {
        abort(
            "'facts' must be a structured list of conversion facts.",
            class = "destep_invalid_argument"
        )
    }
    hvac_mode <- if (is.list(facts$hvac)) {
        facts$hvac$resolved
    } else {
        facts$hvac
    }

    people_res <- if (options$occupant_sensible == "temperature_feedback") {
        state_controls__people(facts$people)
    } else {
        list(
            records = NULL,
            registers = list(),
            ems_provenance = ems__empty_provenance()
        )
    }

    if (
        options$ventilation_control == "target_prediction" &&
            !identical(hvac_mode, "ideal_loads")
    ) {
        abort(
            "target_prediction currently requires hvac = 'ideal_loads'.",
            class = "destep_unsupported_state_control"
        )
    }
    if (
        options$thermostat_tolerance == "dest_startup" &&
            !identical(hvac_mode, "ideal_loads")
    ) {
        abort(
            "dest_startup thermostat tolerance currently requires hvac = 'ideal_loads'.",
            class = "destep_unsupported_state_control"
        )
    }

    tolerance_plan <- if (options$thermostat_tolerance == "dest_startup") {
        state_controls__plan_tolerance(facts)
    } else {
        list(
            active = NULL,
            audit_table = state_controls__empty_tolerance_audit()
        )
    }

    prediction_res <- list(
        records = NULL,
        registers = list(),
        coupled_zones = character(),
        coupled_vent_prefixes = stats::setNames(character(), character()),
        ems_provenance = ems__empty_provenance()
    )
    if (options$ventilation_control == "target_prediction") {
        prediction_res <- state_controls__ventilation(
            model,
            facts,
            tolerance_active = tolerance_plan$active
        )
        if (length(prediction_res$registers) > 0L) {
            warn(
                "Standalone target-state natural ventilation uses one-zone-step-lagged non-air drivers; it is not DeST coupled-solver control and annual improvement is not guaranteed.",
                class = "destep_approximate_ventilation_control"
            )
        }
    }

    tolerance_res <- if (options$thermostat_tolerance == "dest_startup") {
        state_controls__ac_startup(
            facts,
            tolerance_plan = tolerance_plan,
            coupled_zones = prediction_res$coupled_zones,
            coupled_vent_prefixes = prediction_res$coupled_vent_prefixes,
            ventilation_density = options$ventilation_density
        )
    } else {
        list(
            records = NULL,
            audit_table = state_controls__empty_tolerance_audit(),
            ideal_loads_availability = data.table::data.table(
                object_name = character(),
                schedule_name = character()
            ),
            ems_provenance = ems__empty_provenance()
        )
    }

    record_list <- list(
        people = people_res$records,
        thermostat_tolerance = tolerance_res$records,
        ventilation = prediction_res$records
    )
    audit <- list(
        ventilation_density = options$ventilation_density,
        occupant_sensible = options$occupant_sensible,
        ventilation_control = options$ventilation_control,
        thermostat_tolerance = tolerance_res$audit_table,
        people = people_res$registers,
        ventilation = prediction_res$registers,
        ems_provenance = ems__combine_provenance(
            people_res$ems_provenance,
            tolerance_res$ems_provenance,
            prediction_res$ems_provenance
        ),
        source_results_consumed = FALSE,
        prediction_site_policy = if (length(prediction_res$registers) > 0L) {
            "source_location_retained_including_elevation"
        } else {
            "EnergyPlus_location_policy"
        },
        limitations = c(
            "People moisture remains nominal",
            "Target hourly endpoint is last zone-step mean",
            "Ventilation non-air drivers lag one zone step",
            "No native coupled-network prediction or mode equivalence"
        )
    )
    out_facts <- list(
        ideal_loads_availability = tolerance_res$ideal_loads_availability
    )
    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = out_facts,
            audit = audit
        ))
    }
    # Compile people-feedback, startup-tolerance, and ventilation-prediction EMS
    # records in one batched conv__load() pass instead of expanding separately.
    objects <- conv__compile_records(model, record_list)
    conv__result(objects = objects, facts = out_facts, audit = audit)
}

# Build actuated activity schedules and EMS feedback loops from structured
# people_records, consuming `people_records$activity_schedule_name` as the
# authoritative schedule contract emitted upfront by internal_gains__convert().
# Multiple People records sharing the same schedule name (e.g. minimum and
# scheduled slots in one room) share one feedback loop after validating they
# agree on zone_name and activity_level.
state_controls__people <- function(people_records) {
    if (is.null(people_records) || nrow(people_records) == 0L) {
        return(list(
            records = NULL,
            registers = list(),
            ems_provenance = ems__empty_provenance()
        ))
    }

    zone_names <- as.character(people_records$zone_name)
    sensible_fractions <- as.numeric(people_records$sensible_heat_fraction)
    levels <- as.numeric(people_records$activity_level)
    sched_names <- if ("activity_schedule_name" %in% names(people_records)) {
        as.character(people_records$activity_schedule_name)
    } else {
        rep.int(NA_character_, nrow(people_records))
    }
    if (
        any(
            !is.finite(sensible_fractions) |
                sensible_fractions != 1 |
                !is.finite(levels) |
                is.na(zone_names) |
                !nzchar(zone_names) |
                is.na(sched_names) |
                !nzchar(sched_names)
        )
    ) {
        abort(
            "Temperature feedback requires generated sensible-only People with constant nominal activity and valid activity schedule names.",
            class = "destep_unsupported_state_control"
        )
    }

    # Deduplicate by the authoritative emitted schedule name in first-appearance
    # order, verifying that every slot bound to the same schedule agrees on its
    # zone and nominal activity level.
    keep <- collapse::whichv(collapse::fduplicated(sched_names), FALSE)
    first_match <- collapse::fmatch(sched_names, sched_names[keep])
    ref_idx <- keep[first_match]
    if (
        any(zone_names != zone_names[ref_idx]) ||
            any(levels != levels[ref_idx])
    ) {
        abort(
            "Temperature feedback activity schedule names must map consistently to one zone and nominal activity level.",
            class = "destep_unsupported_state_control"
        )
    }

    n_unique <- length(keep)
    registers <- vector("list", n_unique)
    spec_chunks <- vector("list", n_unique)
    prov_chunks <- vector("list", n_unique)
    default_pattern <- paste0(
        "^",
        EP_EMS_PREFIXES$people_feedback,
        "[0-9]+_Activity$"
    )
    used_prefixes <- character(n_unique)
    next_fallback <- 1L

    for (k in seq_len(n_unique)) {
        idx <- keep[[k]]
        zone_name <- zone_names[[idx]]
        level <- levels[[idx]]
        activity <- sched_names[[idx]]
        if (grepl(default_pattern, activity)) {
            prefix <- base::sub("_Activity$", "", activity)
        } else {
            repeat {
                candidate <- paste0(
                    EP_EMS_PREFIXES$people_feedback,
                    next_fallback
                )
                next_fallback <- next_fallback + 1L
                if (!candidate %in% used_prefixes) {
                    prefix <- candidate
                    break
                }
            }
        }
        used_prefixes[[k]] <- prefix
        sub <- function(text) ems__substitute_prefix(prefix, text)
        prog_names <- sub(c("P_Init", "P_Begin", "P_End"))
        spec_chunks[[k]] <- list(
            `Schedule:Constant` = list(
                name = activity,
                schedule_type_limits_name = NULL,
                hourly_value = level
            ),
            `EnergyManagementSystem:Sensor` = list(
                name = sub("P_T"),
                output_variable_or_output_meter_index_key_name = zone_name,
                output_variable_or_output_meter_name = "Zone Mean Air Temperature"
            ),
            `EnergyManagementSystem:GlobalVariable` = list(
                variables = sub("P_Last")
            ),
            `EnergyManagementSystem:Actuator` = list(
                name = sub("P_Activity"),
                actuated_component_unique_name = activity,
                actuated_component_type = "Schedule:Constant",
                actuated_component_control_type = "Schedule Value"
            ),
            `EnergyManagementSystem:Program` = list(
                name = prog_names[[1L]],
                lines = sub("SET P_Last = 26")
            ),
            `EnergyManagementSystem:Program` = list(
                name = prog_names[[2L]],
                lines = c(
                    "IF TimeStepNum == 1",
                    sub(sprintf(
                        "SET P_Activity = @MAX 0 (%.17g + 5.536 * (26 - P_Last))",
                        level
                    )),
                    "ENDIF"
                )
            ),
            `EnergyManagementSystem:Program` = list(
                name = prog_names[[3L]],
                lines = sub("SET P_Last = P_T")
            ),
            `EnergyManagementSystem:ProgramCallingManager` = list(
                name = sub("P_Init_Manager"),
                energyplus_model_calling_point = "BeginNewEnvironment",
                programs = prog_names[[1L]]
            ),
            `EnergyManagementSystem:ProgramCallingManager` = list(
                name = sub("P_Begin_Manager"),
                energyplus_model_calling_point = "BeginZoneTimestepBeforeInitHeatBalance",
                programs = prog_names[[2L]]
            ),
            `EnergyManagementSystem:ProgramCallingManager` = list(
                name = sub("P_End_Manager"),
                energyplus_model_calling_point = "EndOfZoneTimestepAfterZoneReporting",
                programs = prog_names[[3L]]
            )
        )
        prov_chunks[[k]] <- data.table::data.table(
            program = prog_names,
            purpose = rep.int("people_sensible_temperature_feedback", 3L),
            requirement = rep.int(
                "selected_target_state_approximation",
                3L
            ),
            zone_name = rep.int(zone_name, 3L),
            object_name = rep.int(activity, 3L)
        )
        registers[[k]] <- list(
            zone = zone_name,
            nominal_W_person = level,
            schedule = activity
        )
    }

    specs <- unlist(spec_chunks, recursive = FALSE)
    records <- ems__compile_records(specs)

    list(
        records = records,
        registers = registers,
        ems_provenance = do.call(ems__combine_provenance, prov_chunks)
    )
}

# Verify that non-default EnergyPlus air-balance classes (if present on the
# target model) still satisfy the ThirdOrder single-node assumptions required
# by target_prediction. Uses only public eplusr queries and skips absent classes.
state_controls__assert_prediction_physics <- function(model) {
    present <- model$class_name()
    if ("ZoneAirHeatBalanceAlgorithm" %in% present) {
        tab <- model$to_table(class = "ZoneAirHeatBalanceAlgorithm")
        alg <- tab$value[tolower(tab$field) == "algorithm"]
        if (length(alg) > 0L && any(alg != "ThirdOrderBackwardDifference")) {
            abort(
                "target_prediction requires ThirdOrderBackwardDifference.",
                class = "destep_unsupported_state_control"
            )
        }
    }
    if ("RoomAirModelType" %in% present) {
        tab <- model$to_table(class = "RoomAirModelType")
        air <- tab$value[tolower(tab$field) == "room-air modeling type"]
        if (length(air) > 0L && any(air != "Mixing")) {
            abort(
                "target_prediction requires well-mixed room air.",
                class = "destep_unsupported_state_control"
            )
        }
    }
    if ("ZoneCapacitanceMultiplier:ResearchSpecial" %in% present) {
        tab <- model$to_table(
            class = "ZoneCapacitanceMultiplier:ResearchSpecial"
        )
        mult <- tab$value[
            tolower(tab$field) == "temperature capacity multiplier"
        ]
        mult_num <- suppressWarnings(as.numeric(mult))
        if (any(is.finite(mult_num) & mult_num != 1)) {
            abort(
                "target_prediction currently requires unit sensible air capacitance multiplier.",
                class = "destep_unsupported_state_control"
            )
        }
    }
    invisible(TRUE)
}

# Reconstruct the ThirdOrder free-air prediction from the target's own full
# predictor and three completed zone-average temperatures using structured
# conversion facts. K/S retain a one zone-step delay; no DeST temperatures,
# loads, decisions or fitted factors enter generated controls. When active
# AC startup tolerance rows are supplied in `tolerance_active`, coupled zones
# relax the daytime unstarted ceiling to AC_T_MAX and nighttime lower bound to
# min(SET_T_MIN, AC_T_MIN) while sharing one predictor and calling-manager
# sequence.
state_controls__ventilation <- function(
    model,
    facts,
    tolerance_active = NULL
) {
    vents <- facts$ventilation
    if (is.null(vents) || nrow(vents) == 0L) {
        return(list(
            records = NULL,
            registers = list(),
            coupled_zones = character(),
            ems_provenance = ems__empty_provenance()
        ))
    }

    supp_idx <- collapse::whichv(vents$role, "range_supplement")
    if (length(supp_idx) == 0L) {
        return(list(
            records = NULL,
            registers = list(),
            coupled_zones = character(),
            ems_provenance = ems__empty_provenance()
        ))
    }
    supplements <- collapse::ss(vents, supp_idx)

    base_idx <- collapse::whichv(vents$role, "base")
    base_by_zone <- if (length(base_idx) > 0L) {
        base_vents <- collapse::ss(vents, base_idx)
        collapse::rsplit(base_vents, base_vents$zone_name, sort = FALSE)
    } else {
        list()
    }

    state_controls__assert_prediction_physics(model)

    location <- facts$location
    if (
        is.null(location) ||
            !is.list(location) ||
            is.null(location$elevation) ||
            !is.finite(as.numeric(location$elevation))
    ) {
        abort(
            "target_prediction requires structured site location elevation.",
            class = "destep_unsupported_state_control"
        )
    }
    elevation <- as.numeric(location$elevation)
    standard_pressure <- if (
        !is.null(location$standard_pressure) &&
            is.finite(as.numeric(location$standard_pressure))
    ) {
        as.numeric(location$standard_pressure)
    } else {
        101325 * (1 - 2.25577e-5 * elevation)^5.2559
    }

    zones <- facts$zones
    zone_volumes <- if (!is.null(zones) && nrow(zones) > 0L) {
        zone_col <- if ("zone_name" %in% names(zones)) "zone_name" else "NAME"
        vol_col <- if ("volume" %in% names(zones)) "volume" else "VOLUME"
        stats::setNames(
            as.numeric(zones[[vol_col]]),
            as.character(zones[[zone_col]])
        )
    } else {
        numeric()
    }

    ideal <- facts$ideal_loads
    ideal_by_zone <- if (!is.null(ideal) && nrow(ideal) > 0L) {
        collapse::rsplit(ideal, ideal$zone_name, sort = FALSE)
    } else {
        list()
    }

    thermostats <- facts$thermostats
    thermostats_by_zone <- if (
        !is.null(thermostats) && nrow(thermostats) > 0L
    ) {
        collapse::rsplit(thermostats, thermostats$zone_name, sort = FALSE)
    } else {
        list()
    }

    n_supp <- nrow(supplements)
    spec_chunks <- vector("list", n_supp)
    prov_chunks <- vector("list", n_supp)
    registers <- vector("list", n_supp)
    tol_by_zone <- if (
        !is.null(tolerance_active) && nrow(tolerance_active) > 0L
    ) {
        stats::setNames(
            seq_len(nrow(tolerance_active)),
            as.character(tolerance_active$zone_name)
        )
    } else {
        integer()
    }
    coupled_zone_vec <- rep(NA_character_, n_supp)
    coupled_prefix_vec <- rep(NA_character_, n_supp)

    for (i in seq_len(n_supp)) {
        vent_name <- as.character(supplements$object_name[[i]])
        zone <- as.character(supplements$zone_name[[i]])
        volume <- unname(zone_volumes[zone])
        system <- ideal_by_zone[[zone]]
        control <- thermostats_by_zone[[zone]]

        if (
            is.null(system) ||
                nrow(system) != 1L ||
                is.null(control) ||
                nrow(control) != 1L ||
                length(volume) != 1L ||
                !is.finite(volume)
        ) {
            abort(
                "Cannot resolve prediction zone controls.",
                class = "destep_unsupported_state_control"
            )
        }

        heat_sched <- as.character(control$heating_schedule[[1L]])
        cool_sched <- as.character(control$cooling_schedule[[1L]])
        if (
            is.na(heat_sched) ||
                !nzchar(heat_sched) ||
                is.na(cool_sched) ||
                !nzchar(cool_sched)
        ) {
            abort(
                "target_prediction requires ordinary DualSetpoint controls.",
                class = "destep_unsupported_state_control"
            )
        }
        avail_sched <- as.character(system$availability_schedule[[1L]])
        bound_sched <- as.character(supplements$schedule_name[[i]])

        prefix <- paste0(EP_EMS_PREFIXES$vent_predict, i)
        sub <- function(text) ems__substitute_prefix(prefix, text)
        base <- base_by_zone[[zone]]
        tol_pos <- unname(tol_by_zone[zone])
        tol_row <- if (
            length(tol_pos) == 1L &&
                !is.na(tol_pos) &&
                !(zone %in% coupled_zone_vec)
        ) {
            coupled_zone_vec[[i]] <- zone
            coupled_prefix_vec[[i]] <- prefix
            tolerance_active[tol_pos]
        } else {
            NULL
        }
        has_tol <- !is.null(tol_row)
        tol_sub <- if (has_tol) {
            tol_prefix <- tol_row$ems_prefix[[1L]]
            function(text) {
                ems__substitute_prefix(tol_prefix, text, placeholder = "TOL_")
            }
        }

        sensors <- list(
            Tin = c(zone, "Zone Air Temperature"),
            Tav = c(zone, "Zone Mean Air Temperature"),
            Win = c(zone, "Zone Air Humidity Ratio"),
            Tout = c(zone, "Zone Outdoor Air Drybulb Temperature"),
            Wout = c("Environment", "Site Outdoor Air Humidity Ratio"),
            Pressure = c("Environment", "Site Outdoor Air Barometric Pressure"),
            Heat = c(heat_sched, "Schedule Value"),
            Cool = c(cool_sched, "Schedule Value"),
            Available = c(avail_sched, "Schedule Value"),
            Bound = c(bound_sched, "Schedule Value"),
            Qh = c(
                zone,
                "Zone Predicted Sensible Load to Heating Setpoint Heat Transfer Rate"
            ),
            Qc = c(
                zone,
                "Zone Predicted Sensible Load to Cooling Setpoint Heat Transfer Rate"
            ),
            Demand = c(
                zone,
                "Zone Predicted Sensible Load to Setpoint Heat Transfer Rate"
            ),
            ActualHeat = c(
                zone,
                "Zone Thermostat Heating Setpoint Temperature"
            ),
            ActualCool = c(zone, "Zone Thermostat Cooling Setpoint Temperature")
        )
        globals <- c(
            "T1",
            "T2",
            "T3",
            "Count",
            "K",
            "S",
            "Ready",
            "Mode",
            "Active",
            "Step",
            "Seen",
            "Base",
            "Limit",
            "Cv",
            "C",
            "History",
            "A",
            "B",
            "Plo",
            "Phi",
            "Target",
            "Flow",
            "D",
            "BB"
        )
        sensor_specs <- stats::setNames(
            lapply(names(sensors), function(n) {
                list(
                    name = sub(paste0("P_", n)),
                    output_variable_or_output_meter_index_key_name = sensors[[
                        n
                    ]][[1L]],
                    output_variable_or_output_meter_name = sensors[[n]][[2L]]
                )
            }),
            rep("EnergyManagementSystem:Sensor", length(sensors))
        )
        header_specs <- list(
            `EnergyManagementSystem:GlobalVariable` = list(
                variables = sub(paste0("P_", globals))
            ),
            `EnergyManagementSystem:Actuator` = list(
                name = sub("P_FlowAct"),
                actuated_component_unique_name = vent_name,
                actuated_component_type = "Zone Ventilation",
                actuated_component_control_type = "Air Exchange Flow Rate"
            )
        )
        init <- sub(paste0("SET P_", globals, " = 0"))

        n_base <- if (is.null(base)) 0L else nrow(base)
        base_sensors <- vector("list", n_base)
        base_lines <- character(n_base)
        for (b in seq_len(n_base)) {
            method <- as.character(base$design_flow_rate_calculation_method[[
                b
            ]])
            if (!identical(method, "AirChanges/Hour")) {
                abort(
                    "Prediction supports generated ACH base flows only.",
                    class = "destep_unsupported_state_control"
                )
            }
            sensor <- sub(paste0("P_BaseSch", b))
            base_sensors[[b]] <- list(
                name = sensor,
                output_variable_or_output_meter_index_key_name = as.character(
                    base$schedule_name[[b]]
                ),
                output_variable_or_output_meter_name = "Schedule Value"
            )
            base_ach <- as.numeric(base$air_changes_per_hour[[b]])
            base_lines[[b]] <- sprintf(
                "SET P_Base = P_Base + %.17g * %s",
                volume * base_ach / 3600,
                sensor
            )
        }
        names(base_sensors) <- rep(
            "EnergyManagementSystem:Sensor",
            length(base_sensors)
        )
        supplement_ach <- as.numeric(supplements$air_changes_per_hour[[i]])

        begin <- if (has_tol) {
            tol_sub(sub(c(
                "SET P_Step = P_Step + 1",
                "SET P_Flow = 0",
                "SET P_Base = 0",
                base_lines,
                sprintf(
                    "SET P_Limit = %.17g * P_Bound",
                    volume * supplement_ach / 3600
                ),
                sprintf(
                    "SET P_RhoStd = @RhoAirFnPbTdbW %.17g 20 0",
                    standard_pressure
                ),
                "SET P_WoutCp = @MAX P_Wout 0.00001",
                "SET P_Cv = (1004.84 + 1858.95 * P_WoutCp) * P_RhoStd",
                "SET P_RhoRoom = @RhoAirFnPbTdbW P_Pressure P_Tin P_Win",
                "SET P_WinCp = @MAX P_Win 0.00001",
                "SET P_CpRoom = 1004.84 + 1858.95 * P_WinCp",
                sprintf(
                    "SET P_C = %.17g * P_RhoRoom * P_CpRoom / (ZoneTimeStep * 3600)",
                    volume
                ),
                "SET P_History = 3 * P_T1 - 1.5 * P_T2 + P_T3 / 3",
                "SET P_Target = (3 * P_Heat + P_Cool) / 4",
                # Keep the startup latch enabled during EnergyPlus warmup whenever
                # AC is scheduled available so repeated Jan 1 warmup days cannot
                # oscillate 0 <-> 1; all simulated run-period hours (WarmupFlag == 0)
                # preserve the full hysteresis rule.
                "IF P_Available <= 0.5",
                "SET P_Active = 0",
                "SET TOL_AcOn = 0",
                "ELSEIF WarmupFlag > 0.5",
                "SET TOL_AcOn = 1",
                "ENDIF",
                "SET P_Gate = 0",
                "SET P_A = 0",
                "IF (P_Ready == 1) && (P_Count >= 3)",
                "SET P_A = 11 * P_C / 6 + P_K + P_Cv * P_Base",
                "SET P_B = P_C * P_History + P_S + P_Cv * P_Base * P_Tout",
                "IF P_A > 0",
                "SET P_Plo = P_B / P_A",
                "IF (P_Cool > P_Heat) && (P_Limit > 0)",
                "SET P_Phi = (P_B + P_Cv * P_Limit * P_Tout) / (P_A + P_Cv * P_Limit)",
                "IF (P_Phi < P_Plo) && (P_Tout < P_Plo)",
                "SET P_Gate = 1",
                "ENDIF",
                "ENDIF",
                "ENDIF",
                "ENDIF",
                # Relax upper bound to AC_T_MAX when AC has not latched on and
                # gate nighttime AC-off free cooling on min(SET_T_MIN, AC_T_MIN)
                # via a local Erl variable (Erl forbids @MIN inline in IF) so
                # inverted startup tolerances (AC_T_MIN > SET_T_MIN) still flush.
                "IF (P_Gate == 1) && (P_A > 0)",
                "SET P_NightMin = @MIN P_Heat TOL_AcMin",
                "IF (P_Available <= 0.5) && (P_Tout >= P_NightMin)",
                "SET P_Flow = P_Limit",
                "ELSEIF P_Available > 0.5",
                "SET P_Upper = P_Cool",
                "IF TOL_AcOn == 0",
                "SET P_Upper = TOL_AcMax",
                "ENDIF",
                "SET P_Eligible = 0",
                "IF (TOL_AcOn == 1) && (((P_Mode == 1) && (P_Phi <= P_Upper)) || ((P_Active == 0) && (P_Plo >= P_Heat) && (P_Phi <= P_Upper)))",
                "SET P_Eligible = 1",
                "ELSEIF (TOL_AcOn == 0) && (P_Plo >= TOL_AcMin) && (P_Plo >= P_Heat) && (P_Phi <= P_Upper)",
                "SET P_Eligible = 1",
                "ENDIF",
                "SET P_TargetEff = @MIN P_Target P_Upper",
                "IF (P_Eligible == 1) && (P_TargetEff <= P_Phi)",
                "SET P_Flow = P_Limit",
                "ELSEIF (P_Eligible == 1) && (P_Tout <= P_Heat)",
                "SET P_Candidate = (P_TargetEff * P_A - P_B) / (P_Cv * (P_Tout - P_TargetEff))",
                "SET P_Flow = @MAX 0 P_Candidate",
                "SET P_Flow = @MIN P_Limit P_Flow",
                "ENDIF",
                "ENDIF",
                "ENDIF",
                "SET P_FlowAct = P_Flow"
            )))
        } else {
            sub(c(
                "SET P_Step = P_Step + 1",
                "SET P_Flow = 0",
                "SET P_Base = 0",
                base_lines,
                sprintf(
                    "SET P_Limit = %.17g * P_Bound",
                    volume * supplement_ach / 3600
                ),
                sprintf(
                    "SET P_RhoStd = @RhoAirFnPbTdbW %.17g 20 0",
                    standard_pressure
                ),
                # Use the verified psychrometric equation directly: older target
                # releases spell the Cp Erl function differently, and transition
                # does not rewrite a function embedded in a program string.
                "SET P_WoutCp = @MAX P_Wout 0.00001",
                "SET P_Cv = (1004.84 + 1858.95 * P_WoutCp) * P_RhoStd",
                "SET P_RhoRoom = @RhoAirFnPbTdbW P_Pressure P_Tin P_Win",
                "SET P_WinCp = @MAX P_Win 0.00001",
                "SET P_CpRoom = 1004.84 + 1858.95 * P_WinCp",
                sprintf(
                    "SET P_C = %.17g * P_RhoRoom * P_CpRoom / (ZoneTimeStep * 3600)",
                    volume
                ),
                "SET P_History = 3 * P_T1 - 1.5 * P_T2 + P_T3 / 3",
                "SET P_Target = (3 * P_Heat + P_Cool) / 4",
                "IF P_Available <= 0.5",
                "SET P_Active = 0",
                "ENDIF",
                "SET P_Gate = 0",
                "IF (P_Ready == 1) && (P_Count >= 3) && (P_Cool > P_Heat)",
                "SET P_A = 11 * P_C / 6 + P_K + P_Cv * P_Base",
                "SET P_B = P_C * P_History + P_S + P_Cv * P_Base * P_Tout",
                "IF (P_A > 0) && (P_Limit > 0)",
                "SET P_Plo = P_B / P_A",
                "SET P_Phi = (P_B + P_Cv * P_Limit * P_Tout) / (P_A + P_Cv * P_Limit)",
                "IF (P_Phi < P_Plo) && (P_Tout < P_Plo)",
                "SET P_Gate = 1",
                "ENDIF",
                "ENDIF",
                "ENDIF",
                # Flatten the eligibility checks: Erl limits IF nesting to five.
                "IF P_Gate == 1",
                "IF (P_Available <= 0.5) && (P_Tout >= P_Heat)",
                "SET P_Flow = P_Limit",
                "ELSEIF P_Available > 0.5",
                "SET P_Eligible = ((P_Mode == 1) && (P_Phi <= P_Cool)) || ((P_Active == 0) && (P_Plo >= P_Heat) && (P_Phi <= P_Cool))",
                "IF (P_Eligible == 1) && (P_Target <= P_Phi)",
                "SET P_Flow = P_Limit",
                "ELSEIF (P_Eligible == 1) && (P_Tout <= P_Heat)",
                "SET P_Candidate = (P_Target * P_A - P_B) / (P_Cv * (P_Tout - P_Target))",
                "SET P_Flow = @MAX 0 P_Candidate",
                "SET P_Flow = @MIN P_Limit P_Flow",
                "ENDIF",
                "ENDIF",
                "ENDIF",
                "SET P_FlowAct = P_Flow"
            ))
        }
        capture <- sub(c(
            "IF (SystemTimeStep == ZoneTimeStep) && (P_Seen <> P_Step)",
            "SET P_Seen = P_Step",
            "IF P_ActualCool > P_ActualHeat",
            "SET P_D = (P_Qc - P_Qh) / (P_ActualCool - P_ActualHeat)",
            "SET P_BB = P_D * P_ActualHeat - P_Qh",
            "IF (P_Count >= 3) && (P_D > 0)",
            "SET P_K = P_D - 11 * P_C / 6 - P_Cv * (P_Base + P_Flow)",
            "SET P_S = P_BB - P_C * P_History - P_Cv * (P_Base + P_Flow) * P_Tout",
            "SET P_Ready = 1",
            "ENDIF",
            "ENDIF",
            "ENDIF"
        ))
        end_ac_cond <- if (has_tol) {
            tol_sub("IF (P_Available > 0.5) && (TOL_AcOn > 0.5)")
        } else {
            "IF P_Available > 0.5"
        }
        end <- sub(c(
            "SET P_T3 = P_T2",
            "SET P_T2 = P_T1",
            "SET P_T1 = P_Tav",
            "SET P_Count = P_Count + 1",
            "SET P_Mode = 0",
            end_ac_cond,
            "IF P_Demand > 0",
            "SET P_Mode = 2",
            "ELSEIF P_Demand < 0",
            "SET P_Mode = 1",
            "ENDIF",
            "ENDIF",
            "IF (P_Available > 0.5) && (P_Flow > 0)",
            "SET P_Active = 0",
            "ENDIF",
            "IF P_Mode <> 0",
            "SET P_Active = 1",
            "ENDIF"
        ))
        programs <- list(
            Init = init,
            Begin = begin,
            Capture = capture,
            End = end
        )
        points <- c(
            Init = "BeginNewEnvironment",
            Begin = "BeginTimestepBeforePredictor",
            Capture = "AfterPredictorBeforeHVACManagers",
            End = "EndOfZoneTimestepAfterZoneReporting"
        )
        program_names <- names(programs)
        emitted_program_names <- sub(paste0("P_", program_names))
        program_specs <- vector("list", 2L * length(program_names))
        program_classes <- character(2L * length(program_names))
        for (j in seq_along(program_names)) {
            n <- program_names[[j]]
            program_classes[[2L * j - 1L]] <- "EnergyManagementSystem:Program"
            program_specs[[2L * j - 1L]] <- list(
                name = emitted_program_names[[j]],
                lines = programs[[n]]
            )
            called_progs <- if (has_tol && n %in% c("Init", "Begin")) {
                c(emitted_program_names[[j]], tol_sub(paste0("TOL_", n)))
            } else {
                emitted_program_names[[j]]
            }
            program_classes[[
                2L * j
            ]] <- "EnergyManagementSystem:ProgramCallingManager"
            program_specs[[2L * j]] <- list(
                name = sub(paste0("P_", n, "_Manager")),
                energyplus_model_calling_point = points[[n]],
                programs = called_progs
            )
        }
        names(program_specs) <- program_classes
        output_spec <- list(
            `EnergyManagementSystem:OutputVariable` = list(
                name = paste(prefix, "Supplement"),
                ems_variable_name = sub("P_Flow"),
                type_of_data_in_variable = "Averaged",
                update_frequency = "ZoneTimestep",
                ems_program_or_subroutine_name = NULL,
                units = "m3/s"
            )
        )
        spec_chunks[[i]] <- c(
            sensor_specs,
            header_specs,
            base_sensors,
            program_specs,
            output_spec
        )
        prov_chunks[[i]] <- data.table::data.table(
            program = emitted_program_names,
            purpose = rep.int(
                "natural_ventilation_target_prediction",
                length(emitted_program_names)
            ),
            requirement = rep.int(
                "selected_target_state_approximation",
                length(emitted_program_names)
            ),
            zone_name = rep.int(zone, length(emitted_program_names)),
            object_name = rep.int(vent_name, length(emitted_program_names))
        )
        registers[[i]] <- list(
            zone = zone,
            object = vent_name,
            prefix = prefix,
            volume_m3 = volume
        )
    }

    coupled_idx <- collapse::whichNA(coupled_zone_vec, invert = TRUE)
    coupled_zones <- coupled_zone_vec[coupled_idx]
    coupled_vent_prefixes <- stats::setNames(
        coupled_prefix_vec[coupled_idx],
        coupled_zones
    )

    specs <- unlist(spec_chunks, recursive = FALSE)
    records <- ems__compile_records(specs)
    list(
        records = records,
        registers = registers,
        coupled_zones = coupled_zones,
        coupled_vent_prefixes = coupled_vent_prefixes,
        ems_provenance = do.call(ems__combine_provenance, prov_chunks)
    )
}

# Plan per-zone EMS prefixes and IdealLoads availability actuator schedules for
# thermostat_tolerance = "dest_startup" upfront so coupled target_prediction
# ventilation and standalone startup tolerance reference identical identifiers.
state_controls__plan_tolerance <- function(facts) {
    tol <- facts$thermostat_tolerance
    if (is.null(tol) || nrow(tol) == 0L) {
        return(list(
            active = NULL,
            audit_table = state_controls__empty_tolerance_audit()
        ))
    }

    zones <- facts$zones
    zone_volumes <- if (!is.null(zones) && nrow(zones) > 0L) {
        zone_col <- if ("zone_name" %in% names(zones)) "zone_name" else "NAME"
        vol_col <- if ("volume" %in% names(zones)) "volume" else "VOLUME"
        stats::setNames(
            as.numeric(zones[[vol_col]]),
            as.character(zones[[zone_col]])
        )
    } else {
        numeric()
    }

    ideal <- facts$ideal_loads
    ideal_by_zone <- if (!is.null(ideal) && nrow(ideal) > 0L) {
        collapse::rsplit(ideal, ideal$zone_name, sort = FALSE)
    } else {
        list()
    }

    thermostats <- facts$thermostats
    thermostats_by_zone <- if (
        !is.null(thermostats) && nrow(thermostats) > 0L
    ) {
        collapse::rsplit(thermostats, thermostats$zone_name, sort = FALSE)
    } else {
        list()
    }

    n <- nrow(tol)
    statuses <- as.character(tol$tolerance_status)
    active_idx <- collapse::whichv(statuses, "active")

    ems_prefixes <- rep(NA_character_, n)
    avail_scheds <- rep(NA_character_, n)
    ideal_objects <- rep(NA_character_, n)
    ideal_avails <- rep(NA_character_, n)
    volumes <- rep(NA_real_, n)

    if (length(active_idx) > 0L) {
        existing_scheds <- unique(c(
            as.character(tol$ac_schedule),
            as.character(tol$heating_schedule),
            as.character(tol$cooling_schedule),
            as.character(tol$ac_t_min_schedule),
            as.character(tol$ac_t_max_schedule),
            if (!is.null(ideal)) as.character(ideal$availability_schedule),
            if (!is.null(facts$people)) {
                as.character(facts$people$activity_schedule_name)
            },
            if (!is.null(facts$ventilation)) {
                as.character(facts$ventilation$schedule_name)
            }
        ))
        prefixes <- paste0(
            STATE_CONTROLS_AC_STARTUP_PREFIX,
            seq_along(active_idx)
        )
        avail_names <- reserve_unique_names(
            paste0(prefixes, "_Avail"),
            existing = existing_scheds
        )

        for (k in seq_along(active_idx)) {
            row_i <- active_idx[[k]]
            zone <- as.character(tol$zone_name[[row_i]])
            volume <- unname(zone_volumes[zone])
            system <- ideal_by_zone[[zone]]
            control <- thermostats_by_zone[[zone]]

            if (
                is.null(system) ||
                    nrow(system) != 1L ||
                    is.null(control) ||
                    nrow(control) != 1L ||
                    length(volume) != 1L ||
                    !is.finite(volume)
            ) {
                abort(
                    "Cannot resolve thermostat startup-tolerance zone controls.",
                    class = "destep_unsupported_state_control"
                )
            }

            ac_min_sched <- as.character(tol$ac_t_min_schedule[[row_i]])
            ac_max_sched <- as.character(tol$ac_t_max_schedule[[row_i]])
            ac_sched <- as.character(tol$ac_schedule[[row_i]])
            if (
                is.na(ac_sched) ||
                    !nzchar(ac_sched) ||
                    is.na(ac_min_sched) ||
                    !nzchar(ac_min_sched) ||
                    is.na(ac_max_sched) ||
                    !nzchar(ac_max_sched)
            ) {
                abort(
                    "thermostat_tolerance = 'dest_startup' requires resolved AC, AC_T_MIN, and AC_T_MAX schedules.",
                    class = "destep_unsupported_state_control"
                )
            }

            ems_prefixes[[row_i]] <- prefixes[[k]]
            avail_scheds[[row_i]] <- avail_names[[k]]
            ideal_objects[[row_i]] <- as.character(system$object_name[[1L]])
            ideal_avails[[row_i]] <- as.character(
                system$availability_schedule[[1L]]
            )
            volumes[[row_i]] <- volume
        }
    }

    audit_table <- data.table::data.table(
        zone_name = as.character(tol$zone_name),
        status = statuses,
        reason = as.character(tol$tolerance_reason),
        ac_schedule = as.character(tol$ac_schedule),
        ac_t_min_schedule = as.character(tol$ac_t_min_schedule),
        ac_t_max_schedule = as.character(tol$ac_t_max_schedule),
        ems_prefix = ems_prefixes,
        availability_schedule = avail_scheds,
        coupled_ventilation = rep(FALSE, n)
    )

    active <- if (length(active_idx) > 0L) {
        data.table::data.table(
            zone_name = as.character(tol$zone_name[active_idx]),
            ac_schedule = ideal_avails[active_idx],
            ac_t_min_schedule = as.character(
                tol$ac_t_min_schedule[active_idx]
            ),
            ac_t_max_schedule = as.character(
                tol$ac_t_max_schedule[active_idx]
            ),
            ems_prefix = ems_prefixes[active_idx],
            availability_schedule = avail_scheds[active_idx],
            ideal_loads_object = ideal_objects[active_idx],
            volume_m3 = volumes[active_idx]
        )
    } else {
        NULL
    }

    list(active = active, audit_table = audit_table)
}

# Build pure IDF EMS programs reproducing DeST bshell -ea startup tolerance
# (single shared cooling/heating latch P_AcOn initialized to 1, reset only on
# AC_SCHEDULE == 0, triggered by free-floating tbz(t) exiting [AC_T_MIN, AC_T_MAX],
# regulating IdealLoads heating/cooling availability while preserving
# Availability Schedule Name = AC_SCHEDULE so unconditioned mechanical outdoor
# air continues flowing during standby and [SET_T_MIN, SET_T_MAX] are unchanged).
state_controls__ac_startup <- function(
    facts,
    tolerance_plan,
    coupled_zones = character(),
    coupled_vent_prefixes = stats::setNames(character(), character()),
    ventilation_density = "outdoor"
) {
    audit_table <- tolerance_plan$audit_table
    active <- tolerance_plan$active
    empty_avail <- data.table::data.table(
        object_name = character(),
        schedule_name = character()
    )
    if (is.null(active) || nrow(active) == 0L) {
        return(list(
            records = NULL,
            audit_table = audit_table,
            ideal_loads_availability = empty_avail,
            ems_provenance = ems__empty_provenance()
        ))
    }

    is_coupled <- active$zone_name %in% coupled_zones
    if (any(is_coupled)) {
        coupled_rows <- collapse::whichv(
            audit_table$zone_name %in%
                coupled_zones &
                audit_table$status == "active",
            TRUE
        )
        if (length(coupled_rows) > 0L) {
            data.table::set(
                audit_table,
                coupled_rows,
                "coupled_ventilation",
                TRUE
            )
        }
    }

    vents <- facts$ventilation
    base_by_zone <- if (!is.null(vents) && nrow(vents) > 0L) {
        base_idx <- collapse::whichv(vents$role, "base")
        if (length(base_idx) > 0L) {
            base_vents <- collapse::ss(vents, base_idx)
            collapse::rsplit(base_vents, base_vents$zone_name, sort = FALSE)
        } else {
            list()
        }
    } else {
        list()
    }

    needs_std_pressure <- FALSE
    if (any(!is_coupled) && identical(ventilation_density, "standard")) {
        for (z in active$zone_name[!is_coupled]) {
            if (!is.null(base_by_zone[[z]]) && nrow(base_by_zone[[z]]) > 0L) {
                needs_std_pressure <- TRUE
                break
            }
        }
    }
    standard_pressure <- NA_real_
    if (needs_std_pressure) {
        location <- facts$location
        if (
            is.null(location) ||
                !is.list(location) ||
                is.null(location$elevation) ||
                !is.finite(as.numeric(location$elevation))
        ) {
            abort(
                "Standard-density base ventilation with thermostat_tolerance requires structured site location elevation.",
                class = "destep_unsupported_state_control"
            )
        }
        elevation <- as.numeric(location$elevation)
        standard_pressure <- if (
            !is.null(location$standard_pressure) &&
                is.finite(as.numeric(location$standard_pressure))
        ) {
            as.numeric(location$standard_pressure)
        } else {
            101325 * (1 - 2.25577e-5 * elevation)^5.2559
        }
    }

    n_act <- nrow(active)
    spec_chunks <- vector("list", n_act)
    prov_chunks <- vector("list", n_act)

    for (i in seq_len(n_act)) {
        zone <- active$zone_name[[i]]
        prefix <- active$ems_prefix[[i]]
        avail_act_sched <- active$availability_schedule[[i]]
        ideal_name <- active$ideal_loads_object[[i]]
        avail_sched <- active$ac_schedule[[i]]
        ac_min_sched <- active$ac_t_min_schedule[[i]]
        ac_max_sched <- active$ac_t_max_schedule[[i]]
        volume <- active$volume_m3[[i]]
        sub <- function(text) ems__substitute_prefix(prefix, text)

        if (is_coupled[[i]]) {
            vent_prefix <- coupled_vent_prefixes[[zone]]
            vsub <- function(text) {
                ems__substitute_prefix(vent_prefix, text, placeholder = "VENT_")
            }
            sensor_specs <- list(
                `EnergyManagementSystem:Sensor` = list(
                    name = sub("P_AcMin"),
                    output_variable_or_output_meter_index_key_name = ac_min_sched,
                    output_variable_or_output_meter_name = "Schedule Value"
                ),
                `EnergyManagementSystem:Sensor` = list(
                    name = sub("P_AcMax"),
                    output_variable_or_output_meter_index_key_name = ac_max_sched,
                    output_variable_or_output_meter_name = "Schedule Value"
                )
            )
            header_specs <- list(
                `Schedule:Constant` = list(
                    name = avail_act_sched,
                    schedule_type_limits_name = NULL,
                    hourly_value = 1
                ),
                `EnergyManagementSystem:GlobalVariable` = list(
                    variables = sub("P_AcOn")
                ),
                `EnergyManagementSystem:Actuator` = list(
                    name = sub("P_AvailAct"),
                    actuated_component_unique_name = avail_act_sched,
                    actuated_component_type = "Schedule:Constant",
                    actuated_component_control_type = "Schedule Value"
                )
            )
            init_prog <- sub("P_Init")
            begin_prog <- sub("P_Begin")
            program_specs <- list(
                `EnergyManagementSystem:Program` = list(
                    name = init_prog,
                    lines = sub("SET P_AcOn = 1")
                ),
                `EnergyManagementSystem:Program` = list(
                    name = begin_prog,
                    lines = sub(vsub(c(
                        "IF VENT_Available <= 0.5",
                        "SET P_AcOn = 0",
                        "ELSEIF WarmupFlag > 0.5",
                        "SET P_AcOn = 1",
                        "ELSEIF (P_AcOn == 0) && (VENT_Ready == 1) && (VENT_Count >= 3) && (VENT_A > 0)",
                        "IF (VENT_Plo < P_AcMin) || ((VENT_Flow <= 0) && (VENT_Plo > P_AcMax))",
                        "SET P_AcOn = 1",
                        "ENDIF",
                        "ENDIF",
                        "SET P_AvailAct = P_AcOn"
                    )))
                )
            )
            spec_chunks[[i]] <- c(sensor_specs, header_specs, program_specs)
            emitted_progs <- c(init_prog, begin_prog)
        } else {
            base <- base_by_zone[[zone]]
            n_base <- if (is.null(base)) 0L else nrow(base)
            sensors <- list(
                Tin = c(zone, "Zone Air Temperature"),
                Tav = c(zone, "Zone Mean Air Temperature"),
                Win = c(zone, "Zone Air Humidity Ratio"),
                Tout = c(zone, "Zone Outdoor Air Drybulb Temperature"),
                Wout = c("Environment", "Site Outdoor Air Humidity Ratio"),
                Pressure = c(
                    "Environment",
                    "Site Outdoor Air Barometric Pressure"
                ),
                Available = c(avail_sched, "Schedule Value"),
                AcMin = c(ac_min_sched, "Schedule Value"),
                AcMax = c(ac_max_sched, "Schedule Value"),
                Qh = c(
                    zone,
                    "Zone Predicted Sensible Load to Heating Setpoint Heat Transfer Rate"
                ),
                Qc = c(
                    zone,
                    "Zone Predicted Sensible Load to Cooling Setpoint Heat Transfer Rate"
                ),
                ActualHeat = c(
                    zone,
                    "Zone Thermostat Heating Setpoint Temperature"
                ),
                ActualCool = c(
                    zone,
                    "Zone Thermostat Cooling Setpoint Temperature"
                )
            )
            globals <- c(
                "T1",
                "T2",
                "T3",
                "Count",
                "K",
                "S",
                "Ready",
                "Step",
                "Seen",
                "Base",
                "Cv",
                "C",
                "History",
                "A",
                "B",
                "Tfree",
                "D",
                "BB",
                "AcOn"
            )
            sensor_specs <- stats::setNames(
                lapply(names(sensors), function(n) {
                    list(
                        name = sub(paste0("P_", n)),
                        output_variable_or_output_meter_index_key_name = sensors[[
                            n
                        ]][[1L]],
                        output_variable_or_output_meter_name = sensors[[n]][[
                            2L
                        ]]
                    )
                }),
                rep("EnergyManagementSystem:Sensor", length(sensors))
            )
            header_specs <- list(
                `Schedule:Constant` = list(
                    name = avail_act_sched,
                    schedule_type_limits_name = NULL,
                    hourly_value = 1
                ),
                `EnergyManagementSystem:GlobalVariable` = list(
                    variables = sub(paste0("P_", globals))
                ),
                `EnergyManagementSystem:Actuator` = list(
                    name = sub("P_AvailAct"),
                    actuated_component_unique_name = avail_act_sched,
                    actuated_component_type = "Schedule:Constant",
                    actuated_component_control_type = "Schedule Value"
                )
            )
            base_sensors <- vector("list", n_base)
            base_lines <- character(n_base)
            for (b in seq_len(n_base)) {
                method <- as.character(base$design_flow_rate_calculation_method[[
                    b
                ]])
                if (!identical(method, "AirChanges/Hour")) {
                    abort(
                        "Startup-tolerance predictor supports generated ACH base flows only.",
                        class = "destep_unsupported_state_control"
                    )
                }
                sensor <- sub(paste0("P_BaseSch", b))
                base_sensors[[b]] <- list(
                    name = sensor,
                    output_variable_or_output_meter_index_key_name = as.character(
                        base$schedule_name[[b]]
                    ),
                    output_variable_or_output_meter_name = "Schedule Value"
                )
                base_ach <- as.numeric(base$air_changes_per_hour[[b]])
                base_lines[[b]] <- sprintf(
                    "SET P_Base = P_Base + %.17g * %s",
                    volume * base_ach / 3600,
                    sensor
                )
            }
            names(base_sensors) <- rep(
                "EnergyManagementSystem:Sensor",
                length(base_sensors)
            )

            rho_vent_line <- if (n_base == 0L) {
                "SET P_Cv = 0"
            } else if (identical(ventilation_density, "standard")) {
                c(
                    sprintf(
                        "SET P_RhoVent = @RhoAirFnPbTdbW %.17g 20 0",
                        standard_pressure
                    ),
                    "SET P_WoutCp = @MAX P_Wout 0.00001",
                    "SET P_Cv = (1004.84 + 1858.95 * P_WoutCp) * P_RhoVent"
                )
            } else {
                c(
                    "SET P_RhoVent = @RhoAirFnPbTdbW P_Pressure P_Tout P_Wout",
                    "SET P_WoutCp = @MAX P_Wout 0.00001",
                    "SET P_Cv = (1004.84 + 1858.95 * P_WoutCp) * P_RhoVent"
                )
            }

            init <- sub(c(
                paste0("SET P_", setdiff(globals, "AcOn"), " = 0"),
                "SET P_AcOn = 1"
            ))
            begin <- sub(c(
                "SET P_Step = P_Step + 1",
                "SET P_Base = 0",
                base_lines,
                rho_vent_line,
                "SET P_RhoRoom = @RhoAirFnPbTdbW P_Pressure P_Tin P_Win",
                "SET P_WinCp = @MAX P_Win 0.00001",
                "SET P_CpRoom = 1004.84 + 1858.95 * P_WinCp",
                sprintf(
                    "SET P_C = %.17g * P_RhoRoom * P_CpRoom / (ZoneTimeStep * 3600)",
                    volume
                ),
                "SET P_History = 3 * P_T1 - 1.5 * P_T2 + P_T3 / 3",
                # Hold P_AcOn = 1 during warmup when AC is scheduled available
                # to prevent period-2 limit cycles across repeated Jan 1 warmup
                # days without altering run-period startup hysteresis.
                "IF P_Available <= 0.5",
                "SET P_AcOn = 0",
                "ELSEIF WarmupFlag > 0.5",
                "SET P_AcOn = 1",
                "ELSEIF (P_AcOn == 0) && (P_Ready == 1) && (P_Count >= 3)",
                "SET P_A = 11 * P_C / 6 + P_K + P_Cv * P_Base",
                "SET P_B = P_C * P_History + P_S + P_Cv * P_Base * P_Tout",
                "IF P_A > 0",
                "SET P_Tfree = P_B / P_A",
                "IF (P_Tfree > P_AcMax) || (P_Tfree < P_AcMin)",
                "SET P_AcOn = 1",
                "ENDIF",
                "ENDIF",
                "ENDIF",
                "SET P_AvailAct = P_AcOn"
            ))
            capture <- sub(c(
                "IF (SystemTimeStep == ZoneTimeStep) && (P_Seen <> P_Step)",
                "SET P_Seen = P_Step",
                "IF P_ActualCool > P_ActualHeat",
                "SET P_D = (P_Qc - P_Qh) / (P_ActualCool - P_ActualHeat)",
                "SET P_BB = P_D * P_ActualHeat - P_Qh",
                "IF (P_Count >= 3) && (P_D > 0)",
                "SET P_K = P_D - 11 * P_C / 6 - P_Cv * P_Base",
                "SET P_S = P_BB - P_C * P_History - P_Cv * P_Base * P_Tout",
                "SET P_Ready = 1",
                "ENDIF",
                "ENDIF",
                "ENDIF"
            ))
            end <- sub(c(
                "SET P_T3 = P_T2",
                "SET P_T2 = P_T1",
                "SET P_T1 = P_Tav",
                "SET P_Count = P_Count + 1"
            ))
            programs <- list(
                Init = init,
                Begin = begin,
                Capture = capture,
                End = end
            )
            points <- c(
                Init = "BeginNewEnvironment",
                Begin = "BeginTimestepBeforePredictor",
                Capture = "AfterPredictorBeforeHVACManagers",
                End = "EndOfZoneTimestepAfterZoneReporting"
            )
            program_names <- names(programs)
            emitted_progs <- sub(paste0("P_", program_names))
            program_specs <- vector("list", 2L * length(program_names))
            program_classes <- character(2L * length(program_names))
            for (j in seq_along(program_names)) {
                n <- program_names[[j]]
                program_classes[[
                    2L * j - 1L
                ]] <- "EnergyManagementSystem:Program"
                program_specs[[2L * j - 1L]] <- list(
                    name = emitted_progs[[j]],
                    lines = programs[[n]]
                )
                program_classes[[
                    2L * j
                ]] <- "EnergyManagementSystem:ProgramCallingManager"
                program_specs[[2L * j]] <- list(
                    name = sub(paste0("P_", n, "_Manager")),
                    energyplus_model_calling_point = points[[n]],
                    programs = emitted_progs[[j]]
                )
            }
            names(program_specs) <- program_classes
            spec_chunks[[i]] <- c(
                sensor_specs,
                header_specs,
                base_sensors,
                program_specs
            )
        }

        prov_chunks[[i]] <- data.table::data.table(
            program = emitted_progs,
            purpose = rep.int(
                "thermostat_startup_tolerance",
                length(emitted_progs)
            ),
            requirement = rep.int(
                "selected_target_state_approximation",
                length(emitted_progs)
            ),
            zone_name = rep.int(zone, length(emitted_progs)),
            object_name = rep.int(ideal_name, length(emitted_progs))
        )
    }

    specs <- unlist(spec_chunks, recursive = FALSE)
    records <- ems__compile_records(specs)
    avail_map <- data.table::data.table(
        object_name = active$ideal_loads_object,
        schedule_name = active$availability_schedule
    )
    list(
        records = records,
        audit_table = audit_table,
        ideal_loads_availability = avail_map,
        ems_provenance = do.call(ems__combine_provenance, prov_chunks)
    )
}

# Resolve the IDD field indices for Heating and Cooling Availability Schedule
# Name on ZoneHVAC:IdealLoadsAirSystem (16 and 17 across EnergyPlus 9.0-26.1),
# querying the active model IDD when available.
state_controls__ideal_loads_hc_indices <- function(ep = NULL) {
    if (is.null(ep)) {
        return(c(16L, 17L))
    }
    idd <- ep$definition("ZoneHVAC:IdealLoadsAirSystem")
    fns <- idd$field_name()
    heat_idx <- match("Heating Availability Schedule Name", fns)
    cool_idx <- match("Cooling Availability Schedule Name", fns)
    if (is.na(heat_idx) || is.na(cool_idx)) {
        abort(
            "Target IDD ZoneHVAC:IdealLoadsAirSystem does not define Heating/Cooling Availability Schedule Name.",
            class = "destep_unsupported_state_control"
        )
    }
    c(as.integer(heat_idx), as.integer(cool_idx))
}

# Patch Heating and Cooling Availability Schedule Name on matched
# ZoneHVAC:IdealLoadsAirSystem rows inside a single deferred record table while
# keeping Availability Schedule Name (index 2) as the source AC_SCHEDULE so
# unconditioned DesignSpecification:OutdoorAir continues flowing during
# AC_SCHEDULE == 1 standby (matching native DeST bshell -ea).
state_controls__patch_ideal_loads_table <- function(
    rec,
    overrides,
    hc_indices = c(16L, 17L)
) {
    empty_matched <- logical(nrow(overrides))
    if (!data.table::is.data.table(rec) || nrow(rec) == 0L) {
        return(list(records = rec, matched = empty_matched))
    }
    name_rows <- which(
        rec$class == "ZoneHVAC:IdealLoadsAirSystem" & rec$index == 1L
    )
    if (length(name_rows) == 0L) {
        return(list(records = rec, matched = empty_matched))
    }
    hit <- collapse::fmatch(rec$value[name_rows], overrides$object_name)
    matched <- collapse::whichNA(hit, invert = TRUE)
    if (length(matched) == 0L) {
        return(list(records = rec, matched = empty_matched))
    }

    rec <- data.table::copy(rec)
    target_ids <- rec$id[name_rows[matched]]
    target_scheds <- overrides$schedule_name[hit[matched]]
    avail_rows <- which(
        rec$class == "ZoneHVAC:IdealLoadsAirSystem" & rec$index == 2L
    )
    id_pos <- collapse::fmatch(target_ids, rec$id[avail_rows])
    if (anyNA(id_pos)) {
        abort(
            "Cannot locate IdealLoads availability field for thermostat_tolerance actuator.",
            class = "destep_unsupported_state_control"
        )
    }

    append_chunks <- vector("list", length(hc_indices))
    for (k in seq_along(hc_indices)) {
        field_idx <- as.integer(hc_indices[[k]])
        existing_rows <- which(
            rec$class == "ZoneHVAC:IdealLoadsAirSystem" & rec$index == field_idx
        )
        pos <- collapse::fmatch(target_ids, rec$id[existing_rows])
        has_row <- collapse::whichNA(pos, invert = TRUE)
        if (length(has_row) > 0L) {
            data.table::set(
                rec,
                existing_rows[pos[has_row]],
                "value",
                target_scheds[has_row]
            )
        }
        missing_row <- collapse::whichNA(pos)
        if (length(missing_row) > 0L) {
            append_chunks[[k]] <- data.table::data.table(
                id = target_ids[missing_row],
                class = rep.int(
                    "ZoneHVAC:IdealLoadsAirSystem",
                    length(missing_row)
                ),
                index = rep.int(field_idx, length(missing_row)),
                value = target_scheds[missing_row]
            )
        }
    }
    append_chunks <- append_chunks[!vapply(append_chunks, is.null, logical(1L))]
    if (length(append_chunks) > 0L) {
        rec <- data.table::rbindlist(
            c(list(rec), append_chunks),
            use.names = TRUE
        )
        ord <- collapse::radixorderv(list(rec$id, rec$index), na.last = TRUE)
        rec <- collapse::ss(rec, ord, check = FALSE)
    }

    empty_matched[hit[matched]] <- TRUE
    list(records = rec, matched = empty_matched)
}

# Rewire IdealLoads Heating and Cooling Availability Schedule Name fields in
# deferred record tables (both unexpanded named tables and
# storey_expand__expand_zone_records() entry lists) for active
# thermostat_tolerance zones before conv__combine_outputs() without modifying
# R/conv-ideal-loads.R or mutating committed IDF objects.
state_controls__patch_ideal_loads <- function(
    ideal_loads,
    state_controls,
    ep = NULL
) {
    if (is.null(ideal_loads) || is.null(state_controls)) {
        return(ideal_loads)
    }
    overrides <- state_controls$facts$ideal_loads_availability
    if (is.null(overrides) || nrow(overrides) == 0L) {
        return(ideal_loads)
    }
    hc_indices <- state_controls__ideal_loads_hc_indices(ep)

    matched_all <- logical(nrow(overrides))
    patch_dt <- function(dt) {
        res <- state_controls__patch_ideal_loads_table(
            dt,
            overrides,
            hc_indices = hc_indices
        )
        matched_all <<- matched_all | res$matched
        res$records
    }
    patch_node <- function(node) {
        if (is.null(node)) {
            return(NULL)
        }
        if (data.table::is.data.table(node)) {
            return(patch_dt(node))
        }
        # Only patch `$records` on canonical list(records, comments) bundles;
        # ordinary named lists (including NULL siblings like humidistat = NULL)
        # recurse via lapply() so NULL entries are preserved without index shift.
        if (conv__is_record_bundle(node)) {
            node$records <- patch_dt(node$records)
            return(node)
        }
        if (is.list(node)) {
            return(lapply(node, patch_node))
        }
        node
    }

    ideal_loads$records <- patch_node(ideal_loads$records)
    if (!all(matched_all)) {
        missing <- overrides$object_name[!matched_all]
        abort(
            sprintf(
                "Cannot locate ZoneHVAC:IdealLoadsAirSystem record(s) for thermostat_tolerance actuator(s): %s.",
                paste(utils::head(missing, 5L), collapse = ", ")
            ),
            class = "destep_unsupported_state_control"
        )
    }
    ideal_loads
}
