# Build explicit target-state control EMS objects using structured conversion
# facts passed directly from upstream converters. Consumes no source simulation
# results, performs zero in-place IDF mutation, and returns an explicit
# conv__result(objects/records, audit) ready for unified conv__commit_outputs().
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

    prediction_res <- list(
        records = NULL,
        registers = list(),
        ems_provenance = ems__empty_provenance()
    )
    if (options$ventilation_control == "target_prediction") {
        if (!identical(hvac_mode, "ideal_loads")) {
            abort(
                "target_prediction currently requires hvac = 'ideal_loads'.",
                class = "destep_unsupported_state_control"
            )
        }
        prediction_res <- state_controls__ventilation(model, facts)
        if (length(prediction_res$registers) > 0L) {
            warn(
                "Standalone target-state natural ventilation uses one-zone-step-lagged non-air drivers; it is not DeST coupled-solver control and annual improvement is not guaranteed.",
                class = "destep_approximate_ventilation_control"
            )
        }
    }

    record_list <- list(
        people = people_res$records,
        ventilation = prediction_res$records
    )
    audit <- list(
        ventilation_density = options$ventilation_density,
        occupant_sensible = options$occupant_sensible,
        ventilation_control = options$ventilation_control,
        people = people_res$registers,
        ventilation = prediction_res$registers,
        ems_provenance = ems__combine_provenance(
            people_res$ems_provenance,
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
    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = list(),
            audit = audit
        ))
    }
    # Compile people-feedback and ventilation-prediction EMS records in one
    # batched conv__load() pass instead of expanding each subsystem separately.
    objects <- conv__compile_records(model, record_list)
    conv__result(objects = objects, facts = list(), audit = audit)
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
# loads, decisions or fitted factors enter generated controls.
state_controls__ventilation <- function(model, facts) {
    vents <- facts$ventilation
    if (is.null(vents) || nrow(vents) == 0L) {
        return(list(
            records = NULL,
            registers = list(),
            ems_provenance = ems__empty_provenance()
        ))
    }

    supp_idx <- collapse::whichv(vents$role, "range_supplement")
    if (length(supp_idx) == 0L) {
        return(list(
            records = NULL,
            registers = list(),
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

        begin <- sub(c(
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
        end <- sub(c(
            "SET P_T3 = P_T2",
            "SET P_T2 = P_T1",
            "SET P_T1 = P_Tav",
            "SET P_Count = P_Count + 1",
            "SET P_Mode = 0",
            "IF P_Available > 0.5",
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
            program_classes[[
                2L * j
            ]] <- "EnergyManagementSystem:ProgramCallingManager"
            program_specs[[2L * j]] <- list(
                name = sub(paste0("P_", n, "_Manager")),
                energyplus_model_calling_point = points[[n]],
                programs = emitted_program_names[[j]]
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

    specs <- unlist(spec_chunks, recursive = FALSE)
    records <- ems__compile_records(specs)
    list(
        records = records,
        registers = registers,
        ems_provenance = do.call(ems__combine_provenance, prov_chunks)
    )
}
