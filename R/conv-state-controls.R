# Canonical lowercase EnergyPlus zone-reference field labels across supported
# IDD versions (9.x uses "Zone or ZoneList Name"; 22.1+ adds Space/SpaceList).
STATE_CONTROL_ZONE_FIELDS <- c(
    "zone or zonelist or space or spacelist name",
    "zone or zonelist name"
)

# Read emitted positional values in IDD order (retained for low-level object
# inspection tests). Only generated objects are consumed; source results and
# research callbacks never enter saved controls.
state_controls__rows <- function(model, class) {
    if (!class %in% model$class_name()) {
        return(list())
    }
    rows <- model$to_table(class = class)
    if (!nrow(rows)) {
        return(list())
    }
    # Sort groups explicitly by object id so output order is independent of any
    # user-configured collapse sort option.
    grouped <- collapse::rsplit(rows, rows$id, sort = TRUE)
    lapply(grouped, function(row) {
        stats::setNames(as.list(row$value), as.character(row$index))
    })
}

# Read emitted IDF objects for one class keyed by normalized lowercase IDD
# field name, eliminating fragile integer positional indices across versions.
state_controls__objects <- function(model, class) {
    priv <- eplusr::get_priv_env(model)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    cls_pos <- collapse::fmatch(class, idd_env$class$class_name)
    if (is.na(cls_pos)) {
        return(list())
    }
    cls_id <- idd_env$class$class_id[[cls_pos]]
    obj_rows <- collapse::whichv(idf_env$object$class_id, cls_id)
    if (length(obj_rows) == 0L) {
        return(list())
    }

    obj_ids <- idf_env$object$object_id[obj_rows]
    if (is.unsorted(obj_ids)) {
        obj_ids <- sort(obj_ids)
    }

    pos <- collapse::fmatch(idf_env$value$object_id, obj_ids)
    val_rows <- collapse::whichNA(pos, invert = TRUE)
    if (length(val_rows) == 0L) {
        return(list())
    }

    # Resolve lowercase IDD field names once per class instead of calling
    # model$to_table() and tolower() across every object row.
    cls_frows <- collapse::whichv(idd_env$field$class_id, cls_id)
    cls_fids <- idd_env$field$field_id[cls_frows]
    cls_fidx <- idd_env$field$field_index[cls_frows]
    cls_fnames <- tolower(idd_env$field$field_name[cls_frows])

    val_fmatch <- collapse::fmatch(idf_env$value$field_id[val_rows], cls_fids)
    val_grp <- pos[val_rows]
    val_fidx <- cls_fidx[val_fmatch]
    ord <- collapse::radixorder(val_grp, val_fidx)
    val_rows <- val_rows[ord]
    val_grp <- val_grp[ord]
    val_fnames <- cls_fnames[val_fmatch[ord]]
    val_chr <- idf_env$value$value_chr[val_rows]

    grp <- collapse::GRP(
        val_grp,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    vals_split <- collapse::gsplit(val_chr, grp, use.g.names = FALSE)
    fnames_split <- collapse::gsplit(val_fnames, grp, use.g.names = FALSE)
    out <- Map(
        function(v, n) stats::setNames(as.list(v), n),
        vals_split,
        fnames_split
    )
    names(out) <- as.character(obj_ids[grp$groups[[1L]]])
    out
}

# Look up the first matching canonical lowercase EnergyPlus field name from an
# object record returned by state_controls__objects().
state_controls__field <- function(obj, fields, default = NULL) {
    if (length(fields) == 1L) {
        val <- obj[[fields, exact = TRUE]]
        return(if (is.null(val)) default else val)
    }
    for (field in fields) {
        val <- obj[[field, exact = TRUE]]
        if (!is.null(val)) {
            return(val)
        }
    }
    default
}

# Apply explicit target-state choices without changing shared walls, windows,
# thermostat schedules, moisture companions, or independent fresh air.
state_controls__apply <- function(model, options, hvac) {
    if (
        options$ventilation_density == "standard" &&
            "ZoneVentilation:DesignFlowRate" %in% model$class_name()
    ) {
        # Batch all density-basis updates into one model$set() call instead of
        # mutating and revalidating each ventilation object individually.
        ids <- paste0(
            "..",
            unname(model$object_id(
                class = "ZoneVentilation:DesignFlowRate",
                simplify = TRUE
            ))
        )
        updates <- stats::setNames(
            rep(list(list(density_basis = "Standard")), length(ids)),
            ids
        )
        invisible(do.call(model$set, updates))
    }
    people <- if (options$occupant_sensible == "temperature_feedback") {
        state_controls__people(model)
    } else {
        list()
    }
    prediction <- list()
    if (options$ventilation_control == "target_prediction") {
        if (hvac != "ideal_loads") {
            stop(
                "target_prediction currently requires hvac = 'ideal_loads'.",
                call. = FALSE
            )
        }
        prediction <- state_controls__ventilation(model)
        if (length(prediction)) {
            warn(
                "Standalone target-state natural ventilation uses one-zone-step-lagged non-air drivers; it is not DeST coupled-solver control and annual improvement is not guaranteed.",
                class = "destep_approximate_ventilation_control"
            )
        }
    }
    list(
        ventilation_density = options$ventilation_density,
        occupant_sensible = options$occupant_sensible,
        ventilation_control = options$ventilation_control,
        people = people,
        ventilation = prediction,
        source_results_consumed = FALSE,
        prediction_site_policy = if (length(prediction)) {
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
}

# Clone activity per zone and level, sharing it only between minimum and
# scheduled pieces of the same physical room. Preserve every count/fraction.
state_controls__people <- function(model) {
    people <- state_controls__objects(model, "People")
    constants <- state_controls__objects(model, "Schedule:Constant")
    levels <- stats::setNames(
        lapply(constants, state_controls__field, fields = "hourly value"),
        vapply(
            constants,
            state_controls__field,
            character(1L),
            fields = "name"
        )
    )
    registers <- list()
    spec_chunks <- vector("list", length(people))
    updates <- vector("list", length(people))
    for (idx in seq_along(people)) {
        person <- people[[idx]]
        person_name <- state_controls__field(person, "name")
        zone_name <- state_controls__field(person, STATE_CONTROL_ZONE_FIELDS)
        sensible_fraction <- state_controls__field(
            person,
            "sensible heat fraction"
        )
        activity_schedule <- state_controls__field(
            person,
            "activity level schedule name"
        )
        if (
            as.numeric(sensible_fraction) != 1 ||
                is.null(levels[[activity_schedule]])
        ) {
            stop(
                "Temperature feedback requires generated sensible-only People with constant nominal activity.",
                call. = FALSE
            )
        }
        level <- as.numeric(levels[[activity_schedule]])
        key <- paste(zone_name, format(level, digits = 17), sep = "\r")
        if (is.null(registers[[key]])) {
            prefix <- paste0(
                EP_EMS_PREFIXES$people_feedback,
                length(registers) + 1L
            )
            activity <- paste0(prefix, "_Activity")
            sub <- function(text) ems__substitute_prefix(prefix, text)
            spec_chunks[[idx]] <- list(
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
                    name = sub("P_Init"),
                    lines = sub("SET P_Last = 26")
                ),
                `EnergyManagementSystem:Program` = list(
                    name = sub("P_Begin"),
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
                    name = sub("P_End"),
                    lines = sub("SET P_Last = P_T")
                ),
                `EnergyManagementSystem:ProgramCallingManager` = list(
                    name = sub("P_Init_Manager"),
                    energyplus_model_calling_point = "BeginNewEnvironment",
                    programs = sub("P_Init")
                ),
                `EnergyManagementSystem:ProgramCallingManager` = list(
                    name = sub("P_Begin_Manager"),
                    energyplus_model_calling_point = "BeginZoneTimestepBeforeInitHeatBalance",
                    programs = sub("P_Begin")
                ),
                `EnergyManagementSystem:ProgramCallingManager` = list(
                    name = sub("P_End_Manager"),
                    energyplus_model_calling_point = "EndOfZoneTimestepAfterZoneReporting",
                    programs = sub("P_End")
                )
            )
            registers[[key]] <- list(
                zone = zone_name,
                nominal_W_person = level,
                schedule = activity
            )
        }
        updates[[idx]] <- list(
            id = names(people)[[idx]],
            name = person_name,
            activity = registers[[key]]$schedule
        )
    }
    specs <- unlist(spec_chunks, recursive = FALSE)
    # eplusr validates references immediately: add schedules and their EMS
    # before pointing existing People at those new schedules.
    ems__add_to_model(model, specs)
    if (length(updates) > 0L) {
        # Batch all People activity-schedule rebinds into one model$set() call
        # instead of triggering per-object IDD lookup and validation in a loop.
        set_updates <- stats::setNames(
            lapply(updates, function(u) {
                list(activity_level_schedule_name = u$activity)
            }),
            paste0("..", vapply(updates, `[[`, character(1L), "id"))
        )
        invisible(do.call(model$set, set_updates))
        for (update in updates) {
            comments <- model$object(update$name)$comment()
            comments <- comments[
                !grepl(
                    "temperature feedback is not reproduced",
                    comments,
                    fixed = TRUE
                )
            ]
            model$object(update$name)$comment(c(
                comments,
                "Standalone EMS sensible feedback uses own previous-hour endpoint approximation; moisture remains nominal."
            ))
        }
    }
    unname(registers)
}

# Reconstruct the ThirdOrder free-air prediction from the target's own full
# predictor and three completed zone-average temperatures. K/S retain a one
# zone-step delay; no DeST temperatures, loads, decisions or fitted factors.
state_controls__ventilation <- function(model) {
    vents <- state_controls__objects(model, "ZoneVentilation:DesignFlowRate")
    if (!length(vents)) {
        return(list())
    }
    vent_names <- vapply(
        vents,
        state_controls__field,
        character(1L),
        fields = "name"
    )
    is_supplement <- grepl(
        "Documented Range Supplement",
        vent_names,
        fixed = TRUE
    )
    supplements <- vents[is_supplement]
    if (!length(supplements)) {
        return(list())
    }
    base_vents <- vents[!is_supplement]
    base_by_zone <- if (length(base_vents)) {
        split(
            base_vents,
            vapply(
                base_vents,
                state_controls__field,
                character(1L),
                fields = STATE_CONTROL_ZONE_FIELDS
            )
        )
    } else {
        list()
    }
    algorithms <- state_controls__objects(model, "ZoneAirHeatBalanceAlgorithm")
    if (
        length(algorithms) &&
            state_controls__field(algorithms[[1L]], "algorithm") !=
                "ThirdOrderBackwardDifference"
    ) {
        stop(
            "target_prediction requires ThirdOrderBackwardDifference.",
            call. = FALSE
        )
    }
    # The reconstructed coefficients assume the normal single-node air balance and
    # unit sensible storage multiplier emitted by this converter.
    air <- state_controls__objects(model, "RoomAirModelType")
    if (
        any(vapply(
            air,
            function(x) {
                state_controls__field(x, "room-air modeling type") != "Mixing"
            },
            logical(1L)
        ))
    ) {
        stop("target_prediction requires well-mixed room air.", call. = FALSE)
    }
    capacity <- state_controls__objects(
        model,
        "ZoneCapacitanceMultiplier:ResearchSpecial"
    )
    if (
        any(vapply(
            capacity,
            function(x) {
                mult <- state_controls__field(
                    x,
                    "temperature capacity multiplier"
                )
                !is.null(mult) && as.numeric(mult) != 1
            },
            logical(1L)
        ))
    ) {
        stop(
            "target_prediction currently requires unit sensible air capacitance multiplier.",
            call. = FALSE
        )
    }
    location <- state_controls__objects(model, "Site:Location")[[1L]]
    # StdRhoAir has no EMS interface. Bind the engine's reference density to
    # the same source location used in the predictor instead of letting a
    # different EPW header silently replace its elevation and standard density.
    model$object(state_controls__field(location, "name"))$set(
        keep_site_location_information = "Yes"
    )
    elevation <- as.numeric(state_controls__field(location, "elevation"))
    standard_pressure <- 101325 * (1 - 2.25577e-5 * elevation)^5.2559
    zones <- state_controls__objects(model, "Zone")
    ideal <- state_controls__objects(model, "ZoneHVAC:IdealLoadsAirSystem")
    thermostats <- state_controls__objects(model, "ZoneControl:Thermostat")
    pairs <- state_controls__objects(model, "ThermostatSetpoint:DualSetpoint")
    # Pre-index per-zone objects once so the supplement loop resolves each
    # zone's controls in O(1) instead of rescanning every list via Filter().
    zone_by_name <- if (length(zones)) {
        stats::setNames(
            zones,
            vapply(
                zones,
                state_controls__field,
                character(1L),
                fields = "name"
            )
        )
    } else {
        list()
    }
    ideal_by_name <- if (length(ideal)) {
        split(
            ideal,
            vapply(
                ideal,
                state_controls__field,
                character(1L),
                fields = "name"
            )
        )
    } else {
        list()
    }
    thermostats_by_zone <- if (length(thermostats)) {
        split(
            thermostats,
            vapply(
                thermostats,
                state_controls__field,
                character(1L),
                fields = STATE_CONTROL_ZONE_FIELDS
            )
        )
    } else {
        list()
    }
    pairs_by_name <- if (length(pairs)) {
        split(
            pairs,
            vapply(
                pairs,
                state_controls__field,
                character(1L),
                fields = "name"
            )
        )
    } else {
        list()
    }
    spec_chunks <- vector("list", length(supplements))
    registers <- vector("list", length(supplements))
    for (i in seq_along(supplements)) {
        v <- supplements[[i]]
        vent_name <- state_controls__field(v, "name")
        zone <- state_controls__field(v, STATE_CONTROL_ZONE_FIELDS)
        z <- zone_by_name[[zone]]
        system <- ideal_by_name[[paste(zone, "Ideal Loads")]]
        control <- thermostats_by_zone[[zone]]
        if (length(system) != 1L || length(control) != 1L) {
            stop("Cannot resolve prediction zone controls.")
        }
        control_name <- state_controls__field(control[[1L]], "control 1 name")
        pair <- pairs_by_name[[control_name]]
        if (length(pair) != 1L) {
            stop("target_prediction requires ordinary DualSetpoint controls.")
        }
        volume <- as.numeric(state_controls__field(z, "volume"))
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
            Heat = c(
                state_controls__field(
                    pair[[1L]],
                    "heating setpoint temperature schedule name"
                ),
                "Schedule Value"
            ),
            Cool = c(
                state_controls__field(
                    pair[[1L]],
                    "cooling setpoint temperature schedule name"
                ),
                "Schedule Value"
            ),
            Available = c(
                state_controls__field(
                    system[[1L]],
                    "availability schedule name"
                ),
                "Schedule Value"
            ),
            Bound = c(
                state_controls__field(v, "schedule name"),
                "Schedule Value"
            ),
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
        base_sensors <- vector("list", length(base))
        base_lines <- character(length(base))
        for (b in seq_along(base)) {
            bv <- base[[b]]
            method <- state_controls__field(
                bv,
                "design flow rate calculation method"
            )
            if (method != "AirChanges/Hour") {
                stop("Prediction supports generated ACH base flows only.")
            }
            sensor <- sub(paste0("P_BaseSch", b))
            base_sensors[[b]] <- list(
                name = sensor,
                output_variable_or_output_meter_index_key_name = state_controls__field(
                    bv,
                    "schedule name"
                ),
                output_variable_or_output_meter_name = "Schedule Value"
            )
            base_ach <- as.numeric(state_controls__field(
                bv,
                "air changes per hour"
            ))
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
        supplement_ach <- as.numeric(state_controls__field(
            v,
            "air changes per hour"
        ))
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
        program_specs <- vector("list", 2L * length(program_names))
        program_classes <- character(2L * length(program_names))
        for (j in seq_along(program_names)) {
            n <- program_names[[j]]
            program_classes[[2L * j - 1L]] <- "EnergyManagementSystem:Program"
            program_specs[[2L * j - 1L]] <- list(
                name = sub(paste0("P_", n)),
                lines = programs[[n]]
            )
            program_classes[[
                2L * j
            ]] <- "EnergyManagementSystem:ProgramCallingManager"
            program_specs[[2L * j]] <- list(
                name = sub(paste0("P_", n, "_Manager")),
                energyplus_model_calling_point = points[[n]],
                programs = sub(paste0("P_", n))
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
        registers[[i]] <- list(
            zone = zone,
            object = vent_name,
            prefix = prefix,
            volume_m3 = volume
        )
    }
    specs <- unlist(spec_chunks, recursive = FALSE)
    ems__add_to_model(model, specs)
    registers
}
