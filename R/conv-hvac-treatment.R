# Read the unambiguous constant sensible-recovery subset. Current DeST labels
# describe seasonal maximum coefficients, not separate sensible/latent values.
# Equal seasonal values avoid inventing a season-selection algorithm.
hvac__heat_recovery_source <- function(dest, handler) {
    code <- handler$HEAT_RECOVER[[1L]]
    checkmate::assert_choice(
        as.character(code),
        as.character(c(
            DEST_AHU_HEAT_RECOVER$none,
            1L,
            DEST_AHU_HEAT_RECOVER$sensible
        ))
    )
    result <- list(type = "None", status = "absent")
    if (code == DEST_AHU_HEAT_RECOVER$none) {
        return(result)
    }
    coefficients <- unlist(
        collapse::get_vars(
            handler,
            c(
                "MIN_T_EX_COEF",
                "MAX_T_EX_COEF",
                "MIN_D_EX_COEF",
                "MAX_D_EX_COEF"
            )
        ),
        use.names = FALSE
    )
    checkmate::assert_numeric(
        coefficients,
        len = 4L,
        finite = TRUE,
        any.missing = FALSE,
        lower = 0,
        upper = 1
    )
    if (
        code != DEST_AHU_HEAT_RECOVER$sensible ||
            coefficients[[1L]] != 0 ||
            coefficients[[3L]] != 0 ||
            coefficients[[2L]] != coefficients[[4L]]
    ) {
        abort(
            sprintf(
                paste(
                    "AHU %s has unsupported heat recovery (HEAT_RECOVER=%s).",
                    "Only sensible recovery with equal seasonal maxima and zero",
                    "minima is mapped; total-heat coefficients cannot be used as latent effectiveness."
                ),
                handler$AHU_ID[[1L]],
                code
            ),
            class = "destep_unsupported_hvac_heat_recovery"
        )
    }
    properties <- hvac__read_ahu_properties(dest, handler$AHU_ID[[1L]])
    resistance <- properties[properties$name == "AHU_HEAT_RECOVER_RESISTANCE"]
    checkmate::assert_integerish(
        handler$AHURES,
        len = 1L,
        lower = 0,
        any.missing = FALSE
    )
    # A specified resistance must not vanish into the existing generic fan
    # defaults. Duct-network ownership and pressure/power mapping need their
    # own implementation; do not claim support for those source inputs here.
    if (
        hvac__has_duct_network(handler$AHURES[[1L]]) ||
            nrow(resistance) > 0L &&
                (anyNA(resistance$data_double) ||
                    anyNA(resistance$data_long) ||
                    any(resistance$data_double != 0) ||
                    any(resistance$data_long != 0))
    ) {
        abort(
            "Heat recovery with a source duct network or nonzero pressure loss is not yet mapped.",
            class = "destep_unsupported_hvac_heat_recovery"
        )
    }
    list(
        type = "Sensible",
        status = "constant_sensible",
        sensible_effectiveness = coefficients[[2L]],
        latent_effectiveness = 0,
        effectiveness_origin = "equal DeST seasonal maxima; no flow-dependence data",
        target_assumptions = paste(
            "Plate exchanger; same effectiveness at 75 and 100 percent flow;",
            "native economizer lockout; no added outlet temperature limit, frost protection or auxiliary power;",
            "heat-recovery pressure loss is not separately mapped; existing target fan defaults are used"
        )
    )
}

# Validate paired bounds at matching source hours, decoding each referenced
# schedule only once even when several rooms share it. Return extrema for
# capability checks; extrema alone cannot detect crossing hourly bounds.
hvac__rh_bounds <- function(dest, minimum_ids, maximum_ids, labels) {
    checkmate::assert_integerish(minimum_ids, lower = 1L, any.missing = FALSE)
    checkmate::assert_integerish(
        maximum_ids,
        len = length(minimum_ids),
        lower = 1L,
        any.missing = FALSE
    )
    checkmate::assert_character(
        labels,
        len = length(minimum_ids),
        any.missing = FALSE
    )
    ids <- unique(as.integer(c(minimum_ids, maximum_ids)))
    decoded <- schedule_store__read_values(
        dest,
        ids,
        context = "relative-humidity"
    )
    for (key in names(decoded)) {
        checkmate::assert_numeric(
            decoded[[key]],
            len = DEST_HOURS_PER_YEAR,
            lower = 0,
            upper = 1,
            finite = TRUE,
            any.missing = FALSE,
            .var.name = paste("relative-humidity schedule", key)
        )
    }
    min_keys <- as.character(as.integer(minimum_ids))
    max_keys <- as.character(as.integer(maximum_ids))
    # Each pair owns a separate diagnostic; vectors compare all 8760 hours.
    extrema <- vapply(
        seq_along(minimum_ids),
        function(i) {
            control__assert_rh_bounds(
                decoded[[min_keys[[i]]]],
                decoded[[max_keys[[i]]]],
                context_label = labels[[i]],
                min_id = minimum_ids[[i]],
                max_id = maximum_ids[[i]],
                class = "destep_invalid_hvac_humidity_control"
            )
        },
        numeric(2L)
    )
    list(maximum_lower = extrema[1L, ], minimum_upper = extrema[2L, ])
}

# A schedule shared with room RH can already be scaled to percent. Keep that
# conversion's unit decision rather than scaling the same source twice.
hvac__supply_rh_reference <- function(dest, id) {
    schedule_index <- schedule_store__index(dest)
    rows <- if (length(id) == 1L && !is.na(id)) {
        collapse::whichv(schedule_index$SCHEDULE_ID, id)
    } else {
        integer()
    }
    row <- collapse::ss(schedule_index, rows, check = FALSE)
    checkmate::assert_data_frame(row, nrows = 1L)
    percent_ids <- setdiff(
        schedule_store__rh_ids(dest),
        schedule_store__shared_rh_ids(dest)
    )
    list(name = row$NAME[[1L]], divisor = if (id %in% percent_ids) 100 else 1)
}

# Read humidity constraints independently of humidifier presence. A missing
# humidifier does not remove cooling-coil or supply-air humidity requirements;
# retain absent equipment without silently dropping the source controls.
hvac__air_treatment_source <- function(dest, system_id) {
    ahu_cols <- c(
        "AHU_ID",
        "AHURES",
        "HUMIDIFIER",
        "HEAT_RECOVER",
        "MIN_T_EX_COEF",
        "MAX_T_EX_COEF",
        "MIN_D_EX_COEF",
        "MAX_D_EX_COEF"
    )
    handlers <- hvac__read_table(dest, "AHU")
    checkmate::assert_names(
        names(handlers),
        must.include = c("OF_AC_SYS", ahu_cols)
    )
    handler_rows <- if (length(system_id) == 1L && !is.na(system_id)) {
        collapse::whichv(handlers$OF_AC_SYS, system_id)
    } else {
        integer()
    }
    handler <- collapse::ss(handlers, handler_rows, ahu_cols, check = FALSE)
    checkmate::assert_data_frame(handler, nrows = 1L)
    type <- handler$HUMIDIFIER[[1L]]
    checkmate::assert_choice(
        as.character(type),
        as.character(c(
            DEST_AHU_HUMIDIFIER$none,
            1L,
            DEST_AHU_HUMIDIFIER$electric,
            3L
        ))
    )
    recovery <- handler$HEAT_RECOVER[[1L]]
    heat_recovery <- hvac__heat_recovery_source(dest, handler)
    result <- list(
        system_id = system_id,
        ahu_id = handler$AHU_ID[[1L]],
        humidifier_code = type,
        heat_recovery_code = recovery,
        heat_recovery = heat_recovery,
        heat_recovery_raw = collapse::qDF(collapse::get_vars(
            handler,
            c(
                "MIN_T_EX_COEF",
                "MAX_T_EX_COEF",
                "MIN_D_EX_COEF",
                "MAX_D_EX_COEF"
            )
        )),
        status = "absent",
        target_type = "None",
        dehumidification = "inactive_unrestricted_upper_rh",
        supply_humidity_control = "unrestricted",
        controls = NULL
    )
    ac_sys <- hvac__read_table(dest, "AC_SYS")
    checkmate::assert_names(
        names(ac_sys),
        must.include = c("AC_SYS_ID", "SUPPLY_STATE_FLAG")
    )
    sys_rows <- if (length(system_id) == 1L && !is.na(system_id)) {
        collapse::whichv(ac_sys$AC_SYS_ID, system_id)
    } else {
        integer()
    }
    state <- ac_sys$SUPPLY_STATE_FLAG[sys_rows]
    if (length(state) != 1L || is.na(state) || state != 0L) {
        abort(
            "User-prescribed supply humidity needs a separate control mapping.",
            class = "destep_unsupported_hvac_humidity_control"
        )
    }
    controls <- hvac__conditioned_controls(dest)
    controls <- controls[controls$OF_AC_SYS == system_id]
    control__assert_humidity_schedules(controls)
    supply_ids <- vapply(
        c("AC_SYS_MINF_SCH", "AC_SYS_MAXF_SCH"),
        function(name) hvac__system_property(dest, system_id, name),
        integer(1L),
        USE.NAMES = FALSE
    )
    bounds <- hvac__rh_bounds(
        dest,
        c(controls$SET_RH_MIN_SCHEDULE, supply_ids[[1L]]),
        c(controls$SET_RH_MAX_SCHEDULE, supply_ids[[2L]]),
        c(paste("ROOM", controls$ROOM_ID), paste("AC_SYS", system_id, "supply"))
    )
    room_rows <- seq_len(nrow(controls))
    supply_row <- nrow(controls) + 1L
    lower <- bounds$maximum_lower[room_rows]
    supply_lower <- bounds$maximum_lower[[supply_row]]
    supply_upper <- bounds$minimum_upper[[supply_row]]
    result$maximum_room_minimum_rh <- lower
    result$minimum_room_maximum_rh <- bounds$minimum_upper[room_rows]
    result$supply_minimum_rh_schedule_id <- supply_ids[[1L]]
    result$supply_maximum_rh_schedule_id <- supply_ids[[2L]]
    result$maximum_supply_minimum_rh <- supply_lower
    result$minimum_supply_maximum_rh <- supply_upper
    result$humidity_control_status <- "unrestricted"
    result$controls <- controls
    # Source RH requirements select native target feedback, not a guarantee of
    # satisfaction. DeST's AHU optimization is not reproduced by the converter.
    dehumidifying_rooms <- which(bounds$minimum_upper[room_rows] < 1)
    if (length(dehumidifying_rooms)) {
        result$dehumidification <- "native_cooling_coil"
        result$humidity_control_status <- if (nrow(controls) == 1L) {
            "single_zone_room_maximum"
        } else {
            "multizone_room_maximum"
        }
    }
    if (
        nrow(controls) > 1L &&
            (length(dehumidifying_rooms) > 0L ||
                (type == DEST_AHU_HUMIDIFIER$electric && any(lower > 0)))
    ) {
        # Native managers otherwise impose fixed moisture limits absent from
        # DeST. These finite target guards are not source physical parameters.
        result$target_humidity_ratio_bounds <- c(minimum = 1e-9, maximum = 1)
    }
    # A supply RH ceiling requires temperature-dependent control. A room-only
    # humidifier setpoint cannot enforce it, even with zero minimum demand.
    if (supply_upper < 1) {
        abort(
            sprintf(
                "AC_SYS %s has a supply-RH upper limit below 100%%; this control is not yet mapped.",
                system_id
            ),
            class = "destep_unsupported_hvac_humidity_control"
        )
    }
    if (type == DEST_AHU_HUMIDIFIER$none) {
        if (any(lower > 0) || supply_lower > 0) {
            # Preserve the absent source device. Room moisture gains may meet
            # the lower bound naturally; do not assert a simulated shortfall.
            result$humidity_control_status <- "no_source_humidifier"
            warn(
                sprintf(
                    paste(
                        "AC_SYS %s has positive room/supply RH lower requirements but AHU %s has no humidifier.",
                        "No humidifier is added; those lower limits are not actively controlled."
                    ),
                    system_id,
                    handler$AHU_ID[[1L]]
                ),
                class = "destep_source_humidifier_absent"
            )
        }
        if (supply_lower > 0) {
            result$supply_humidity_control <- "no_source_humidifier"
        }
        return(result)
    }
    if (collapse::allv(lower, 0) && supply_lower == 0) {
        result$status <- "inactive_zero_lower_rh"
        return(result)
    }
    # Native electric steam generation is not an equivalent energy source for
    # externally supplied steam or spray humidification. Do not guess a fuel.
    if (type != DEST_AHU_HUMIDIFIER$electric) {
        abort(
            sprintf(
                paste(
                    "AC_SYS %s AHU %s has active HUMIDIFIER=%s.",
                    "External steam/spray humidification is not yet mapped;",
                    "it cannot be disabled or replaced by electric steam."
                ),
                system_id,
                handler$AHU_ID[[1L]],
                type
            ),
            class = "destep_unsupported_hvac_humidifier"
        )
    }
    if (nrow(controls) != 1L && supply_lower > 0) {
        abort(
            sprintf(
                paste(
                    "AC_SYS %s requires multizone supply-RH control;",
                    "only room-RH control is mapped for shared humidifiers."
                ),
                system_id
            ),
            class = "destep_unsupported_hvac_humidity_control"
        )
    }
    result$status <- "native_electric_steam"
    result$humidity_control_status <- if (
        result$dehumidification == "native_cooling_coil"
    ) {
        "single_zone_room_range"
    } else {
        "single_zone_room_minimum"
    }
    result$target_type <- "Humidifier:Steam:Electric"
    if (nrow(controls) > 1L) {
        result$humidity_control_status <- if (
            result$dehumidification == "native_cooling_coil"
        ) {
            "multizone_room_range"
        } else {
            "multizone_room_minimum"
        }
    }
    if (supply_lower > 0) {
        result$supply_humidity_control <- "ems_minimum_rh"
        result$humidity_control_status <- "single_zone_room_and_supply"
        result$supply_rh <- hvac__supply_rh_reference(dest, supply_ids[[1L]])
    }
    result$capacity_origin <- "EnergyPlus autosizing; no source rating"
    result$power_origin <- "EnergyPlus autosizing; 100 percent electric-to-steam efficiency"
    result
}

# Persist source equipment and control coverage in the final IDF header. The
# main converter rebuilds that header after template expansion and transition.
hvac__air_treatment_comments <- function(treatment) {
    vapply(
        treatment,
        function(item) {
            sprintf(
                "destep AC_SYS %s AHU %s: HUMIDIFIER=%s; conversion=%s; humidity_control=%s; dehumidification=%s; supply_humidity_control=%s; HEAT_RECOVER=%s.%s%s",
                item$system_id,
                item$ahu_id,
                item$humidifier_code,
                item$status,
                item$humidity_control_status,
                item$dehumidification,
                item$supply_humidity_control,
                item$heat_recovery_code,
                if (item$dehumidification == "native_cooling_coil") {
                    paste0(
                        " EnergyPlus native humidity override may supersede the temperature target;",
                        " source temperature/RH requirements may remain unmet.",
                        " DeST AHU optimization is not reproduced; no reheat is added for humidity control."
                    )
                } else {
                    ""
                },
                if (item$supply_humidity_control == "ems_minimum_rh") {
                    paste0(
                        " Supply minimum RH uses current supply-fan outlet temperature and barometric pressure;",
                        " EMS converts the lower bound to humidity ratio for the existing humidifier.",
                        " Equipment capacity and conflicting requirements can leave targets unmet."
                    )
                } else if (!is.null(item$target_humidity_ratio_bounds)) {
                    paste0(
                        " Multizone room RH uses native critical-zone humidity control;",
                        " target numerical humidity-ratio guards are 1e-9 to 1 kg/kg, not source limits.",
                        " Demands outside these guards are not represented;",
                        " low-load controller behavior, capacity and saturation can leave room targets unmet."
                    )
                } else {
                    ""
                }
            )
        },
        character(1L)
    )
}

# Build pure EMS object specifications and provenance for converting a source
# supply-RH lower bound at the final supply node into the humidifier's humidity
# ratio setpoint. Fan heat changes RH but leaves humidity ratio unchanged; cache
# native room demand before overriding its node to avoid feedback drift.
hvac__supply_rh_ems_spec <- function(
    treatment,
    system_name,
    schedule_name,
    humidifier_outlet_node,
    supply_fan_outlet_node
) {
    if (treatment$supply_humidity_control != "ems_minimum_rh") {
        return(list(
            specs = list(),
            ems_provenance = ems__empty_provenance()
        ))
    }
    checkmate::assert_string(system_name, min.chars = 1L)
    checkmate::assert_string(schedule_name, min.chars = 1L)
    checkmate::assert_string(humidifier_outlet_node, min.chars = 1L)
    checkmate::assert_string(supply_fan_outlet_node, min.chars = 1L)

    prefix <- paste0(EP_EMS_PREFIXES$supply_rh, treatment$system_id)
    # This is a change of moist-air coordinates, not a source solver or a
    # capacity override. Refresh during HVAC iteration as steam changes T.
    convert_lines <- c(
        sprintf(
            "SET Fraction = %s_RH / %s",
            prefix,
            treatment$supply_rh$divisor
        ),
        sprintf("SET %s_Minimum = %s_RoomTarget", prefix, prefix),
        "IF Fraction > 0",
        sprintf(
            "SET RequiredW = @WFnTdbRhPb %s_T Fraction %s_P",
            prefix,
            prefix
        ),
        sprintf(
            "SET %s_Minimum = @MAX %s_RoomTarget RequiredW",
            prefix,
            prefix
        ),
        "ENDIF"
    )
    program_names <- c(paste0(prefix, "_Cache"), paste0(prefix, "_Convert"))
    specs <- list(
        `EnergyManagementSystem:Sensor` = list(
            name = paste0(prefix, "_T"),
            output_variable_or_output_meter_index_key_name = supply_fan_outlet_node,
            output_variable_or_output_meter_name = "System Node Temperature"
        ),
        `EnergyManagementSystem:Sensor` = list(
            name = paste0(prefix, "_P"),
            output_variable_or_output_meter_index_key_name = "Environment",
            output_variable_or_output_meter_name = "Site Outdoor Air Barometric Pressure"
        ),
        `EnergyManagementSystem:Sensor` = list(
            name = paste0(prefix, "_RH"),
            output_variable_or_output_meter_index_key_name = schedule_name,
            output_variable_or_output_meter_name = "Schedule Value"
        ),
        `EnergyManagementSystem:Sensor` = list(
            name = paste0(prefix, "_RoomMinimum"),
            output_variable_or_output_meter_index_key_name = humidifier_outlet_node,
            output_variable_or_output_meter_name = "System Node Setpoint Minimum Humidity Ratio"
        ),
        `EnergyManagementSystem:GlobalVariable` = list(
            variables = paste0(prefix, "_RoomTarget")
        ),
        `EnergyManagementSystem:Actuator` = list(
            name = paste0(prefix, "_Minimum"),
            actuated_component_unique_name = humidifier_outlet_node,
            actuated_component_type = "System Node Setpoint",
            actuated_component_control_type = "Humidity Ratio Minimum Setpoint"
        ),
        `EnergyManagementSystem:Program` = list(
            name = program_names[[1L]],
            lines = sprintf(
                "SET %s_RoomTarget = %s_RoomMinimum",
                prefix,
                prefix
            )
        ),
        `EnergyManagementSystem:Program` = list(
            name = program_names[[2L]],
            lines = convert_lines
        ),
        `EnergyManagementSystem:ProgramCallingManager` = list(
            name = paste0(prefix, "_AfterManagers"),
            energyplus_model_calling_point = "AfterPredictorAfterHVACManagers",
            programs = program_names
        ),
        `EnergyManagementSystem:ProgramCallingManager` = list(
            name = paste0(prefix, "_Iterations"),
            energyplus_model_calling_point = "InsideHVACSystemIterationLoop",
            programs = program_names[[2L]]
        )
    )
    provenance <- data.table::data.table(
        program = program_names,
        purpose = rep("supply_humidity", length(program_names)),
        requirement = rep("source_input", length(program_names)),
        zone_name = rep(NA_character_, length(program_names)),
        object_name = rep(system_name, length(program_names))
    )
    list(specs = specs, ems_provenance = provenance)
}
