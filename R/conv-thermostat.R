# ROOM_TYPE_DATA temperature setpoint schedules -> ZoneControl:Thermostat.
# Each EnergyPlus zone needs its own control object, but rooms with identical
# heating/cooling schedule IDs can share the same DualSetpoint object.
thermostat__convert <- function(
    dest,
    ep,
    options = destep_opts(),
    compile = TRUE
) {
    options <- conv__resolve_options(options)
    checkmate::assert_flag(compile)
    if (
        !db_has_rows(dest, "ROOM") ||
            !db_has_rows(dest, "ROOM_GROUP") ||
            !db_has_rows(dest, "ROOM_TYPE_DATA")
    ) {
        return(NULL)
    }

    thermostat <- control__room_table(dest)
    thermostat__assert_schedules(thermostat)
    if (options$thermostat_tolerance == "dest_startup") {
        control__assert_tolerance_schedules(thermostat)
    }

    # A room group can exist without setpoint schedules. Keep those rows in the
    # diagnostic table but do not create incomplete EnergyPlus controls.
    # Keep the predicate aligned with IdealLoads so unconditioned DeST rooms do
    # not become EnergyPlus controlled zones without EquipmentConnections.
    skip_reason <- control__room_skip_reason(
        thermostat,
        require_setpoints = TRUE
    )
    data.table::set(thermostat, NULL, "SKIP_REASON", skip_reason)
    data.table::set(thermostat, NULL, "CAN_CONVERT", is.na(skip_reason))
    data.table::set(
        thermostat,
        NULL,
        "ENERGYPLUS_SETPOINT_NAME",
        thermostat__setpoint_names(thermostat)
    )
    data.table::set(
        thermostat,
        NULL,
        "ENERGYPLUS_ZONE_CONTROL_NAME",
        make_unique_name(paste(thermostat$ROOM_NAME, "Thermostat"))
    )

    if (any(!thermostat$CAN_CONVERT)) {
        warn(
            sprintf(
                "Skipped %i ROOM row(s) that do not describe supported controlled zones.",
                sum(!thermostat$CAN_CONVERT)
            ),
            class = "destep_skipped_source_rows"
        )
    }

    converted <- thermostat[thermostat$CAN_CONVERT]
    if (nrow(converted) == 0L) {
        return(NULL)
    }

    repair_plan <- control__thermostat_repair_plan(dest)
    converted <- control__apply_heating_repair(converted, repair_plan)

    setpoint <- unique(converted[,
        c(
            "SET_T_MIN_SCHEDULE",
            "HEATING_SCHEDULE_NAME",
            "HEATING_SCHEDULE_REPAIRED",
            "SET_T_MAX_SCHEDULE",
            "COOLING_SCHEDULE_NAME",
            "ENERGYPLUS_SETPOINT_NAME"
        ),
        with = FALSE
    ])

    record_list <- list(
        control_type = thermostat__control_type_schedule(ep, compile = FALSE),
        setpoint = thermostat__setpoint_objects(ep, setpoint, compile = FALSE),
        control = thermostat__control_objects(ep, converted, compile = FALSE)
    )
    thermostat_records <- data.table::data.table(
        zone_name = converted$ROOM_NAME,
        control_name = converted$ENERGYPLUS_ZONE_CONTROL_NAME,
        control_type_schedule = rep(
            "DeST Dual Setpoint Control Type",
            nrow(converted)
        ),
        setpoint_name = converted$ENERGYPLUS_SETPOINT_NAME,
        heating_schedule = converted$HEATING_SCHEDULE_NAME,
        cooling_schedule = converted$COOLING_SCHEDULE_NAME
    )

    tolerance_records <- NULL
    tolerance_schedule_ids <- integer()
    if (options$thermostat_tolerance == "dest_startup") {
        tol <- control__evaluate_thermostat_tolerance(dest, converted)
        tolerance_records <- data.table::data.table(
            zone_name = converted$ROOM_NAME,
            ac_schedule = converted$AC_SCHEDULE_NAME,
            heating_schedule = converted$HEATING_SCHEDULE_NAME,
            cooling_schedule = converted$COOLING_SCHEDULE_NAME,
            ac_t_min_schedule = converted$AC_T_MIN_SCHEDULE_NAME,
            ac_t_max_schedule = converted$AC_T_MAX_SCHEDULE_NAME,
            tolerance_status = tol$TOLERANCE_STATUS,
            tolerance_reason = tol$TOLERANCE_REASON
        )
        active_tol <- tol$TOLERANCE_STATUS == "active"
        if (any(active_tol)) {
            tolerance_schedule_ids <- schedule_store__clean_ids(
                converted$AC_T_MIN_SCHEDULE[active_tol],
                converted$AC_T_MAX_SCHEDULE[active_tol]
            )
        }
    }

    schedule_ids <- schedule_store__clean_ids(
        setpoint$SET_T_MIN_SCHEDULE[!setpoint$HEATING_SCHEDULE_REPAIRED],
        setpoint$SET_T_MAX_SCHEDULE,
        tolerance_schedule_ids
    )
    facts <- list(
        table = thermostat,
        thermostat_records = thermostat_records,
        thermostat_tolerance_records = tolerance_records,
        derived_schedules = repair_plan$derived,
        schedule_ids = schedule_ids
    )

    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = facts
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, record_list),
        facts = facts
    )
}

# Non-zero setpoint IDs are explicit foreign keys to SCHEDULE_YEAR. Missing
# targets should stop conversion instead of silently creating broken references.
thermostat__assert_schedules <- function(thermostat) {
    has_heat <- !is.na(thermostat$SET_T_MIN_SCHEDULE) &
        thermostat$SET_T_MIN_SCHEDULE != 0L
    has_cool <- !is.na(thermostat$SET_T_MAX_SCHEDULE) &
        thermostat$SET_T_MAX_SCHEDULE != 0L
    unresolved_heat <- has_heat & is.na(thermostat$HEATING_SCHEDULE_NAME)
    unresolved_cool <- has_cool & is.na(thermostat$COOLING_SCHEDULE_NAME)

    if (!any(unresolved_heat | unresolved_cool)) {
        return(invisible(NULL))
    }

    unresolved <- thermostat[unresolved_heat | unresolved_cool]
    detail <- paste(
        sprintf(
            "%s: SET_T_MIN_SCHEDULE=%s, SET_T_MAX_SCHEDULE=%s",
            unresolved$ROOM_NAME,
            unresolved$SET_T_MIN_SCHEDULE,
            unresolved$SET_T_MAX_SCHEDULE
        ),
        collapse = "; "
    )

    stop(
        sprintf(
            "Cannot resolve ROOM_TYPE_DATA thermostat schedule(s) in SCHEDULE_YEAR: %s",
            detail
        ),
        call. = FALSE
    )
}

# A complete DeST thermostat needs both lower and upper temperature schedules.
# IS_AC_ROOM is deliberately not part of this predicate; it is diagnostic only.
thermostat__has_setpoints <- function(thermostat) {
    !is.na(thermostat$SET_T_MIN_SCHEDULE) &
        thermostat$SET_T_MIN_SCHEDULE != 0L &
        !is.na(thermostat$SET_T_MAX_SCHEDULE) &
        thermostat$SET_T_MAX_SCHEDULE != 0L
}

# Use stable schedule-ID based names so identical ROOM_TYPE_DATA setpoint pairs
# share one ThermostatSetpoint:DualSetpoint object across all zones.
thermostat__setpoint_names <- function(thermostat) {
    data.table::fifelse(
        thermostat__has_setpoints(thermostat),
        sprintf(
            "DeST Dual Setpoint H%s C%s",
            thermostat$SET_T_MIN_SCHEDULE,
            thermostat$SET_T_MAX_SCHEDULE
        ),
        NA_character_
    )
}

# EnergyPlus uses control type 4 to select ThermostatSetpoint:DualSetpoint. A
# single constant schedule can be shared by every ZoneControl:Thermostat.
thermostat__control_type_schedule <- function(ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    conv__spec_records(
        ep,
        "Schedule:Constant",
        list(
            name = "DeST Dual Setpoint Control Type",
            schedule_type_limits_name = NULL,
            hourly_value = 4
        ),
        compile = compile
    )
}

# Create one shared DualSetpoint object for each distinct DeST lower/upper
# temperature schedule pair.
thermostat__setpoint_objects <- function(ep, setpoint, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (nrow(setpoint) == 0L) {
        return(NULL)
    }

    conv__spec_records(
        ep,
        "ThermostatSetpoint:DualSetpoint",
        list(
            name = setpoint$ENERGYPLUS_SETPOINT_NAME,
            heating_setpoint_temperature_schedule_name = setpoint$HEATING_SCHEDULE_NAME,
            cooling_setpoint_temperature_schedule_name = setpoint$COOLING_SCHEDULE_NAME
        ),
        compile = compile
    )
}

# Create one ZoneControl:Thermostat per room while reusing the shared dual
# setpoint object selected by the room type's schedule pair.
thermostat__control_objects <- function(ep, thermostat, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (nrow(thermostat) == 0L) {
        return(NULL)
    }

    zone_field <- conv__idd_field_name(ep, "ZoneControl:Thermostat", 2L)
    values <- list(
        name = thermostat$ENERGYPLUS_ZONE_CONTROL_NAME,
        control_type_schedule_name = "DeST Dual Setpoint Control Type",
        control_1_object_type = "ThermostatSetpoint:DualSetpoint",
        control_1_name = thermostat$ENERGYPLUS_SETPOINT_NAME
    )
    values[[zone_field]] <- thermostat$ROOM_NAME
    conv__spec_records(
        ep,
        "ZoneControl:Thermostat",
        values,
        compile = compile
    )
}
