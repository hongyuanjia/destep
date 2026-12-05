# Resolve the room-function control schedules that DeST Calload serializes for
# each room. ROOM_GROUP retains zone membership and the air-conditioned flag,
# while ROOM.TYPE selects the effective ROOM_TYPE_DATA schedule definitions.
control__room_table <- function(dest) {
    # Return a copy because downstream converters (thermostat, ideal loads)
    # annotate the returned data.table in place via data.table::set().
    data.table::copy(conv__cache_get(dest, "control_room_table", function() {
        control <- DBI::dbGetQuery(
            dest,
            "
            SELECT
                R.ID AS ROOM_ID,
                R.NAME AS ROOM_NAME,
                R.TYPE AS ROOM_TYPE_ID,
                T.ID AS ROOM_TYPE_DATA_ID,
                T.NAME AS ROOM_TYPE_NAME,
                R.OF_ROOM_GROUP,
                G.ROOM_GROUP_ID,
                G.NAME AS ROOM_GROUP_NAME,
                G.OF_AC_SYS,
                G.IS_AC_ROOM,
                T.AC_SCHEDULE_ID,
                S_AC.NAME AS AC_SCHEDULE_NAME,
                T.SET_T_MIN_SCHEDULE,
                S_T_MIN.NAME AS HEATING_SCHEDULE_NAME,
                T.SET_T_MAX_SCHEDULE,
                S_T_MAX.NAME AS COOLING_SCHEDULE_NAME,
                T.SET_RH_MIN_SCHEDULE,
                S_RH_MIN.NAME AS HUMIDIFYING_SCHEDULE_NAME,
                T.SET_RH_MAX_SCHEDULE,
                S_RH_MAX.NAME AS DEHUMIDIFYING_SCHEDULE_NAME,
                T.AC_T_MIN_SCHEDULE,
                T.AC_T_MAX_SCHEDULE,
                G.AC_SCHEDULE_ID AS ROOM_GROUP_AC_SCHEDULE_ID,
                G.SET_T_MIN_SCHEDULE AS ROOM_GROUP_SET_T_MIN_SCHEDULE,
                G.SET_T_MAX_SCHEDULE AS ROOM_GROUP_SET_T_MAX_SCHEDULE,
                G.SET_RH_MIN_SCHEDULE AS ROOM_GROUP_SET_RH_MIN_SCHEDULE,
                G.SET_RH_MAX_SCHEDULE AS ROOM_GROUP_SET_RH_MAX_SCHEDULE,
                G.AC_T_MIN_SCHEDULE AS ROOM_GROUP_AC_T_MIN_SCHEDULE,
                G.AC_T_MAX_SCHEDULE AS ROOM_GROUP_AC_T_MAX_SCHEDULE
            FROM ROOM R
            LEFT JOIN ROOM_GROUP G
            ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID
            LEFT JOIN ROOM_TYPE_DATA T
            ON R.TYPE = T.ID
            LEFT JOIN SCHEDULE_YEAR S_AC
            ON T.AC_SCHEDULE_ID = S_AC.SCHEDULE_ID
            LEFT JOIN SCHEDULE_YEAR S_T_MIN
            ON T.SET_T_MIN_SCHEDULE = S_T_MIN.SCHEDULE_ID
            LEFT JOIN SCHEDULE_YEAR S_T_MAX
            ON T.SET_T_MAX_SCHEDULE = S_T_MAX.SCHEDULE_ID
            LEFT JOIN SCHEDULE_YEAR S_RH_MIN
            ON T.SET_RH_MIN_SCHEDULE = S_RH_MIN.SCHEDULE_ID
            LEFT JOIN SCHEDULE_YEAR S_RH_MAX
            ON T.SET_RH_MAX_SCHEDULE = S_RH_MAX.SCHEDULE_ID
            ORDER BY R.ID
            "
        )
        data.table::setDT(control)
        # Resolve shared-unit names once for both bounds. Each resolution scans
        # source references, so separate calls repeat the same database work.
        n <- nrow(control)
        humidity_names <- schedule__relative_humidity_reference_names(
            dest,
            c(control$SET_RH_MIN_SCHEDULE, control$SET_RH_MAX_SCHEDULE),
            c(
                control$HUMIDIFYING_SCHEDULE_NAME,
                control$DEHUMIDIFYING_SCHEDULE_NAME
            )
        )
        data.table::set(
            control,
            NULL,
            "HUMIDIFYING_SCHEDULE_NAME",
            humidity_names[seq_len(n)]
        )
        data.table::set(
            control,
            NULL,
            "DEHUMIDIFYING_SCHEDULE_NAME",
            humidity_names[n + seq_len(n)]
        )
        control
    }))
}

# Classify rooms that cannot receive EnergyPlus zone controls or IdealLoads
# equipment while keeping every ROOM row available for conversion diagnostics.
# When require_setpoints = TRUE, rooms without both lower and upper temperature
# schedules are skipped before checking air-conditioning flags.
control__room_skip_reason <- function(rooms, require_setpoints = FALSE) {
    n <- nrow(rooms)
    if (n == 0L) {
        return(character())
    }
    missing_group <- is.na(rooms$ROOM_GROUP_ID)
    missing_type <- is.na(rooms$ROOM_TYPE_DATA_ID)
    missing_setpoints <- if (require_setpoints) {
        is.na(rooms$SET_T_MIN_SCHEDULE) |
            rooms$SET_T_MIN_SCHEDULE == 0L |
            is.na(rooms$SET_T_MAX_SCHEDULE) |
            rooms$SET_T_MAX_SCHEDULE == 0L
    } else {
        rep(FALSE, n)
    }
    missing_ac_flag <- is.na(rooms$IS_AC_ROOM)
    non_ac_room <- !missing_ac_flag & rooms$IS_AC_ROOM == 0L
    missing_ac_schedule <- is.na(rooms$AC_SCHEDULE_ID) |
        rooms$AC_SCHEDULE_ID == 0L

    data.table::fcase(
        missing_group                                         ,
        "ROOM.OF_ROOM_GROUP does not reference ROOM_GROUP"    ,
        missing_type                                          ,
        "ROOM.TYPE does not reference ROOM_TYPE_DATA"         ,
        missing_setpoints                                     ,
        "ROOM_TYPE_DATA setpoint schedule is zero or missing" ,
        missing_ac_flag                                       ,
        "ROOM_GROUP.IS_AC_ROOM is missing"                    ,
        non_ac_room                                           ,
        "ROOM_GROUP.IS_AC_ROOM is zero"                       ,
        missing_ac_schedule                                   ,
        "ROOM_TYPE_DATA.AC_SCHEDULE_ID is zero or missing"    ,
        default = NA_character_
    )
}

# Air-conditioned rooms with a non-zero ROOM_TYPE_DATA availability schedule
# must resolve to SCHEDULE_YEAR before IdealLoads or HVAC controls are created.
control__assert_schedules <- function(rooms) {
    needs_schedule <- !is.na(rooms$IS_AC_ROOM) &
        rooms$IS_AC_ROOM != 0L &
        !is.na(rooms$AC_SCHEDULE_ID) &
        rooms$AC_SCHEDULE_ID != 0L
    unresolved <- needs_schedule & is.na(rooms$AC_SCHEDULE_NAME)

    if (!any(unresolved)) {
        return(invisible(NULL))
    }

    rows <- rooms[unresolved]
    detail <- paste(
        sprintf(
            "%s: AC_SCHEDULE_ID=%s",
            rows$ROOM_NAME,
            rows$AC_SCHEDULE_ID
        ),
        collapse = "; "
    )

    stop(
        sprintf(
            "Cannot resolve ROOM_TYPE_DATA ideal-loads schedule(s) in SCHEDULE_YEAR: %s",
            detail
        ),
        call. = FALSE
    )
}

# Fail before object generation when a conditioned room has a one-sided or
# dangling humidity schedule pair, because inventing a fallback would change
# the DeST moisture-control boundary frozen by H0.
control__assert_humidity_schedules <- function(rooms) {
    supported <- !is.na(rooms$IS_AC_ROOM) &
        rooms$IS_AC_ROOM != 0L &
        !is.na(rooms$AC_SCHEDULE_ID) &
        rooms$AC_SCHEDULE_ID != 0L
    has_min <- !is.na(rooms$SET_RH_MIN_SCHEDULE) &
        rooms$SET_RH_MIN_SCHEDULE != 0L
    has_max <- !is.na(rooms$SET_RH_MAX_SCHEDULE) &
        rooms$SET_RH_MAX_SCHEDULE != 0L
    incomplete <- supported & xor(has_min, has_max)
    unresolved <- supported &
        ((has_min & is.na(rooms$HUMIDIFYING_SCHEDULE_NAME)) |
            (has_max & is.na(rooms$DEHUMIDIFYING_SCHEDULE_NAME)))

    if (!any(incomplete | unresolved)) {
        return(invisible(NULL))
    }

    rows <- rooms[incomplete | unresolved]
    detail <- paste(
        sprintf(
            paste0(
                "%s: SET_RH_MIN_SCHEDULE=%s, SET_RH_MAX_SCHEDULE=%s"
            ),
            rows$ROOM_NAME,
            rows$SET_RH_MIN_SCHEDULE,
            rows$SET_RH_MAX_SCHEDULE
        ),
        collapse = "; "
    )
    stop(
        sprintf(
            "Cannot resolve complete ROOM_TYPE_DATA humidity schedule pair(s): %s",
            detail
        ),
        call. = FALSE
    )
}

# Validate an 8,760-hour pair of lower/upper relative-humidity schedules in
# DeST fractional [0, 1] units and return their extrema. Failing at the first
# crossing hour prevents invalid humidity bands in both schedules and HVAC.
control__assert_rh_bounds <- function(
    lower,
    upper,
    context_label,
    min_id = NULL,
    max_id = NULL,
    class = NULL
) {
    crossing <- collapse::whichv(lower > upper, TRUE)
    if (length(crossing) > 0L) {
        hour <- crossing[[1L]]
        message <- if (!is.null(min_id) && !is.null(max_id)) {
            sprintf(
                "%s: minimum RH lower schedule %s exceeds upper schedule %s at source hour %i (DeST hour index %i; schedules %s/%s: %.8g > %.8g).",
                context_label,
                min_id,
                max_id,
                hour,
                hour - 1L,
                min_id,
                max_id,
                lower[[hour]],
                upper[[hour]]
            )
        } else {
            sprintf(
                "%s: minimum RH exceeds maximum RH at source hour %i (DeST hour index %i: %.8g > %.8g).",
                context_label,
                hour,
                hour - 1L,
                lower[[hour]],
                upper[[hour]]
            )
        }
        abort(message, class = class)
    }
    c(
        maximum_lower = collapse::fmax(lower, na.rm = FALSE),
        minimum_upper = collapse::fmin(upper, na.rm = FALSE)
    )
}
