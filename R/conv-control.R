# Authoritative room-control resolver and schedule-pair validator.
# Sits directly above conv-schedule-store.R with zero calls into conv-schedule.R
# or conv-room-relation.R.

# Construct an empty room-control table with the canonical column schema so
# callers and tests observe identical columns on empty or partial fixtures.
control__empty_room_table <- function() {
    data.table::data.table(
        ROOM_ID = integer(),
        ROOM_NAME = character(),
        ROOM_VOLUME = numeric(),
        ROOM_TYPE_ID = integer(),
        ROOM_TYPE_DATA_ID = integer(),
        ROOM_TYPE_NAME = character(),
        OF_ROOM_GROUP = integer(),
        ROOM_GROUP_ID = integer(),
        ROOM_GROUP_NAME = character(),
        OF_AC_SYS = integer(),
        IS_AC_ROOM = integer(),
        AC_SCHEDULE_ID = integer(),
        AC_SCHEDULE_NAME = character(),
        SET_T_MIN_SCHEDULE = integer(),
        HEATING_SCHEDULE_NAME = character(),
        SET_T_MAX_SCHEDULE = integer(),
        COOLING_SCHEDULE_NAME = character(),
        SET_RH_MIN_SCHEDULE = integer(),
        HUMIDIFYING_SCHEDULE_NAME = character(),
        SET_RH_MAX_SCHEDULE = integer(),
        DEHUMIDIFYING_SCHEDULE_NAME = character(),
        AC_T_MIN_SCHEDULE = integer(),
        AC_T_MIN_SCHEDULE_NAME = character(),
        AC_T_MAX_SCHEDULE = integer(),
        AC_T_MAX_SCHEDULE_NAME = character(),
        ROOM_GROUP_AC_SCHEDULE_ID = integer(),
        ROOM_GROUP_SET_T_MIN_SCHEDULE = integer(),
        ROOM_GROUP_SET_T_MAX_SCHEDULE = integer(),
        ROOM_GROUP_SET_RH_MIN_SCHEDULE = integer(),
        ROOM_GROUP_SET_RH_MAX_SCHEDULE = integer(),
        ROOM_GROUP_AC_T_MIN_SCHEDULE = integer(),
        ROOM_GROUP_AC_T_MAX_SCHEDULE = integer()
    )
}

# Resolve the room-function control schedules that DeST Calload serializes for
# each room. ROOM_GROUP retains zone membership and the air-conditioned flag,
# while ROOM.TYPE selects the effective ROOM_TYPE_DATA schedule definitions.
# Optional columns omitted by minimal unit-test fixtures resolve to typed NAs
# so every downstream control, schedule, and ventilation consumer shares cached
# ROOM, ROOM_GROUP, and ROOM_TYPE_DATA reads plus in-memory schedule-index
# matching (eliminating 5 unindexed LEFT JOIN SCHEDULE_YEAR clauses).
control__room_table <- function(dest) {
    # Return a copy because downstream converters (thermostat, ideal loads)
    # annotate the returned data.table in place via data.table::set().
    data.table::copy(conv__cache_get(dest, "control_room_table", function() {
        required <- list(
            ROOM = c("ID", "TYPE", "OF_ROOM_GROUP"),
            ROOM_GROUP = c("ROOM_GROUP_ID"),
            ROOM_TYPE_DATA = c("ID")
        )
        if (!db_has_schema(dest, required)) {
            return(control__empty_room_table())
        }

        room_dt <- db__read_table_cached(dest, "ROOM")
        if (nrow(room_dt) == 0L) {
            return(control__empty_room_table())
        }
        group_dt <- db__read_table_cached(dest, "ROOM_GROUP")
        type_dt <- db__read_table_cached(dest, "ROOM_TYPE_DATA")

        room_fields <- names(room_dt)
        group_fields <- names(group_dt)
        type_fields <- names(type_dt)
        has_schedule_year <- "SCHEDULE_YEAR" %in%
            db_list_tables(dest) &&
            db_has_fields(dest, "SCHEDULE_YEAR", c("SCHEDULE_ID", "NAME"))

        has_ac <- "AC_SCHEDULE_ID" %in% type_fields
        has_t_min <- "SET_T_MIN_SCHEDULE" %in% type_fields
        has_t_max <- "SET_T_MAX_SCHEDULE" %in% type_fields
        has_rh_min <- "SET_RH_MIN_SCHEDULE" %in% type_fields
        has_rh_max <- "SET_RH_MAX_SCHEDULE" %in% type_fields
        has_ac_t_min <- "AC_T_MIN_SCHEDULE" %in% type_fields
        has_ac_t_max <- "AC_T_MAX_SCHEDULE" %in% type_fields

        dup_keys <- collapse::any_duplicated(collapse::na_rm(
            group_dt$ROOM_GROUP_ID
        )) ||
            collapse::any_duplicated(collapse::na_rm(type_dt$ID))

        if (dup_keys) {
            # Preserve exact SQL LEFT JOIN multiplicity when a malformed source
            # contains duplicate ROOM_GROUP or ROOM_TYPE_DATA keys.
            opt_col <- function(fields, alias, col, out_name, sql_type) {
                if (col %in% fields) {
                    sprintf("%s.%s AS %s", alias, col, out_name)
                } else {
                    sprintf("CAST(NULL AS %s) AS %s", sql_type, out_name)
                }
            }
            select_cols <- c(
                "R.ID AS ROOM_ID",
                opt_col(room_fields, "R", "NAME", "ROOM_NAME", "TEXT"),
                if ("VOLUME" %in% room_fields) {
                    "ROUND(R.VOLUME, 3) AS ROOM_VOLUME"
                } else {
                    "CAST(NULL AS REAL) AS ROOM_VOLUME"
                },
                "R.TYPE AS ROOM_TYPE_ID",
                "T.ID AS ROOM_TYPE_DATA_ID",
                opt_col(type_fields, "T", "NAME", "ROOM_TYPE_NAME", "TEXT"),
                "R.OF_ROOM_GROUP",
                "G.ROOM_GROUP_ID",
                opt_col(group_fields, "G", "NAME", "ROOM_GROUP_NAME", "TEXT"),
                opt_col(group_fields, "G", "OF_AC_SYS", "OF_AC_SYS", "INTEGER"),
                opt_col(
                    group_fields,
                    "G",
                    "IS_AC_ROOM",
                    "IS_AC_ROOM",
                    "INTEGER"
                ),
                opt_col(
                    type_fields,
                    "T",
                    "AC_SCHEDULE_ID",
                    "AC_SCHEDULE_ID",
                    "INTEGER"
                ),
                "CAST(NULL AS TEXT) AS AC_SCHEDULE_NAME",
                opt_col(
                    type_fields,
                    "T",
                    "SET_T_MIN_SCHEDULE",
                    "SET_T_MIN_SCHEDULE",
                    "INTEGER"
                ),
                "CAST(NULL AS TEXT) AS HEATING_SCHEDULE_NAME",
                opt_col(
                    type_fields,
                    "T",
                    "SET_T_MAX_SCHEDULE",
                    "SET_T_MAX_SCHEDULE",
                    "INTEGER"
                ),
                "CAST(NULL AS TEXT) AS COOLING_SCHEDULE_NAME",
                opt_col(
                    type_fields,
                    "T",
                    "SET_RH_MIN_SCHEDULE",
                    "SET_RH_MIN_SCHEDULE",
                    "INTEGER"
                ),
                "CAST(NULL AS TEXT) AS HUMIDIFYING_SCHEDULE_NAME",
                opt_col(
                    type_fields,
                    "T",
                    "SET_RH_MAX_SCHEDULE",
                    "SET_RH_MAX_SCHEDULE",
                    "INTEGER"
                ),
                "CAST(NULL AS TEXT) AS DEHUMIDIFYING_SCHEDULE_NAME",
                opt_col(
                    type_fields,
                    "T",
                    "AC_T_MIN_SCHEDULE",
                    "AC_T_MIN_SCHEDULE",
                    "INTEGER"
                ),
                "CAST(NULL AS TEXT) AS AC_T_MIN_SCHEDULE_NAME",
                opt_col(
                    type_fields,
                    "T",
                    "AC_T_MAX_SCHEDULE",
                    "AC_T_MAX_SCHEDULE",
                    "INTEGER"
                ),
                "CAST(NULL AS TEXT) AS AC_T_MAX_SCHEDULE_NAME",
                opt_col(
                    group_fields,
                    "G",
                    "AC_SCHEDULE_ID",
                    "ROOM_GROUP_AC_SCHEDULE_ID",
                    "INTEGER"
                ),
                opt_col(
                    group_fields,
                    "G",
                    "SET_T_MIN_SCHEDULE",
                    "ROOM_GROUP_SET_T_MIN_SCHEDULE",
                    "INTEGER"
                ),
                opt_col(
                    group_fields,
                    "G",
                    "SET_T_MAX_SCHEDULE",
                    "ROOM_GROUP_SET_T_MAX_SCHEDULE",
                    "INTEGER"
                ),
                opt_col(
                    group_fields,
                    "G",
                    "SET_RH_MIN_SCHEDULE",
                    "ROOM_GROUP_SET_RH_MIN_SCHEDULE",
                    "INTEGER"
                ),
                opt_col(
                    group_fields,
                    "G",
                    "SET_RH_MAX_SCHEDULE",
                    "ROOM_GROUP_SET_RH_MAX_SCHEDULE",
                    "INTEGER"
                ),
                opt_col(
                    group_fields,
                    "G",
                    "AC_T_MIN_SCHEDULE",
                    "ROOM_GROUP_AC_T_MIN_SCHEDULE",
                    "INTEGER"
                ),
                opt_col(
                    group_fields,
                    "G",
                    "AC_T_MAX_SCHEDULE",
                    "ROOM_GROUP_AC_T_MAX_SCHEDULE",
                    "INTEGER"
                )
            )
            query <- paste(
                "SELECT",
                paste(select_cols, collapse = ",\n    "),
                "FROM ROOM R",
                "LEFT JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID",
                "LEFT JOIN ROOM_TYPE_DATA T ON R.TYPE = T.ID",
                "ORDER BY R.ID",
                sep = "\n"
            )
            control <- data.table::setDT(DBI::dbGetQuery(dest, query))
        } else {
            if (nrow(room_dt) > 1L) {
                ord <- collapse::radixorderv(room_dt$ID, na.last = FALSE)
                room_dt <- collapse::ss(room_dt, ord, check = FALSE)
            }
            n <- nrow(room_dt)
            g_idx <- db__match_key(
                room_dt$OF_ROOM_GROUP,
                group_dt$ROOM_GROUP_ID
            )
            t_idx <- db__match_key(room_dt$TYPE, type_dt$ID)

            opt_room <- function(col, na_val) {
                if (col %in% room_fields) {
                    room_dt[[col]]
                } else {
                    rep(na_val, n)
                }
            }
            opt_joined <- function(dt, fields, idx, col, na_val) {
                if (col %in% fields) {
                    dt[[col]][idx]
                } else {
                    rep(na_val, n)
                }
            }
            room_volume <- if ("VOLUME" %in% room_fields) {
                round(as.numeric(room_dt$VOLUME), 3L)
            } else {
                rep(NA_real_, n)
            }
            control <- data.table::data.table(
                ROOM_ID = room_dt$ID,
                ROOM_NAME = as.character(opt_room("NAME", NA_character_)),
                ROOM_VOLUME = room_volume,
                ROOM_TYPE_ID = room_dt$TYPE,
                ROOM_TYPE_DATA_ID = type_dt$ID[t_idx],
                ROOM_TYPE_NAME = as.character(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "NAME",
                    NA_character_
                )),
                OF_ROOM_GROUP = room_dt$OF_ROOM_GROUP,
                ROOM_GROUP_ID = group_dt$ROOM_GROUP_ID[g_idx],
                ROOM_GROUP_NAME = as.character(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "NAME",
                    NA_character_
                )),
                OF_AC_SYS = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "OF_AC_SYS",
                    NA_integer_
                )),
                IS_AC_ROOM = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "IS_AC_ROOM",
                    NA_integer_
                )),
                AC_SCHEDULE_ID = as.integer(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "AC_SCHEDULE_ID",
                    NA_integer_
                )),
                AC_SCHEDULE_NAME = rep(NA_character_, n),
                SET_T_MIN_SCHEDULE = as.integer(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "SET_T_MIN_SCHEDULE",
                    NA_integer_
                )),
                HEATING_SCHEDULE_NAME = rep(NA_character_, n),
                SET_T_MAX_SCHEDULE = as.integer(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "SET_T_MAX_SCHEDULE",
                    NA_integer_
                )),
                COOLING_SCHEDULE_NAME = rep(NA_character_, n),
                SET_RH_MIN_SCHEDULE = as.integer(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "SET_RH_MIN_SCHEDULE",
                    NA_integer_
                )),
                HUMIDIFYING_SCHEDULE_NAME = rep(NA_character_, n),
                SET_RH_MAX_SCHEDULE = as.integer(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "SET_RH_MAX_SCHEDULE",
                    NA_integer_
                )),
                DEHUMIDIFYING_SCHEDULE_NAME = rep(NA_character_, n),
                AC_T_MIN_SCHEDULE = as.integer(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "AC_T_MIN_SCHEDULE",
                    NA_integer_
                )),
                AC_T_MIN_SCHEDULE_NAME = rep(NA_character_, n),
                AC_T_MAX_SCHEDULE = as.integer(opt_joined(
                    type_dt,
                    type_fields,
                    t_idx,
                    "AC_T_MAX_SCHEDULE",
                    NA_integer_
                )),
                AC_T_MAX_SCHEDULE_NAME = rep(NA_character_, n),
                ROOM_GROUP_AC_SCHEDULE_ID = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "AC_SCHEDULE_ID",
                    NA_integer_
                )),
                ROOM_GROUP_SET_T_MIN_SCHEDULE = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "SET_T_MIN_SCHEDULE",
                    NA_integer_
                )),
                ROOM_GROUP_SET_T_MAX_SCHEDULE = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "SET_T_MAX_SCHEDULE",
                    NA_integer_
                )),
                ROOM_GROUP_SET_RH_MIN_SCHEDULE = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "SET_RH_MIN_SCHEDULE",
                    NA_integer_
                )),
                ROOM_GROUP_SET_RH_MAX_SCHEDULE = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "SET_RH_MAX_SCHEDULE",
                    NA_integer_
                )),
                ROOM_GROUP_AC_T_MIN_SCHEDULE = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "AC_T_MIN_SCHEDULE",
                    NA_integer_
                )),
                ROOM_GROUP_AC_T_MAX_SCHEDULE = as.integer(opt_joined(
                    group_dt,
                    group_fields,
                    g_idx,
                    "AC_T_MAX_SCHEDULE",
                    NA_integer_
                ))
            )
        }

        # Resolve all five schedule names in memory against the cached
        # SCHEDULE_YEAR index instead of five unindexed SQL LEFT JOINs.
        n <- nrow(control)
        if (n > 0L && has_schedule_year) {
            sched_index <- schedule_store__index(dest)
            sched_ids <- sched_index$SCHEDULE_ID
            sched_names <- sched_index$NAME
            lookup_sched <- function(ids) {
                sched_names[db__match_key(ids, sched_ids)]
            }
            if (has_ac) {
                data.table::set(
                    control,
                    NULL,
                    "AC_SCHEDULE_NAME",
                    lookup_sched(control$AC_SCHEDULE_ID)
                )
            }
            if (has_t_min) {
                data.table::set(
                    control,
                    NULL,
                    "HEATING_SCHEDULE_NAME",
                    lookup_sched(control$SET_T_MIN_SCHEDULE)
                )
            }
            if (has_t_max) {
                data.table::set(
                    control,
                    NULL,
                    "COOLING_SCHEDULE_NAME",
                    lookup_sched(control$SET_T_MAX_SCHEDULE)
                )
            }
            if (has_rh_min) {
                data.table::set(
                    control,
                    NULL,
                    "HUMIDIFYING_SCHEDULE_NAME",
                    lookup_sched(control$SET_RH_MIN_SCHEDULE)
                )
            }
            if (has_rh_max) {
                data.table::set(
                    control,
                    NULL,
                    "DEHUMIDIFYING_SCHEDULE_NAME",
                    lookup_sched(control$SET_RH_MAX_SCHEDULE)
                )
            }
            if (has_ac_t_min) {
                data.table::set(
                    control,
                    NULL,
                    "AC_T_MIN_SCHEDULE_NAME",
                    lookup_sched(control$AC_T_MIN_SCHEDULE)
                )
            }
            if (has_ac_t_max) {
                data.table::set(
                    control,
                    NULL,
                    "AC_T_MAX_SCHEDULE_NAME",
                    lookup_sched(control$AC_T_MAX_SCHEDULE)
                )
            }
        }

        # Resolve shared-unit names once for both bounds. Each resolution scans
        # source references, so separate calls repeat the same database work.
        if (n > 0L && has_schedule_year && (has_rh_min || has_rh_max)) {
            humidity_names <- schedule_store__rh_reference_names(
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
        }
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

# Check effective conditioned-room humidity pairs hour by hour using decoded
# DeST fractional [0, 1] values from schedule_store__read_values().
control__assert_relative_humidity_bounds <- function(dest, values = NULL) {
    rooms <- control__room_table(dest)
    if (nrow(rooms) == 0L) {
        return(invisible(NULL))
    }
    keep <- !is.na(rooms$ROOM_GROUP_ID) &
        !is.na(rooms$ROOM_TYPE_DATA_ID) &
        !is.na(rooms$IS_AC_ROOM) &
        rooms$IS_AC_ROOM != 0L &
        !is.na(rooms$AC_SCHEDULE_ID) &
        rooms$AC_SCHEDULE_ID != 0L &
        !is.na(rooms$SET_RH_MIN_SCHEDULE) &
        rooms$SET_RH_MIN_SCHEDULE != 0L &
        !is.na(rooms$SET_RH_MAX_SCHEDULE) &
        rooms$SET_RH_MAX_SCHEDULE != 0L
    if (!any(keep)) {
        return(invisible(NULL))
    }

    pairs <- unique(data.table::data.table(
        MIN_ID = rooms$SET_RH_MIN_SCHEDULE[keep],
        MAX_ID = rooms$SET_RH_MAX_SCHEDULE[keep]
    ))
    value_map <- if (is.null(values)) {
        schedule_store__read_values(
            dest,
            unique(c(pairs$MIN_ID, pairs$MAX_ID)),
            context = "Relative-humidity"
        )
    } else if (is.data.frame(values)) {
        stats::setNames(values$DATA, as.character(values$SCHEDULE_ID))
    } else {
        values
    }

    for (i in seq_len(nrow(pairs))) {
        min_id <- pairs$MIN_ID[[i]]
        max_id <- pairs$MAX_ID[[i]]
        control__assert_rh_bounds(
            value_map[[as.character(min_id)]],
            value_map[[as.character(max_id)]],
            context_label = "Relative-humidity",
            min_id = min_id,
            max_id = max_id
        )
    }
    invisible(NULL)
}

# Build a deterministic, collision-safe EnergyPlus schedule name for a clamped
# thermostat heating schedule copy (respecting EnergyPlus's 100-char IDD limit).
control__repaired_heating_name <- function(
    heating_name,
    cooling_id,
    existing_names = character()
) {
    suffix <- sprintf(" (clamped to C%s)", cooling_id)
    max_base <- max(1L, 100L - nchar(suffix, type = "bytes"))
    base <- substr(as.character(heating_name), 1L, max_base)
    candidate <- paste0(base, suffix)
    if (!length(existing_names)) {
        return(candidate)
    }
    lower_existing <- tolower(existing_names)
    if (!tolower(candidate) %in% lower_existing) {
        return(candidate)
    }
    counter <- 2L
    repeat {
        tag <- sprintf(" #%i", counter)
        alt_suffix <- paste0(suffix, tag)
        alt_base <- substr(
            as.character(heating_name),
            1L,
            max(1L, 100L - nchar(alt_suffix, type = "bytes"))
        )
        alt <- paste0(alt_base, alt_suffix)
        if (!tolower(alt) %in% lower_existing) {
            return(alt)
        }
        counter <- counter + 1L
    }
}

# Select active conditioned rooms that produce EnergyPlus DualSetpoint objects.
control__active_thermostat_rooms <- function(dest) {
    rooms <- control__room_table(dest)
    if (nrow(rooms) == 0L) {
        return(rooms)
    }
    active <- !is.na(rooms$ROOM_GROUP_ID) &
        !is.na(rooms$ROOM_TYPE_DATA_ID) &
        !is.na(rooms$IS_AC_ROOM) &
        rooms$IS_AC_ROOM != 0L &
        !is.na(rooms$AC_SCHEDULE_ID) &
        rooms$AC_SCHEDULE_ID != 0L &
        !is.na(rooms$SET_T_MIN_SCHEDULE) &
        rooms$SET_T_MIN_SCHEDULE != 0L &
        !is.na(rooms$SET_T_MAX_SCHEDULE) &
        rooms$SET_T_MAX_SCHEDULE != 0L
    if (!any(active)) {
        return(rooms[0L])
    }
    rooms[active]
}

# Diagnose effective conditioned-room temperature pairs using control__room_table()
# and decoded hourly values from schedule_store__read_values() (or an optional
# pre-decoded map/schedule table). EnergyPlus DualSetpoint rejects T_heat > T_cool
# at any timestep (including AC == 0 hours), whereas native DeST bshell enforces
# cooling precedence (T_target = T_cool). Any inverted hour is therefore flagged
# and mapped to a dedicated clamped heating schedule copy without mutating the
# source database or unrelated consumers of the original heating schedule.
control__temperature_conflicts <- function(dest, values = NULL) {
    empty <- data.table::data.table(
        HEATING_ID = integer(),
        COOLING_ID = integer(),
        AC_SCHEDULE_ID = integer(),
        ROOM_IDS = list(),
        ROOM_NAMES = list(),
        HOURS = integer(),
        ACTIVE_HOURS = integer(),
        FIRST_HOUR_INDEX = integer(),
        HEATING_C = double(),
        COOLING_C = double(),
        REPAIRED_SCHEDULE_NAME = character()
    )
    rooms <- control__active_thermostat_rooms(dest)
    if (nrow(rooms) == 0L) {
        return(empty)
    }
    pairs <- unique(data.table::data.table(
        HEATING_ID = rooms$SET_T_MIN_SCHEDULE,
        COOLING_ID = rooms$SET_T_MAX_SCHEDULE,
        AC_SCHEDULE_ID = rooms$AC_SCHEDULE_ID,
        HEATING_SCHEDULE_NAME = rooms$HEATING_SCHEDULE_NAME,
        HAS_HEAT = !is.na(rooms$HEATING_SCHEDULE_NAME),
        HAS_COOL = !is.na(rooms$COOLING_SCHEDULE_NAME),
        HAS_AC = !is.na(rooms$AC_SCHEDULE_NAME)
    ))

    value_map <- if (is.null(values)) {
        if (!db_has_fields(dest, "SCHEDULE_YEAR", "DATA")) {
            return(empty)
        }
        # Skip unresolved references here; missing references remain the owning
        # thermostat/ideal-loads converter's error rather than an invented value.
        resolved_pairs <- pairs[pairs$HAS_HEAT & pairs$HAS_COOL & pairs$HAS_AC]
        if (nrow(resolved_pairs) == 0L) {
            return(empty)
        }
        needed_ids <- unique(c(
            resolved_pairs$HEATING_ID,
            resolved_pairs$COOLING_ID,
            resolved_pairs$AC_SCHEDULE_ID
        ))
        schedule_store__read_values(dest, needed_ids)
    } else if (is.data.frame(values)) {
        if (nrow(values) == 0L) {
            return(empty)
        }
        stats::setNames(values$DATA, as.character(values$SCHEDULE_ID))
    } else {
        values
    }
    if (length(value_map) == 0L) {
        return(empty)
    }

    existing_names <- schedule_store__index(dest)$NAME
    pair_name_cache <- new.env(parent = emptyenv())
    records <- vector("list", nrow(pairs))
    for (i in seq_len(nrow(pairs))) {
        heat_key <- as.character(pairs$HEATING_ID[[i]])
        cool_key <- as.character(pairs$COOLING_ID[[i]])
        ac_key <- as.character(pairs$AC_SCHEDULE_ID[[i]])
        heat <- value_map[[heat_key]]
        cool <- value_map[[cool_key]]
        availability <- value_map[[ac_key]]
        if (is.null(heat) || is.null(cool) || is.null(availability)) {
            next
        }
        all_inverted <- collapse::whichv(heat > cool, TRUE)
        if (!length(all_inverted)) {
            next
        }
        active_inverted <- collapse::whichv(
            availability > 0 & heat > cool,
            TRUE
        )
        first <- if (length(active_inverted)) {
            active_inverted[[1L]]
        } else {
            all_inverted[[1L]]
        }
        pair_key <- paste(heat_key, cool_key, sep = "_")
        if (!exists(pair_key, envir = pair_name_cache, inherits = FALSE)) {
            repaired_name <- control__repaired_heating_name(
                pairs$HEATING_SCHEDULE_NAME[[i]],
                pairs$COOLING_ID[[i]],
                existing_names = existing_names
            )
            assign(pair_key, repaired_name, envir = pair_name_cache)
            existing_names <- c(existing_names, repaired_name)
        }
        selected <- rooms$SET_T_MIN_SCHEDULE == pairs$HEATING_ID[[i]] &
            rooms$SET_T_MAX_SCHEDULE == pairs$COOLING_ID[[i]] &
            rooms$AC_SCHEDULE_ID == pairs$AC_SCHEDULE_ID[[i]]
        records[[i]] <- data.table::data.table(
            HEATING_ID = pairs$HEATING_ID[[i]],
            COOLING_ID = pairs$COOLING_ID[[i]],
            AC_SCHEDULE_ID = pairs$AC_SCHEDULE_ID[[i]],
            ROOM_IDS = list(rooms$ROOM_ID[selected]),
            ROOM_NAMES = list(rooms$ROOM_NAME[selected]),
            HOURS = length(all_inverted),
            ACTIVE_HOURS = length(active_inverted),
            FIRST_HOUR_INDEX = first - 1L,
            HEATING_C = heat[[first]],
            COOLING_C = cool[[first]],
            REPAIRED_SCHEDULE_NAME = get(
                pair_key,
                envir = pair_name_cache,
                inherits = FALSE
            )
        )
    }
    data.table::rbindlist(c(list(empty), records))
}

# Build deduplicated clamped heating schedules for every active conditioned
# thermostat (HEATING_ID, COOLING_ID) pair containing any hour with T_heat > T_cool.
# Reproduces verified native DeST bshell cooling-precedence behavior
# (T_heat <- pmin(T_heat, T_cool)) in a dedicated schedule copy so original
# source schedules remain unmodified for other consumers (e.g., ventilation).
control__thermostat_repair_plan <- function(dest) {
    conv__cache_get(dest, "thermostat_repair_plan", function() {
        empty_pairs <- data.table::data.table(
            HEATING_ID = integer(),
            COOLING_ID = integer(),
            HEATING_SCHEDULE_NAME = character(),
            REPAIRED_SCHEDULE_NAME = character()
        )
        empty_derived <- data.table::data.table()
        if (!db_has_fields(dest, "SCHEDULE_YEAR", "DATA")) {
            return(list(pairs = empty_pairs, derived = empty_derived))
        }
        rooms <- control__active_thermostat_rooms(dest)
        if (nrow(rooms) == 0L) {
            return(list(pairs = empty_pairs, derived = empty_derived))
        }
        pairs <- unique(data.table::data.table(
            HEATING_ID = rooms$SET_T_MIN_SCHEDULE,
            COOLING_ID = rooms$SET_T_MAX_SCHEDULE,
            HEATING_SCHEDULE_NAME = rooms$HEATING_SCHEDULE_NAME,
            HAS_HEAT = !is.na(rooms$HEATING_SCHEDULE_NAME),
            HAS_COOL = !is.na(rooms$COOLING_SCHEDULE_NAME)
        ))
        pairs <- pairs[pairs$HAS_HEAT & pairs$HAS_COOL]
        if (nrow(pairs) == 0L) {
            return(list(pairs = empty_pairs, derived = empty_derived))
        }
        needed_ids <- unique(c(pairs$HEATING_ID, pairs$COOLING_ID))
        value_map <- schedule_store__read_values(dest, needed_ids)
        if (length(value_map) == 0L) {
            return(list(pairs = empty_pairs, derived = empty_derived))
        }

        sched_index <- schedule_store__index(dest)
        existing_names <- sched_index$NAME
        type_lookup <- stats::setNames(
            sched_index$TYPE,
            as.character(sched_index$SCHEDULE_ID)
        )
        pair_rows <- vector("list", nrow(pairs))
        derived_names <- character(nrow(pairs))
        derived_types <- integer(nrow(pairs))
        derived_data <- vector("list", nrow(pairs))
        n_repaired <- 0L

        for (i in seq_len(nrow(pairs))) {
            heat_key <- as.character(pairs$HEATING_ID[[i]])
            cool_key <- as.character(pairs$COOLING_ID[[i]])
            heat <- value_map[[heat_key]]
            cool <- value_map[[cool_key]]
            if (is.null(heat) || is.null(cool) || !any(heat > cool)) {
                next
            }
            repaired_name <- control__repaired_heating_name(
                pairs$HEATING_SCHEDULE_NAME[[i]],
                pairs$COOLING_ID[[i]],
                existing_names = existing_names
            )
            existing_names <- c(existing_names, repaired_name)
            n_repaired <- n_repaired + 1L
            pair_rows[[n_repaired]] <- data.table::data.table(
                HEATING_ID = pairs$HEATING_ID[[i]],
                COOLING_ID = pairs$COOLING_ID[[i]],
                HEATING_SCHEDULE_NAME = pairs$HEATING_SCHEDULE_NAME[[i]],
                REPAIRED_SCHEDULE_NAME = repaired_name
            )
            derived_names[[n_repaired]] <- repaired_name
            src_type <- type_lookup[[heat_key]]
            derived_types[[n_repaired]] <- if (
                !is.null(src_type) && !is.na(src_type) && src_type %in% 1:5
            ) {
                as.integer(src_type)
            } else {
                5L
            }
            derived_data[[n_repaired]] <- pmin(heat, cool)
        }

        if (n_repaired == 0L) {
            return(list(pairs = empty_pairs, derived = empty_derived))
        }
        out_pairs <- data.table::rbindlist(pair_rows[seq_len(n_repaired)])
        first_id <- min(c(0L, sched_index$SCHEDULE_ID), na.rm = TRUE) -
            n_repaired
        out_derived <- data.table::data.table(
            SCHEDULE_ID = seq.int(first_id, length.out = n_repaired),
            NAME = derived_names[seq_len(n_repaired)],
            TYPE = derived_types[seq_len(n_repaired)]
        )
        data.table::set(
            out_derived,
            NULL,
            "DATA",
            derived_data[seq_len(n_repaired)]
        )
        list(pairs = out_pairs, derived = out_derived)
    })
}

# Rewire conflicting thermostat rows in a controls table to their clamped
# heating schedule copy while flagging HEATING_SCHEDULE_REPAIRED for callers.
control__apply_heating_repair <- function(controls, repair_plan) {
    out <- data.table::copy(controls)
    data.table::set(
        out,
        NULL,
        "HEATING_SCHEDULE_REPAIRED",
        rep(FALSE, nrow(out))
    )
    if (
        is.null(repair_plan) || nrow(repair_plan$pairs) == 0L || nrow(out) == 0L
    ) {
        return(out)
    }
    pair_key <- paste(out$SET_T_MIN_SCHEDULE, out$SET_T_MAX_SCHEDULE, sep = "_")
    rep_key <- paste(
        repair_plan$pairs$HEATING_ID,
        repair_plan$pairs$COOLING_ID,
        sep = "_"
    )
    hit <- match(pair_key, rep_key)
    matched <- collapse::whichNA(hit, invert = TRUE)
    if (length(matched) > 0L) {
        data.table::set(
            out,
            i = matched,
            j = "HEATING_SCHEDULE_NAME",
            value = repair_plan$pairs$REPAIRED_SCHEDULE_NAME[hit[matched]]
        )
        data.table::set(
            out,
            i = matched,
            j = "HEATING_SCHEDULE_REPAIRED",
            value = TRUE
        )
    }
    out
}

# Combine independent derived schedule tables (e.g. ventilation range supplements
# and clamped thermostat heating schedules) with strictly unique negative IDs.
control__combine_derived_schedules <- function(dest, ...) {
    parts <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, list(...))
    if (length(parts) == 0L) {
        return(data.table::data.table())
    }
    combined <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
    source_ids <- schedule_store__index(dest)$SCHEDULE_ID
    first_id <- min(c(0L, source_ids), na.rm = TRUE) - nrow(combined)
    data.table::set(
        combined,
        NULL,
        "SCHEDULE_ID",
        seq.int(first_id, length.out = nrow(combined))
    )
    combined
}

# Warn before EnergyPlus is run, including a bounded readable sample and the
# complete structured pair diagnostics on the condition for batch callers.
control__warn_temperature_conflicts <- function(conflicts) {
    if (!nrow(conflicts)) {
        return(invisible(NULL))
    }
    sample <- seq_len(min(nrow(conflicts), 8L))
    details <- vapply(
        sample,
        function(i) {
            index <- conflicts$FIRST_HOUR_INDEX[[i]]
            date <- format(DEST_REF_YEAR_START + index %/% 24L, "%m-%d")
            sprintf(
                paste0(
                    "H%s/C%s/A%s: heating %g C > cooling %g C at %s %02d:00-%02d:00",
                    " (DeST hour index %i; %i clamped hour(s), %i during AC > 0);",
                    " clamped schedule: '%s'; rooms: %s"
                ),
                conflicts$HEATING_ID[[i]],
                conflicts$COOLING_ID[[i]],
                conflicts$AC_SCHEDULE_ID[[i]],
                conflicts$HEATING_C[[i]],
                conflicts$COOLING_C[[i]],
                date,
                index %% 24L,
                index %% 24L + 1L,
                index,
                conflicts$HOURS[[i]],
                conflicts$ACTIVE_HOURS[[i]],
                conflicts$REPAIRED_SCHEDULE_NAME[[i]],
                paste(
                    utils::head(conflicts$ROOM_NAMES[[i]], 5L),
                    collapse = ", "
                )
            )
        },
        character(1L)
    )
    warn(
        paste0(
            "Heating setpoint exceeds cooling setpoint in ",
            nrow(conflicts),
            " effective temperature control schedule group(s). ",
            "Clamped conflicting heating hours to the cooling setpoint ",
            "(T_heat <- min(T_heat, T_cool)) in dedicated schedule copies per ",
            "DeST cooling-precedence behavior; original source schedules remain unmodified. ",
            paste(details, collapse = "; ")
        ),
        class = "destep_thermostat_conflict",
        conflicts = conflicts
    )
    invisible(NULL)
}

# Diagnose and warn on effective conditioned-room heating/cooling setpoint
# inversions, returning the complete structured conflict table.
control__assert_temperature_conflicts <- function(dest, values = NULL) {
    conflicts <- control__temperature_conflicts(dest, values = values)
    control__warn_temperature_conflicts(conflicts)
    conflicts
}

# Non-zero ROOM_TYPE_DATA.AC_T_MIN/MAX_SCHEDULE IDs on conditioned rooms must
# resolve in SCHEDULE_YEAR when thermostat_tolerance = "dest_startup" is active.
# ROOM_GROUP.AC_T_* fields are never consumed by DeST bshell and ignored here.
control__assert_tolerance_schedules <- function(rooms) {
    if (is.null(rooms) || nrow(rooms) == 0L) {
        return(invisible(NULL))
    }
    active <- !is.na(rooms$IS_AC_ROOM) &
        rooms$IS_AC_ROOM != 0L &
        !is.na(rooms$AC_SCHEDULE_ID) &
        rooms$AC_SCHEDULE_ID != 0L
    has_min <- !is.na(rooms$AC_T_MIN_SCHEDULE) & rooms$AC_T_MIN_SCHEDULE != 0L
    has_max <- !is.na(rooms$AC_T_MAX_SCHEDULE) & rooms$AC_T_MAX_SCHEDULE != 0L
    unresolved <- active &
        ((has_min & is.na(rooms$AC_T_MIN_SCHEDULE_NAME)) |
            (has_max & is.na(rooms$AC_T_MAX_SCHEDULE_NAME)))

    if (!any(unresolved)) {
        return(invisible(NULL))
    }

    rows <- rooms[unresolved]
    detail <- paste(
        sprintf(
            "%s: AC_T_MIN_SCHEDULE=%s, AC_T_MAX_SCHEDULE=%s",
            rows$ROOM_NAME,
            rows$AC_T_MIN_SCHEDULE,
            rows$AC_T_MAX_SCHEDULE
        ),
        collapse = "; "
    )
    abort(
        sprintf(
            "Cannot resolve ROOM_TYPE_DATA AC startup-tolerance schedule(s) in SCHEDULE_YEAR: %s",
            detail
        ),
        class = "destep_unresolved_schedule"
    )
}

# Classify each controlled room's ROOM_TYPE_DATA startup-tolerance schedules
# against its SET_T_MIN/MAX_SCHEDULE during AC-on hours (AC_SCHEDULE_ID > 0).
# Rooms whose AC_T bounds match SET_T or never widen [SET_T_MIN, SET_T_MAX]
# (inverted/non-widening bounds) are marked skipped so no redundant EMS is
# emitted while preserving clean per-zone audit records.
control__evaluate_thermostat_tolerance <- function(dest, rooms, values = NULL) {
    n <- if (is.null(rooms)) 0L else nrow(rooms)
    empty <- data.table::data.table(
        TOLERANCE_STATUS = character(),
        TOLERANCE_REASON = character()
    )
    if (n == 0L) {
        return(empty)
    }

    status <- rep("active", n)
    reason <- rep(NA_character_, n)

    has_min <- !is.na(rooms$AC_T_MIN_SCHEDULE) & rooms$AC_T_MIN_SCHEDULE != 0L
    has_max <- !is.na(rooms$AC_T_MAX_SCHEDULE) & rooms$AC_T_MAX_SCHEDULE != 0L
    has_pair <- has_min & has_max
    missing_idx <- collapse::whichv(has_pair, FALSE)
    if (length(missing_idx) > 0L) {
        status[missing_idx] <- "skipped_missing"
        reason[missing_idx] <-
            "ROOM_TYPE_DATA.AC_T_MIN_SCHEDULE or AC_T_MAX_SCHEDULE is zero or missing"
    }

    same_id <- has_pair &
        !is.na(rooms$SET_T_MIN_SCHEDULE) &
        !is.na(rooms$SET_T_MAX_SCHEDULE) &
        rooms$AC_T_MIN_SCHEDULE == rooms$SET_T_MIN_SCHEDULE &
        rooms$AC_T_MAX_SCHEDULE == rooms$SET_T_MAX_SCHEDULE
    same_idx <- collapse::whichv(same_id, TRUE)
    if (length(same_idx) > 0L) {
        status[same_idx] <- "skipped_redundant"
        reason[same_idx] <-
            "AC_T_MIN/MAX_SCHEDULE IDs match SET_T_MIN/MAX_SCHEDULE"
    }

    check_idx <- which(has_pair & !same_id)
    has_data <- !is.null(values) ||
        (!is.null(dest) && db_has_fields(dest, "SCHEDULE_YEAR", "DATA"))
    if (length(check_idx) > 0L && has_data) {
        check_rooms <- rooms[check_idx]
        tuples <- unique(data.table::data.table(
            AC_ID = check_rooms$AC_SCHEDULE_ID,
            SET_MIN_ID = check_rooms$SET_T_MIN_SCHEDULE,
            SET_MAX_ID = check_rooms$SET_T_MAX_SCHEDULE,
            AC_MIN_ID = check_rooms$AC_T_MIN_SCHEDULE,
            AC_MAX_ID = check_rooms$AC_T_MAX_SCHEDULE
        ))
        needed_ids <- schedule_store__clean_ids(
            tuples$AC_ID,
            tuples$SET_MIN_ID,
            tuples$SET_MAX_ID,
            tuples$AC_MIN_ID,
            tuples$AC_MAX_ID
        )
        value_map <- if (is.null(values)) {
            schedule_store__read_values(
                dest,
                needed_ids,
                context = "Thermostat tolerance"
            )
        } else if (is.data.frame(values)) {
            stats::setNames(values$DATA, as.character(values$SCHEDULE_ID))
        } else {
            values
        }

        tuple_status <- rep("active", nrow(tuples))
        tuple_reason <- rep(NA_character_, nrow(tuples))
        for (i in seq_len(nrow(tuples))) {
            ac <- value_map[[as.character(tuples$AC_ID[[i]])]]
            set_min <- value_map[[as.character(tuples$SET_MIN_ID[[i]])]]
            set_max <- value_map[[as.character(tuples$SET_MAX_ID[[i]])]]
            ac_min <- value_map[[as.character(tuples$AC_MIN_ID[[i]])]]
            ac_max <- value_map[[as.character(tuples$AC_MAX_ID[[i]])]]
            if (
                is.null(ac) ||
                    is.null(set_min) ||
                    is.null(set_max) ||
                    is.null(ac_min) ||
                    is.null(ac_max)
            ) {
                next
            }
            on <- ac > 0
            if (!any(on)) {
                tuple_status[[i]] <- "skipped_redundant"
                tuple_reason[[i]] <-
                    "AC_SCHEDULE_ID is zero for all 8760 hours"
            } else if (
                all(ac_min[on] == set_min[on] & ac_max[on] == set_max[on])
            ) {
                tuple_status[[i]] <- "skipped_redundant"
                tuple_reason[[i]] <-
                    "AC_T_MIN/MAX equals SET_T_MIN/MAX during all AC-on hours"
            } else if (
                all(ac_max[on] <= set_max[on] & ac_min[on] >= set_min[on])
            ) {
                tuple_status[[i]] <- "skipped_inverted"
                tuple_reason[[i]] <-
                    "AC_T_MAX <= SET_T_MAX and AC_T_MIN >= SET_T_MIN during all AC-on hours (inverted/non-widening tolerance)"
            }
        }

        tuple_keys <- paste(
            tuples$AC_ID,
            tuples$SET_MIN_ID,
            tuples$SET_MAX_ID,
            tuples$AC_MIN_ID,
            tuples$AC_MAX_ID,
            sep = "|"
        )
        room_keys <- paste(
            check_rooms$AC_SCHEDULE_ID,
            check_rooms$SET_T_MIN_SCHEDULE,
            check_rooms$SET_T_MAX_SCHEDULE,
            check_rooms$AC_T_MIN_SCHEDULE,
            check_rooms$AC_T_MAX_SCHEDULE,
            sep = "|"
        )
        matched <- collapse::fmatch(room_keys, tuple_keys)
        status[check_idx] <- tuple_status[matched]
        reason[check_idx] <- tuple_reason[matched]
    }

    data.table::data.table(
        TOLERANCE_STATUS = status,
        TOLERANCE_REASON = reason
    )
}
