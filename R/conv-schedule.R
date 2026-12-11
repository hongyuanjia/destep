# Lazily cache non-leap calendar labels for Schedule:Compact serialization
# from DEST_REF_YEAR_START so package file collation order never requires
# dest-constants.R to be sourced before conv-schedule.R.
.schedule_cache <- new.env(parent = emptyenv())
schedule__through_dates <- function() {
    if (is.null(.schedule_cache$through_dates)) {
        .schedule_cache$through_dates <- paste0(
            "Through: ",
            format(
                seq.Date(DEST_REF_YEAR_START, by = "day", length.out = 365L),
                "%m/%d"
            )
        )
    }
    .schedule_cache$through_dates
}
SCHEDULE_UNTIL_HOURS <- sprintf("Until: %02d:00", 1:24)

# Convert referenced hourly inputs (plus optional derived schedule rows passed
# in by the caller) to date-based EnergyPlus schedules in either format.
# - Demand-driven mode (`required_ids` non-NULL, e.g. the union of active
#   consumer `facts$schedule_ids`, possibly `integer()`): compile only those
#   requested IDs unioned with `extra_ids` (plus effective room RH IDs only
#   when `include_rh = TRUE`). Room-RH percent scaling (0-1 -> 0-100) is
#   applied strictly to `rh_ids` when supplied, or to `schedule_store__rh_ids()`
#   only when `include_rh = TRUE`; it is never inferred from raw room tables
#   when `include_rh = FALSE` and `rh_ids = NULL`. Callers aggregating optional
#   converters should use `schedule_store__clean_ids(...)` so empty demand stays
#   `integer()` rather than collapsing to `NULL` fallback mode.
# - Fallback mode (`required_ids` is NULL): scan consumed DeST tables plus
#   `extra_ids` and effective room RH IDs for standalone tests/legacy callers.
# - Compilation mode: `compile = TRUE` (default) compiles type limits and
#   schedule records together in one batched `conv__compile_records()` pass and
#   populates `$objects`; `compile = FALSE` returns unexpanded `$records` on
#   `conv__result()` for deferred batched compilation in `conv__combine_outputs()`.
schedule__convert <- function(
    dest,
    ep,
    format = "compact",
    directory = NULL,
    extra_ids = integer(),
    derived = NULL,
    required_ids = NULL,
    rh_ids = NULL,
    include_rh = FALSE,
    check_temperature_conflicts = TRUE,
    compile = TRUE
) {
    checkmate::assert_choice(format, c("compact", "file"))
    checkmate::assert_flag(include_rh)
    checkmate::assert_flag(check_temperature_conflicts)
    checkmate::assert_flag(compile)

    demand_driven <- !is.null(required_ids)
    ids_ref <- schedule_store__required_ids(
        dest,
        required_ids = required_ids,
        extra_ids = extra_ids,
        include_rh = include_rh
    )
    if (length(ids_ref) > 0L) {
        index <- schedule_store__index(dest)
        matched <- collapse::whichv(index$SCHEDULE_ID %in% ids_ref, TRUE)
        schedule <- if (length(matched) > 0L) {
            collapse::ss(index, matched, check = FALSE)
        } else {
            index[0L]
        }
        # In fallback mode, the broad table scan includes disabled controls and
        # unused room types, so inactive unresolved IDs must not fail conversion.
        # In demand-driven mode, every requested ID belongs to an active consumer.
        if (demand_driven) {
            unresolved <- setdiff(ids_ref, schedule$SCHEDULE_ID)
            if (length(unresolved) > 0L) {
                abort(
                    sprintf(
                        "Cannot resolve requested SCHEDULE_YEAR ID(s): [%s].",
                        fmt_integer_sample(unresolved)
                    ),
                    class = "destep_unresolved_schedule"
                )
            }
        }
        if (collapse::any_duplicated(schedule$SCHEDULE_ID)) {
            abort(
                "Duplicate SCHEDULE_YEAR IDs.",
                class = "destep_invalid_schedule_data"
            )
        }
        if (nrow(schedule) > 0L) {
            decoded <- schedule_store__read_values(dest, schedule$SCHEDULE_ID)
            data.table::set(
                schedule,
                NULL,
                "DATA",
                unname(decoded[as.character(schedule$SCHEDULE_ID)])
            )
        }
    } else {
        schedule <- data.table::data.table()
    }

    if (!is.null(derived) && nrow(derived) > 0L) {
        schedule <- data.table::rbindlist(
            list(schedule, derived),
            use.names = TRUE,
            fill = TRUE
        )
    }
    active_rh_ids <- if (!demand_driven) {
        schedule_store__rh_ids(dest)
    } else if (!is.null(rh_ids)) {
        intersect(schedule_store__clean_ids(rh_ids), ids_ref)
    } else if (isTRUE(include_rh) && length(ids_ref) > 0L) {
        intersect(schedule_store__rh_ids(dest), ids_ref)
    } else {
        integer()
    }
    schedule <- schedule__scale_relative_humidity(
        dest,
        schedule,
        humidity_ids = active_rh_ids
    )
    if (nrow(schedule) == 0L) {
        return(NULL)
    }

    schedule__validate(schedule)
    temperature_conflicts <- if (isTRUE(check_temperature_conflicts)) {
        control__assert_temperature_conflicts(dest)
    } else {
        audit__empty_temperature_conflicts()
    }
    type_limits <- schedule__convert_type_limits(schedule)
    data.table::set(
        type_limits,
        NULL,
        "index",
        data.table::rowid(type_limits$id)
    )
    limits <- c(
        "Fraction",
        "On/Off",
        "Control Method",
        "Any Number",
        "Any Number"
    )[schedule$TYPE]
    files <- character()
    if (format == "compact") {
        fields <- Map(
            schedule__compact_values,
            schedule$DATA,
            schedule$NAME,
            limits
        )
        class <- "Schedule:Compact"
    } else {
        files <- schedule__write_csv(schedule, directory)
        fields <- lapply(seq_len(nrow(schedule)), function(i) {
            # The first nine fields exist in every supported target version.
            values <- c(
                # 1: Name
                schedule$NAME[[i]],
                # 2: Schedule Type Limits Name
                limits[[i]],
                # 3: File Name
                files,
                # 4: Column Number
                i,
                # 5: Rows to Skip at Top
                0L,
                # 6: Number of Hours of Data
                DEST_HOURS_PER_YEAR,
                # 7: Column Separator
                "Comma",
                # 8: Interpolate to Timestep
                "No",
                # 9: Minutes per Item
                60L
            )
            if (
                numeric_version(as.character(ep$version())) >=
                    numeric_version("22.1")
            ) {
                # 10: Adjust Schedule for Daylight Savings
                values <- c(values, "No")
            }
            values
        })
        class <- "Schedule:File"
    }
    # Expand variable-length records in one batch without per-field IDD queries.
    records <- data.table::data.table(
        id = rep(seq_along(fields), lengths(fields)),
        class = class,
        name = rep(schedule$NAME, lengths(fields)),
        index = sequence(lengths(fields)),
        value = unlist(fields, use.names = FALSE)
    )
    record_list <- list(type_limits = type_limits, schedules = records)
    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = list(table = schedule),
            audit = list(
                files = files,
                temperature_conflicts = temperature_conflicts
            )
        ))
    }
    out <- conv__compile_records(ep, record_list)
    conv__result(
        objects = out,
        facts = list(table = schedule),
        audit = list(
            files = files,
            temperature_conflicts = temperature_conflicts
        )
    )
}

# Validate both decoded and derived schedules before formatting or writing files.
schedule__validate <- function(schedule) {
    if (anyNA(schedule$TYPE) || any(!schedule$TYPE %in% 1:5)) {
        abort(
            "Unsupported SCHEDULE_YEAR TYPE; expected 1 through 5.",
            class = "destep_invalid_schedule_data"
        )
    }
    if (
        anyNA(schedule$NAME) ||
            any(!nzchar(schedule$NAME)) ||
            collapse::any_duplicated(tolower(schedule$NAME))
    ) {
        abort(
            "Schedule names must be nonempty and unique.",
            class = "destep_invalid_schedule_data"
        )
    }
    valid <- vapply(
        schedule$DATA,
        function(x) {
            is.numeric(x) &&
                length(x) == DEST_HOURS_PER_YEAR &&
                all(is.finite(x))
        },
        logical(1L)
    )
    if (!all(valid)) {
        abort(
            sprintf(
                "Schedules require %i finite hourly values: %s",
                DEST_HOURS_PER_YEAR,
                paste(schedule$NAME[!valid], collapse = ", ")
            ),
            class = "destep_invalid_schedule_data"
        )
    }
}

# Encode exact runs of equal daily profiles and equal hourly values. Comparison
# uses the original doubles, without rounded hashes or tolerance-based merging.
schedule__compact_values <- function(values, name, limits) {
    days <- matrix(values, nrow = 24L, ncol = 365L)
    changed <- colSums(
        days[, -1L, drop = FALSE] != days[, -365L, drop = FALSE]
    ) !=
        0L
    starts <- c(1L, collapse::whichv(changed, TRUE) + 1L)
    ends <- c(starts[-1L] - 1L, 365L)
    k <- length(starts)

    # Locate all hourly run endpoints across the k unique day blocks at once,
    # format numeric strings in one vectorized sprintf() call, and scatter into
    # a single preallocated output vector without per-day lapply/rbind.
    rep_days <- days[, starts, drop = FALSE]
    is_end <- rbind(
        rep_days[-24L, , drop = FALSE] != rep_days[-1L, , drop = FALSE],
        TRUE
    )
    end_pos <- collapse::whichv(is_end, TRUE)
    n_end <- as.integer(colSums(is_end))
    block_sizes <- 3L + 2L * n_end
    block_offsets <- cumsum(c(2L, block_sizes[-k]))
    block_id <- rep.int(seq_len(k), n_end)
    until_slot <- block_offsets[block_id] + 4L + 2L * (sequence(n_end) - 1L)

    out <- character(2L + 3L * k + 2L * length(end_pos))
    # 1: Name
    out[1L] <- name
    # 2: Schedule Type Limits Name
    out[2L] <- limits
    # 3+: Field 1..N (Through / For / Interpolate / Until / Value)
    out[block_offsets + 1L] <- schedule__through_dates()[ends]
    out[block_offsets + 2L] <- "For: AllDays"
    out[block_offsets + 3L] <- "Interpolate: No"
    out[until_slot] <- SCHEDULE_UNTIL_HOURS[((end_pos - 1L) %% 24L) + 1L]
    out[until_slot + 1L] <- sprintf("%.17g", rep_days[end_pos])
    out
}

# Write one persistent CSV, with one column per schedule and no header. Decimal
# strings retain round-trip double precision; a unique filename protects earlier
# conversions. The caller owns these files after successful conversion.
schedule__write_csv <- function(schedule, directory) {
    assert_option(
        checkmate::check_string(directory, min.chars = 1L),
        "schedule_directory"
    )
    # Validate IDF delimiters before creating any directory on disk, checking
    # both the raw/expanded path and the resolved deepest existing ancestor so
    # an invalid directory is never created as a side effect.
    if (grepl("[,;!\\r\\n]", directory, perl = TRUE)) {
        abort(
            "schedule_directory contains IDF delimiters.",
            class = "destep_invalid_schedule_directory"
        )
    }
    expanded_dir <- path.expand(directory)
    if (!grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", expanded_dir)) {
        expanded_dir <- file.path(getwd(), expanded_dir)
    }
    if (grepl("[,;!\\r\\n]", expanded_dir, perl = TRUE)) {
        abort(
            "schedule_directory contains IDF delimiters.",
            class = "destep_invalid_schedule_directory"
        )
    }
    probe <- expanded_dir
    while (!file.exists(probe) && !identical(probe, dirname(probe))) {
        probe <- dirname(probe)
    }
    probe_resolved <- normalizePath(probe, winslash = "/", mustWork = FALSE)
    if (grepl("[,;!\\r\\n]", probe_resolved, perl = TRUE)) {
        abort(
            "schedule_directory contains IDF delimiters.",
            class = "destep_invalid_schedule_directory"
        )
    }
    if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE)) {
        abort(
            paste0("Cannot create schedule_directory: ", directory),
            class = "destep_invalid_schedule_directory"
        )
    }
    directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
    if (grepl("[,;!\\r\\n]", directory, perl = TRUE)) {
        abort(
            "schedule_directory contains IDF delimiters.",
            class = "destep_invalid_schedule_directory"
        )
    }
    path <- tempfile("destep-schedules-", tmpdir = directory, fileext = ".csv")
    columns <- lapply(schedule$DATA, sprintf, fmt = "%.17g")
    data.table::fwrite(
        data.table::setDT(columns),
        path,
        col.names = FALSE,
        quote = FALSE,
        sep = ",",
        eol = "\n"
    )
    path
}

# Map optional one-based DeST simulation days to a fixed non-leap calendar.
# The inspected database does not establish a saved simulation range, so the
# default is explicitly annual. Neither format depends on the weekday label.
schedule__run_period <- function(ep, days, compile = TRUE) {
    checkmate::assert_flag(compile)
    dates <- DEST_REF_YEAR_START + days - 1L
    weekdays <- c(
        "Monday",
        "Tuesday",
        "Wednesday",
        "Thursday",
        "Friday",
        "Saturday",
        "Sunday"
    )
    values <- list(
        name = if (identical(as.integer(days), c(1L, 365L))) {
            "Annual"
        } else {
            "DeST Day Range"
        },
        begin_month = as.integer(format(dates[[1L]], "%m")),
        begin_day_of_month = as.integer(format(dates[[1L]], "%d")),
        end_month = as.integer(format(dates[[2L]], "%m")),
        end_day_of_month = as.integer(format(dates[[2L]], "%d")),
        day_of_week_for_start_day = weekdays[[(days[[1L]] - 1L) %% 7L + 1L]],
        use_weather_file_holidays_and_special_days = "No",
        use_weather_file_daylight_saving_period = "No",
        apply_weekend_holiday_rule = "No",
        use_weather_file_rain_indicators = "Yes",
        use_weather_file_snow_indicators = "Yes"
    )
    if (numeric_version(as.character(ep$version())) >= numeric_version("9.0")) {
        ref_year <- as.integer(format(DEST_REF_YEAR_START, "%Y"))
        values$begin_year <- ref_year
        values$end_year <- ref_year
    }
    records <- conv__spec_records(ep, "RunPeriod", values)
    if (!compile) {
        return(conv__result(records = records))
    }
    conv__result(
        objects = conv__compile_records(ep, records)
    )
}

# Convert DeST relative-humidity fractions to the percent values required by
# EnergyPlus schedules while preserving all non-humidity schedules unchanged.
# Accepts an explicit `humidity_ids` subset so demand-driven compilation only
# scales and validates RH schedules actually requested by active consumers.
schedule__scale_relative_humidity <- function(
    dest,
    schedule,
    humidity_ids = schedule_store__rh_ids(dest)
) {
    if (length(humidity_ids) == 0L) {
        return(schedule)
    }

    rows <- collapse::whichv(schedule$SCHEDULE_ID %in% humidity_ids, TRUE)
    unresolved <- setdiff(humidity_ids, schedule$SCHEDULE_ID[rows])
    if (length(unresolved) > 0L) {
        abort(
            sprintf(
                "Cannot resolve relative-humidity schedule ID(s): [%s].",
                paste(unresolved, collapse = ", ")
            ),
            class = "destep_unresolved_schedule"
        )
    }

    for (row in rows) {
        values <- schedule$DATA[[row]]
        # H0 froze DeST's supported representation as a 0--1 fraction. Reject
        # other encodings instead of guessing whether they are already percent.
        if (
            length(values) != DEST_HOURS_PER_YEAR ||
                any(!is.finite(values)) ||
                any(values < 0 | values > 1)
        ) {
            abort(
                sprintf(
                    paste(
                        "Relative-humidity schedule %s must contain %i finite",
                        "DeST fraction values in [0, 1]."
                    ),
                    schedule$SCHEDULE_ID[[row]],
                    DEST_HOURS_PER_YEAR
                ),
                class = "destep_invalid_schedule_data"
            )
        }
    }

    all_rh_ids <- schedule_store__rh_ids(dest)
    if (all(all_rh_ids %in% schedule$SCHEDULE_ID)) {
        control__assert_relative_humidity_bounds(dest, values = schedule)
    } else {
        rh_pairs <- schedule_store__rh_pairs(dest)
        pair_active <- !is.na(rh_pairs$MIN_ID) &
            rh_pairs$MIN_ID > 0L &
            !is.na(rh_pairs$MAX_ID) &
            rh_pairs$MAX_ID > 0L &
            rh_pairs$MIN_ID %in% humidity_ids &
            rh_pairs$MAX_ID %in% humidity_ids
        if (any(pair_active)) {
            val_map <- stats::setNames(
                schedule$DATA,
                as.character(schedule$SCHEDULE_ID)
            )
            active_pairs <- rh_pairs[pair_active]
            for (i in seq_len(nrow(active_pairs))) {
                min_id <- active_pairs$MIN_ID[[i]]
                max_id <- active_pairs$MAX_ID[[i]]
                control__assert_rh_bounds(
                    val_map[[as.character(min_id)]],
                    val_map[[as.character(max_id)]],
                    context_label = "Relative-humidity",
                    min_id = min_id,
                    max_id = max_id
                )
            }
        }
    }
    # Scaling changes target units; keep the caller's decoded source untouched.
    schedule <- data.table::copy(schedule)
    shared_ids <- intersect(humidity_ids, schedule_store__shared_rh_ids(dest))
    direct_rows <- collapse::whichv(
        schedule$SCHEDULE_ID %in% setdiff(humidity_ids, shared_ids),
        TRUE
    )
    if (length(direct_rows) > 0L) {
        for (row in direct_rows) {
            values <- schedule$DATA[[row]]
            data.table::set(schedule, row, "DATA", list(list(values * 100)))
        }
        # Percent RH must not retain Fraction or On/Off limits of 0--1. Values
        # have already passed the physical 0--100 percent check above.
        data.table::set(schedule, direct_rows, "TYPE", 4L)
    }

    # A shared DeST schedule has two physical roles with different units.
    # Preserve its original values and add a percent copy for Humidistat.
    if (length(shared_ids) > 0L) {
        mapping <- schedule_store__rh_name_map(dest)
        if (nrow(mapping) > 0L) {
            mapping <- mapping[mapping$SCHEDULE_ID %in% shared_ids]
        }
        if (nrow(mapping) > 0L) {
            duplicate_rows <- collapse::fmatch(
                mapping$SCHEDULE_ID,
                schedule$SCHEDULE_ID
            )
            duplicate <- data.table::copy(schedule[duplicate_rows])
            first_id <- min(c(0L, schedule$SCHEDULE_ID), na.rm = TRUE) -
                nrow(duplicate)
            data.table::set(
                duplicate,
                NULL,
                "SCHEDULE_ID",
                seq.int(
                    first_id,
                    length.out = nrow(duplicate)
                )
            )
            data.table::set(duplicate, NULL, "NAME", mapping$NAME)
            data.table::set(
                duplicate,
                NULL,
                "DATA",
                lapply(
                    duplicate$DATA,
                    function(values) values * 100
                )
            )
            data.table::set(duplicate, NULL, "TYPE", 4L)
            schedule <- data.table::rbindlist(
                list(schedule, duplicate),
                use.names = TRUE,
                fill = TRUE
            )
        }
    }

    schedule
}

# Retain the DeST schedule type checks in the target object references.
schedule__convert_type_limits <- function(schedule) {
    types <- schedule$TYPE
    types[types == 5L] <- 4L
    types <- unique.default(types)
    type_limits <- data.table::fcase(
        types == 1L                                                  ,
        list(list("Fraction", 0, 1, "Continuous"))                   ,
        types == 2L                                                  ,
        list(list("On/Off", 0, 1, "Discrete"))                       ,
        types == 3L                                                  ,
        list(list("Control Method", NA_real_, NA_real_, "Discrete")) ,
        types %in% c(4L, 5L)                                         ,
        list(list("Any Number", NA_real_, NA_real_, "Continuous"))
    )
    type_limits <- data.table::rbindlist(type_limits)
    data.table::setnames(
        type_limits,
        c("Name", "Lower Limit Value", "Upper Limit Value", "Numeric Type")
    )
    data.table::set(type_limits, NULL, "Unit Type", "Dimensionless")
    data.table::set(type_limits, NULL, "id", types)
    data.table::set(type_limits, NULL, "class", "ScheduleTypeLimits")
    data.table::set(type_limits, NULL, "name", type_limits$Name)

    type_limits <- data.table::set(
        eplusr::dt_to_load(type_limits),
        NULL,
        "field",
        NULL
    )
    data.table::setcolorder(type_limits, c("id", "class", "name", "value"))

    type_limits
}
