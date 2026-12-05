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

# List every source field that references SCHEDULE_YEAR, including AC_SYS
# supply-temperature fields whose legacy names omit the word SCHEDULE.
schedule__reference_fields <- function(dest, table) {
    checkmate::assert_class(dest, "DBIConnection")
    checkmate::assert_string(table, min.chars = 1L)

    fields <- DBI::dbListFields(dest, table)
    references <- grep("SCHEDULE", fields, value = TRUE)
    if (identical(table, "AC_SYS")) {
        references <- union(
            references,
            intersect(c("SUPPLY_T_MIN", "SUPPLY_T_MAX"), fields)
        )
    }
    references
}

# Convert referenced hourly inputs to date-based schedules in either format.
schedule__convert <- function(
    dest,
    ep,
    format = "compact",
    directory = NULL,
    extra_ids = integer()
) {
    checkmate::assert_choice(format, c("compact", "file"))
    # currently, schedules are used in the tables below:
    # - AC_SYS, including the nonstandard SUPPLY_T_MIN/MAX references
    # - DOOR
    # - ENERGY_DEVICE
    # - ENERGY_HOTWATER
    # - ENERGY_LIFT_ESCALATOR
    # - ENERGY_PUMP_FAN
    # - ENERGY_PUMP_GROUP
    # - EQUIPMENT_GAINS
    # - HEATING_PIPE
    # - HEATING_SYSTEM
    # - LIGHT_GAINS
    # - OCCUPANT_GAINS
    # - ROOM
    # - ROOM_GROUP
    # - ROOM_TYPE_DATA
    # - WINDOW

    # get all schedules that are used in the model
    tbls <- DBI::dbListTables(dest)

    # find tables that reference schedules
    ids_ref <- unique(un_list(
        recursive = TRUE,
        lapply(tbls[tbls != "SCHEDULE_YEAR"], function(tbl) {
            # Check reference columns first so non-schedule tables skip row
            # existence queries altogether.
            col_ref <- schedule__reference_fields(dest, tbl)
            # RH is selected from effective room controls below; legacy
            # group fields and unused catalogue rows do not own those units.
            if (tbl %in% c("ROOM_GROUP", "ROOM_TYPE_DATA")) {
                col_ref <- setdiff(
                    col_ref,
                    c("SET_RH_MIN_SCHEDULE", "SET_RH_MAX_SCHEDULE")
                )
            }
            if (length(col_ref) == 0L) {
                return(NULL)
            }
            has_row <- nrow(DBI::dbGetQuery(
                dest,
                sprintf("SELECT 1 FROM '%s' LIMIT 1", tbl)
            )) >
                0L
            if (!has_row) {
                return(NULL)
            }
            # get the distinct values of the referenced schedules
            DBI::dbGetQuery(
                dest,
                sprintf(
                    "SELECT DISTINCT %s FROM '%s'",
                    paste(col_ref, collapse = ", "),
                    tbl
                )
            )
        })
    ))
    # NULL means that the optional reference is not assigned, while zero is
    # DeST's sentinel for a default or unused schedule. Neither value names a
    # SCHEDULE_YEAR row, and retaining NA would emit it as a SQL identifier.
    ids_ref <- union(ids_ref[!is.na(ids_ref) & ids_ref != 0L], extra_ids)
    ids_ref <- union(ids_ref, schedule__relative_humidity_ids(dest))
    if (length(ids_ref) > 0L) {
        schedule <- data.table::setDT(DBI::dbGetQuery(
            dest,
            sprintf(
                paste(
                    "SELECT * FROM SCHEDULE_YEAR",
                    "WHERE SCHEDULE_ID IN (%s) ORDER BY SCHEDULE_ID"
                ),
                paste(ids_ref, collapse = ", ")
            )
        ))
        # This broad scan includes disabled controls and unused room types.
        # Owning converters validate active references; an inactive unresolved
        # reference must not prevent conversion of the schedules actually used.
        if (anyDuplicated(schedule$SCHEDULE_ID)) {
            stop("Duplicate SCHEDULE_YEAR IDs.", call. = FALSE)
        }
        data.table::set(
            schedule,
            NULL,
            "DATA",
            Map(
                schedule__decode,
                schedule$DATA,
                schedule$NAME
            )
        )
    } else {
        schedule <- data.table::data.table()
    }

    # Range ventilation needs a normalized max-minus-min schedule because an
    # EnergyPlus ventilation availability schedule is a fraction, not an ACH
    # value. Generate those hourly values alongside source rows.
    derived <- ventilation__range_schedule_rows(dest)
    schedule <- data.table::rbindlist(
        list(schedule, derived),
        use.names = TRUE,
        fill = TRUE
    )
    schedule <- schedule__scale_relative_humidity(dest, schedule)
    if (nrow(schedule) == 0L) {
        return(NULL)
    }

    schedule__validate(schedule)
    temperature_conflicts <- schedule__temperature_conflicts(dest, schedule)
    schedule__warn_temperature_conflicts(temperature_conflicts)
    type_limits <- schedule__convert_type_limits(dest, ep, schedule)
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
        checkmate::assert_choice(format, c("compact", "file"))
        files <- schedule__write_csv(schedule, directory)
        fields <- lapply(seq_len(nrow(schedule)), function(i) {
            # The first nine fields exist in every supported target version.
            values <- c(
                schedule$NAME[[i]],
                limits[[i]],
                files,
                i,
                0L,
                DEST_HOURS_PER_YEAR,
                "Comma",
                "No",
                60L
            )
            if (
                numeric_version(as.character(ep$version())) >=
                    numeric_version("22.1")
            ) {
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
    out <- conv__combine_outputs(
        list(
            conv__load(dest, ep, type_limits),
            conv__load(dest, ep, records)
        ),
        table = schedule
    )
    attr(out, "files") <- files
    attr(out, "temperature_conflicts") <- temperature_conflicts
    out
}

# Diagnose effective conditioned-room temperature pairs using the decoded
# hourly data already needed for conversion. Shared control triples are compared once;
# neither source schedules nor target values are changed to repair conflicts.
schedule__temperature_conflicts <- function(dest, schedule) {
    empty <- data.table::data.table(
        HEATING_ID = integer(),
        COOLING_ID = integer(),
        AC_SCHEDULE_ID = integer(),
        ROOM_IDS = list(),
        ROOM_NAMES = list(),
        HOURS = integer(),
        FIRST_HOUR_INDEX = integer(),
        HEATING_C = double(),
        COOLING_C = double()
    )
    required <- list(
        ROOM = c("ID", "NAME", "TYPE", "OF_ROOM_GROUP"),
        ROOM_GROUP = c("ROOM_GROUP_ID", "IS_AC_ROOM"),
        ROOM_TYPE_DATA = c(
            "ID",
            "AC_SCHEDULE_ID",
            "SET_T_MIN_SCHEDULE",
            "SET_T_MAX_SCHEDULE"
        )
    )
    tables <- DBI::dbListTables(dest)
    available <- vapply(
        names(required),
        function(table) {
            table %in% tables && db_has_fields(dest, table, required[[table]])
        },
        logical(1L)
    )
    if (!all(available) || nrow(schedule) == 0L) {
        return(empty)
    }
    rooms <- DBI::dbGetQuery(
        dest,
        paste(
            "SELECT R.ID AS ROOM_ID, R.NAME AS ROOM_NAME,",
            "T.SET_T_MIN_SCHEDULE AS HEATING_ID,",
            "T.SET_T_MAX_SCHEDULE AS COOLING_ID, T.AC_SCHEDULE_ID FROM ROOM R",
            "INNER JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID",
            "INNER JOIN ROOM_TYPE_DATA T ON R.TYPE = T.ID",
            "WHERE G.IS_AC_ROOM <> 0 AND T.AC_SCHEDULE_ID <> 0",
            "AND T.SET_T_MIN_SCHEDULE <> 0 AND T.SET_T_MAX_SCHEDULE <> 0",
            "ORDER BY R.ID"
        )
    )
    pairs <- unique(rooms[c("HEATING_ID", "COOLING_ID", "AC_SCHEDULE_ID")])
    heat_index <- match(pairs$HEATING_ID, schedule$SCHEDULE_ID)
    cool_index <- match(pairs$COOLING_ID, schedule$SCHEDULE_ID)
    ac_index <- match(pairs$AC_SCHEDULE_ID, schedule$SCHEDULE_ID)
    records <- vector("list", nrow(pairs))
    # Shared bounds can serve rooms with different availability. Compare each
    # distinct triple once so inactive hours and rooms are never reported as
    # effective conflicts. This diagnostic does not repair target setpoints.
    # Missing references remain the owning thermostat converter's error, not
    # an invented numeric value in this supplementary diagnostic.
    for (i in seq_len(nrow(pairs))) {
        if (anyNA(c(heat_index[[i]], cool_index[[i]], ac_index[[i]]))) {
            next
        }
        heat <- schedule$DATA[[heat_index[[i]]]]
        cool <- schedule$DATA[[cool_index[[i]]]]
        availability <- schedule$DATA[[ac_index[[i]]]]
        inverted <- which(availability > 0 & heat > cool)
        if (!length(inverted)) {
            next
        }
        first <- inverted[[1L]]
        selected <- rooms$HEATING_ID == pairs$HEATING_ID[[i]] &
            rooms$COOLING_ID == pairs$COOLING_ID[[i]] &
            rooms$AC_SCHEDULE_ID == pairs$AC_SCHEDULE_ID[[i]]
        records[[i]] <- data.table::data.table(
            HEATING_ID = pairs$HEATING_ID[[i]],
            COOLING_ID = pairs$COOLING_ID[[i]],
            AC_SCHEDULE_ID = pairs$AC_SCHEDULE_ID[[i]],
            ROOM_IDS = list(rooms$ROOM_ID[selected]),
            ROOM_NAMES = list(rooms$ROOM_NAME[selected]),
            HOURS = length(inverted),
            FIRST_HOUR_INDEX = first - 1L,
            HEATING_C = heat[[first]],
            COOLING_C = cool[[first]]
        )
    }
    data.table::rbindlist(c(list(empty), records))
}

# Warn before EnergyPlus is run, including a bounded readable sample and the
# complete structured pair diagnostics on the condition for batch callers.
schedule__warn_temperature_conflicts <- function(conflicts) {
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
                    " (DeST hour index %i; %i conflicting hour(s)); rooms: %s"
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
            " effective temperature control schedule group(s) during AC availability > 0. ",
            "Source values are preserved; EnergyPlus may reject these controls. ",
            paste(details, collapse = "; ")
        ),
        class = "destep_thermostat_conflict",
        conflicts = conflicts
    )
    invisible(NULL)
}

# Access stores a non-leap year's 8760 IEEE doubles in little-endian order.
# Reject truncated or extra data rather than silently reading only a prefix.
schedule__decode <- function(bytes, name) {
    if (!is.raw(bytes) || length(bytes) != DEST_HOURS_PER_YEAR * 8L) {
        stop(
            "Schedule '",
            name,
            "' must contain exactly ",
            DEST_HOURS_PER_YEAR,
            " binary doubles.",
            call. = FALSE
        )
    }
    readBin(
        bytes,
        what = "double",
        n = DEST_HOURS_PER_YEAR,
        size = 8L,
        endian = "little"
    )
}

# Validate both decoded and derived schedules before formatting or writing files.
schedule__validate <- function(schedule) {
    if (anyNA(schedule$TYPE) || any(!schedule$TYPE %in% 1:5)) {
        stop(
            "Unsupported SCHEDULE_YEAR TYPE; expected 1 through 5.",
            call. = FALSE
        )
    }
    if (
        anyNA(schedule$NAME) ||
            any(!nzchar(schedule$NAME)) ||
            anyDuplicated(tolower(schedule$NAME))
    ) {
        stop("Schedule names must be nonempty and unique.", call. = FALSE)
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
        stop(
            sprintf(
                "Schedules require %i finite hourly values: %s",
                DEST_HOURS_PER_YEAR,
                paste(schedule$NAME[!valid], collapse = ", ")
            ),
            call. = FALSE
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
    out[1L] <- name
    out[2L] <- limits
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
    checkmate::assert_string(directory, min.chars = 1L)
    if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE)) {
        stop("Cannot create schedule_directory: ", directory, call. = FALSE)
    }
    directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
    if (grepl("[,;!\\r\\n]", directory, perl = TRUE)) {
        stop("schedule_directory contains IDF delimiters.", call. = FALSE)
    }
    path <- tempfile("destep-schedules-", tmpdir = directory, fileext = ".csv")
    columns <- lapply(schedule$DATA, sprintf, fmt = "%.17g")
    data.table::fwrite(
        data.table::as.data.table(columns),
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
schedule__run_period <- function(ep, days) {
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
    do.call(ep$add, list(RunPeriod = values))
    invisible(NULL)
}

# Allocate deterministic derived names without renaming any source schedule or
# companion object that already occupies a candidate or suffixed name.
schedule__reserve_names <- function(candidates, reserved = character()) {
    n <- length(candidates)
    if (n == 0L) {
        return(character())
    }
    reserved_clean <- reserved[!is.na(reserved) & nzchar(reserved)]
    # Fast path when candidates are distinct and disjoint from reserved names.
    if (
        !anyNA(candidates) &&
            !collapse::any_duplicated(candidates) &&
            (length(reserved_clean) == 0L ||
                collapse::allNA(collapse::fmatch(candidates, reserved_clean)))
    ) {
        return(candidates)
    }

    # Track occupied names in a hash environment so collision checks stay O(1)
    # amortized even when suffixed names like "Name (2)" are already reserved.
    used <- new.env(
        hash = TRUE,
        parent = emptyenv(),
        size = length(reserved_clean) + n
    )
    for (name in reserved_clean) {
        assign(name, TRUE, envir = used)
    }
    used_empty <- FALSE
    used_na <- FALSE
    out <- character(n)
    for (i in seq_len(n)) {
        root <- candidates[[i]]
        value <- root
        suffix <- 2L
        repeat {
            taken <- if (is.na(value)) {
                used_na
            } else if (!nzchar(value)) {
                used_empty
            } else {
                exists(value, envir = used, inherits = FALSE)
            }
            if (!taken) {
                break
            }
            value <- sprintf("%s (%i)", root, suffix)
            suffix <- suffix + 1L
        }
        out[[i]] <- value
        if (is.na(value)) {
            used_na <- TRUE
        } else if (!nzchar(value)) {
            used_empty <- TRUE
        } else {
            assign(value, TRUE, envir = used)
        }
    }
    out
}

# Resolve only humidity boundaries used by conditioned rooms. ROOM.TYPE owns
# the effective controls; ROOM_GROUP contributes membership and the AC flag.
# Keep this source query independent of the thermostat/HVAC object writers.
schedule__relative_humidity_pairs <- function(dest) {
    required <- list(
        ROOM = c("TYPE", "OF_ROOM_GROUP"),
        ROOM_GROUP = c("ROOM_GROUP_ID", "IS_AC_ROOM"),
        ROOM_TYPE_DATA = c(
            "ID",
            "AC_SCHEDULE_ID",
            "SET_RH_MIN_SCHEDULE",
            "SET_RH_MAX_SCHEDULE"
        )
    )
    tables <- DBI::dbListTables(dest)
    present <- vapply(
        names(required),
        function(table) {
            table %in% tables && db_has_fields(dest, table, required[[table]])
        },
        logical(1L)
    )
    if (!all(present)) {
        return(data.table::data.table(MIN_ID = integer(), MAX_ID = integer()))
    }
    data.table::setDT(DBI::dbGetQuery(
        dest,
        paste(
            "SELECT DISTINCT T.SET_RH_MIN_SCHEDULE AS MIN_ID,",
            "T.SET_RH_MAX_SCHEDULE AS MAX_ID FROM ROOM R",
            "INNER JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID",
            "INNER JOIN ROOM_TYPE_DATA T ON R.TYPE = T.ID",
            "WHERE G.IS_AC_ROOM <> 0 AND T.AC_SCHEDULE_ID <> 0"
        )
    ))
}

# Share one effective-source selection for scaling, name mapping and bounds.
schedule__relative_humidity_ids <- function(dest) {
    ids <- unlist(schedule__relative_humidity_pairs(dest), use.names = FALSE)
    unique(ids[!is.na(ids) & ids != 0L])
}

# Collect every schedule reference except the two humidity-limit fields.
schedule__nonhumidity_reference_ids <- function(dest) {
    conv__cache_get(dest, "schedule_nonhumidity_reference_ids", function() {
        # List tables once and inspect schema fields before testing for rows,
        # avoiding repeated dbListTables() and COUNT(*) scans inside the loop.
        tables <- setdiff(DBI::dbListTables(dest), "SCHEDULE_YEAR")
        ids <- un_list(
            recursive = TRUE,
            lapply(
                tables,
                function(table) {
                    fields <- schedule__reference_fields(dest, table)
                    fields <- setdiff(
                        fields,
                        c("SET_RH_MIN_SCHEDULE", "SET_RH_MAX_SCHEDULE")
                    )
                    if (length(fields) == 0L) {
                        return(NULL)
                    }
                    quoted_table <- as.character(DBI::dbQuoteIdentifier(
                        dest,
                        table
                    ))
                    has_row <- nrow(DBI::dbGetQuery(
                        dest,
                        paste0("SELECT 1 FROM ", quoted_table, " LIMIT 1")
                    )) >
                        0L
                    if (!has_row) {
                        return(NULL)
                    }
                    DBI::dbGetQuery(
                        dest,
                        sprintf(
                            "SELECT DISTINCT %s FROM %s",
                            paste(sprintf("`%s`", fields), collapse = ", "),
                            quoted_table
                        )
                    )
                }
            )
        )

        unique(ids[!is.na(ids) & ids != 0L])
    })
}

# Return humidity schedules that also need to retain their original unit use.
schedule__shared_relative_humidity_ids <- function(dest) {
    intersect(
        schedule__relative_humidity_ids(dest),
        schedule__nonhumidity_reference_ids(dest)
    )
}

# Build deterministic names for percent copies of shared humidity schedules.
schedule__relative_humidity_name_map <- function(dest) {
    shared_ids <- schedule__shared_relative_humidity_ids(dest)
    if (length(shared_ids) == 0L) {
        return(data.table::data.table())
    }

    source <- data.table::setDT(DBI::dbGetQuery(
        dest,
        sprintf(
            paste(
                "SELECT SCHEDULE_ID, NAME FROM SCHEDULE_YEAR",
                "WHERE SCHEDULE_ID IN (%s) ORDER BY SCHEDULE_ID"
            ),
            paste(shared_ids, collapse = ", ")
        )
    ))
    unresolved <- setdiff(shared_ids, source$SCHEDULE_ID)
    if (length(unresolved) > 0L) {
        stop(
            sprintf(
                "Cannot resolve relative-humidity schedule ID(s): [%s].",
                paste(unresolved, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    existing_names <- DBI::dbGetQuery(
        dest,
        "SELECT NAME FROM SCHEDULE_YEAR ORDER BY SCHEDULE_ID"
    )$NAME
    candidates <- paste(source$NAME, "[Relative Humidity Percent]")
    data.table::set(
        source,
        NULL,
        "NAME",
        schedule__reserve_names(candidates, existing_names)
    )
    source
}

# Substitute derived percent-copy names only for shared humidity references.
schedule__relative_humidity_reference_names <- function(dest, ids, names) {
    mapping <- schedule__relative_humidity_name_map(dest)
    if (nrow(mapping) == 0L) {
        return(names)
    }

    index <- match(ids, mapping$SCHEDULE_ID)
    replace <- !is.na(index)
    names[replace] <- mapping$NAME[index[replace]]
    names
}

# Convert DeST relative-humidity fractions to the percent values required by
# EnergyPlus schedules while preserving all non-humidity schedules unchanged.
schedule__scale_relative_humidity <- function(dest, schedule) {
    humidity_ids <- schedule__relative_humidity_ids(dest)
    if (length(humidity_ids) == 0L) {
        return(schedule)
    }

    rows <- which(schedule$SCHEDULE_ID %in% humidity_ids)
    unresolved <- setdiff(humidity_ids, schedule$SCHEDULE_ID[rows])
    if (length(unresolved) > 0L) {
        stop(
            sprintf(
                "Cannot resolve relative-humidity schedule ID(s): [%s].",
                paste(unresolved, collapse = ", ")
            ),
            call. = FALSE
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
            stop(
                sprintf(
                    paste(
                        "Relative-humidity schedule %s must contain %i finite",
                        "DeST fraction values in [0, 1]."
                    ),
                    schedule$SCHEDULE_ID[[row]],
                    DEST_HOURS_PER_YEAR
                ),
                call. = FALSE
            )
        }
    }

    schedule__assert_relative_humidity_bounds(dest, schedule)
    # Scaling changes target units; keep the caller's decoded source untouched.
    schedule <- data.table::copy(schedule)
    shared_ids <- schedule__shared_relative_humidity_ids(dest)
    direct_rows <- which(
        schedule$SCHEDULE_ID %in% setdiff(humidity_ids, shared_ids)
    )
    for (row in direct_rows) {
        values <- schedule$DATA[[row]]
        data.table::set(schedule, row, "DATA", list(list(values * 100)))
    }

    # Percent RH must not retain Fraction or On/Off limits of 0--1. Values
    # have already passed the physical 0--100 percent check above.
    data.table::set(schedule, direct_rows, "TYPE", 4L)

    # A shared DeST schedule has two physical roles with different units.
    # Preserve its original values and add a percent copy for Humidistat.
    mapping <- schedule__relative_humidity_name_map(dest)
    if (nrow(mapping) > 0L) {
        duplicate_rows <- match(mapping$SCHEDULE_ID, schedule$SCHEDULE_ID)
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

    schedule
}

# Check effective conditioned-room humidity pairs hour by hour before scaling;
# an inverted lower/upper bound is invalid in both simulators.
schedule__assert_relative_humidity_bounds <- function(dest, schedule) {
    pairs <- schedule__relative_humidity_pairs(dest)
    if (nrow(pairs) == 0L) {
        return(invisible(NULL))
    }
    pairs <- unique(pairs)
    keep <- !is.na(pairs$MIN_ID) &
        pairs$MIN_ID != 0L &
        !is.na(pairs$MAX_ID) &
        pairs$MAX_ID != 0L
    pairs <- pairs[keep]
    for (i in seq_len(nrow(pairs))) {
        min_values <- schedule$DATA[[match(
            pairs$MIN_ID[[i]],
            schedule$SCHEDULE_ID
        )]]
        max_values <- schedule$DATA[[match(
            pairs$MAX_ID[[i]],
            schedule$SCHEDULE_ID
        )]]
        control__assert_rh_bounds(
            min_values,
            max_values,
            context_label = "Relative-humidity",
            min_id = pairs$MIN_ID[[i]],
            max_id = pairs$MAX_ID[[i]]
        )
    }

    invisible(NULL)
}

# Retain the DeST schedule type checks in the target object references.
schedule__convert_type_limits <- function(dest, ep, schedule) {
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
