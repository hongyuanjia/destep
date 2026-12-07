test_that("Compact merges identical consecutive days and equal hourly intervals", {
    values <- rep(c(rep(0, 8L), rep(1, 8L), rep(0, 8L)), 365L)
    fields <- schedule__compact_values(values, "daily", "Fraction")
    expect_equal(
        fields,
        c(
            "daily",
            "Fraction",
            "Through: 12/31",
            "For: AllDays",
            "Interpolate: No",
            "Until: 08:00",
            "0",
            "Until: 16:00",
            "1",
            "Until: 24:00",
            "0"
        )
    )
    expect_identical(destep_test_expand_compact(fields), values)
    constant <- schedule__compact_values(
        rep(0.35, 8760L),
        "constant",
        "Any Number"
    )
    expect_length(constant, 7L)
    expect_identical(destep_test_expand_compact(constant), rep(0.35, 8760L))
})

test_that("Compact preserves irregular profiles and tiny differences across dates", {
    set.seed(42)
    cases <- list(
        rep(as.double(1:365), each = 24L),
        rep(c(rep(1, 120L), rep(0, 48L)), length.out = 8760L),
        runif(8760L),
        replace(
            rep(1, 8760L),
            c(24L, 31L * 24L + 1L, 8760L),
            c(1 + .Machine$double.eps, 1 - .Machine$double.eps, 2)
        )
    )
    for (values in cases) {
        fields <- schedule__compact_values(values, "irregular", "Any Number")
        # R's decimal parser can differ by a few floating-point ulps; grouping
        # itself is exact, and serialization retains 17 significant digits.
        expect_lte(
            max(abs(destep_test_expand_compact(fields) - values)),
            2 * .Machine$double.eps * max(1, max(abs(values)))
        )
        expect_false(any(grepl("Weekday|Weekend|Monday", fields)))
    }
    # A run crossing January/February is represented by one end date.
    fields <- schedule__compact_values(
        c(rep(1, 40L * 24L), rep(2, 325L * 24L)),
        "cross-month",
        "Any Number"
    )
    expect_equal(
        fields[startsWith(fields, "Through:")],
        c("Through: 02/09", "Through: 12/31")
    )
})

test_that("binary schedules reject missing, nonfinite and malformed input", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_schedule_db(list(rep(1, 8760L)))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    for (values in list(
        numeric(),
        rep(1, 24L),
        rep(1, 8784L),
        rep(NA_real_, 8760L),
        replace(rep(1, 8760L), 10L, NaN),
        replace(rep(1, 8760L), 10L, Inf)
    )) {
        DBI::dbExecute(
            dest,
            "UPDATE SCHEDULE_YEAR SET DATA = ?",
            params = list(list(destep_test_schedule_blob(values)))
        )
        expect_error(schedule__convert(dest, ep), "8760")
    }
})

test_that("File retains full precision and never overwrites an earlier conversion", {
    set.seed(43)
    values <- list(runif(8760L), rep(0.35, 8760L))
    dest <- destep_test_schedule_db(values)
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    ep <- eplusr::empty_idf(23.1)
    directory <- withr::local_tempdir()
    out <- schedule__convert(dest, ep, "file", directory)
    path <- out$audit$files
    data <- read.csv(path, header = FALSE)
    expect_lte(max(abs(data[[1L]] - values[[1L]])), 2 * .Machine$double.eps)
    expect_identical(data[[2L]], values[[2L]])
    expect_identical(
        readLines(path),
        paste(
            sprintf("%.17g", values[[1L]]),
            sprintf("%.17g", values[[2L]]),
            sep = ","
        )
    )
    expect_equal(nrow(data), 8760L)
    expect_equal(
        out$objects$value$value_num[
            out$objects$value$field_name == "Column Number"
        ],
        c(1, 2)
    )
    expect_true(all(
        out$objects$value$value_chr[
            out$objects$value$field_name == "File Name"
        ] ==
            path
    ))
    expect_equal(
        out$objects$value$value_chr[
            out$objects$value$field_name ==
                "Adjust Schedule for Daylight Savings"
        ],
        c("No", "No")
    )
    again <- schedule__convert(dest, ep, "file", directory)
    expect_false(identical(again$audit$files, path))
    expect_true(file.exists(path))
})

test_that("unused references are ignored while duplicate identities and invalid types fail", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_schedule_db(list(rep(1, 8760L)))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(dest, "UPDATE SCHEDULE_USAGE SET SCHEDULE_ID = 99")
    expect_null(schedule__convert(dest, ep))
    DBI::dbExecute(dest, "UPDATE SCHEDULE_USAGE SET SCHEDULE_ID = 1")
    DBI::dbExecute(dest, "UPDATE SCHEDULE_YEAR SET TYPE = 99")
    expect_error(
        schedule__convert(dest, ep),
        "TYPE",
        class = "destep_invalid_schedule_data"
    )
    DBI::dbExecute(dest, "UPDATE SCHEDULE_YEAR SET TYPE = 4")
    DBI::dbExecute(
        dest,
        "INSERT INTO SCHEDULE_YEAR SELECT * FROM SCHEDULE_YEAR"
    )
    expect_error(
        schedule__convert(dest, ep),
        "Duplicate",
        class = "destep_invalid_schedule_data"
    )
})

test_that("schedule options validate format, files and inclusive source days", {
    expect_identical(destep_opts()$schedule_format, "compact")
    expect_error(destep_opts(schedule_format = "other"), "schedule_format")
    expect_error(destep_opts(schedule_format = "file"), "schedule_directory")
    expect_error(destep_opts(schedule_directory = "unused"), "requires")
    for (days in list(
        c(0, 365),
        c(1, 366),
        c(10, 9),
        c(1.5, 3),
        NA,
        c(1, NA)
    )) {
        expect_error(destep_opts(run_period = days))
    }
    opts <- destep_opts(run_period = c(59, 61))
    ep <- eplusr::empty_idf(23.1)
    rp <- schedule__run_period(ep, opts$run_period)
    expect_false("RunPeriod" %in% ep$class_name())
    conv__commit_outputs(ep, rp)
    tab <- ep$to_table(class = "RunPeriod")
    expect_equal(
        as.numeric(tab$value[
            tab$field %in%
                c(
                    "Begin Month",
                    "Begin Day of Month",
                    "End Month",
                    "End Day of Month"
                )
        ]),
        c(2, 28, 3, 2)
    )
    expect_equal(
        tab$value[tab$field == "Use Weather File Daylight Saving Period"],
        "No"
    )
    expect_equal(tab$value[tab$field == "Begin Year"], "2001")
})

test_that("File and run periods respect the older target schema", {
    skip_if_not("9.0.1" %in% eplusr::avail_eplus())
    ep <- eplusr::empty_idf("9.0.1")
    dest <- destep_test_schedule_db(list(rep(1, 8760L)))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    out <- schedule__convert(dest, ep, "file", withr::local_tempdir())
    expect_false(
        "Adjust Schedule for Daylight Savings" %in% out$objects$value$field_name
    )
    expect_equal(
        out$objects$value$value_num[
            out$objects$value$field_name == "Minutes per Item"
        ],
        60
    )
    conv__commit_outputs(ep, schedule__run_period(ep, c(365L, 365L)))
    period <- ep$to_table(class = "RunPeriod")
    expect_equal(period$value[period$field == "Begin Day of Month"], "31")
    expect_equal(
        period$value[period$field == "Use Weather File Daylight Saving Period"],
        "No"
    )
})

test_that("schedule conversion ignores missing and zero references", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 10L,
            NAME = "Always On",
            TYPE = 1L,
            DATA = I(list(destep_test_schedule_blob(rep(1, 8760L))))
        )
    )
    DBI::dbWriteTable(
        dest,
        "DOOR",
        data.frame(
            ID = 1:2,
            SCHEDULE = c(NA_integer_, NA_integer_)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_USAGE",
        data.frame(
            ID = 1:3,
            SCHEDULE_ID = c(10L, 0L, NA_integer_)
        )
    )

    schedule <- schedule__convert(dest, ep)

    expect_true(conv__is_result(schedule))
    expect_equal(schedule$facts$table$SCHEDULE_ID, 10L)
})

test_that("relative-humidity schedules convert DeST fractions to percent", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(10L, 20L),
            NAME = c("RH Minimum", "RH Maximum"),
            TYPE = c(4L, 4L),
            DATA = I(list(
                destep_test_schedule_blob(rep(0.35, 8760L)),
                destep_test_schedule_blob(rep(0.60, 8760L))
            ))
        )
    )
    destep_test_humidity_usage(dest, 10L, 20L)

    schedule <- schedule__convert(dest, ep)
    table <- schedule$facts$table

    expect_equal(unique(table[SCHEDULE_ID == 10L]$DATA[[1L]]), 35)
    expect_equal(unique(table[SCHEDULE_ID == 20L]$DATA[[1L]]), 60)
})

test_that("relative-humidity schedule conversion duplicates shared units", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 10L,
            NAME = "Shared Schedule",
            TYPE = 4L,
            DATA = I(list(destep_test_schedule_blob(rep(0.35, 8760L))))
        )
    )
    destep_test_humidity_usage(dest, 10L, 10L, 10L)

    schedule <- schedule__convert(dest, ep)
    table <- schedule$facts$table

    expect_equal(nrow(table), 2L)
    expect_equal(
        unique(table[NAME == "Shared Schedule"]$DATA[[1L]]),
        0.35
    )
    expect_equal(
        unique(
            table[
                NAME == "Shared Schedule [Relative Humidity Percent]"
            ]$DATA[[1L]]
        ),
        35
    )
    expect_equal(
        schedule_store__rh_reference_names(
            dest,
            10L,
            "Shared Schedule"
        ),
        "Shared Schedule [Relative Humidity Percent]"
    )
})

test_that("relative-humidity schedule conversion rejects unsupported units", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 10L,
            NAME = "RH Percent",
            TYPE = 4L,
            DATA = I(list(destep_test_schedule_blob(rep(35, 8760L))))
        )
    )
    destep_test_humidity_usage(dest, 10L, 10L)

    expect_error(
        schedule__convert(dest, ep),
        "fraction values in \\[0, 1\\]"
    )
})

test_that("relative-humidity schedule conversion rejects inverted bounds", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(10L, 20L),
            NAME = c("RH Minimum", "RH Maximum"),
            TYPE = c(4L, 4L),
            DATA = I(list(
                destep_test_schedule_blob(rep(0.70, 8760L)),
                destep_test_schedule_blob(rep(0.60, 8760L))
            ))
        )
    )
    destep_test_humidity_usage(dest, 10L, 20L)

    expect_error(
        schedule__convert(dest, ep),
        "lower schedule 10 exceeds upper schedule 20"
    )
})

test_that("schedule conversion returns null without valid references", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 10L,
            NAME = "Always On",
            TYPE = 1L,
            DATA = I(list(destep_test_schedule_blob(rep(1, 8760L))))
        )
    )
    DBI::dbWriteTable(
        dest,
        "DOOR",
        data.frame(
            ID = 1:2,
            SCHEDULE = c(NA_integer_, NA_integer_)
        )
    )
    DBI::dbWriteTable(
        dest,
        "WINDOW",
        data.frame(
            ID = 1L,
            SCHEDULE = 0L
        )
    )

    expect_null(schedule__convert(dest, ep))
})

test_that("real model uses valid date-based schedules in both formats", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    directory <- withr::local_tempdir()
    for (format in c("compact", "file")) {
        opts <- destep_opts(
            schedule_format = format,
            schedule_directory = if (format == "file") directory else NULL,
            run_period = c(59L, 61L)
        )
        idf <- to_idf(src, 23.1, options = opts)
        expect_true(idf$is_valid())
        class <- if (format == "compact") {
            "Schedule:Compact"
        } else {
            "Schedule:File"
        }
        expect_gt(nrow(idf$to_table(class = class)), 0L)
        expect_identical(
            destep_audit(idf)$schedules$run_period,
            c(59L, 61L)
        )
        files <- destep_audit(idf)$schedules$files
        expect_true(all(file.exists(files)))
    }
})

# Percent conversion must update the target limits while shared fraction uses
# retain their original 0--1 values, in both supported schedule formats.
test_that("fractional RH inputs use percent-compatible target limits", {
    connections <- list()
    directories <- character()
    on.exit(lapply(connections, DBI::dbDisconnect), add = TRUE)
    on.exit(unlink(directories, recursive = TRUE), add = TRUE)
    for (shared in c(FALSE, TRUE)) {
        dest <- destep_test_schedule_db(list(rep(0.4, 8760L)))
        connections[[length(connections) + 1L]] <- dest
        DBI::dbExecute(dest, "UPDATE SCHEDULE_YEAR SET TYPE=1")
        if (!shared) {
            DBI::dbRemoveTable(dest, "SCHEDULE_USAGE")
        }
        destep_test_humidity_usage(dest, 1L, 1L)
        directory <- tempfile("destep-rh-limits-")
        directories <- c(directories, directory)
        for (format in c("compact", "file")) {
            ep <- eplusr::empty_idf("23.1")
            result <- schedule__convert(dest, ep, format, directory)
            schedules <- result$facts$table
            name <- schedule_store__rh_reference_names(
                dest,
                1L,
                "source 1"
            )
            row <- which(schedules$NAME == name)
            expect_identical(schedules$DATA[[row]], rep(40, 8760L))
            values <- result$objects$value
            id <- values$rleid[
                values$field_index == 1L & values$value_chr == name
            ]
            limit <- values$value_chr[
                values$rleid == id & values$field_index == 2L
            ]
            expect_identical(limit, "Any Number")
            if (shared) {
                expect_identical(schedules$DATA[[1L]], rep(0.4, 8760L))
                expect_identical(schedules$TYPE[[1L]], 1L)
            }
        }
    }
})

# Catalogue rows and legacy group controls are not effective room RH inputs.
# They must neither block conversion nor change the units of another use.
test_that("only effective room humidity references affect schedules", {
    dest <- destep_test_schedule_db(list(rep(0.4, 8760L)))
    on.exit(DBI::dbDisconnect(dest))
    DBI::dbRemoveTable(dest, "SCHEDULE_USAGE")
    destep_test_humidity_usage(dest, 1L, 1L)
    DBI::dbExecute(
        dest,
        "ALTER TABLE ROOM_GROUP ADD COLUMN SET_RH_MIN_SCHEDULE INTEGER"
    )
    DBI::dbExecute(
        dest,
        "ALTER TABLE ROOM_GROUP ADD COLUMN SET_RH_MAX_SCHEDULE INTEGER"
    )
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_GROUP SET SET_RH_MIN_SCHEDULE=777, SET_RH_MAX_SCHEDULE=778"
    )
    DBI::dbExecute(dest, "INSERT INTO ROOM_TYPE_DATA VALUES (2, 99, 888, 889)")
    ep <- eplusr::empty_idf("23.1")
    result <- schedule__convert(dest, ep)
    expect_identical(result$facts$table$DATA[[1L]], rep(40, 8760L))
    # The same unused references become errors when an active room selects them.
    DBI::dbExecute(dest, "UPDATE ROOM SET TYPE=2")
    expect_error(
        schedule__convert(dest, ep),
        "Cannot resolve relative-humidity"
    )
    DBI::dbExecute(dest, "UPDATE ROOM_GROUP SET IS_AC_ROOM=0")
    expect_null(schedule__convert(dest, ep))
    DBI::dbExecute(dest, "UPDATE ROOM_GROUP SET IS_AC_ROOM=1")
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET AC_SCHEDULE_ID=0 WHERE ID=2"
    )
    expect_null(schedule__convert(dest, ep))
})

test_that("schedule_store__read_values caches decoded BLOBs per conversion and validates inputs", {
    dest <- destep_test_schedule_db(list(rep(0.25, 8760L), rep(0.75, 8760L)))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    expect_identical(
        schedule_store__read_values(dest, integer()),
        stats::setNames(list(), character())
    )

    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    first <- schedule_store__read_values(dest, c(2L, 1L, 2L))
    expect_named(first, c("2", "1"))
    expect_identical(first[["1"]], rep(0.25, 8760L))
    expect_identical(first[["2"]], rep(0.75, 8760L))

    # Mutating the underlying table after caching proves subsequent reads hit
    # the per-conversion decoded cache instead of re-reading BLOBs.
    DBI::dbExecute(
        dest,
        "UPDATE SCHEDULE_YEAR SET DATA = ? WHERE SCHEDULE_ID = 1",
        params = list(list(destep_test_schedule_blob(rep(0.99, 8760L))))
    )
    second <- schedule_store__read_values(dest, 1L)
    expect_identical(second[["1"]], rep(0.25, 8760L))

    expect_error(
        schedule_store__read_values(dest, 999L, context = "Test"),
        "Cannot resolve Test schedule ID"
    )
})

test_that("schedule_store__nonhumidity_reference_ids ignores unconverted DeST tables", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(1L, 99L),
            NAME = c("Used", "Corrupted Unconverted"),
            TYPE = c(1L, 1L),
            DATA = I(list(
                destep_test_schedule_blob(rep(1, 8760L)),
                as.raw(1:4)
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(ID = 1L, O_SCHEDULE = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "HEATING_SYSTEM",
        data.frame(HEATING_SYSTEM_ID = 1L, SUPPLY_T_SCHEDULE = 99L)
    )
    DBI::dbWriteTable(
        dest,
        "ENERGY_HOTWATER",
        data.frame(ID = 1L, SCHEDULE = 99L)
    )

    expect_identical(schedule_store__nonhumidity_reference_ids(dest), 1L)
    out <- schedule__convert(dest, eplusr::empty_idf(23.1))
    expect_identical(out$facts$table$SCHEDULE_ID, 1L)
})

test_that("demand-driven schedule__convert filters unused templates and handles empty or unresolved IDs", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(1L, 2L, 3L, 4L, 5L),
            NAME = c(
                "Used Occ",
                "Unused Template",
                "RH Min",
                "RH Max",
                "Corrupt Unused"
            ),
            TYPE = c(1L, 1L, 1L, 1L, 1L),
            DATA = I(list(
                destep_test_schedule_blob(rep(0.8, 8760L)),
                destep_test_schedule_blob(rep(0.5, 8760L)),
                destep_test_schedule_blob(rep(0.35, 8760L)),
                destep_test_schedule_blob(rep(0.65, 8760L)),
                as.raw(1:4)
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(ID = 1L, TYPE = 1L, OF_ROOM_GROUP = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 1L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = c(1L, 2L),
            AC_SCHEDULE_ID = c(1L, 2L),
            O_SCHEDULE = c(1L, 5L),
            SET_RH_MIN_SCHEDULE = c(3L, 0L),
            SET_RH_MAX_SCHEDULE = c(4L, 0L)
        )
    )

    # Empty required_ids compiles nothing and never decodes unused/corrupt rows.
    expect_null(schedule__convert(dest, ep, required_ids = integer()))

    # Derived-only schedules still compile when required_ids is empty.
    derived <- data.table::data.table(
        SCHEDULE_ID = -1L,
        NAME = "Derived Only",
        TYPE = 1L
    )
    data.table::set(derived, NULL, "DATA", list(list(rep(0.25, 8760L))))
    derived_only <- schedule__convert(
        dest,
        ep,
        required_ids = integer(),
        derived = derived
    )
    expect_identical(derived_only$facts$table$NAME, "Derived Only")

    # Requesting only non-RH IDs ignores unused templates, corrupt blobs, and
    # unrequested RH schedules.
    occ_only <- schedule__convert(dest, ep, required_ids = 1L)
    expect_identical(occ_only$facts$table$SCHEDULE_ID, 1L)
    expect_identical(occ_only$facts$table$DATA[[1L]], rep(0.8, 8760L))

    # Requesting RH IDs (explicitly via rh_ids or via include_rh = TRUE) scales them to %.
    with_rh <- schedule__convert(
        dest,
        ep,
        required_ids = c(1L, 3L, 4L),
        rh_ids = c(3L, 4L)
    )
    expect_identical(with_rh$facts$table$SCHEDULE_ID, c(1L, 3L, 4L))
    expect_identical(with_rh$facts$table$DATA[[2L]], rep(35, 8760L))
    expect_identical(with_rh$facts$table$DATA[[3L]], rep(65, 8760L))
    expect_identical(with_rh$facts$table$TYPE, c(1L, 4L, 4L))

    via_flag <- schedule__convert(
        dest,
        ep,
        required_ids = 1L,
        include_rh = TRUE
    )
    expect_identical(via_flag$facts$table$SCHEDULE_ID, c(1L, 3L, 4L))
    expect_identical(via_flag$facts$table$DATA[[2L]], rep(35, 8760L))
    expect_identical(via_flag$facts$table$DATA[[3L]], rep(65, 8760L))

    # Unresolved IDs in demand-driven mode fail immediately rather than leaving
    # dangling IDF references.
    expect_error(
        schedule__convert(dest, ep, required_ids = c(1L, 999L)),
        "Cannot resolve requested SCHEDULE_YEAR ID"
    )
})

test_that("demand-driven schedule__convert handles shared RH and partial RH subsets", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(10L, 20L),
            NAME = c("Shared Fraction", "RH Max"),
            TYPE = c(1L, 1L),
            DATA = I(list(
                destep_test_schedule_blob(rep(0.4, 8760L)),
                destep_test_schedule_blob(rep(0.6, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(ID = 1L, TYPE = 1L, OF_ROOM_GROUP = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 1L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            AC_SCHEDULE_ID = 10L,
            SET_RH_MIN_SCHEDULE = 10L,
            SET_RH_MAX_SCHEDULE = 20L
        )
    )

    # Requesting only the shared ID as an explicit RH consumer preserves its
    # unscaled fraction and emits its percent duplicate without crashing on the
    # absent partner ID 20.
    partial <- schedule__convert(
        dest,
        ep,
        required_ids = 10L,
        rh_ids = 10L
    )
    tab <- partial$facts$table
    expect_equal(nrow(tab), 2L)
    expect_identical(tab$DATA[[1L]], rep(0.4, 8760L))
    expect_identical(
        tab$NAME[[2L]],
        "Shared Fraction [Relative Humidity Percent]"
    )
    expect_identical(tab$DATA[[2L]], rep(40, 8760L))
})

test_that("schedule__convert supports deferred long-table records matching eager compilation", {
    dest <- destep_test_schedule_db(list(rep(0.25, 8760L), rep(0.75, 8760L)))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(
        dest,
        "UPDATE SCHEDULE_YEAR SET TYPE = 1 WHERE SCHEDULE_ID = 1"
    )

    dir_eager <- withr::local_tempdir()
    dir_defer <- withr::local_tempdir()
    for (fmt in c("compact", "file")) {
        ep_eager <- eplusr::empty_idf(23.1)
        ep_defer <- eplusr::empty_idf(23.1)
        eager <- schedule__convert(
            dest,
            ep_eager,
            format = fmt,
            directory = if (fmt == "file") dir_eager else NULL,
            required_ids = c(1L, 2L),
            compile = TRUE
        )
        defer <- schedule__convert(
            dest,
            ep_defer,
            format = fmt,
            directory = if (fmt == "file") dir_defer else NULL,
            required_ids = c(1L, 2L),
            compile = FALSE
        )
        expect_null(defer$objects)
        expect_named(defer$records, c("type_limits", "schedules"))

        conv__commit_outputs(ep_eager, eager)
        conv__commit_outputs(ep_defer, defer)
        expect_identical(ep_defer$class_name(), ep_eager$class_name())
        expect_identical(
            ep_defer$object_name("ScheduleTypeLimits"),
            ep_eager$object_name("ScheduleTypeLimits")
        )
        cls <- if (fmt == "compact") "Schedule:Compact" else "Schedule:File"
        expect_identical(ep_defer$object_name(cls), ep_eager$object_name(cls))
        if (fmt == "compact") {
            expect_identical(
                ep_defer$to_table(class = cls)$value,
                ep_eager$to_table(class = cls)$value
            )
        }
    }
})

test_that("demand-driven schedule compilation on CoA_Chongqin_2015 drops unused templates with zero dangling references", {
    skip_on_cran()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    window__restore_bindings(dest)
    conv__update_names(dest, tables = conv__used_name_tables())
    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    ep <- eplusr::empty_idf(23.1)
    geom_profile <- eplus_geom__profile(ep$version())
    surface <- suppressWarnings(surface__convert(
        dest,
        ep,
        geom_profile,
        "dest"
    ))
    window <- suppressWarnings(window__convert(
        dest,
        ep,
        surface$facts$table,
        geom_profile,
        surface_convection = "dest"
    ))
    door <- door__convert(
        dest,
        ep,
        surface$facts$table,
        geom_profile,
        surface_convection = "dest"
    )
    shading <- shading__convert(
        dest,
        ep,
        window$facts$table,
        geom_profile,
        existing_names = unique(c(
            surface$facts$table$NAME,
            window$facts$table$NAME,
            door$facts$table$NAME
        ))
    )
    thermostat <- suppressWarnings(thermostat__convert(dest, ep))
    ideal_loads <- suppressWarnings(ideal_loads__convert(dest, ep))
    ventilation <- suppressWarnings(ventilation__convert(dest, ep))
    internal_gains <- suppressWarnings(internal_gains__convert(dest, ep))

    required_ids <- schedule_store__clean_ids(
        thermostat$facts$schedule_ids,
        ideal_loads$facts$schedule_ids,
        ventilation$facts$schedule_ids,
        internal_gains$facts$schedule_ids
    )
    derived <- ventilation__range_schedule_rows(dest)
    fallback <- schedule__convert(dest, ep, derived = derived)
    demand <- schedule__convert(
        dest,
        ep,
        required_ids = required_ids,
        rh_ids = ideal_loads$facts$rh_schedule_ids,
        derived = derived,
        compile = FALSE
    )

    expect_lt(nrow(demand$facts$table), 20L)
    expect_gt(nrow(fallback$facts$table), 100L)
    expect_lt(
        nrow(demand$records$schedules),
        sum(fallback$objects$value$class_name == "Schedule:Compact") / 4
    )

    sim_ctrl <- conv__add(
        ep,
        "GlobalGeometryRules" := list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative",
            daylighting_reference_point_coordinate_system = "Relative"
        ),
        "Timestep" := list(number_of_timesteps_per_hour = 12L)
    )
    combined <- conv__combine_outputs(
        list(
            simulation_control = sim_ctrl,
            run_period = schedule__run_period(ep, c(1L, 365L)),
            location = site__convert_location(dest, ep),
            ground_reflectance = site__convert_ground_reflectance(dest, ep),
            ground_temperature = site__convert_ground_temperature(dest, ep),
            building = building__convert(dest, ep),
            zone = zone__convert(dest, ep),
            furniture = furniture__convert(dest, ep),
            surface = surface,
            window = window,
            door = door,
            shading = shading,
            const = const__convert(
                dest,
                ep,
                surface_properties = surface_property__extract_specs(
                    surface$facts$table,
                    door$facts$table
                )
            ),
            schedule = demand,
            thermostat = thermostat,
            outdoor_air = outdoor_air__convert(dest, ep),
            ideal_loads = ideal_loads,
            ventilation = ventilation,
            internal_gains = internal_gains
        ),
        ep = ep
    )
    conv__commit_outputs(ep, combined)

    validation <- ep$validate(level = "final")
    expect_equal(nrow(validation$invalid_reference), 0L)
    expect_true(ep$is_valid(level = "final"))
    expect_equal(ep$object_num("Schedule:Compact"), nrow(demand$facts$table))
})

test_that("demand-driven schedule__convert scales RH only for explicit rh_ids or include_rh = TRUE", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    # Schedule 10 is referenced by ROOM_TYPE_DATA.SET_RH_MIN_SCHEDULE AND as an
    # ordinary fraction schedule (e.g. occupancy when hvac = "none").
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(10L, 11L, 12L),
            NAME = c("Shared Fraction", "AC Avail", "RH Max"),
            TYPE = c(1L, 2L, 4L),
            DATA = I(list(
                destep_test_schedule_blob(rep(0.4, 8760L)),
                destep_test_schedule_blob(rep(1, 8760L)),
                destep_test_schedule_blob(rep(0.6, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(ID = 1L, TYPE = 1L, OF_ROOM_GROUP = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 1L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            AC_SCHEDULE_ID = 11L,
            SET_RH_MIN_SCHEDULE = 10L,
            SET_RH_MAX_SCHEDULE = 12L
        )
    )

    # Without rh_ids and with include_rh = FALSE, requesting ID 10 in a non-RH
    # role must NOT scale it 100x or emit a [Relative Humidity Percent] copy.
    no_rh <- schedule__convert(
        dest,
        ep,
        required_ids = 10L,
        include_rh = FALSE
    )
    expect_equal(nrow(no_rh$facts$table), 1L)
    expect_equal(no_rh$facts$table$NAME, "Shared Fraction")
    expect_equal(no_rh$facts$table$TYPE, 1L)
    expect_equal(no_rh$facts$table$DATA[[1L]][[1L]], 0.4)

    # Passing rh_ids = integer() explicitly behaves identically.
    empty_rh <- schedule__convert(
        dest,
        ep,
        required_ids = 10L,
        rh_ids = integer(),
        include_rh = FALSE
    )
    expect_equal(nrow(empty_rh$facts$table), 1L)
    expect_equal(empty_rh$facts$table$DATA[[1L]][[1L]], 0.4)

    # Passing explicit rh_ids scales the requested room-RH schedule to percent.
    with_rh <- schedule__convert(
        dest,
        ep,
        required_ids = c(10L, 12L),
        rh_ids = c(10L, 12L),
        include_rh = FALSE
    )
    expect_equal(nrow(with_rh$facts$table), 2L)
    expect_equal(with_rh$facts$table$TYPE, c(4L, 4L))
    expect_equal(with_rh$facts$table$DATA[[1L]][[1L]], 40)
    expect_equal(with_rh$facts$table$DATA[[2L]][[1L]], 60)
})

test_that("schedule conversion directory and lookup errors inherit destep_error", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_schedule_db(list(rep(1, 8760L)))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    err_missing <- tryCatch(
        schedule__convert(dest, ep, required_ids = 999L),
        destep_error = identity
    )
    expect_s3_class(err_missing, "destep_unresolved_schedule")
    expect_s3_class(err_missing, "destep_error")

    parent_dir <- withr::local_tempdir()
    delim_dir <- file.path(parent_dir, "bad,dir")
    err_delim <- tryCatch(
        schedule__convert(dest, ep, format = "file", directory = delim_dir),
        destep_error = identity
    )
    expect_s3_class(err_delim, "destep_invalid_schedule_directory")
    expect_s3_class(err_delim, "destep_error")
    expect_match(conditionMessage(err_delim), "IDF delimiters")
    expect_false(dir.exists(delim_dir))

    # Relative path inside a working directory containing IDF delimiters also
    # fails before creating the subdirectory on disk.
    comma_parent <- file.path(parent_dir, "parent;semi")
    dir.create(comma_parent)
    err_rel <- withr::with_dir(comma_parent, {
        tryCatch(
            schedule__convert(dest, ep, format = "file", directory = "nested"),
            destep_error = identity
        )
    })
    expect_s3_class(err_rel, "destep_invalid_schedule_directory")
    expect_s3_class(err_rel, "destep_error")
    expect_false(dir.exists(file.path(comma_parent, "nested")))

    blocker_file <- file.path(parent_dir, "not_a_dir")
    writeLines("x", blocker_file)
    err_create <- tryCatch(
        suppressWarnings(schedule__convert(
            dest,
            ep,
            format = "file",
            directory = file.path(blocker_file, "nested")
        )),
        destep_error = identity
    )
    expect_s3_class(err_create, "destep_invalid_schedule_directory")
    expect_s3_class(err_create, "destep_error")
})
