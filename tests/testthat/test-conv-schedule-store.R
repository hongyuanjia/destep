test_that("schedule_store__index caches metadata and handles optional TYPE column", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    empty <- schedule_store__index(dest)
    expect_equal(nrow(empty), 0L)
    expect_identical(names(empty), c("SCHEDULE_ID", "NAME", "TYPE"))

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(2L, 1L),
            NAME = c("Second", "First")
        )
    )
    no_type <- schedule_store__index(dest)
    expect_identical(no_type$SCHEDULE_ID, c(1L, 2L))
    expect_identical(no_type$NAME, c("First", "Second"))
    expect_true(all(is.na(no_type$TYPE)))

    DBI::dbExecute(dest, "ALTER TABLE SCHEDULE_YEAR ADD COLUMN TYPE INTEGER")
    DBI::dbExecute(dest, "UPDATE SCHEDULE_YEAR SET TYPE = 4")
    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    cached <- schedule_store__index(dest)
    expect_identical(cached$TYPE, c(4L, 4L))
    DBI::dbExecute(
        dest,
        "UPDATE SCHEDULE_YEAR SET NAME = 'Changed' WHERE SCHEDULE_ID = 1"
    )
    cached_again <- schedule_store__index(dest)
    expect_identical(cached_again$NAME, c("First", "Second"))
    expect_identical(
        data.table::address(cached),
        data.table::address(cached_again)
    )
})

test_that("schedule_store__clean_ids normalizes positive unique integer schedule IDs", {
    expect_identical(schedule_store__clean_ids(), integer())
    expect_identical(schedule_store__clean_ids(NULL, integer()), integer())
    expect_identical(
        schedule_store__clean_ids(c(NA_integer_, 0L, -3L)),
        integer()
    )
    expect_identical(
        schedule_store__clean_ids(
            c(20, 10, NA, 0, -1),
            list(10L, 5L, NULL)
        ),
        c(5L, 10L, 20L)
    )
})

test_that("schedule_store__required_ids supports demand-driven and fallback modes", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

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
            AC_SCHEDULE_ID = c(10L, 99L),
            O_SCHEDULE = c(20L, 88L),
            SET_RH_MIN_SCHEDULE = c(30L, 77L),
            SET_RH_MAX_SCHEDULE = c(31L, 78L)
        )
    )

    # Fallback mode (required_ids = NULL) scans consumed tables plus extra_ids
    # and effective room RH schedules (including unused ROOM_TYPE_DATA templates).
    expect_identical(
        schedule_store__required_ids(dest, extra_ids = 40L),
        c(10L, 20L, 30L, 31L, 40L, 88L, 99L)
    )

    # Demand-driven mode compiles only explicitly requested IDs (and extra_ids).
    expect_identical(
        schedule_store__required_ids(dest, required_ids = integer()),
        integer()
    )
    expect_identical(
        schedule_store__required_ids(
            dest,
            required_ids = c(20L, 10L, 0L, NA_integer_, -2L, 10L),
            extra_ids = 40L
        ),
        c(10L, 20L, 40L)
    )
    expect_identical(
        schedule_store__required_ids(
            dest,
            required_ids = 20L,
            include_rh = TRUE
        ),
        c(20L, 30L, 31L)
    )
})
