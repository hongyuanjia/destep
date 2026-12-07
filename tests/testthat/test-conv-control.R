# Create shared active pairs plus inactive and unused room types. ROOM_GROUP
# deliberately disagrees with ROOM_TYPE_DATA so the source owner is tested.
temperature_test__db <- function(heating, cooling) {
    dest <- destep_test_schedule_db(list(heating, cooling))
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1:4,
            NAME = paste("Room", 1:4),
            TYPE = c(1L, 1L, 2L, 3L),
            OF_ROOM_GROUP = 1:4
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 1:4,
            IS_AC_ROOM = c(1L, 1L, 0L, 1L),
            SET_T_MIN_SCHEDULE = 2L,
            SET_T_MAX_SCHEDULE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1:4,
            AC_SCHEDULE_ID = c(1L, 1L, 0L, 1L),
            SET_T_MIN_SCHEDULE = 1L,
            SET_T_MAX_SCHEDULE = 2L
        )
    )
    dest
}

test_that("temperature conflicts warn once per effective pair and preserve values", {
    heating <- replace(rep(18, 8760), 7667L, 21)
    cooling <- replace(rep(26, 8760), 7667L, 18)
    dest <- temperature_test__db(heating, cooling)
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    before <- DBI::dbReadTable(dest, "SCHEDULE_YEAR")
    warnings <- list()
    out <- withCallingHandlers(
        schedule__convert(dest, eplusr::empty_idf(23.1)),
        destep_thermostat_conflict = function(w) {
            warnings[[length(warnings) + 1L]] <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_length(warnings, 1L)
    expect_match(conditionMessage(warnings[[1L]]), "11-16 10:00-11:00")
    conflicts <- out$audit$temperature_conflicts
    expect_identical(conflicts, warnings[[1L]]$conflicts)
    expect_equal(nrow(conflicts), 1L)
    expect_equal(conflicts$ROOM_IDS, list(1:2))
    expect_equal(conflicts$FIRST_HOUR_INDEX, 7666L)
    expect_equal(conflicts$HOURS, 1L)
    expect_equal(conflicts$HEATING_C, 21)
    expect_equal(conflicts$COOLING_C, 18)
    expect_identical(out$facts$table$DATA, list(heating, cooling))
    expect_identical(DBI::dbReadTable(dest, "SCHEDULE_YEAR"), before)
})

test_that("temperature diagnostics accept equal bounds and handle full-year conflicts", {
    dest <- temperature_test__db(rep(20, 8760), rep(20, 8760))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    data <- data.table::data.table(
        SCHEDULE_ID = 1:2,
        DATA = list(rep(20, 8760), rep(20, 8760))
    )
    expect_equal(nrow(control__temperature_conflicts(dest, data)), 0L)
    expect_equal(nrow(control__temperature_conflicts(dest)), 0L)
    data.table::set(data, 1L, "DATA", list(list(rep(21, 8760))))
    conflicts <- control__temperature_conflicts(dest, data)
    expect_equal(conflicts$HOURS, 8760L)
    expect_equal(conflicts$FIRST_HOUR_INDEX, 0L)
    # Unresolved IDs are not converted into zeros by the supplementary check.
    expect_equal(nrow(control__temperature_conflicts(dest, data[1L])), 0L)
    expect_equal(nrow(control__temperature_conflicts(dest, data[0L])), 0L)
    DBI::dbExecute(dest, "DELETE FROM ROOM")
    expect_equal(nrow(control__temperature_conflicts(dest, data)), 0L)
})

test_that("unused and disabled pairs do not emit temperature conflict warnings", {
    dest <- temperature_test__db(rep(21, 8760), rep(18, 8760))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(dest, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0")
    expect_warning(
        out <- schedule__convert(dest, eplusr::empty_idf(23.1)),
        NA
    )
    expect_equal(nrow(out$audit$temperature_conflicts), 0L)
})

test_that("control__room_table resolves schedules via cached index and ignores NA keys", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = c(2L, 1L),
            NAME = c("Room B", "Room A"),
            VOLUME = c(50.1234, 80.5),
            TYPE = c(NA_integer_, 1L),
            OF_ROOM_GROUP = c(NA_integer_, 10L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = c(NA_integer_, 10L),
            NAME = c("NullGroup", "Group 10"),
            OF_AC_SYS = c(99L, 0L),
            IS_AC_ROOM = c(1L, 1L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = c(NA_integer_, 1L),
            NAME = c("NullType", "Office"),
            AC_SCHEDULE_ID = c(100L, 1L),
            SET_T_MIN_SCHEDULE = c(100L, 2L),
            SET_T_MAX_SCHEDULE = c(100L, 3L),
            SET_RH_MIN_SCHEDULE = c(100L, 4L),
            SET_RH_MAX_SCHEDULE = c(100L, 5L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(NA_integer_, 1:5),
            NAME = c("NullSched", "AC", "Heat", "Cool", "RHMin", "RHMax"),
            TYPE = 4L
        )
    )

    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    # Pre-warm schedule_store__index, then mutate SCHEDULE_YEAR on disk;
    # control__room_table() must resolve all 5 names from the cached index
    # without SQL LEFT JOIN SCHEDULE_YEAR.
    invisible(schedule_store__index(dest))
    DBI::dbExecute(dest, "UPDATE SCHEDULE_YEAR SET NAME = 'Mutated'")

    ctrl <- control__room_table(dest)
    expect_identical(ctrl$ROOM_ID, c(1L, 2L))
    expect_identical(ctrl$AC_SCHEDULE_NAME, c("AC", NA_character_))
    expect_identical(ctrl$HEATING_SCHEDULE_NAME, c("Heat", NA_character_))
    expect_identical(ctrl$COOLING_SCHEDULE_NAME, c("Cool", NA_character_))
    expect_identical(ctrl$HUMIDIFYING_SCHEDULE_NAME, c("RHMin", NA_character_))
    expect_identical(
        ctrl$DEHUMIDIFYING_SCHEDULE_NAME,
        c("RHMax", NA_character_)
    )
    # SQL LEFT JOIN semantics: NA keys in ROOM must never match NA keys in
    # ROOM_GROUP or ROOM_TYPE_DATA.
    expect_true(is.na(ctrl$ROOM_GROUP_ID[[2L]]))
    expect_true(is.na(ctrl$ROOM_TYPE_DATA_ID[[2L]]))
    expect_true(is.na(ctrl$IS_AC_ROOM[[2L]]))
})
