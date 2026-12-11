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
    expect_equal(conflicts$ACTIVE_HOURS, 1L)
    expect_equal(conflicts$HEATING_C, 21)
    expect_equal(conflicts$COOLING_C, 18)
    expect_match(conflicts$REPAIRED_SCHEDULE_NAME, "\\(clamped to C2\\)$")
    expect_identical(out$facts$table$DATA, list(heating, cooling))
    expect_identical(DBI::dbReadTable(dest, "SCHEDULE_YEAR"), before)
})

test_that("control__thermostat_repair_plan clamps all inverted hours and avoids name collisions", {
    heating <- replace(rep(18, 8760), c(10L, 7667L), c(28, 21))
    cooling <- replace(rep(26, 8760), 7667L, 18)
    dest <- temperature_test__db(heating, cooling)
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    plan <- control__thermostat_repair_plan(dest)
    expect_equal(nrow(plan$pairs), 1L)
    expect_equal(nrow(plan$derived), 1L)
    expect_equal(plan$derived$DATA[[1L]], pmin(heating, cooling))
    expect_lt(plan$derived$SCHEDULE_ID[[1L]], 0L)
    expect_identical(
        plan$pairs$REPAIRED_SCHEDULE_NAME[[1L]],
        plan$derived$NAME[[1L]]
    )

    # Collision avoidance and 100-character EnergyPlus IDD name cap.
    long_base <- paste(rep("A", 95L), collapse = "")
    first <- control__repaired_heating_name(long_base, 2L)
    expect_lte(nchar(first, type = "bytes"), 100L)
    second <- control__repaired_heating_name(
        long_base,
        2L,
        existing_names = first
    )
    expect_lte(nchar(second, type = "bytes"), 100L)
    expect_false(identical(tolower(first), tolower(second)))
    expect_match(second, "#2$")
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

test_that("control__room_table resolves AC_T_* exclusively from ROOM_TYPE_DATA and asserts resolution", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = c(1L, 2L),
            NAME = c("Z1", "Z2"),
            VOLUME = c(100, 100),
            TYPE = c(1L, 2L),
            OF_ROOM_GROUP = c(10L, 10L)
        )
    )
    # Deliberately place bogus AC_T_* columns on ROOM_GROUP to confirm they
    # are never read instead of ROOM_TYPE_DATA.
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 10L,
            NAME = "G10",
            OF_AC_SYS = 0L,
            IS_AC_ROOM = 1L,
            AC_T_MIN_SCHEDULE = 99L,
            AC_T_MAX_SCHEDULE = 99L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = c(1L, 2L),
            NAME = c("Type1", "Type2"),
            AC_SCHEDULE_ID = c(1L, 1L),
            SET_T_MIN_SCHEDULE = c(2L, 2L),
            SET_T_MAX_SCHEDULE = c(3L, 3L),
            AC_T_MIN_SCHEDULE = c(4L, 999L),
            AC_T_MAX_SCHEDULE = c(5L, 5L),
            SET_RH_MIN_SCHEDULE = c(0L, 0L),
            SET_RH_MAX_SCHEDULE = c(0L, 0L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 1:5,
            NAME = c("AC", "SetMin", "SetMax", "TolMin", "TolMax"),
            TYPE = 4L
        )
    )

    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    ctrl <- control__room_table(dest)
    expect_identical(ctrl$AC_T_MIN_SCHEDULE_NAME, c("TolMin", NA_character_))
    expect_identical(ctrl$AC_T_MAX_SCHEDULE_NAME, c("TolMax", "TolMax"))

    expect_silent(control__assert_tolerance_schedules(ctrl[1L]))
    expect_error(
        control__assert_tolerance_schedules(ctrl),
        class = "destep_unresolved_schedule"
    )
})

test_that("control__evaluate_thermostat_tolerance classifies active, missing, redundant, and inverted rooms", {
    rooms <- data.table::data.table(
        ROOM_ID = 1:5,
        ROOM_NAME = c("Active", "Missing", "SameID", "ZeroAC", "Inverted"),
        AC_SCHEDULE_ID = c(1L, 1L, 1L, 2L, 1L),
        SET_T_MIN_SCHEDULE = rep(10L, 5L),
        SET_T_MAX_SCHEDULE = rep(11L, 5L),
        AC_T_MIN_SCHEDULE = c(12L, 0L, 10L, 12L, 14L),
        AC_T_MAX_SCHEDULE = c(13L, 13L, 11L, 13L, 15L)
    )
    values <- list(
        "1" = rep(1, 8760L),
        "2" = rep(0, 8760L),
        "10" = rep(18, 8760L),
        "11" = rep(26, 8760L),
        "12" = rep(15, 8760L),
        "13" = rep(29, 8760L),
        "14" = rep(22, 8760L),
        "15" = rep(24, 8760L)
    )

    eval <- control__evaluate_thermostat_tolerance(NULL, rooms, values = values)
    expect_identical(
        eval$TOLERANCE_STATUS,
        c(
            "active",
            "skipped_missing",
            "skipped_redundant",
            "skipped_redundant",
            "skipped_inverted"
        )
    )

    # Mixed bounds (widening on some AC>0 hours and tighter on others, e.g. CoB):
    # classified active rather than inverted because tolerance widens at least one bound.
    mixed_rooms <- rooms[1L]
    mixed_vals <- values
    mixed_vals[["12"]] <- c(rep(20, 4380L), rep(15, 4380L))
    mixed_vals[["13"]] <- rep(26, 8760L)
    mixed_eval <- control__evaluate_thermostat_tolerance(
        NULL,
        mixed_rooms,
        values = mixed_vals
    )
    expect_identical(mixed_eval$TOLERANCE_STATUS, "active")
})
