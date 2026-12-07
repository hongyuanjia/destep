# Build a compact thermostat fixture whose conflicting ROOM_GROUP values prove
# the Calload setpoints are selected through ROOM.TYPE and ROOM_TYPE_DATA.
destep_test_thermostat_db <- function() {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = c(1L, 2L, 3L),
            NAME = c("Room 1", "Room 2", "Room 3"),
            OF_ROOM_GROUP = c(10L, 20L, 30L),
            TYPE = c(1L, 2L, 3L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = c(10L, 20L, 30L),
            NAME = c("Group 1", "Group 2", "Group 3"),
            IS_AC_ROOM = c(1L, 0L, 1L),
            OF_AC_SYS = c(0L, 0L, 0L),
            AC_SCHEDULE_ID = c(900L, 900L, 901L),
            SET_T_MIN_SCHEDULE = c(910L, 910L, 911L),
            SET_T_MAX_SCHEDULE = c(920L, 920L, 921L),
            SET_RH_MIN_SCHEDULE = c(930L, 930L, 931L),
            SET_RH_MAX_SCHEDULE = c(940L, 940L, 941L),
            AC_T_MIN_SCHEDULE = c(950L, 950L, 951L),
            AC_T_MAX_SCHEDULE = c(960L, 960L, 961L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = c(1L, 2L, 3L),
            NAME = c("Office", "Store", "Meeting"),
            AC_SCHEDULE_ID = c(500L, 500L, 501L),
            SET_T_MIN_SCHEDULE = c(100L, 100L, 101L),
            SET_T_MAX_SCHEDULE = c(200L, 200L, 201L),
            SET_RH_MIN_SCHEDULE = c(300L, 300L, 301L),
            SET_RH_MAX_SCHEDULE = c(400L, 400L, 401L),
            AC_T_MIN_SCHEDULE = c(600L, 600L, 601L),
            AC_T_MAX_SCHEDULE = c(700L, 700L, 701L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(100L, 101L, 200L, 201L, 500L, 501L),
            NAME = c(
                "Heating 18C",
                "Heating 20C",
                "Cooling 26C",
                "Cooling 24C",
                "AC On A",
                "AC On B"
            )
        )
    )

    dest
}

test_that("can convert ROOM_TYPE_DATA setpoints with shared dual setpoints", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_thermostat_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    thermostat <- thermostat__convert(dest, ep)
    tab <- thermostat$facts$table
    value <- thermostat$objects$value

    expect_equal(
        sum(thermostat$objects$object$class_name == "Schedule:Constant"),
        1L
    )
    expect_equal(
        sum(
            thermostat$objects$object$class_name ==
                "ThermostatSetpoint:DualSetpoint"
        ),
        2L
    )
    expect_equal(
        sum(thermostat$objects$object$class_name == "ZoneControl:Thermostat"),
        2L
    )

    expect_equal(tab$CAN_CONVERT, c(TRUE, FALSE, TRUE))
    expect_equal(
        tab$ENERGYPLUS_SETPOINT_NAME,
        c(
            "DeST Dual Setpoint H100 C200",
            "DeST Dual Setpoint H100 C200",
            "DeST Dual Setpoint H101 C201"
        )
    )
    expect_equal(sum(tab$IS_AC_ROOM == 0L), 1L)
    expect_equal(tab$SET_T_MIN_SCHEDULE, c(100L, 100L, 101L))
    expect_equal(tab$ROOM_GROUP_SET_T_MIN_SCHEDULE, c(910L, 910L, 911L))

    expect_equal(
        value$value_num[
            value$class_name == "Schedule:Constant" &
                value$field_name == "Hourly Value"
        ],
        4
    )
    expect_setequal(
        value$value_chr[
            value$class_name == "ThermostatSetpoint:DualSetpoint" &
                value$field_name == "Heating Setpoint Temperature Schedule Name"
        ],
        c("Heating 18C", "Heating 20C")
    )
    expect_setequal(
        value$value_chr[
            value$class_name == "ThermostatSetpoint:DualSetpoint" &
                value$field_name == "Cooling Setpoint Temperature Schedule Name"
        ],
        c("Cooling 26C", "Cooling 24C")
    )
    expect_true(all(
        value$value_chr[
            value$class_name == "ZoneControl:Thermostat" &
                value$field_name == "Control Type Schedule Name"
        ] ==
            "DeST Dual Setpoint Control Type"
    ))
    records <- thermostat$facts$thermostat_records
    expect_s3_class(records, "data.table")
    expect_named(
        records,
        c(
            "zone_name",
            "control_name",
            "control_type_schedule",
            "setpoint_name",
            "heating_schedule",
            "cooling_schedule"
        )
    )
    expect_identical(records$zone_name, c("Room 1", "Room 3"))
    expect_identical(records$heating_schedule, c("Heating 18C", "Heating 20C"))
    expect_identical(records$cooling_schedule, c("Cooling 26C", "Cooling 24C"))
    expect_identical(
        thermostat$facts$schedule_ids,
        c(100L, 101L, 200L, 201L)
    )
})

test_that("stops when ROOM_TYPE_DATA setpoint schedules cannot be resolved", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room 1",
            OF_ROOM_GROUP = 10L,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 10L,
            NAME = "Group 1",
            OF_AC_SYS = 0L,
            IS_AC_ROOM = 1L,
            AC_SCHEDULE_ID = 900L,
            SET_T_MIN_SCHEDULE = 910L,
            SET_T_MAX_SCHEDULE = 920L,
            SET_RH_MIN_SCHEDULE = 930L,
            SET_RH_MAX_SCHEDULE = 940L,
            AC_T_MIN_SCHEDULE = 950L,
            AC_T_MAX_SCHEDULE = 960L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            NAME = "Office",
            AC_SCHEDULE_ID = 500L,
            SET_T_MIN_SCHEDULE = 999L,
            SET_T_MAX_SCHEDULE = 200L,
            SET_RH_MIN_SCHEDULE = 0L,
            SET_RH_MAX_SCHEDULE = 0L,
            AC_T_MIN_SCHEDULE = 0L,
            AC_T_MAX_SCHEDULE = 0L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 200L,
            NAME = "Cooling 26C"
        )
    )

    expect_error(
        thermostat__convert(dest, ep),
        "Cannot resolve ROOM_TYPE_DATA thermostat schedule"
    )
})

test_that("skips rooms without complete ROOM_TYPE_DATA setpoints", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_thermostat_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "
        UPDATE ROOM_TYPE_DATA
        SET SET_T_MIN_SCHEDULE = 0
        WHERE ID = 2
    "
    )

    seen_skip <- NULL
    thermostat <- withCallingHandlers(
        thermostat__convert(dest, ep),
        destep_warning = function(w) {
            seen_skip <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(seen_skip, "destep_skipped_source_rows")
    expect_s3_class(seen_skip, "destep_warning")
    expect_match(conditionMessage(seen_skip), "Skipped 1 ROOM row")

    tab <- thermostat$facts$table
    expect_equal(sum(tab$CAN_CONVERT), 2L)
    expect_equal(
        sum(thermostat$objects$object$class_name == "ZoneControl:Thermostat"),
        2L
    )
})

test_that("can convert ROOM_TYPE_DATA thermostat setpoints from a real DeST model", {
    skip_on_cran()

    ep <- eplusr::empty_idf(23.1)
    src <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    path_tmp <- tempfile(fileext = ".sql")
    dest <- DBI::dbConnect(RSQLite::SQLite(), path_tmp)
    on.exit(
        {
            DBI::dbDisconnect(dest)
            unlink(path_tmp)
        },
        add = TRUE
    )
    RSQLite::sqliteCopyDatabase(src, dest)
    conv__update_names(dest)

    thermostat <- thermostat__convert(dest, ep)
    tab <- thermostat$facts$table

    expect_equal(sum(tab$CAN_CONVERT), 27L)
    expect_equal(sum(!tab$CAN_CONVERT & tab$IS_AC_ROOM == 0L), 9L)
    expect_equal(
        unique(tab$ENERGYPLUS_SETPOINT_NAME[tab$CAN_CONVERT]),
        "DeST Dual Setpoint H4630 C4628"
    )
    expect_equal(
        sum(
            thermostat$objects$object$class_name ==
                "ThermostatSetpoint:DualSetpoint"
        ),
        1L
    )
    expect_equal(
        sum(thermostat$objects$object$class_name == "ZoneControl:Thermostat"),
        27L
    )
    expect_identical(thermostat$facts$schedule_ids, c(4628L, 4630L))
})

test_that("to_idf() includes resolvable thermostat references", {
    skip_on_cran()

    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    idf <- to_idf(src, 23.1)
    control <- idf$to_table(class = "ZoneControl:Thermostat", all = TRUE)
    setpoint <- idf$to_table(
        class = "ThermostatSetpoint:DualSetpoint",
        all = TRUE
    )
    constant <- idf$to_table(class = "Schedule:Constant", all = TRUE)
    year <- idf$to_table(class = "Schedule:Compact", all = TRUE)

    control_names <- control$value[control$field == "Name"]
    setpoint_names <- setpoint$value[setpoint$field == "Name"]
    constant_names <- constant$value[constant$field == "Name"]
    year_names <- year$value[year$field == "Name"]

    expect_equal(length(control_names), 27L)
    expect_equal(length(setpoint_names), 1L)
    expect_true("DeST Dual Setpoint Control Type" %in% constant_names)
    expect_true(all(
        control$value[control$field == "Control Type Schedule Name"] %in%
            constant_names
    ))
    expect_true(all(
        control$value[control$field == "Control 1 Name"] %in%
            setpoint_names
    ))
    expect_true(all(
        setpoint$value[
            setpoint$field %in%
                c(
                    "Heating Setpoint Temperature Schedule Name",
                    "Cooling Setpoint Temperature Schedule Name"
                )
        ] %in%
            year_names
    ))
    expect_true(idf$is_valid())
})
