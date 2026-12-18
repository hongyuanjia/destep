# Build a compact room-function control fixture that keeps conflicting
# ROOM_GROUP values so tests prove Calload controls come from ROOM_TYPE_DATA.
destep_test_ideal_loads_db <- function() {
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
            OF_AC_SYS = c(0L, 0L, 0L),
            IS_AC_ROOM = c(1L, 0L, 1L),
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
            AC_SCHEDULE_ID = c(100L, 100L, 101L),
            SET_T_MIN_SCHEDULE = c(300L, 300L, 301L),
            SET_T_MAX_SCHEDULE = c(400L, 400L, 401L),
            SET_RH_MIN_SCHEDULE = c(200L, 200L, 201L),
            SET_RH_MAX_SCHEDULE = c(210L, 210L, 211L),
            AC_T_MIN_SCHEDULE = c(500L, 500L, 501L),
            AC_T_MAX_SCHEDULE = c(600L, 600L, 601L),
            O_MIN_REQUIRE_FRESH_AIR = c(25, 10, 15)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(100L, 101L, 200L, 201L, 210L, 211L),
            NAME = c(
                "AC Weekday",
                "AC Weekend",
                "RH Minimum 35",
                "RH Minimum 40",
                "RH Maximum 60",
                "RH Maximum 65"
            )
        )
    )

    dest
}

test_that("can convert ROOM_TYPE_DATA ideal loads for air-conditioned rooms", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    expect_warning(
        ideal <- ideal_loads__convert(dest, ep),
        NA
    )
    tab <- ideal$facts$table
    value <- ideal$objects$value

    expect_equal(
        sum(
            ideal$objects$object$class_name == "ZoneHVAC:IdealLoadsAirSystem"
        ),
        2L
    )
    expect_equal(
        sum(ideal$objects$object$class_name == "ZoneControl:Humidistat"),
        2L
    )
    expect_equal(
        sum(ideal$objects$object$class_name == "ZoneHVAC:EquipmentList"),
        2L
    )
    expect_equal(
        sum(
            ideal$objects$object$class_name == "ZoneHVAC:EquipmentConnections"
        ),
        2L
    )
    expect_equal(tab$CAN_CONVERT, c(TRUE, FALSE, TRUE))
    expect_equal(tab$SKIP_REASON[[2L]], "ROOM_GROUP.IS_AC_ROOM is zero")
    expect_equal(tab$HUMIDITY_CONTROL, c(TRUE, FALSE, TRUE))
    expect_equal(tab$AC_SCHEDULE_ID, c(100L, 100L, 101L))
    expect_equal(tab$ROOM_GROUP_AC_SCHEDULE_ID, c(900L, 900L, 901L))
    expect_equal(tab$SET_RH_MIN_SCHEDULE, c(200L, 200L, 201L))
    expect_equal(tab$ROOM_GROUP_SET_RH_MIN_SCHEDULE, c(930L, 930L, 931L))

    expect_setequal(
        value$value_chr[
            value$class_name == "ZoneControl:Humidistat" &
                value$field_name ==
                    "Humidifying Relative Humidity Setpoint Schedule Name"
        ],
        c("RH Minimum 35", "RH Minimum 40")
    )
    expect_setequal(
        value$value_chr[
            value$class_name == "ZoneControl:Humidistat" &
                value$field_name ==
                    "Dehumidifying Relative Humidity Setpoint Schedule Name"
        ],
        c("RH Maximum 60", "RH Maximum 65")
    )

    expect_setequal(
        value$value_chr[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Availability Schedule Name"
        ],
        c("AC Weekday", "AC Weekend")
    )
    expect_equal(
        value$value_num[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Maximum Heating Supply Air Temperature"
        ],
        c(50, 50)
    )
    expect_equal(
        value$value_num[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Minimum Cooling Supply Air Temperature"
        ],
        c(13, 13)
    )
    expect_equal(
        tab$MINIMUM_COOLING_SUPPLY_AIR_TEMPERATURE,
        c(13, 13, 13)
    )
    expect_equal(
        value$value_num[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Maximum Heating Supply Air Humidity Ratio"
        ],
        c(0.0156, 0.0156)
    )
    expect_equal(
        value$value_num[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Minimum Cooling Supply Air Humidity Ratio"
        ],
        c(0.001, 0.001)
    )
    expect_true(all(
        value$value_chr[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Dehumidification Control Type"
        ] ==
            "Humidistat"
    ))
    expect_true(all(
        value$value_chr[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Humidification Control Type"
        ] ==
            "Humidistat"
    ))
    expect_true(all(
        value$value_chr[
            value$class_name == "ZoneHVAC:EquipmentList" &
                value$field_name == "Zone Equipment 1 Object Type"
        ] ==
            "ZoneHVAC:IdealLoadsAirSystem"
    ))
    records <- ideal$facts$ideal_loads_records
    expect_s3_class(records, "data.table")
    expect_named(
        records,
        c("zone_name", "object_name", "availability_schedule")
    )
    expect_identical(records$zone_name, c("Room 1", "Room 3"))
    expect_identical(
        records$object_name,
        c("Room 1 Ideal Loads", "Room 3 Ideal Loads")
    )
    expect_identical(
        records$availability_schedule,
        c("AC Weekday", "AC Weekend")
    )
    expect_identical(
        ideal$facts$schedule_ids,
        c(100L, 101L, 200L, 201L, 210L, 211L)
    )
})


test_that("warns when a linked physical HVAC system is not yet converted", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "
        UPDATE ROOM_GROUP
        SET OF_AC_SYS = 4897
        WHERE ROOM_GROUP_ID = 10
    "
    )
    DBI::dbWriteTable(
        dest,
        "AC_SYS",
        data.table::data.table(
            AC_SYS_ID = 4897L,
            NAME = "2-1",
            AC_SYS_TYPE = 0L,
            FRESH_AIR_TYPE = 5L,
            MIN_FRESH_AIR_RATIO = 0.1,
            MAX_FRESH_AIR_RATIO = 1.0,
            MIN_FRESH_AIR_VOLUME = 339.804,
            MAX_FRESH_AIR_VOLUME = 1019.412
        )
    )

    expect_warning(
        ideal_loads__convert(dest, ep),
        paste0(
            "4897 [(]NAME=2-1, AC_SYS_TYPE=0, FRESH_AIR_TYPE=5, ",
            "MIN_FRESH_AIR_RATIO=0.1, MAX_FRESH_AIR_RATIO=1, ",
            "MIN_FRESH_AIR_VOLUME=339.804, ",
            "MAX_FRESH_AIR_VOLUME=1019.412[)]"
        ),
        class = "destep_unconverted_hvac_system"
    )
})

test_that("ideal loads follow target equipment-list fields", {
    skip_if_not("9.0.1" %in% eplusr::avail_eplus())

    ep <- eplusr::empty_idf("9.0.1")
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    ideal <- ideal_loads__convert(dest, ep)
    value <- ideal$objects$value

    expect_false(any(
        value$class_name == "Schedule:Constant" &
            value$value_chr == "DeST Ideal Loads Sequential Fraction",
        na.rm = TRUE
    ))
    expect_false(any(
        grepl(
            "Sequential .* Fraction Schedule Name",
            value$field_name
        ),
        na.rm = TRUE
    ))
    expect_equal(
        sum(ideal$objects$object$class_name == "ZoneHVAC:EquipmentList"),
        2L
    )
})

test_that("ideal loads resolve renamed ZoneControl:Humidistat fields on 26.2", {
    ep <- eplusr::empty_idf("26.2.0")
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    ideal <- ideal_loads__convert(dest, ep)
    value <- ideal$objects$value

    expect_equal(
        sum(ideal$objects$object$class_name == "ZoneControl:Humidistat"),
        2L
    )
    expect_setequal(
        value$value_chr[
            value$class_name == "ZoneControl:Humidistat" &
                value$field_name == "Humidifying Setpoint Schedule Name"
        ],
        c("RH Minimum 35", "RH Minimum 40")
    )
    expect_setequal(
        value$value_chr[
            value$class_name == "ZoneControl:Humidistat" &
                value$field_name == "Dehumidifying Setpoint Schedule Name"
        ],
        c("RH Maximum 60", "RH Maximum 65")
    )
})

test_that("ideal loads disable synthetic latent control without humidity setpoints", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "
        UPDATE ROOM_TYPE_DATA
        SET SET_RH_MIN_SCHEDULE = 0, SET_RH_MAX_SCHEDULE = 0
    "
    )

    ideal <- ideal_loads__convert(dest, ep)
    value <- ideal$objects$value

    expect_false(any(
        ideal$objects$object$class_name == "ZoneControl:Humidistat"
    ))
    expect_true(all(
        value$value_chr[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Dehumidification Control Type"
        ] ==
            "None"
    ))
    expect_true(all(
        value$value_chr[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name == "Humidification Control Type"
        ] ==
            "None"
    ))
    expect_identical(ideal$facts$schedule_ids, c(100L, 101L))
})

test_that("ideal loads reference ROOM_TYPE_DATA outdoor-air requirements", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    ideal <- ideal_loads__convert(dest, ep)
    value <- ideal$objects$value

    expect_equal(
        value$value_chr[
            value$class_name == "ZoneHVAC:IdealLoadsAirSystem" &
                value$field_name ==
                    "Design Specification Outdoor Air Object Name"
        ],
        c("Room 1 Outdoor Air", "Room 3 Outdoor Air")
    )
})

test_that("stops when ROOM_TYPE_DATA AC schedules cannot be resolved", {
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
            AC_SCHEDULE_ID = 999L,
            SET_T_MIN_SCHEDULE = 0L,
            SET_T_MAX_SCHEDULE = 0L,
            SET_RH_MIN_SCHEDULE = 0L,
            SET_RH_MAX_SCHEDULE = 0L,
            AC_T_MIN_SCHEDULE = 0L,
            AC_T_MAX_SCHEDULE = 0L,
            O_MIN_REQUIRE_FRESH_AIR = 0
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = integer(),
            NAME = character()
        )
    )

    expect_error(
        ideal_loads__convert(dest, ep),
        "Cannot resolve ROOM_TYPE_DATA ideal-loads schedule"
    )
})

test_that("stops on incomplete or dangling ROOM_TYPE_DATA humidity schedules", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "
        UPDATE ROOM_TYPE_DATA
        SET SET_RH_MAX_SCHEDULE = 0
        WHERE ID = 1
    "
    )
    expect_error(
        ideal_loads__convert(dest, ep),
        "Cannot resolve complete ROOM_TYPE_DATA humidity schedule pair"
    )

    DBI::dbExecute(
        dest,
        "
        UPDATE ROOM_TYPE_DATA
        SET SET_RH_MAX_SCHEDULE = 999
        WHERE ID = 1
    "
    )
    expect_error(
        ideal_loads__convert(dest, ep),
        "Cannot resolve complete ROOM_TYPE_DATA humidity schedule pair"
    )
})

test_that("skips air-conditioned rooms without availability schedules", {
    ep <- eplusr::empty_idf(23.1)
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "
        UPDATE ROOM_TYPE_DATA
        SET AC_SCHEDULE_ID = 0
        WHERE ID = 3
    "
    )

    seen_skip <- NULL
    ideal <- withCallingHandlers(
        ideal_loads__convert(dest, ep),
        destep_warning = function(w) {
            seen_skip <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(seen_skip, "destep_skipped_source_rows")
    expect_s3_class(seen_skip, "destep_warning")
    expect_match(conditionMessage(seen_skip), "Skipped 1 ROOM row")

    tab <- ideal$facts$table
    expect_equal(sum(tab$CAN_CONVERT), 1L)
    expect_equal(
        sum(
            ideal$objects$object$class_name == "ZoneHVAC:IdealLoadsAirSystem"
        ),
        1L
    )
})

test_that("can convert ROOM_TYPE_DATA ideal loads from a real DeST model", {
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

    expect_warning(
        ideal <- ideal_loads__convert(dest, ep),
        NA
    )
    tab <- ideal$facts$table

    expect_equal(sum(tab$CAN_CONVERT), 27L)
    expect_equal(sum(!tab$CAN_CONVERT & tab$IS_AC_ROOM == 0L), 9L)
    expect_setequal(
        unique(tab$AC_SCHEDULE_NAME[tab$CAN_CONVERT]),
        c("商业办公空调-集中采暖", "会议室空调")
    )
    expect_equal(
        sum(
            ideal$objects$object$class_name == "ZoneHVAC:IdealLoadsAirSystem"
        ),
        27L
    )
    expect_equal(
        sum(ideal$objects$object$class_name == "ZoneControl:Humidistat"),
        27L
    )
    expect_equal(
        sum(ideal$objects$object$class_name == "ZoneHVAC:EquipmentList"),
        27L
    )
    expect_equal(
        sum(
            ideal$objects$object$class_name == "ZoneHVAC:EquipmentConnections"
        ),
        27L
    )
    expect_identical(
        ideal$facts$schedule_ids,
        c(1771L, 1772L, 4637L, 4646L)
    )
})

test_that("to_idf() includes resolvable ideal loads references", {
    skip_on_cran()

    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    idf <- to_idf(src, 23.1)
    ideal <- idf$to_table(class = "ZoneHVAC:IdealLoadsAirSystem", all = TRUE)
    humidistat <- idf$to_table(class = "ZoneControl:Humidistat", all = TRUE)
    outdoor_air <- idf$to_table(
        class = "DesignSpecification:OutdoorAir",
        all = TRUE
    )
    equipment <- idf$to_table(class = "ZoneHVAC:EquipmentList", all = TRUE)
    connection <- idf$to_table(
        class = "ZoneHVAC:EquipmentConnections",
        all = TRUE
    )
    year <- idf$to_table(class = "Schedule:Compact", all = TRUE)

    ideal_names <- ideal$value[ideal$field == "Name"]
    outdoor_air_names <- outdoor_air$value[outdoor_air$field == "Name"]
    equipment_names <- equipment$value[equipment$field == "Name"]
    year_names <- year$value[year$field == "Name"]
    ideal_outdoor_air <- ideal$value[
        ideal$field == "Design Specification Outdoor Air Object Name"
    ]
    outdoor_air_flow <- as.numeric(outdoor_air$value[
        outdoor_air$field == "Outdoor Air Flow per Person"
    ])

    expect_equal(length(ideal_names), 27L)
    expect_equal(
        length(humidistat$value[humidistat$field == "Name"]),
        27L
    )
    expect_equal(length(outdoor_air_names), 27L)
    expect_equal(sort(unique(outdoor_air_flow)), c(20, 30) / 3600)
    expect_equal(length(equipment_names), 27L)
    expect_equal(length(connection$value[connection$field == "Zone Name"]), 27L)
    expect_true(all(
        ideal$value[ideal$field == "Availability Schedule Name"] %in% year_names
    ))
    expect_true(all(
        ideal$value[ideal$field == "Dehumidification Control Type"] ==
            "Humidistat"
    ))
    expect_true(all(
        ideal$value[ideal$field == "Humidification Control Type"] ==
            "Humidistat"
    ))
    expect_true(all(
        humidistat$value[
            humidistat$field ==
                "Humidifying Relative Humidity Setpoint Schedule Name"
        ] %in%
            year_names
    ))
    expect_true(all(
        humidistat$value[
            humidistat$field ==
                "Dehumidifying Relative Humidity Setpoint Schedule Name"
        ] %in%
            year_names
    ))
    expect_true(all(nzchar(ideal_outdoor_air)))
    expect_true(all(ideal_outdoor_air %in% outdoor_air_names))
    expect_true(all(
        equipment$value[equipment$field == "Zone Equipment 1 Name"] %in%
            ideal_names
    ))
    expect_true(all(
        connection$value[
            connection$field == "Zone Conditioning Equipment List Name"
        ] %in%
            equipment_names
    ))
    expect_true(idf$is_valid())
})

# Batched lower/upper name resolution must retain row alignment and empty
# schemas, including missing controls and one schedule shared by both bounds.
test_that("batched humidity control names preserve rows and empty tables", {
    dest <- destep_test_ideal_loads_db()
    on.exit(DBI::dbDisconnect(dest))
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET AC_SCHEDULE_ID=200, SET_RH_MIN_SCHEDULE=200, SET_RH_MAX_SCHEDULE=200 WHERE ID=1"
    )
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET SET_RH_MIN_SCHEDULE=NULL, SET_RH_MAX_SCHEDULE=NULL WHERE ID=3"
    )
    controls <- control__room_table(dest)
    source_name <- DBI::dbGetQuery(
        dest,
        "SELECT NAME FROM SCHEDULE_YEAR WHERE SCHEDULE_ID=200"
    )$NAME
    expected <- paste(source_name, "[Relative Humidity Percent]")
    expect_identical(controls$HUMIDIFYING_SCHEDULE_NAME[[1L]], expected)
    expect_identical(controls$DEHUMIDIFYING_SCHEDULE_NAME[[1L]], expected)
    expect_true(is.na(controls$HUMIDIFYING_SCHEDULE_NAME[[3L]]))
    DBI::dbExecute(dest, "DELETE FROM ROOM")
    empty <- control__room_table(dest)
    expect_identical(nrow(empty), 0L)
    expect_identical(names(empty), names(controls))
})

test_that("derives per-zone Minimum Cooling Supply Air Temperature from active-hour psychrometrics and preserves 13 C fallbacks", {
    ep <- eplusr::empty_idf(23.1)
    n_hr <- 8760L
    mk_sched <- function(id, name, type, values) {
        if (length(values) == 1L) {
            values <- rep(values, n_hr)
        }
        list(id = id, name = name, type = type, values = values)
    }

    # Dynamic cooling (18 C active dip), seasonal 100%/60% RH, and off-hour dip.
    t_cool_dyn <- rep(26.0, n_hr)
    t_cool_dyn[100:200] <- 18.0
    rh_mixed <- rep(1.0, n_hr)
    rh_mixed[4000:5000] <- 0.60
    ac_day <- c(rep(1.0, 4380L), rep(0.0, 4380L))
    t_cool_off_dip <- c(rep(26.0, 4380L), rep(18.0, 4380L))

    sched_list <- list(
        mk_sched(1L, "AC_On", 2L, 1.0),
        mk_sched(2L, "AC_Off", 2L, 0.0),
        mk_sched(3L, "AC_Day", 2L, ac_day),
        mk_sched(4L, "T_Heat", 4L, 20.0),
        mk_sched(5L, "T_Cool_16", 4L, 16.0),
        mk_sched(6L, "T_Cool_22", 4L, 22.0),
        mk_sched(7L, "T_Cool_26", 4L, 26.0),
        mk_sched(8L, "T_Cool_Dyn", 4L, t_cool_dyn),
        mk_sched(9L, "T_Cool_OffDip", 4L, t_cool_off_dip),
        mk_sched(10L, "RH_Min_30", 1L, 0.30),
        mk_sched(11L, "RH_Max_80", 1L, 0.80),
        mk_sched(12L, "RH_Max_60", 1L, 0.60),
        mk_sched(13L, "RH_Max_45", 1L, 0.45),
        mk_sched(14L, "RH_Mixed", 1L, rh_mixed),
        mk_sched(15L, "RH_100", 1L, 1.0)
    )
    # 12 rooms covering active psychrometric derivation (3 K headroom cap,
    # dew point + 1 K buffer, schedule-tuple dedup, active dip) and all 13 C
    # fallbacks (low setpoint, dry, no humidity ctrl, always-off, unresolved
    # T_max, mixed/all 100% RH, inactive-hour dip).
    room_names <- c(
        "HighRH",
        "ModRH_A",
        "ModRH_B",
        "DynCool",
        "LowSetpoint16",
        "DryLowDewPoint",
        "NoHumidityCtrl",
        "AlwaysOff",
        "UnresolvedTMax",
        "MixedRH100",
        "AllRH100",
        "OffHourDip"
    )
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = seq_along(room_names),
            NAME = room_names,
            OF_ROOM_GROUP = rep(10L, length(room_names)),
            TYPE = c(1L, 2L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 10L,
            NAME = "Group 1",
            OF_AC_SYS = 0L,
            IS_AC_ROOM = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1:11,
            NAME = paste0("Type", 1:11),
            AC_SCHEDULE_ID = replace(rep(1L, 11L), c(7L, 11L), c(2L, 3L)),
            SET_T_MIN_SCHEDULE = rep(4L, 11L),
            SET_T_MAX_SCHEDULE = replace(
                rep(7L, 11L),
                c(3L, 4L, 5L, 8L, 11L),
                c(8L, 5L, 6L, 999L, 9L)
            ),
            SET_RH_MIN_SCHEDULE = replace(rep(10L, 11L), 6L, 0L),
            SET_RH_MAX_SCHEDULE = replace(
                rep(11L, 11L),
                c(2L, 5L, 6L, 9L, 10L),
                c(12L, 13L, 0L, 14L, 15L)
            ),
            AC_T_MIN_SCHEDULE = rep(0L, 11L),
            AC_T_MAX_SCHEDULE = rep(0L, 11L),
            O_MIN_REQUIRE_FRESH_AIR = rep(0, 11L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = vapply(sched_list, `[[`, integer(1L), "id"),
            NAME = vapply(sched_list, `[[`, character(1L), "name"),
            TYPE = vapply(sched_list, `[[`, integer(1L), "type"),
            DATA = I(lapply(sched_list, function(s) {
                destep_test_schedule_blob(s$values)
            }))
        )
    )

    expect_warning(ideal <- ideal_loads__convert(dest, ep), NA)
    val <- ideal$objects$value
    il_rows <- val$class_name == "ZoneHVAC:IdealLoadsAirSystem"
    il_tmin <- stats::setNames(
        val$value_num[
            il_rows & val$field_name == "Minimum Cooling Supply Air Temperature"
        ],
        val$value_chr[il_rows & val$field_name == "Name"]
    )
    expected_tmin <- c(23, 18.64, 18.64, 15, 13, 13, 13, 13, 13, 18.64, 23, 23)
    expect_equal(
        unname(il_tmin[paste(room_names, "Ideal Loads")]),
        expected_tmin
    )
    expect_equal(
        ideal$facts$table$MINIMUM_COOLING_SUPPLY_AIR_TEMPERATURE,
        expected_tmin
    )
    expect_named(
        ideal$facts$ideal_loads_records,
        c("zone_name", "object_name", "availability_schedule")
    )
    expect_equal(
        val$value_num[
            il_rows &
                val$field_name == "Minimum Cooling Supply Air Humidity Ratio"
        ],
        rep(0.001, length(room_names))
    )
    # All humidity-controlled rooms keep Humidistat; NoHumidityCtrl keeps None.
    dehum <- stats::setNames(
        val$value_chr[
            il_rows & val$field_name == "Dehumidification Control Type"
        ],
        val$value_chr[il_rows & val$field_name == "Name"]
    )
    expect_identical(unname(dehum[["NoHumidityCtrl Ideal Loads"]]), "None")
    expect_true(all(
        dehum[setdiff(names(dehum), "NoHumidityCtrl Ideal Loads")] ==
            "Humidistat"
    ))
})
