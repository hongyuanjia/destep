# Build a minimal self-contained DeST SQLite database for end-to-end physical
# HVAC pipeline tests covering single-zone CAV, multizone CAV, and multizone VAV.
hvac_test__synthetic_dest <- function(
    ac_sys_type = 0L,
    n_rooms = 1L,
    fresh_air_type = 1L,
    water_type = 2L,
    terminal_max = rep(0, n_rooms),
    humidifier = 0L,
    heat_recover = 0L,
    recovery_eff = 0,
    room_rh_min = 0,
    room_rh_max = 1,
    supply_rh_min = 0,
    supply_rh_max = 1,
    supply_t_min = 14,
    supply_t_max = if (ac_sys_type == 0L && n_rooms == 1L) 32 else 14,
    min_fresh_air_m3_h = 120 * n_rooms,
    max_fresh_air_m3_h = 360 * n_rooms,
    supply_fan_power_kw = NULL,
    return_fan_power_kw = NULL
) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    room_ids <- seq_len(n_rooms)
    room_names <- paste0("Zone_", room_ids)
    DBI::dbWriteTable(
        con,
        "ROOM",
        data.frame(
            ID = room_ids,
            NAME = room_names,
            TYPE = room_ids,
            OF_ROOM_GROUP = rep(1L, n_rooms),
            VOLUME = rep(100, n_rooms),
            SET_AIR_FLOWNUM_MIN = rep(2, n_rooms),
            SET_AIR_FLOWNUM_MAX = rep(6, n_rooms),
            SET_TERMINAL_MAX = as.numeric(terminal_max),
            MIN_FRESH_FLOW_NUM = rep(0, n_rooms),
            EXT_PROPERTY = rep(0L, n_rooms)
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 1L,
            IS_AC_ROOM = 1L,
            OF_AC_SYS = 1L,
            EXT_PROPERTY = 0L
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = room_ids,
            AC_SCHEDULE_ID = rep(1L, n_rooms),
            SET_T_MIN_SCHEDULE = rep(2L, n_rooms),
            SET_T_MAX_SCHEDULE = rep(3L, n_rooms),
            SET_RH_MIN_SCHEDULE = rep(4L, n_rooms),
            SET_RH_MAX_SCHEDULE = rep(5L, n_rooms)
        )
    )
    DBI::dbWriteTable(
        con,
        "AC_SYS",
        data.frame(
            AC_SYS_ID = 1L,
            NAME = "Test Air System",
            AC_SYS_TYPE = as.integer(ac_sys_type),
            WATER_TYPE = 0L,
            FRESH_AIR_TYPE = as.integer(fresh_air_type),
            MIN_FRESH_AIR_VOLUME = min_fresh_air_m3_h,
            MAX_FRESH_AIR_VOLUME = max_fresh_air_m3_h,
            SUPPLY_T_MIN = 6L,
            SUPPLY_T_MAX = 7L,
            SUPPLY_STATE_FLAG = 0L,
            EXT_PROPERTY = 100L
        )
    )
    DBI::dbWriteTable(
        con,
        "AHU",
        data.frame(
            AHU_ID = 10L,
            OF_AC_SYS = 1L,
            HEATER = -1L,
            REHEAT_TYPE = 0L,
            COOLING_COIL = 20L,
            FAN = 600 * n_rooms,
            AHURES = 0L,
            HUMIDIFIER = as.integer(humidifier),
            HEAT_RECOVER = as.integer(heat_recover),
            MIN_T_EX_COEF = 0,
            MAX_T_EX_COEF = recovery_eff,
            MIN_D_EX_COEF = 0,
            MAX_D_EX_COEF = recovery_eff,
            EXT_PROPERTY = 200L
        )
    )
    ext_props <- data.frame(
        PROPERTY_ID = c(100L, 101L, 200L, 201L, 202L, 203L),
        NEXT_PROPERTY = c(101L, 0L, 201L, 202L, 203L, 0L),
        NAME = c(
            "AC_SYS_MINF_SCH",
            "AC_SYS_MAXF_SCH",
            "AHU_WATER_TYPE",
            "AHU_TWO_PIPE_WATER_SCH",
            "AHU_FOUR_PIPE_COLD_WATER_SCH",
            "AHU_FOUR_PIPE_HOT_WATER_SCH"
        ),
        TYPE = rep(0L, 6L),
        DATA_LONG = c(11L, 12L, as.integer(water_type), 8L, 9L, 10L),
        DATA_DOUBLE = rep(0, 6L)
    )
    extra_ids <- integer()
    extra_names <- character()
    extra_vals <- numeric()
    if (!is.null(supply_fan_power_kw)) {
        extra_ids <- c(extra_ids, 204L)
        extra_names <- c(extra_names, "AHU_POWER_OF_SUPPLY_FAN")
        extra_vals <- c(extra_vals, as.numeric(supply_fan_power_kw))
    }
    if (!is.null(return_fan_power_kw)) {
        extra_ids <- c(extra_ids, 205L)
        extra_names <- c(extra_names, "AHU_POWER_OF_RETURN_FAN")
        extra_vals <- c(extra_vals, as.numeric(return_fan_power_kw))
    }
    if (length(extra_ids) > 0L) {
        ext_props$NEXT_PROPERTY[[nrow(ext_props)]] <- extra_ids[[1L]]
        next_ids <- c(extra_ids[-1L], 0L)
        ext_props <- rbind(
            ext_props,
            data.frame(
                PROPERTY_ID = extra_ids,
                NEXT_PROPERTY = next_ids,
                NAME = extra_names,
                TYPE = rep(0L, length(extra_ids)),
                DATA_LONG = rep(0L, length(extra_ids)),
                DATA_DOUBLE = extra_vals
            )
        )
    }
    DBI::dbWriteTable(con, "EXT_PROPERTY", ext_props)
    two_pipe_values <- rep(c(rep(7, 4380L), rep(60, 4380L)), length.out = 8760L)
    schedule_specs <- list(
        list(id = 1L, name = "AC Avail", values = rep(1, 8760L)),
        list(id = 2L, name = "Heat SP", values = rep(20, 8760L)),
        list(id = 3L, name = "Cool SP", values = rep(26, 8760L)),
        list(id = 4L, name = "Room RH Min", values = rep(room_rh_min, 8760L)),
        list(id = 5L, name = "Room RH Max", values = rep(room_rh_max, 8760L)),
        list(id = 6L, name = "Supply T Min", values = rep(supply_t_min, 8760L)),
        list(id = 7L, name = "Supply T Max", values = rep(supply_t_max, 8760L)),
        list(id = 8L, name = "Two Pipe Water", values = two_pipe_values),
        list(id = 9L, name = "Cold Water", values = rep(7, 8760L)),
        list(id = 10L, name = "Hot Water", values = rep(60, 8760L)),
        list(
            id = 11L,
            name = "Supply RH Min",
            values = rep(supply_rh_min, 8760L)
        ),
        list(
            id = 12L,
            name = "Supply RH Max",
            values = rep(supply_rh_max, 8760L)
        )
    )
    DBI::dbWriteTable(
        con,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = vapply(schedule_specs, `[[`, integer(1L), "id"),
            NAME = vapply(schedule_specs, `[[`, character(1L), "name"),
            DATA = I(lapply(schedule_specs, function(s) {
                destep_test_schedule_blob(s$values)
            }))
        )
    )
    con
}

# Build a synthetic multi-system DeST SQLite database with System 1 (single-zone
# CAV, 1 room) and System 2 (multizone VAV, 2 rooms) sharing a 4-pipe water
# boundary so multi-system plant-loop demand branching is exercised end-to-end.
hvac_test__synthetic_multi_system_dest <- function() {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        con,
        "ROOM",
        data.frame(
            ID = 1:3,
            NAME = c("SZ_Zone", "VAV_Zone_1", "VAV_Zone_2"),
            TYPE = 1:3,
            OF_ROOM_GROUP = c(1L, 2L, 2L),
            VOLUME = c(100, 120, 80),
            SET_AIR_FLOWNUM_MIN = c(2, 2, 2),
            SET_AIR_FLOWNUM_MAX = c(6, 6, 6),
            SET_TERMINAL_MAX = c(0, 2500, 0),
            MIN_FRESH_FLOW_NUM = c(0, 0, 0),
            EXT_PROPERTY = c(0L, 0L, 0L)
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = c(1L, 2L),
            IS_AC_ROOM = c(1L, 1L),
            OF_AC_SYS = c(1L, 2L),
            EXT_PROPERTY = c(0L, 0L)
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1:3,
            AC_SCHEDULE_ID = c(1L, 1L, 1L),
            SET_T_MIN_SCHEDULE = c(2L, 2L, 2L),
            SET_T_MAX_SCHEDULE = c(3L, 3L, 3L),
            SET_RH_MIN_SCHEDULE = c(4L, 4L, 4L),
            SET_RH_MAX_SCHEDULE = c(5L, 5L, 5L)
        )
    )
    DBI::dbWriteTable(
        con,
        "AC_SYS",
        data.frame(
            AC_SYS_ID = c(1L, 2L),
            NAME = c("SZ System", "VAV System"),
            AC_SYS_TYPE = c(0L, 1L),
            WATER_TYPE = c(0L, 0L),
            FRESH_AIR_TYPE = c(5L, 1L),
            MIN_FRESH_AIR_VOLUME = c(120, 240),
            MAX_FRESH_AIR_VOLUME = c(360, 720),
            SUPPLY_T_MIN = c(6L, 6L),
            SUPPLY_T_MAX = c(7L, 6L),
            SUPPLY_STATE_FLAG = c(0L, 0L),
            EXT_PROPERTY = c(100L, 110L)
        )
    )
    DBI::dbWriteTable(
        con,
        "AHU",
        data.frame(
            AHU_ID = c(10L, 20L),
            OF_AC_SYS = c(1L, 2L),
            HEATER = c(-1L, -1L),
            REHEAT_TYPE = c(0L, 0L),
            COOLING_COIL = c(30L, 31L),
            FAN = c(600, 1200),
            AHURES = c(0L, 0L),
            HUMIDIFIER = c(0L, 0L),
            HEAT_RECOVER = c(0L, 0L),
            MIN_T_EX_COEF = c(0, 0),
            MAX_T_EX_COEF = c(0, 0),
            MIN_D_EX_COEF = c(0, 0),
            MAX_D_EX_COEF = c(0, 0),
            EXT_PROPERTY = c(200L, 210L)
        )
    )
    DBI::dbWriteTable(
        con,
        "EXT_PROPERTY",
        data.frame(
            PROPERTY_ID = c(
                100L,
                101L,
                110L,
                111L,
                200L,
                201L,
                202L,
                203L,
                210L,
                211L,
                212L,
                213L
            ),
            NEXT_PROPERTY = c(
                101L,
                0L,
                111L,
                0L,
                201L,
                202L,
                203L,
                0L,
                211L,
                212L,
                213L,
                0L
            ),
            NAME = c(
                "AC_SYS_MINF_SCH",
                "AC_SYS_MAXF_SCH",
                "AC_SYS_MINF_SCH",
                "AC_SYS_MAXF_SCH",
                "AHU_WATER_TYPE",
                "AHU_TWO_PIPE_WATER_SCH",
                "AHU_FOUR_PIPE_COLD_WATER_SCH",
                "AHU_FOUR_PIPE_HOT_WATER_SCH",
                "AHU_WATER_TYPE",
                "AHU_TWO_PIPE_WATER_SCH",
                "AHU_FOUR_PIPE_COLD_WATER_SCH",
                "AHU_FOUR_PIPE_HOT_WATER_SCH"
            ),
            TYPE = rep(0L, 12L),
            DATA_LONG = c(
                11L,
                12L,
                11L,
                12L,
                2L,
                8L,
                9L,
                10L,
                2L,
                8L,
                9L,
                10L
            ),
            DATA_DOUBLE = rep(0, 12L)
        )
    )
    schedule_specs <- list(
        list(id = 1L, name = "AC Avail", values = rep(1, 8760L)),
        list(id = 2L, name = "Heat SP", values = rep(20, 8760L)),
        list(id = 3L, name = "Cool SP", values = rep(26, 8760L)),
        list(id = 4L, name = "Room RH Min", values = rep(0, 8760L)),
        list(id = 5L, name = "Room RH Max", values = rep(1, 8760L)),
        list(id = 6L, name = "Supply T Min", values = rep(14, 8760L)),
        list(id = 7L, name = "Supply T Max", values = rep(32, 8760L)),
        list(id = 8L, name = "Two Pipe Water", values = rep(7, 8760L)),
        list(id = 9L, name = "Cold Water", values = rep(7, 8760L)),
        list(id = 10L, name = "Hot Water", values = rep(60, 8760L)),
        list(id = 11L, name = "Supply RH Min", values = rep(0, 8760L)),
        list(id = 12L, name = "Supply RH Max", values = rep(1, 8760L))
    )
    DBI::dbWriteTable(
        con,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = vapply(schedule_specs, `[[`, integer(1L), "id"),
            NAME = vapply(schedule_specs, `[[`, character(1L), "name"),
            DATA = I(lapply(schedule_specs, function(s) {
                destep_test_schedule_blob(s$values)
            }))
        )
    )
    con
}

# Build a matching base Idf containing the zones and Schedule:Constant objects
# expected by hvac__convert() before direct HVAC assembly.
hvac_test__base_idf <- function(con, version = "9.1.0") {
    ep <- eplusr::empty_idf(version)
    ep$add(
        Building = list(name = "Synthetic Test Building"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        ),
        ScheduleTypeLimits = list(name = "Any Number")
    )
    rooms <- DBI::dbGetQuery(con, "SELECT NAME FROM ROOM ORDER BY ID")
    for (zone_name in rooms$NAME) {
        ep$add(Zone = list(name = zone_name))
    }
    schedules <- DBI::dbGetQuery(
        con,
        "SELECT SCHEDULE_ID, NAME FROM SCHEDULE_YEAR ORDER BY SCHEDULE_ID"
    )
    for (i in seq_len(nrow(schedules))) {
        ep$add(
            `Schedule:Constant` = list(
                name = schedules$NAME[[i]],
                schedule_type_limits_name = "Any Number",
                hourly_value = 1
            )
        )
    }
    ep
}

# Build and commit physical HVAC objects onto a test base Idf through the
# unified hvac__convert() -> conv__commit_outputs() seam.
hvac_test__commit <- function(con, base, options = NULL) {
    res <- hvac__convert(con, base, options = options)
    conv__commit_outputs(base, res)
    list(model = base, result = res)
}

# Isolate one conditioned room on a single-zone CAV physical HVAC system inside
# a disposable copy of the real SQLite fixture (disabling windows/moisture so
# both modern and 9.0.1 targets are eligible), with optional AHU fan powers.
hvac_test__physical_fixture <- function(
    supply_fan_kw = NULL,
    return_fan_kw = NULL
) {
    src <- destep_test__unmultiplied_fixture()
    DBI::dbExecute(src, "DELETE FROM WINDOW")
    DBI::dbExecute(
        src,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON = 0, E_MAX_HUM = 0, E_MIN_HUM = 0"
    )
    first_ac <- DBI::dbGetQuery(
        src,
        "SELECT R.ID AS ROOM_ID, R.OF_ROOM_GROUP, R.VOLUME FROM ROOM R JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID WHERE G.IS_AC_ROOM <> 0 ORDER BY R.ID LIMIT 1"
    )
    stopifnot(nrow(first_ac) == 1L)
    DBI::dbExecute(src, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0, OF_AC_SYS = 0")
    DBI::dbExecute(
        src,
        sprintf(
            "UPDATE ROOM_GROUP SET IS_AC_ROOM = 1, OF_AC_SYS = 1 WHERE ROOM_GROUP_ID = %d",
            first_ac$OF_ROOM_GROUP[[1L]]
        )
    )
    DBI::dbExecute(
        src,
        sprintf(
            "UPDATE ROOM SET NAME = '\u529e\u516c\u5ba41', SET_AIR_FLOWNUM_MAX = 6, SET_TERMINAL_MAX = 0 WHERE ID = %d",
            first_ac$ROOM_ID[[1L]]
        )
    )

    max_sid <- DBI::dbGetQuery(
        src,
        "SELECT MAX(SCHEDULE_ID) AS M FROM SCHEDULE_YEAR"
    )$M[[1L]]
    new_sids <- as.integer(max_sid + 1:6)
    sched_vals <- c(14, 32, 7, 60, 0, 1)
    sched_rows <- data.frame(
        SCHEDULE_ID = new_sids,
        NAME = c(
            "Synth Supply T Min",
            "Synth Supply T Max",
            "Synth Cold Water",
            "Synth Hot Water",
            "Synth Supply RH Min",
            "Synth Supply RH Max"
        ),
        TYPE = rep(4L, 6L),
        DATA = I(lapply(sched_vals, function(v) {
            destep_test_schedule_blob(rep(v, 8760L))
        }))
    )
    DBI::dbWriteTable(src, "SCHEDULE_YEAR", sched_rows, append = TRUE)
    DBI::dbExecute(
        src,
        sprintf(
            "UPDATE ROOM_TYPE_DATA SET SET_RH_MIN_SCHEDULE = %d, SET_RH_MAX_SCHEDULE = %d",
            new_sids[[5L]],
            new_sids[[6L]]
        )
    )

    max_pid <- DBI::dbGetQuery(
        src,
        "SELECT COALESCE(MAX(PROPERTY_ID), 0) AS M FROM EXT_PROPERTY"
    )$M[[1L]]
    p <- as.integer(max_pid + 1:5)
    ext_rows <- data.frame(
        PROPERTY_ID = p,
        NEXT_PROPERTY = c(p[[2L]], p[[3L]], 0L, p[[5L]], 0L),
        NAME = c(
            "AHU_WATER_TYPE",
            "AHU_FOUR_PIPE_COLD_WATER_SCH",
            "AHU_FOUR_PIPE_HOT_WATER_SCH",
            "AC_SYS_MINF_SCH",
            "AC_SYS_MAXF_SCH"
        ),
        TYPE = rep(0L, 5L),
        DATA_LONG = c(
            2L,
            new_sids[[3L]],
            new_sids[[4L]],
            new_sids[[5L]],
            new_sids[[6L]]
        ),
        DATA_DOUBLE = rep(0, 5L),
        DATA_STRING = rep(NA_character_, 5L),
        DATA_BIN = I(vector("list", 5L))
    )
    # Chain optional AHU fan-power records onto the tail of the AHU chain (p[3]).
    fan_names <- character()
    fan_vals <- numeric()
    if (!is.null(supply_fan_kw)) {
        fan_names <- c(fan_names, "AHU_POWER_OF_SUPPLY_FAN")
        fan_vals <- c(fan_vals, as.numeric(supply_fan_kw))
    }
    if (!is.null(return_fan_kw)) {
        fan_names <- c(fan_names, "AHU_POWER_OF_RETURN_FAN")
        fan_vals <- c(fan_vals, as.numeric(return_fan_kw))
    }
    if (length(fan_names) > 0L) {
        fan_ids <- as.integer(p[[5L]] + seq_along(fan_names))
        ext_rows$NEXT_PROPERTY[[3L]] <- fan_ids[[1L]]
        ext_rows <- rbind(
            ext_rows,
            data.frame(
                PROPERTY_ID = fan_ids,
                NEXT_PROPERTY = c(fan_ids[-1L], 0L),
                NAME = fan_names,
                TYPE = rep(0L, length(fan_ids)),
                DATA_LONG = rep(0L, length(fan_ids)),
                DATA_DOUBLE = fan_vals,
                DATA_STRING = rep(NA_character_, length(fan_ids)),
                DATA_BIN = I(vector("list", length(fan_ids)))
            )
        )
    }
    DBI::dbWriteTable(src, "EXT_PROPERTY", ext_rows, append = TRUE)

    DBI::dbExecute(src, "DELETE FROM AC_SYS")
    DBI::dbExecute(src, "DELETE FROM AHU")
    supply_m3_h <- first_ac$VOLUME[[1L]] * 6
    DBI::dbWriteTable(
        src,
        "AC_SYS",
        data.frame(
            AC_SYS_ID = 1L,
            NAME = "Synth CAV",
            SUPPLY_T_MIN = new_sids[[1L]],
            SUPPLY_T_MAX = new_sids[[2L]],
            WATER_TYPE = 2L,
            AC_SYS_TYPE = 0L,
            FRESH_AIR_TYPE = 1L,
            MIN_FRESH_AIR_VOLUME = supply_m3_h * 0.2,
            MAX_FRESH_AIR_VOLUME = supply_m3_h * 0.5,
            SUPPLY_STATE_FLAG = 0L,
            EXT_PROPERTY = p[[4L]]
        ),
        append = TRUE
    )
    DBI::dbWriteTable(
        src,
        "AHU",
        data.frame(
            AHU_ID = 1L,
            NAME = "Synth AHU",
            OF_AC_SYS = 1L,
            COOLING_COIL = 1L,
            HEATER = 0L,
            HUMIDIFIER = 0L,
            REHEAT_TYPE = 0L,
            HEAT_RECOVER = 0L,
            MIN_T_EX_COEF = 0,
            MAX_T_EX_COEF = 0,
            MIN_D_EX_COEF = 0,
            MAX_D_EX_COEF = 0,
            FAN = 0L,
            AHURES = 0L,
            EXT_PROPERTY = p[[1L]]
        ),
        append = TRUE
    )
    src
}
