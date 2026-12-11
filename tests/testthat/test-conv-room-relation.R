test_that("can convert ROOM_RELATION outdoor ventilation", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = c(1L, 2L),
            NAME = c("Room 101", "Room 102"),
            OF_ROOM_GROUP = c(11L, 12L),
            TYPE = c(1L, 2L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = c(11L, 12L), IS_AC_ROOM = c(1L, 0L))
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(
            OUTSIDE_ID = 10L,
            NAME = "DefaultOutside"
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 22L, 30L, 31L),
            NAME = c(
                "Ventilation 0.5 ACH",
                "Ventilation 10 ACH",
                "Heating Setpoint",
                "Cooling Setpoint"
            ),
            TYPE = c(4L, 4L, 4L, 4L),
            DATA = I(list(
                destep_test_schedule_blob(rep(0.5, 8760L)),
                destep_test_schedule_blob(rep(10, 8760L)),
                destep_test_schedule_blob(rep(18, 8760L)),
                destep_test_schedule_blob(rep(26, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = c(1L, 2L),
            SET_T_MIN_SCHEDULE = 30L,
            SET_T_MAX_SCHEDULE = 31L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = c(100L, 101L),
            NAME = c(".", "Custom Ventilation"),
            OF_BUILDING = 1L,
            ROOM_ID = c(1L, 2L),
            RELA_ROOM_ID = 10L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = c(22, 10),
            VENT_TYPE = c(1L, 0L),
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    schedule <- schedule__convert(
        dest,
        ep,
        derived = ventilation__range_schedule_rows(dest)
    )
    seen_band <- NULL
    ventilation <- withCallingHandlers(
        ventilation__convert(dest, ep),
        destep_warning = function(w) {
            seen_band <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(seen_band, "destep_outdoor_band_ventilation")
    expect_s3_class(seen_band, "destep_warning")
    expect_match(
        conditionMessage(seen_band),
        "documented outdoor-temperature-band rule"
    )

    expect_true(conv__is_result(ventilation))
    expect_named(ventilation$objects, c("object", "value"))
    expect_equal(
        unique(ventilation$objects$object$class_name),
        "ZoneVentilation:DesignFlowRate"
    )
    expect_s3_class(ventilation$facts$table, "data.table")
    expect_equal(
        ventilation$facts$table$ENERGYPLUS_NAME,
        c("Room 101 Outdoor Ventilation", "Custom Ventilation")
    )
    expect_equal(
        ventilation$objects$value$value_chr[
            ventilation$objects$value$field_name == "Schedule Name"
        ],
        c(
            rep("Ventilation 0.5 ACH", 2L),
            "DeST Derived Ventilation Range 22 Minus 20"
        )
    )
    expect_equal(
        ventilation$objects$value$value_num[
            ventilation$objects$value$field_name == "Air Changes per Hour"
        ],
        c(1, 1, 9.5)
    )
    expect_equal(
        ventilation$facts$table[VENT_TYPE == 1L, MAX_SCHEDULE_NAME],
        "Ventilation 10 ACH"
    )
    expect_true(
        ventilation$facts$table[VENT_TYPE == 1L, RANGE_CONTROL_CONVERTED]
    )
    expect_equal(
        ventilation$facts$table[
            VENT_TYPE == 1L,
            RANGE_CONTROL_FIDELITY
        ],
        "documented_rule_not_solver_equivalent"
    )
    expect_false(
        ventilation$facts$table[
            VENT_TYPE == 1L,
            HVAC_AVAILABILITY_GATED
        ]
    )
    expect_equal(
        ventilation$objects$value$value_chr[
            ventilation$objects$value$field_name ==
                "Minimum Outdoor Temperature Schedule Name"
        ],
        "Heating Setpoint"
    )
    expect_equal(
        ventilation$objects$value$value_chr[
            ventilation$objects$value$field_name ==
                "Maximum Outdoor Temperature Schedule Name"
        ],
        "Cooling Setpoint"
    )
    expect_true(
        "DeST Derived Ventilation Range 22 Minus 20" %in%
            schedule$facts$table$NAME
    )
    expect_equal(
        unique(schedule$facts$table[
            NAME == "DeST Derived Ventilation Range 22 Minus 20"
        ]$DATA[[1L]]),
        1
    )
    vent_records <- ventilation$facts$ventilation_records
    expect_null(ventilation$facts$range_controls)
    expect_s3_class(vent_records, "data.table")
    expect_equal(nrow(vent_records), 3L)
    expect_identical(vent_records$role, c("base", "base", "range_supplement"))
    expect_identical(
        vent_records$zone_name,
        c("Room 101", "Room 102", "Room 101")
    )
    expect_identical(
        vent_records$air_changes_per_hour,
        c(1, 1, 9.5)
    )
    expect_identical(vent_records$density_basis, rep("Outdoor", 3L))
    supp_rec <- vent_records[vent_records$role == "range_supplement"]
    expect_equal(nrow(supp_rec), 1L)
    expect_identical(supp_rec$zone_name, "Room 101")
    expect_identical(supp_rec$air_changes_per_hour, 9.5)
    expect_identical(
        supp_rec$schedule_name,
        "DeST Derived Ventilation Range 22 Minus 20"
    )
    expect_identical(supp_rec$min_outdoor_temp, "Heating Setpoint")
    expect_identical(supp_rec$max_outdoor_temp, "Cooling Setpoint")
    # Active range supplement consumes base ACH (20) and outdoor-temp gates
    # (30, 31); VENT_SET_MAX (22) is represented by the derived increment only.
    expect_identical(ventilation$facts$schedule_ids, c(20L, 30L, 31L))

    # A non-AC zone keeps the minimum even when its maximum and temperature
    # schedules would otherwise allow the supplement. Fixed ventilation is
    # independent of this flag and must remain present for the second room.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0 WHERE ROOM_GROUP_ID = 11"
    )
    non_ac_ep <- eplusr::empty_idf(23.1)
    non_ac_schedules <- schedule__convert(
        dest,
        non_ac_ep,
        derived = ventilation__range_schedule_rows(dest)
    )
    expect_no_warning(non_ac <- ventilation__convert(dest, non_ac_ep))
    expect_equal(nrow(non_ac$objects$object), 2L)
    expect_equal(
        non_ac$objects$value$value_chr[
            non_ac$objects$value$field_name == "Schedule Name"
        ],
        rep("Ventilation 0.5 ACH", 2L)
    )
    expect_equal(
        non_ac$facts$table$RANGE_CONTROL_METHOD,
        c("non_air_conditioned_minimum_only", "fixed_schedule")
    )
    expect_false(any(grepl(
        "DeST Derived Ventilation",
        non_ac_schedules$facts$table$NAME
    )))
    expect_false(any(non_ac$facts$table$HVAC_AVAILABILITY_GATED))
    expect_identical(non_ac$facts$schedule_ids, 20L)

    # A shared min/max pair must still yield a derived schedule when its first
    # room is non-AC and a later room is AC-enabled.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_GROUP SET IS_AC_ROOM = 1 WHERE ROOM_GROUP_ID = 12"
    )
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_RELATION SET VENT_TYPE = 1, VENT_SET_MAX = 22 WHERE ID = 101"
    )
    mixed_ep <- eplusr::empty_idf(23.1)
    mixed_schedules <- schedule__convert(
        dest,
        mixed_ep,
        derived = ventilation__range_schedule_rows(dest)
    )
    expect_warning(mixed <- ventilation__convert(dest, mixed_ep), "in AC zones")
    expect_equal(nrow(mixed$objects$object), 3L)
    expect_equal(
        sum(grepl(
            "DeST Derived Ventilation",
            mixed_schedules$facts$table$NAME
        )),
        1L
    )

    # An unresolved flag is not evidence that the room is unconditioned.
    DBI::dbExecute(dest, "DELETE FROM ROOM_GROUP WHERE ROOM_GROUP_ID = 11")
    expect_error(ventilation__range_controls(dest), "Cannot resolve")
})

test_that("ventilation resolves the target zone-reference field", {
    skip_if_not("9.0.1" %in% eplusr::avail_eplus())

    expect_identical(
        ventilation__zone_field_name(eplusr::empty_idf("9.0.1")),
        "Zone or ZoneList Name"
    )
    expect_identical(
        ventilation__zone_field_name(eplusr::empty_idf(23.1)),
        "Zone or ZoneList or Space or SpaceList Name"
    )
})

test_that("normalizes a varying DeST ventilation range increment", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    minimum <- rep(0.5, 8760L)
    maximum <- c(rep(5.25, 4380L), rep(10, 4380L))
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room",
            OF_ROOM_GROUP = 11L,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 11L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(
            OUTSIDE_ID = 10L,
            NAME = "Outside"
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            SET_T_MIN_SCHEDULE = 30L,
            SET_T_MAX_SCHEDULE = 31L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 22L, 30L, 31L),
            NAME = c("Minimum", "Maximum", "Heating", "Cooling"),
            TYPE = 4L,
            DATA = I(list(
                destep_test_schedule_blob(minimum),
                destep_test_schedule_blob(maximum),
                destep_test_schedule_blob(rep(18, 8760L)),
                destep_test_schedule_blob(rep(26, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 100L,
            NAME = ".",
            OF_BUILDING = 1L,
            ROOM_ID = 1L,
            RELA_ROOM_ID = 10L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = 22L,
            VENT_TYPE = 1L,
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    control <- ventilation__range_controls(dest)
    derived <- ventilation__range_schedule_rows(dest)

    expect_equal(control$INCREMENT_AIR_CHANGES_PER_HOUR, 9.5)
    expect_equal(
        unique(control$INCREMENT_FRACTION[[1L]]),
        c(0.5, 1)
    )
    expect_equal(unique(derived$DATA[[1L]]), c(0.5, 1))

    # The saved run switch must suppress only the increment, even when unused
    # maximum and temperature references no longer resolve in the source.
    DBI::dbWriteTable(
        dest,
        "OPTION",
        data.frame(
            KEYWORD = "VARIANT_VENT",
            OPTION_STRING = "0"
        )
    )
    DBI::dbExecute(dest, "UPDATE ROOM_RELATION SET VENT_SET_MAX = 999")
    DBI::dbExecute(dest, "UPDATE ROOM_TYPE_DATA SET SET_T_MIN_SCHEDULE = 998")
    disabled_schedule <- schedule__convert(
        dest,
        ep,
        derived = ventilation__range_schedule_rows(dest)
    )
    expect_no_warning(disabled <- ventilation__convert(dest, ep))
    expect_equal(nrow(disabled$objects$object), 1L)
    expect_equal(
        disabled$objects$value$value_chr[
            disabled$objects$value$field_name == "Schedule Name"
        ],
        "Minimum"
    )
    expect_equal(
        disabled$objects$value$value_num[
            disabled$objects$value$field_name == "Air Changes per Hour"
        ],
        1
    )
    expect_false(any(grepl(
        "DeST Derived Ventilation",
        disabled_schedule$facts$table$NAME
    )))
    expect_identical(
        disabled$facts$table$RANGE_CONTROL_METHOD,
        "saved_switch_minimum_only"
    )
    expect_false(disabled$facts$table$VARIANT_VENT_ENABLED)
    expect_identical(
        disabled$facts$table$VARIANT_VENT_SELECTION,
        "saved_option"
    )
    expect_identical(disabled$facts$schedule_ids, 20L)

    # Re-enabling range ventilation must validate the missing dependencies.
    DBI::dbExecute(dest, "UPDATE OPTION SET OPTION_STRING = '1'")
    expect_error(ventilation__range_controls(dest), "Cannot resolve")
})

test_that("validates saved ventilation switches without guessing malformed values", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    expect_identical(
        ventilation__variant_selection(dest),
        list(enabled = TRUE, source = "legacy_missing_option")
    )
    DBI::dbWriteTable(
        dest,
        "OPTION",
        data.frame(
            KEYWORD = "VARIANT_VENT",
            OPTION_STRING = "1"
        )
    )
    expect_identical(
        ventilation__variant_selection(dest),
        list(enabled = TRUE, source = "saved_option")
    )
    for (invalid in c("2", "true", "", NA_character_)) {
        DBI::dbExecute(
            dest,
            "UPDATE OPTION SET OPTION_STRING = ?",
            params = list(invalid)
        )
        expect_error(
            ventilation__variant_selection(dest),
            "Invalid or ambiguous VARIANT_VENT"
        )
    }
    DBI::dbExecute(dest, "UPDATE OPTION SET OPTION_STRING = '0'")
    DBI::dbExecute(dest, "INSERT INTO OPTION VALUES ('VARIANT_VENT', '0')")
    expect_error(
        ventilation__variant_selection(dest),
        "Invalid or ambiguous VARIANT_VENT"
    )
})

test_that("rejects an inverted DeST ventilation range", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room",
            OF_ROOM_GROUP = 11L,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 11L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(
            OUTSIDE_ID = 10L,
            NAME = "Outside"
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            SET_T_MIN_SCHEDULE = 30L,
            SET_T_MAX_SCHEDULE = 31L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 22L, 30L, 31L),
            NAME = c("Minimum", "Maximum", "Heating", "Cooling"),
            TYPE = 4L,
            DATA = I(list(
                destep_test_schedule_blob(rep(10, 8760L)),
                destep_test_schedule_blob(rep(0.5, 8760L)),
                destep_test_schedule_blob(rep(18, 8760L)),
                destep_test_schedule_blob(rep(26, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 100L,
            NAME = ".",
            OF_BUILDING = 1L,
            ROOM_ID = 1L,
            RELA_ROOM_ID = 10L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = 22L,
            VENT_TYPE = 1L,
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    expect_error(
        ventilation__range_controls(dest),
        "Maximum ventilation schedule 22 is below minimum schedule 20"
    )
})

test_that("skips unresolved ROOM_RELATION rows and rejects unsupported interzone VENT_TYPE", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = c(1L, 2L),
            NAME = c("Room 101", "Room 102")
        )
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(
            OUTSIDE_ID = integer(),
            NAME = character()
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 20L,
            NAME = "Ventilation 0.5 ACH"
        )
    )
    # Target 999 references neither OUTSIDE nor ROOM -> skipped with warning.
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 100L,
            NAME = ".",
            OF_BUILDING = 1L,
            ROOM_ID = 1L,
            RELA_ROOM_ID = 999L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = 22,
            VENT_TYPE = 1L,
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    seen_skip <- NULL
    skip_res <- withCallingHandlers(
        ventilation__convert(dest, ep),
        destep_warning = function(w) {
            seen_skip <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_null(skip_res)
    expect_s3_class(seen_skip, "destep_skipped_source_rows")
    expect_s3_class(seen_skip, "destep_warning")
    expect_match(conditionMessage(seen_skip), "Skipped 1 ROOM_RELATION row")

    # Interzone relation (RELA_ROOM_ID = 2 in ROOM) with VENT_TYPE = 1 is
    # rejected explicitly rather than silently dropped.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_RELATION SET RELA_ROOM_ID = 2 WHERE ID = 100"
    )
    err <- tryCatch(ventilation__convert(dest, ep), error = identity)
    expect_s3_class(err, "destep_unsupported_interzone_vent_type")
    expect_match(conditionMessage(err), "VENT_TYPE = 0")
    expect_equal(err$relations$relation_id, 100L)

    # Self-mixing (ROOM_ID == RELA_ROOM_ID) is rejected explicitly.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_RELATION SET RELA_ROOM_ID = 1, VENT_TYPE = 0 WHERE ID = 100"
    )
    expect_error(
        ventilation__convert(dest, ep),
        "cannot mix a room with itself",
        class = "destep_invalid_interzone_mixing"
    )
})

test_that("converts interzone ROOM_RELATION (VENT_TYPE = 0) to ZoneCrossMixing across EnergyPlus versions", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = c(1L, 2L),
            NAME = c("Office", "Corridor"),
            OF_ROOM_GROUP = c(11L, 12L),
            TYPE = c(1L, 1L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = c(11L, 12L), IS_AC_ROOM = c(1L, 0L))
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 10L, NAME = "DefaultOutside")
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 21L),
            NAME = c("Outdoor 0.5 ACH", "Interzone 1.2 ACH"),
            TYPE = c(4L, 4L),
            DATA = I(list(
                destep_test_schedule_blob(rep(0.5, 8760L)),
                destep_test_schedule_blob(rep(1.2, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = c(100L, 101L),
            NAME = c(".", "."),
            OF_BUILDING = 1L,
            ROOM_ID = c(1L, 1L),
            RELA_ROOM_ID = c(10L, 2L),
            VENT_SCHEDULE_ID = c(20L, 21L),
            VENT_SET_MAX = c(0, 0),
            VENT_TYPE = c(0L, 0L),
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    ep23 <- eplusr::empty_idf(23.1)
    expect_no_warning(conv <- ventilation__convert(dest, ep23))
    expect_equal(
        conv$objects$object$class_name,
        c("ZoneVentilation:DesignFlowRate", "ZoneCrossMixing")
    )
    tab <- conv$facts$table
    expect_equal(tab$RELATION_KIND, c("outdoor", "interzone"))
    expect_equal(
        tab$ENERGYPLUS_CLASS,
        c("ZoneVentilation:DesignFlowRate", "ZoneCrossMixing")
    )
    expect_equal(
        tab$ENERGYPLUS_NAME,
        c(
            "Office Outdoor Ventilation",
            "Office from Corridor Interzone Mixing"
        )
    )

    mix_vals <- conv$objects$value[class_name == "ZoneCrossMixing"]
    expect_equal(
        mix_vals[field_name == "Zone or Space Name", value_chr],
        "Office"
    )
    expect_equal(
        mix_vals[field_name == "Source Zone or Space Name", value_chr],
        "Corridor"
    )
    expect_equal(
        mix_vals[field_name == "Schedule Name", value_chr],
        "Interzone 1.2 ACH"
    )
    expect_equal(
        mix_vals[
            field_name == "Design Flow Rate Calculation Method",
            value_chr
        ],
        "AirChanges/Hour"
    )
    expect_equal(
        mix_vals[field_name == "Air Changes per Hour", value_num],
        1
    )

    mix_rec <- conv$audit$mixing_records
    expect_s3_class(mix_rec, "data.table")
    expect_equal(nrow(mix_rec), 1L)
    expect_identical(mix_rec$zone_name, "Office")
    expect_identical(mix_rec$source_zone_name, "Corridor")
    expect_identical(mix_rec$schedule_name, "Interzone 1.2 ACH")
    expect_identical(mix_rec$air_changes_per_hour, 1)
    expect_identical(conv$facts$schedule_ids, c(20L, 21L))

    # Interzone-only ROOM_RELATION (with no outdoor ventilation rows) still
    # emits ZoneCrossMixing (never one-way ZoneMixing) and empty typed
    # ventilation_records.
    DBI::dbExecute(dest, "DELETE FROM ROOM_RELATION WHERE ID = 100")
    expect_no_warning(mix_only <- ventilation__convert(dest, ep23))
    expect_equal(mix_only$objects$object$class_name, "ZoneCrossMixing")
    expect_equal(nrow(mix_only$facts$ventilation_records), 0L)
    expect_null(mix_only$facts$range_controls)
    expect_equal(nrow(mix_only$audit$mixing_records), 1L)

    # EnergyPlus 9.0.1 uses "Zone Name" and "Source Zone Name".
    if ("9.0.1" %in% eplusr::avail_eplus()) {
        ep90 <- eplusr::empty_idf("9.0.1")
        expect_identical(
            ventilation__mixing_field_names(ep90),
            list(zone = "Zone Name", source_zone = "Source Zone Name")
        )
        conv90 <- ventilation__convert(dest, ep90)
        mix90 <- conv90$objects$value[class_name == "ZoneCrossMixing"]
        expect_equal(mix90[field_name == "Zone Name", value_chr], "Office")
        expect_equal(
            mix90[field_name == "Source Zone Name", value_chr],
            "Corridor"
        )
    }

    # Negative ACH in an interzone mixing schedule is rejected.
    bad_ach <- rep(1.0, 8760L)
    bad_ach[[5L]] <- -0.2
    DBI::dbExecute(
        dest,
        "UPDATE SCHEDULE_YEAR SET DATA = ? WHERE SCHEDULE_ID = 21",
        params = list(list(destep_test_schedule_blob(bad_ach)))
    )
    expect_error(
        ventilation__convert(dest, ep23),
        "negative ACH at DeST hour index 4"
    )
})

test_that("to_idf produces a valid IDF with interzone ZoneCrossMixing", {
    skip_on_cran()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    rooms <- DBI::dbGetQuery(
        dest,
        "SELECT ID, NAME FROM ROOM ORDER BY ID LIMIT 2"
    )
    sched_id <- DBI::dbGetQuery(
        dest,
        "SELECT MIN(VENT_SCHEDULE_ID) AS SID FROM ROOM_RELATION"
    )$SID[[1L]]
    DBI::dbExecute(
        dest,
        "INSERT INTO ROOM_RELATION
         (ID, NAME, OF_BUILDING, ROOM_ID, RELA_ROOM_ID, VENT_SCHEDULE_ID,
          VENT_SET_MAX, VENT_TYPE, START_POINT_ID, END_POINT_ID, EXT_PROPERTY)
         VALUES (992001, '.', 101, ?, ?, ?, 0, 0, 0, 0, 0)",
        params = list(rooms$ID[[1L]], rooms$ID[[2L]], sched_id)
    )

    versions <- intersect(
        c("9.2.0", "23.1.0", "26.1.0", "26.2.0"),
        as.character(eplusr::avail_eplus())
    )
    skip_if(
        length(versions) == 0L,
        "No supported EnergyPlus version installed."
    )
    for (ver in versions) {
        idf <- suppressWarnings(to_idf(
            dest,
            ver,
            options = destep_opts(hvac = "ideal_loads")
        ))
        expect_true(idf$is_valid(level = "final"), info = ver)
        expect_equal(idf$object_num("ZoneCrossMixing"), 1L, info = ver)
        expect_equal(idf$object_num("ZoneMixing"), 0L, info = ver)
        zm <- idf$to_table(class = "ZoneCrossMixing", all = TRUE)
        expect_equal(
            zm$value[zm$field == "Design Flow Rate Calculation Method"],
            "AirChanges/Hour",
            info = ver
        )
        expect_equal(
            as.numeric(zm$value[zm$field == "Air Changes per Hour"]),
            1,
            info = ver
        )
    }
})

test_that("can convert ROOM_RELATION from a real DeST model", {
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

    seen_warnings <- list()
    ventilation <- withCallingHandlers(
        ventilation__convert(dest, ep),
        destep_warning = function(w) {
            seen_warnings[[length(seen_warnings) + 1L]] <<- w
            invokeRestart("muffleWarning")
        }
    )
    band_warnings <- Filter(
        function(w) inherits(w, "destep_outdoor_band_ventilation"),
        seen_warnings
    )
    expect_length(band_warnings, 1L)
    expect_s3_class(band_warnings[[1L]], "destep_warning")
    expect_match(
        conditionMessage(band_warnings[[1L]]),
        "documented outdoor-temperature-band rule"
    )
    tab <- ventilation$facts$table

    expect_equal(
        unique(ventilation$objects$object$class_name),
        "ZoneVentilation:DesignFlowRate"
    )
    # This source fixture has 28 outdoor relations, of which five belong to
    # non-AC room groups. All 28 minima survive, with 23 range supplements.
    expect_equal(
        DBI::dbGetQuery(dest, "SELECT COUNT(*) AS N FROM ROOM_RELATION")$N,
        28L
    )
    expect_equal(sum(tab$IS_AC_ROOM == 0L), 5L)
    expect_equal(nrow(ventilation$objects$object), 51L)
    expect_true(all(tab$IS_OUTDOOR_RELATION))
    expect_true(all(tab$VENT_TYPE == 1L))
    expect_equal(unique(tab$SCHEDULE_NAME), "通风全0.5")
    expect_equal(
        unique(tab$MAX_SCHEDULE_NAME),
        "房间与外界最大通风能力"
    )
    expect_true(all(tab$RANGE_CONTROL_CONVERTED))
    expect_equal(
        unique(tab$INCREMENT_AIR_CHANGES_PER_HOUR[tab$IS_AC_ROOM != 0]),
        9.5
    )
    expect_equal(
        unique(tab$INCREMENT_AIR_CHANGES_PER_HOUR[tab$IS_AC_ROOM == 0]),
        0
    )
    expect_setequal(
        unique(tab$RANGE_CONTROL_FIDELITY),
        c(
            "documented_rule_not_solver_equivalent",
            "source_non_ac_zone_minimum_only"
        )
    )
    expect_false(any(tab$HVAC_AVAILABILITY_GATED))
    expect_equal(unique(tab$AIR_CHANGES_PER_HOUR), 1)
    expect_false(anyNA(tab$ROOM_NAME))
    expect_false(anyNA(tab$SCHEDULE_NAME))
    expect_identical(unique(tab$DENSITY_BASIS), "outdoor")
    expect_equal(nrow(ventilation$facts$ventilation_records), 51L)
    expect_equal(
        sum(ventilation$facts$ventilation_records$role == "range_supplement"),
        23L
    )
    expect_null(ventilation$facts$range_controls)
    expect_identical(ventilation$facts$schedule_ids, c(4628L, 4630L, 4643L))
})

test_that("ventilation emits standard density and target-prediction metadata upfront", {
    ep <- eplusr::empty_idf("26.2")
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room 101",
            VOLUME = 120.5,
            OF_ROOM_GROUP = 11L,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 11L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 10L, NAME = "DefaultOutside")
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            SET_T_MIN_SCHEDULE = 30L,
            SET_T_MAX_SCHEDULE = 31L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 22L, 30L, 31L),
            NAME = c("Min", "Max", "Heat", "Cool"),
            TYPE = 4L,
            DATA = I(list(
                destep_test_schedule_blob(rep(0.5, 8760L)),
                destep_test_schedule_blob(rep(10, 8760L)),
                destep_test_schedule_blob(rep(18, 8760L)),
                destep_test_schedule_blob(rep(26, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 100L,
            NAME = ".",
            OF_BUILDING = 1L,
            ROOM_ID = 1L,
            RELA_ROOM_ID = 10L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = 22L,
            VENT_TYPE = 1L,
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    expect_identical(
        names(formals(ventilation__convert)),
        c("dest", "ep", "options", "compile")
    )
    expect_error(
        ventilation__convert(dest, ep, "target_prediction"),
        "destep_opts",
        class = "destep_invalid_options"
    )
    expect_error(
        ventilation__convert(dest, ep, list()),
        "destep_opts"
    )

    opts <- destep_opts(
        ventilation_density = "standard",
        ventilation_control = "target_prediction"
    )
    expect_no_warning(ventilation <- ventilation__convert(dest, ep, opts))
    tab <- ventilation$facts$table
    expect_identical(tab$DENSITY_BASIS, "standard")
    expect_identical(
        tab$RANGE_CONTROL_METHOD,
        "target_state_thirdorder_prediction"
    )
    expect_identical(
        tab$RANGE_CONTROL_FIDELITY,
        "one_zone_step_lag_target_approximation"
    )
    expect_identical(
        ventilation$objects$value$value_chr[
            ventilation$objects$value$field_name == "Density Basis"
        ],
        c("Standard", "Standard")
    )
    expect_identical(
        ventilation$facts$ventilation_records$density_basis,
        c("Standard", "Standard")
    )
    expect_null(ventilation$facts$range_controls)
    expect_identical(tab$ROOM_VOLUME, 120.5)
})

test_that("ventilation__range_controls checks heating > cooling only on active supplement hours and warns", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room",
            OF_ROOM_GROUP = 11L,
            TYPE = 1L,
            VOLUME = 100
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 11L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 10L, NAME = "Outside")
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            SET_T_MIN_SCHEDULE = 30L,
            SET_T_MAX_SCHEDULE = 31L
        )
    )
    # Hours 1..10 have zero supplement (min == max == 0.5) and inverted T (28 > 22);
    # hours 11..8760 have active supplement (0.5 -> 2.0) and valid T (18 <= 26).
    min_ach <- rep(0.5, 8760L)
    max_ach <- c(rep(0.5, 10L), rep(2.0, 8750L))
    heat <- c(rep(28, 10L), rep(18, 8750L))
    cool <- c(rep(22, 10L), rep(26, 8750L))
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 22L, 30L, 31L),
            NAME = c("Minimum", "Maximum", "Heating", "Cooling"),
            TYPE = 4L,
            DATA = I(list(
                destep_test_schedule_blob(min_ach),
                destep_test_schedule_blob(max_ach),
                destep_test_schedule_blob(heat),
                destep_test_schedule_blob(cool)
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 100L,
            NAME = ".",
            OF_BUILDING = 1L,
            ROOM_ID = 1L,
            RELA_ROOM_ID = 10L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = 22L,
            VENT_TYPE = 1L,
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    expect_no_warning(expect_no_error(ventilation__range_controls(dest)))

    # Flip hour 11 (where supplement is active) so heating > cooling: warns
    # structurally instead of aborting.
    heat[[11L]] <- 29
    DBI::dbExecute(
        dest,
        "UPDATE SCHEDULE_YEAR SET DATA = ? WHERE SCHEDULE_ID = 30",
        params = list(list(destep_test_schedule_blob(heat)))
    )
    expect_warning(
        ventilation__range_controls(dest),
        class = "destep_ventilation_temperature_conflict"
    )
})

test_that("ventilation range helpers reuse cached schedule_store__index without re-querying SCHEDULE_YEAR names/IDs", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room 1",
            VOLUME = 50,
            OF_ROOM_GROUP = 11L,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 11L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 10L, NAME = "Outside")
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            SET_T_MIN_SCHEDULE = 30L,
            SET_T_MAX_SCHEDULE = 31L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 22L, 30L, 31L),
            NAME = c("Min", "Max", "Heat", "Cool"),
            TYPE = 4L,
            DATA = I(list(
                destep_test_schedule_blob(rep(0.5, 8760L)),
                destep_test_schedule_blob(rep(5.0, 8760L)),
                destep_test_schedule_blob(rep(18, 8760L)),
                destep_test_schedule_blob(rep(26, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 100L,
            NAME = ".",
            OF_BUILDING = 1L,
            ROOM_ID = 1L,
            RELA_ROOM_ID = 10L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = 22L,
            VENT_TYPE = 1L,
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    # Warm the schedule index cache, then inject a conflicting derived name and
    # negative ID into SCHEDULE_YEAR directly; cached index lookups must ignore
    # the post-cache DB mutation.
    invisible(schedule_store__index(dest))
    DBI::dbExecute(
        dest,
        paste(
            "INSERT INTO SCHEDULE_YEAR (SCHEDULE_ID, NAME, TYPE, DATA)",
            "VALUES (-100, 'DeST Derived Ventilation Range 22 Minus 20', 1, NULL)"
        )
    )

    ctrl <- ventilation__range_controls(dest)
    rows <- ventilation__range_schedule_rows(dest)
    expect_identical(
        ctrl$INCREMENT_SCHEDULE_NAME,
        "DeST Derived Ventilation Range 22 Minus 20"
    )
    expect_identical(rows$SCHEDULE_ID, -1L)
})

test_that("ventilation__convert and ventilation__range_controls share one cached ROOM_RELATION read", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room 1",
            VOLUME = 50,
            OF_ROOM_GROUP = 11L,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_GROUP",
        data.frame(ROOM_GROUP_ID = 11L, IS_AC_ROOM = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 10L, NAME = "Outside")
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            SET_T_MIN_SCHEDULE = 30L,
            SET_T_MAX_SCHEDULE = 31L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(20L, 22L, 30L, 31L),
            NAME = c("Min", "Max", "Heat", "Cool"),
            TYPE = 4L,
            DATA = I(list(
                destep_test_schedule_blob(rep(0.5, 8760L)),
                destep_test_schedule_blob(rep(5.0, 8760L)),
                destep_test_schedule_blob(rep(18, 8760L)),
                destep_test_schedule_blob(rep(26, 8760L))
            ))
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 100L,
            NAME = ".",
            OF_BUILDING = 1L,
            ROOM_ID = 1L,
            RELA_ROOM_ID = 10L,
            VENT_SCHEDULE_ID = 20L,
            VENT_SET_MAX = 22L,
            VENT_TYPE = 1L,
            START_POINT_ID = 0L,
            END_POINT_ID = 0L,
            EXT_PROPERTY = 0L
        )
    )

    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    # Prime the ROOM_RELATION cache, then delete ROOM_RELATION rows on disk:
    # both ventilation__convert() and ventilation__range_controls() must reuse
    # the cached snapshot without re-querying ROOM_RELATION.
    invisible(ventilation__relation_table(dest))
    DBI::dbExecute(dest, "DELETE FROM ROOM_RELATION")

    ep <- eplusr::empty_idf("23.1")
    vent <- suppressWarnings(ventilation__convert(dest, ep, compile = FALSE))
    expect_equal(nrow(vent$facts$ventilation_records), 2L)
    expect_null(vent$facts$range_controls)
})
