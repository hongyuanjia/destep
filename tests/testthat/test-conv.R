test_that("conv__update_names respects table dependencies", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(
            BUILDING_ID = 1L,
            NAME = "Building"
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1:2,
            NAME = c(".", ".")
        )
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = 11:12,
            NAME = c(".", "."),
            OF_ROOM = 1:2,
            TYPE = 0L
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.frame(
            SIDE1 = 11:12,
            SIDE2 = c(NA_integer_, NA_integer_),
            KIND = 1L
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
        "GROUND",
        data.frame(
            GROUND_ID = integer(),
            NAME = character()
        )
    )
    DBI::dbWriteTable(
        dest,
        "SHADING",
        data.frame(
            ID = integer(),
            NAME = character()
        )
    )

    # The caller order is intentionally reversed; dependencies must win.
    conv__update_names(dest, c("SURFACE", "ROOM"))

    expect_equal(DBI::dbReadTable(dest, "ROOM")$NAME, c("Room", "Room 1"))
    expect_equal(
        DBI::dbReadTable(dest, "SURFACE")$NAME,
        c("Room Wall", "Room 1 Wall")
    )
})

test_that("conv__update_names prefixes storeys in multi-building models", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(
            BUILDING_ID = 1:2,
            NAME = c("North Building", "South Building")
        )
    )
    DBI::dbWriteTable(
        dest,
        "STOREY",
        data.frame(
            ID = 11:12,
            NAME = c(".", "."),
            NO = c(0L, 0L),
            OF_BUILDING = 1:2
        )
    )

    conv__update_names(dest, "STOREY")

    expect_equal(
        DBI::dbReadTable(dest, "STOREY")$NAME,
        c("North Building Storey 1", "South Building Storey 1")
    )
})

test_that("to_idf() emits 100% pure-ASCII names and intact EMS on 9.0.1 while preserving UTF-8 on modern targets", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    # Disable windows and moisture so both 9.0.1 and 23.1.0 are eligible, and
    # inject Chinese names across BUILDING, ENVIRONMENT, ROOM, SCHEDULE_YEAR,
    # SYS_MATERIAL, SYS_OUTWALL, and ROOM_RELATION plus physical HVAC + supply-RH EMS.
    DBI::dbExecute(src, "DELETE FROM WINDOW")
    DBI::dbExecute(
        src,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON = 0, E_MAX_HUM = 0, E_MIN_HUM = 0"
    )
    DBI::dbExecute(src, "UPDATE BUILDING SET NAME = '\u529e\u516c\u697cA'")
    DBI::dbExecute(
        src,
        "UPDATE ENVIRONMENT SET NAME = '\u91cd\u5e86\u6c14\u8c61'"
    )
    DBI::dbExecute(
        src,
        "UPDATE SYS_OUTWALL SET CNAME = '\u5916\u5899\u6784\u9020' || CAST(STRUCT_ID AS TEXT)"
    )
    DBI::dbExecute(
        src,
        "UPDATE SYS_MATERIAL SET CNAME = '\u6750\u6599' || CAST(MATERIAL_ID AS TEXT)"
    )
    if (db_has_rows(src, "ROOM_RELATION")) {
        first_rr <- DBI::dbGetQuery(
            src,
            "SELECT ID FROM ROOM_RELATION ORDER BY ID LIMIT 1"
        )$ID[[1L]]
        DBI::dbExecute(
            src,
            sprintf(
                "UPDATE ROOM_RELATION SET NAME = '\u5916\u7a97\u901a\u98ce' WHERE ID = %d",
                first_rr
            )
        )
    }

    first_ac <- DBI::dbGetQuery(
        src,
        "SELECT R.ID AS ROOM_ID, R.OF_ROOM_GROUP, R.VOLUME FROM ROOM R JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID WHERE G.IS_AC_ROOM <> 0 ORDER BY R.ID LIMIT 1"
    )
    expect_equal(nrow(first_ac), 1L)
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
    new_sids <- as.integer(max_sid + 1:8)
    sched_rows <- data.frame(
        SCHEDULE_ID = new_sids,
        NAME = c(
            "\u9001\u98ce\u6e29\u5ea6\u4e0b\u9650",
            "\u9001\u98ce\u6e29\u5ea6\u4e0a\u9650",
            "\u51b7\u6c34\u65f6\u95f4\u8868",
            "\u70ed\u6c34\u65f6\u95f4\u8868",
            "\u623f\u95f4\u6e7f\u5ea6\u4e0b\u9650",
            "\u623f\u95f4\u6e7f\u5ea6\u4e0a\u9650",
            "\u9001\u98ce\u6e7f\u5ea6\u4e0b\u9650",
            "\u9001\u98ce\u6e7f\u5ea6\u4e0a\u9650"
        ),
        TYPE = rep(4L, 8L),
        DATA = I(list(
            destep_test_schedule_blob(rep(14, 8760L)),
            destep_test_schedule_blob(rep(32, 8760L)),
            destep_test_schedule_blob(rep(7, 8760L)),
            destep_test_schedule_blob(rep(60, 8760L)),
            destep_test_schedule_blob(rep(0.4, 8760L)),
            destep_test_schedule_blob(rep(0.6, 8760L)),
            destep_test_schedule_blob(rep(0.25, 8760L)),
            destep_test_schedule_blob(rep(1, 8760L))
        ))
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
            new_sids[[7L]],
            new_sids[[8L]]
        ),
        DATA_DOUBLE = rep(0, 5L),
        DATA_STRING = rep(NA_character_, 5L),
        DATA_BIN = I(vector("list", 5L))
    )
    DBI::dbWriteTable(src, "EXT_PROPERTY", ext_rows, append = TRUE)

    DBI::dbExecute(src, "DELETE FROM AC_SYS")
    DBI::dbExecute(src, "DELETE FROM AHU")
    supply_m3_h <- first_ac$VOLUME[[1L]] * 6
    ac_row <- data.frame(
        AC_SYS_ID = 1L,
        NAME = "\u5168\u7a7a\u6c14\u7cfb\u7edf",
        OF_STOREY = 1L,
        OF_BUILDING = 1L,
        SUPPLY_T_MIN = new_sids[[1L]],
        SUPPLY_T_MAX = new_sids[[2L]],
        WATER_TYPE = 2L,
        AC_SYS_TYPE = 0L,
        FRESH_AIR_TYPE = 1L,
        MIN_FRESH_AIR_RATIO = 0.2,
        MAX_FRESH_AIR_RATIO = 0.5,
        MIN_FRESH_AIR_VOLUME = supply_m3_h * 0.2,
        MAX_FRESH_AIR_VOLUME = supply_m3_h * 0.5,
        SUPPLY_STATE_FLAG = 0L,
        USER_DEF_SUPPLY_T = 0L,
        USER_DEF_SUPPLY_D = 0L,
        FRESH_AIR_OUTSIDE = 0L,
        VIEW_COOL_LOAD = 0L,
        VIEW_HEAT_LOAD = 0L,
        VIEW_HUMI_LOAD = 0L,
        VIEW_FLOW = 0L,
        VIEW_FRESH_AIR_RATIO = 0L,
        X = 0,
        Y = 0,
        Z = 0,
        EXT_PROPERTY = p[[4L]]
    )
    DBI::dbWriteTable(src, "AC_SYS", ac_row, append = TRUE)
    ahu_row <- data.frame(
        AHU_ID = 1L,
        NAME = "\u7ec4\u5408\u5f0f\u7a7a\u8c03\u673a\u7ec4",
        OF_AC_SYS = 1L,
        TYPE = 0L,
        COOLING_COIL = 1L,
        COIL_TYPE = 0L,
        COIL_NUM = 0L,
        SPRAYER = 0L,
        HEATER = 0L,
        HUMIDIFIER = 2L,
        REHEAT_TYPE = 0L,
        HEAT_RECOVER = 0L,
        MIN_T_EX_COEF = 0,
        MAX_T_EX_COEF = 0,
        MIN_D_EX_COEF = 0,
        MAX_D_EX_COEF = 0,
        SECOND_AIR = 0L,
        MIN_SECOND_AIR_RATIO = 0,
        MAX_SECOND_AIR_RATIO = 0,
        FAN = 0L,
        AHURES = 0L,
        EXT_PROPERTY = p[[1L]]
    )
    DBI::dbWriteTable(src, "AHU", ahu_row, append = TRUE)

    # Persist to an on-disk SQLite file so attach_temp materialization and disk
    # immutability (MD5) are verified end-to-end on 9.0.1.
    sql_file <- tempfile(fileext = ".sqlite")
    on.exit(unlink(sql_file), add = TRUE)
    disk_con <- DBI::dbConnect(RSQLite::SQLite(), sql_file)
    RSQLite::sqliteCopyDatabase(src, disk_con)
    DBI::dbDisconnect(disk_con)
    md5_before <- unname(tools::md5sum(sql_file))

    # Also create an unconditioned disk copy so hvac = "auto" resolves to "none".
    sql_none <- tempfile(fileext = ".sqlite")
    on.exit(unlink(sql_none), add = TRUE)
    none_con <- DBI::dbConnect(RSQLite::SQLite(), sql_none)
    RSQLite::sqliteCopyDatabase(src, none_con)
    DBI::dbExecute(
        none_con,
        "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0, OF_AC_SYS = 0"
    )
    DBI::dbDisconnect(none_con)
    md5_none_before <- unname(tools::md5sum(sql_none))

    ep_none <- suppressWarnings(to_idf(
        sql_none,
        ver = "9.0.1",
        options = destep_opts(hvac = "auto")
    ))
    expect_true(ep_none$is_valid(level = "final"))
    expect_identical(destep_audit(ep_none)$hvac$resolved, "none")
    expect_false(any(grepl(
        "[^\\x01-\\x7f]",
        unlist(ep_none$object_name(), use.names = FALSE),
        perl = TRUE
    )))
    expect_identical(unname(tools::md5sum(sql_none)), md5_none_before)

    for (hvac_mode in c("ideal_loads", "physical")) {
        ep_901 <- suppressWarnings(to_idf(
            sql_file,
            ver = "9.0.1",
            options = destep_opts(hvac = hvac_mode)
        ))
        expect_true(ep_901$is_valid(level = "final"), info = hvac_mode)
        expect_identical(
            destep_audit(ep_901)$hvac$resolved,
            hvac_mode,
            info = hvac_mode
        )
        all_names <- unlist(ep_901$object_name(), use.names = FALSE)
        expect_false(
            any(grepl("[^\\x01-\\x7f]", all_names, perl = TRUE)),
            info = hvac_mode
        )
        if (hvac_mode == "physical") {
            sensors <- ep_901$to_table(
                class = "EnergyManagementSystem:Sensor",
                wide = TRUE,
                string_value = TRUE
            )
            rh_sensor <- sensors[sensors$Name == "DeST_Supply_RH_1_RH", ]
            expect_equal(nrow(rh_sensor), 1L)
            expected_sched <- sprintf("DeST Schedule Year %d", new_sids[[7L]])
            expect_identical(
                rh_sensor[["Output:Variable or Output:Meter Index Key Name"]],
                expected_sched
            )
            expect_true(
                expected_sched %in%
                    ep_901$object_name(
                        class = "Schedule:Compact",
                        simplify = TRUE
                    )
            )
        }
    }
    expect_identical(unname(tools::md5sum(sql_file)), md5_before)

    # Modern (> 9.0.1) targets preserve UTF-8 source names intact.
    ep_modern <- suppressWarnings(to_idf(
        sql_file,
        ver = "23.1.0",
        options = destep_opts(hvac = "physical")
    ))
    expect_true(ep_modern$is_valid(level = "final"))
    expect_identical(
        ep_modern$object_name(class = "Building", simplify = TRUE),
        "\u529e\u516c\u697cA"
    )
    expect_true(
        "\u529e\u516c\u5ba41" %in%
            ep_modern$object_name(class = "Zone", simplify = TRUE)
    )
    expect_identical(unname(tools::md5sum(sql_file)), md5_before)
})

test_that("to_idf() works", {
    skip_on_cran()
    eplusr::use_idd(23.1, "auto")
    ep <- eplusr::empty_idf(23.1)

    path <- ensure_dest_test_file()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    # can insert a comment about the original DeST version in `Version` comment
    expect_equal(
        conv__version_comment(dest, ep)$object$comment[[1]],
        "Converted from DeST v2.6"
    )

    # can update all necessary names before conversion
    conv__update_names(dest)
    expect_equal(DBI::dbReadTable(dest, "STOREY")$NAME, paste("Storey", 1:3))
    expect_true(any(grepl(
        "3-N-1 Wall",
        DBI::dbReadTable(dest, "SURFACE")$NAME
    )))
    expect_true(any(grepl(
        "DefaultOutside Wall",
        DBI::dbReadTable(dest, "SURFACE")$NAME
    )))
    expect_true(any(grepl(
        "DefaultGround Floor",
        DBI::dbReadTable(dest, "SURFACE")$NAME
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_OUTWALL")$CNAME,
        "ExtWall - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_INWALL")$CNAME,
        "IntWall - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_ROOF")$CNAME,
        "Roof - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_GROUNDFLOOR")$CNAME,
        "GroundFloor - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_MIDDLEFLOOR")$CNAME,
        "Ceiling - "
    )))

    # can convert 'Building'
    expect_true(conv__is_result(bld <- building__convert(dest, ep)))
    expect_named(bld$objects, c("object", "value"))
    expect_s3_class(bld$facts$table, "data.table")
    # can specify which building to extract
    expect_error(building__convert(dest, ep, TRUE), "integer or character")
    expect_equal(
        building__convert(dest, ep, 1),
        building__convert(dest, ep, "国管局1#")
    )

    # can convert 'Site:Location'
    expect_true(conv__is_result(loc <- site__convert_location(dest, ep)))
    expect_named(loc$objects, c("object", "value"))
    expect_s3_class(loc$facts$table, "data.table")
    expect_equal(loc$objects$value$value_chr[[1L]], "DefaultEnvironment")

    # can convert 'Zone', 'ZoneList', 'ZoneGroup'
    expect_true(conv__is_result(zn <- zone__convert(dest, ep)))
    expect_named(zn$objects, c("object", "value"))
    expect_equal(
        unique(zn$objects$object$class_name),
        c("Zone", "ZoneList", "ZoneGroup")
    )
    expect_s3_class(zn$facts$table, "data.table")

    # can convert 'Material', 'Construction'
    expect_true(conv__is_result(const <- const__convert(dest, ep)))
    expect_named(const$objects, c("object", "value"))
    # SC-derived N2 glazing replaces the former SimpleGlazing fallback in the
    # real fixture; construction order does not affect this object-class check.
    expect_setequal(
        unique(const$objects$object$class_name),
        c(
            "Material",
            "WindowMaterial:Glazing",
            "Construction",
            "Table:IndependentVariable",
            "Table:IndependentVariableList",
            "Table:Lookup"
        )
    )
    expect_s3_class(const$facts$table, "data.table")

    # can convert 'BuildingSurface:Detailed'
    expect_true(conv__is_result(surface <- surface__convert(dest, ep)))
    expect_named(surface$objects, c("object", "value"))
    expect_setequal(
        unique(surface$objects$object$class_name),
        c("BuildingSurface:Detailed", "SurfaceProperty:ConvectionCoefficients")
    )
    expect_s3_class(surface$facts$table, "data.table")

    # Preserve the exact source value so the integration assertion covers the
    # Access/SQLite numeric representation instead of a rounded decimal.
    expected_ground_reflectance <- as.numeric(
        DBI::dbGetQuery(
            dest,
            "SELECT GROUND_REFLECT_COEF FROM ENVIRONMENT"
        )$GROUND_REFLECT_COEF
    )

    # can convert a DeST model to a valid EnergyPlus model
    warnings <- character()
    idf <- withCallingHandlers(
        to_idf(dest, 23.1),
        warning = function(condition) {
            warnings <<- c(warnings, conditionMessage(condition))
            invokeRestart("muffleWarning")
        }
    )
    expect_true(any(grepl(
        "nominal SimpleGlazing K/SC approximation",
        warnings,
        fixed = TRUE
    )))
    expect_s3_class(idf, "Idf")
    expect_true(nrow(destep_audit(idf)$windows) > 0L)
    expect_false("window_optics" %in% names(destep_audit(idf)$options))
    expect_true("Table:Lookup" %in% idf$to_table()$class)
    expect_true(idf$is_valid())
    saved <- tempfile(fileext = ".idf")
    idf$save(saved)
    saved_lines <- readLines(saved, warn = FALSE)
    expect_true(any(grepl(
        "DeST TYPE=35;",
        saved_lines,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "Saved LIGHT_TRANS_RATIO=0.78 and LIGHT_REFLECT_RATIO=0.8 are not used",
        saved_lines,
        fixed = TRUE
    )))
    # Request the raw field table because eplusr versions differ in the default
    # shape returned by `$to_table()` for a one-object class.
    run_period <- idf$to_table(class = "RunPeriod", all = TRUE)
    expect_equal(run_period$value[run_period$field == "Name"], "Annual")
    expect_equal(
        run_period$value[
            run_period$field == "Day of Week for Start Day"
        ],
        "Monday"
    )
    timestep <- idf$to_table(class = "Timestep", all = TRUE)
    expect_equal(
        timestep$value[
            timestep$field == "Number of Timesteps per Hour"
        ],
        "12"
    )
    ground_reflectance <- idf$to_table(
        class = "Site:GroundReflectance",
        all = TRUE
    )
    expect_equal(
        as.numeric(ground_reflectance$value[
            grepl(
                "Ground Reflectance",
                ground_reflectance$field,
                fixed = TRUE
            )
        ]),
        rep(expected_ground_reflectance, 12L)
    )
    geometry_rules <- idf$to_table(class = "GlobalGeometryRules", all = TRUE)
    expect_equal(
        geometry_rules$value[
            geometry_rules$field == "Coordinate System"
        ],
        "Relative"
    )
    zone_geometry <- idf$to_table(class = "Zone", all = TRUE)
    expect_true(all(
        zone_geometry$value[
            zone_geometry$field %in%
                c(
                    "Direction of Relative North",
                    "X Origin",
                    "Y Origin",
                    "Z Origin"
                )
        ] ==
            0
    ))

    validity <- idf$validate()
    issue_count <- vapply(
        validity,
        function(issue) {
            if (is.data.frame(issue)) nrow(issue) else length(issue)
        },
        integer(1)
    )
    expect_equal(
        issue_count,
        setNames(rep(0L, length(issue_count)), names(issue_count))
    )
})

# Append a named hourly source schedule to a disposable complete model. Reuse
# its schema so the test exercises the public converter without internal mocks.
controls_test__schedule <- function(dest, id, name, values, type = 4L) {
    row <- DBI::dbGetQuery(dest, "SELECT * FROM SCHEDULE_YEAR LIMIT 1")
    row$SCHEDULE_ID <- id
    row$NAME <- name
    row$TYPE <- type
    row$DATA <- I(list(destep_test_schedule_blob(values)))
    DBI::dbAppendTable(dest, "SCHEDULE_YEAR", row)
    invisible(id)
}

# Read emitted hourly values through the public IDF table interface, using an
# independent Compact interpreter or the referenced CSV column as appropriate.
controls_test__values <- function(idf, schedule_name) {
    fields <- idf$to_table()
    row <- fields[fields$name == schedule_name, ]
    if (unique(row$class) == "Schedule:Constant") {
        return(rep(as.numeric(row$value[row$field == "Hourly Value"]), 8760L))
    }
    if (unique(row$class) == "Schedule:Compact") {
        return(destep_test_expand_compact(row$value))
    }
    path <- row$value[row$field == "File Name"]
    column <- as.integer(row$value[row$field == "Column Number"])
    read.csv(path, header = FALSE)[[column]]
}

test_that("public temperature diagnostics respect each availability schedule", {
    skip_on_cran()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    # Isolate temperature controls from the separate ventilation temperature
    # band. Three room types share a crossing pair but have distinct on-hours.
    DBI::dbExecute(dest, "UPDATE ROOM_RELATION SET VENT_TYPE = 0")
    DBI::dbExecute(dest, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 1")
    heating <- replace(rep(18, 8760), c(2L, 3L, 4L), 28)
    cooling <- rep(26, 8760)
    profiles <- list(
        heating,
        cooling,
        replace(rep(0, 8760), 3L, 1),
        replace(rep(0, 8760), 4L, 1),
        rep(0, 8760)
    )
    for (i in seq_along(profiles)) {
        controls_test__schedule(
            dest,
            900000L + i,
            paste("Control test", i),
            profiles[[i]],
            if (i > 2L) 2L else 4L
        )
    }
    types <- DBI::dbGetQuery(
        dest,
        "SELECT DISTINCT TYPE FROM ROOM ORDER BY TYPE LIMIT 2"
    )$TYPE
    expect_length(types, 2L)
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET SET_T_MIN_SCHEDULE = 900001,",
            "SET_T_MAX_SCHEDULE = 900002, AC_SCHEDULE_ID = 900005"
        )
    )
    for (i in seq_along(types)) {
        DBI::dbExecute(
            dest,
            "UPDATE ROOM_TYPE_DATA SET AC_SCHEDULE_ID = ? WHERE ID = ?",
            params = list(900002L + i, types[[i]])
        )
    }
    tables <- DBI::dbListTables(dest)
    before <- lapply(tables, DBI::dbReadTable, conn = dest)
    # Both Compact and File clamp conflicting thermostat heating hours in a
    # dedicated derived schedule copy while leaving the source DB untouched.
    repaired_name <- "Control test 1 (clamped to C900002)"
    for (format in c("compact", "file")) {
        seen <- NULL
        idf <- withCallingHandlers(
            to_idf(
                dest,
                23.1,
                options = destep_opts(
                    hvac = "ideal_loads",
                    schedule_format = format,
                    schedule_directory = if (format == "file") {
                        withr::local_tempdir()
                    } else {
                        NULL
                    }
                )
            ),
            warning = function(w) {
                if (inherits(w, "destep_thermostat_conflict")) {
                    seen <<- w
                }
                invokeRestart("muffleWarning")
            }
        )
        expect_s3_class(seen, "destep_thermostat_conflict")
        conflicts <- seen$conflicts
        expect_equal(nrow(conflicts), 3L)
        ord <- match(c(900003L, 900004L, 900005L), conflicts$AC_SCHEDULE_ID)
        expect_false(anyNA(ord))
        conflicts_ord <- conflicts[ord]
        expect_equal(conflicts_ord$HOURS, c(3L, 3L, 3L))
        expect_equal(conflicts_ord$ACTIVE_HOURS, c(1L, 1L, 0L))
        expect_equal(conflicts_ord$FIRST_HOUR_INDEX, c(2L, 3L, 1L))
        expect_identical(
            conflicts_ord$REPAIRED_SCHEDULE_NAME,
            rep(repaired_name, 3L)
        )
        for (i in seq_along(types)) {
            expected <- DBI::dbGetQuery(
                dest,
                "SELECT ID FROM ROOM WHERE TYPE = ? ORDER BY ID",
                params = list(types[[i]])
            )$ID
            expect_equal(conflicts_ord$ROOM_IDS[[i]], expected)
        }
        expect_identical(
            destep_audit(idf)$schedules$temperature_conflicts,
            conflicts
        )
        expect_true(idf$is_valid(level = "final"))

        # Clamped schedule replaces raw heating setpoint on every DualSetpoint.
        ds <- idf$to_table(
            class = "ThermostatSetpoint:DualSetpoint",
            wide = TRUE
        )
        expect_true(all(
            ds[["Heating Setpoint Temperature Schedule Name"]] == repaired_name
        ))
        expect_equal(
            controls_test__values(idf, repaired_name),
            pmin(heating, cooling)
        )
        # Raw heating schedule is not emitted when no other consumer uses it.
        sched_class <- if (format == "compact") {
            "Schedule:Compact"
        } else {
            "Schedule:File"
        }
        expect_false(
            "Control test 1" %in% idf$object_name(sched_class)[[1L]]
        )
        for (i in 2:5) {
            expect_equal(
                controls_test__values(idf, paste("Control test", i)),
                profiles[[i]]
            )
        }
        expect_identical(lapply(tables, DBI::dbReadTable, conn = dest), before)
    }

    # When no room is air-conditioned (IS_AC_ROOM = 0), no thermostats or
    # clamped heating schedules are emitted.
    DBI::dbExecute(dest, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0")
    seen_uncond <- FALSE
    idf_uncond <- withCallingHandlers(
        to_idf(dest, 23.1, options = destep_opts(hvac = "ideal_loads")),
        warning = function(w) {
            if (inherits(w, "destep_thermostat_conflict")) {
                seen_uncond <<- TRUE
            }
            invokeRestart("muffleWarning")
        }
    )
    expect_false(seen_uncond)
    expect_equal(
        nrow(destep_audit(idf_uncond)$schedules$temperature_conflicts),
        0L
    )
    expect_false(
        repaired_name %in% idf_uncond$object_name("Schedule:Compact")[[1L]]
    )
    DBI::dbExecute(dest, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 1")

    # When another consumer (e.g. ventilation) references the raw heating
    # schedule ID, both the unmodified original and clamped copy coexist.
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_RELATION SET VENT_TYPE = 0, VENT_SCHEDULE_ID = 900001",
            "WHERE ID = (SELECT MIN(ID) FROM ROOM_RELATION)"
        )
    )
    idf_shared <- suppressWarnings(to_idf(
        dest,
        23.1,
        options = destep_opts(hvac = "ideal_loads")
    ))
    expect_true(idf_shared$is_valid(level = "final"))
    expect_equal(controls_test__values(idf_shared, "Control test 1"), heating)
    expect_equal(
        controls_test__values(idf_shared, repaired_name),
        pmin(heating, cooling)
    )
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_RELATION SET VENT_SCHEDULE_ID = 0 WHERE VENT_SCHEDULE_ID = 900001"
    )

    # Works with storey_multiplier = "expand" and thermostat_tolerance = "dest_startup".
    idf_exp <- suppressWarnings(to_idf(
        dest,
        26.1,
        options = destep_opts(
            hvac = "ideal_loads",
            storey_multiplier = "expand",
            thermostat_tolerance = "dest_startup"
        )
    ))
    expect_true(idf_exp$is_valid(level = "final"))
    ds_exp <- idf_exp$to_table(
        class = "ThermostatSetpoint:DualSetpoint",
        wide = TRUE
    )
    expect_true(all(
        ds_exp[["Heating Setpoint Temperature Schedule Name"]] == repaired_name
    ))
    # An unresolved availability ID remains an owning-control error, rather
    # than being interpreted as a permanently disabled schedule.
    DBI::dbExecute(dest, "UPDATE ROOM_TYPE_DATA SET AC_SCHEDULE_ID=-987654321")
    invalid <- lapply(tables, DBI::dbReadTable, conn = dest)
    expect_error(
        suppressWarnings(to_idf(
            dest,
            23.1,
            options = destep_opts(hvac = "ideal_loads")
        )),
        "ideal-loads schedule.*AC_SCHEDULE_ID=-987654321"
    )
    expect_identical(lapply(tables, DBI::dbReadTable, conn = dest), invalid)
})

test_that("public conversion preserves gain totals and reports omitted shares", {
    skip_on_cran()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    controls_test__schedule(
        dest,
        900010L,
        "Gain test profile",
        rep(c(0, 0.5, 1), 2920L),
        1L
    )
    mode <- DBI::dbGetQuery(dest, "SELECT * FROM DIST_MODE LIMIT 1")
    mode$DIST_MODE_ID <- 900020L
    mode$DIST_AIR <- 0.5
    mode$DIST_AROUND <- 0.25
    mode$DIST_FLOOR <- 0.05
    mode$DIST_ROOF <- 0.2
    DBI::dbAppendTable(dest, "DIST_MODE", mode)
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET",
            "O_MINNUMBER=1, O_MAXNUMBER=3, O_PER_AREA=0, O_HEAT_PER_PERSON=60,",
            "O_DAMP_PER_PERSON=0, O_SCHEDULE=900010, O_DIST_MODE=900020,",
            "L_MINPOWER=10, L_MAXPOWER=30, L_PER_AREA=0, L_HEAT_RATE=0.9,",
            "L_SCHEDULE=900010, L_DIST_MODE=900020,",
            "E_MINPOWER=20, E_MAXPOWER=60, E_PER_AREA=0,",
            "E_SCHEDULE=900010, E_DIST_MODE=900020"
        )
    )
    tables <- DBI::dbListTables(dest)
    before <- lapply(tables, DBI::dbReadTable, conn = dest)
    seen <- NULL
    idf <- withCallingHandlers(
        to_idf(dest, 23.1, options = destep_opts(hvac = "ideal_loads")),
        warning = function(w) {
            if (inherits(w, "destep_unsupported_gain_distribution")) {
                seen <<- w
            }
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(seen, "destep_unsupported_gain_distribution")
    expect_equal(seen$distributions$GAIN_TYPE, c("E", "L", "O"))
    expect_equal(seen$distributions$DIST_MODE_ID, rep(900020L, 3L))
    expect_equal(seen$distributions$DIST_FLOOR, rep(0.05, 3L))
    tab <- idf$to_table()
    zone <- tab$value[tab$class == "Zone" & tab$field == "Name"][[1L]]
    # Independent worked example: at fractions 0, 0.5 and 1, the nominal
    # sensible gains are 60/120/180 W, 9/18/27 W and 20/40/60 W.
    totals <- matrix(0, nrow = 3L, ncol = 3L)
    classes <- c("People", "Lights", "ElectricEquipment", "OtherEquipment")
    for (object_class in classes) {
        target <- tab[tab$class == object_class, ]
        names <- unique(target$name[
            grepl("^Zone or ZoneList", target$field) & target$value == zone
        ])
        if (object_class == "OtherEquipment") {
            names <- names[grepl("Heat Ratio Correction$", names)]
        }
        for (object_name in names) {
            fields <- target[target$name == object_name, ]
            schedule_field <- if (object_class == "People") {
                "Number of People Schedule Name"
            } else {
                "Schedule Name"
            }
            schedule <- fields$value[fields$field == schedule_field]
            level_field <- switch(
                object_class,
                People = "Number of People",
                Lights = "Lighting Level",
                "Design Level"
            )
            watts <- as.numeric(fields$value[fields$field == level_field])
            if (object_class == "People") {
                activity <- fields$value[
                    fields$field == "Activity Level Schedule Name"
                ]
                watts <- watts * controls_test__values(idf, activity)[1:3]
            }
            column <- match(
                object_class,
                c("People", "Lights", "ElectricEquipment")
            )
            if (object_class == "OtherEquipment") {
                column <- 2L
            }
            totals[, column] <- totals[, column] +
                watts * controls_test__values(idf, schedule)[1:3]
            expect_equal(
                as.numeric(fields$value[fields$field == "Fraction Radiant"]),
                0.5
            )
        }
    }
    expect_equal(totals[, 1L], c(60, 120, 180))
    expect_equal(totals[, 2L], c(9, 18, 27), tolerance = 1e-6)
    expect_equal(totals[, 3L], c(20, 40, 60))
    expect_true(idf$is_valid(level = "final"))
    expect_identical(lapply(tables, DBI::dbReadTable, conn = dest), before)
    # Dangling active references must identify the source rather than silently
    # dropping the equipment gain or inserting an assumed distribution.
    DBI::dbExecute(dest, "UPDATE ROOM_TYPE_DATA SET E_DIST_MODE = -987654321")
    expect_error(
        suppressWarnings(to_idf(
            dest,
            23.1,
            options = destep_opts(hvac = "ideal_loads")
        )),
        "equipment reference.*DIST_MODE=-987654321"
    )
})

test_that("public ventilation respects room flags independently of availability", {
    skip_on_cran()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    controls_test__schedule(dest, 900030L, "AC test off", rep(0, 8760), 2L)
    DBI::dbExecute(dest, "UPDATE ROOM_TYPE_DATA SET AC_SCHEDULE_ID=900030")
    idf <- suppressWarnings(to_idf(
        dest,
        23.1,
        options = destep_opts(hvac = "ideal_loads")
    ))
    # This existing fixture has 28 outdoor minima and 23 AC-enabled ranges.
    # All availability values are zero; the 23 ranges must still be present.
    expect_equal(idf$object_num("ZoneVentilation:DesignFlowRate"), 51L)
    expect_equal(controls_test__values(idf, "通风全0.5"), rep(0.5, 8760))
    expect_equal(controls_test__values(idf, "AC test off"), rep(0, 8760))
    DBI::dbExecute(dest, "UPDATE ROOM_GROUP SET IS_AC_ROOM=0")
    non_ac <- suppressWarnings(to_idf(
        dest,
        23.1,
        options = destep_opts(hvac = "ideal_loads")
    ))
    expect_equal(non_ac$object_num("ZoneVentilation:DesignFlowRate"), 28L)
    expect_equal(controls_test__values(non_ac, "通风全0.5"), rep(0.5, 8760))
    tab <- non_ac$to_table(class = "ZoneVentilation:DesignFlowRate")
    expect_true(all(
        as.numeric(tab$value[tab$field == "Air Changes per Hour"]) == 1
    ))
    expect_false(any(grepl("Documented Range Supplement", tab$name)))
    expect_true(non_ac$is_valid(level = "final"))
    # Non-AC minimum ventilation does not consume the maximum reference or
    # the outside-temperature band, even when those unused controls conflict.
    controls_test__schedule(dest, 900031L, "Unused heating", rep(28, 8760))
    controls_test__schedule(dest, 900032L, "Unused cooling", rep(26, 8760))
    DBI::dbExecute(dest, "UPDATE ROOM_RELATION SET VENT_SET_MAX=-987654321")
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET SET_T_MIN_SCHEDULE=900031,",
            "SET_T_MAX_SCHEDULE=900032"
        )
    )
    minimum_only <- suppressWarnings(to_idf(
        dest,
        23.1,
        options = destep_opts(hvac = "ideal_loads")
    ))
    expect_equal(minimum_only$object_num("ZoneVentilation:DesignFlowRate"), 28L)
    expect_true(minimum_only$is_valid(level = "final"))
    DBI::dbExecute(dest, "UPDATE ROOM SET OF_ROOM_GROUP=-987654321")
    expect_error(
        suppressWarnings(to_idf(
            dest,
            23.1,
            options = destep_opts(hvac = "ideal_loads")
        )),
        "Cannot resolve documented ventilation-range inputs.*ROOM_RELATION ID"
    )
})

test_that("public conversion preserves the envelope independently of multipliers", {
    skip_on_cran()

    source <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(source), add = TRUE)
    tables <- DBI::dbListTables(source)
    before <- lapply(tables, DBI::dbReadTable, conn = source)
    source_path <- DBI::dbGetInfo(source)$dbname
    source_hash <- tools::md5sum(source_path)

    # A controlled source copy changes only multiplicities. Representative
    # surfaces, openings and thermal properties must not depend on that weight.
    unit <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(unit), add = TRUE)
    RSQLite::sqliteCopyDatabase(source, unit)
    DBI::dbExecute(unit, "UPDATE STOREY SET MULTIPLE = 1")
    converted <- suppressWarnings(to_idf(
        source,
        23.1,
        options = destep_opts(hvac = "ideal_loads")
    ))
    unweighted <- suppressWarnings(to_idf(
        unit,
        23.1,
        options = destep_opts(hvac = "ideal_loads")
    ))

    expect_true(converted$is_valid(level = "final"))
    expect_true(unweighted$is_valid(level = "final"))
    # Object identifiers are allocation details; compare saved field values
    # ordered by public object name and field index instead.
    for (class in c(
        "BuildingSurface:Detailed",
        "FenestrationSurface:Detailed",
        "Construction",
        "Material",
        "Material:NoMass",
        "SurfaceProperty:ConvectionCoefficients"
    )) {
        expect_equal(
            converted$object_num(class),
            unweighted$object_num(class),
            info = class
        )
        if (converted$object_num(class) == 0L) {
            next
        }
        actual <- converted$to_table(class = class)
        expected <- unweighted$to_table(class = class)
        fields <- setdiff(names(actual), "id")
        actual <- actual[, fields, with = FALSE]
        expected <- expected[, fields, with = FALSE]
        data.table::setorderv(actual, c("name", "index"))
        data.table::setorderv(expected, c("name", "index"))
        expect_equal(actual, expected, info = class)
    }

    pairs <- destep_audit(converted)$surface_boundaries
    expect_s3_class(pairs, "data.table")
    expect_gt(nrow(pairs), 0L)
    expect_true(all(pairs$multiplier != pairs$peer_multiplier))
    expect_equal(
        nrow(destep_audit(unweighted)$surface_boundaries),
        0L
    )
    expect_identical(DBI::dbListTables(source), tables)
    expect_identical(lapply(tables, DBI::dbReadTable, conn = source), before)
    expect_identical(tools::md5sum(source_path), source_hash)
})

test_that("public conversion identifies missing enclosure references without mutation", {
    skip_on_cran()
    source <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(source), add = TRUE)
    source_path <- DBI::dbGetInfo(source)$dbname
    source_hash <- tools::md5sum(source_path)
    enclosure <- DBI::dbGetQuery(
        source,
        "SELECT MIN(ID) AS ID FROM MAIN_ENCLOSURE WHERE KIND = 2"
    )$ID
    expect_length(enclosure, 1L)

    # Each disposable input removes exactly one required source reference.
    # Observe the public diagnostic and every caller table after the failure.
    for (field in c("SIDE1", "SIDE2", "MIDDLE_PLANE")) {
        work <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        tryCatch(
            {
                RSQLite::sqliteCopyDatabase(source, work)
                DBI::dbExecute(
                    work,
                    sprintf(
                        "UPDATE MAIN_ENCLOSURE SET %s = -987654321 WHERE ID = %d",
                        field,
                        enclosure
                    )
                )
                tables <- DBI::dbListTables(work)
                before <- lapply(tables, DBI::dbReadTable, conn = work)
                expect_error(
                    suppressWarnings(to_idf(
                        work,
                        23.1,
                        options = destep_opts(hvac = "ideal_loads")
                    )),
                    sprintf("MAIN_ENCLOSURE %d.*%s", enclosure, field),
                    class = "destep_invalid_surface_references"
                )
                expect_identical(DBI::dbListTables(work), tables)
                expect_identical(
                    lapply(tables, DBI::dbReadTable, conn = work),
                    before
                )
            },
            finally = DBI::dbDisconnect(work)
        )
    }
    expect_identical(tools::md5sum(source_path), source_hash)
})

test_that("conv__source_tables() and conv__mutable_tables() gate SCHEDULE_YEAR copy cleanly", {
    src_tables <- conv__source_tables()
    expect_false(anyDuplicated(src_tables) > 0L)
    expect_true(all(conv__used_name_tables() %in% src_tables))
    expect_true(all(conv__mutable_tables() %in% src_tables))
    expect_true("SCHEDULE_YEAR" %in% conv__mutable_tables())

    # Clean SCHEDULE_YEAR names skip materializing SCHEDULE_YEAR in TEMP.
    clean <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(clean), add = TRUE)
    DBI::dbWriteTable(
        clean,
        "SCHEDULE_YEAR",
        data.frame(SCHEDULE_ID = 1:2, NAME = c("Sched A", "Sched B"))
    )
    expect_false("SCHEDULE_YEAR" %in% conv__mutable_tables(clean))
    expect_false(
        "SCHEDULE_YEAR" %in% conv__mutable_tables(clean, ascii_only = TRUE)
    )

    # NULL, '.', or duplicate SCHEDULE_YEAR names keep SCHEDULE_YEAR mutable.
    for (bad_names in list(
        c("Sched A", NA_character_),
        c("Sched A", "."),
        c("Dup", "Dup")
    )) {
        dirty <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        DBI::dbWriteTable(
            dirty,
            "SCHEDULE_YEAR",
            data.frame(SCHEDULE_ID = 1:2, NAME = bad_names)
        )
        expect_true("SCHEDULE_YEAR" %in% conv__mutable_tables(dirty))
        DBI::dbDisconnect(dirty)
    }

    # Non-ASCII SCHEDULE_YEAR and ROOM_RELATION names require materialization
    # only when ascii_only = TRUE (<= 9.0.1 targets).
    utf8_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(utf8_db), add = TRUE)
    DBI::dbWriteTable(
        utf8_db,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 1:2,
            NAME = c("Sched A", "\u7a7a\u8c03\u65f6\u95f4\u8868")
        )
    )
    DBI::dbWriteTable(
        utf8_db,
        "ROOM_RELATION",
        data.frame(ID = 1:2, NAME = c(".", "\u5916\u7a97\u901a\u98ce"))
    )
    expect_false("SCHEDULE_YEAR" %in% conv__mutable_tables(utf8_db))
    expect_false("ROOM_RELATION" %in% conv__mutable_tables(utf8_db))
    expect_true(
        "SCHEDULE_YEAR" %in% conv__mutable_tables(utf8_db, ascii_only = TRUE)
    )
    expect_true(
        "ROOM_RELATION" %in% conv__mutable_tables(utf8_db, ascii_only = TRUE)
    )
    expect_true(
        "ROOM_RELATION" %in% conv__mutable_tables(ascii_only = TRUE)
    )

    # conv__source_tables() scopes HVAC/plant/catalog tables by hvac mode.
    plant_catalog_tables <- c(
        "CHILLER",
        "BOILER",
        "COOLINGTOWER",
        "CPS",
        "WATER_SYSTEM",
        "FAN",
        "DUCTNET",
        "LIB_CHILLER",
        "LIB_BOILER",
        "LIB_COOLINGTOWER"
    )
    expect_true(all(
        c("AC_SYS", "AHU", plant_catalog_tables) %in%
            conv__source_tables("auto")
    ))
    expect_identical(
        conv__source_tables("auto"),
        conv__source_tables("physical")
    )
    ideal_tables <- conv__source_tables("ideal_loads")
    expect_true(all(c("AC_SYS", "AHU") %in% ideal_tables))
    expect_false(any(plant_catalog_tables %in% ideal_tables))
    none_tables <- conv__source_tables("none")
    expect_false(any(c("AC_SYS", "AHU", plant_catalog_tables) %in% none_tables))

    # Static SYS_* catalog tables follow the same clean-table precheck:
    # clean unprefixed SYS_* tables omit TEMP materialization, while dirty,
    # ascii_only non-ASCII, or non-empty prefixed SYS_* tables stay mutable.
    sys_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(sys_db), add = TRUE)
    DBI::dbWriteTable(
        sys_db,
        "SYS_MATERIAL",
        data.frame(
            MATERIAL_ID = 1:2,
            CNAME = c("Concrete", "\u6df7\u51dd\u571f")
        )
    )
    DBI::dbWriteTable(
        sys_db,
        "SYS_APP_MATERIAL",
        data.frame(APP_MATERIAL_ID = 1L, CNAME = "Paint")
    )
    DBI::dbWriteTable(
        sys_db,
        "SYS_DOOR",
        data.frame(DOOR_ID = 1:2, CNAME = c("Door", "Door"))
    )
    DBI::dbWriteTable(
        sys_db,
        "SYS_OUTWALL",
        data.frame(STRUCT_ID = 1L, CNAME = "Wall 1")
    )
    DBI::dbWriteTable(
        sys_db,
        "SYS_INWALL",
        data.frame(STRUCT_ID = integer(), CNAME = character())
    )
    mut_default <- conv__mutable_tables(sys_db, ascii_only = FALSE)
    expect_false("SYS_MATERIAL" %in% mut_default)
    expect_false("SYS_APP_MATERIAL" %in% mut_default)
    expect_true("SYS_DOOR" %in% mut_default)
    expect_true("SYS_OUTWALL" %in% mut_default)
    expect_false("SYS_INWALL" %in% mut_default)

    mut_ascii <- conv__mutable_tables(sys_db, ascii_only = TRUE)
    expect_true("SYS_MATERIAL" %in% mut_ascii)
    expect_false("SYS_APP_MATERIAL" %in% mut_ascii)
    expect_true("SYS_OUTWALL" %in% mut_ascii)
})

# Read audited IDF targets in metres relative to plane 46601's SW corner.
conv_test__coa_vertices <- function(surfaces, targets) {
    xyz <- surfaces[name %in% targets & grepl("coordinate", field), value]
    xyz <- matrix(as.numeric(xyz), ncol = 3L, byrow = TRUE)
    sweep(xyz, 2L, c(32.2241368828, 25.1254344868, 9))
}

test_that("to_idf() uses demand-driven schedules, attach_temp working copy, and unified audit on real fixtures", {
    skip_on_cran()
    sql_path <- destep_test_fixture_file(
        "CoA_Chongqin_2015.sql",
        "DESTEP_TEST_SQLITE"
    )
    skip_if_not(file.exists(sql_path), "Real SQLite fixture is required.")
    sql_hash <- tools::md5sum(sql_path)

    idf <- suppressWarnings(to_idf(sql_path, "23.1"))
    expect_true(idf$is_valid(level = "final"))
    expect_identical(tools::md5sum(sql_path), sql_hash)

    # Demand-driven compilation emits only active schedules (~13) instead of all
    # 298 SCHEDULE_YEAR templates while maintaining zero dangling references.
    n_sched <- idf$object_num(class = "Schedule:Compact")
    expect_gt(n_sched, 0L)
    expect_lt(n_sched, 30L)
    expect_lt(nrow(idf$to_table(class = "Schedule:Compact")), 10000L)

    # Unified audit exposes typed S3 audit with curated ventilation projection.
    audit <- destep_audit(idf)
    expect_s3_class(audit, c("destep_idf_audit", "destep_audit"))
    expect_null(attr(idf, "conversion"))
    expect_null(attr(idf, "ventilation"))
    expect_s3_class(audit$ventilation, "data.table")
    expect_gt(nrow(audit$ventilation), 0L)
    expect_true(all(
        c("relation_id", "room_name", "status") %in% names(audit$ventilation)
    ))
    expect_false("START_POINT_ID" %in% names(audit$ventilation))

    # The two counterclockwise rings, relative to plane 46601's SW corner,
    # tile the original L exactly. Checking the cycles also catches a slanted
    # common edge, overlap, a filled notch or a reversed roof normal.
    sg <- audit$surface_geometry
    roof <- sg[source_surface == 46607 & source_plane == 46601][order(-area)]
    expect_equal(roof$area, c(45.2325, 2.0000), tolerance = 1e-8)
    surfaces <- idf$to_table(class = "BuildingSurface:Detailed")
    rings <- lapply(roof$target_name, function(target) {
        xyz <- conv_test__coa_vertices(surfaces, target)
        start <- order(xyz[, 1L], xyz[, 2L])[[1L]]
        xyz[c(start:nrow(xyz), seq_len(start - 1L)), ]
    })
    expect_identical(roof$vertices, c(4L, 4L))
    expect_equal(
        rings,
        list(
            cbind(c(0, 8.15, 8.15, 0), c(0, 0, 5.55, 5.55), 0),
            cbind(c(8.15, 8.55, 8.55, 8.15), c(0.55, 0.55, 5.55, 5.55), 0)
        ),
        tolerance = 1e-8
    )

    # Only the overlapping subsegment of the long edge is shared. Its
    # north-south span matches the adjacent 5 m wall, not the 5.55 m edge.
    wall <- conv_test__coa_vertices(
        surfaces,
        sg[source_surface == 19616, target_name]
    )
    span <- range(rings[[1L]][2:3, 2L])
    strip <- range(rings[[2L]][c(1L, 4L), 2L])
    expect_equal(min(span[2L], strip[2L]) - max(span[1L], strip[1L]), 5)
    expect_equal(diff(range(wall[, 1L])), 0)
    expect_equal(diff(range(wall[, 2L])), 5)

    fields <- surfaces[name %in% roof$target_name]
    expect_equal(fields[field == "Construction Name", value], roof$construction)
    expect_match(
        roof$construction,
        "Roof - GB50189-2015-Shanghai",
        fixed = TRUE
    )
    expect_identical(fields[field == "Zone Name", value], rep("2-N-3", 2L))
    expect_identical(
        fields[field == "Outside Boundary Condition", value],
        rep("Outdoors", 2L)
    )
    expect_identical(
        fields[field == "Sun Exposure", value],
        rep("SunExposed", 2L)
    )
    expect_identical(
        fields[field == "Wind Exposure", value],
        rep("WindExposed", 2L)
    )
    convection <- idf$to_table(class = "SurfaceProperty:ConvectionCoefficients")
    refs <- convection[field == "Surface Name" & value %in% roof$target_name]
    expect_identical(sort(refs$value), sort(roof$target_name))

    # Scoped .accdb ingest with zero-copy working copy emits identical structure.
    accdb_path <- destep_test_fixture_file(
        "CoA_Chongqin_2015.accdb",
        "DESTEP_TEST_ACCDB"
    )
    if (file.exists(accdb_path)) {
        idf_accdb <- suppressWarnings(to_idf(accdb_path, "23.1"))
        expect_true(idf_accdb$is_valid(level = "final"))
        expect_identical(
            idf_accdb$object_num(class = "Schedule:Compact"),
            n_sched
        )
        expect_identical(
            nrow(idf_accdb$to_table()),
            nrow(idf$to_table())
        )
        expect_null(attr(idf_accdb, "conversion"))
        expect_null(attr(idf_accdb, "ventilation"))
        expect_s3_class(destep_audit(idf_accdb)$ventilation, "data.table")

        # Explicit hvac = "ideal_loads" skips exporting plant/catalogue tables
        # from Access while producing an identical valid IDF.
        idf_accdb_ideal <- suppressWarnings(to_idf(
            accdb_path,
            "23.1",
            options = destep_opts(hvac = "ideal_loads")
        ))
        expect_true(idf_accdb_ideal$is_valid(level = "final"))
        expect_identical(
            nrow(idf_accdb_ideal$to_table()),
            nrow(idf$to_table())
        )
        ideal_comp <- destep_audit(idf_accdb_ideal)$hvac$source$components
        expect_false(any(ideal_comp$PRESENT))
    }
})

test_that("a roof cut cannot leave short segments at straight source junctions", {
    skip_on_cran()
    src <- destep_test__memory_fixture()
    on.exit(DBI::dbDisconnect(src))

    # Put a straight vertex 5 mm from each possible cut on plane 46601.
    # Ordinary polygon cleanup removes both, but neither cut is safe.
    DBI::dbExecute(
        src,
        "
        INSERT INTO POINT (POINT_ID, X, Y, Z) VALUES
            (9999998, 40.3791368828, 30.6754344868, 9),
            (9999999, 32.2241368828, 25.6804344868, 9)"
    )
    DBI::dbExecute(
        src,
        "
        UPDATE LOOP_POINT SET POINT_NO = POINT_NO + (POINT_NO >= 3) + (POINT_NO >= 4)
        WHERE LOOP_ID = 46610"
    )
    DBI::dbExecute(
        src,
        "
        INSERT INTO LOOP_POINT (LOOP_ID, POINT_NO, POINT, OF_GEOMETRY) VALUES
            (46610, 3, 9999998, 46603), (46610, 5, 9999999, 46603)"
    )

    idf <- suppressWarnings(to_idf(src, "23.1"))
    roof <- destep_audit(idf)$surface_geometry[
        source_surface == 46607 & source_plane == 46601
    ]
    expect_equal(sort(roof$area), c(22.375, 24.8575))
    tbl <- idf$to_table(class = "BuildingSurface:Detailed")
    xy <- unique(conv_test__coa_vertices(tbl, roof$target_name)[, 1:2])
    expect_equal(
        xy[order(xy[, 1L], xy[, 2L]), ],
        cbind(
            c(0, 0, 8.15, 8.15, 8.55, 8.55),
            c(0, 5.55, 0, 0.55, 0.55, 5.55)
        )
    )
    expect_true(idf$is_valid(level = "final"))
})

test_that("deferred compile = FALSE matches eager compilation for surface, subsurface, and state controls", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    conv__update_names(src, tables = conv__used_name_tables())
    conv__cache_init(src)
    on.exit(conv__cache_clear(src), add = TRUE, after = FALSE)

    ep_eager <- eplusr::empty_idf("23.1")
    ep_defer <- eplusr::empty_idf("23.1")
    profile <- eplus_geom__profile(ep_eager$version())

    surf_e <- suppressWarnings(surface__convert(
        src,
        ep_eager,
        profile,
        compile = TRUE
    ))
    surf_d <- suppressWarnings(surface__convert(
        src,
        ep_defer,
        profile,
        compile = FALSE
    ))
    expect_null(surf_d$objects)
    expect_false(is.null(surf_d$records))
    win_e <- suppressWarnings(window__convert(
        src,
        ep_eager,
        surf_e$facts$table,
        profile,
        compile = TRUE
    ))
    win_d <- suppressWarnings(window__convert(
        src,
        ep_defer,
        surf_d$facts$table,
        profile,
        compile = FALSE
    ))
    expect_null(win_d$objects)
    expect_false(is.null(win_d$records))

    conv__commit_outputs(ep_eager, conv__combine_outputs(list(surf_e, win_e)))
    conv__commit_outputs(
        ep_defer,
        conv__combine_outputs(list(surf_d, win_d), ep = ep_defer)
    )
    expect_identical(ep_eager$to_table(), ep_defer$to_table())
})

test_that("to_idf() converges physical HVAC with demand-driven schedules on modern and 9.0.1 targets", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    # Isolate one conditioned room on a synthetic single-zone CAV physical HVAC
    # system (disabling windows/moisture so both 23.1.0 and 9.0.1 are eligible).
    DBI::dbExecute(src, "DELETE FROM WINDOW")
    DBI::dbExecute(
        src,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON = 0, E_MAX_HUM = 0, E_MIN_HUM = 0"
    )
    first_ac <- DBI::dbGetQuery(
        src,
        "SELECT R.ID AS ROOM_ID, R.OF_ROOM_GROUP, R.VOLUME FROM ROOM R JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID WHERE G.IS_AC_ROOM <> 0 ORDER BY R.ID LIMIT 1"
    )
    expect_equal(nrow(first_ac), 1L)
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
        DATA = I(list(
            destep_test_schedule_blob(rep(14, 8760L)),
            destep_test_schedule_blob(rep(32, 8760L)),
            destep_test_schedule_blob(rep(7, 8760L)),
            destep_test_schedule_blob(rep(60, 8760L)),
            destep_test_schedule_blob(rep(0, 8760L)),
            destep_test_schedule_blob(rep(1, 8760L))
        ))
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
    DBI::dbWriteTable(src, "EXT_PROPERTY", ext_rows, append = TRUE)

    DBI::dbExecute(src, "DELETE FROM AC_SYS")
    DBI::dbExecute(src, "DELETE FROM AHU")
    supply_m3_h <- first_ac$VOLUME[[1L]] * 6
    ac_row <- data.frame(
        AC_SYS_ID = 1L,
        NAME = "Synth CAV",
        OF_STOREY = 1L,
        OF_BUILDING = 1L,
        SUPPLY_T_MIN = new_sids[[1L]],
        SUPPLY_T_MAX = new_sids[[2L]],
        WATER_TYPE = 2L,
        AC_SYS_TYPE = 0L,
        FRESH_AIR_TYPE = 1L,
        MIN_FRESH_AIR_RATIO = 0.2,
        MAX_FRESH_AIR_RATIO = 0.5,
        MIN_FRESH_AIR_VOLUME = supply_m3_h * 0.2,
        MAX_FRESH_AIR_VOLUME = supply_m3_h * 0.5,
        SUPPLY_STATE_FLAG = 0L,
        USER_DEF_SUPPLY_T = 0L,
        USER_DEF_SUPPLY_D = 0L,
        FRESH_AIR_OUTSIDE = 0L,
        VIEW_COOL_LOAD = 0L,
        VIEW_HEAT_LOAD = 0L,
        VIEW_HUMI_LOAD = 0L,
        VIEW_FLOW = 0L,
        VIEW_FRESH_AIR_RATIO = 0L,
        X = 0,
        Y = 0,
        Z = 0,
        EXT_PROPERTY = p[[4L]]
    )
    DBI::dbWriteTable(src, "AC_SYS", ac_row, append = TRUE)
    ahu_row <- data.frame(
        AHU_ID = 1L,
        NAME = "Synth AHU",
        OF_AC_SYS = 1L,
        TYPE = 0L,
        COOLING_COIL = 1L,
        COIL_TYPE = 0L,
        COIL_NUM = 0L,
        SPRAYER = 0L,
        HEATER = 0L,
        HUMIDIFIER = 0L,
        REHEAT_TYPE = 0L,
        HEAT_RECOVER = 0L,
        MIN_T_EX_COEF = 0,
        MAX_T_EX_COEF = 0,
        MIN_D_EX_COEF = 0,
        MAX_D_EX_COEF = 0,
        SECOND_AIR = 0L,
        MIN_SECOND_AIR_RATIO = 0,
        MAX_SECOND_AIR_RATIO = 0,
        FAN = 0L,
        AHURES = 0L,
        EXT_PROPERTY = p[[1L]]
    )
    DBI::dbWriteTable(src, "AHU", ahu_row, append = TRUE)

    for (ver in c("23.1.0", "9.0.1")) {
        idf <- suppressWarnings(to_idf(src, ver = ver))
        expect_true(idf$is_valid(level = "final"), info = ver)
        expect_equal(idf$object_num(class = "AirLoopHVAC"), 1L, info = ver)
        expect_equal(
            idf$object_num(class = "PlantComponent:TemperatureSource"),
            2L,
            info = ver
        )
        # Demand-driven schedules omit the ~280 unused SCHEDULE_YEAR templates.
        expect_lt(
            idf$object_num(class = "Schedule:Compact"),
            30L
        )
        aud <- destep_audit(idf)
        expect_identical(aud$hvac$resolved, "physical", info = ver)
        expect_equal(nrow(aud$hvac$water), 2L, info = ver)
        expect_equal(nrow(aud$hvac$terminals), 1L, info = ver)
        expect_length(aud$hvac$air_treatment, 1L)
        expect_length(aud$hvac$effective_options, 1L)
        if (ver == "9.0.1") {
            all_names <- unlist(idf$object_name(), use.names = FALSE)
            expect_false(any(grepl("[^\\x01-\\x7f]", all_names, perl = TRUE)))
        }
    }
})

test_that("to_idf() signals destep_* condition classes for invalid public inputs", {
    expect_error(
        to_idf(NULL, copy = NA),
        class = "destep_invalid_argument"
    )
    expect_error(
        to_idf(NULL, verbose = "yes"),
        class = "destep_invalid_argument"
    )
    expect_error(
        to_idf(123, ver = "23.1"),
        class = "destep_invalid_source"
    )
    expect_error(
        to_idf(tempfile(fileext = ".sqlite"), ver = "23.1"),
        class = "destep_source_file_not_found"
    )
    expect_error(
        to_idf(NULL, ver = "23.1", options = "objects"),
        class = "destep_invalid_options"
    )
})

test_that("to_idf() fails fast on dynamic target_prediction HVAC mismatch and normalizes empty hvac_options", {
    # Dynamic fail-fast: hvac = "auto" resolving to "physical" or "none" with
    # target_prediction aborts immediately after HVAC resolution with
    # destep_unsupported_state_control (before version gates or geometry).
    src_phys <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    on.exit(DBI::dbDisconnect(src_phys), add = TRUE)
    DBI::dbWriteTable(
        src_phys,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "B1")
    )
    DBI::dbExecute(
        src_phys,
        "ALTER TABLE AHU ADD COLUMN NAME TEXT DEFAULT 'A1'"
    )
    DBI::dbExecute(
        src_phys,
        "ALTER TABLE ROOM_GROUP ADD COLUMN NAME TEXT DEFAULT 'G1'"
    )
    pred_opts <- destep_opts(
        hvac = "auto",
        ventilation_density = "standard",
        ventilation_control = "target_prediction"
    )
    err_phys <- tryCatch(
        to_idf(src_phys, ver = "23.1", options = pred_opts),
        destep_error = identity
    )
    expect_s3_class(err_phys, "destep_unsupported_state_control")
    expect_s3_class(err_phys, "destep_error")

    DBI::dbExecute(src_phys, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0")
    err_none <- tryCatch(
        to_idf(src_phys, ver = "23.1", options = pred_opts),
        destep_error = identity
    )
    expect_s3_class(err_none, "destep_unsupported_state_control")
    expect_s3_class(err_none, "destep_error")

    # Empty hvac_options = list() and destep_hvac_opts() normalize to NULL so
    # non-physical conversions succeed without raising unused-options errors,
    # whereas a non-empty override still raises destep_unused_hvac_equipment_options.
    src_none <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(src_none), add = TRUE)
    DBI::dbWriteTable(
        src_none,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "B1")
    )
    DBI::dbWriteTable(
        src_none,
        "STOREY",
        data.frame(
            ID = 1L,
            NAME = "S1",
            NO = 1L,
            OF_BUILDING = 1L,
            MULTIPLE = 1L,
            HEIGHT = 3
        )
    )
    DBI::dbWriteTable(
        src_none,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "R1",
            OF_STOREY = 1L,
            OF_ROOM_GROUP = 1L,
            TYPE = 0L,
            VOLUME = 100,
            AREA = 25
        )
    )
    DBI::dbWriteTable(
        src_none,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 1L,
            NAME = "G1",
            IS_AC_ROOM = 0L,
            OF_AC_SYS = 0L
        )
    )
    DBI::dbWriteTable(
        src_none,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            AC_SCHEDULE_ID = 0L,
            O_MAXNUMBER = 0,
            O_MINNUMBER = 0,
            O_DAMP_PER_PERSON = 0,
            E_MAX_HUM = 0,
            E_MIN_HUM = 0
        )
    )

    # Empty hvac_options = list() and destep_hvac_opts() normalize to NULL and
    # pass the hvac_options gate (reaching the downstream version gate instead
    # of raising destep_unused_hvac_equipment_options), whereas a non-empty
    # override aborts immediately with destep_unused_hvac_equipment_options.
    err_empty_list <- tryCatch(
        to_idf(
            src_none,
            ver = "9.0.1",
            options = destep_opts(
                occupant_sensible = "temperature_feedback",
                hvac_options = list()
            )
        ),
        destep_error = identity
    )
    expect_s3_class(err_empty_list, "destep_unsupported_target_version")

    err_empty_typed <- tryCatch(
        to_idf(
            src_none,
            ver = "9.0.1",
            options = destep_opts(
                occupant_sensible = "temperature_feedback",
                hvac_options = destep_hvac_opts()
            )
        ),
        destep_error = identity
    )
    expect_s3_class(err_empty_typed, "destep_unsupported_target_version")

    err_unused <- tryCatch(
        to_idf(
            src_none,
            ver = "9.0.1",
            options = destep_opts(
                occupant_sensible = "temperature_feedback",
                hvac_options = destep_hvac_opts(
                    supply_fan_delta_pressure_pa = 800
                )
            )
        ),
        destep_error = identity
    )
    expect_s3_class(err_unused, "destep_unused_hvac_equipment_options")
    expect_s3_class(err_unused, "destep_error")
})

test_that("to_idf() completes non-physical conversion with empty hvac_options on real fixture", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    idf_list <- suppressWarnings(to_idf(
        src,
        ver = "23.1",
        options = destep_opts(hvac_options = list())
    ))
    expect_true(idf_list$is_valid())
    expect_null(destep_audit(idf_list)$options$hvac_options)

    idf_typed <- suppressWarnings(to_idf(
        src,
        ver = "23.1",
        options = destep_opts(hvac_options = destep_hvac_opts())
    ))
    expect_true(idf_typed$is_valid())
    expect_null(destep_audit(idf_typed)$options$hvac_options)
})

test_that("to_idf() compiles non-HVAC modes in one batched conv__load() with zero conv__add() calls", {
    skip_on_cran()
    src_ideal <- destep_test__memory_fixture()
    on.exit(DBI::dbDisconnect(src_ideal), add = TRUE)
    src_none <- destep_test__memory_fixture()
    on.exit(DBI::dbDisconnect(src_none), add = TRUE)
    DBI::dbExecute(src_none, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0")

    ns <- asNamespace("destep")
    orig_add <- get("conv__add", envir = ns)
    orig_load <- get("conv__load", envir = ns)
    orig_combine <- get("conv__combine_outputs", envir = ns)

    cases <- list(
        ideal_loads = list(
            src = src_ideal,
            opts = destep_opts(hvac = "ideal_loads")
        ),
        none = list(
            src = src_none,
            opts = destep_opts(hvac = "auto")
        )
    )
    for (mode in names(cases)) {
        add_n <- 0L
        load_n <- 0L
        combine_n <- 0L
        local_mocked_bindings(
            conv__add = function(ep, ..., .env = parent.frame()) {
                add_n <<- add_n + 1L
                orig_add(ep, ..., .env = .env)
            },
            conv__load = function(ep, ..., .env = parent.frame()) {
                load_n <<- load_n + 1L
                orig_load(ep, ..., .env = .env)
            },
            conv__combine_outputs = function(...) {
                combine_n <<- combine_n + 1L
                orig_combine(...)
            },
            .package = "destep"
        )
        ep <- suppressWarnings(to_idf(
            cases[[mode]]$src,
            ver = "23.1",
            options = cases[[mode]]$opts
        ))
        expect_true(ep$is_valid("final"), info = mode)
        expect_identical(destep_audit(ep)$hvac$resolved, mode, info = mode)
        expect_identical(add_n, 0L, info = mode)
        expect_identical(load_n, 1L, info = mode)
        expect_identical(combine_n, 1L, info = mode)
    }
})

test_that("to_idf() audits auxiliary electricity without internal gains and warns on active heating pipes only", {
    skip_on_cran()
    src_with_aux <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src_with_aux), add = TRUE)

    # Add ENERGY_PUMP_FAN and ENERGY_PUMP_GROUP alongside fixture's
    # ENERGY_LIFT_ESCALATOR, keeping ROOM.OF_HEATING_PIPE = 0.
    DBI::dbWriteTable(
        src_with_aux,
        "ENERGY_PUMP_FAN",
        data.frame(ID = 24548L, NAME = "ToiletFan", SCHEDULE = 15L),
        append = TRUE
    )
    DBI::dbWriteTable(
        src_with_aux,
        "ENERGY_PUMP_GROUP",
        data.frame(ID = 24547L, NAME = "FeedPump", SCHEDULE = 15L),
        append = TRUE
    )

    src_no_aux <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src_no_aux), add = TRUE)
    DBI::dbExecute(src_no_aux, "DELETE FROM ENERGY_LIFT_ESCALATOR")

    warn_classes <- character()
    idf_aux <- withCallingHandlers(
        to_idf(src_with_aux, ver = "23.1"),
        warning = function(w) {
            warn_classes <<- c(warn_classes, class(w)[[1L]])
            invokeRestart("muffleWarning")
        }
    )
    expect_false("destep_unconverted_heating_system" %in% warn_classes)

    aud_aux <- destep_audit(idf_aux)
    expect_identical(
        aud_aux$heating_system$status,
        "inert_template_placeholder"
    )
    expect_identical(aud_aux$heating_system$active_heating_pipe_rooms, 0L)
    expect_identical(
        aud_aux$auxiliary_energy$records$source_table,
        c("ENERGY_LIFT_ESCALATOR", "ENERGY_PUMP_FAN", "ENERGY_PUMP_GROUP")
    )
    expect_true(all(
        aud_aux$auxiliary_energy$records$heat_balance_impact == "none"
    ))

    # Auxiliary tables must NEVER alter zone internal-gain objects.
    idf_no_aux <- suppressWarnings(to_idf(src_no_aux, ver = "23.1"))
    gain_classes <- c("People", "Lights", "ElectricEquipment", "OtherEquipment")
    expect_identical(
        idf_aux$to_table(class = gain_classes),
        idf_no_aux$to_table(class = gain_classes)
    )

    # Activating ROOM.OF_HEATING_PIPE > 0 triggers destep_unconverted_heating_system.
    first_room <- DBI::dbGetQuery(
        src_with_aux,
        "SELECT ID FROM ROOM ORDER BY ID LIMIT 1"
    )$ID[[1L]]
    DBI::dbExecute(
        src_with_aux,
        sprintf("UPDATE ROOM SET OF_HEATING_PIPE = 1 WHERE ID = %d", first_room)
    )
    heat_warns <- character()
    idf_heat <- withCallingHandlers(
        to_idf(src_with_aux, ver = "23.1"),
        warning = function(w) {
            heat_warns <<- c(heat_warns, class(w)[[1L]])
            invokeRestart("muffleWarning")
        }
    )
    expect_true("destep_unconverted_heating_system" %in% heat_warns)
    aud_heat <- destep_audit(idf_heat)
    expect_identical(
        aud_heat$heating_system$status,
        "unconverted_active_heating"
    )
    expect_identical(aud_heat$heating_system$active_heating_pipe_rooms, 1L)
    expect_identical(aud_heat$heating_system$rooms$room_id, first_room)
})
