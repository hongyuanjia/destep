test_that("conv__fill_missing_names only updates NULL or placeholder rows", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "CREATE TABLE ROOM (ID INTEGER, NAME TEXT)"
    )
    DBI::dbExecute(
        dest,
        "CREATE TABLE UPDATE_LOG (ROW_ID INTEGER)"
    )
    DBI::dbExecute(
        dest,
        "CREATE TRIGGER trg_room_upd AFTER UPDATE ON ROOM
         BEGIN INSERT INTO UPDATE_LOG VALUES (NEW.ID); END"
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1:4,
            NAME = c("Office", ".", NA_character_, "Lobby")
        ),
        append = TRUE
    )

    conv__fill_missing_names(dest, "ROOM", MAP_ID_NAME$ROOM)

    rooms <- DBI::dbReadTable(dest, "ROOM")
    expect_equal(rooms$NAME, c("Office", "Room", "Room", "Lobby"))
    updated_ids <- DBI::dbGetQuery(dest, "SELECT ROW_ID FROM UPDATE_LOG")$ROW_ID
    expect_equal(sort(updated_ids), c(2L, 3L))
})

test_that("conv__fill_missing_names formats above- and below-ground storeys selectively", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "CREATE TABLE STOREY (ID INTEGER, NAME TEXT, NO INTEGER)"
    )
    DBI::dbExecute(
        dest,
        "CREATE TABLE UPDATE_LOG (ROW_ID INTEGER)"
    )
    DBI::dbExecute(
        dest,
        "CREATE TRIGGER trg_storey_upd AFTER UPDATE ON STOREY
         BEGIN INSERT INTO UPDATE_LOG VALUES (NEW.ID); END"
    )
    DBI::dbWriteTable(
        dest,
        "STOREY",
        data.frame(
            ID = 1:3,
            NAME = c("Named Level", ".", NA_character_),
            NO = c(1L, 0L, -1L)
        ),
        append = TRUE
    )

    conv__fill_missing_names(dest, "STOREY", MAP_ID_NAME$STOREY)

    storeys <- DBI::dbReadTable(dest, "STOREY")
    expect_equal(storeys$NAME, c("Named Level", "Storey 1", "Storey B-1"))
    updated_ids <- DBI::dbGetQuery(dest, "SELECT ROW_ID FROM UPDATE_LOG")$ROW_ID
    expect_equal(sort(updated_ids), c(2L, 3L))
})

test_that("conv__prefix_surface_names handles both enclosure sides with UNION ALL", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "B1")
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(ID = 1:2, NAME = c("R1", "R2"))
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 10L, NAME = "Outside")
    )
    DBI::dbWriteTable(
        dest,
        "GROUND",
        data.frame(GROUND_ID = 20L, NAME = "Ground")
    )
    DBI::dbWriteTable(
        dest,
        "SHADING",
        data.frame(ID = integer(), NAME = character())
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = 101:104,
            NAME = c(".", ".", ".", "."),
            OF_ROOM = c(1L, 2L, 20L, 999L),
            TYPE = c(0L, 0L, 2L, 0L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.frame(
            SIDE1 = c(101L, 103L),
            SIDE2 = c(102L, NA_integer_),
            KIND = c(2L, 5L)
        )
    )

    conv__update_names(dest, c("SURFACE", "ROOM", "GROUND", "OUTSIDE"))

    surfaces <- DBI::dbReadTable(dest, "SURFACE")
    expect_equal(
        surfaces$NAME,
        c("R1 Wall", "R2 Wall", "Ground Ceiling", "Surface")
    )
})

test_that("conv__resolve_name_tables uses collapse::fmatch and warns on unknown tables", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    expect_warning(
        resolved <- conv__resolve_name_tables(
            dest,
            c("SURFACE", "UNKNOWN_TBL", "ROOM", "ROOM")
        ),
        "Ignore table\\(s\\)"
    )
    expect_equal(names(resolved), c("ROOM", "SURFACE"))
})

test_that("conv__used_name_tables trims static unused tables while retaining converter tables", {
    used <- conv__used_name_tables()
    expect_false(collapse::any_duplicated(used))
    expect_true(all(used %in% names(MAP_ID_NAME)))

    # Static catalog and unconverted tables are excluded from to_idf() name writes
    expect_false(any(
        c(
            "BOILER",
            "CHILLER",
            "COOLINGTOWER",
            "DIST_MODE",
            "FAN_COIL",
            "HEATEXCHANGER",
            "HEATING_SYSTEM",
            "LIB_SHADING",
            "PUMP",
            "SKY",
            "SYS_CITY",
            "SYS_SHADING",
            "VRV_SOURCE",
            "VRV_TERMINAL",
            "WATER_SYS",
            "WATER_SYSTEM"
        ) %in%
            used
    ))

    # Core converter-consumed tables remain included
    expect_true(all(
        c(
            "AC_SYS",
            "AHU",
            "BUILDING",
            "DOOR",
            "ENVIRONMENT",
            "GROUND",
            "OUTSIDE",
            "ROOM",
            "ROOM_GROUP",
            "SCHEDULE_YEAR",
            "SHADING",
            "STOREY",
            "SURFACE",
            "SYS_MATERIAL",
            "SYS_OUTWALL",
            "WINDOW",
            "WINDOW_TYPE_DATA"
        ) %in%
            used
    ))
})

test_that("conv__which_non_ascii and conv__has_non_ascii handle empty, NA, ASCII, and UTF-8 inputs", {
    expect_identical(conv__which_non_ascii(character()), integer())
    expect_false(conv__has_non_ascii(character()))
    expect_identical(
        conv__which_non_ascii(c(NA_character_, NA_character_)),
        integer()
    )
    expect_false(conv__has_non_ascii(c(NA, NA)))
    expect_identical(
        conv__which_non_ascii(c("Office", ".", "Zone_1", NA_character_)),
        integer()
    )
    expect_false(conv__has_non_ascii(c("Office", ".", "Zone_1", NA_character_)))
    expect_identical(
        conv__which_non_ascii(c(
            "Office",
            "\u529e\u516c\u5ba41",
            NA_character_,
            "20\u2103"
        )),
        c(2L, 4L)
    )
    expect_true(conv__has_non_ascii(c("Office", "\u529e\u516c\u5ba41")))
})

test_that("conv__update_names ascii_only sanitizes non-ASCII source tables deterministically", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(
            BUILDING_ID = 1:2,
            NAME = c("\u5317\u697c", "South Tower")
        )
    )
    DBI::dbWriteTable(
        dest,
        "STOREY",
        data.frame(
            ID = 1:2,
            NAME = c("\u9996\u5c42", "."),
            NO = c(0L, 0L),
            OF_BUILDING = 1:2
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1:4,
            NAME = c("\u529e\u516c\u5ba4", ".", ".", "DeST Room 1"),
            OF_STOREY = c(1L, 1L, 2L, 2L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 10L, NAME = "\u5ba4\u5916")
    )
    DBI::dbWriteTable(
        dest,
        "GROUND",
        data.frame(GROUND_ID = 20L, NAME = "\u5730\u9762")
    )
    DBI::dbWriteTable(
        dest,
        "SHADING",
        data.frame(ID = 30L, NAME = "\u5916\u906e\u9633")
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = 101:104,
            NAME = c(".", ".", ".", "\u5357\u5916\u5899"),
            OF_ROOM = c(1L, 10L, 30L, 999L),
            TYPE = c(0L, 1L, 3L, 0L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.frame(
            SIDE1 = c(101L, 103L),
            SIDE2 = c(102L, NA_integer_),
            KIND = c(1L, 1L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(1L, 2L, 3L),
            NAME = c(
                "\u7a7a\u8c03\u65f6\u95f4\u8868",
                "ASCII Sched",
                "\u7a7a\u8c03\u65f6\u95f4\u8868"
            )
        )
    )
    DBI::dbWriteTable(
        dest,
        "SYS_OUTWALL",
        data.frame(STRUCT_ID = 5L, CNAME = "\u5916\u58991")
    )
    DBI::dbWriteTable(
        dest,
        "SYS_MATERIAL",
        data.frame(MATERIAL_ID = 12L, CNAME = "\u6df7\u51dd\u571f")
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_RELATION",
        data.frame(
            ID = 1:3,
            NAME = c(".", "\u5916\u7a97\u901a\u98ce", "ASCII Vent")
        )
    )

    conv__update_names(dest, ascii_only = TRUE)

    # All updated names are pure ASCII and unique within each table.
    expect_identical(
        DBI::dbReadTable(dest, "BUILDING")$NAME,
        c("DeST Building 1", "South Tower")
    )
    expect_identical(
        DBI::dbReadTable(dest, "STOREY")$NAME,
        c("DeST Building 1 DeST Storey 1", "South Tower Storey 1")
    )
    # Pre-existing ASCII "DeST Room 1" is preserved without collision;
    # non-ASCII row 1 reserves "DeST Room 1 (2)" before multi-building prefix.
    rooms <- DBI::dbReadTable(dest, "ROOM")$NAME
    expect_identical(
        rooms,
        c(
            "DeST Building 1 DeST Room 1 (2)",
            "DeST Building 1 Room",
            "South Tower Room",
            "South Tower DeST Room 1"
        )
    )
    expect_false(collapse::any_duplicated(rooms))
    expect_identical(
        DBI::dbReadTable(dest, "SURFACE")$NAME,
        c(
            "DeST Building 1 DeST Room 1 (2) Wall",
            "DeST Outside 10 Wall",
            "DeST Shading 30 Wall",
            "Surface"
        )
    )
    expect_identical(
        DBI::dbReadTable(dest, "SCHEDULE_YEAR")$NAME,
        c("DeST Schedule Year 1", "ASCII Sched", "DeST Schedule Year 3")
    )
    expect_identical(
        DBI::dbReadTable(dest, "SYS_OUTWALL")$CNAME,
        "ExtWall - DeST Sys Outwall 5"
    )
    expect_identical(
        DBI::dbReadTable(dest, "SYS_MATERIAL")$CNAME,
        "DeST Sys Material 12"
    )
    # ROOM_RELATION sanitizes non-ASCII while leaving '.' untouched for
    # ventilation__names() room-based derivation.
    expect_identical(
        DBI::dbReadTable(dest, "ROOM_RELATION")$NAME,
        c(".", "DeST Room Relation 2", "ASCII Vent")
    )

    # Calling a second time is idempotent for already-normalized ASCII names
    # (on tables without non-idempotent contextual prefixes).
    sched_before <- DBI::dbReadTable(dest, "SCHEDULE_YEAR")$NAME
    rr_before <- DBI::dbReadTable(dest, "ROOM_RELATION")$NAME
    conv__update_names(
        dest,
        tables = c("SCHEDULE_YEAR", "ROOM_RELATION"),
        ascii_only = TRUE
    )
    expect_identical(DBI::dbReadTable(dest, "SCHEDULE_YEAR")$NAME, sched_before)
    expect_identical(DBI::dbReadTable(dest, "ROOM_RELATION")$NAME, rr_before)
})

test_that("conv__update_names ascii_only guards isolated SURFACE update and preserves UTF-8 when FALSE", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(ID = 1:2, NAME = c("\u623f\u95f4A", "\u623f\u95f4B"))
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = integer(), NAME = character())
    )
    DBI::dbWriteTable(
        dest,
        "GROUND",
        data.frame(GROUND_ID = integer(), NAME = character())
    )
    DBI::dbWriteTable(
        dest,
        "SHADING",
        data.frame(ID = integer(), NAME = character())
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = 11:12,
            NAME = c(".", "."),
            OF_ROOM = 1:2,
            TYPE = c(0L, 0L)
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.frame(
            SIDE1 = 11:12,
            SIDE2 = c(NA_integer_, NA_integer_),
            KIND = c(1L, 1L)
        )
    )

    # With ascii_only = FALSE, UTF-8 names remain intact.
    conv__update_names(dest, tables = c("SURFACE"), ascii_only = FALSE)
    expect_identical(
        DBI::dbReadTable(dest, "SURFACE")$NAME,
        c("\u623f\u95f4A Wall", "\u623f\u95f4B Wall")
    )

    # Even when ROOM itself is not in `tables`, ascii_only = TRUE ensures
    # SURFACE ends up 100% pure ASCII.
    conv__update_names(dest, tables = c("SURFACE"), ascii_only = TRUE)
    surf_names <- DBI::dbReadTable(dest, "SURFACE")$NAME
    expect_identical(surf_names, c("DeST Surface 11", "DeST Surface 12"))
    expect_false(conv__has_non_ascii(surf_names))
})
