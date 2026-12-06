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
