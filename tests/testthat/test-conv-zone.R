test_that("can convert 'Zone'", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "STOREY",
        data.frame(
            ID = c(1L, 2L),
            NAME = c("Level 1", "Level 2"),
            MULTIPLE = c(1L, 3L),
            HEIGHT = c(3.2, 4.1)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = c(10L, 11L, 20L),
            NAME = c("Room 101", "Room 102", "Room 201"),
            VOLUME = c(96, 80, 123),
            AREA = c(30, 6.0416, 30),
            OF_STOREY = c(1L, 1L, 2L)
        )
    )

    # can convert 'Zone'
    expect_true(conv__is_result(zone <- zone__convert(dest, ep)))
    expect_named(zone$objects, c("object", "value"))
    expect_equal(
        unique(zone$objects$object$class_name),
        c("Zone", "ZoneList", "ZoneGroup")
    )
    expect_s3_class(zone$facts$table, "data.table")
    expect_equal(zone$facts$table$HEIGHT, c(3.2, 3.2, 4.1))
    expect_equal(
        zone$objects$value$value_num[
            zone$objects$value$class_name == "Zone" &
                zone$objects$value$field_name == "Floor Area"
        ],
        c(30, 6.0416, 30)
    )
    expect_equal(
        zone$objects$value$value_num[
            zone$objects$value$class_name == "Zone" &
                zone$objects$value$field_name == "Ceiling Height"
        ],
        c(3.2, 3.2, 4.1)
    )
})

test_that("can convert real DeST rooms with storey heights", {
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

    zone <- zone__convert(dest, ep)
    tab <- zone$facts$table

    expect_gt(nrow(tab), 0L)
    expect_false(anyNA(tab$HEIGHT))
    expect_true(all(tab$HEIGHT > 0))
    expect_equal(
        zone$objects$value$value_num[
            zone$objects$value$class_name == "Zone" &
                zone$objects$value$field_name == "Ceiling Height"
        ],
        tab$HEIGHT
    )
})
