# Build the minimal active DeST shading tables used by converter unit tests.
shading__test_database <- function(rotation = 0.0, active = TRUE) {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        dest,
        "WINDOW",
        data.table::data.table(
            ID = 1L,
            NAME = "East Window",
            SC = if (active) 0.4 else 0.0,
            SHADINGID = 11L,
            SIDE1 = 100L,
            SIDE2 = 101L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SHADING",
        data.table::data.table(
            ID = 11L,
            TAO = 0.0,
            ROU = 0.5,
            LIB_SHADING_ID = 21L
        )
    )
    DBI::dbWriteTable(
        dest,
        "LIB_SHADING",
        data.table::data.table(
            ID = 21L,
            GROUP = 0L,
            B0 = 0.5,
            B1 = 0.0,
            B2 = 0.0,
            DEG = rotation,
            DIST = 0.05,
            W = 1.0,
            N = 20L,
            HF = 0.0,
            HL = 2.7,
            WL = 1.0,
            DEGL = 0.0,
            HR = 2.7,
            WR = 1.0,
            DEGR = 0.0
        )
    )
    # Stored polygons use an exterior face 50 mm outside the target middle
    # plane. They are specified independently of the production generator.
    points <- rbind(
        cbind(8.05, c(1.5, 1.5, 4.5, 4.5), c(2.2, 0.2, 0.2, 2.2)),
        rbind(
            c(9.05, 1.5, 2.7),
            c(8.05, 1.5, 2.7),
            c(8.05, 4.5, 2.7),
            c(9.05, 4.5, 2.7)
        ),
        rbind(
            c(9.05, 1.5, 2.7),
            c(9.05, 1.5, 0),
            c(8.05, 1.5, 0),
            c(8.05, 1.5, 2.7)
        ),
        rbind(
            c(9.05, 4.5, 2.7),
            c(9.05, 4.5, 0),
            c(8.05, 4.5, 0),
            c(8.05, 4.5, 2.7)
        )
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = c(100L, 201:203),
            TYPE = c(1L, rep(3L, 3L)),
            OF_SHADING = c(0L, rep(11L, 3L)),
            GEOMETRY = 1:4
        )
    )
    DBI::dbWriteTable(
        dest,
        "GEOMETRY",
        data.frame(
            GEOMETRY_ID = 1:4,
            BOUNDARY_LOOP_ID = 1:4
        )
    )
    DBI::dbWriteTable(
        dest,
        "LOOP_POINT",
        data.frame(
            LOOP_ID = rep(1:4, each = 4L),
            POINT_NO = rep(0:3, 4L),
            POINT = 1:16
        )
    )
    DBI::dbWriteTable(
        dest,
        "POINT",
        data.frame(
            POINT_ID = 1:16,
            X = points[, 1L],
            Y = points[, 2L],
            Z = points[, 3L]
        )
    )
    dest
}

# Return one upper-left, counterclockwise east-facing converted window table.
shading__test_window <- function() {
    data.table::data.table(
        ID = 1L,
        OUTPUT_PART_ID = "1-1",
        NAME = "East Window",
        SURFACE_NAME = "East Wall",
        INTERZONE = FALSE,
        PART_COUNT = 1L,
        POINT_NO = 0:3,
        POINT_X = 8.0,
        POINT_Y = c(1.5, 1.5, 4.5, 4.5),
        POINT_Z = c(2.2, 0.2, 0.2, 2.2)
    )
}

test_that("converts validated DeST overhang and side-fin geometry", {
    dest <- shading__test_database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    converted <- shading__convert(
        dest,
        eplusr::empty_idf(23.1),
        shading__test_window()
    )

    expect_true(conv__is_result(converted))
    expect_named(converted$objects, c("object", "value"))
    expect_equal(
        converted$objects$object$class_name,
        rep(
            c("Shading:Zone:Detailed", "ShadingProperty:Reflectance"),
            each = 3L
        )
    )
    expect_setequal(
        converted$facts$table$KIND,
        c("overhang", "low_fin", "high_fin")
    )
    expect_setequal(
        converted$objects$value[
            field_name == "Base Surface Name",
            value_chr
        ],
        "East Wall"
    )
    overhang <- converted$objects$value[
        rleid == converted$objects$object$rleid[[1L]] &
            grepl("coordinate", field_name),
        value_num
    ]
    expect_equal(
        matrix(overhang, ncol = 3L, byrow = TRUE),
        rbind(
            c(9, 1.5, 2.7),
            c(8, 1.5, 2.7),
            c(8, 4.5, 2.7),
            c(9, 4.5, 2.7)
        )
    )
})

test_that("supports EnergyPlus 9.0.1 shading fields", {
    skip_if_not("9.0.1" %in% eplusr::avail_eplus())
    dest <- shading__test_database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    converted <- NULL
    expect_warning(
        converted <- shading__convert(
            dest,
            eplusr::empty_idf("9.0.1"),
            shading__test_window()
        ),
        "geometry compatibility profile"
    )

    expect_equal(
        converted$objects$object$class_name,
        rep(
            c("Shading:Zone:Detailed", "ShadingProperty:Reflectance"),
            each = 3L
        )
    )
    expect_setequal(
        converted$facts$table$KIND,
        c("overhang", "low_fin", "high_fin")
    )
})

test_that("skips inactive shading and rejects unvalidated rotation", {
    inactive <- shading__test_database(active = FALSE)
    on.exit(DBI::dbDisconnect(inactive), add = TRUE)
    expect_null(shading__convert(
        inactive,
        eplusr::empty_idf(23.1),
        shading__test_window()
    ))

    rotated <- shading__test_database(rotation = 15.0)
    on.exit(DBI::dbDisconnect(rotated), add = TRUE)
    expect_error(
        shading__convert(
            rotated,
            eplusr::empty_idf(23.1),
            shading__test_window()
        ),
        "Only opaque, symmetric, zero-rotation"
    )
})

test_that("opaque shading preserves reflectance for every generated piece", {
    dest <- shading__test_database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    converted <- shading__convert(
        dest,
        eplusr::empty_idf("23.1"),
        shading__test_window()
    )
    fields <- converted$objects$value
    expect_setequal(
        fields[field_name == "Shading Surface Name", value_chr],
        converted$facts$table$SHADING_NAME
    )
    expect_equal(
        fields[
            field_name ==
                "Diffuse Solar Reflectance of Unglazed Part of Shading Surface",
            value_num
        ],
        rep(0.5, 3L)
    )
    expect_equal(
        fields[
            field_name == "Fraction of Shading Surface That Is Glazed",
            value_num
        ],
        rep(0, 3L)
    )
    expect_equal(converted$facts$table$SOLAR_REFLECTANCE, rep(0.5, 3L))
    # The source does not identify visible reflectance; leave that field at
    # the target default instead of copying the solar value into it.
    visible <- fields[
        field_name ==
            "Diffuse Visible Reflectance of Unglazed Part of Shading Surface",
        value_num
    ]
    expect_equal(visible, rep(0.2, 3L))
    for (value in c(-0.1, 1.1, Inf)) {
        DBI::dbExecute(dest, "UPDATE SHADING SET ROU = ?", params = list(value))
        expect_error(
            shading__convert(
                dest,
                eplusr::empty_idf("23.1"),
                shading__test_window()
            ),
            "Invalid DeST shading reflectance ROU"
        )
    }
})

test_that("shading rejects stale parameters until stored polygons agree", {
    dest <- shading__test_database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(dest, "UPDATE LIB_SHADING SET W = 2 WHERE ID = 21")
    expect_error(
        shading__convert(dest, eplusr::empty_idf(23.1), shading__test_window()),
        "Stored DeST shading geometry does not match"
    )
    # Update only the two overhang outer vertices. Side fins stay unchanged.
    DBI::dbExecute(dest, "UPDATE POINT SET X = X + 1 WHERE POINT_ID IN (5,8)")
    result <- shading__convert(
        dest,
        eplusr::empty_idf(23.1),
        shading__test_window()
    )
    expect_equal(
        sum(result$objects$object$class_name == "Shading:Zone:Detailed"),
        3L
    )
})

test_that("shading rejects missing, duplicate and nonfinite stored geometry", {
    edits <- c(
        "DELETE FROM SURFACE WHERE OF_SHADING = 11",
        "UPDATE LOOP_POINT SET POINT_NO = 0 WHERE LOOP_ID = 2",
        "UPDATE POINT SET X = NULL WHERE POINT_ID = 5",
        "DELETE FROM POINT WHERE POINT_ID = 5",
        "UPDATE POINT SET X = X + 0.1 WHERE POINT_ID = 5"
    )
    for (edit in edits) {
        dest <- shading__test_database()
        DBI::dbExecute(dest, edit)
        expect_error(
            shading__convert(
                dest,
                eplusr::empty_idf(23.1),
                shading__test_window()
            ),
            "Stored DeST shading geometry does not match"
        )
        DBI::dbDisconnect(dest)
    }
    dest <- shading__test_database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(dest, "DROP TABLE POINT")
    expect_error(
        shading__convert(dest, eplusr::empty_idf(23.1), shading__test_window()),
        "requires stored window and shading geometry"
    )
})

# Attach a synthetic louver definition to an isolated real-model copy. These
# inputs test the public rejection boundary, not native louver reconstruction.
shading_types__fixture <- function(
    group = 1L,
    dest = destep_test__unmultiplied_fixture()
) {
    DBI::dbExecute(
        dest,
        "INSERT INTO LIB_SHADING
         (ID, B0, B1, B2, DEG, DIST, W, N, HF, HL, WL, DEGL, HR, WR, DEGR, [GROUP])
         VALUES (990001, 0.5, 0, 0, 0, 0.05, 1, 20, 0, 2.7, 1, 0, 2.7, 1, 0, ?)",
        params = list(group)
    )
    DBI::dbExecute(
        dest,
        "INSERT INTO SHADING (ID, TAO, ROU, LIB_SHADING_ID)
         VALUES (990002, 0, 0.5, 990001)"
    )
    DBI::dbExecute(
        dest,
        "UPDATE WINDOW SET SC = 0.4, SHADINGID = 990002 WHERE ID = 925563"
    )
    dest
}

test_that("to_idf identifies unsupported horizontal louvers before geometry", {
    dest <- shading_types__fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    error <- tryCatch(
        suppressWarnings(to_idf(dest, 23.1)),
        error = identity
    )
    expect_s3_class(error, "destep_unsupported_shading_type")
    expect_match(conditionMessage(error), "horizontal louvers")
    expect_match(conditionMessage(error), "925563")
    expect_equal(error$shading$library_id, 990001)
    expect_equal(error$shading$group, 1)
})

test_that("to_idf distinguishes vertical and unknown shading types", {
    dest <- shading_types__fixture(2L)
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    expect_error(
        suppressWarnings(to_idf(dest, 23.1)),
        "vertical louvers",
        class = "destep_unsupported_shading_type"
    )
    # NULL, an unfamiliar enumeration and a fractional value must never be
    # rounded or defaulted to the ordinary-shading family.
    for (group in c(NA_real_, 3, 0.5)) {
        DBI::dbExecute(
            dest,
            "UPDATE LIB_SHADING SET [GROUP] = ? WHERE ID = 990001",
            params = list(group)
        )
        expect_error(
            suppressWarnings(to_idf(dest, 23.1)),
            "unknown shading type",
            class = "destep_unsupported_shading_type"
        )
    }
    DBI::dbExecute(dest, "ALTER TABLE LIB_SHADING DROP COLUMN [GROUP]")
    expect_error(
        suppressWarnings(to_idf(dest, 23.1)),
        "unknown shading type",
        class = "destep_unsupported_shading_type"
    )
})

test_that("public conversion rejects stale ordinary geometry without editing input", {
    path_sql <- destep_test_fixture_file(
        "CoA_Chongqin_2015.sql",
        "DESTEP_TEST_SQLITE"
    )
    before_file <- if (file.exists(path_sql)) tools::md5sum(path_sql)
    dest <- shading_types__fixture(0L, destep_test__memory_fixture())
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(dest, "UPDATE STOREY SET MULTIPLE = 1")
    DBI::dbExecute(
        dest,
        "UPDATE LIB_SHADING SET HL = 0, HR = 0, WL = 0, WR = 0
         WHERE ID = 990001"
    )
    # Independently specify a 1 m overhang, 0.5 m above window 925563's
    # saved exterior top edge. This synthetic geometry is not native evidence.
    DBI::dbExecute(
        dest,
        "INSERT INTO SURFACE (SURFACE_ID, TYPE, OF_SHADING, GEOMETRY)
         VALUES (1990000001, 3, 990002, 1990000001)"
    )
    DBI::dbExecute(
        dest,
        "INSERT INTO GEOMETRY (GEOMETRY_ID, BOUNDARY_LOOP_ID)
         VALUES (1990000001, 1990000001)"
    )
    DBI::dbAppendTable(
        dest,
        "LOOP_POINT",
        data.frame(
            LOOP_ID = 1990000001L,
            POINT_NO = 0:3,
            POINT = 1990000001:1990000004
        )
    )
    DBI::dbAppendTable(
        dest,
        "POINT",
        data.frame(
            POINT_ID = 1990000001:1990000004,
            X = c(104.826136883, 103.826136883, 103.826136883, 104.826136883),
            Y = c(
                26.15775194460188,
                26.15775194460188,
                29.64311702899812,
                29.64311702899812
            ),
            Z = 4.162985845025499
        )
    )
    idf <- suppressWarnings(to_idf(dest, 23.1))
    expect_true(idf$is_valid(level = "final"))

    # Change only the imported library depth, retaining the original polygons.
    # Rejection must preserve both the supplied tables and the Access file.
    DBI::dbExecute(dest, "UPDATE LIB_SHADING SET W = 2 WHERE ID = 990001")
    tables <- DBI::dbListTables(dest)
    before <- lapply(tables, DBI::dbReadTable, conn = dest)
    expect_error(
        suppressWarnings(to_idf(dest, 23.1)),
        "Stored DeST shading geometry does not match"
    )
    expect_identical(lapply(tables, DBI::dbReadTable, conn = dest), before)
    if (!is.null(before_file)) {
        expect_identical(tools::md5sum(path_sql), before_file)
    }
})

# Build a minimal SQLite database containing standalone shading polygons
# (SURFACE.TYPE = 3 not referenced by WINDOW.SHADINGID), optionally linked to a
# SHADING record with TAO/ROU metadata.
shading__standalone_test_db <- function(
    of_shading = 500L,
    tao = 0.0,
    rou = 0.35,
    vertices = rbind(
        c(20.0, 0.0, 12.0),
        c(20.0, 0.0, 0.0),
        c(20.0, 10.0, 0.0),
        c(20.0, 10.0, 12.0)
    ),
    include_shading_table = TRUE
) {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    n_verts <- nrow(vertices)
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = 501L,
            NAME = "Neighbor West Facade",
            TYPE = 3L,
            OF_SHADING = of_shading,
            GEOMETRY = 501L
        )
    )
    if (include_shading_table) {
        DBI::dbWriteTable(
            dest,
            "SHADING",
            data.frame(
                ID = 500L,
                NAME = "Neighbor Building",
                TAO = tao,
                ROU = rou,
                LIB_SHADING_ID = 0L
            )
        )
    }
    DBI::dbWriteTable(
        dest,
        "GEOMETRY",
        data.frame(GEOMETRY_ID = 501L, BOUNDARY_LOOP_ID = 501L)
    )
    DBI::dbWriteTable(
        dest,
        "LOOP_POINT",
        data.frame(
            LOOP_ID = rep(501L, n_verts),
            POINT_NO = seq_len(n_verts) - 1L,
            POINT = seq_len(n_verts)
        )
    )
    DBI::dbWriteTable(
        dest,
        "POINT",
        data.frame(
            POINT_ID = seq_len(n_verts),
            X = vertices[, 1L],
            Y = vertices[, 2L],
            Z = vertices[, 3L]
        )
    )
    dest
}

test_that("converts standalone opaque shading polygons to Shading:Building:Detailed", {
    # Linked standalone SHADING record emits both Shading:Building:Detailed and
    # ShadingProperty:Reflectance with exact vertex coordinates.
    dest <- shading__standalone_test_db(
        of_shading = 500L,
        tao = 0.0,
        rou = 0.35
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    converted <- shading__convert(dest, eplusr::empty_idf(23.1), window = NULL)
    expect_equal(
        converted$objects$object$class_name,
        c("Shading:Building:Detailed", "ShadingProperty:Reflectance")
    )
    prov <- converted$facts$table
    expect_equal(prov$KIND, "standalone")
    expect_equal(prov$SURFACE_ID, 501L)
    expect_equal(prov$SHADING_ID, 500L)
    expect_equal(prov$SHADING_NAME, "Neighbor West Facade")
    expect_equal(prov$SOLAR_REFLECTANCE, 0.35)

    coords <- converted$objects$value[
        class_name == "Shading:Building:Detailed" &
            grepl("coordinate", field_name),
        value_num
    ]
    expect_equal(
        matrix(coords, ncol = 3L, byrow = TRUE),
        rbind(
            c(20, 0, 12),
            c(20, 0, 0),
            c(20, 10, 0),
            c(20, 10, 12)
        )
    )
    expect_equal(
        converted$objects$value[
            field_name ==
                "Diffuse Solar Reflectance of Unglazed Part of Shading Surface",
            value_num
        ],
        0.35
    )

    # Unlinked standalone polygon (OF_SHADING = 0) with 5 vertices emits
    # Shading:Building:Detailed only, without inventing ShadingProperty:Reflectance.
    pentagon <- rbind(
        c(15.0, 0.0, 10.0),
        c(15.0, 0.0, 0.0),
        c(15.0, 8.0, 0.0),
        c(15.0, 8.0, 8.0),
        c(15.0, 4.0, 12.0)
    )
    bare <- shading__standalone_test_db(
        of_shading = 0L,
        vertices = pentagon,
        include_shading_table = FALSE
    )
    on.exit(DBI::dbDisconnect(bare), add = TRUE)

    bare_conv <- shading__convert(bare, eplusr::empty_idf(23.1), window = NULL)
    expect_equal(
        bare_conv$objects$object$class_name,
        "Shading:Building:Detailed"
    )
    expect_equal(
        bare_conv$objects$value[field_name == "Number of Vertices", value_num],
        5
    )
    expect_true(is.na(bare_conv$facts$table$SOLAR_REFLECTANCE))

    # Standalone Shading:Building:Detailed also works on EnergyPlus 9.0.1.
    if ("9.0.1" %in% eplusr::avail_eplus()) {
        conv_901 <- suppressWarnings(shading__convert(
            dest,
            eplusr::empty_idf("9.0.1"),
            window = NULL
        ))
        expect_equal(
            conv_901$objects$object$class_name,
            c("Shading:Building:Detailed", "ShadingProperty:Reflectance")
        )
    }
})

test_that("standalone shading rejects translucent, invalid reflectance, missing link, and degenerate/non-planar geometry", {
    # Translucent standalone shading (TAO != 0) must fail with structured error.
    translucent <- shading__standalone_test_db(tao = 0.25)
    on.exit(DBI::dbDisconnect(translucent), add = TRUE)
    err <- tryCatch(
        shading__convert(translucent, eplusr::empty_idf(23.1)),
        error = identity
    )
    expect_s3_class(err, "destep_unsupported_standalone_shading")
    expect_match(conditionMessage(err), "TAO=0.25")
    expect_equal(err$shading$surface_id, 501L)

    # Invalid reflectance ROU rejected.
    bad_rou <- shading__standalone_test_db(rou = 1.4)
    on.exit(DBI::dbDisconnect(bad_rou), add = TRUE)
    expect_error(
        shading__convert(bad_rou, eplusr::empty_idf(23.1)),
        "Invalid DeST shading reflectance ROU"
    )

    # Missing SHADING record for non-zero OF_SHADING rejected.
    dangling <- shading__standalone_test_db(of_shading = 999L)
    on.exit(DBI::dbDisconnect(dangling), add = TRUE)
    expect_error(
        shading__convert(dangling, eplusr::empty_idf(23.1)),
        "missing SHADING record",
        class = "destep_invalid_standalone_shading"
    )

    # Degenerate collinear polygon rejected.
    collinear <- shading__standalone_test_db(
        of_shading = 0L,
        vertices = rbind(c(0, 0, 0), c(1, 0, 0), c(2, 0, 0)),
        include_shading_table = FALSE
    )
    on.exit(DBI::dbDisconnect(collinear), add = TRUE)
    expect_error(
        shading__convert(collinear, eplusr::empty_idf(23.1)),
        "Invalid standalone DeST shading polygon",
        class = "destep_invalid_standalone_shading_geometry"
    )

    # Non-planar polygon rejected.
    nonplanar <- shading__standalone_test_db(
        of_shading = 0L,
        vertices = rbind(
            c(20, 0, 12),
            c(20, 0, 0),
            c(20, 10, 0),
            c(21.5, 10, 12)
        ),
        include_shading_table = FALSE
    )
    on.exit(DBI::dbDisconnect(nonplanar), add = TRUE)
    expect_error(
        shading__convert(nonplanar, eplusr::empty_idf(23.1)),
        "Invalid standalone DeST shading polygon",
        class = "destep_invalid_standalone_shading_geometry"
    )
})

test_that("combines window-attached and standalone shading without double-counting", {
    dest <- shading__test_database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    # Add one standalone neighbor shading surface alongside active window shading.
    DBI::dbExecute(
        dest,
        "INSERT INTO SHADING (ID, TAO, ROU, LIB_SHADING_ID) VALUES (99, 0.0, 0.4, 0)"
    )
    DBI::dbExecute(
        dest,
        "INSERT INTO SURFACE (SURFACE_ID, TYPE, OF_SHADING, GEOMETRY) VALUES (301, 3, 99, 5)"
    )
    DBI::dbExecute(
        dest,
        "INSERT INTO GEOMETRY (GEOMETRY_ID, BOUNDARY_LOOP_ID) VALUES (5, 5)"
    )
    DBI::dbAppendTable(
        dest,
        "LOOP_POINT",
        data.frame(LOOP_ID = rep(5L, 4L), POINT_NO = 0:3, POINT = 17:20)
    )
    DBI::dbAppendTable(
        dest,
        "POINT",
        data.frame(
            POINT_ID = 17:20,
            X = c(25, 25, 25, 25),
            Y = c(0, 0, 8, 8),
            Z = c(10, 0, 0, 10)
        )
    )

    converted <- shading__convert(
        dest,
        eplusr::empty_idf(23.1),
        shading__test_window()
    )
    expect_equal(
        sum(converted$objects$object$class_name == "Shading:Zone:Detailed"),
        3L
    )
    expect_equal(
        sum(converted$objects$object$class_name == "Shading:Building:Detailed"),
        1L
    )
    expect_equal(
        sum(
            converted$objects$object$class_name == "ShadingProperty:Reflectance"
        ),
        4L
    )
    prov <- converted$facts$table
    expect_equal(sum(prov$KIND == "standalone"), 1L)
    expect_equal(prov$SOLAR_REFLECTANCE[prov$KIND == "standalone"], 0.4)
})

test_that("to_idf produces a valid IDF with standalone Shading:Building:Detailed", {
    skip_on_cran()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbExecute(
        dest,
        "INSERT INTO SHADING (ID, NAME, TAO, ROU, LIB_SHADING_ID)
         VALUES (991001, 'Neighbor Tower Shade', 0.0, 0.3, 0)"
    )
    DBI::dbExecute(
        dest,
        "INSERT INTO SURFACE (SURFACE_ID, NAME, TYPE, OF_SHADING, GEOMETRY)
         VALUES (1991000001, '.', 3, 991001, 1991000001)"
    )
    DBI::dbExecute(
        dest,
        "INSERT INTO GEOMETRY (GEOMETRY_ID, BOUNDARY_LOOP_ID)
         VALUES (1991000001, 1991000001)"
    )
    DBI::dbAppendTable(
        dest,
        "LOOP_POINT",
        data.frame(
            LOOP_ID = rep(1991000001L, 4L),
            POINT_NO = 0:3,
            POINT = 1991000001:1991000004
        )
    )
    DBI::dbAppendTable(
        dest,
        "POINT",
        data.frame(
            POINT_ID = 1991000001:1991000004,
            X = c(120, 120, 120, 120),
            Y = c(20, 20, 40, 40),
            Z = c(15, 0, 0, 15)
        )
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
        expect_equal(
            idf$object_num("Shading:Building:Detailed"),
            1L,
            info = ver
        )
        expect_equal(
            idf$object_num("ShadingProperty:Reflectance"),
            1L,
            info = ver
        )
        refl <- idf$to_table(class = "ShadingProperty:Reflectance", all = TRUE)
        expect_equal(
            as.numeric(refl$value[
                refl$field ==
                    "Diffuse Solar Reflectance of Unglazed Part of Shading Surface"
            ]),
            0.3,
            info = ver
        )
    }
})

test_that("standalone shading avoids collisions with BuildingSurface names in AllShadingAndHTSurfNames", {
    ep <- eplusr::empty_idf("23.1")
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "SHADING",
        data.frame(ID = 1L, NAME = "Room 1 Wall", TAO = 0, ROU = 0.2)
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = 10L,
            NAME = "Surface 10",
            TYPE = 3L,
            OF_SHADING = 1L,
            GEOMETRY = 100L
        )
    )
    DBI::dbWriteTable(
        dest,
        "GEOMETRY",
        data.frame(GEOMETRY_ID = 100L, BOUNDARY_LOOP_ID = 200L)
    )
    DBI::dbWriteTable(
        dest,
        "LOOP_POINT",
        data.frame(LOOP_ID = 200L, POINT_NO = 0:3, POINT = 1:4)
    )
    DBI::dbWriteTable(
        dest,
        "POINT",
        data.frame(
            POINT_ID = 1:4,
            X = c(10, 10, 10, 10),
            Y = c(0, 0, 5, 5),
            Z = c(4, 0, 0, 4)
        )
    )

    out <- shading__convert(
        dest,
        ep,
        existing_names = c("Room 1 Wall", "Room 1 Window")
    )
    expect_identical(out$facts$table$SHADING_NAME, "Room 1 Wall (2)")
})

test_that("pre-indexed stored shading geometry handles multiple windows and edge cases", {
    dest <- shading__test_database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    profile <- eplus_geom__profile("23.1")
    window1 <- shading__test_window()
    parameter1 <- shading__source_table(dest)
    built1 <- shading__window_objects(window1, parameter1, profile)
    raw_geom <- shading__stored_geometry(dest)

    # Append a second window (ID = 2) shifted by +10 m in Y to confirm GRP/gsplit
    # isolates each window's stored geometry without cross-window interference.
    raw_geom2 <- raw_geom
    raw_geom2$WINDOW_ID <- 2L
    raw_geom2$SURFACE_ID <- raw_geom2$SURFACE_ID + 1000L
    raw_geom2$POINT_Y <- raw_geom2$POINT_Y + 10.0
    combined_geom <- rbind(raw_geom, raw_geom2)

    indexed <- shading__index_stored_geometry(combined_geom)
    expect_identical(length(indexed$row_groups), 2L)
    expect_named(built1, c("panels", "provenance"))
    expect_identical(length(built1$panels), 3L)
    for (panel in built1$panels) {
        expect_named(panel, c("name", "base_surface", "vertices"))
        expect_true(is.matrix(panel$vertices) && is.numeric(panel$vertices))
        expect_identical(dim(panel$vertices), c(4L, 3L))
    }
    expect_null(shading__check_stored_geometry(
        window1,
        parameter1,
        built1$panels,
        indexed,
        profile
    ))

    window2 <- data.table::copy(window1)
    data.table::set(window2, NULL, "ID", 2L)
    data.table::set(window2, NULL, "NAME", "East Window 2")
    data.table::set(window2, NULL, "POINT_Y", window2$POINT_Y + 10.0)
    parameter2 <- data.table::copy(parameter1)
    data.table::set(parameter2, NULL, "WINDOW_ID", 2)
    data.table::set(parameter2, NULL, "WINDOW_NAME", "East Window 2")
    built2 <- shading__window_objects(window2, parameter2, profile)
    expect_null(shading__check_stored_geometry(
        window2,
        parameter2,
        built2$panels,
        indexed,
        profile
    ))

    # Raw data.frame fallback remains supported for direct helper calls.
    expect_null(shading__check_stored_geometry(
        window2,
        parameter2,
        built2$panels,
        combined_geom,
        profile
    ))

    # Empty table, absent window ID, and NA WINDOW_ID all fail with the same error.
    empty_index <- shading__index_stored_geometry(raw_geom[0L, , drop = FALSE])
    expect_error(
        shading__check_stored_geometry(
            window1,
            parameter1,
            built1$panels,
            empty_index,
            profile
        ),
        "Stored DeST shading geometry does not match"
    )
    parameter_missing <- data.table::copy(parameter1)
    data.table::set(parameter_missing, NULL, "WINDOW_ID", 999)
    expect_error(
        shading__check_stored_geometry(
            window1,
            parameter_missing,
            built1$panels,
            indexed,
            profile
        ),
        "Stored DeST shading geometry does not match"
    )
    na_geom <- raw_geom
    na_geom$WINDOW_ID[[1L]] <- NA_integer_
    na_index <- shading__index_stored_geometry(na_geom)
    expect_error(
        shading__check_stored_geometry(
            window1,
            parameter1,
            built1$panels,
            na_index,
            profile
        ),
        "Stored DeST shading geometry does not match"
    )

    # Malformed panel vertex matrices fail explicitly instead of silently.
    bad_panels <- built1$panels
    bad_panels[[1L]]$vertices <- bad_panels[[1L]]$vertices[1:2, , drop = FALSE]
    expect_error(
        shading__check_stored_geometry(
            window1,
            parameter1,
            bad_panels,
            indexed,
            profile
        ),
        "finite N x 3 numeric vertex matrix"
    )

    # shading__load_polygons() handles empty panel lists and rejects mixed
    # base_surface presence across a single batch.
    ep <- eplusr::empty_idf("23.1")
    expect_null(shading__load_polygons(
        dest,
        ep,
        "Shading:Zone:Detailed",
        list()
    ))
    mixed_panels <- list(
        built1$panels[[1L]],
        list(
            name = "Standalone",
            base_surface = NULL,
            vertices = built1$panels[[2L]]$vertices
        )
    )
    expect_error(
        shading__load_polygons(
            dest,
            ep,
            "Shading:Zone:Detailed",
            mixed_panels
        ),
        "base_surface"
    )
})
