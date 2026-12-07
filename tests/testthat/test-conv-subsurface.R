# Calculate one polygon area independently for aggregate window invariants.
window__area <- function(value) {
    following <- seq_len(nrow(value)) %% nrow(value) + 1L
    normal <- c(
        sum(
            (value$POINT_Y - value$POINT_Y[following]) *
                (value$POINT_Z + value$POINT_Z[following])
        ),
        sum(
            (value$POINT_Z - value$POINT_Z[following]) *
                (value$POINT_X + value$POINT_X[following])
        ),
        sum(
            (value$POINT_X - value$POINT_X[following]) *
                (value$POINT_Y + value$POINT_Y[following])
        )
    )
    sqrt(sum(normal^2)) / 2.0
}

test_that("can convert 'WINDOW'", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "DEFAULT_SETTING",
        data.frame(
            TABLE_NAME = character(),
            FIELD_NAME = character(),
            TYPE = integer(),
            LONG = integer()
        )
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.table::data.table(
            SURFACE_ID = c(10L, 20L, 11L, 21L),
            NAME = c(
                "Outside Host",
                "Room Wall",
                "Outside Window Face",
                "Room Window Face"
            ),
            TYPE = c(1L, 0L, 1L, 0L),
            AZIMUTH = c(180, 0, 180, 0),
            TILT = c(90, 90, 90, 90),
            VENTILATION_COEF = c(21.6, 1.8, 17.8, 4.5)
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.frame(
            ID = 100L,
            SIDE1 = 10L,
            SIDE2 = 20L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SYS_WINDOW",
        data.frame(
            WINDOW_ID = 4L,
            CNAME = "Double Window"
        )
    )
    DBI::dbWriteTable(
        dest,
        "WINDOW",
        data.frame(
            ID = 200L,
            NAME = "Window A",
            SIDE1 = 11L,
            SIDE2 = 21L,
            TYPE = 35L,
            OF_ENCLOSURE = 100L,
            MIDDLE_PLANE = 300L,
            WINDOW_CONSTRUCTION = 4L
        )
    )
    DBI::dbWriteTable(
        dest,
        "PLANE",
        data.frame(
            PLANE_ID = 300L,
            GEOMETRY = 400L
        )
    )
    DBI::dbWriteTable(
        dest,
        "GEOMETRY",
        data.frame(
            GEOMETRY_ID = 400L,
            BOUNDARY_LOOP_ID = 500L
        )
    )
    DBI::dbWriteTable(
        dest,
        "LOOP_POINT",
        data.frame(
            LOOP_ID = 500L,
            POINT_NO = 0:3,
            POINT = 1:4
        )
    )
    DBI::dbWriteTable(
        dest,
        "POINT",
        data.frame(
            POINT_ID = 1:4,
            X = c(1, 2, 2, 1),
            Y = c(0, 0, 0, 0),
            Z = c(1, 1, 3, 3)
        )
    )

    expect_error(
        window__convert(dest, ep),
        "WINDOW.ID=200 TYPE=35 \\(missing WINDOW_TYPE_DATA table or required fields\\)"
    )
    DBI::dbWriteTable(
        dest,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = 35L,
            NAME = "High Performance Window",
            K = 2.0,
            SC = 0.4022989,
            LIGHT_TRANS_RATIO = 0.58
        )
    )

    expect_type(window <- window__convert(dest, ep), "list")
    # Native convection removes only film overrides, preserving the window
    # geometry and the source data used by optical and construction conversion.
    automatic <- window__convert(dest, ep, surface_convection = "energyplus")
    expect_false(
        "SurfaceProperty:ConvectionCoefficients" %in%
            automatic$objects$object$class_name
    )
    expect_equal(automatic$facts$table, window$facts$table)
    expect_equal(
        automatic$objects$value,
        window$objects$value[class_name == "FenestrationSurface:Detailed"]
    )
    expect_named(window$objects, c("object", "value"))
    expect_setequal(
        unique(window$objects$object$class_name),
        c(
            "FenestrationSurface:Detailed",
            "SurfaceProperty:ConvectionCoefficients"
        )
    )
    expect_s3_class(window$facts$table, "data.table")
    expect_equal(unique(window$facts$table$SURFACE_NAME), "Room Wall")
    expect_equal(
        unique(window$facts$table$CONSTRUCTION),
        "High Performance Window Simple Glazing Construction"
    )
    expect_equal(window$facts$table$POINT_X, c(2, 2, 1, 1))
    expect_equal(window$facts$table$POINT_Z, c(3, 1, 1, 3))
    convection <- window$objects$value[
        class_name == "SurfaceProperty:ConvectionCoefficients"
    ]
    expect_equal(
        convection[field_name == "Convection Coefficient 1", value_num],
        4.5
    )
    expect_equal(
        convection[field_name == "Convection Coefficient 2", value_num],
        17.8
    )

    # A valid aggregate window type replaces the detailed SYS_WINDOW reference
    # while leaving the fenestration geometry and host assignment unchanged.
    typed <- window__convert(dest, ep)
    expect_equal(
        unique(typed$facts$table$CONSTRUCTION),
        "High Performance Window Simple Glazing Construction"
    )

    # The same DeST middle-plane polygon represents both sides of an interzone
    # window, so conversion must create reciprocal EnergyPlus objects.
    DBI::dbExecute(dest, "UPDATE SURFACE SET TYPE = 0")
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET NAME = 'Room A Wall' WHERE SURFACE_ID = 10"
    )
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET NAME = 'Room B Wall' WHERE SURFACE_ID = 20"
    )
    pair <- window__convert(dest, ep)
    pair_table <- pair$facts$table
    pair_object <- unique(pair_table[, .(
        OUTPUT_PART_ID,
        NAME,
        BOUNDARY_OBJECT,
        SURFACE_NAME,
        SIDE,
        CONSTRUCTION
    )])

    expect_equal(
        pair$objects$object[, .N, by = "class_name"][
            class_name == "FenestrationSurface:Detailed",
            N
        ],
        2L
    )
    expect_setequal(pair_object$NAME, c("Window A [1]", "Window A [2]"))
    expect_equal(
        pair_object$BOUNDARY_OBJECT[match(
            c("Window A [1]", "Window A [2]"),
            pair_object$NAME
        )],
        c("Window A [2]", "Window A [1]")
    )
    expect_setequal(pair_object$SURFACE_NAME, c("Room A Wall", "Room B Wall"))
    expect_equal(
        unique(pair_object[SIDE == 1L]$CONSTRUCTION),
        "High Performance Window Simple Glazing Construction [Reverse]"
    )
    expect_equal(
        unique(pair_object[SIDE == 2L]$CONSTRUCTION),
        "High Performance Window Simple Glazing Construction"
    )
    pair_convection <- pair$objects$value[
        class_name == "SurfaceProperty:ConvectionCoefficients"
    ]
    expect_setequal(
        pair_convection[
            field_name == "Convection Coefficient 1",
            value_num
        ],
        c(17.8, 4.5)
    )
    expect_false(any(
        pair_convection$field_name == "Convection Coefficient 2 Location"
    ))
})

test_that("skips window conversion without WINDOW records", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    expect_null(window__convert(dest, ep))
})

test_that("rectangular windows stay intact on an intact host", {
    host <- data.table::data.table(
        ID = 10L,
        PART = 1L,
        NAME = "Wall",
        POINT_NO = 0:3,
        POINT_X = c(0, 4, 4, 0),
        POINT_Y = 0,
        POINT_Z = c(0, 0, 4, 4)
    )
    window <- data.table::data.table(
        OUTPUT_ID = "200-1",
        ID = 200L,
        SURFACE_ID = 10L,
        ORIGINAL_NAME = "Window",
        NAME = "Window",
        SIDE = 1L,
        INTERZONE = FALSE,
        BOUNDARY_OBJECT = NA_character_,
        POINT_NO = 0:3,
        POINT_X = c(1, 3, 3, 1),
        POINT_Y = 0,
        POINT_Z = c(1, 1, 3, 3)
    )

    split <- subsurface__split_by_surface(window, host)

    expect_equal(data.table::uniqueN(split$OUTPUT_PART_ID), 1L)
    expect_equal(nrow(split), 4L)
})

test_that("window clipping rejects invalid host-plane geometry", {
    host <- data.table::data.table(
        POINT_NO = 0:3,
        POINT_X = c(0, 4, 4, 0),
        POINT_Y = c(0, 0, 0.005, 0),
        POINT_Z = c(0, 0, 4, 4)
    )
    window <- data.table::data.table(
        POINT_NO = 0:3,
        POINT_X = c(1, 3, 3, 1),
        POINT_Y = 0,
        POINT_Z = c(1, 1, 3, 3)
    )
    expect_error(
        geom__clip_polygon(window, host),
        "host must be planar and convex"
    )

    host[, POINT_Y := 0]
    window[, POINT_Y := 0.001]
    expect_error(
        geom__clip_polygon(window, host),
        "not coplanar"
    )
})

test_that("interzone window pieces use the same canonical partition", {
    # The two room sides have opposite winding. Partitioning them independently
    # must not choose opposite quadrilateral diagonals for reciprocal pieces.
    side1_host <- data.table::data.table(
        ID = 10L,
        PART = 1L,
        NAME = "Wall A",
        POINT_NO = 0:3,
        POINT_X = c(0, 4, 4, 0),
        POINT_Y = 0,
        POINT_Z = c(0, 0, 4, 4)
    )
    side2_host <- data.table::copy(side1_host[4:1])
    side2_host[, `:=`(ID = 20L, NAME = "Wall B", POINT_NO = 0:3)]

    side1 <- data.table::data.table(
        OUTPUT_ID = "200-1",
        ID = 200L,
        SURFACE_ID = 10L,
        ORIGINAL_NAME = "Window",
        NAME = "Window",
        SIDE = 1L,
        INTERZONE = TRUE,
        BOUNDARY_OBJECT = NA_character_,
        POINT_NO = 0:3,
        POINT_X = c(1, 3, 2.5, 1),
        POINT_Y = 0,
        POINT_Z = c(1, 1, 3, 3)
    )
    side2 <- data.table::copy(side1[4:1])
    side2[, `:=`(
        OUTPUT_ID = "200-2",
        SURFACE_ID = 20L,
        SIDE = 2L,
        POINT_NO = 0:3
    )]
    split <- subsurface__split_by_surface(
        data.table::rbindlist(list(side1, side2)),
        data.table::rbindlist(list(side1_host, side2_host))
    )
    piece <- split[,
        .(
            VERTICES = paste(
                sort(sprintf(
                    "%.12f|%.12f|%.12f",
                    POINT_X,
                    POINT_Y,
                    POINT_Z
                )),
                collapse = ";"
            )
        ),
        by = .(SIDE, PIECE)
    ]
    side1_piece <- piece[SIDE == 1L][order(PIECE)]$VERTICES
    side2_piece <- piece[SIDE == 2L][order(PIECE)]$VERTICES

    expect_equal(length(side1_piece), 2L)
    expect_equal(side1_piece, side2_piece)
})

test_that("can convert windows from a real DeST model", {
    skip_on_cran()

    ep <- eplusr::empty_idf(23.1)
    src <- destep_test__unmultiplied_fixture()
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

    surface <- surface__convert(dest, ep)$facts$table
    expect_warning(
        window <- window__convert(dest, ep, surface),
        class = "destep_unsupported_solar_distribution"
    )
    tab <- window$facts$table

    expect_setequal(
        unique(window$objects$object$class_name),
        c(
            "FenestrationSurface:Detailed",
            "SurfaceProperty:ConvectionCoefficients"
        )
    )
    expected <- DBI::dbGetQuery(
        dest,
        "
        SELECT SUM(CASE
            WHEN S1.TYPE NOT IN (1, 2) AND S2.TYPE NOT IN (1, 2) THEN 2
            ELSE 1
        END) AS N
        FROM WINDOW W
        INNER JOIN MAIN_ENCLOSURE E ON W.OF_ENCLOSURE = E.ID
        LEFT JOIN SURFACE S1 ON E.SIDE1 = S1.SURFACE_ID
        LEFT JOIN SURFACE S2 ON E.SIDE2 = S2.SURFACE_ID
    "
    )$N
    expect_equal(data.table::uniqueN(tab$OUTPUT_ID), expected)
    expect_false(anyNA(tab$SURFACE_NAME))
    expect_false(anyNA(tab$CONSTRUCTION))
    expect_true(all(tab$POINT_NO %in% 0:3))

    window_normal <- tab[,
        as.list(geom__unit_normal(.SD)),
        by = .(OUTPUT_PART_ID, SURFACE_NAME)
    ]
    surface_normal <- surface[,
        as.list(geom__unit_normal(.SD)),
        by = .(OUTPUT_ID, NAME)
    ]
    parent <- match(window_normal$SURFACE_NAME, surface_normal$NAME)
    expect_false(anyNA(parent))
    expect_true(all(
        window_normal$V1 *
            surface_normal$V1[parent] +
            window_normal$V2 * surface_normal$V2[parent] +
            window_normal$V3 * surface_normal$V3[parent] >
            1.0 - 1e-6
    ))

    raw <- data.table::as.data.table(DBI::dbGetQuery(
        dest,
        "
        SELECT W.ID, L.POINT_NO, ROUND(P.X, 3) AS POINT_X,
            ROUND(P.Y, 3) AS POINT_Y, ROUND(P.Z, 3) AS POINT_Z
        FROM WINDOW W
        INNER JOIN PLANE PL ON W.MIDDLE_PLANE = PL.PLANE_ID
        INNER JOIN GEOMETRY G ON PL.GEOMETRY = G.GEOMETRY_ID
        INNER JOIN LOOP_POINT L ON G.BOUNDARY_LOOP_ID = L.LOOP_ID
        INNER JOIN POINT P ON L.POINT = P.POINT_ID
        ORDER BY W.ID, L.POINT_NO
    "
    ))
    source_area <- raw[, .(SOURCE_AREA = window__area(.SD)), by = "ID"]
    converted_area <- tab[,
        .(PIECE_AREA = window__area(.SD)),
        by = .(ID, OUTPUT_ID, OUTPUT_PART_ID)
    ][,
        .(CONVERTED_AREA = sum(PIECE_AREA)),
        by = .(ID, OUTPUT_ID)
    ]
    area <- source_area[converted_area, on = "ID"]
    expect_lt(max(abs(area$CONVERTED_AREA - area$SOURCE_AREA)), 1e-6)
})

test_that("converts exterior and interzone DeST doors", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "DEFAULT_SETTING",
        data.table::data.table(
            TABLE_NAME = character(),
            FIELD_NAME = character(),
            TYPE = integer(),
            LONG = integer()
        )
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.table::data.table(
            SURFACE_ID = c(10L, 20L, 11L, 21L),
            NAME = c(
                "Outside Host",
                "Room Wall",
                "Outside Door Face",
                "Room Door Face"
            ),
            TYPE = c(1L, 0L, 1L, 0L),
            AZIMUTH = c(180, 0, 180, 0),
            TILT = c(90, 90, 90, 90),
            ABSORB_COEF = c(0.7, 0.7, 0.7, 0.7),
            BLACKNESS = c(0.9, 0.9, 0.9, 0.9),
            VENTILATION_COEF = c(21.6, 1.8, 7.9, 2.6)
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.table::data.table(
            ID = 100L,
            SIDE1 = 10L,
            SIDE2 = 20L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SYS_DOOR",
        data.table::data.table(
            DOOR_ID = 4L,
            CNAME = "Opaque Door"
        )
    )
    DBI::dbWriteTable(
        dest,
        "DOOR",
        data.table::data.table(
            ID = 200L,
            NAME = "Door A",
            SIDE1 = 11L,
            SIDE2 = 21L,
            OF_ENCLOSURE = 100L,
            MIDDLE_PLANE = 300L,
            DOOR_CONSTRUCTION = 4L
        )
    )
    DBI::dbWriteTable(
        dest,
        "PLANE",
        data.table::data.table(
            PLANE_ID = 300L,
            GEOMETRY = 400L
        )
    )
    DBI::dbWriteTable(
        dest,
        "GEOMETRY",
        data.table::data.table(
            GEOMETRY_ID = 400L,
            BOUNDARY_LOOP_ID = 500L
        )
    )
    DBI::dbWriteTable(
        dest,
        "LOOP_POINT",
        data.table::data.table(
            LOOP_ID = 500L,
            POINT_NO = 0:3,
            POINT = 1:4
        )
    )
    DBI::dbWriteTable(
        dest,
        "POINT",
        data.table::data.table(
            POINT_ID = 1:4,
            X = c(1, 2, 2, 1),
            Y = c(0, 0, 0, 0),
            Z = c(1, 1, 3, 3)
        )
    )

    converted <- door__convert(dest, ep)
    automatic <- door__convert(dest, ep, surface_convection = "energyplus")
    expect_false(
        "SurfaceProperty:ConvectionCoefficients" %in%
            automatic$objects$object$class_name
    )
    expect_equal(automatic$facts$table, converted$facts$table)
    expect_equal(
        automatic$objects$value,
        converted$objects$value[class_name == "FenestrationSurface:Detailed"]
    )
    table <- converted$facts$table

    expect_setequal(
        unique(converted$objects$object$class_name),
        c(
            "FenestrationSurface:Detailed",
            "SurfaceProperty:ConvectionCoefficients"
        )
    )
    expect_equal(
        converted$objects$value[field_name == "Surface Type", value_chr],
        "Door"
    )
    expect_equal(unique(table$SURFACE_NAME), "Room Wall")
    expect_equal(unique(table$CONSTRUCTION), "Opaque Door")
    expect_equal(table$POINT_X, c(2, 2, 1, 1))
    expect_equal(table$POINT_Z, c(3, 1, 1, 3))
    expect_equal(
        table[, geom__polygon_area(.SD), by = OUTPUT_PART_ID]$V1,
        2.0
    )
    convection <- converted$objects$value[
        class_name == "SurfaceProperty:ConvectionCoefficients"
    ]
    expect_equal(
        convection[field_name == "Convection Coefficient 1", value_num],
        2.6
    )
    expect_equal(
        convection[field_name == "Convection Coefficient 2", value_num],
        7.9
    )

    # Changing only the host must not overwrite the independent door faces.
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET ABSORB_COEF = 0.1 WHERE SURFACE_ID = 10"
    )
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET ABSORB_COEF = 0.6 WHERE SURFACE_ID = 20"
    )
    properties <- door__convert(dest, ep)$facts$table
    expect_equal(unique(properties$INSIDE_SOLAR_ABSORPTANCE), 0.7)
    expect_equal(unique(properties$OUTSIDE_SOLAR_ABSORPTANCE), 0.7)
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET ABSORB_COEF = 0.1, BLACKNESS = 0.8
         WHERE SURFACE_ID = 11"
    )
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET ABSORB_COEF = 0.6, BLACKNESS = 0.85
         WHERE SURFACE_ID = 21"
    )
    properties <- door__convert(dest, ep)$facts$table
    expect_equal(unique(properties$INSIDE_SOLAR_ABSORPTANCE), 0.6)
    expect_equal(unique(properties$OUTSIDE_SOLAR_ABSORPTANCE), 0.1)
    expect_match(
        unique(properties$CONSTRUCTION),
        "Opaque Door [DeST i-a0.6-e0.85 o-a0.1-e0.8]",
        fixed = TRUE
    )
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET ABSORB_COEF = 0.7, BLACKNESS = 0.9"
    )

    # A missing/invalid door film is diagnosed, never replaced by a valid host.
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET VENTILATION_COEF = 0 WHERE SURFACE_ID = 21"
    )
    expect_error(door__convert(dest, ep), "convection coefficients")
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET VENTILATION_COEF = 2.6 WHERE SURFACE_ID = 21"
    )

    # A shared door must produce reciprocal subsurfaces with opposite layer
    # directions and explicit outside-boundary references.
    DBI::dbExecute(dest, "UPDATE SURFACE SET TYPE = 0")
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET NAME = 'Room A Wall' WHERE SURFACE_ID = 10"
    )
    DBI::dbExecute(
        dest,
        "UPDATE SURFACE SET NAME = 'Room B Wall' WHERE SURFACE_ID = 20"
    )
    pair <- door__convert(dest, ep)
    pair_table <- unique(pair$facts$table[, .(
        NAME,
        BOUNDARY_OBJECT,
        SURFACE_NAME,
        SIDE,
        CONSTRUCTION
    )])

    expect_equal(
        pair$objects$object[, .N, by = "class_name"][
            class_name == "FenestrationSurface:Detailed",
            N
        ],
        2L
    )
    expect_setequal(pair_table$NAME, c("Door A [1]", "Door A [2]"))
    expect_equal(
        pair_table$BOUNDARY_OBJECT[match(
            c("Door A [1]", "Door A [2]"),
            pair_table$NAME
        )],
        c("Door A [2]", "Door A [1]")
    )
    expect_setequal(
        pair_table$SURFACE_NAME,
        c("Room A Wall", "Room B Wall")
    )
    expect_equal(
        unique(pair_table[SIDE == 1L]$CONSTRUCTION),
        "Opaque Door [Reverse]"
    )
    expect_equal(
        unique(pair_table[SIDE == 2L]$CONSTRUCTION),
        "Opaque Door"
    )
})

test_that("skips door conversion without DOOR records", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    expect_null(door__convert(dest, ep))
})

test_that("converts default-resolved glazed doors to valid GlassDoor glazing-only constructions", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "DEFAULT_SETTING",
        data.table::data.table(
            TABLE_NAME = "DOOR",
            FIELD_NAME = "DOOR_CONSTRUCTION",
            TYPE = 2L,
            LONG = 4L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.table::data.table(
            SURFACE_ID = c(10L, 20L, 11L, 21L),
            NAME = c(
                "Outside Host",
                "Room Wall",
                "Outside Door Face",
                "Room Door Face"
            ),
            TYPE = c(1L, 0L, 1L, 0L),
            AZIMUTH = c(180, 0, 180, 0),
            TILT = c(90, 90, 90, 90),
            ABSORB_COEF = c(0.6, 0.6, 0.2, 0.4),
            BLACKNESS = c(0.9, 0.9, 0.85, 0.85),
            VENTILATION_COEF = c(21.6, 1.8, 7.9, 2.6)
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.table::data.table(
            ID = 100L,
            SIDE1 = 10L,
            SIDE2 = 20L,
            CONSTRUCTION = 0L,
            KIND = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SYS_DOOR",
        data.table::data.table(
            DOOR_ID = 4L,
            CNAME = "Balcony Glazed Door",
            MATERIAL_ID = 62L,
            GAP_LENGTH = 25.3,
            GLASS_RAT = 0.3,
            APP_ID = 1L,
            APP_FLAG = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SYS_MATERIAL",
        data.table::data.table(
            MATERIAL_ID = 62L,
            CNAME = "Wood Frame",
            CONDUCTIVITY = 0.14,
            DENSITY = 500,
            SPECIFIC_HEAT = 2510
        )
    )
    DBI::dbWriteTable(
        dest,
        "SYS_APP_MATERIAL",
        data.table::data.table(
            APP_MATERIAL_ID = 1L,
            CNAME = "Clear Glass",
            THICK = 3,
            CONDUCTIVITY = 0.9,
            DENSITY = 2500,
            SPECIFIC_HEAT = 750,
            GROUP_ID = "普通玻璃",
            EX_COEF = 0.045,
            RF_COEF = 1.5,
            EMISSIVITY = 0.84
        )
    )
    DBI::dbWriteTable(
        dest,
        "DOOR",
        data.table::data.table(
            ID = 200L,
            NAME = "Glazed Door A",
            SIDE1 = 11L,
            SIDE2 = 21L,
            OF_ENCLOSURE = 100L,
            MIDDLE_PLANE = 300L,
            DOOR_CONSTRUCTION = 0L
        )
    )
    DBI::dbWriteTable(
        dest,
        "PLANE",
        data.table::data.table(PLANE_ID = 300L, GEOMETRY = 400L)
    )
    DBI::dbWriteTable(
        dest,
        "GEOMETRY",
        data.table::data.table(GEOMETRY_ID = 400L, BOUNDARY_LOOP_ID = 500L)
    )
    DBI::dbWriteTable(
        dest,
        "LOOP_POINT",
        data.table::data.table(LOOP_ID = 500L, POINT_NO = 0:3, POINT = 1:4)
    )
    DBI::dbWriteTable(
        dest,
        "POINT",
        data.table::data.table(
            POINT_ID = 1:4,
            X = c(1, 2, 2, 1),
            Y = c(0, 0, 0, 0),
            Z = c(1, 1, 3, 3)
        )
    )

    # Default-resolved glazed door must resolve LAYER_NO = 1 via DR CTE.
    layers <- const__door_layers(dest)
    expect_equal(layers[layers$LAYER_NO == 1L, "MATERIAL_NAME"], "Clear Glass")

    # Glazed door emits GlassDoor with glazing-only Construction (no opaque mix).
    door_out <- door__convert(dest, ep)
    expect_identical(
        door_out$objects$value[field_name == "Surface Type", value_chr],
        "GlassDoor"
    )
    expect_identical(
        unique(door_out$facts$table$CONSTRUCTION),
        "Balcony Glazed Door"
    )

    # Construction table contains only glazing material and warns on partial GLASS_RAT.
    data.table::setDT(layers)
    data.table::set(
        layers,
        NULL,
        "MATERIAL_NAME",
        const__format_thickness_names(layers$MATERIAL_NAME, layers$LENGTH)
    )
    expect_warning(
        door_obj <- const__door_objects(layers),
        class = "destep_glazed_door_approximation"
    )
    expect_equal(nrow(door_obj$material), 0L)
    expect_equal(nrow(door_obj$glazing), 1L)
    expect_identical(
        door_obj$construction[name == "Balcony Glazed Door", value][[1L]],
        c("Balcony Glazed Door", "Clear Glass 3mm")
    )
})

test_that("subsurface__split_by_surface fast path preserves parity with general clipping", {
    host <- data.table::data.table(
        ID = 10L,
        PART = 1L,
        NAME = "Wall A",
        POINT_NO = 0:3,
        POINT_X = c(0, 6, 6, 0),
        POINT_Y = 0.0,
        POINT_Z = c(0, 0, 4, 4)
    )
    # Two interior rectangles with opposite input winding plus one boundary-
    # touching rectangle and one non-rectangular trapezoid on the same host.
    make_win <- function(oid, id, name, x, z) {
        data.table::data.table(
            OUTPUT_ID = oid,
            ID = id,
            SURFACE_ID = 10L,
            ORIGINAL_NAME = name,
            NAME = name,
            SIDE = 1L,
            INTERZONE = FALSE,
            BOUNDARY_OBJECT = NA_character_,
            POINT_NO = seq_along(x) - 1L,
            POINT_X = x,
            POINT_Y = 0.0,
            POINT_Z = z
        )
    }
    wins <- data.table::rbindlist(list(
        make_win("1-1", 1L, "Rect CCW", c(0.5, 2.0, 2.0, 0.5), c(1, 1, 3, 3)),
        make_win("2-1", 2L, "Rect CW", c(2.5, 2.5, 4.0, 4.0), c(1, 3, 3, 1)),
        make_win(
            "3-1",
            3L,
            "Boundary",
            c(0.0, 1.0, 1.0, 0.0),
            c(0.5, 0.5, 1.5, 1.5)
        ),
        make_win("4-1", 4L, "Trap", c(4.5, 5.5, 5.2, 4.5), c(1, 1, 3, 3))
    ))
    profile <- eplus_geom__profile()
    res <- subsurface__split_by_surface(wins, host, profile)

    # Interior rectangles keep 4 canonicalized vertices identical to geom__clip_polygon.
    for (oid in c("1-1", "2-1")) {
        got <- res[OUTPUT_ID == oid, .(POINT_X, POINT_Y, POINT_Z, POINT_NO)]
        exp <- geom__canonicalize_polygon(
            geom__clip_polygon(wins[OUTPUT_ID == oid], host, profile),
            profile$normal_magnitude
        )[, .(POINT_X, POINT_Y, POINT_Z, POINT_NO)]
        expect_equal(got, exp, tolerance = 1e-12)
    }
    # Boundary-touching window falls through to clipping and gets inset.
    b_got <- res[OUTPUT_ID == "3-1"]
    expect_equal(nrow(b_got), 4L)
    expect_true(all(b_got$POINT_X > 0.0))
    # Non-rectangular trapezoid falls through and triangulates into 2 pieces.
    expect_equal(data.table::uniqueN(res[OUTPUT_ID == "4-1"]$PIECE), 2L)

    # Off-plane interior rectangle raises coplanarity error via geometry seam.
    off_plane <- make_win("5-1", 5L, "OffPlane", c(1, 2, 2, 1), c(1, 1, 3, 3))
    data.table::set(off_plane, NULL, "POINT_Y", 0.01)
    expect_error(
        subsurface__split_by_surface(off_plane, host, profile),
        "not coplanar"
    )
})

test_that("subsurface__convert runs Newell once on fast-path rectangles and handles mixed fast/slow sets", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(dest, "BUILDING", data.frame(SOUTH_DIRECTION = 270.0))

    host <- data.table::data.table(
        ID = 10L,
        PART = 1L,
        NAME = "Wall",
        POINT_NO = 0:3,
        POINT_X = c(0, 6, 6, 0),
        POINT_Y = 0.0,
        POINT_Z = c(0, 0, 4, 4)
    )
    make_src <- function(id, name, x, z) {
        data.table::data.table(
            ID = id,
            NAME = name,
            CONSTRUCTION = "WinConst",
            SIDE1_SURFACE_ID = 10L,
            SIDE1_SURFACE_NAME = "Wall",
            SIDE1_SURFACE_TYPE = 0L,
            SIDE1_AZIMUTH = 0.0,
            SIDE1_TILT = 90.0,
            SIDE1_CONVECTION_COEFFICIENT = 3.0,
            SIDE2_SURFACE_ID = 20L,
            SIDE2_SURFACE_NAME = "OutWall",
            SIDE2_SURFACE_TYPE = 1L,
            SIDE2_AZIMUTH = 180.0,
            SIDE2_TILT = 90.0,
            SIDE2_CONVECTION_COEFFICIENT = 18.0,
            POINT_NO = 0:3,
            POINT_X = x,
            POINT_Y = 0.0,
            POINT_Z = z
        )
    }

    # Pure fast-path batch: exactly 1 geom__newell_by_group call and 0 geom__coord_key calls.
    fast_src <- data.table::rbindlist(list(
        make_src(1L, "FastA", c(1, 2, 2, 1), c(1, 1, 3, 3)),
        make_src(2L, "FastB", c(3, 4, 4, 3), c(1, 1, 3, 3))
    ))
    newell_group_calls <- 0L
    coord_key_calls <- 0L
    orig_ng <- geom__newell_by_group
    orig_ck <- geom__coord_key
    local_mocked_bindings(
        geom__newell_by_group = function(x, y, z, g) {
            newell_group_calls <<- newell_group_calls + 1L
            orig_ng(x, y, z, g)
        },
        geom__coord_key = function(x, y, z) {
            coord_key_calls <<- coord_key_calls + 1L
            orig_ck(x, y, z)
        }
    )
    fast_res <- subsurface__convert(
        fast_src,
        dest,
        ep,
        "Window",
        surface = host,
        compile = FALSE
    )
    expect_identical(newell_group_calls, 1L)
    expect_identical(coord_key_calls, 0L)
    expect_identical(names(fast_res$facts$table)[[1L]], "OUTPUT_PART_ID")
    expect_equal(
        fast_res$facts$table[ID == 1L]$POINT_X,
        c(2, 2, 1, 1),
        tolerance = 1e-12
    )
    expect_equal(
        fast_res$facts$table[ID == 1L]$POINT_Z,
        c(3, 1, 1, 3),
        tolerance = 1e-12
    )

    # Mixed fast-path + slow-path (boundary-touching + trapezoid) preserves exact
    # column order, row order, and outward normals on every emitted piece.
    mixed_src <- data.table::rbindlist(list(
        make_src(1L, "FastA", c(1, 2, 2, 1), c(1, 1, 3, 3)),
        make_src(2L, "Touch", c(0, 1, 1, 0), c(1, 1, 2, 2)),
        make_src(3L, "Trap", c(4, 5.5, 5, 4), c(1, 1, 3, 3))
    ))
    mixed_res <- subsurface__convert(
        mixed_src,
        dest,
        ep,
        "Window",
        surface = host,
        compile = FALSE
    )
    tab <- mixed_res$facts$table
    expect_identical(names(tab)[[1L]], "OUTPUT_PART_ID")
    expect_equal(data.table::uniqueN(tab[ID == 1L]$OUTPUT_PART_ID), 1L)
    expect_equal(data.table::uniqueN(tab[ID == 2L]$OUTPUT_PART_ID), 1L)
    expect_equal(data.table::uniqueN(tab[ID == 3L]$OUTPUT_PART_ID), 2L)
    normals <- tab[, as.list(geom__unit_normal(.SD)), by = OUTPUT_PART_ID]
    expect_true(all(abs(normals$V2 - 1.0) < 1e-12))
})
