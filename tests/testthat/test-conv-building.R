test_that("can convert 'Building'", {
    skip_on_cran()

    ep <- eplusr::empty_idf(23.1)
    eplusr::use_idd(23.1, "auto")

    dest <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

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
})

test_that("DeST south direction maps to EnergyPlus north axis", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))

    expect_equal(building__north_axis(dest), 0)
    DBI::dbExecute(dest, "UPDATE ENVIRONMENT SET SOUTH_DIRECTION = 0")
    expect_equal(building__north_axis(dest), 90)
    expect_equal(
        unlist(geom__expected_surface_normal(0, 90, 0), use.names = FALSE),
        c(-1, 0, 0),
        tolerance = 1e-12
    )
})

test_that("building__convert formats multi-element invalid 'which' cleanly", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "Office")
    )
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))

    expect_error(
        building__convert(dest, ep, integer()),
        "non-empty integer or character"
    )
    expect_error(building__convert(dest, ep, c(0L, 5L)), "found: 0, 5\\.")
    expect_error(
        building__convert(dest, ep, c("Office", "MissingA", "MissingB")),
        "'MissingA', 'MissingB'.*Available names: Office"
    )
})

test_that("building__convert rejects multiple buildings and conv__version_comment handles missing VERSION_CONTROL", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(BUILDING_ID = 1:2, NAME = c("North Wing", "South Wing"))
    )
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))

    expect_error(
        building__convert(dest, ep),
        class = "destep_multiple_buildings"
    )
    expect_error(
        building__convert(dest, ep, c(1L, 2L)),
        class = "destep_multiple_buildings"
    )
    single <- building__convert(dest, ep, "South Wing")
    expect_identical(single$facts$table$NAME, "South Wing")
    expect_null(conv__version_comment(dest, ep))
})

test_that("building__south_direction caches per active conversion", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 180))

    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)
    expect_equal(building__south_direction(dest), 180)

    DBI::dbExecute(dest, "UPDATE ENVIRONMENT SET SOUTH_DIRECTION = 90")
    expect_equal(building__south_direction(dest), 180)

    conv__cache_clear(dest)
    expect_equal(building__south_direction(dest), 90)
})

test_that("building__resolve_solar_distribution handles convex, non-convex, mixed, interior-window, and explicit modes", {
    make_prism <- function(room, xy, oid_start = 1L) {
        n <- nrow(xy)
        rows <- vector("list", n + 2L)
        fl <- xy[rev(seq_len(n)), , drop = FALSE]
        rows[[1L]] <- data.table::data.table(
            OUTPUT_ID = oid_start,
            NAME = paste0(room, "_Floor"),
            ROOM = room,
            TYPE = "Floor",
            BOUNDARY = "Outdoors",
            BOUNDARY_OBJECT = NA_character_,
            POINT_NO = seq_len(n) - 1L,
            POINT_X = fl[, 1L],
            POINT_Y = fl[, 2L],
            POINT_Z = rep(0, n)
        )
        rows[[2L]] <- data.table::data.table(
            OUTPUT_ID = oid_start + 1L,
            NAME = paste0(room, "_Roof"),
            ROOM = room,
            TYPE = "Roof",
            BOUNDARY = "Outdoors",
            BOUNDARY_OBJECT = NA_character_,
            POINT_NO = seq_len(n) - 1L,
            POINT_X = xy[, 1L],
            POINT_Y = xy[, 2L],
            POINT_Z = rep(3, n)
        )
        for (k in seq_len(n)) {
            p1 <- xy[k, ]
            p2 <- xy[(k %% n) + 1L, ]
            rows[[k + 2L]] <- data.table::data.table(
                OUTPUT_ID = oid_start + 1L + k,
                NAME = sprintf("%s_W%d", room, k),
                ROOM = room,
                TYPE = "Wall",
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                POINT_NO = 0:3,
                POINT_X = c(p1[[1L]], p1[[1L]], p2[[1L]], p2[[1L]]),
                POINT_Y = c(p1[[2L]], p1[[2L]], p2[[2L]], p2[[2L]]),
                POINT_Z = c(3, 0, 0, 3)
            )
        }
        data.table::rbindlist(rows)
    }

    box_xy <- matrix(c(0, 0, 4, 0, 4, 4, 0, 4), ncol = 2L, byrow = TRUE)
    l_xy <- matrix(
        c(10, 0, 14, 0, 14, 2, 12, 2, 12, 4, 10, 4),
        ncol = 2L,
        byrow = TRUE
    )
    surf <- rbind(
        make_prism("ConvexRoom", box_xy, 1L),
        make_prism("LCorridor", l_xy, 100L)
    )
    win_convex <- data.table::data.table(
        NAME = "W_Ext",
        SURFACE_NAME = "ConvexRoom_W1",
        BOUNDARY_OBJECT = NA_character_
    )

    # 1. Convex sunlit room + windowless L-shaped corridor -> FullInteriorAndExterior
    res_mixed <- building__resolve_solar_distribution(
        "auto",
        surf,
        win_convex
    )
    expect_identical(res_mixed$effective, "FullInteriorAndExterior")
    expect_identical(res_mixed$selection, "auto_convex")
    expect_identical(res_mixed$n_solar_zones, 1L)
    expect_identical(res_mixed$n_nonconvex_zones, 0L)

    # 2. Zero exterior windows -> FullExterior (auto_no_exterior_windows)
    res_nowin <- building__resolve_solar_distribution(
        "auto",
        surf,
        data.table::data.table(
            NAME = character(),
            SURFACE_NAME = character(),
            BOUNDARY_OBJECT = character()
        )
    )
    expect_identical(res_nowin$effective, "FullExterior")
    expect_identical(res_nowin$selection, "auto_no_exterior_windows")
    expect_identical(res_nowin$n_solar_zones, 0L)

    # 3. Window on L-shaped room -> auto safely falls back to FullExterior
    win_l <- rbind(
        win_convex,
        data.table::data.table(
            NAME = "W_L",
            SURFACE_NAME = "LCorridor_W1",
            BOUNDARY_OBJECT = NA_character_
        )
    )
    res_l <- building__resolve_solar_distribution("auto", surf, win_l)
    expect_identical(res_l$effective, "FullExterior")
    expect_identical(res_l$selection, "auto_nonconvex_fallback")
    expect_identical(res_l$n_solar_zones, 2L)
    expect_identical(res_l$n_nonconvex_zones, 1L)

    # 4. Interior window linking sunlit convex room to L-shaped room propagates check
    surf_linked <- data.table::copy(surf)
    surf_linked[
        NAME == "ConvexRoom_W3",
        c("BOUNDARY", "BOUNDARY_OBJECT") := .("Surface", "LCorridor_W1")
    ]
    surf_linked[
        NAME == "LCorridor_W1",
        c("BOUNDARY", "BOUNDARY_OBJECT") := .("Surface", "ConvexRoom_W3")
    ]
    win_int <- rbind(
        win_convex,
        data.table::data.table(
            NAME = "W_Int",
            SURFACE_NAME = "ConvexRoom_W3",
            BOUNDARY_OBJECT = "W_Int_Peer"
        )
    )
    res_int <- building__resolve_solar_distribution(
        "auto",
        surf_linked,
        win_int
    )
    expect_identical(res_int$effective, "FullExterior")
    expect_identical(res_int$selection, "auto_nonconvex_fallback")
    expect_identical(res_int$n_solar_zones, 2L)

    # 5. Expanded ::L<k> zone inherits source unclosed-room flag
    surf_exp <- make_prism("Room::L1", box_xy, 1L)
    win_exp <- data.table::data.table(
        NAME = "W_Exp",
        SURFACE_NAME = "Room::L1_W1",
        BOUNDARY_OBJECT = NA_character_
    )
    res_exp_unclosed <- building__resolve_solar_distribution(
        "auto",
        surf_exp,
        win_exp,
        unclosed_rooms = "Room"
    )
    expect_identical(res_exp_unclosed$effective, "FullExterior")
    expect_identical(res_exp_unclosed$selection, "auto_nonconvex_fallback")

    # 6. Explicit overrides: full_exterior forces FullExterior; full_interior_and_exterior warns on non-convex
    res_force_ext <- building__resolve_solar_distribution(
        "full_exterior",
        surf,
        win_convex
    )
    expect_identical(res_force_ext$effective, "FullExterior")
    expect_identical(res_force_ext$selection, "explicit_option")

    w_nonconvex <- NULL
    res_force_fie <- withCallingHandlers(
        building__resolve_solar_distribution(
            "full_interior_and_exterior",
            surf,
            win_l
        ),
        destep_nonconvex_solar_distribution = function(w) {
            w_nonconvex <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(w_nonconvex, "destep_nonconvex_solar_distribution")
    expect_identical(w_nonconvex$zones$ZONE, "LCorridor")
    expect_identical(res_force_fie$effective, "FullInteriorAndExterior")
    expect_identical(res_force_fie$selection, "explicit_option")

    # 7. building__convert emits requested Solar Distribution field into Building object
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "SolarTest")
    )
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))
    bld_fie <- building__convert(
        dest,
        ep,
        solar_distribution = "FullInteriorAndExterior"
    )
    sd_val <- bld_fie$objects$value[
        field_index ==
            ep$definition("Building")$field_index("Solar Distribution"),
        value_chr
    ]
    expect_identical(sd_val, "FullInteriorAndExterior")
})
