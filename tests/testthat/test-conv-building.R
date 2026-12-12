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

test_that("building__resolve_solar_distribution handles convex, non-convex, GlassDoor, interior-window, open-shell, and explicit modes", {
    box_xy <- geom_test__box_xy()
    l_xy <- geom_test__l_xy()
    surf <- rbind(
        geom_test__prism_surfaces("ConvexRoom", box_xy, oid_start = 1L),
        geom_test__prism_surfaces("LCorridor", l_xy, oid_start = 100L)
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

    # 2. Zero exterior windows or GlassDoors -> FullExterior (auto_no_exterior_glazing)
    empty_win <- data.table::data.table(
        NAME = character(),
        SURFACE_NAME = character(),
        BOUNDARY_OBJECT = character()
    )
    res_nowin <- building__resolve_solar_distribution(
        "auto",
        surf,
        empty_win
    )
    expect_identical(res_nowin$effective, "FullExterior")
    expect_identical(res_nowin$selection, "auto_no_exterior_glazing")
    expect_identical(res_nowin$n_solar_zones, 0L)

    # 3. GlassDoor openings are included alongside windows; opaque Doors are ignored
    doors_convex_gd <- data.table::data.table(
        NAME = c("GD_Convex", "Opaque_L"),
        SURFACE_TYPE = c("GlassDoor", "Door"),
        SURFACE_NAME = c("ConvexRoom_W1", "LCorridor_W1"),
        BOUNDARY_OBJECT = c(NA_character_, NA_character_)
    )
    res_gd_convex <- building__resolve_solar_distribution(
        "auto",
        surf,
        empty_win,
        door_table = doors_convex_gd
    )
    expect_identical(res_gd_convex$effective, "FullInteriorAndExterior")
    expect_identical(res_gd_convex$selection, "auto_convex")
    expect_identical(res_gd_convex$zones$ZONE, "ConvexRoom")

    doors_nonconvex_gd <- data.table::data.table(
        NAME = "GD_L",
        SURFACE_TYPE = "GlassDoor",
        SURFACE_NAME = "LCorridor_W1",
        BOUNDARY_OBJECT = NA_character_
    )
    res_gd_l <- building__resolve_solar_distribution(
        "auto",
        surf,
        win_convex,
        door_table = doors_nonconvex_gd
    )
    expect_identical(res_gd_l$effective, "FullExterior")
    expect_identical(res_gd_l$selection, "auto_nonconvex_fallback")
    expect_identical(res_gd_l$n_solar_zones, 2L)
    expect_identical(res_gd_l$n_nonconvex_zones, 1L)

    # 4. Window on L-shaped room -> auto safely falls back to FullExterior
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

    # 5. Paired interior window (or paired interior GlassDoor) linking convex room
    #    to L-shaped room propagates check; unpaired opening does not traverse
    surf_linked <- data.table::copy(surf)
    surf_linked[
        NAME == "ConvexRoom_W3",
        c("BOUNDARY", "BOUNDARY_OBJECT") := .("Surface", "LCorridor_W1")
    ]
    surf_linked[
        NAME == "LCorridor_W1",
        c("BOUNDARY", "BOUNDARY_OBJECT") := .("Surface", "ConvexRoom_W3")
    ]
    win_int_unpaired <- rbind(
        win_convex,
        data.table::data.table(
            NAME = "W_Int_Orphan",
            SURFACE_NAME = "ConvexRoom_W3",
            BOUNDARY_OBJECT = "Missing_Peer"
        )
    )
    res_unpaired <- building__resolve_solar_distribution(
        "auto",
        surf_linked,
        win_int_unpaired
    )
    expect_identical(res_unpaired$effective, "FullInteriorAndExterior")
    expect_identical(res_unpaired$selection, "auto_convex")
    expect_identical(res_unpaired$n_solar_zones, 1L)

    win_int <- rbind(
        win_convex,
        data.table::data.table(
            NAME = c("W_Int", "W_Int_Peer"),
            SURFACE_NAME = c("ConvexRoom_W3", "LCorridor_W1"),
            BOUNDARY_OBJECT = c("W_Int_Peer", "W_Int")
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

    # One-way non-reciprocal opening (A -> B, B -> NA) must not propagate
    win_int_oneway <- rbind(
        win_convex,
        data.table::data.table(
            NAME = c("W_Int", "W_Int_Peer"),
            SURFACE_NAME = c("ConvexRoom_W3", "LCorridor_W1"),
            BOUNDARY_OBJECT = c("W_Int_Peer", NA_character_)
        )
    )
    res_oneway <- building__resolve_solar_distribution(
        "auto",
        surf_linked,
        win_int_oneway
    )
    expect_identical(res_oneway$effective, "FullInteriorAndExterior")
    expect_identical(res_oneway$selection, "auto_convex")
    expect_identical(res_oneway$n_solar_zones, 1L)

    # Duplicate opening name on a different surface does not hide a valid paired
    # interior glazing link when matched by composite (NAME, SURFACE_NAME) key
    gd_dup_name <- data.table::data.table(
        NAME = "W_Int_Peer",
        SURFACE_TYPE = "GlassDoor",
        SURFACE_NAME = "ConvexRoom_W1",
        BOUNDARY_OBJECT = NA_character_
    )
    res_dup_ok <- building__resolve_solar_distribution(
        "auto",
        surf_linked,
        win_int,
        door_table = gd_dup_name
    )
    expect_identical(res_dup_ok$effective, "FullExterior")
    expect_identical(res_dup_ok$selection, "auto_nonconvex_fallback")
    expect_identical(res_dup_ok$n_solar_zones, 2L)

    # Paired interior GlassDoor propagation
    gd_int <- data.table::data.table(
        NAME = c("GD_Int", "GD_Int_Peer"),
        SURFACE_TYPE = c("GlassDoor", "GlassDoor"),
        SURFACE_NAME = c("ConvexRoom_W3", "LCorridor_W1"),
        BOUNDARY_OBJECT = c("GD_Int_Peer", "GD_Int")
    )
    res_gd_int <- building__resolve_solar_distribution(
        "auto",
        surf_linked,
        win_convex,
        door_table = gd_int
    )
    expect_identical(res_gd_int$effective, "FullExterior")
    expect_identical(res_gd_int$selection, "auto_nonconvex_fallback")
    expect_identical(res_gd_int$n_solar_zones, 2L)

    # 6. Shell with an EnergyPlus 1 cm edge-closure gap is caught directly on final geometry
    surf_gap <- geom_test__prism_surfaces("Room::L1", box_xy, oid_start = 1L)
    surf_gap[NAME == "Room::L1_Roof" & POINT_NO == 0L, POINT_Z := 3.05]
    win_gap <- data.table::data.table(
        NAME = "W_Gap",
        SURFACE_NAME = "Room::L1_W1",
        BOUNDARY_OBJECT = NA_character_
    )
    res_gap <- building__resolve_solar_distribution("auto", surf_gap, win_gap)
    expect_identical(res_gap$effective, "FullExterior")
    expect_identical(res_gap$selection, "auto_nonconvex_fallback")
    expect_identical(res_gap$zones$REASON, "unclosed")

    # 6b. Unsorted POINT_NO rows in surface_table still certify convex closure cleanly
    surf_shuffled <- surf[rev(seq_len(nrow(surf)))]
    res_shuffled <- building__resolve_solar_distribution(
        "auto",
        surf_shuffled,
        win_convex
    )
    expect_identical(res_shuffled$effective, "FullInteriorAndExterior")
    expect_identical(res_shuffled$selection, "auto_convex")

    # 7. Explicit overrides: full_exterior forces FullExterior; full_interior_and_exterior warns on non-convex
    res_force_ext <- building__resolve_solar_distribution(
        "full_exterior",
        surf,
        win_convex
    )
    expect_identical(res_force_ext$effective, "FullExterior")
    expect_identical(res_force_ext$selection, "explicit_option")

    cap_fie <- geom_test__capture_nonconvex_warning(
        building__resolve_solar_distribution(
            "full_interior_and_exterior",
            surf,
            win_l
        )
    )
    expect_s3_class(cap_fie$warning, "destep_nonconvex_solar_distribution")
    expect_identical(cap_fie$warning$zones$ZONE, "LCorridor")
    expect_identical(cap_fie$value$effective, "FullInteriorAndExterior")
    expect_identical(cap_fie$value$selection, "explicit_option")

    # 8. building__convert emits requested Solar Distribution field into Building object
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
