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

test_that("building__resolve_solar_distribution handles convex, glazing, paired interior links, and explicit modes", {
    surf <- rbind(
        geom_test__prism_surfaces(
            "ConvexRoom",
            geom_test__box_xy(),
            oid_start = 1L
        ),
        geom_test__prism_surfaces(
            "LCorridor",
            geom_test__l_xy(),
            oid_start = 100L
        )
    )
    win_ext <- data.table::data.table(
        NAME = "W_Ext",
        SURFACE_NAME = "ConvexRoom_W1",
        BOUNDARY_OBJECT = NA_character_
    )
    empty_win <- win_ext[0L]

    # 1. Convex sunlit room (shuffled POINT_NO) + windowless L-corridor -> auto_convex
    res_ok <- building__resolve_solar_distribution(
        "auto",
        surf[rev(seq_len(nrow(surf)))],
        win_ext
    )
    expect_identical(
        c(res_ok$effective, res_ok$selection),
        c("FullInteriorAndExterior", "auto_convex")
    )
    expect_identical(
        c(res_ok$n_solar_zones, res_ok$n_nonconvex_zones),
        c(1L, 0L)
    )

    # 2. Zero exterior glazing -> auto_no_exterior_glazing
    res_none <- building__resolve_solar_distribution("auto", surf, empty_win)
    expect_identical(
        c(res_none$effective, res_none$selection),
        c("FullExterior", "auto_no_exterior_glazing")
    )
    expect_identical(res_none$n_solar_zones, 0L)

    # 3. GlassDoor counts as solar glazing; opaque Door is ignored
    doors_mix <- data.table::data.table(
        NAME = c("GD_Convex", "Opaque_L"),
        SURFACE_TYPE = c("GlassDoor", "Door"),
        SURFACE_NAME = c("ConvexRoom_W1", "LCorridor_W1"),
        BOUNDARY_OBJECT = NA_character_
    )
    res_gd <- building__resolve_solar_distribution(
        "auto",
        surf,
        empty_win,
        door_table = doors_mix
    )
    expect_identical(res_gd$selection, "auto_convex")
    expect_identical(res_gd$zones$ZONE, "ConvexRoom")

    # 4. Reciprocal paired interior glazing propagates to LCorridor (even with
    #    duplicate opening name on another surface); one-way link does not
    surf_link <- data.table::copy(surf)
    surf_link[
        NAME == "ConvexRoom_W3",
        c("BOUNDARY", "BOUNDARY_OBJECT") := .("Surface", "LCorridor_W1")
    ]
    surf_link[
        NAME == "LCorridor_W1",
        c("BOUNDARY", "BOUNDARY_OBJECT") := .("Surface", "ConvexRoom_W3")
    ]

    win_oneway <- rbind(
        win_ext,
        data.table::data.table(
            NAME = c("W_Int", "W_Int_Peer"),
            SURFACE_NAME = c("ConvexRoom_W3", "LCorridor_W1"),
            BOUNDARY_OBJECT = c("W_Int_Peer", NA_character_)
        )
    )
    expect_identical(
        building__resolve_solar_distribution(
            "auto",
            surf_link,
            win_oneway
        )$n_solar_zones,
        1L
    )

    win_paired <- rbind(
        win_ext,
        data.table::data.table(
            NAME = c("W_Int", "W_Int_Peer"),
            SURFACE_NAME = c("ConvexRoom_W3", "LCorridor_W1"),
            BOUNDARY_OBJECT = c("W_Int_Peer", "W_Int")
        )
    )
    gd_dup <- data.table::data.table(
        NAME = "W_Int_Peer",
        SURFACE_TYPE = "GlassDoor",
        SURFACE_NAME = "ConvexRoom_W1",
        BOUNDARY_OBJECT = NA_character_
    )
    res_int <- building__resolve_solar_distribution(
        "auto",
        surf_link,
        win_paired,
        door_table = gd_dup
    )
    expect_identical(
        c(res_int$effective, res_int$selection),
        c("FullExterior", "auto_nonconvex_fallback")
    )
    expect_identical(
        c(res_int$n_solar_zones, res_int$n_nonconvex_zones),
        c(2L, 1L)
    )

    # 5. Explicit overrides: full_exterior forces FullExterior; full_interior_and_exterior warns
    res_ext <- building__resolve_solar_distribution(
        "full_exterior",
        surf,
        win_ext
    )
    expect_identical(
        c(res_ext$effective, res_ext$selection),
        c("FullExterior", "explicit_option")
    )

    cap_fie <- geom_test__capture_nonconvex_warning(
        building__resolve_solar_distribution(
            "full_interior_and_exterior",
            surf_link,
            win_paired
        )
    )
    expect_s3_class(cap_fie$warning, "destep_nonconvex_solar_distribution")
    expect_identical(cap_fie$warning$zones$ZONE, "LCorridor")
    expect_identical(cap_fie$value$effective, "FullInteriorAndExterior")

    # 5b. minimal_shadowing stays silent without shading (even with non-convex
    #     zones), warns with a defensive copy on active exterior shading, and
    #     non-minimal modes stay silent with active shading.
    res_min <- expect_silent(building__resolve_solar_distribution(
        "minimal_shadowing",
        surf_link,
        win_paired
    ))
    expect_identical(
        c(res_min$requested, res_min$effective, res_min$selection),
        c("minimal_shadowing", "MinimalShadowing", "explicit_option")
    )
    expect_identical(
        c(res_min$n_solar_zones, res_min$n_nonconvex_zones),
        c(2L, 1L)
    )
    active_shading <- data.table::data.table(
        WINDOW_ID = c(1L, NA_integer_),
        WINDOW_NAME = c("W_Ext", NA_character_),
        SURFACE_ID = c(NA_integer_, 901L),
        SHADING_ID = c(11L, 91L),
        SHADING_NAME = c("W_Ext DeST Overhang", "Neighbor Tower Shade"),
        KIND = c("overhang", "standalone"),
        SOLAR_REFLECTANCE = c(0.3, 0.2)
    )
    expect_silent(building__resolve_solar_distribution(
        "minimal_shadowing",
        surf_link,
        win_paired,
        shading_table = active_shading[0L]
    ))
    caught_sh <- NULL
    res_sh <- withCallingHandlers(
        building__resolve_solar_distribution(
            "minimal_shadowing",
            surf_link,
            win_paired,
            shading_table = active_shading
        ),
        warning = function(w) {
            caught_sh <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(caught_sh, "destep_minimal_shadowing_with_exterior_shading")
    expect_s3_class(caught_sh, "destep_warning")
    expect_match(conditionMessage(caught_sh), "2 active exterior shading")
    expect_identical(caught_sh$shading, active_shading)
    data.table::set(active_shading, 1L, "SHADING_NAME", "Mutated")
    expect_identical(
        caught_sh$shading$SHADING_NAME[[1L]],
        "W_Ext DeST Overhang"
    )
    expect_identical(res_sh$effective, "MinimalShadowing")
    expect_silent(building__resolve_solar_distribution(
        "auto",
        surf_link,
        win_paired,
        shading_table = active_shading
    ))
    expect_silent(building__resolve_solar_distribution(
        "full_exterior",
        surf_link,
        win_paired,
        shading_table = active_shading
    ))

    # 6. building__convert emits requested Solar Distribution field into Building
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "SolarTest")
    )
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))
    sd_idx <- ep$definition("Building")$field_index("Solar Distribution")
    min_wd_idx <- ep$definition("Building")$field_index(
        "Minimum Number of Warmup Days"
    )
    max_wd_idx <- ep$definition("Building")$field_index(
        "Maximum Number of Warmup Days"
    )
    for (sd_mode in c("FullInteriorAndExterior", "MinimalShadowing")) {
        bld <- building__convert(dest, ep, solar_distribution = sd_mode)
        expect_identical(
            bld$objects$value[field_index == sd_idx, value_chr],
            sd_mode
        )
        expect_identical(
            bld$objects$value[field_index == min_wd_idx, value_num],
            6
        )
        expect_identical(
            bld$objects$value[field_index == max_wd_idx, value_num],
            50
        )
    }
})
