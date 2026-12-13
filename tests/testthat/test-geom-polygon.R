test_that("geom__newell_by_group matches scalar Newell vectors across layouts", {
    # Mix horizontal, vertical, tilted, and degenerate polygons across both
    # contiguous and interleaved row orders.
    polys <- data.table::data.table(
        ID = c(
            rep("wall", 4L),
            rep("roof", 4L),
            rep("tilted", 3L),
            rep("degen", 2L)
        ),
        POINT_X = c(
            0,
            4,
            4,
            0,
            0,
            3,
            3,
            0,
            0,
            2,
            0,
            1,
            2
        ),
        POINT_Y = c(
            0,
            0,
            0,
            0,
            0,
            0,
            2,
            2,
            0,
            0,
            2,
            1,
            1
        ),
        POINT_Z = c(
            0,
            0,
            3,
            3,
            5,
            5,
            5,
            5,
            0,
            0,
            2,
            0,
            0
        )
    )

    g <- collapse::GRP(polys$ID, sort = FALSE)
    vec <- geom__newell_by_group(polys$POINT_X, polys$POINT_Y, polys$POINT_Z, g)
    raw_vec <- geom__newell_by_group(
        polys$POINT_X,
        polys$POINT_Y,
        polys$POINT_Z,
        polys$ID
    )
    expect_equal(raw_vec, vec)
    expect_equal(vec$n_vertices, c(4L, 4L, 3L, 2L))

    ids <- g$groups[[1L]]
    for (i in seq_along(ids)) {
        sub <- polys[ID == ids[[i]]]
        expected_nv <- geom__newell_vector(sub)
        expect_equal(
            c(vec$nx[[i]], vec$ny[[i]], vec$nz[[i]]),
            expected_nv,
            tolerance = 1e-12
        )
        expect_equal(vec$area[[i]], geom__polygon_area(sub), tolerance = 1e-12)
    }

    # Non-contiguous rows must preserve per-group relative vertex order.
    interleaved <- polys[c(
        1L,
        5L,
        9L,
        2L,
        6L,
        10L,
        3L,
        7L,
        11L,
        4L,
        8L,
        12L,
        13L
    )]
    vec_interleaved <- geom__newell_by_group(
        interleaved$POINT_X,
        interleaved$POINT_Y,
        interleaved$POINT_Z,
        interleaved$ID
    )
    expect_equal(vec_interleaved, vec, tolerance = 1e-12)

    # Empty input returns zero-length typed vectors.
    empty <- geom__newell_by_group(numeric(), numeric(), numeric(), character())
    expect_identical(empty$nx, numeric())
    expect_identical(empty$area, numeric())
    expect_identical(empty$n_vertices, integer())
})

test_that("geom__orient_polygons_by_group matches per-polygon orientation", {
    faces <- data.table::data.table(
        ID = c(rep(1L, 4L), rep(2L, 4L), rep(3L, 4L), rep(4L, 4L)),
        OUTPUT_ID = c(
            rep("wall-cw", 4L),
            rep("wall-ccw", 4L),
            rep("floor", 4L),
            rep("roof", 4L)
        ),
        NAME = c(
            rep("Wall CW", 4L),
            rep("Wall CCW", 4L),
            rep("Floor", 4L),
            rep("Roof", 4L)
        ),
        AZIMUTH = c(
            rep(0.0, 4L),
            rep(0.0, 4L),
            rep(DEST_AZIMUTH_SENTINEL$floor_down, 4L),
            rep(DEST_AZIMUTH_SENTINEL$roof_up, 4L)
        ),
        TILT = c(rep(90.0, 8L), rep(0.0, 8L)),
        POINT_NO = rep(0:3, 4L),
        POINT_X = c(
            0,
            4,
            4,
            0,
            0,
            0,
            4,
            4,
            0,
            3,
            3,
            0,
            0,
            0,
            3,
            3
        ),
        POINT_Y = c(
            0,
            0,
            0,
            0,
            0,
            0,
            0,
            0,
            0,
            0,
            2,
            2,
            0,
            2,
            2,
            0
        ),
        POINT_Z = c(
            0,
            0,
            3,
            3,
            0,
            3,
            3,
            0,
            0,
            0,
            0,
            0,
            3,
            3,
            3,
            3
        )
    )

    profile <- eplus_geom__profile()
    actual <- geom__orient_polygons_by_group(faces, "OUTPUT_ID", 270.0, profile)

    # CW wall is flipped to outward normal (0, 1, 0) and rotated to
    # UpperLeftCorner (4, 0, 3), matching the already-CCW wall identically.
    expected_wall <- matrix(
        c(4, 0, 3, 4, 0, 0, 0, 0, 0, 0, 0, 3),
        ncol = 3L,
        byrow = TRUE
    )
    expected_floor <- matrix(
        c(0, 0, 0, 0, 2, 0, 3, 2, 0, 3, 0, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expected_roof <- matrix(
        c(0, 2, 3, 0, 0, 3, 3, 0, 3, 3, 2, 3),
        ncol = 3L,
        byrow = TRUE
    )
    expect_equal(
        unname(as.matrix(actual[
            OUTPUT_ID == "wall-cw",
            .(POINT_X, POINT_Y, POINT_Z)
        ])),
        expected_wall,
        tolerance = 1e-12
    )
    expect_equal(
        unname(as.matrix(actual[
            OUTPUT_ID == "wall-ccw",
            .(POINT_X, POINT_Y, POINT_Z)
        ])),
        expected_wall,
        tolerance = 1e-12
    )
    expect_equal(
        unname(as.matrix(actual[
            OUTPUT_ID == "floor",
            .(POINT_X, POINT_Y, POINT_Z)
        ])),
        expected_floor,
        tolerance = 1e-12
    )
    expect_equal(
        unname(as.matrix(actual[
            OUTPUT_ID == "roof",
            .(POINT_X, POINT_Y, POINT_Z)
        ])),
        expected_roof,
        tolerance = 1e-12
    )
    expect_identical(actual$POINT_NO, rep(0:3, 4L))
    expect_equal(
        geom__unit_normal(actual[OUTPUT_ID == "wall-cw"]),
        c(0, 1, 0),
        tolerance = 1e-12
    )
    expect_equal(
        geom__unit_normal(actual[OUTPUT_ID == "floor"]),
        c(0, 0, -1),
        tolerance = 1e-12
    )
    expect_equal(
        geom__unit_normal(actual[OUTPUT_ID == "roof"]),
        c(0, 0, 1),
        tolerance = 1e-12
    )

    # Interleaved rows produce the same first-appearance group order and vertices.
    perm <- c(
        1L,
        5L,
        9L,
        13L,
        2L,
        6L,
        10L,
        14L,
        3L,
        7L,
        11L,
        15L,
        4L,
        8L,
        12L,
        16L
    )
    actual_interleaved <- geom__orient_polygons_by_group(
        faces[perm],
        "OUTPUT_ID",
        270.0,
        profile
    )
    expect_equal(actual_interleaved, actual, tolerance = 1e-12)

    # Empty table preserves schema with group column first.
    empty_out <- geom__orient_polygons_by_group(
        faces[0L],
        "OUTPUT_ID",
        270.0,
        profile
    )
    expect_equal(nrow(empty_out), 0L)
    expect_identical(names(empty_out)[[1L]], "OUTPUT_ID")

    # Error contracts reject missing orientation metadata, degenerate faces,
    # and polygons whose geometric normal contradicts azimuth/tilt.
    bad_az <- data.table::copy(faces[1:4])
    data.table::set(bad_az, j = "AZIMUTH", value = NA_real_)
    expect_error(
        geom__orient_polygons_by_group(bad_az, "OUTPUT_ID", 270.0, profile),
        "azimuth and tilt"
    )

    degen <- data.table::copy(faces[1:3])
    data.table::set(degen, j = "POINT_Z", value = 0.0)
    expect_error(
        geom__orient_polygons_by_group(degen, "OUTPUT_ID", 270.0, profile),
        "degenerate polygon"
    )

    inconsistent <- data.table::copy(faces[1:4])
    data.table::set(inconsistent, j = "AZIMUTH", value = 90.0)
    expect_error(
        geom__orient_polygons_by_group(
            inconsistent,
            "OUTPUT_ID",
            270.0,
            profile
        ),
        "inconsistent with its azimuth and tilt"
    )
})

test_that("dot-product planarity check in frame and clip matches exact plane distance", {
    # Large offset coordinates stress numerical precision of dot-product form.
    host <- data.table::data.table(
        POINT_NO = 0:3,
        POINT_X = c(1000, 1004, 1004, 1000),
        POINT_Y = c(2000, 2000, 2000, 2000),
        POINT_Z = c(500, 500, 503, 503)
    )
    frame <- geom__polygon_frame(host)
    expect_true(frame$valid)
    expect_lte(frame$planarity_error, 1e-12)

    win <- data.table::data.table(
        POINT_NO = 0:3,
        POINT_X = c(1001, 1003, 1003, 1001),
        POINT_Y = c(2000, 2000, 2000, 2000),
        POINT_Z = c(501, 501, 502, 502)
    )
    clipped_default <- geom__clip_polygon(win, host)
    clipped_cached <- geom__clip_polygon(win, host, host_frame = frame)
    expect_equal(clipped_cached, clipped_default, tolerance = 1e-12)

    # Touching host boundary triggers exact boundary inset consistently.
    win_edge <- data.table::copy(win)
    data.table::set(win_edge, i = c(1L, 4L), j = "POINT_X", value = 1000)
    clipped_edge <- geom__clip_polygon(win_edge, host, host_frame = frame)
    expect_equal(nrow(clipped_edge), 4L)
    expect_true(all(clipped_edge$POINT_X > 1000))
})

test_that("prepared convex host and interior-rectangle seam preserve clipping parity", {
    profile <- eplus_geom__profile()
    host <- data.table::data.table(
        POINT_NO = 0:3,
        POINT_X = c(0, 6, 6, 0),
        POINT_Y = 0.0,
        POINT_Z = c(0, 0, 4, 4)
    )
    prepared <- geom__prepare_convex_host(host, profile)
    expect_true(prepared$valid_convex)

    # Interior CCW and CW rectangles return canonical permutations matching
    # general clipping + canonicalization.
    rect_ccw <- matrix(
        c(1, 0, 1, 3, 0, 1, 3, 0, 3, 1, 0, 3),
        ncol = 3L,
        byrow = TRUE
    )
    rect_cw <- rect_ccw[4:1, , drop = FALSE]
    for (rect in list(rect_ccw, rect_cw)) {
        ord <- geom__interior_rectangle_order(rect, prepared, profile)
        expect_length(ord, 4L)
        expected <- geom__canonicalize_polygon(
            geom__clip_polygon(rect, host, profile),
            profile$normal_magnitude
        )
        expect_equal(
            unname(rect[ord, , drop = FALSE]),
            unname(as.matrix(expected[, .(POINT_X, POINT_Y, POINT_Z)])),
            tolerance = 1e-12
        )
        expect_true(geom__polygon_is_rectangle(
            rect,
            frame = geom__polygon_frame(rect, profile$normal_magnitude)
        ))
    }

    # Boundary-touching, outside, short-edge, non-rectangular, and non-4-vertex
    # shapes return NULL so callers fall through to general clipping.
    touching <- matrix(
        c(0, 0, 1, 2, 0, 1, 2, 0, 3, 0, 0, 3),
        ncol = 3L,
        byrow = TRUE
    )
    expect_null(geom__interior_rectangle_order(touching, prepared, profile))
    outside <- matrix(
        c(7, 0, 1, 8, 0, 1, 8, 0, 3, 7, 0, 3),
        ncol = 3L,
        byrow = TRUE
    )
    expect_null(geom__interior_rectangle_order(outside, prepared, profile))
    short_edge <- matrix(
        c(1, 0, 1, 1.005, 0, 1, 1.005, 0, 2, 1, 0, 2),
        ncol = 3L,
        byrow = TRUE
    )
    expect_null(geom__interior_rectangle_order(short_edge, prepared, profile))
    trapezoid <- matrix(
        c(1, 0, 1, 3, 0, 1, 2.5, 0, 3, 1, 0, 3),
        ncol = 3L,
        byrow = TRUE
    )
    expect_null(geom__interior_rectangle_order(trapezoid, prepared, profile))
    triangle <- rect_ccw[1:3, , drop = FALSE]
    expect_null(geom__interior_rectangle_order(triangle, prepared, profile))

    # Non-coplanar subsurface preserves the exact coplanarity error contract.
    off_plane <- rect_ccw
    off_plane[, 2L] <- 0.005
    expect_error(
        geom__interior_rectangle_order(off_plane, prepared, profile),
        "not coplanar"
    )

    # geom__clip_polygon with prepared_host matches uncached clipping.
    expect_equal(
        geom__clip_polygon(touching, host, profile, prepared_host = prepared),
        geom__clip_polygon(touching, host, profile),
        tolerance = 1e-12
    )

    # Non-convex host yields valid_convex = FALSE and rejects clipping.
    concave_host <- data.table::data.table(
        POINT_NO = 0:5,
        POINT_X = c(0, 4, 4, 2, 2, 0),
        POINT_Y = 0.0,
        POINT_Z = c(0, 0, 1, 1, 3, 3)
    )
    bad_prepared <- geom__prepare_convex_host(concave_host, profile)
    expect_false(bad_prepared$valid_convex)
    expect_null(geom__interior_rectangle_order(rect_ccw, bad_prepared, profile))
    expect_error(
        geom__clip_polygon(
            rect_ccw,
            concave_host,
            profile,
            prepared_host = bad_prepared
        ),
        "host must be planar and convex"
    )
})

test_that("eplus_geom__profile() emits destep_unvalidated_geometry_version inheriting destep_warning", {
    expect_no_warning(eplus_geom__profile("23.1.0"))
    seen <- NULL
    prof <- withCallingHandlers(
        eplus_geom__profile("24.1.0"),
        destep_warning = function(w) {
            seen <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_false(prof$validated)
    expect_s3_class(seen, "destep_unvalidated_geometry_version")
    expect_s3_class(seen, "destep_warning")
    expect_match(conditionMessage(seen), "geometry compatibility profile")
})

test_that("geom__interior_rectangle_order fast path reuses precomputed normal/area without Newell or coord_key", {
    profile <- eplus_geom__profile()
    host <- data.table::data.table(
        POINT_NO = 0:3,
        POINT_X = c(0, 6, 6, 0),
        POINT_Y = 0.0,
        POINT_Z = c(0, 0, 4, 4)
    )
    prepared <- geom__prepare_convex_host(host, profile)
    rect_ccw <- matrix(
        c(1, 0, 1, 3, 0, 1, 3, 0, 3, 1, 0, 3),
        ncol = 3L,
        byrow = TRUE
    )
    frame <- geom__polygon_frame(rect_ccw, profile$normal_magnitude)

    newell_calls <- 0L
    coord_key_calls <- 0L
    orig_newell <- geom__newell_vector
    orig_key <- geom__coord_key
    local_mocked_bindings(
        geom__newell_vector = function(value) {
            newell_calls <<- newell_calls + 1L
            orig_newell(value)
        },
        geom__coord_key = function(x, y, z) {
            coord_key_calls <<- coord_key_calls + 1L
            orig_key(x, y, z)
        }
    )

    ord_same <- geom__interior_rectangle_order(
        rect_ccw,
        prepared,
        profile,
        unit_normal = frame$normal,
        area = frame$area,
        canonical = FALSE,
        target_normal = frame$normal
    )
    ord_flip <- geom__interior_rectangle_order(
        rect_ccw,
        prepared,
        profile,
        unit_normal = frame$normal,
        area = frame$area,
        canonical = FALSE,
        target_normal = -frame$normal
    )
    expect_identical(ord_same, 1:4)
    expect_identical(ord_flip, 4:1)
    expect_identical(newell_calls, 0L)
    expect_identical(coord_key_calls, 0L)

    # return_geometry = TRUE on geom__orient_polygons_by_group matches scalar helpers.
    face_dt <- data.table::data.table(
        OUTPUT_ID = rep("w1", 4L),
        NAME = rep("W1", 4L),
        AZIMUTH = rep(0.0, 4L),
        TILT = rep(90.0, 4L),
        POINT_NO = 0:3,
        POINT_X = rect_ccw[, 1L],
        POINT_Y = rect_ccw[, 2L],
        POINT_Z = rect_ccw[, 3L]
    )
    res <- geom__orient_polygons_by_group(
        face_dt,
        "OUTPUT_ID",
        270.0,
        profile,
        return_geometry = TRUE
    )
    expect_equal(res$geometry$area, frame$area, tolerance = 1e-12)
    expect_equal(
        c(res$geometry$ux, res$geometry$uy, res$geometry$uz),
        geom__unit_normal(res$table),
        tolerance = 1e-12
    )
    empty_res <- geom__orient_polygons_by_group(
        face_dt[0L],
        "OUTPUT_ID",
        270.0,
        profile,
        return_geometry = TRUE
    )
    expect_equal(nrow(empty_res$table), 0L)
    expect_length(empty_res$geometry$area, 0L)
})

test_that("profile closure/warp tolerances and edge/caliper helpers behave as specified", {
    prof <- eplus_geom__profile()
    expect_identical(prof$source_closure_distance, 1e-3)
    expect_identical(prof$mild_warp_distance, 0.002)

    rect <- matrix(
        c(0, 0, 0, 10, 0, 0, 10, 0.004, 0, 0, 0.004, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_equal(geom__polygon_min_edge(rect), 0.004, tolerance = 1e-12)
    expect_equal(geom__polygon_caliper_width(rect), 0.004, tolerance = 1e-12)
    expect_identical(geom__polygon_min_edge(rect[1L, , drop = FALSE]), 0.0)
    expect_identical(
        geom__polygon_caliper_width(matrix(
            c(0, 0, 0, 1, 0, 0, 2, 0, 0),
            ncol = 3L,
            byrow = TRUE
        )),
        0.0
    )
})

test_that("geom__polygon_is_convex_hull_depth handles jitter, acute corners, slits, crossings, and non-unit normals", {
    xy3 <- function(...) matrix(c(...), ncol = 3L, byrow = TRUE)
    z_up <- c(0, 0, 1)

    rect <- xy3(0, 0, 0, 10, 0, 0, 10, 3, 0, 0, 3, 0)
    # Valid convex cases: rectangle, translated exact 10 mm jitter, acute
    # triangle, and ultra-acute quadrilateral (corner sine < 1e-6)
    exact_10mm <- xy3(0, 1, 0, 2, 1.01, 0, 4, 1, 0, 4, 4, 0, 0, 4, 0)
    acute_tri <- xy3(0, 0, 0, 10, 0, 0, 10, 0.1, 0)
    ultra_acute <- xy3(0, 0, 0, 1000, 0, 0, 1000, 0.0005, 0, 999, 0.0005, 0)
    expect_true(geom__polygon_is_convex_hull_depth(rect, z_up))
    expect_true(geom__polygon_is_convex_hull_depth(exact_10mm, z_up, 0.01))
    expect_true(geom__polygon_is_convex_hull_depth(acute_tri, z_up))
    expect_true(geom__polygon_is_convex_hull_depth(ultra_acute, z_up))

    # Non-unit normal keeps meter tolerance; zero normal and < 3 vertices fail
    small_conc <- xy3(0, 0, 0, 2, 0.02, 0, 4, 0, 0, 4, 3, 0, 0, 3, 0)
    expect_true(geom__polygon_is_convex_hull_depth(
        exact_10mm,
        c(0, 0, 50),
        0.01
    ))
    expect_false(geom__polygon_is_convex_hull_depth(
        small_conc,
        c(0, 0, 50),
        0.01
    ))
    expect_false(geom__polygon_is_convex_hull_depth(rect, c(0, 0, 0)))
    expect_false(geom__polygon_is_convex_hull_depth(rect[1:2, ], z_up))

    # Concave & degenerate rejections: gradual arc, deep U-notch near opposite
    # hull edge, 5 mm exact 180-deg slit, 9 mm crossing bow-tie, and 9 mm Z-fold
    xs <- seq(0, 4, length.out = 25L)
    arc_poly <- rbind(
        cbind(xs, 0.20 * sin(pi * xs / 4), 0),
        xy3(4, 3, 0, 0, 3, 0)
    )
    u_notch <- cbind(
        c(0, 4, 4, 3, 3, 1, 1, 0),
        c(0, 0, 3, 3, 0.005, 0.005, 3, 3),
        0
    )
    shallow_slit <- cbind(c(0, 4, 4, 3.995, 4, 4, 0), c(0, 0, 2, 2, 2, 4, 4), 0)
    tiny_cross <- cbind(
        c(0, 4, 4, 1.995, 2.004, 0),
        c(0, 0, 4, 3.999, 3.996, 4),
        0
    )
    tiny_zfold <- cbind(
        c(0, 4, 4, 1.995, 2.004, 0),
        c(0, 0, 4, 3.998, 3.999, 4),
        0
    )
    for (bad in list(arc_poly, u_notch, shallow_slit, tiny_cross, tiny_zfold)) {
        expect_false(geom__polygon_is_convex_hull_depth(
            bad,
            z_up,
            tolerance = 0.01
        ))
    }
})

test_that("geom__zone_convexity enforces closure, CHKBKS (v9.2 & >=23.1), opening vertices, and 3-D convexity", {
    box_xy <- geom_test__box_xy()
    s_box <- geom_test__prism_surfaces("Box", box_xy, oid_start = 1L)
    s_l <- geom_test__prism_surfaces(
        "LRoom",
        geom_test__l_xy(),
        oid_start = 100L
    )

    # Skewed rank-3 closed parallelogram prism (min_eig ~ 5e-7) stays convex
    s_skew <- geom_test__prism_surfaces(
        "SkewBox",
        matrix(c(0, 0, 2000, 0, 4000, 1, 2000, 1), ncol = 2L, byrow = TRUE),
        oid_start = 150L
    )
    # Closure failures: 45-deg rotated open prism (rank drop), hexagonal prism
    # missing opposite walls (full rank + zero flux -> edge-pairing closure),
    # and 100x100 m room with roof shortened 2 mm (0.2 m^2 open flux gap)
    th <- pi / 4
    rot_xy <- cbind(
        box_xy[, 1L] * cos(th) - box_xy[, 2L] * sin(th),
        box_xy[, 1L] * sin(th) + box_xy[, 2L] * cos(th)
    )
    s_rot_open <- geom_test__prism_surfaces(
        "RotOpen",
        rot_xy,
        oid_start = 200L
    )[
        !NAME %in% c("RotOpen_W1", "RotOpen_W3")
    ]
    hex_th <- (0:5) * pi / 3
    s_hex_open <- geom_test__prism_surfaces(
        "HexOpen",
        cbind(4 * cos(hex_th), 4 * sin(hex_th)),
        oid_start = 220L
    )[!NAME %in% c("HexOpen_W1", "HexOpen_W4")]
    s_big_open <- geom_test__prism_surfaces(
        "BigOpen",
        geom_test__box_xy(dx = 100, dy = 100),
        oid_start = 240L
    )
    s_big_open[NAME == "BigOpen_Roof" & POINT_X == 100, POINT_X := 99.998]

    # Interior freestanding double-sided partition breaks 3-D convexity
    s_part <- rbind(
        geom_test__prism_surfaces("PartBox", box_xy, oid_start = 300L),
        data.table::data.table(
            OUTPUT_ID = rep(c(398L, 399L), each = 4L),
            NAME = rep(c("PartBox_PartA", "PartBox_PartB"), each = 4L),
            ROOM = "PartBox",
            TYPE = "Wall",
            BOUNDARY = "Surface",
            BOUNDARY_OBJECT = rep(
                c("PartBox_PartB", "PartBox_PartA"),
                each = 4L
            ),
            POINT_NO = rep(0:3, 2L),
            POINT_X = rep(2, 8L),
            POINT_Y = c(1, 1, 3, 3, 3, 3, 1, 1),
            POINT_Z = rep(c(3, 0, 0, 3), 2L)
        )
    )
    # 5-vertex wall with collinear midpoint + 0.17 mm inward kink: passes naive
    # /5 denominator but fails EnergyPlus post-simplification /4 CHKBKS (>0.0009)
    s_kink5 <- geom_test__prism_surfaces(
        "Kink5",
        matrix(c(0, 0, 4, 0, 3.99983, 2, 4, 4, 0, 4), ncol = 2L, byrow = TRUE),
        oid_start = 400L
    )
    w2_id <- s_kink5[NAME == "Kink5_W2", OUTPUT_ID[[1L]]]
    s_kink5 <- rbind(
        s_kink5[NAME != "Kink5_W2"],
        data.table::data.table(
            OUTPUT_ID = w2_id,
            NAME = "Kink5_W2",
            ROOM = "Kink5",
            TYPE = "Wall",
            BOUNDARY = "Outdoors",
            BOUNDARY_OBJECT = NA_character_,
            POINT_NO = 0:4,
            POINT_X = c(4, 4, 3.999915, 3.99983, 3.99983),
            POINT_Y = c(0, 0, 1, 2, 2),
            POINT_Z = c(3, 0, 0, 0, 3)
        )
    )

    zones_all <- c(
        "Box",
        "SkewBox",
        "LRoom",
        "PartBox",
        "Kink5",
        "RotOpen",
        "HexOpen",
        "BigOpen",
        "MissingRoom"
    )
    res <- geom__zone_convexity(
        rbind(
            s_box,
            s_skew,
            s_l,
            s_part,
            s_kink5,
            s_rot_open,
            s_hex_open,
            s_big_open
        ),
        zones = zones_all
    )
    expect_equal(res$ZONE, zones_all)
    expect_equal(res$CONVEX, c(TRUE, TRUE, rep(FALSE, 7L)))
    expect_equal(
        res$REASON,
        c(
            "convex",
            "convex",
            "non_convex_3d",
            "non_convex_3d",
            "non_convex_3d",
            "unclosed",
            "unclosed",
            "unclosed",
            "too_few_surfaces"
        )
    )

    # Back-surface opening vertex outside receiving plane triggers CHKBKS
    open_disp <- data.table::data.table(
        SURFACE_NAME = "Box_W3",
        POINT_X = c(1, 1, 3, 3),
        POINT_Y = rep(4.0002, 4L),
        POINT_Z = c(2, 1, 1, 2)
    )
    expect_identical(
        geom__zone_convexity(s_box, "Box", opening_table = open_disp)$REASON,
        "non_convex_3d"
    )

    # 0.1 mm kink passes EnergyPlus 23.1 CHKBKS (0.0006) but fails v9.2 (0.0012)
    s_kink01 <- geom_test__prism_surfaces(
        "Kink01",
        matrix(c(0, 0, 4, 0, 3.9999, 2, 4, 4, 0, 4), ncol = 2L, byrow = TRUE),
        oid_start = 450L
    )
    expect_true(
        geom__zone_convexity(
            s_kink01,
            "Kink01",
            profile = eplus_geom__profile("23.1")
        )$CONVEX
    )
    expect_identical(
        geom__zone_convexity(
            s_kink01,
            "Kink01",
            profile = suppressWarnings(eplus_geom__profile("9.2"))
        )$REASON,
        "non_convex_3d"
    )

    # Empty zone input returns typed 0-row table
    empty_res <- geom__zone_convexity(s_box, zones = character())
    expect_identical(nrow(empty_res), 0L)
    expect_named(empty_res, c("ZONE", "CONVEX", "REASON", "MAX_OUTSIDE_DIST_M"))
})
