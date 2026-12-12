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

test_that("geom__polygon_is_convex_hull_depth handles jitter, slits, concave arcs, and deep notches", {
    rect <- matrix(
        c(0, 0, 0, 10, 0, 0, 10, 3, 0, 0, 3, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_true(geom__polygon_is_convex_hull_depth(rect, c(0, 0, 1)))

    # 0.5 mm collinear jitter on a 2 cm split edge before a 5 m edge stays convex
    short_edge_jitter <- matrix(
        c(0, 0, 0, 0.02, 0.0005, 0, 5.02, 0, 0, 5.02, 3, 0, 0, 3, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_true(geom__polygon_is_convex_hull_depth(
        short_edge_jitter,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    # L-shaped concave polygon fails in its own plane
    l_poly <- matrix(
        c(0, 0, 0, 4, 0, 0, 4, 2, 0, 2, 2, 0, 2, 4, 0, 0, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_false(geom__polygon_is_convex_hull_depth(l_poly, c(0, 0, 1)))

    # 180-degree foldback slit (cross = 0, dot = -1) is rejected
    slit_poly <- matrix(
        c(0, 0, 0, 4, 0, 0, 4, 2, 0, 2, 2, 0, 4, 2, 0, 4, 4, 0, 0, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_false(geom__polygon_is_convex_hull_depth(slit_poly, c(0, 0, 1)))

    # Multi-segment gradual concave arc (< 0.01 m per-step turn, 0.20 m total sag)
    xs <- seq(0, 4, length.out = 25L)
    ys <- 0.20 * sin(pi * xs / 4)
    arc_poly <- rbind(
        cbind(xs, ys, 0),
        matrix(c(4, 3, 0, 0, 3, 0), ncol = 3L, byrow = TRUE)
    )
    expect_false(geom__polygon_is_convex_hull_depth(
        arc_poly,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    # Deep U-notch reaching within 5 mm of the opposite hull edge must fail
    u_notch <- matrix(
        c(
            0,
            0,
            0,
            4,
            0,
            0,
            4,
            3,
            0,
            3,
            3,
            0,
            3,
            0.005,
            0,
            1,
            0.005,
            0,
            1,
            3,
            0,
            0,
            3,
            0
        ),
        ncol = 3L,
        byrow = TRUE
    )
    expect_false(geom__polygon_is_convex_hull_depth(
        u_notch,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    # Deep V-notch reaching near or onto the opposite hull edge must fail
    v_notch <- matrix(
        c(0, 0, 0, 4, 0, 0, 4, 4, 0, 2, 0.005, 0, 0, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    v_notch_touch <- matrix(
        c(0, 0, 0, 4, 0, 0, 4, 4, 0, 2, 0, 0, 0, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_false(geom__polygon_is_convex_hull_depth(
        v_notch,
        c(0, 0, 1),
        tolerance = 0.01
    ))
    expect_false(geom__polygon_is_convex_hull_depth(
        v_notch_touch,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    # Self-intersecting notch with reversed projection order along the hull edge
    self_cross <- matrix(
        c(0, 0, 0, 4, 0, 0, 4, 4, 0, 1, 0.005, 0, 3, 0.005, 0, 0, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_false(geom__polygon_is_convex_hull_depth(
        self_cross,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    # Exact 180-degree shallow 5 mm foldback slit is still rejected
    shallow_slit <- matrix(
        c(0, 0, 0, 4, 0, 0, 4, 2, 0, 3.995, 2, 0, 4, 2, 0, 4, 4, 0, 0, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_false(geom__polygon_is_convex_hull_depth(
        shallow_slit,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    # Acute convex triangle and 4-vertex slivers (including corner sine < 1e-6) stay convex
    acute_tri <- matrix(
        c(0, 0, 0, 10, 0, 0, 10, 0.1, 0),
        ncol = 3L,
        byrow = TRUE
    )
    acute_quad <- matrix(
        c(0, 0, 0, 10, 0, 0, 10, 0.1, 0, 9.5, 0.1, 0),
        ncol = 3L,
        byrow = TRUE
    )
    ultra_acute_quad <- matrix(
        c(0, 0, 0, 1000, 0, 0, 1000, 0.0005, 0, 999, 0.0005, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_true(geom__polygon_is_convex_hull_depth(acute_tri, c(0, 0, 1)))
    expect_true(geom__polygon_is_convex_hull_depth(acute_quad, c(0, 0, 1)))
    expect_true(geom__polygon_is_convex_hull_depth(
        ultra_acute_quad,
        c(0, 0, 1)
    ))

    # Sub-centimeter (9 mm) crossing bow-tie notch and non-crossing 9 mm Z-fold
    # are both rejected regardless of the 1 cm lateral jitter tolerance
    tiny_crossing <- matrix(
        c(
            0,
            0,
            0,
            4,
            0,
            0,
            4,
            4,
            0,
            1.995,
            3.999,
            0,
            2.004,
            3.996,
            0,
            0,
            4,
            0
        ),
        ncol = 3L,
        byrow = TRUE
    )
    tiny_z_fold <- matrix(
        c(
            0,
            0,
            0,
            4,
            0,
            0,
            4,
            4,
            0,
            1.995,
            3.998,
            0,
            2.004,
            3.999,
            0,
            0,
            4,
            0
        ),
        ncol = 3L,
        byrow = TRUE
    )
    expect_false(geom__polygon_is_convex_hull_depth(
        tiny_crossing,
        c(0, 0, 1),
        tolerance = 0.01
    ))
    expect_false(geom__polygon_is_convex_hull_depth(
        tiny_z_fold,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    # Non-unit outward normals preserve orthonormal tangent basis and meter tol
    small_concavity <- matrix(
        c(0, 0, 0, 2, 0.02, 0, 4, 0, 0, 4, 3, 0, 0, 3, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_true(geom__polygon_is_convex_hull_depth(
        short_edge_jitter,
        c(0, 0, 0.5),
        tolerance = 0.01
    ))
    expect_false(geom__polygon_is_convex_hull_depth(
        small_concavity,
        c(0, 0, 0.5),
        tolerance = 0.01
    ))
    expect_true(geom__polygon_is_convex_hull_depth(
        short_edge_jitter,
        c(0, 0, 50),
        tolerance = 0.01
    ))
    expect_false(geom__polygon_is_convex_hull_depth(
        small_concavity,
        c(0, 0, 50),
        tolerance = 0.01
    ))
    expect_false(geom__polygon_is_convex_hull_depth(rect, c(0, 0, 0)))

    # Exact 10 mm boundary jitter stays translation-invariant at Y = 1
    exact_10mm <- matrix(
        c(0, 1, 0, 2, 1.01, 0, 4, 1, 0, 4, 4, 0, 0, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    expect_true(geom__polygon_is_convex_hull_depth(
        exact_10mm,
        c(0, 0, 1),
        tolerance = 0.01
    ))

    expect_false(geom__polygon_is_convex_hull_depth(rect[1:2, ], c(0, 0, 1)))
})

test_that("geom__zone_convexity certifies closed convex shells and catches non-convex or open zones", {
    box_xy <- geom_test__box_xy()
    l_xy <- geom_test__l_xy()

    s_box <- geom_test__prism_surfaces("Box", box_xy, oid_start = 1L)
    s_l <- geom_test__prism_surfaces("LRoom", l_xy, oid_start = 100L)
    s_open <- geom_test__prism_surfaces("OpenBox", box_xy, oid_start = 200L)[
        TYPE != "Roof"
    ]
    # Box missing two opposite equal-area walls (zero net flux, positive signed vol)
    s_opp_open <- geom_test__prism_surfaces(
        "OppOpen",
        box_xy,
        oid_start = 250L
    )[
        !NAME %in% c("OppOpen_W1", "OppOpen_W3")
    ]
    # 45-degree rotated prism missing two opposite walls (non-axis-aligned rank drop)
    theta <- pi / 4
    rot_xy <- cbind(
        box_xy[, 1L] * cos(theta) - box_xy[, 2L] * sin(theta),
        box_xy[, 1L] * sin(theta) + box_xy[, 2L] * cos(theta)
    )
    s_rot_open <- geom_test__prism_surfaces(
        "RotOpen",
        rot_xy,
        oid_start = 270L
    )[
        !NAME %in% c("RotOpen_W1", "RotOpen_W3")
    ]
    # Hexagonal prism missing two opposite walls retains full 3-D normal rank and
    # zero net flux; direct geom__zone_convexity() must still catch it via
    # internal EnergyPlus edge-pairing closure.
    hex_theta <- (0:5) * pi / 3
    hex_xy <- cbind(4 * cos(hex_theta), 4 * sin(hex_theta))
    s_hex_open <- geom_test__prism_surfaces(
        "HexOpen",
        hex_xy,
        oid_start = 285L
    )[
        !NAME %in% c("HexOpen_W1", "HexOpen_W4")
    ]
    # Closed prism with a 1 mm inward wall kink (0.002 m half-space excursion <
    # 0.01 m, but EnergyPlus CHKBKS indicator ~0.0060 > 0.0009 -> non_convex_3d)
    kink_xy <- matrix(
        c(0, 0, 4, 0, 3.999, 2, 4, 4, 0, 4),
        ncol = 2L,
        byrow = TRUE
    )
    s_kink <- geom_test__prism_surfaces("KinkBox", kink_xy, oid_start = 295L)
    # Add a double-sided interior freestanding partition wall inside a convex shell
    # (opposite faces cancel net flux so closure holds while 3-D convexity fails)
    s_part <- rbind(
        geom_test__prism_surfaces("PartBox", box_xy, oid_start = 300L),
        data.table::data.table(
            OUTPUT_ID = 398L,
            NAME = "PartBox_PartA",
            ROOM = "PartBox",
            TYPE = "Wall",
            BOUNDARY = "Surface",
            BOUNDARY_OBJECT = "PartBox_PartB",
            POINT_NO = 0:3,
            POINT_X = c(2, 2, 2, 2),
            POINT_Y = c(1, 1, 3, 3),
            POINT_Z = c(3, 0, 0, 3)
        ),
        data.table::data.table(
            OUTPUT_ID = 399L,
            NAME = "PartBox_PartB",
            ROOM = "PartBox",
            TYPE = "Wall",
            BOUNDARY = "Surface",
            BOUNDARY_OBJECT = "PartBox_PartA",
            POINT_NO = 0:3,
            POINT_X = c(2, 2, 2, 2),
            POINT_Y = c(3, 3, 1, 1),
            POINT_Z = c(3, 0, 0, 3)
        )
    )

    all_s <- rbind(
        s_box,
        s_l,
        s_open,
        s_opp_open,
        s_rot_open,
        s_hex_open,
        s_kink,
        s_part
    )
    res <- geom__zone_convexity(
        all_s,
        zones = c(
            "Box",
            "LRoom",
            "OpenBox",
            "OppOpen",
            "RotOpen",
            "HexOpen",
            "KinkBox",
            "PartBox",
            "MissingRoom"
        )
    )

    expect_equal(
        res$ZONE,
        c(
            "Box",
            "LRoom",
            "OpenBox",
            "OppOpen",
            "RotOpen",
            "HexOpen",
            "KinkBox",
            "PartBox",
            "MissingRoom"
        )
    )
    expect_equal(
        res$CONVEX,
        c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
    )
    expect_equal(
        res$REASON,
        c(
            "convex",
            "non_convex_3d",
            "unclosed",
            "unclosed",
            "unclosed",
            "unclosed",
            "non_convex_3d",
            "non_convex_3d",
            "too_few_surfaces"
        )
    )
    expect_true(res$MAX_OUTSIDE_DIST_M[[1L]] <= 0.01)
    expect_true(res$MAX_OUTSIDE_DIST_M[[2L]] > 1.5)
    expect_true(res$MAX_OUTSIDE_DIST_M[[7L]] < 0.01)
    expect_true(res$MAX_OUTSIDE_DIST_M[[8L]] > 1.5)

    # 1. 5-vertex wall with collinear midpoint + 0.17 mm inward kink: passes
    #    unsimplified /5 denominator (~0.00082) but fails EnergyPlus post-removal
    #    /4 CHKBKS (~0.00102 > 0.0009)
    kink5_xy <- matrix(
        c(0, 0, 4, 0, 3.99983, 2, 4, 4, 0, 4),
        ncol = 2L,
        byrow = TRUE
    )
    s_kink5 <- geom_test__prism_surfaces("Kink5", kink5_xy, oid_start = 400L)
    w2_rows <- s_kink5[NAME == "Kink5_W2"]
    w2_extra <- data.table::data.table(
        OUTPUT_ID = w2_rows$OUTPUT_ID[[1L]],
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
    s_kink5 <- rbind(s_kink5[NAME != "Kink5_W2"], w2_extra)
    res_kink5 <- geom__zone_convexity(s_kink5, zones = "Kink5")
    expect_false(res_kink5$CONVEX[[1L]])
    expect_identical(res_kink5$REASON[[1L]], "non_convex_3d")

    # 2. Back-surface opening vertex slightly outside receiving plane triggers CHKBKS
    open_displaced <- data.table::data.table(
        SURFACE_NAME = "Box_W3",
        POINT_X = c(1, 1, 3, 3),
        POINT_Y = c(4.0002, 4.0002, 4.0002, 4.0002),
        POINT_Z = c(2, 1, 1, 2)
    )
    res_open_v <- geom__zone_convexity(
        s_box,
        zones = "Box",
        opening_table = open_displaced
    )
    expect_false(res_open_v$CONVEX[[1L]])
    expect_identical(res_open_v$REASON[[1L]], "non_convex_3d")

    # 3. 0.1 mm kink passes EnergyPlus 23.1 CHKBKS (0.0006 <= 0.0009) but fails
    #    EnergyPlus 9.2 unscaled 3-vertex CHKBKS (0.0012 > 0.0009)
    kink01_xy <- matrix(
        c(0, 0, 4, 0, 3.9999, 2, 4, 4, 0, 4),
        ncol = 2L,
        byrow = TRUE
    )
    s_kink01 <- geom_test__prism_surfaces("Kink01", kink01_xy, oid_start = 420L)
    expect_true(geom__zone_convexity(
        s_kink01,
        zones = "Kink01",
        profile = eplus_geom__profile("23.1")
    )$CONVEX[[1L]])
    res_kink01_92 <- geom__zone_convexity(
        s_kink01,
        zones = "Kink01",
        profile = suppressWarnings(eplus_geom__profile("9.2"))
    )
    expect_false(res_kink01_92$CONVEX[[1L]])
    expect_identical(res_kink01_92$REASON[[1L]], "non_convex_3d")

    # 4. Large 100 x 100 m room with roof shortened by 2 mm (0.2 m^2 open gap)
    #    must be caught by tight net Newell flux check
    s_big <- geom_test__prism_surfaces(
        "BigOpen",
        geom_test__box_xy(dx = 100, dy = 100),
        oid_start = 450L
    )
    s_big[NAME == "BigOpen_Roof" & POINT_X == 100, POINT_X := 99.998]
    res_big <- geom__zone_convexity(s_big, zones = "BigOpen")
    expect_false(res_big$CONVEX[[1L]])
    expect_identical(res_big$REASON[[1L]], "unclosed")

    # 5. Closed skewed rank-3 parallelogram prism (min_eig ~ 5e-7 < 1e-6) stays convex
    skew_xy <- matrix(
        c(0, 0, 2000, 0, 4000, 1, 2000, 1),
        ncol = 2L,
        byrow = TRUE
    )
    s_skew <- geom_test__prism_surfaces("SkewBox", skew_xy, oid_start = 470L)
    res_skew <- geom__zone_convexity(s_skew, zones = "SkewBox")
    expect_true(res_skew$CONVEX[[1L]])
    expect_identical(res_skew$REASON[[1L]], "convex")

    # Empty zone input returns typed 0-row table
    empty_res <- geom__zone_convexity(s_box, zones = character())
    expect_identical(nrow(empty_res), 0L)
    expect_named(empty_res, c("ZONE", "CONVEX", "REASON", "MAX_OUTSIDE_DIST_M"))
})
