# Small orthogonal polygons expose removable junctions and staged reflex cuts.
partition_test__polygon <- function(x, y) {
    data.table::data.table(
        POINT_X = x,
        POINT_Y = y,
        POINT_Z = 0.0,
        POINT_NO = seq_along(x) - 1L
    )
}

# Create complete room-side metadata around a diagnostic horizontal outline.
decompose_test__face <- function(
    id,
    x,
    y,
    z = 0,
    type = "Roof",
    boundary = "Outdoors"
) {
    data.table::data.table(
        ID = id,
        PLANE = id,
        NAME = paste0("Face ", id),
        ROOM = paste0("Room ", id),
        TYPE_SURFACE = 0L,
        TYPE = type,
        BOUNDARY = boundary,
        BOUNDARY_OBJECT = NA_character_,
        POINT_NO = seq_along(x) - 1L,
        POINT_X = x,
        POINT_Y = y,
        POINT_Z = z
    )
}

test_that("surface polygon simplification removes only redundant vertices", {
    polygon <- data.table::data.table(
        POINT_NO = 0:5,
        POINT_X = c(0, 1, 2, 2, 1, 0),
        POINT_Y = c(0, 0, 0, 1, 1, 1),
        POINT_Z = 0
    )

    simplified <- surface__simplify_polygon(polygon)

    expect_equal(nrow(simplified), 4L)
    expect_equal(simplified$POINT_NO, 0:3)
    expect_equal(
        simplified[, .(POINT_X, POINT_Y, POINT_Z)],
        data.table::data.table(
            POINT_X = c(0, 2, 2, 0),
            POINT_Y = c(0, 0, 1, 1),
            POINT_Z = 0
        )
    )
})

test_that("surface__simplify_coordinates matches surface__simplify_polygon", {
    poly <- data.table::data.table(
        POINT_NO = 0:5,
        POINT_X = c(0, 1, 2, 2, 2.002, 0),
        POINT_Y = c(0, 0, 0, 2, 2, 2),
        POINT_Z = 0.0
    )
    coords <- geom__coordinates(poly)
    keep <- surface__simplify_coordinates(coords)
    simplified <- surface__simplify_polygon(poly)
    expect_equal(coords[keep, , drop = FALSE], geom__coordinates(simplified))

    # Zero-area sliver returns integer() and empty table respectively.
    sliver <- data.table::data.table(
        POINT_NO = 0:2,
        POINT_X = c(0, 1, 2),
        POINT_Y = 0.0,
        POINT_Z = 0.0
    )
    expect_identical(
        surface__simplify_coordinates(geom__coordinates(sliver)),
        integer()
    )
    expect_equal(nrow(surface__simplify_polygon(sliver)), 0L)
})

test_that("direct partitions remove redundant corners and preserve source area", {
    cases <- list(
        rectangle = partition_test__polygon(c(0, 3, 3, 0), c(0, 0, 2, 2)),
        junction = partition_test__polygon(c(0, 1, 3, 3, 0), c(0, 0, 0, 2, 2)),
        paired = partition_test__polygon(
            c(0, 1, 2, 3, 3, 2, 1, 0),
            c(0, 0, 0, 0, 2, 2, 2, 2)
        ),
        concave = partition_test__polygon(
            c(0, 3, 3, 1, 1, 0),
            c(0, 0, 1, 1, 3, 3)
        ),
        notched = partition_test__polygon(
            c(0, 4, 4, 3, 3, 1, 1, 0),
            c(0, 0, 4, 4, 1, 1, 4, 4)
        )
    )
    expected <- c(rectangle = 1L, junction = 1L, paired = 1L, concave = 2L)
    for (name in names(cases)) {
        for (reverse in c(FALSE, TRUE)) {
            input <- data.table::copy(cases[[name]])
            if (reverse) {
                input <- input[nrow(input):1L]
            }
            original <- data.table::copy(input)
            value <- surface__partition_by_diagonals(input)
            expect_false(is.null(value), info = name)
            if (is.null(value)) {
                next
            }
            expect_identical(input, original)
            area <- value[, .(area = geom__polygon_area(.SD)), by = PART]
            expect_equal(
                sum(area$area),
                geom__polygon_area(input),
                tolerance = 1e-10
            )
            expect_true(all(
                value[, !any(surface__redundant_vertices(.SD)), by = PART]$V1
            ))
            expect_true(all(
                value[, geom__polygon_is_convex(.SD, 1e-6), by = PART]$V1
            ))
            expect_equal(
                nrow(unique(value[, .(POINT_X, POINT_Y, POINT_Z)])),
                nrow(surface__simplify_polygon(input))
            )
            if (name %in% names(expected)) {
                expect_equal(data.table::uniqueN(value$PART), expected[[name]])
            }
        }
    }
})

test_that("unsupported direct partitions select the existing fallback", {
    input <- partition_test__polygon(c(0, 3, 3, 0), c(0, 0, 2, 2))
    expect_null(surface__partition_by_diagonals(input[0L]))
    expect_null(surface__partition_by_diagonals(input[1:2]))
    missing <- data.table::copy(input)
    data.table::set(missing, j = "POINT_X", value = NA_real_)
    expect_null(surface__partition_by_diagonals(missing))
    data.table::set(missing, i = 1L, j = "POINT_X", value = 0.0)
    expect_null(surface__partition_by_diagonals(missing))
    expect_null(surface__partition_by_diagonals(input[c(1L, 1L, 2:4)]))
    expect_null(surface__partition_by_diagonals(input[rep(1:4, 33L)]))
    expect_null(surface__partition_by_diagonals(input, input))
    nonplanar <- data.table::copy(input)
    data.table::set(nonplanar, i = 1L, j = "POINT_Z", value = 1.0)
    expect_null(surface__partition_by_diagonals(nonplanar))
    # Openings must retain the established near-corner clearance policy.
    opening <- partition_test__polygon(c(1, 2, 2, 1), c(0.5, 0.5, 1.5, 1.5))
    expect_equal(
        surface__partition_polygon(input, opening),
        surface__triangulate_polygon(input, opening)
    )
})

test_that("adjacent triangles merge into one convex surface", {
    # Two triangles are an auxiliary mesh of one rectangular DeST face. Their
    # common diagonal may be deleted without changing its boundary or area.
    surface <- data.table::rbindlist(list(
        data.table::data.table(
            PART = 1L,
            POINT_NO = 0:2,
            POINT_X = c(0, 4, 4),
            POINT_Y = c(0, 0, 3),
            POINT_Z = 0
        ),
        data.table::data.table(
            PART = 2L,
            POINT_NO = 0:2,
            POINT_X = c(0, 4, 0),
            POINT_Y = c(0, 3, 3),
            POINT_Z = 0
        )
    ))

    merged <- surface__merge_convex_parts(surface)

    expect_equal(data.table::uniqueN(merged$PART), 1L)
    expect_equal(nrow(merged), 4L)
    following <- seq_len(nrow(merged)) %% nrow(merged) + 1L
    expect_equal(
        abs(sum(
            merged$POINT_X *
                merged$POINT_Y[following] -
                merged$POINT_X[following] * merged$POINT_Y
        )) /
            2.0,
        12.0
    )
})

test_that("convex-part merging rejects a non-planar polygon", {
    # The two triangles are individually planar, but deleting their shared
    # diagonal would create a quadrilateral with one vertex 5 mm off plane.
    surface <- data.table::rbindlist(list(
        data.table::data.table(
            PART = 1L,
            POINT_NO = 0:2,
            POINT_X = c(0, 1, 1),
            POINT_Y = c(0, 0, 1),
            POINT_Z = c(0, 0, 0.005)
        ),
        data.table::data.table(
            PART = 2L,
            POINT_NO = 0:2,
            POINT_X = c(0, 1, 0),
            POINT_Y = c(0, 1, 1),
            POINT_Z = c(0, 0.005, 0)
        )
    ))

    merged <- surface__merge_convex_parts(surface)

    expect_equal(data.table::uniqueN(merged$PART), 2L)
})

test_that("convex-part merging is independent of part traversal order", {
    # This concave polygon has several legal local merges. A stable merge policy
    # must not emit a different number of surfaces when part rows are reordered.
    polygon <- data.table::data.table(
        VERTEX = 1:10,
        POINT_NO = 0:9,
        POINT_X = c(
            0.989748214576005,
            0.585767730908300,
            -0.816434295808996,
            -2.094515643110917,
            -2.547365040702336,
            1.300509053897897,
            1.800024425395703,
            1.145867268715982,
            2.272045004267075,
            1.060572752934251
        ),
        POINT_Y = c(
            0.406676496443011,
            1.837457261328847,
            2.070688628786034,
            1.486738100706347,
            -2.118904161038813,
            -1.350773412036306,
            -1.142463925382292,
            -0.553086176099802,
            -0.853681349296615,
            -0.197666698611673
        ),
        POINT_Z = 0
    )
    profile <- eplus_geom__profile()
    profile$coordinate_distance <- 1e-5
    triangle <- surface__triangulate_polygon(polygon, profile = profile)
    reorder_parts <- function(order) {
        data.table::rbindlist(lapply(order, function(part) {
            triangle[PART == part]
        }))
    }

    first <- surface__merge_convex_parts(
        reorder_parts(c(5L, 7L, 6L, 1L, 3L, 2L, 4L, 8L)),
        distance_tolerance = 1e-5
    )
    second <- surface__merge_convex_parts(
        reorder_parts(c(3L, 5L, 2L, 1L, 6L, 4L, 8L, 7L)),
        distance_tolerance = 1e-5
    )

    expect_equal(
        data.table::uniqueN(first$PART),
        data.table::uniqueN(second$PART)
    )
})

test_that("window-aware host triangulation avoids sub-centimetre slivers", {
    host <- data.table::data.table(
        POINT_NO = 0:4,
        POINT_X = c(99.324, 99.421, 99.421, 81.774, 81.774),
        POINT_Y = 9.075,
        POINT_Z = c(9.0, 9.0, 13.5, 13.5, 9.0)
    )
    window <- data.table::data.table(
        POINT_NO = 0:3,
        POINT_X = c(85.604, 95.591, 95.591, 85.604),
        POINT_Y = 9.075,
        POINT_Z = c(9.977, 9.977, 12.523, 12.523)
    )

    triangulated <- surface__triangulate_polygon(host, window)
    clipped <- lapply(unique(triangulated$PART), function(part) {
        geom__clip_polygon(window, triangulated[PART == part])
    })
    clipped <- Filter(Negate(is.null), clipped)

    host_area <- sum(triangulated[, geom__polygon_area(.SD), by = "PART"]$V1)
    clipped_area <- sum(vapply(clipped, geom__polygon_area, numeric(1L)))
    expect_equal(host_area, geom__polygon_area(host), tolerance = 1e-8)
    expect_equal(clipped_area, geom__polygon_area(window), tolerance = 1e-6)
})

test_that("window-clear triangulation search has a deterministic state cap", {
    polygon <- data.table::data.table(
        POINT_NO = 0:5,
        POINT_X = c(0, 3, 3, 1, 1, 0),
        POINT_Y = c(0, 0, 1, 1, 3, 3),
        POINT_Z = 0
    )
    avoid <- data.table::data.table(
        POINT_X = 0.5,
        POINT_Y = 0.5,
        POINT_Z = 0
    )
    profile <- eplus_geom__profile()
    profile$triangulation_max_states <- 0L

    triangle <- surface__triangulate_polygon(polygon, avoid, profile)

    expect_equal(data.table::uniqueN(triangle$PART), nrow(polygon) - 2L)
    expect_equal(
        sum(triangle[, geom__polygon_area(.SD), by = "PART"]$V1),
        geom__polygon_area(polygon),
        tolerance = 1e-8
    )
})

test_that("local roof incidence is independent of rotation and translation", {
    roof <- decompose_test__face(1L, c(0, 4, 4, 2, 2, 0), c(0, 0, 1, 1, 3, 3))
    wall <- decompose_test__face(
        2L,
        c(1, 3, 3, 1),
        c(0, 0, 0, 0),
        c(0, 0, 2, 2),
        type = "Wall"
    )
    # A reversed, partial wall edge still shares positive roof-boundary length.
    wall <- wall[4:1, ]
    theta <- 0.731
    rotation <- matrix(c(cos(theta), sin(theta), -sin(theta), cos(theta)), 2L)
    for (value in list(roof, wall)) {
        xy <- as.matrix(value[, c("POINT_X", "POINT_Y"), with = FALSE])
        transformed <- xy %*% rotation
        data.table::set(value, j = "POINT_X", value = transformed[, 1L] + 1000)
        data.table::set(value, j = "POINT_Y", value = transformed[, 2L] - 2000)
        data.table::set(value, j = "POINT_Z", value = value$POINT_Z + 30)
    }
    expect_identical(
        surface__roof_rising_walls(roof, wall, eplus_geom__profile()),
        2L
    )
    expect_length(
        surface__roof_rising_walls(roof, wall[0], eplus_geom__profile()),
        0L
    )
})

test_that("surface__decompose_planes leaves input intact and splits only concave candidates", {
    roof <- decompose_test__face(1L, c(0, 4, 4, 2, 2, 0), c(0, 0, 1, 1, 3, 3))
    # Place the exterior concave wall away from the roof edge so the roof stays
    # unobstructed (1 part) while the exterior wall decomposes (> 1 part).
    wall <- decompose_test__face(
        2L,
        c(0, 4, 4, 2, 2, 0),
        c(10, 10, 10, 10, 10, 10),
        c(0, 0, 1, 1, 3, 3),
        type = "Wall"
    )
    combined <- data.table::rbindlist(list(roof, wall))
    point <- unique(
        combined[, c("PLANE", geom__coordinate_columns()), with = FALSE],
        by = c("PLANE", "POINT_NO")
    )
    original <- data.table::copy(point)
    decomposed <- surface__decompose_planes(point, combined)
    expect_identical(point, original)
    expect_equal(data.table::uniqueN(decomposed[PLANE == 1L]$PART), 1L)
    expect_gt(data.table::uniqueN(decomposed[PLANE == 2L]$PART), 1L)
    expect_equal(nrow(surface__decompose_planes(point[0L], combined[0L])), 0L)

    # Precomputed per-plane frames match uncached decomposition identically.
    profile <- eplus_geom__profile()
    plane_frames <- list(
        planes = c(1L, 2L),
        frames = list(
            geom__polygon_frame(point[PLANE == 1L], profile$normal_magnitude),
            geom__polygon_frame(point[PLANE == 2L], profile$normal_magnitude)
        )
    )
    with_frames <- surface__decompose_planes(
        point,
        combined,
        profile = profile,
        plane_frames = plane_frames
    )
    expect_equal(with_frames, decomposed)
})

test_that("surface__simplify_coordinates skips Newell only when input_valid = TRUE and no vertex is dropped", {
    clean_rect <- matrix(
        c(0, 0, 0, 4, 0, 0, 4, 3, 0, 0, 3, 0),
        ncol = 3L,
        byrow = TRUE
    )
    collinear_rect <- matrix(
        c(0, 0, 0, 2, 0, 0, 4, 0, 0, 4, 3, 0, 0, 3, 0),
        ncol = 3L,
        byrow = TRUE
    )
    newell_calls <- 0L
    orig_newell <- geom__newell_vector
    local_mocked_bindings(
        geom__newell_vector = function(value) {
            newell_calls <<- newell_calls + 1L
            orig_newell(value)
        }
    )

    expect_identical(
        surface__simplify_coordinates(clean_rect, input_valid = TRUE),
        1:4
    )
    expect_identical(newell_calls, 0L)

    expect_identical(
        surface__simplify_coordinates(collinear_rect, input_valid = TRUE),
        c(1L, 3L, 4L, 5L)
    )
    expect_identical(newell_calls, 1L)

    expect_identical(
        surface__simplify_coordinates(clean_rect, input_valid = FALSE),
        1:4
    )
    expect_identical(newell_calls, 2L)
})

test_that("surface__partition_polygon_with_holes handles single, multi-hole, and rejects invalid holes", {
    prof <- eplus_geom__profile()
    outer <- matrix(
        c(0, 0, 0, 12, 0, 0, 12, 10, 0, 0, 10, 0),
        ncol = 3L,
        byrow = TRUE
    )
    hole1 <- matrix(
        c(2, 2, 0, 4, 2, 0, 4, 4, 0, 2, 4, 0),
        ncol = 3L,
        byrow = TRUE
    )
    single <- surface__partition_polygon_with_holes(
        outer,
        list(hole1),
        101L,
        prof
    )
    expect_equal(single$audit$hole_count, 1L)
    expect_equal(single$audit$outer_area, 120.0)
    expect_equal(single$audit$hole_area, 4.0)
    expect_equal(single$audit$net_area, 116.0, tolerance = 1e-8)
    expect_true(
        single$audit$part_count >= 4L && single$audit$part_count <= 8L
    )

    # Multiple holes including shared max-X aligned shafts
    hole2 <- matrix(
        c(2, 6, 0, 4, 6, 0, 4, 8, 0, 2, 8, 0),
        ncol = 3L,
        byrow = TRUE
    )
    hole3 <- matrix(
        c(7, 3, 0, 10, 3, 0, 10, 7, 0, 7, 7, 0),
        ncol = 3L,
        byrow = TRUE
    )
    multi <- surface__partition_polygon_with_holes(
        outer,
        list(hole1, hole2, hole3),
        102L,
        prof
    )
    expect_equal(multi$audit$hole_count, 3L)
    expect_equal(multi$audit$hole_area, 20.0)
    expect_equal(multi$audit$net_area, 100.0, tolerance = 1e-8)

    # Non-coplanar or degenerate hole must fail explicitly
    bad_hole <- hole1
    bad_hole[, 3L] <- 0.5
    expect_error(
        surface__partition_polygon_with_holes(
            outer,
            list(bad_hole),
            103L,
            prof
        ),
        class = "destep_hole_partition_error"
    )
})

test_that("surface__partition_raw_concave isolates sub-cm leg while preserving valid leg of L-ribbon", {
    prof <- eplus_geom__profile()
    # 6-vertex L-ribbon with one 0.00438 m sub-cm leg and one 0.01386 m valid leg
    l_ribbon <- matrix(
        c(
            0.00438,
            0.01386,
            5.8,
            0.00438,
            2.25372,
            5.8,
            0.00000,
            2.25372,
            5.8,
            0.00000,
            0.00000,
            5.8,
            2.00912,
            0.00000,
            5.8,
            2.00912,
            0.01386,
            5.8
        ),
        ncol = 3L,
        byrow = TRUE
    )
    parts <- surface__partition_raw_concave(l_ribbon, prof)
    expect_equal(length(parts), 2L)
    min_edges <- vapply(parts, geom__polygon_min_edge, numeric(1L))
    expect_true(any(min_edges > prof$coordinate_distance))
    expect_true(any(min_edges < prof$coordinate_distance))
})
