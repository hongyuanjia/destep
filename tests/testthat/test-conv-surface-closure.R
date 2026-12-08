# Isolate the 55-face room that exposed a cleanup-stage enclosure failure in
# the 26.1 prototype diagnostic. The CSV contains geometry only; synthetic
# self-references make this a non-repeated room without external dependencies.
surface_test__cleanup_room <- function() {
    surface <- data.table::fread(testthat::test_path(
        "fixture",
        "cleanup-junction-room.csv"
    ))
    value <- list(
        ID = surface$FACE,
        PLANE = surface$FACE,
        NAME = paste0("Face ", surface$FACE),
        OUTPUT_ID = as.character(surface$FACE),
        ORIGINAL_NAME = paste0("Face ", surface$FACE),
        ROOM = "Cleanup room",
        TYPE_SURFACE = 0L,
        SIDE = 1L,
        CONSTRUCTION = "Slab",
        BOUNDARY = "Surface",
        BOUNDARY_OBJECT = paste0("Face ", surface$FACE),
        STOREY_ID = 1L,
        STOREY_MULTIPLIER = 1L,
        AZIMUTH = 0.0,
        TILT = 90.0,
        PART = 1L,
        PART_COUNT = 1L
    )
    for (name in names(value)) {
        data.table::set(surface, j = name, value = value[[name]])
    }
    surface
}

# Create complete room-side metadata around a diagnostic outline.
closure_test__face <- function(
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

test_that("EnergyPlus-compatible closure accepts a harmless T-junction", {
    # One wall splits the roof's long edge at x=1. EnergyPlus inserts that
    # collinear point during its second closure pass, so no exported split is
    # required. Moving the point off the edge creates a genuine open shell.
    face <- function(name, type, coordinate) {
        data.table::data.table(
            ROOM = "Room",
            OUTPUT_ID = name,
            TYPE = type,
            POINT_NO = seq_len(nrow(coordinate)) - 1L,
            POINT_X = coordinate[, 1L],
            POINT_Y = coordinate[, 2L],
            POINT_Z = coordinate[, 3L]
        )
    }
    shell <- data.table::rbindlist(list(
        face(
            "Floor",
            "Floor",
            rbind(
                c(0, 0, 0),
                c(0, 1, 0),
                c(2, 1, 0),
                c(2, 0, 0)
            )
        ),
        face(
            "Roof",
            "Roof",
            rbind(
                c(0, 0, 1),
                c(2, 0, 1),
                c(2, 1, 1),
                c(0, 1, 1)
            )
        ),
        face(
            "Front",
            "Wall",
            rbind(
                c(0, 0, 0),
                c(2, 0, 0),
                c(2, 0, 1),
                c(1, 0, 1),
                c(0, 0, 1)
            )
        ),
        face(
            "Back",
            "Wall",
            rbind(
                c(2, 1, 0),
                c(0, 1, 0),
                c(0, 1, 1),
                c(2, 1, 1)
            )
        ),
        face(
            "Left",
            "Wall",
            rbind(
                c(0, 1, 0),
                c(0, 0, 0),
                c(0, 0, 1),
                c(0, 1, 1)
            )
        ),
        face(
            "Right",
            "Wall",
            rbind(
                c(2, 0, 0),
                c(2, 1, 0),
                c(2, 1, 1),
                c(2, 0, 1)
            )
        )
    ))

    expect_length(surface__energyplus_unclosed_rooms(shell), 0L)
    open_shell <- data.table::copy(shell)
    open_shell[OUTPUT_ID == "Front" & POINT_NO == 3L, POINT_Z := 0.95]
    expect_equal(surface__energyplus_unclosed_rooms(open_shell), "Room")
})

test_that("second-pass T-junction closure does not request extra cuts", {
    # Two front walls meet whole floor/roof edges halfway along their length.
    # This is a true T-junction, not a removable point within one source face.
    faces <- list(
        rbind(c(0, 0, 0), c(0, 1, 0), c(2, 1, 0), c(2, 0, 0)),
        rbind(c(0, 0, 1), c(2, 0, 1), c(2, 1, 1), c(0, 1, 1)),
        rbind(c(0, 0, 0), c(1, 0, 0), c(1, 0, 1), c(0, 0, 1)),
        rbind(c(1, 0, 0), c(2, 0, 0), c(2, 0, 1), c(1, 0, 1)),
        rbind(c(2, 1, 0), c(0, 1, 0), c(0, 1, 1), c(2, 1, 1)),
        rbind(c(0, 1, 0), c(0, 0, 0), c(0, 0, 1), c(0, 1, 1)),
        rbind(c(2, 0, 0), c(2, 1, 0), c(2, 1, 1), c(2, 0, 1))
    )
    shell <- data.table::rbindlist(lapply(seq_along(faces), function(index) {
        xyz <- faces[[index]]
        value <- closure_test__face(
            index,
            xyz[, 1L],
            xyz[, 2L],
            xyz[, 3L],
            type = c("Floor", "Roof", rep("Wall", 5L))[[index]]
        )
        data.table::set(value, j = "ROOM", value = "T junction")
        data.table::set(value, j = "OUTPUT_ID", value = as.character(index))
        value
    }))
    expect_length(surface__energyplus_unclosed_rooms(shell), 0L)
    diagnostic <- surface__energyplus_unclosed_rooms(shell, details = TRUE)
    expect_length(diagnostic$output_ids, 0L)
    expect_equal(diagnostic$defects, 0)
    expect_equal(diagnostic$first_defects, 0)
})

test_that("closure detects breaks exposed by removable vertex cleanup", {
    surface <- surface_test__cleanup_room()
    original <- data.table::copy(surface)
    expect_equal(surface__energyplus_unclosed_rooms(surface), "Cleanup room")
    expect_equal(surface, original)
    # A collapsed face must not be silently removed from the room inventory.
    collapsed <- surface[1:3]
    data.table::set(collapsed, j = "OUTPUT_ID", value = "Collapsed")
    data.table::set(collapsed, j = "POINT_X", value = c(0, 0.005, 0))
    data.table::set(collapsed, j = "POINT_Y", value = c(0, 0, 0.005))
    data.table::set(collapsed, j = "POINT_Z", value = 0.0)
    expect_equal(surface__energyplus_unclosed_rooms(collapsed), "Cleanup room")
    expect_length(surface__energyplus_unclosed_rooms(surface[0L]), 0L)
})

test_that("source-closed near-edge rooms are preserved with explicit diagnostics", {
    surface <- surface_test__cleanup_room()
    original <- data.table::copy(surface)
    before <- surface[, .(area = geom__polygon_area(.SD)), by = ID]
    expect_warning(
        repaired <- surface__preserve_boundaries(surface),
        class = "destep_geometry_closure_tolerance"
    )
    source_profile <- eplus_geom__profile()
    source_profile$closure_vertex_distance <- source_profile$plane_distance
    expect_length(
        surface__energyplus_unclosed_rooms(repaired, source_profile),
        0L
    )
    expect_equal(
        data.table::uniqueN(repaired$OUTPUT_ID),
        data.table::uniqueN(surface$OUTPUT_ID)
    )
    pieces <- repaired[,
        .(area = geom__polygon_area(.SD)),
        by = .(ID, OUTPUT_ID)
    ]
    after <- pieces[, .(area = sum(area)), by = ID]
    data.table::setorder(before, ID)
    data.table::setorder(after, ID)
    expect_equal(after, before, tolerance = 1e-8)
    expect_true(all(repaired$BOUNDARY == "Surface"))
    expect_true(all(repaired$BOUNDARY_OBJECT == repaired$NAME))
    expect_true(all(repaired$CONSTRUCTION == "Slab"))
    expect_true(all(repaired$STOREY_MULTIPLIER == 1L))
    expect_true(all(repaired$BOUNDARY_MODE == "source"))
    expect_equal(surface, original)
})

test_that("an independent open room does not pull source-closed rooms into repair", {
    closed <- surface_test__cleanup_room()
    open <- data.table::copy(closed[
        closed$OUTPUT_ID == closed$OUTPUT_ID[[1L]],
    ])
    data.table::set(open, j = "ROOM", value = "Actual gap")
    data.table::set(open, j = "OUTPUT_ID", value = "open-face")
    data.table::set(open, j = "NAME", value = "Open face")
    data.table::set(open, j = "BOUNDARY", value = "Outdoors")
    data.table::set(open, j = "BOUNDARY_OBJECT", value = NA_character_)
    visited <- character()
    split_edges <- surface__split_edges
    local_mocked_bindings(
        surface__split_edges = function(surface, all_coordinates, profile) {
            visited <<- c(visited, surface$ROOM[[1L]])
            split_edges(surface, all_coordinates, profile)
        },
        surface__local_cuts = function(face, profile) list()
    )
    profile <- eplus_geom__profile()
    profile$closure_vertex_distance <- profile$plane_distance
    expect_error(
        surface__repair_source_edges(
            rbind(closed, open),
            data.table::data.table(),
            profile
        ),
        "Actual gap"
    )
    expect_true(length(visited) > 0L)
    expect_true(all(visited == "Actual gap"))
})

test_that("closure cleanup cache and exact-then-tolerance dedup preserve parity", {
    surface <- surface_test__cleanup_room()
    profile <- eplus_geom__profile()
    source_profile <- profile
    source_profile$closure_vertex_distance <- profile$plane_distance

    # Shared cleanup cache across source and engine tolerances produces the
    # exact same diagnostics as independent uncached passes.
    cache <- new.env(hash = TRUE, parent = emptyenv())
    src_cached <- surface__energyplus_unclosed_rooms(
        surface,
        source_profile,
        details = TRUE,
        cleanup_cache = cache
    )
    eng_cached <- surface__energyplus_unclosed_rooms(
        surface,
        profile,
        details = TRUE,
        cleanup_cache = cache
    )
    expect_gt(length(ls(cache)), 0L)
    expect_equal(
        src_cached,
        surface__energyplus_unclosed_rooms(
            surface,
            source_profile,
            details = TRUE
        )
    )
    expect_equal(
        eng_cached,
        surface__energyplus_unclosed_rooms(surface, profile, details = TRUE)
    )

    # Tolerance clustering still merges vertices within 1 cm after exact dedup:
    # build a 6-face closed unit cube and perturb one corner by 5 mm on one face.
    cube_face <- function(id, x, y, z) {
        data.table::data.table(
            OUTPUT_ID = id,
            ROOM = "Box",
            TYPE = "Wall",
            POINT_X = x,
            POINT_Y = y,
            POINT_Z = z
        )
    }
    box <- data.table::rbindlist(list(
        cube_face("f1", c(0, 1, 1, 0), c(0, 0, 1, 1), c(0, 0, 0, 0)),
        cube_face("f2", c(0, 1, 1, 0), c(0, 0, 1, 1), c(1, 1, 1, 1)),
        cube_face("f3", c(0, 1, 1, 0), c(0, 0, 0, 0), c(0, 0, 1, 1)),
        cube_face("f4", c(0, 1, 1, 0), c(1, 1, 1, 1), c(0, 0, 1, 1)),
        cube_face("f5", c(0, 0, 0, 0), c(0, 1, 1, 0), c(0, 0, 1, 1)),
        cube_face("f6", c(1, 1, 1, 1), c(0, 1, 1, 0), c(0, 0, 1, 1))
    ))
    data.table::set(box, i = 9L, j = "POINT_X", value = 0.005)
    expect_length(surface__energyplus_unclosed_rooms(box, profile), 0L)
    expect_equal(
        surface__energyplus_unclosed_rooms(box, source_profile),
        "Box"
    )
})

test_that("surface__cluster_vertices matches O(V^2) first-appearance clustering", {
    # Reference brute-force first-appearance clusterer.
    brute_cluster <- function(ex_x, ex_y, ex_z, tol) {
        n <- length(ex_x)
        ux <- numeric(n)
        uy <- numeric(n)
        uz <- numeric(n)
        out <- integer(n)
        nu <- 0L
        for (k in seq_len(n)) {
            if (nu > 0L) {
                idx <- seq_len(nu)
                hit <- which(
                    abs(ux[idx] - ex_x[[k]]) < tol &
                        abs(uy[idx] - ex_y[[k]]) < tol &
                        abs(uz[idx] - ex_z[[k]]) < tol
                )
                if (length(hit) > 0L) {
                    out[[k]] <- hit[[1L]]
                    next
                }
            }
            nu <- nu + 1L
            ux[[nu]] <- ex_x[[k]]
            uy[[nu]] <- ex_y[[k]]
            uz[[nu]] <- ex_z[[k]]
            out[[k]] <- nu
        }
        list(
            exact_to_cluster = out,
            ux = ux[seq_len(nu)],
            uy = uy[seq_len(nu)],
            uz = uz[seq_len(nu)],
            n_unique = nu
        )
    }

    # Chained points A-B-C: B joins A, C is >= tol from A so starts cluster 2.
    res_chain <- surface__cluster_vertices(
        c(0.0, 0.006, 0.012),
        c(0.0, 0.0, 0.0),
        c(0.0, 0.0, 0.0),
        0.01
    )
    expect_identical(res_chain$exact_to_cluster, c(1L, 1L, 2L))
    expect_identical(res_chain$n_unique, 2L)

    # Point within tol of two earlier representatives joins the earliest one.
    res_multi <- surface__cluster_vertices(
        c(0.0, 0.015, 0.008),
        c(0.0, 0.0, 0.0),
        c(0.0, 0.0, 0.0),
        0.01
    )
    expect_identical(res_multi$exact_to_cluster, c(1L, 2L, 1L))

    # Non-1mm coordinates within 1e-8 still merge at micro-tolerance.
    res_micro <- surface__cluster_vertices(
        c(1.0, 1.0 + 1e-9),
        c(2.0, 2.0),
        c(3.0, 3.0),
        1e-8
    )
    expect_identical(res_micro$exact_to_cluster, c(1L, 1L))

    # Exact 1mm-rounded coordinates short-circuit cleanly at 1e-8.
    res_1mm <- surface__cluster_vertices(
        c(0.000, 0.001, 0.002),
        c(0.000, 0.000, 0.000),
        c(0.000, 0.000, 0.000),
        1e-8
    )
    expect_identical(res_1mm$exact_to_cluster, 1:3)

    # Randomized stress parity across duplicate X planes and near-tol jitter.
    set.seed(42L)
    n <- 120L
    ex_x <- sample(c(0, 0.004, 0.009, 1, 1.005, 2), n, replace = TRUE) +
        stats::runif(n, -0.002, 0.002)
    ex_y <- sample(c(0, 0.005, 1), n, replace = TRUE) +
        stats::runif(n, -0.003, 0.003)
    ex_z <- sample(c(0, 0.006, 3), n, replace = TRUE) +
        stats::runif(n, -0.003, 0.003)
    expect_identical(
        surface__cluster_vertices(ex_x, ex_y, ex_z, 0.01),
        brute_cluster(ex_x, ex_y, ex_z, 0.01)
    )
    expect_identical(
        surface__cluster_vertices(
            numeric(),
            numeric(),
            numeric(),
            0.01
        )$n_unique,
        0L
    )
})

test_that("Pass 2 skip certification respects L_inf separation and T-junctions", {
    # L_2 > 0.01 m but L_inf = 0.008 <= 0.01 m must report close vertices.
    expect_true(surface__has_close_vertices(
        c(0, 0.008),
        c(0, 0.008),
        c(0, 0),
        0.01
    ))
    expect_false(surface__has_close_vertices(
        c(0, 0.02),
        c(0, 0),
        c(0, 0),
        0.01
    ))
    expect_false(surface__has_close_vertices(1.0, 2.0, 3.0, 0.01))

    # Build a closed unit cube (min separation 1 m > 0.01 m) and a T-junction
    # cube (closed only on Pass 1's second pass).
    cube_face <- function(room, id, x, y, z, type = "Wall") {
        data.table::data.table(
            OUTPUT_ID = id,
            ROOM = room,
            TYPE = type,
            POINT_X = x,
            POINT_Y = y,
            POINT_Z = z
        )
    }
    clean_box <- data.table::rbindlist(list(
        cube_face(
            "c1",
            "c1",
            c(0, 1, 1, 0),
            c(0, 0, 1, 1),
            c(0, 0, 0, 0),
            "Floor"
        ),
        cube_face(
            "c1",
            "c2",
            c(0, 1, 1, 0),
            c(0, 0, 1, 1),
            c(1, 1, 1, 1),
            "Roof"
        ),
        cube_face("c1", "c3", c(0, 1, 1, 0), c(0, 0, 0, 0), c(0, 0, 1, 1)),
        cube_face("c1", "c4", c(0, 1, 1, 0), c(1, 1, 1, 1), c(0, 0, 1, 1)),
        cube_face("c1", "c5", c(0, 0, 0, 0), c(0, 1, 1, 0), c(0, 0, 1, 1)),
        cube_face("c1", "c6", c(1, 1, 1, 1), c(0, 1, 1, 0), c(0, 0, 1, 1))
    ))
    t_box <- data.table::rbindlist(list(
        cube_face(
            "t1",
            "t1",
            c(0, 0, 2, 2),
            c(0, 1, 1, 0),
            c(0, 0, 0, 0),
            "Floor"
        ),
        cube_face(
            "t1",
            "t2",
            c(0, 2, 2, 0),
            c(0, 0, 1, 1),
            c(1, 1, 1, 1),
            "Roof"
        ),
        cube_face("t1", "t3", c(0, 1, 1, 0), c(0, 0, 0, 0), c(0, 0, 1, 1)),
        cube_face("t1", "t4", c(1, 2, 2, 1), c(0, 0, 0, 0), c(0, 0, 1, 1)),
        cube_face("t1", "t5", c(2, 0, 0, 2), c(1, 1, 1, 1), c(0, 0, 1, 1)),
        cube_face("t1", "t6", c(0, 0, 0, 0), c(1, 0, 0, 1), c(0, 0, 1, 1)),
        cube_face("t1", "t7", c(2, 2, 2, 2), c(0, 1, 1, 0), c(0, 0, 1, 1))
    ))
    profile <- eplus_geom__profile()
    source_profile <- profile
    source_profile$closure_vertex_distance <- profile$plane_distance

    diag <- surface__energyplus_unclosed_rooms(
        rbind(clean_box, t_box),
        source_profile,
        details = TRUE,
        check_engine_tolerance = profile$closure_vertex_distance
    )
    expect_length(diag$rooms, 0L)
    # Clean box is certified to skip Pass 2; T-junction box is NOT certified.
    expect_identical(diag$strict_closed_rooms, "c1")
})

test_that("vectorized surface__local_cuts matches 3-D shoelace and crossing checks", {
    profile <- eplus_geom__profile()
    # Reference unvectorized diagonal enumeration using 3-D Newell areas.
    ref_local_cuts <- function(face) {
        n <- nrow(face)
        frame <- geom__polygon_frame(face)
        xy <- frame$xy
        out <- list()
        for (i in seq_len(n - 2L)) {
            for (j in seq.int(i + 2L, n)) {
                if (i == 1L && j == n) {
                    next
                }
                first <- face[seq.int(i, j)]
                second <- face[c(seq.int(j, n), seq_len(i))]
                a1 <- geom__polygon_area(first)
                a2 <- geom__polygon_area(second)
                if (a1 <= profile$area || a2 <= profile$area) {
                    next
                }
                mid <- (xy[i, ] + xy[j, ]) / 2
                inside <- FALSE
                crosses <- FALSE
                for (k in seq_len(n)) {
                    nxt <- k %% n + 1L
                    a <- xy[k, ]
                    b <- xy[nxt, ]
                    if (
                        (a[[2L]] > mid[[2L]]) != (b[[2L]] > mid[[2L]]) &&
                            mid[[1L]] <
                                a[[1L]] +
                                    (mid[[2L]] - a[[2L]]) *
                                        (b[[1L]] - a[[1L]]) /
                                        (b[[2L]] - a[[2L]])
                    ) {
                        inside <- !inside
                    }
                    if (
                        !k %in% c(i, j) &&
                            !nxt %in% c(i, j) &&
                            geom__segments_properly_cross(
                                xy[i, ],
                                xy[j, ],
                                a,
                                b,
                                profile$intersection
                            )
                    ) {
                        crosses <- TRUE
                    }
                }
                if (
                    inside &&
                        !crosses &&
                        abs(a1 + a2 - frame$area) <= profile$area
                ) {
                    out[[length(out) + 1L]] <- list(first, second)
                }
            }
        }
        out
    }

    # Concave L-shape tilted in 3-D (z = x plane): 5 valid interior diagonals.
    l_shape <- data.table::data.table(
        POINT_NO = 0:5,
        POINT_X = c(0, 4, 4, 2, 2, 0),
        POINT_Y = c(0, 0, 1, 1, 3, 3),
        POINT_Z = c(0, 4, 4, 2, 2, 0)
    )
    cuts <- surface__local_cuts(l_shape, profile)
    expected_cuts <- ref_local_cuts(l_shape)
    expect_length(cuts, 5L)
    expect_equal(cuts, expected_cuts)
    expect_equal(
        lapply(cuts, function(x) x[[1L]]$POINT_NO),
        list(0:2, 0:3, 0:4, 1:3, 3:5)
    )

    # Notched U-shape exercises diagonals rejected by crossing and exterior midpoints.
    u_shape <- data.table::data.table(
        POINT_NO = 0:7,
        POINT_X = c(0, 4, 4, 3, 3, 1, 1, 0),
        POINT_Y = c(0, 0, 4, 4, 1, 1, 4, 4),
        POINT_Z = 0.0
    )
    expect_equal(surface__local_cuts(u_shape, profile), ref_local_cuts(u_shape))

    # Triangle and empty/degenerate inputs yield no cuts.
    expect_length(surface__local_cuts(l_shape[1:3], profile), 0L)
    degen <- data.table::copy(l_shape[1:4])
    data.table::set(degen, j = "POINT_Y", value = 0.0)
    expect_length(surface__local_cuts(degen, profile), 0L)
})

test_that("surface__repair_source_edges scopes trials to 1-2 touched rooms and updates by delta", {
    # Build two independent failing 55-face rooms plus one already-closed box.
    # Every trial cut must inspect only the 1-2 touched rooms (never dragging
    # the other unrelated failing room or the untouched closed room), and after
    # initial diagnosis the full building must never be re-checked on accepted
    # iterations.
    make_shifted <- function(room_name, id_off, x_off) {
        s <- surface_test__cleanup_room()
        data.table::set(s, NULL, "POINT_X", s$POINT_X + x_off)
        data.table::set(s, NULL, "ID", s$ID + id_off)
        data.table::set(s, NULL, "PLANE", s$PLANE + id_off)
        data.table::set(s, NULL, "NAME", paste0(room_name, "_", s$FACE))
        data.table::set(
            s,
            NULL,
            "ORIGINAL_NAME",
            paste0(room_name, "_", s$FACE)
        )
        data.table::set(s, NULL, "OUTPUT_ID", paste0(s$ID, "-1"))
        data.table::set(s, NULL, "ROOM", room_name)
        data.table::set(
            s,
            NULL,
            "BOUNDARY_OBJECT",
            paste0(room_name, "_", s$FACE)
        )
        s
    }
    closed_box <- data.table::rbindlist(lapply(
        list(
            list(
                f = 1L,
                t = "Floor",
                x = c(0, 0, 2, 2),
                y = c(0, 2, 2, 0),
                z = c(0, 0, 0, 0)
            ),
            list(
                f = 2L,
                t = "Roof",
                x = c(0, 2, 2, 0),
                y = c(0, 0, 2, 2),
                z = c(2, 2, 2, 2)
            ),
            list(
                f = 3L,
                t = "Wall",
                x = c(0, 2, 2, 0),
                y = c(0, 0, 0, 0),
                z = c(0, 0, 2, 2)
            ),
            list(
                f = 4L,
                t = "Wall",
                x = c(2, 0, 0, 2),
                y = c(2, 2, 2, 2),
                z = c(0, 0, 2, 2)
            ),
            list(
                f = 5L,
                t = "Wall",
                x = c(0, 0, 0, 0),
                y = c(2, 0, 0, 2),
                z = c(0, 0, 2, 2)
            ),
            list(
                f = 6L,
                t = "Wall",
                x = c(2, 2, 2, 2),
                y = c(0, 2, 2, 0),
                z = c(0, 0, 2, 2)
            )
        ),
        function(fc) {
            fid <- 5000L + fc$f
            data.table::data.table(
                FACE = fc$f,
                TYPE = fc$t,
                POINT_NO = 0:3,
                POINT_X = fc$x + 500,
                POINT_Y = fc$y,
                POINT_Z = fc$z,
                ID = fid,
                PLANE = fid,
                NAME = paste0("Closed_", fc$f),
                OUTPUT_ID = paste0(fid, "-1"),
                ORIGINAL_NAME = paste0("Closed_", fc$f),
                ROOM = "ClosedRoom",
                TYPE_SURFACE = 0L,
                SIDE = 1L,
                CONSTRUCTION = "Slab",
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                STOREY_ID = 1L,
                STOREY_MULTIPLIER = 1L,
                AZIMUTH = 0.0,
                TILT = 90.0,
                PART = 1L,
                PART_COUNT = 1L
            )
        }
    ))
    bldg <- data.table::rbindlist(list(
        make_shifted("FailA", 100L, 0),
        make_shifted("FailB", 200L, 200),
        closed_box
    ))

    profile <- eplus_geom__profile()
    checked_room_counts <- integer()
    orig_unclosed <- surface__energyplus_unclosed_rooms
    local_mocked_bindings(
        surface__energyplus_unclosed_rooms = function(
            surface,
            ...
        ) {
            checked_room_counts <<- c(
                checked_room_counts,
                data.table::uniqueN(surface$ROOM)
            )
            orig_unclosed(surface, ...)
        }
    )

    repaired <- surface__repair_source_edges(
        bldg,
        data.table::data.table(),
        profile
    )
    repair_checked_counts <- checked_room_counts
    # Exactly one full-building check (3 rooms); every subsequent trial/restore
    # check touches at most 1-2 rooms (never all 3 or both unrelated failing rooms).
    expect_identical(sum(repair_checked_counts == 3L), 1L)
    expect_true(all(repair_checked_counts[-1L] <= 2L))
    expect_length(surface__energyplus_unclosed_rooms(repaired, profile), 0L)
    # Untouched closed room rows remain identical.
    expect_equal(
        repaired[ROOM == "ClosedRoom"],
        closed_box
    )
})

test_that("sliver_adjusted_rooms and pre-existing raw_surface open shells behave cleanly", {
    prof <- eplus_geom__profile()
    make_box <- function(room, y_shift_wall = 0.0) {
        faces <- list(
            data.table::data.table(
                ROOM = room,
                TYPE = "Floor",
                OUTPUT_ID = paste0(room, "-f"),
                PLANE = 1L,
                PART_COUNT = 1L,
                NAME = paste0(room, "_f"),
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                ID = 1L,
                ORIGINAL_NAME = paste0(room, "_f"),
                POINT_NO = 0:3,
                POINT_X = c(0, 0, 4, 4),
                POINT_Y = c(0, 3, 3, 0),
                POINT_Z = 0
            ),
            data.table::data.table(
                ROOM = room,
                TYPE = "Ceiling",
                OUTPUT_ID = paste0(room, "-c"),
                PLANE = 2L,
                PART_COUNT = 1L,
                NAME = paste0(room, "_c"),
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                ID = 2L,
                ORIGINAL_NAME = paste0(room, "_c"),
                POINT_NO = 0:3,
                POINT_X = c(0, 4, 4, 0),
                POINT_Y = c(0, 0, 3, 3),
                POINT_Z = 3
            ),
            data.table::data.table(
                ROOM = room,
                TYPE = "Wall",
                OUTPUT_ID = paste0(room, "-w1"),
                PLANE = 3L,
                PART_COUNT = 1L,
                NAME = paste0(room, "_w1"),
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                ID = 3L,
                ORIGINAL_NAME = paste0(room, "_w1"),
                POINT_NO = 0:3,
                POINT_X = c(0, 4, 4, 0),
                POINT_Y = rep(y_shift_wall, 4L),
                POINT_Z = c(0, 0, 3, 3)
            ),
            data.table::data.table(
                ROOM = room,
                TYPE = "Wall",
                OUTPUT_ID = paste0(room, "-w2"),
                PLANE = 4L,
                PART_COUNT = 1L,
                NAME = paste0(room, "_w2"),
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                ID = 4L,
                ORIGINAL_NAME = paste0(room, "_w2"),
                POINT_NO = 0:3,
                POINT_X = c(4, 4, 4, 4),
                POINT_Y = c(0, 3, 3, 0),
                POINT_Z = c(0, 0, 3, 3)
            ),
            data.table::data.table(
                ROOM = room,
                TYPE = "Wall",
                OUTPUT_ID = paste0(room, "-w3"),
                PLANE = 5L,
                PART_COUNT = 1L,
                NAME = paste0(room, "_w3"),
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                ID = 5L,
                ORIGINAL_NAME = paste0(room, "_w3"),
                POINT_NO = 0:3,
                POINT_X = c(4, 0, 0, 4),
                POINT_Y = c(3, 3, 3, 3),
                POINT_Z = c(0, 0, 3, 3)
            ),
            data.table::data.table(
                ROOM = room,
                TYPE = "Wall",
                OUTPUT_ID = paste0(room, "-w4"),
                PLANE = 6L,
                PART_COUNT = 1L,
                NAME = paste0(room, "_w4"),
                BOUNDARY = "Outdoors",
                BOUNDARY_OBJECT = NA_character_,
                ID = 6L,
                ORIGINAL_NAME = paste0(room, "_w4"),
                POINT_NO = 0:3,
                POINT_X = c(0, 0, 0, 0),
                POINT_Y = c(3, 0, 0, 3),
                POINT_Z = c(0, 0, 3, 3)
            )
        )
        data.table::rbindlist(faces)
    }

    # 4 mm gap due to omitted sub-cm sliver: closes at 0.01 m when listed in sliver_adjusted_rooms
    gap_4mm <- make_box("SlivRoom", y_shift_wall = 0.004)
    expect_error(
        surface__repair_local_edges(gap_4mm, data.table::data.table(), prof),
        "Could not preserve a closed EnergyPlus shell"
    )
    expect_no_warning(
        fixed_4mm <- surface__repair_local_edges(
            gap_4mm,
            data.table::data.table(),
            prof,
            sliver_adjusted_rooms = "SlivRoom"
        )
    )
    expect_equal(nrow(fixed_4mm), nrow(gap_4mm))

    # 20 mm gap (> 0.01 m): pre-existing in raw_surface emits destep_source_unclosed_shell;
    # converter-induced 20 mm gap on closed raw_surface still hard-aborts.
    gap_20mm <- make_box("RawOpenRoom", y_shift_wall = 0.02)
    cache_raw <- new.env(hash = TRUE, parent = emptyenv())
    expect_warning(
        out_raw <- surface__repair_local_edges(
            gap_20mm,
            data.table::data.table(),
            prof,
            cleanup_cache = cache_raw,
            raw_surface = gap_20mm
        ),
        class = "destep_source_unclosed_shell"
    )
    expect_equal(cache_raw$source_unclosed_rooms$room, "RawOpenRoom")
    closed_raw <- make_box("RawOpenRoom", y_shift_wall = 0.0)
    expect_error(
        surface__repair_local_edges(
            gap_20mm,
            data.table::data.table(),
            prof,
            raw_surface = closed_raw
        ),
        "Could not preserve a closed EnergyPlus shell"
    )
})
