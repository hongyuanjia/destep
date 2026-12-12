# Shared synthetic 3-D prism surface builder for geometry and solar-distribution
# unit tests. Generates outward-normal CCW BuildingSurface:Detailed rows.
geom_test__prism_surfaces <- function(
    room,
    xy,
    z0 = 0,
    z1 = 3,
    oid_start = 1L
) {
    n <- nrow(xy)
    rows <- vector("list", n + 2L)
    # Floor (clockwise from above -> outward normal -Z)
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
        POINT_Z = rep(z0, n)
    )
    # Roof (CCW from above -> outward normal +Z)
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
        POINT_Z = rep(z1, n)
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
            POINT_Z = c(z1, z0, z0, z1)
        )
    }
    data.table::rbindlist(rows)
}

# Return a 4-vertex CCW rectangular footprint matrix in meters for prism tests.
geom_test__box_xy <- function(x0 = 0, y0 = 0, dx = 4, dy = 4) {
    matrix(
        c(x0, y0, x0 + dx, y0, x0 + dx, y0 + dy, x0, y0 + dy),
        ncol = 2L,
        byrow = TRUE
    )
}

# Return a 6-vertex CCW concave L-shaped footprint matrix for non-convex tests.
geom_test__l_xy <- function(x0 = 10, y0 = 0) {
    matrix(
        c(
            x0,
            y0,
            x0 + 4,
            y0,
            x0 + 4,
            y0 + 2,
            x0 + 2,
            y0 + 2,
            x0 + 2,
            y0 + 4,
            x0,
            y0 + 4
        ),
        ncol = 2L,
        byrow = TRUE
    )
}

# Capture and muffle destep_nonconvex_solar_distribution warnings in tests.
geom_test__capture_nonconvex_warning <- function(expr) {
    caught <- NULL
    value <- withCallingHandlers(
        expr,
        destep_nonconvex_solar_distribution = function(w) {
            caught <<- w
            invokeRestart("muffleWarning")
        }
    )
    list(value = value, warning = caught)
}
