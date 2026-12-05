# Return the EnergyPlus geometry tolerances used by one conversion. Keeping the
# compatibility profile versioned prevents surface and subsurface algorithms
# from silently drifting to different numerical assumptions.
eplus_geom__profile <- function(version = EP_VERSIONS$geom_default) {
    version <- numeric_version(as.character(version))
    if (length(version) != 1L || is.na(version)) {
        stop("An EnergyPlus geometry profile needs exactly one valid version.")
    }
    reference_version <- numeric_version(EP_VERSIONS$geom_default)
    validated <- isTRUE(version == reference_version)
    if (!validated) {
        warning(
            sprintf(
                paste(
                    "EnergyPlus %s uses the geometry compatibility profile",
                    "validated against EnergyPlus %s."
                ),
                as.character(version),
                as.character(reference_version)
            ),
            call. = FALSE
        )
    }
    list(
        version = version,
        reference_version = reference_version,
        validated = validated,
        coordinate_distance = 0.01,
        closure_vertex_distance = 0.01,
        plane_distance = 1e-8,
        planarity_distance = 1e-6,
        boundary_inset_distance = 1e-8,
        area = 1e-6,
        zero_distance = 1e-12,
        normal_magnitude = 1e-12,
        angle = 1e-6,
        intersection = 1e-10,
        triangulation_max_states = 10000L
    )
}

# Extract one ordered polygon's XYZ matrix from either a data frame or an
# already numeric matrix. All shared geometry helpers use this one input check.
geom__coordinates <- function(value) {
    if (is.matrix(value)) {
        if (ncol(value) != 3L) {
            stop("A polygon coordinate matrix must have exactly three columns.")
        }
        return(matrix(as.double(value), ncol = 3L))
    }

    coordinate_columns <- c("POINT_X", "POINT_Y", "POINT_Z")
    if (!all(coordinate_columns %in% names(value))) {
        stop("A polygon must contain POINT_X, POINT_Y, and POINT_Z columns.")
    }
    cbind(
        POINT_X = as.double(.subset2(value, "POINT_X")),
        POINT_Y = as.double(.subset2(value, "POINT_Y")),
        POINT_Z = as.double(.subset2(value, "POINT_Z"))
    )
}

# Calculate the unnormalised Newell vector for an ordered 3-D polygon. Returning
# the raw vector lets callers derive area without inheriting normal-error policy.
geom__newell_vector <- function(value) {
    coordinate <- geom__coordinates(value)
    if (nrow(coordinate) < 3L) {
        return(c(0.0, 0.0, 0.0))
    }

    following <- seq_len(nrow(coordinate)) %% nrow(coordinate) + 1L
    c(
        sum(
            (coordinate[, 2L] - coordinate[following, 2L]) *
                (coordinate[, 3L] + coordinate[following, 3L])
        ),
        sum(
            (coordinate[, 3L] - coordinate[following, 3L]) *
                (coordinate[, 1L] + coordinate[following, 1L])
        ),
        sum(
            (coordinate[, 1L] - coordinate[following, 1L]) *
                (coordinate[, 2L] + coordinate[following, 2L])
        )
    )
}

# Calculate the signed shoelace area of one ordered two-dimensional polygon.
geom__signed_area_2d <- function(value) {
    value <- as.matrix(value)
    if (nrow(value) < 3L || ncol(value) != 2L) {
        return(0.0)
    }
    following <- seq_len(nrow(value)) %% nrow(value) + 1L
    sum(
        value[, 1L] * value[following, 2L] - value[following, 1L] * value[, 2L]
    ) /
        2.0
}

# Return the scalar two-dimensional cross product for the turn A -> B -> C.
geom__cross_2d <- function(a, b, c) {
    (b[[1L]] - a[[1L]]) *
        (c[[2L]] - a[[2L]]) -
        (b[[2L]] - a[[2L]]) * (c[[1L]] - a[[1L]])
}

# Test whether two-dimensional segments AB and CD properly cross each other
# (strictly straddling both lines beyond the intersection tolerance).
geom__segments_properly_cross <- function(a, b, c, d, tolerance = 1e-10) {
    c1 <- geom__cross_2d(a, b, c)
    c2 <- geom__cross_2d(a, b, d)
    c3 <- geom__cross_2d(c, d, a)
    c4 <- geom__cross_2d(c, d, b)
    c1 * c2 < -tolerance && c3 * c4 < -tolerance
}

# Build stable fixed-precision coordinate keys used for deterministic vertex
# indexing and canonical polygon cycle starts.
geom__coord_key <- function(x, y, z) {
    sprintf("%.12f|%.12f|%.12f", x, y, z)
}

# Iteratively collapse polygon edges shorter than distance_tolerance by dropping
# the trailing endpoint of the first short edge. Returns surviving row indices
# into `coords`, or integer() if the polygon collapses to a degenerate triangle.
geom__collapse_short_edges <- function(coords, distance_tolerance) {
    keep <- seq_len(nrow(coords))
    repeat {
        n <- length(keep)
        if (n == 0L) {
            return(integer())
        }
        cur <- coords[keep, , drop = FALSE]
        following <- seq_len(n) %% n + 1L
        short <- which(
            sqrt(rowSums((cur - cur[following, , drop = FALSE])^2)) <
                distance_tolerance
        )
        if (length(short) == 0L) {
            return(keep)
        }
        if (n <= 3L) {
            return(integer())
        }
        keep <- keep[-following[[short[[1L]]]]]
    }
}

# Derive the reusable geometric frame of one polygon: raw and unit normals,
# area, stable projection, signed projected area, and maximum planarity error.
geom__polygon_frame <- function(value, normal_tolerance = 1e-12) {
    coordinate <- geom__coordinates(value)
    newell <- geom__newell_vector(coordinate)
    magnitude <- sqrt(sum(newell^2))
    valid <- nrow(coordinate) >= 3L &&
        is.finite(magnitude) &&
        magnitude > normal_tolerance
    if (!valid) {
        return(list(
            valid = FALSE,
            coordinates = coordinate,
            newell = newell,
            magnitude = magnitude,
            area = magnitude / 2.0,
            normal = rep(NA_real_, 3L),
            projection = integer(),
            xy = matrix(numeric(), nrow = nrow(coordinate), ncol = 2L),
            signed_area = 0.0,
            planarity_error = Inf
        ))
    }

    normal <- newell / magnitude
    projection <- setdiff(1:3, which.max(abs(normal)))
    xy <- coordinate[, projection, drop = FALSE]
    origin <- coordinate[1L, ]
    planarity_error <- max(abs(as.vector(
        sweep(coordinate, 2L, origin, "-") %*% normal
    )))
    list(
        valid = TRUE,
        coordinates = coordinate,
        newell = newell,
        magnitude = magnitude,
        area = magnitude / 2.0,
        normal = normal,
        projection = projection,
        xy = xy,
        signed_area = geom__signed_area_2d(xy),
        planarity_error = planarity_error
    )
}

# Return a polygon unit normal while retaining the converter's explicit failure
# on degenerate geometry. Area-only and simplification callers use the raw frame.
geom__unit_normal <- function(value, normal_tolerance = 1e-12) {
    frame <- geom__polygon_frame(value, normal_tolerance)
    if (!frame$valid) {
        name <- if (!is.matrix(value) && "NAME" %in% names(value)) {
            value$NAME[[1L]]
        } else {
            "<unknown>"
        }
        stop(sprintf("DeST surface '%s' has a degenerate polygon.", name))
    }
    frame$normal
}

# Return the orientation-independent area of one ordered 3-D polygon.
geom__polygon_area <- function(value) {
    sqrt(sum(geom__newell_vector(value)^2)) / 2.0
}

# Create a deterministic undirected key for each edge endpoint pair.
geom__edge_key <- function(start, end) {
    if (!length(start)) {
        return(character())
    }
    paste(pmin(start, end), pmax(start, end), sep = "/")
}

# Return the standard coordinate columns copied between geometry and metadata.
geom__coordinate_columns <- function() {
    c("POINT_NO", "POINT_X", "POINT_Y", "POINT_Z")
}

# Canonicalise polygon winding and start vertex in its stable two-dimensional
# projection. Opposite room-side copies then produce identical partitions.
geom__canonicalize_polygon <- function(value, normal_tolerance = 1e-12) {
    value <- data.table::copy(value)
    frame <- geom__polygon_frame(value, normal_tolerance)
    if (!frame$valid) {
        return(value)
    }

    if (frame$signed_area < 0.0) {
        value <- value[nrow(value):1L]
    }
    key <- geom__coord_key(value$POINT_X, value$POINT_Y, value$POINT_Z)
    first <- order(key)[[1L]]
    order <- c(seq.int(first, nrow(value)), seq_len(first - 1L))
    value <- value[order]
    data.table::set(value, NULL, "POINT_NO", seq_len(nrow(value)) - 1L)
    value
}

# Rotate a correctly wound polygon to EnergyPlus's declared UpperLeftCorner.
# The local frame is viewed from outside: global Z defines up for non-horizontal
# faces, while roofs and floors use opposite drawing-page Y directions.
geom__rotate_polygon_upper_left <- function(
    value,
    normal_tolerance = 1e-12,
    coordinate_tolerance = 1e-9
) {
    value <- data.table::copy(value)
    frame <- geom__polygon_frame(value, normal_tolerance)
    if (!frame$valid) {
        return(value)
    }

    normal <- frame$normal
    up_reference <- if (abs(normal[[3L]]) < 1.0 - coordinate_tolerance) {
        c(0.0, 0.0, 1.0)
    } else {
        c(0.0, sign(normal[[3L]]), 0.0)
    }
    up <- up_reference - sum(up_reference * normal) * normal
    up <- up / sqrt(sum(up^2))

    # A viewer faces inward along -normal; inward cross up is screen-right.
    right <- c(
        -normal[[2L]] * up[[3L]] + normal[[3L]] * up[[2L]],
        -normal[[3L]] * up[[1L]] + normal[[1L]] * up[[3L]],
        -normal[[1L]] * up[[2L]] + normal[[2L]] * up[[1L]]
    )
    coordinates <- frame$coordinates
    up_score <- as.vector(coordinates %*% up)
    top <- which(max(up_score) - up_score <= coordinate_tolerance)
    right_score <- as.vector(coordinates %*% right)
    first <- top[[which.min(right_score[top])]]
    order <- c(seq.int(first, nrow(value)), seq_len(first - 1L))
    value <- value[order]
    data.table::set(value, NULL, "POINT_NO", seq_len(nrow(value)) - 1L)
    value
}

# Return whether a planar four-vertex polygon is a rectangle within the shared
# EnergyPlus angular and distance tolerances.
geom__polygon_is_rectangle <- function(
    value,
    angle_tolerance = 1e-6,
    distance_tolerance = 0.01,
    planarity_tolerance = 1e-6
) {
    if (nrow(value) != 4L) {
        return(FALSE)
    }
    frame <- geom__polygon_frame(value)
    if (!frame$valid || frame$planarity_error > planarity_tolerance) {
        return(FALSE)
    }

    xy <- frame$xy
    following <- seq_len(nrow(xy)) %% nrow(xy) + 1L
    next_following <- following[following]
    edge <- xy[following, , drop = FALSE] - xy
    next_edge <- xy[next_following, , drop = FALSE] -
        xy[following, , drop = FALSE]
    edge_length <- sqrt(rowSums(edge^2))
    next_length <- sqrt(rowSums(next_edge^2))
    if (
        any(edge_length < distance_tolerance) ||
            any(next_length < distance_tolerance)
    ) {
        return(FALSE)
    }

    right_angle <- abs(rowSums(edge * next_edge)) <=
        sin(angle_tolerance) * edge_length * next_length
    all(right_angle)
}

# Return whether all non-collinear turns of a planar polygon share one direction.
# The stable projection makes the predicate valid for any DeST surface tilt.
geom__polygon_is_convex <- function(
    value,
    angle_tolerance = 1e-6,
    frame = NULL
) {
    if (is.null(frame)) {
        frame <- geom__polygon_frame(value)
    }
    if (!frame$valid) {
        geom__unit_normal(value)
    }

    xy <- frame$xy
    previous <- c(nrow(xy), seq_len(nrow(xy) - 1L))
    following <- c(seq.int(2L, nrow(xy)), 1L)
    incoming <- xy - xy[previous, , drop = FALSE]
    outgoing <- xy[following, , drop = FALSE] - xy
    # (b - a) x (c - a) equals incoming x outgoing, avoiding per-vertex R loops.
    turn <- incoming[, 1L] * outgoing[, 2L] - incoming[, 2L] * outgoing[, 1L]
    scale <- sqrt(rowSums(incoming^2)) * sqrt(rowSums(outgoing^2))
    turn <- turn[abs(turn) > sin(angle_tolerance) * scale]
    length(turn) > 0L && (all(turn > 0.0) || all(turn < 0.0))
}

# Serialize one ordered polygon into EnergyPlus's repeated X/Y/Z vertex values.
geom__eplus_vertex_values <- function(value) {
    value <- value[order(value$POINT_NO)]
    coordinate <- geom__coordinates(value)
    as.list(as.double(t(coordinate)))
}

# Convert DeST azimuth and tilt metadata into one drawing-coordinate unit normal.
geom__expected_surface_normal <- function(azimuth, tilt, south_direction) {
    if (
        length(azimuth) != 1L ||
            length(tilt) != 1L ||
            is.na(azimuth) ||
            is.na(tilt)
    ) {
        stop(
            "A DeST surface must have one azimuth and tilt to determine its orientation."
        )
    }
    # DeST uses sentinel azimuths for downward and upward horizontal faces.
    if (azimuth == DEST_AZIMUTH_SENTINEL$floor_down) {
        return(c(0.0, 0.0, -1.0))
    }
    if (azimuth == DEST_AZIMUTH_SENTINEL$roof_up) {
        return(c(0.0, 0.0, 1.0))
    }

    direction <- (south_direction - 180.0 - azimuth) * pi / 180.0
    inclination <- tilt * pi / 180.0
    c(
        cos(direction) * sin(inclination),
        sin(direction) * sin(inclination),
        cos(inclination)
    )
}

# Reverse a polygon only when its geometric normal opposes the DeST outward
# direction, while rejecting coordinates inconsistent with direction metadata.
geom__orient_surface_polygon <- function(
    surface,
    south_direction,
    profile = eplus_geom__profile()
) {
    surface <- data.table::copy(surface)
    expected <- geom__expected_surface_normal(
        surface$AZIMUTH[[1L]],
        surface$TILT[[1L]],
        south_direction
    )
    alignment <- sum(
        geom__unit_normal(surface, profile$normal_magnitude) * expected
    )
    if (abs(alignment) <= profile$plane_distance) {
        stop(sprintf(
            "DeST surface '%s' polygon is inconsistent with its azimuth and tilt.",
            surface$NAME[[1L]]
        ))
    }
    if (alignment < 0.0) {
        surface <- surface[nrow(surface):1L]
    }
    geom__rotate_polygon_upper_left(
        surface,
        profile$normal_magnitude,
        profile$plane_distance
    )
}

# Clip one planar subsurface polygon against one convex host part. Intersections are
# interpolated in 3-D so the result stays on the original DeST middle plane even
# when the stable clipping projection omits a non-constant coordinate.
geom__clip_polygon <- function(
    subsurface,
    host,
    profile = eplus_geom__profile()
) {
    tolerance <- profile$intersection
    distance_tolerance <- profile$coordinate_distance
    boundary_inset <- profile$boundary_inset_distance
    frame <- geom__polygon_frame(host, profile$normal_magnitude)
    if (!frame$valid) {
        geom__unit_normal(host, profile$normal_magnitude)
    }
    if (
        frame$planarity_error > profile$planarity_distance ||
            !geom__polygon_is_convex(host, profile$angle)
    ) {
        stop(
            "A converted EnergyPlus subsurface host must be planar and convex."
        )
    }
    normal <- frame$normal
    projection <- frame$projection
    host_xy <- frame$xy
    if (frame$signed_area < 0.0) {
        host_xy <- host_xy[nrow(host_xy):1L, , drop = FALSE]
    }

    xyz <- geom__coordinates(subsurface)
    host_origin <- frame$coordinates[1L, ]
    plane_error <- abs(as.vector(sweep(xyz, 2L, host_origin, "-") %*% normal))
    if (any(plane_error > profile$planarity_distance)) {
        stop(
            "A DeST subsurface polygon is not coplanar with its converted host."
        )
    }
    value <- cbind(xyz, xyz[, projection, drop = FALSE])
    intersection <- function(start, end, clip_start, clip_end) {
        edge <- clip_end - clip_start
        segment <- end[4:5] - start[4:5]
        denominator <- edge[[1L]] * segment[[2L]] - edge[[2L]] * segment[[1L]]
        if (abs(denominator) <= tolerance) {
            return(start)
        }
        relative <- start[4:5] - clip_start
        position <- -(edge[[1L]] *
            relative[[2L]] -
            edge[[2L]] * relative[[1L]]) /
            denominator
        start + position * (end - start)
    }

    # Sutherland-Hodgman clipping is valid here because every host part passed
    # by surface conversion is either one convex face or one triangle.
    host_next <- c(seq.int(2L, nrow(host_xy)), 1L)
    for (edge_index in seq_len(nrow(host_xy))) {
        if (nrow(value) == 0L) {
            break
        }
        clip_start <- host_xy[edge_index, ]
        clip_end <- host_xy[host_next[[edge_index]], ]
        input <- value
        n_in <- nrow(input)
        # Clipping against one half-plane emits at most two vertices per input
        # edge (one intersection plus the current vertex).
        out_buf <- matrix(0.0, nrow = 2L * n_in, ncol = 5L)
        out_n <- 0L
        previous <- input[n_in, ]
        previous_inside <- geom__cross_2d(
            clip_start,
            clip_end,
            previous[4:5]
        ) >=
            -tolerance
        for (index in seq_len(n_in)) {
            current <- input[index, ]
            current_inside <- geom__cross_2d(
                clip_start,
                clip_end,
                current[4:5]
            ) >=
                -tolerance
            if (current_inside) {
                if (!previous_inside) {
                    out_n <- out_n + 1L
                    out_buf[out_n, ] <- intersection(
                        previous,
                        current,
                        clip_start,
                        clip_end
                    )
                }
                out_n <- out_n + 1L
                out_buf[out_n, ] <- current
            } else if (previous_inside) {
                out_n <- out_n + 1L
                out_buf[out_n, ] <- intersection(
                    previous,
                    current,
                    clip_start,
                    clip_end
                )
            }
            previous <- current
            previous_inside <- current_inside
        }
        value <- if (out_n > 0L) {
            out_buf[seq_len(out_n), , drop = FALSE]
        } else {
            matrix(numeric(), nrow = 0L, ncol = 5L)
        }
    }
    if (nrow(value) < 3L) {
        return(NULL)
    }

    # The reference EnergyPlus profile's CHKSBS test treats some vertices on
    # a triangulated host boundary as outside even when the analytical distance
    # is zero. Move only exact-boundary vertices an infinitesimal distance toward
    # the convex host centroid. The displacement is many orders below the
    # conversion coordinate tolerance; aggregate subsurface-area invariants remain
    # enforced.
    host_centroid <- colMeans(frame$coordinates)
    boundary <- vapply(
        seq_len(nrow(value)),
        function(index) {
            any(vapply(
                seq_len(nrow(host_xy)),
                function(edge_index) {
                    edge_end <- host_xy[host_next[[edge_index]], ]
                    edge <- edge_end - host_xy[edge_index, ]
                    abs(geom__cross_2d(
                        host_xy[edge_index, ],
                        edge_end,
                        value[index, 4:5]
                    )) /
                        sqrt(sum(edge^2)) <=
                        tolerance
                },
                logical(1L)
            ))
        },
        logical(1L)
    )
    if (any(boundary)) {
        for (index in which(boundary)) {
            direction <- host_centroid - value[index, 1:3]
            value[index, 1:3] <- value[index, 1:3] +
                boundary_inset * direction / sqrt(sum(direction^2))
        }
        value[, 4:5] <- value[, projection, drop = FALSE]
    }

    # Remove numerical duplicates introduced when a subsurface corner lies exactly
    # on a host diagonal. Sub-centimetre slivers cannot survive EnergyPlus input
    # processing and are rejected instead of becoming degenerate windows.
    keep <- geom__collapse_short_edges(
        value[, 1:3, drop = FALSE],
        distance_tolerance
    )
    if (length(keep) == 0L) {
        return(NULL)
    }
    value <- value[keep, , drop = FALSE]

    out <- data.table::data.table(
        POINT_X = value[, 1L],
        POINT_Y = value[, 2L],
        POINT_Z = value[, 3L],
        POINT_NO = seq_len(nrow(value)) - 1L
    )
    if (
        !geom__polygon_frame(out, profile$normal_magnitude)$valid ||
            geom__polygon_area(out) <= profile$area
    ) {
        return(NULL)
    }
    out
}
