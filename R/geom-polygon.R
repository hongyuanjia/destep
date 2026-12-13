# Return the EnergyPlus geometry tolerances used by one conversion. Keeping the
# compatibility profile versioned prevents surface and subsurface algorithms
# from silently drifting to different numerical assumptions.
eplus_geom__profile <- function(version = EP_VERSIONS$geom_default) {
    version <- numeric_version(as.character(version))
    if (length(version) != 1L || is.na(version)) {
        stop("An EnergyPlus geometry profile needs exactly one valid version.")
    }
    reference_version <- numeric_version(EP_VERSIONS$geom_default)
    major_minor <- sprintf("%d.%d", version[[1L, 1L]], version[[1L, 2L]])
    validated <- major_minor %in% EP_VERSIONS$geom_validated
    if (!validated) {
        warn(
            sprintf(
                paste(
                    "EnergyPlus %s uses the geometry compatibility profile",
                    "validated against EnergyPlus %s."
                ),
                as.character(version),
                as.character(reference_version)
            ),
            class = "destep_unvalidated_geometry_version"
        )
    }
    list(
        version = version,
        reference_version = reference_version,
        validated = validated,
        coordinate_distance = 0.01,
        closure_vertex_distance = 0.01,
        source_closure_distance = 1e-3,
        mild_warp_distance = 0.002,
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
        if (is.double(value)) {
            return(value)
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

# Calculate unnormalised Newell vectors, magnitudes, and areas for all grouped
# 3-D polygons in a single vectorized C pass via collapse::fsum(). Accepts a
# pre-built collapse::GRP object or any grouping vector/list, and handles both
# contiguous and non-contiguous group layouts without per-group .SD copies.
geom__newell_by_group <- function(x, y, z, g) {
    n <- length(x)
    if (n == 0L) {
        return(list(
            nx = numeric(),
            ny = numeric(),
            nz = numeric(),
            magnitude = numeric(),
            area = numeric(),
            n_vertices = integer()
        ))
    }
    if (!collapse::is_GRP(g)) {
        g <- collapse::GRP(g, sort = FALSE, return.groups = FALSE)
    }
    x <- as.double(x)
    y <- as.double(y)
    z <- as.double(z)
    sizes <- g$group.sizes
    ends <- cumsum(sizes)
    starts <- ends - sizes + 1L

    if (isFALSE(is.unsorted(g$group.id))) {
        # Contiguous groups in group-id order: wrap each group's last vertex
        # back to its first vertex with zero coordinate copies.
        nxt <- seq_len(n) + 1L
        nxt[ends] <- starts
    } else {
        # Stable sort by group id preserves intra-group vertex order while
        # mapping each row directly to its cyclic successor in original order.
        ord <- collapse::radixorderv(g$group.id)
        p_next <- seq_len(n) + 1L
        p_next[ends] <- starts
        nxt <- integer(n)
        nxt[ord] <- ord[p_next]
    }

    sums <- collapse::fsum(
        list(
            nx = (y - y[nxt]) * (z + z[nxt]),
            ny = (z - z[nxt]) * (x + x[nxt]),
            nz = (x - x[nxt]) * (y + y[nxt])
        ),
        g = g,
        na.rm = FALSE,
        use.g.names = FALSE
    )
    nx <- sums$nx
    ny <- sums$ny
    nz <- sums$nz

    small <- which(sizes < 3L)
    if (length(small) > 0L) {
        nx[small] <- 0.0
        ny[small] <- 0.0
        nz[small] <- 0.0
    }
    magnitude <- sqrt(nx * nx + ny * ny + nz * nz)
    list(
        nx = nx,
        ny = ny,
        nz = nz,
        magnitude = magnitude,
        area = magnitude / 2.0,
        n_vertices = sizes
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
    planarity_error <- max(abs(
        as.vector(coordinate %*% normal) - sum(origin * normal)
    ))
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

# Return the standard coordinate columns copied between geometry and metadata.
geom__coordinate_columns <- function() {
    c("POINT_NO", "POINT_X", "POINT_Y", "POINT_Z")
}

# Compute the canonical vertex index permutation (counterclockwise in the
# polygon's stable 2-D projection, starting at the lexicographically smallest
# coordinate key). Shared by polygon canonicalization and interior fast paths.
geom__canonical_vertex_order <- function(coordinates, frame) {
    n <- nrow(coordinates)
    ord <- if (frame$signed_area < 0.0) {
        seq.int(n, 1L)
    } else {
        seq_len(n)
    }
    keys <- geom__coord_key(
        coordinates[ord, 1L],
        coordinates[ord, 2L],
        coordinates[ord, 3L]
    )
    first <- order(keys)[[1L]]
    ord[c(seq.int(first, n), seq_len(first - 1L))]
}

# Canonicalise polygon winding and start vertex in its stable two-dimensional
# projection. Opposite room-side copies then produce identical partitions.
geom__canonicalize_polygon <- function(value, normal_tolerance = 1e-12) {
    value <- data.table::copy(value)
    frame <- geom__polygon_frame(value, normal_tolerance)
    if (!frame$valid) {
        return(value)
    }

    order <- geom__canonical_vertex_order(frame$coordinates, frame)
    value <- value[order]
    data.table::set(value, NULL, "POINT_NO", seq_len(nrow(value)) - 1L)
    value
}

# Return whether a planar four-vertex polygon is a rectangle within the shared
# EnergyPlus angular and distance tolerances. Accepts an optional precomputed
# polygon frame to avoid repeated Newell and planarity calculations.
geom__polygon_is_rectangle <- function(
    value,
    angle_tolerance = 1e-6,
    distance_tolerance = 0.01,
    planarity_tolerance = 1e-6,
    frame = NULL
) {
    if (nrow(value) != 4L) {
        return(FALSE)
    }
    if (is.null(frame)) {
        frame <- geom__polygon_frame(value)
    }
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

# Convert DeST azimuth and tilt metadata into drawing-coordinate unit normals
# (returned as list(nx, ny, nz), matching geom__newell_by_group()).
geom__expected_surface_normal <- function(azimuth, tilt, south_direction) {
    if (
        length(azimuth) != length(tilt) ||
            length(azimuth) == 0L ||
            anyNA(azimuth) ||
            anyNA(tilt)
    ) {
        stop(
            "A DeST surface must have one azimuth and tilt to determine its orientation."
        )
    }

    direction <- (south_direction - 180.0 - azimuth) * pi / 180.0
    inclination <- tilt * pi / 180.0
    ex <- cos(direction) * sin(inclination)
    ey <- sin(direction) * sin(inclination)
    ez <- cos(inclination)

    # DeST uses sentinel azimuths for downward and upward horizontal faces.
    is_floor <- azimuth == DEST_AZIMUTH_SENTINEL$floor_down
    if (any(is_floor)) {
        ex[is_floor] <- 0.0
        ey[is_floor] <- 0.0
        ez[is_floor] <- -1.0
    }
    is_roof <- azimuth == DEST_AZIMUTH_SENTINEL$roof_up
    if (any(is_roof)) {
        ex[is_roof] <- 0.0
        ey[is_roof] <- 0.0
        ez[is_roof] <- 1.0
    }

    list(nx = ex, ny = ey, nz = ez)
}

# Vectorized orientation and UpperLeftCorner rotation across all grouped
# polygons in one pass. Replaces per-group .SD copies and repeated polygon
# frame construction while preserving exact winding, start vertex, and errors.
geom__orient_polygons_by_group <- function(
    surface,
    group_col,
    south_direction,
    profile = eplus_geom__profile(),
    return_geometry = FALSE
) {
    n <- nrow(surface)
    if (n == 0L) {
        out <- data.table::copy(surface)
        if (group_col %in% names(out)) {
            data.table::setcolorder(
                out,
                c(group_col, setdiff(names(out), group_col))
            )
        }
        if (isTRUE(return_geometry)) {
            return(list(
                table = out,
                geometry = list(
                    ids = if (group_col %in% names(out)) {
                        out[[group_col]][0L]
                    } else {
                        character()
                    },
                    ux = numeric(),
                    uy = numeric(),
                    uz = numeric(),
                    magnitude = numeric(),
                    area = numeric(),
                    n_vertices = integer()
                )
            ))
        }
        return(out)
    }

    g <- collapse::GRP(surface[[group_col]], sort = FALSE)
    n_grp <- g$N.groups
    starts <- g$group.starts
    sizes <- g$group.sizes

    az <- surface$AZIMUTH[starts]
    ti <- surface$TILT[starts]
    expected <- geom__expected_surface_normal(az, ti, south_direction)

    newell <- geom__newell_by_group(
        surface$POINT_X,
        surface$POINT_Y,
        surface$POINT_Z,
        g
    )
    valid <- sizes >= 3L &
        is.finite(newell$magnitude) &
        newell$magnitude > profile$normal_magnitude
    if (!all(valid)) {
        bad <- which(!valid)[[1L]]
        name <- if ("NAME" %in% names(surface)) {
            surface$NAME[[starts[[bad]]]]
        } else {
            "<unknown>"
        }
        stop(sprintf("DeST surface '%s' has a degenerate polygon.", name))
    }

    ux <- newell$nx / newell$magnitude
    uy <- newell$ny / newell$magnitude
    uz <- newell$nz / newell$magnitude
    alignment <- ux * expected$nx + uy * expected$ny + uz * expected$nz
    bad_align <- which(abs(alignment) <= profile$plane_distance)
    if (length(bad_align) > 0L) {
        stop(sprintf(
            "DeST surface '%s' polygon is inconsistent with its azimuth and tilt.",
            surface$NAME[[starts[[bad_align[[1L]]]]]]
        ))
    }

    # Reversing a polygon's winding negates its unit normal directly, avoiding
    # a second Newell pass for UpperLeftCorner rotation.
    rev_grp <- alignment < 0.0
    if (any(rev_grp)) {
        ux[rev_grp] <- -ux[rev_grp]
        uy[rev_grp] <- -uy[rev_grp]
        uz[rev_grp] <- -uz[rev_grp]
    }

    coord_tol <- profile$plane_distance
    is_non_horiz <- abs(uz) < 1.0 - coord_tol
    up_ref_y <- data.table::fifelse(is_non_horiz, 0.0, sign(uz))
    up_ref_z <- data.table::fifelse(is_non_horiz, 1.0, 0.0)
    dot_up_n <- up_ref_y * uy + up_ref_z * uz
    up_x <- -dot_up_n * ux
    up_y <- up_ref_y - dot_up_n * uy
    up_z <- up_ref_z - dot_up_n * uz
    up_len <- sqrt(up_x * up_x + up_y * up_y + up_z * up_z)
    up_x <- up_x / up_len
    up_y <- up_y / up_len
    up_z <- up_z / up_len

    # A viewer faces inward along -normal; inward cross up is screen-right.
    right_x <- -uy * up_z + uz * up_y
    right_y <- -uz * up_x + ux * up_z
    right_z <- -ux * up_y + uy * up_x

    # Build contiguous row ordering with reversed polygons already flipped.
    base_ord <- if (isFALSE(is.unsorted(g$group.id))) {
        seq_len(n)
    } else {
        collapse::radixorderv(g$group.id)
    }
    grp_ends <- cumsum(sizes)
    grp_starts <- grp_ends - sizes + 1L
    gid_contig <- rep.int(seq_len(n_grp), sizes)
    pos_in_grp <- sequence(sizes)
    if (any(rev_grp)) {
        is_rev_row <- rev_grp[gid_contig]
        flipped_pos <- data.table::fifelse(
            is_rev_row,
            sizes[gid_contig] - pos_in_grp + 1L,
            pos_in_grp
        )
        row_ord <- base_ord[grp_starts[gid_contig] + flipped_pos - 1L]
    } else {
        row_ord <- base_ord
    }

    px <- as.double(surface$POINT_X)[row_ord]
    py <- as.double(surface$POINT_Y)[row_ord]
    pz <- as.double(surface$POINT_Z)[row_ord]
    up_score <- px *
        up_x[gid_contig] +
        py * up_y[gid_contig] +
        pz * up_z[gid_contig]
    right_score <- px *
        right_x[gid_contig] +
        py * right_y[gid_contig] +
        pz * right_z[gid_contig]

    g_contig <- collapse::qG(gid_contig, sort = FALSE, na.exclude = FALSE)
    max_up <- collapse::fmax(
        up_score,
        g = g_contig,
        TRA = "fill",
        na.rm = FALSE
    )
    is_top <- (max_up - up_score) <= coord_tol
    masked_right <- data.table::fifelse(is_top, right_score, Inf)
    min_right <- collapse::fmin(
        masked_right,
        g = g_contig,
        TRA = "fill",
        na.rm = FALSE
    )
    is_first_cand <- is_top & (masked_right == min_right)
    first_pos <- collapse::fmin(
        data.table::fifelse(is_first_cand, pos_in_grp, sizes[gid_contig] + 1L),
        g = g_contig,
        na.rm = FALSE,
        use.g.names = FALSE
    )

    rot_pos <- ((pos_in_grp - 1L + first_pos[gid_contig] - 1L) %%
        sizes[gid_contig]) +
        1L
    final_ord <- row_ord[grp_starts[gid_contig] + rot_pos - 1L]

    out <- collapse::ss(surface, final_ord)
    data.table::set(out, NULL, "POINT_NO", pos_in_grp - 1L)
    data.table::setcolorder(out, c(group_col, setdiff(names(out), group_col)))
    if (isTRUE(return_geometry)) {
        return(list(
            table = out,
            geometry = list(
                ids = g$groups[[1L]],
                ux = ux,
                uy = uy,
                uz = uz,
                magnitude = newell$magnitude,
                area = newell$area,
                n_vertices = sizes
            )
        ))
    }
    out
}

# Prepare reusable convex-host geometry once per host part so subsurface
# clipping and interior-rectangle fast paths share the exact same frame,
# winding, and edge equations without exposing internal frame fields to callers.
geom__prepare_convex_host <- function(
    host,
    profile = eplus_geom__profile(),
    host_frame = NULL
) {
    frame <- if (is.null(host_frame)) {
        geom__polygon_frame(host, profile$normal_magnitude)
    } else {
        host_frame
    }
    valid_convex <- frame$valid &&
        frame$planarity_error <= profile$planarity_distance &&
        geom__polygon_is_convex(host, profile$angle, frame = frame)
    if (!valid_convex) {
        return(list(frame = frame, valid_convex = FALSE))
    }

    host_xy <- frame$xy
    if (frame$signed_area < 0.0) {
        host_xy <- host_xy[nrow(host_xy):1L, , drop = FALSE]
    }
    hx <- host_xy[, 1L]
    hy <- host_xy[, 2L]
    h_next <- c(seq.int(2L, length(hx)), 1L)
    hdx <- hx[h_next] - hx
    hdy <- hy[h_next] - hy
    hlen <- sqrt(hdx * hdx + hdy * hdy)
    list(
        frame = frame,
        valid_convex = TRUE,
        normal = frame$normal,
        projection = frame$projection,
        origin_dot_normal = sum(frame$coordinates[1L, ] * frame$normal),
        host_centroid = colMeans(frame$coordinates),
        host_xy = host_xy,
        hx = hx,
        hy = hy,
        hdx = hdx,
        hdy = hdy,
        hlen = hlen
    )
}

# Fast-path predicate for a strictly interior, coplanar 4-vertex rectangular
# subsurface on a prepared convex host. Returns the 1:4 vertex index permutation
# when Sutherland-Hodgman clipping, boundary insetting, and short-edge collapse
# are provable no-ops; returns NULL to fall through to general clipping.
# Accepts optional precomputed `unit_normal` and `area` to skip redundant
# Newell calculations, and `canonical = FALSE` (with optional `target_normal`)
# to orient directly without discarded sprintf canonicalization sorts.
geom__interior_rectangle_order <- function(
    subsurface,
    prepared_host,
    profile = eplus_geom__profile(),
    unit_normal = NULL,
    area = NULL,
    canonical = TRUE,
    target_normal = NULL
) {
    if (!isTRUE(prepared_host$valid_convex)) {
        return(NULL)
    }
    xyz <- geom__coordinates(subsurface)
    if (nrow(xyz) != 4L) {
        return(NULL)
    }

    plane_error <- abs(
        as.vector(xyz %*% prepared_host$normal) -
            prepared_host$origin_dot_normal
    )
    if (any(plane_error > profile$planarity_distance)) {
        stop(
            "A DeST subsurface polygon is not coplanar with its converted host."
        )
    }

    tolerance <- profile$intersection
    win_xy <- xyz[, prepared_host$projection, drop = FALSE]
    wx <- win_xy[, 1L]
    wy <- win_xy[, 2L]
    for (e_idx in seq_along(prepared_host$hx)) {
        cross <- prepared_host$hdx[[e_idx]] *
            (wy - prepared_host$hy[[e_idx]]) -
            prepared_host$hdy[[e_idx]] * (wx - prepared_host$hx[[e_idx]])
        if (
            any(cross <= tolerance) ||
                any(cross <= tolerance * prepared_host$hlen[[e_idx]])
        ) {
            return(NULL)
        }
    }

    distance_tolerance <- profile$coordinate_distance
    nxt4 <- c(2L, 3L, 4L, 1L)
    d3_x <- xyz[nxt4, 1L] - xyz[, 1L]
    d3_y <- xyz[nxt4, 2L] - xyz[, 2L]
    d3_z <- xyz[nxt4, 3L] - xyz[, 3L]
    if (
        any(sqrt(d3_x * d3_x + d3_y * d3_y + d3_z * d3_z) < distance_tolerance)
    ) {
        return(NULL)
    }

    if (!is.null(unit_normal) && !is.null(area)) {
        if (!is.finite(area) || area <= profile$area) {
            return(NULL)
        }
        own_plane_err <- max(abs(
            as.vector(xyz %*% unit_normal) - sum(xyz[1L, ] * unit_normal)
        ))
        if (
            !is.finite(own_plane_err) ||
                own_plane_err > profile$planarity_distance
        ) {
            return(NULL)
        }
        proj <- setdiff(1:3, which.max(abs(unit_normal)))
        xy <- if (identical(proj, prepared_host$projection)) {
            win_xy
        } else {
            xyz[, proj, drop = FALSE]
        }
        nnxt4 <- c(3L, 4L, 1L, 2L)
        e1x <- xy[nxt4, 1L] - xy[, 1L]
        e1y <- xy[nxt4, 2L] - xy[, 2L]
        e2x <- xy[nnxt4, 1L] - xy[nxt4, 1L]
        e2y <- xy[nnxt4, 2L] - xy[nxt4, 2L]
        len1 <- sqrt(e1x * e1x + e1y * e1y)
        len2 <- sqrt(e2x * e2x + e2y * e2y)
        if (
            any(len1 < distance_tolerance) ||
                any(len2 < distance_tolerance) ||
                any(
                    abs(e1x * e2x + e1y * e2y) >
                        sin(profile$angle) * len1 * len2
                )
        ) {
            return(NULL)
        }
        if (!isTRUE(canonical)) {
            if (
                !is.null(target_normal) &&
                    sum(unit_normal * target_normal) < 0.0
            ) {
                return(4:1)
            }
            return(1:4)
        }
        return(geom__canonical_vertex_order(
            xyz,
            list(signed_area = geom__signed_area_2d(xy))
        ))
    }

    src_frame <- geom__polygon_frame(xyz, profile$normal_magnitude)
    if (
        !src_frame$valid ||
            src_frame$area <= profile$area ||
            !geom__polygon_is_rectangle(
                xyz,
                angle_tolerance = profile$angle,
                distance_tolerance = distance_tolerance,
                planarity_tolerance = profile$planarity_distance,
                frame = src_frame
            )
    ) {
        return(NULL)
    }

    if (!isTRUE(canonical)) {
        if (
            !is.null(target_normal) &&
                sum(src_frame$normal * target_normal) < 0.0
        ) {
            return(4:1)
        }
        return(1:4)
    }
    geom__canonical_vertex_order(xyz, src_frame)
}

# Clip one planar subsurface polygon against one convex host part. Intersections are
# interpolated in 3-D so the result stays on the original DeST middle plane even
# when the stable clipping projection omits a non-constant coordinate.
geom__clip_polygon <- function(
    subsurface,
    host,
    profile = eplus_geom__profile(),
    host_frame = NULL,
    prepared_host = NULL
) {
    tolerance <- profile$intersection
    distance_tolerance <- profile$coordinate_distance
    boundary_inset <- profile$boundary_inset_distance
    if (is.null(prepared_host)) {
        prepared_host <- geom__prepare_convex_host(
            host,
            profile = profile,
            host_frame = host_frame
        )
    }
    frame <- prepared_host$frame
    if (!isTRUE(prepared_host$valid_convex)) {
        if (!frame$valid) {
            geom__unit_normal(host, profile$normal_magnitude)
        }
        stop(
            "A converted EnergyPlus subsurface host must be planar and convex."
        )
    }
    normal <- prepared_host$normal
    projection <- prepared_host$projection
    host_xy <- prepared_host$host_xy
    origin_dot_normal <- prepared_host$origin_dot_normal
    host_centroid <- prepared_host$host_centroid
    hx <- prepared_host$hx
    hy <- prepared_host$hy
    hdx <- prepared_host$hdx
    hdy <- prepared_host$hdy
    hlen <- prepared_host$hlen
    host_next <- c(seq.int(2L, nrow(host_xy)), 1L)

    xyz <- geom__coordinates(subsurface)
    plane_error <- abs(
        as.vector(xyz %*% normal) - origin_dot_normal
    )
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
    vx <- value[, 4L]
    vy <- value[, 5L]
    boundary <- logical(nrow(value))
    for (edge_index in seq_len(nrow(host_xy))) {
        dist <- abs(
            hdx[[edge_index]] *
                (vy - hy[[edge_index]]) -
                hdy[[edge_index]] * (vx - hx[[edge_index]])
        ) /
            hlen[[edge_index]]
        boundary <- boundary | (dist <= tolerance)
    }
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
    out_frame <- geom__polygon_frame(out, profile$normal_magnitude)
    if (!out_frame$valid || out_frame$area <= profile$area) {
        return(NULL)
    }
    out
}

# Return the shortest 3-D edge length of one closed polygon coordinate matrix.
# Distinguishes collinear-only vertex removal from sub-cm notch simplification.
geom__polygon_min_edge <- function(coords) {
    coords <- geom__coordinates(coords)
    n <- nrow(coords)
    if (n < 2L) {
        return(0.0)
    }
    following <- seq_len(n) %% n + 1L
    edges <- coords[following, , drop = FALSE] - coords
    min(sqrt(rowSums(edges^2)))
}

# Compute the perpendicular caliper width of one planar polygon relative to its
# longest projected edge. Used to confirm a degenerate sliver is genuinely
# narrower than EnergyPlus's coordinate cleanup distance.
geom__polygon_caliper_width <- function(coords, frame = NULL) {
    if (is.null(frame)) {
        frame <- geom__polygon_frame(coords)
    }
    if (!frame$valid || nrow(frame$xy) < 3L) {
        return(0.0)
    }
    xy <- frame$xy
    n <- nrow(xy)
    following <- seq_len(n) %% n + 1L
    edges <- xy[following, , drop = FALSE] - xy
    lengths <- sqrt(rowSums(edges^2))
    longest <- which.max(lengths)
    if (lengths[[longest]] <= 0.0) {
        return(0.0)
    }
    dir_vec <- edges[longest, ] / lengths[[longest]]
    perp_vec <- c(-dir_vec[[2L]], dir_vec[[1L]])
    proj <- as.vector(xy %*% perp_vec)
    max(proj) - min(proj)
}

# Construct the typed per-zone 3-D convexity diagnostic table used by
# geom__zone_convexity() and audit__empty_solar().
geom__zone_convexity_table <- function(
    zone = character(),
    convex = logical(),
    reason = character(),
    max_outside_dist_m = numeric()
) {
    data.table::data.table(
        ZONE = as.character(zone),
        CONVEX = as.logical(convex),
        REASON = as.character(reason),
        MAX_OUTSIDE_DIST_M = as.numeric(max_outside_dist_m)
    )
}

# Compute the CCW 2-D convex hull vertex indices of (px, py) using Andrew's
# monotone chain with preallocated index stacks (no grDevices dependency).
geom__convex_hull_2d <- function(px, py, tol = 1e-12) {
    n <- length(px)
    if (n < 3L) {
        return(seq_len(n))
    }
    # Maintain one monotonic hull chain (lower or upper) by popping non-left
    # turns so collinear and reflex vertices never enter the hull.
    build_chain <- function(indices) {
        stack <- integer(n)
        m <- 0L
        for (idx in indices) {
            while (m >= 2L) {
                a <- stack[[m - 1L]]
                b <- stack[[m]]
                cross <- (px[[b]] - px[[a]]) *
                    (py[[idx]] - py[[a]]) -
                    (py[[b]] - py[[a]]) * (px[[idx]] - px[[a]])
                if (cross > tol) {
                    break
                }
                m <- m - 1L
            }
            m <- m + 1L
            stack[[m]] <- idx
        }
        stack[seq_len(max(0L, m - 1L))]
    }
    ord <- collapse::radixorderv(list(px, py))
    c(build_chain(ord), build_chain(rev(ord)))
}

# Filter heat-transfer surfaces for a target set of zones and radix-sort once by
# (ROOM, OUTPUT_ID, POINT_NO) so closure and convexity checks share ordered rows.
geom__ordered_heat_transfer_surfaces <- function(surface_table, zones) {
    if (
        is.null(surface_table) ||
            nrow(surface_table) == 0L ||
            length(zones) == 0L
    ) {
        return(NULL)
    }
    ht_idx <- which(
        surface_table$ROOM %in%
            zones &
            surface_table$TYPE %in% EP_HEAT_TRANSFER_SURFACE_TYPES
    )
    if (length(ht_idx) == 0L) {
        return(NULL)
    }
    cols <- c(
        "OUTPUT_ID",
        "ROOM",
        "TYPE",
        "POINT_NO",
        "POINT_X",
        "POINT_Y",
        "POINT_Z"
    )
    if ("NAME" %in% names(surface_table)) {
        cols <- c(cols, "NAME")
    }
    ht <- collapse::ss(surface_table, ht_idx, cols)
    ord <- collapse::radixorderv(list(ht$ROOM, ht$OUTPUT_ID, ht$POINT_NO))
    collapse::ss(ht, ord)
}

# Detect whether any pair of non-adjacent edges in a 2-D closed ring intersects
# or touches, independently of the collinear jitter tolerance.
geom__polygon_2d_self_intersects <- function(px, py, tol = 1e-12) {
    nk <- length(px)
    if (nk < 4L) {
        return(FALSE)
    }
    nxt <- seq_len(nk) %% nk + 1L
    # Test whether point (cx, cy) lies within the axis-aligned bounding box of
    # collinear segment (ax, ay)-(bx, by) within floating-point tolerance `tol`.
    on_seg <- function(ax, ay, bx, by, cx, cy) {
        cx >= min(ax, bx) - tol &&
            cx <= max(ax, bx) + tol &&
            cy >= min(ay, by) - tol &&
            cy <= max(ay, by) + tol
    }
    # Pairwise non-adjacent edge check; face rings typically have 4-12 vertices
    # and early-exit on the first crossing or touch.
    for (a in seq_len(nk - 2L)) {
        a2 <- nxt[[a]]
        x1 <- px[[a]]
        y1 <- py[[a]]
        x2 <- px[[a2]]
        y2 <- py[[a2]]
        min_x1 <- min(x1, x2)
        max_x1 <- max(x1, x2)
        min_y1 <- min(y1, y2)
        max_y1 <- max(y1, y2)
        dx1 <- x2 - x1
        dy1 <- y2 - y1
        len1 <- sqrt(dx1 * dx1 + dy1 * dy1)

        b_end <- if (a == 1L) nk - 1L else nk
        if (a + 2L > b_end) {
            next
        }
        for (b in seq.int(a + 2L, b_end)) {
            b2 <- nxt[[b]]
            x3 <- px[[b]]
            y3 <- py[[b]]
            x4 <- px[[b2]]
            y4 <- py[[b2]]
            if (
                max_x1 < min(x3, x4) - tol ||
                    max(x3, x4) < min_x1 - tol ||
                    max_y1 < min(y3, y4) - tol ||
                    max(y3, y4) < min_y1 - tol
            ) {
                next
            }
            dx2 <- x4 - x3
            dy2 <- y4 - y3
            len2 <- sqrt(dx2 * dx2 + dy2 * dy2)
            eps <- tol * max(len1, 1.0) * max(len2, 1.0)

            d1 <- dx1 * (y3 - y1) - dy1 * (x3 - x1)
            d2 <- dx1 * (y4 - y1) - dy1 * (x4 - x1)
            d3 <- dx2 * (y1 - y3) - dy2 * (x1 - x3)
            d4 <- dx2 * (y2 - y3) - dy2 * (x2 - x3)

            if (
                ((d1 > eps && d2 < -eps) || (d1 < -eps && d2 > eps)) &&
                    ((d3 > eps && d4 < -eps) || (d3 < -eps && d4 > eps))
            ) {
                return(TRUE)
            }
            if (
                (abs(d1) <= eps && on_seg(x1, y1, x2, y2, x3, y3)) ||
                    (abs(d2) <= eps && on_seg(x1, y1, x2, y2, x4, y4)) ||
                    (abs(d3) <= eps && on_seg(x3, y3, x4, y4, x1, y1)) ||
                    (abs(d4) <= eps && on_seg(x3, y3, x4, y4, x2, y2))
            ) {
                return(TRUE)
            }
        }
    }
    FALSE
}

# Test whether one ordered 3-D planar polygon is convex relative to its outward
# normal via exact per-spanning-edge 2-D convex-hull boundary depth in meters.
# Each non-hull vertex is measured strictly against its own spanning hull edge
# (and checked for monotonic progression along that edge), rejecting deep U-/V-
# notches, self-intersecting notches, gradual concave arcs, and exact 180-degree
# foldback slits while tolerating sub-cm collinear jitter and acute convex angles.
geom__polygon_is_convex_hull_depth <- function(
    coords,
    normal,
    tolerance = 0.01,
    edge_tolerance = 1e-12
) {
    coords <- geom__coordinates(coords)
    n <- nrow(coords)
    if (n < 3L) {
        return(FALSE)
    }
    if (length(normal) != 3L || any(!is.finite(normal))) {
        return(FALSE)
    }
    normal <- as.double(normal)
    n_norm <- sqrt(sum(normal * normal))
    if (!is.finite(n_norm) || n_norm <= edge_tolerance) {
        return(FALSE)
    }
    normal <- normal / n_norm

    # Build an orthonormal right-handed basis (u, v) spanning the face plane so
    # u x v aligns with the unit outward normal (positive 2-D area = convex CCW).
    ref <- if (abs(normal[[3L]]) < 0.9) c(0.0, 0.0, 1.0) else c(1.0, 0.0, 0.0)
    u <- c(
        ref[[2L]] * normal[[3L]] - ref[[3L]] * normal[[2L]],
        ref[[3L]] * normal[[1L]] - ref[[1L]] * normal[[3L]],
        ref[[1L]] * normal[[2L]] - ref[[2L]] * normal[[1L]]
    )
    u_norm <- sqrt(sum(u * u))
    if (!is.finite(u_norm) || u_norm <= edge_tolerance) {
        return(FALSE)
    }
    u <- u / u_norm
    v <- c(
        normal[[2L]] * u[[3L]] - normal[[3L]] * u[[2L]],
        normal[[3L]] * u[[1L]] - normal[[1L]] * u[[3L]],
        normal[[1L]] * u[[2L]] - normal[[2L]] * u[[1L]]
    )

    centered <- sweep(coords, 2L, coords[1L, ], "-")
    px <- as.vector(centered %*% u)
    py <- as.vector(centered %*% v)

    nxt <- seq_len(n) %% n + 1L
    dx <- px[nxt] - px
    dy <- py[nxt] - py
    edge_len <- sqrt(dx * dx + dy * dy)
    keep <- which(edge_len > edge_tolerance)
    nk <- length(keep)
    if (nk < 3L) {
        return(FALSE)
    }

    px <- px[keep]
    py <- py[keep]
    nxt_k <- seq_len(nk) %% nk + 1L
    ex <- px[nxt_k] - px
    ey <- py[nxt_k] - py
    elen <- sqrt(ex * ex + ey * ey)
    if (any(!is.finite(elen)) || any(elen <= edge_tolerance)) {
        return(FALSE)
    }

    # Require positive CCW signed area relative to outward normal. Any
    # positive-area 3-vertex polygon in 2-D is strictly convex regardless of how
    # acute its interior angles are.
    signed_area2 <- sum(px * py[nxt_k] - px[nxt_k] * py)
    if (!is.finite(signed_area2) || signed_area2 <= 0.0) {
        return(FALSE)
    }
    if (nk == 3L) {
        return(TRUE)
    }

    # Reject exact 180-degree foldback slits (unit-tangent dot < -0.9999,
    # within 0.81 deg of antiparallel, and non-positive CCW cross <= edge_tolerance)
    # while preserving any strictly convex acute corner (cross > edge_tolerance),
    # and reject any non-adjacent edge self-intersection or touch at any scale.
    tx <- ex / elen
    ty <- ey / elen
    dot_consec <- tx * tx[nxt_k] + ty * ty[nxt_k]
    cross_consec <- tx * ty[nxt_k] - ty * tx[nxt_k]
    if (
        any(!is.finite(dot_consec)) ||
            any(!is.finite(cross_consec)) ||
            any(dot_consec < -0.9999 & cross_consec <= edge_tolerance) ||
            geom__polygon_2d_self_intersects(px, py, tol = edge_tolerance)
    ) {
        return(FALSE)
    }

    # Compute the CCW 2-D convex hull and verify strictly increasing cyclic order.
    hull <- geom__convex_hull_2d(px, py)
    nh <- length(hull)
    if (nh < 3L) {
        return(FALSE)
    }
    min_pos <- which.min(hull)
    hull_rot <- if (min_pos == 1L) {
        hull
    } else {
        c(hull[seq.int(min_pos, nh)], hull[seq_len(min_pos - 1L)])
    }
    if (any(diff(hull_rot) <= 0L)) {
        return(FALSE)
    }
    if (nh == nk) {
        return(TRUE)
    }

    # Check every non-hull vertex strictly against its own spanning hull edge
    # (hull_rot[j] -> hull_rot[j + 1]) plus monotonic progression along that edge.
    for (j in seq_len(nh)) {
        i0 <- hull_rot[[j]]
        i1 <- hull_rot[[(j %% nh) + 1L]]
        mid <- if (j < nh) {
            if (i1 - i0 > 1L) seq.int(i0 + 1L, i1 - 1L) else integer()
        } else {
            c(
                if (i0 < nk) seq.int(i0 + 1L, nk),
                if (i1 > 1L) seq_len(i1 - 1L)
            )
        }
        if (length(mid) == 0L) {
            next
        }
        ax <- px[[i0]]
        ay <- py[[i0]]
        span_dx <- px[[i1]] - ax
        span_dy <- py[[i1]] - ay
        span_len <- sqrt(span_dx * span_dx + span_dy * span_dy)
        if (!is.finite(span_len) || span_len <= edge_tolerance) {
            return(FALSE)
        }
        span_tx <- span_dx / span_len
        span_ty <- span_dy / span_len

        vx <- px[mid] - ax
        vy <- py[mid] - ay
        proj <- vx * span_tx + vy * span_ty
        if (
            any(!is.finite(proj)) ||
                any(proj < -edge_tolerance) ||
                any(proj > span_len + edge_tolerance) ||
                any(diff(c(0.0, proj, span_len)) < -edge_tolerance)
        ) {
            return(FALSE)
        }
        clamped <- pmin(pmax(proj, 0.0), span_len)
        dist <- sqrt(
            (vx - clamped * span_tx)^2 + (vy - clamped * span_ty)^2
        )
        # Allow edge_tolerance ULP slack so exact boundary jitter (e.g. 0.01 m)
        # stays translation-invariant under IEEE-754 coordinate offsets.
        if (any(!is.finite(dist)) || any(dist > tolerance + edge_tolerance)) {
            return(FALSE)
        }
    }
    TRUE
}

# Diagnose 3-D polyhedron convexity and shell closure for a target set of zones
# using EnergyPlus's SolarShading.cc CHKBKS criterion (post-simplification fan
# cross-product for >= 9.4 and unscaled 3-vertex cross product for < 9.4, with
# DOTP <= 0.0009 across shell and opening vertices), unit-normal half-space
# distance (<= 0.01 m), internal edge-pairing shell closure, and per-face 2-D
# convexity in each face's tangent plane.
geom__zone_convexity <- function(
    surface_table,
    zones,
    opening_table = NULL,
    profile = eplus_geom__profile()
) {
    zones <- collapse::funique(as.character(zones))
    zones <- zones[!is.na(zones) & nzchar(zones)]
    n_zones <- length(zones)
    if (n_zones == 0L) {
        return(geom__zone_convexity_table())
    }

    convex_tol <- profile$coordinate_distance
    area_tol <- profile$area
    # EnergyPlus SolarShading.cc CHKBKS raises a Severe error whenever
    # dot(CVec, Vertex_back - Vertex_ref) > 0.0009.
    chkbks_tol <- 0.0009
    use_legacy_chkbks <- profile$version < numeric_version("9.4")
    # Positive-volume cutoff (1 cm^3) rejects collapsed/inverted shells without
    # flagging tiny valid closets.
    vol_tol <- 1e-6
    # Normal-Gram minimum eigenvalue cutoff (6 orders above ~1e-16 machine zero)
    # rejects coplanar or 2-D-rank open shells while accepting skewed closed
    # rank-3 parallelogram prisms.
    rank_eig_tol <- 1e-10
    # Relative net-flux roundoff cutoff (1e-9 of total area) catches sub-cm open
    # gaps on large halls while absorbing IEEE-754 cancellation noise.
    rel_flux_tol <- 1e-9

    out_convex <- logical(n_zones)
    out_reason <- rep.int("too_few_surfaces", n_zones)
    out_max_dist <- rep.int(NA_real_, n_zones)

    ht <- geom__ordered_heat_transfer_surfaces(surface_table, zones = zones)
    if (is.null(ht)) {
        return(geom__zone_convexity_table(
            zones,
            out_convex,
            out_reason,
            out_max_dist
        ))
    }

    # Always enforce EnergyPlus 1 cm edge-pairing shell closure on the ordered
    # heat-transfer shell; no override can bypass closure verification.
    unclosed_set <- unique(as.character(surface__energyplus_unclosed_rooms(
        ht,
        profile = profile
    )))
    is_unclosed <- zones %in% unclosed_set

    # Map optional back-surface opening vertices (Window, GlassDoor, Door) to
    # their owning zone using the already-filtered `ht` table so EnergyPlus
    # CHKBKS checks on opening vertices run without rescanning `surface_table`.
    open_by_zone <- NULL
    open_match <- rep.int(NA_integer_, n_zones)
    if (
        !is.null(opening_table) &&
            nrow(opening_table) > 0L &&
            all(
                c("SURFACE_NAME", "POINT_X", "POINT_Y", "POINT_Z") %in%
                    names(opening_table)
            ) &&
            "NAME" %in% names(ht)
    ) {
        g_h <- collapse::GRP(ht$OUTPUT_ID, sort = FALSE)
        hosts_u <- collapse::ss(ht, g_h$group.starts, c("NAME", "ROOM"))
        o_idx <- collapse::fmatch(opening_table$SURFACE_NAME, hosts_u$NAME)
        o_ok <- collapse::whichNA(o_idx, invert = TRUE)
        if (length(o_ok) > 0L) {
            o_room <- as.character(hosts_u$ROOM[o_idx[o_ok]])
            o_dt <- data.table::data.table(
                ROOM = o_room,
                POINT_X = as.double(opening_table$POINT_X[o_ok]),
                POINT_Y = as.double(opening_table$POINT_Y[o_ok]),
                POINT_Z = as.double(opening_table$POINT_Z[o_ok])
            )
            g_open <- collapse::GRP(o_dt$ROOM, sort = FALSE)
            open_by_zone <- list(
                dt = o_dt,
                rows = collapse::gsplit(seq_len(nrow(o_dt)), g_open)
            )
            open_match <- collapse::fmatch(zones, g_open$groups[[1L]])
        }
    }

    g_zone <- collapse::GRP(ht$ROOM, sort = FALSE)
    zone_rows <- collapse::gsplit(seq_len(nrow(ht)), g_zone)
    zone_match <- collapse::fmatch(zones, g_zone$groups[[1L]])

    # Per-zone loop cannot be vectorized across zones because each zone has
    # variable face/vertex counts, a 3x3 eigen() rank check, and early exits.
    for (i in seq_len(n_zones)) {
        if (is_unclosed[[i]]) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "unclosed"
            next
        }
        slot <- zone_match[[i]]
        if (is.na(slot)) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "too_few_surfaces"
            next
        }

        ridx <- zone_rows[[slot]]
        zx <- as.double(ht$POINT_X[ridx])
        zy <- as.double(ht$POINT_Y[ridx])
        zz <- as.double(ht$POINT_Z[ridx])
        zoid <- ht$OUTPUT_ID[ridx]

        g_face <- collapse::GRP(zoid, sort = FALSE)
        n_faces <- g_face$N.groups
        if (n_faces < 4L) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "too_few_surfaces"
            next
        }

        newell <- geom__newell_by_group(zx, zy, zz, g_face)
        if (
            any(!is.finite(newell$area)) ||
                any(newell$area <= area_tol) ||
                any(newell$magnitude <= profile$normal_magnitude)
        ) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "degenerate_surface"
            next
        }

        nx <- newell$nx / newell$magnitude
        ny <- newell$ny / newell$magnitude
        nz <- newell$nz / newell$magnitude
        normals <- cbind(nx, ny, nz)

        # A closed 3-D polyhedron satisfies sum(N_s) = 0 and its outward normals
        # have full rotation-invariant 3-D rank (positive spanning of R^3), which
        # rejects both single-face holes and rotated prisms missing opposite walls.
        total_area <- sum(newell$area)
        net_flux <- sqrt(
            sum(newell$nx)^2 + sum(newell$ny)^2 + sum(newell$nz)^2
        ) /
            2.0
        min_eig <- min(
            eigen(
                crossprod(normals),
                symmetric = TRUE,
                only.values = TRUE
            )$values
        )
        if (
            !is.finite(min_eig) ||
                min_eig <= rank_eig_tol ||
                net_flux > max(area_tol, rel_flux_tol * total_area)
        ) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "unclosed"
            next
        }

        # Shift coordinates to the zone centroid before computing signed volume
        # so large site-offset coordinates do not lose precision.
        cx <- mean(zx)
        cy <- mean(zy)
        cz <- mean(zz)
        fmeans <- collapse::fmean(
            list(x = zx, y = zy, z = zz),
            g = g_face,
            na.rm = FALSE,
            use.g.names = FALSE
        )
        fx <- fmeans$x
        fy <- fmeans$y
        fz <- fmeans$z

        signed_vol <- sum(
            (fx - cx) *
                newell$nx +
                (fy - cy) * newell$ny +
                (fz - cz) * newell$nz
        ) /
            6.0
        if (!is.finite(signed_vol) || signed_vol <= vol_tol) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "non_positive_volume"
            next
        }

        # Combine unique shell vertices with any zone opening vertices before
        # evaluating unit-normal half-space distance and EnergyPlus CHKBKS.
        all_vx <- zx
        all_vy <- zy
        all_vz <- zz
        oslot <- open_match[[i]]
        if (!is.na(oslot)) {
            orows <- open_by_zone$rows[[oslot]]
            all_vx <- c(all_vx, open_by_zone$dt$POINT_X[orows])
            all_vy <- c(all_vy, open_by_zone$dt$POINT_Y[orows])
            all_vz <- c(all_vz, open_by_zone$dt$POINT_Z[orows])
        }
        vkeys <- geom__coord_key(all_vx, all_vy, all_vz)
        uniq_idx <- which(!collapse::fduplicated(vkeys))
        verts <- cbind(all_vx[uniq_idx], all_vy[uniq_idx], all_vz[uniq_idx])
        plane_d <- nx * fx + ny * fy + nz * fz
        dist_mat <- normals %*% t(verts) - plane_d
        max_dist <- max(dist_mat)
        out_max_dist[[i]] <- max_dist

        # Compute EnergyPlus CHKBKS CVec on post-simplification vertices using
        # vectorized grouped fsum(). EnergyPlus SurfaceGeometry.cc removes
        # collinear vertices where consecutive edges align in the same direction
        # (dot > 0) within ~1e-6 rad before CHKBKS; acute corners (dot <= 0) are
        # never dropped. Any face that would fall below 3 vertices retains its
        # raw vertices so every face remains valid for both modern and < 9.4
        # CHKBKS checks.
        face_starts <- g_face$group.starts
        face_sizes <- g_face$group.sizes
        n_zrows <- length(zx)
        face_id <- rep.int(seq_len(n_faces), face_sizes)
        f_start <- rep.int(face_starts, face_sizes)
        f_size <- rep.int(face_sizes, face_sizes)
        pos <- seq_len(n_zrows) - f_start
        idx_prev <- f_start + ((pos - 1L) %% f_size)
        idx_next <- f_start + ((pos + 1L) %% f_size)
        e1x <- zx - zx[idx_prev]
        e1y <- zy - zy[idx_prev]
        e1z <- zz - zz[idx_prev]
        e2x <- zx[idx_next] - zx
        e2y <- zy[idx_next] - zy
        e2z <- zz[idx_next] - zz
        l1 <- sqrt(e1x * e1x + e1y * e1y + e1z * e1z)
        l2 <- sqrt(e2x * e2x + e2y * e2y + e2z * e2z)
        edot <- e1x * e2x + e1y * e2y + e1z * e2z
        cmag <- sqrt(
            (e1y * e2z - e1z * e2y)^2 +
                (e1z * e2x - e1x * e2z)^2 +
                (e1x * e2y - e1y * e2x)^2
        )
        keep_v <- l1 > profile$zero_distance &
            l2 > profile$zero_distance &
            (edot <= 0.0 | cmag > 1e-6 * l1 * l2)
        nv_kept <- as.integer(collapse::fsum(
            as.integer(keep_v),
            g = g_face,
            na.rm = FALSE,
            use.g.names = FALSE
        ))
        if (any(nv_kept < 3L)) {
            keep_v[face_id %in% which(nv_kept < 3L)] <- TRUE
        }

        keep_idx <- which(keep_v)
        sx <- zx[keep_idx]
        sy <- zy[keep_idx]
        sz <- zz[keep_idx]
        s_fid <- face_id[keep_idx]
        g_simp <- collapse::GRP(s_fid, sort = FALSE)
        s_starts <- g_simp$group.starts
        s_sizes <- g_simp$group.sizes
        s_start_rep <- rep.int(s_starts, s_sizes)
        s_size_rep <- rep.int(s_sizes, s_sizes)
        s_pos <- seq_along(sx) - s_start_rep

        tri_idx <- which(s_pos >= 1L & s_pos < (s_size_rep - 1L))
        v1_idx <- s_start_rep[tri_idx]
        ax <- sx[tri_idx] - sx[v1_idx]
        ay <- sy[tri_idx] - sy[v1_idx]
        az <- sz[tri_idx] - sz[v1_idx]
        bx <- sx[tri_idx + 1L] - sx[v1_idx]
        by <- sy[tri_idx + 1L] - sy[v1_idx]
        bz <- sz[tri_idx + 1L] - sz[v1_idx]
        cvec_sum <- collapse::fsum(
            list(
                x = ay * bz - az * by,
                y = az * bx - ax * bz,
                z = ax * by - ay * bx
            ),
            g = s_fid[tri_idx],
            na.rm = FALSE,
            use.g.names = FALSE
        )
        cvec <- cbind(
            cvec_sum$x / s_sizes,
            cvec_sum$y / s_sizes,
            cvec_sum$z / s_sizes
        )
        v1_mat <- cbind(sx[s_starts], sy[s_starts], sz[s_starts])
        max_chkbks <- max(cvec %*% t(verts) - rowSums(cvec * v1_mat))

        # EnergyPlus < 9.4 CHKBKS uses the unscaled 3-vertex cross product
        # cross(V3 - V2, V1 - V2) on each simplified face's first 3 vertices;
        # taking the maximum with the >= 9.4 fan metric keeps legacy models safe
        # both on the requested engine and if transitioned forward.
        if (isTRUE(use_legacy_chkbks)) {
            i1 <- s_starts
            i2 <- s_starts + 1L
            i3 <- s_starts + 2L
            lax <- sx[i1] - sx[i2]
            lay <- sy[i1] - sy[i2]
            laz <- sz[i1] - sz[i2]
            lbx <- sx[i3] - sx[i2]
            lby <- sy[i3] - sy[i2]
            lbz <- sz[i3] - sz[i2]
            cvec_leg <- cbind(
                lby * laz - lbz * lay,
                lbz * lax - lbx * laz,
                lbx * lay - lby * lax
            )
            v2_mat <- cbind(sx[i2], sy[i2], sz[i2])
            max_chkbks <- max(
                max_chkbks,
                max(cvec_leg %*% t(verts) - rowSums(cvec_leg * v2_mat))
            )
        }

        if (
            !is.finite(max_dist) ||
                max_dist > convex_tol ||
                !is.finite(max_chkbks) ||
                max_chkbks > chkbks_tol
        ) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "non_convex_3d"
            next
        }

        # Guard against a coplanar non-convex individual face polygon. Per-face
        # loop cannot be vectorized because each polygon has variable vertex
        # counts and runs a 2-D convex-hull check with early break on failure.
        face_convex <- TRUE
        for (f in seq_len(n_faces)) {
            s0 <- face_starts[[f]]
            fidx <- seq.int(s0, s0 + face_sizes[[f]] - 1L)
            fcoords <- cbind(zx[fidx], zy[fidx], zz[fidx])
            if (
                !geom__polygon_is_convex_hull_depth(
                    fcoords,
                    normals[f, ],
                    tolerance = convex_tol
                )
            ) {
                face_convex <- FALSE
                break
            }
        }
        if (!face_convex) {
            out_convex[[i]] <- FALSE
            out_reason[[i]] <- "non_convex_face"
            next
        }

        out_convex[[i]] <- TRUE
        out_reason[[i]] <- "convex"
    }

    geom__zone_convexity_table(zones, out_convex, out_reason, out_max_dist)
}
