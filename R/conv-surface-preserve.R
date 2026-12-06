# Canonicalize only vertices with the same explicit middle-plane/index identity.
# A spatial tolerance is not permission to merge unrelated source points. Both
# room-side copies already read the same PLANE polygon, so inconsistent copies
# indicate invalid input rather than a nearest-neighbour repair opportunity.
surface__canonical_source_vertices <- function(
    surface,
    profile = eplus_geom__profile()
) {
    value <- data.table::copy(surface)
    if (!all(c("PLANE", "POINT_NO") %in% names(value))) {
        return(value)
    }
    columns <- c("PLANE", "POINT_NO", "POINT_X", "POINT_Y", "POINT_Z")
    canonical <- unique(
        value[, columns, with = FALSE],
        by = c("PLANE", "POINT_NO")
    )
    key <- paste(value$PLANE, value$POINT_NO, sep = "/")
    reference <- match(
        key,
        paste(canonical$PLANE, canonical$POINT_NO, sep = "/")
    )
    coordinates <- c("POINT_X", "POINT_Y", "POINT_Z")
    difference <- abs(
        as.matrix(value[, coordinates, with = FALSE]) -
            as.matrix(canonical[reference, coordinates, with = FALSE])
    )
    inconsistent <- which(rowSums(difference > profile$zero_distance) > 0L)
    if (length(inconsistent)) {
        stop(
            sprintf(
                "DeST middle plane %s has inconsistent copies of source vertex %s.",
                value$PLANE[inconsistent[[1L]]],
                value$POINT_NO[inconsistent[[1L]]]
            ),
            call. = FALSE
        )
    }
    value
}

# Pre-group exterior wall polygons by middle plane with per-plane maximum Z so
# roof rising-wall checks skip lower walls in O(1) without rescanning the table.
surface__wall_plane_index <- function(walls) {
    if (!nrow(walls)) {
        return(list(
            planes = walls$PLANE[FALSE],
            zmax = numeric(),
            rows = list(),
            xyz = matrix(numeric(), nrow = 0L, ncol = 3L)
        ))
    }
    g_wall <- collapse::GRP(walls$PLANE, sort = FALSE)
    list(
        planes = g_wall$groups[[1L]],
        zmax = collapse::fmax(
            walls$POINT_Z,
            g_wall,
            na.rm = FALSE,
            use.g.names = FALSE
        ),
        rows = collapse::gsplit(seq_len(nrow(walls)), g_wall),
        xyz = geom__coordinates(walls)
    )
}

# Identify only exterior walls rising from a positive-length source roof edge.
# This is boundary incidence, not a shadow test: distant heights, point contacts
# and near-coincident coordinates do not establish a local clipping constraint.
# Return source planes so the reason for retaining a roof partition is auditable.
surface__roof_rising_walls <- function(
    roof,
    walls,
    profile,
    wall_index = NULL
) {
    empty <- walls$PLANE[FALSE]
    if (!nrow(roof) || !nrow(walls)) {
        return(empty)
    }
    tolerance <- profile$plane_distance
    level <- roof$POINT_Z[[1L]]
    if (is.null(wall_index)) {
        wall_index <- surface__wall_plane_index(walls)
    }
    # Skip every wall whose top does not rise above the roof level before
    # inspecting individual boundary segments.
    candidate_idx <- which(wall_index$zmax > level + tolerance)
    if (!length(candidate_idx)) {
        return(empty)
    }
    roof_xy <- cbind(
        POINT_X = as.double(.subset2(roof, "POINT_X")),
        POINT_Y = as.double(.subset2(roof, "POINT_Y"))
    )
    roof_end <- roof_xy[c(seq_len(nrow(roof_xy))[-1L], 1L), , drop = FALSE]
    direction <- roof_end - roof_xy
    edge_length <- sqrt(rowSums(direction^2))
    # Each source polygon is small. Scan its actual boundary segments rather
    # than constructing a global arrangement or cutting every incident face.
    incident <- vapply(
        candidate_idx,
        function(idx) {
            xyz <- wall_index$xyz[wall_index$rows[[idx]], , drop = FALSE]
            end <- xyz[c(seq_len(nrow(xyz))[-1L], 1L), , drop = FALSE]
            at_level <- which(
                abs(xyz[, 3L] - level) <= tolerance &
                    abs(end[, 3L] - level) <= tolerance
            )
            for (edge in at_level) {
                a1 <- xyz[edge, 1L]
                a2 <- xyz[edge, 2L]
                b1 <- end[edge, 1L]
                b2 <- end[edge, 2L]
                off_a1 <- roof_xy[, 1L] - a1
                off_a2 <- roof_xy[, 2L] - a2
                off_b1 <- roof_xy[, 1L] - b1
                off_b2 <- roof_xy[, 2L] - b2
                distance_a <- abs(
                    direction[, 1L] * off_a2 - direction[, 2L] * off_a1
                ) /
                    edge_length
                distance_b <- abs(
                    direction[, 1L] * off_b2 - direction[, 2L] * off_b1
                ) /
                    edge_length
                collinear <- which(
                    edge_length > tolerance &
                        distance_a <= tolerance &
                        distance_b <= tolerance
                )
                if (!length(collinear)) {
                    next
                }
                # Project onto the roof edge in metres. Only positive overlap
                # counts; sharing an endpoint cannot force a whole roof to split.
                along_a <- -(off_a1 *
                    direction[, 1L] +
                    off_a2 * direction[, 2L]) /
                    edge_length
                along_b <- -(off_b1 *
                    direction[, 1L] +
                    off_b2 * direction[, 2L]) /
                    edge_length
                overlap <- pmin(edge_length, pmax(along_a, along_b)) -
                    pmax(0, pmin(along_a, along_b))
                if (any(overlap[collinear] > tolerance)) {
                    return(TRUE)
                }
            }
            FALSE
        },
        logical(1L)
    )
    wall_index$planes[candidate_idx[incident]]
}

# Select explicit convex clipping consumers without predicting shadow paths.
# Opening hosts and exposed casting faces retain their clipping constraints.
# Horizontal roofs use local rising-wall incidence, never a building maximum
# height or the mere existence of active shading elsewhere in the model.
surface__convex_planes <- function(surface, window, profile) {
    forced <- unique(window$PLANE)
    if (!all(c("TYPE", "BOUNDARY") %in% names(surface))) {
        return(forced)
    }
    real <- if ("TYPE_SURFACE" %in% names(surface)) {
        surface[!surface$TYPE_SURFACE %in% DEST_SURFACE_TYPE$exterior_exposed]
    } else {
        surface
    }
    exterior <- collapse::ss(real, collapse::whichv(real$BOUNDARY, "Outdoors"))
    if (!nrow(exterior)) {
        return(forced)
    }
    walls <- collapse::ss(exterior, collapse::whichv(exterior$TYPE, "Wall"))
    g_ext <- collapse::GRP(exterior$PLANE, sort = FALSE)
    candidates <- g_ext$groups[[1L]]
    ext_rows <- collapse::gsplit(seq_len(nrow(exterior)), g_ext)
    ext_type <- exterior$TYPE
    ext_z <- exterior$POINT_Z
    wall_index <- NULL
    required <- vapply(
        seq_along(candidates),
        function(i) {
            idx <- ext_rows[[i]]
            z_vals <- ext_z[idx]
            upward <- collapse::allv(ext_type[idx], "Roof") &&
                (max(z_vals) - min(z_vals)) <= profile$planarity_distance
            if (!upward) {
                return(TRUE)
            }
            if (is.null(wall_index)) {
                wall_index <<- surface__wall_plane_index(walls)
            }
            face <- collapse::ss(exterior, idx)
            length(surface__roof_rising_walls(
                face,
                walls,
                profile,
                wall_index = wall_index
            )) >
                0L
        },
        logical(1L)
    )
    unique(c(forced, candidates[required]))
}

# Reject nonplanar or self-intersecting outlines before a normal or a fan can
# turn invalid source input into an apparently valid set of unrelated facets.
surface__validate_outline <- function(value, profile, plane) {
    frame <- geom__polygon_frame(value, profile$normal_magnitude)
    fail <- function(reason) {
        stop(
            sprintf("DeST middle plane %s has %s.", plane, reason),
            call. = FALSE
        )
    }
    if (
        !frame$valid ||
            anyNA(frame$coordinates) ||
            any(!is.finite(frame$coordinates))
    ) {
        fail("invalid polygon coordinates")
    }
    if (frame$planarity_error > profile$planarity_distance) {
        fail("a non-planar polygon")
    }
    xy <- frame$xy
    n <- nrow(xy)
    # Nonadjacent boundary segments must not cross; adjacent shared endpoints
    # are legitimate. This fixed per-face check does not compare building faces.
    if (n >= 4L) {
        for (i in seq_len(n - 2L)) {
            j <- seq.int(i + 2L, n)
            if (i == 1L) {
                j <- j[j != n]
            }
            for (k in j) {
                a <- xy[i, ]
                b <- xy[i %% n + 1L, ]
                c <- xy[k, ]
                d <- xy[k %% n + 1L, ]
                if (
                    geom__segments_properly_cross(
                        a,
                        b,
                        c,
                        d,
                        profile$intersection
                    )
                ) {
                    fail("a self-intersecting polygon")
                }
            }
        }
    }
    invisible(frame)
}

# Retain source identities and exact output ownership for reviewing each local
# split. This is an audit of exported objects, not another input or shadow model.
surface__geometry_audit <- function(surface) {
    if (nrow(surface) == 0L) {
        return(data.table::data.table(
            OUTPUT_ID = surface$OUTPUT_ID[0L],
            source_surface = surface$ID[0L],
            source_plane = surface$PLANE[0L],
            target_name = surface$NAME[0L],
            room = surface$ROOM[0L],
            type = surface$TYPE[0L],
            construction = surface$CONSTRUCTION[0L],
            boundary = surface$BOUNDARY[0L],
            peer = surface$BOUNDARY_OBJECT[0L],
            area = numeric(),
            vertices = integer()
        ))
    }
    g <- collapse::GRP(surface$OUTPUT_ID, sort = FALSE)
    starts <- g$group.starts
    newell <- geom__newell_by_group(
        surface$POINT_X,
        surface$POINT_Y,
        surface$POINT_Z,
        g
    )
    data.table::data.table(
        OUTPUT_ID = g$groups[[1L]],
        source_surface = surface$ID[starts],
        source_plane = surface$PLANE[starts],
        target_name = surface$NAME[starts],
        room = surface$ROOM[starts],
        type = surface$TYPE[starts],
        construction = surface$CONSTRUCTION[starts],
        boundary = surface$BOUNDARY[starts],
        peer = surface$BOUNDARY_OBJECT[starts],
        area = newell$area,
        vertices = g$group.sizes
    )
}
