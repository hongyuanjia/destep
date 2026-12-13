# Polygon cleanup and convex-decomposition deep module for DeST middle planes.
# Depends only on low-level polygon primitives in R/geom-polygon.R and DeST
# constants; never calls back into R/conv-surface.R or R/conv-surface-closure.R.

# Mark redundant vertices inside one ordered polygon; this function does not
# decide whether two complete polygons are duplicates. A vertex is redundant
# when it coincides with either neighbor, or when the incoming and outgoing
# edges continue in the same straight direction. Keeping this calculation
# separate ensures topology splitting and simplification use the same tolerance.
surface__redundant_vertices <- function(
    surface,
    profile = eplus_geom__profile()
) {
    tolerance <- profile$angle
    distance_tolerance <- profile$coordinate_distance
    n_vertex <- nrow(surface)
    previous <- c(n_vertex, seq_len(n_vertex - 1L))
    following <- c(seq.int(2L, n_vertex), 1L)
    coordinates <- geom__coordinates(surface)
    incoming <- coordinates - coordinates[previous, , drop = FALSE]
    outgoing <- coordinates[following, , drop = FALSE] - coordinates

    incoming_length <- sqrt(rowSums(incoming^2))
    outgoing_length <- sqrt(rowSums(outgoing^2))
    cross_product <- cbind(
        incoming[, 2L] * outgoing[, 3L] - incoming[, 3L] * outgoing[, 2L],
        incoming[, 3L] * outgoing[, 1L] - incoming[, 1L] * outgoing[, 3L],
        incoming[, 1L] * outgoing[, 2L] - incoming[, 2L] * outgoing[, 1L]
    )
    # A near-zero adjacent edge means the current vertex duplicates its previous
    # or next coordinate. EnergyPlus uses a 1e-6 radian turn threshold, so the
    # normalized cross product applies the same angular collinearity test here;
    # the positive dot product deliberately retains a backtracking edge.
    incoming_length < distance_tolerance |
        outgoing_length < distance_tolerance |
        (sqrt(rowSums(cross_product^2)) <=
            sin(tolerance) * incoming_length * outgoing_length &
            rowSums(incoming * outgoing) > 0)
}

# Matrix-native vertex cleanup returning surviving row indices (or integer() if
# the polygon collapses). Avoids per-face data.table construction in hot closure
# and normalization loops while keeping identical tolerances and ordering.
# Set `input_valid = TRUE` only when the caller already verified that `coords`
# has Newell magnitude > `profile$normal_magnitude`, so untouched polygons skip
# a redundant Newell recomputation.
surface__simplify_coordinates <- function(
    coords,
    profile = eplus_geom__profile(),
    protected = NULL,
    input_valid = FALSE
) {
    distance_tolerance <- profile$coordinate_distance
    n_orig <- nrow(coords)
    keep_idx <- seq_len(n_orig)
    cur <- coords

    repeat {
        # EnergyPlus collapses sub-centimetre edges even when their endpoint is
        # a topology junction. Remove one endpoint per short edge before part
        # creation, or omit slivers that collapse below three vertices.
        keep <- geom__collapse_short_edges(cur, distance_tolerance)
        if (length(keep) == 0L) {
            return(integer())
        }
        if (length(keep) < nrow(cur)) {
            cur <- cur[keep, , drop = FALSE]
            keep_idx <- keep_idx[keep]
        }
        n_vertex <- nrow(cur)
        if (n_vertex <= 3L) {
            break
        }

        redundant <- surface__redundant_vertices(cur, profile)
        if (!is.null(protected)) {
            redundant <- redundant & !protected[keep_idx]
        }

        if (!any(redundant) || n_vertex - sum(redundant) < 3L) {
            break
        }
        keep_r <- collapse::whichv(redundant, FALSE)
        cur <- cur[keep_r, , drop = FALSE]
        keep_idx <- keep_idx[keep_r]
    }

    if (
        nrow(cur) >= 3L && !(isTRUE(input_valid) && length(keep_idx) == n_orig)
    ) {
        # Vertex cleanup can collapse a very narrow source polygon into one line
        # even when its remaining edges are long. Omit the zero-area face before
        # any normal or convexity calculation tries to interpret it.
        if (sqrt(sum(geom__newell_vector(cur)^2)) <= profile$normal_magnitude) {
            return(integer())
        }
    }

    keep_idx
}

# Remove redundant vertices from one ordered DeST surface polygon while
# retaining turns and at least the three vertices needed for a valid face.
surface__simplify_polygon <- function(
    surface,
    profile = eplus_geom__profile()
) {
    coords <- geom__coordinates(surface)
    protected <- if ("PROTECTED" %in% names(surface)) {
        surface$PROTECTED
    } else {
        NULL
    }
    keep <- surface__simplify_coordinates(coords, profile, protected)
    if (length(keep) == 0L) {
        return(surface[0L])
    }
    out <- collapse::ss(surface, keep)
    if (!"POINT_NO" %in% names(out)) {
        data.table::setalloccol(out)
    }
    data.table::set(out, NULL, "POINT_NO", seq_len(nrow(out)) - 1L)
    out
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
    roof_xy <- geom__coordinates(roof)[, 1:2, drop = FALSE]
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

# Orthogonality is a 3-D property: dropping a coordinate for winding tests
# does not preserve right angles on inclined walls or roofs.
surface__orthogonal_edges <- function(xyz, profile) {
    next_row <- c(2:nrow(xyz), 1L)
    edges <- xyz[next_row, ] - xyz
    size <- sqrt(rowSums(edges^2))
    if (any(size < profile$coordinate_distance)) {
        return(NULL)
    }
    unit <- edges / size
    if (any(abs(rowSums(unit * unit[next_row, ])) > sin(profile$angle))) {
        return(NULL)
    }
    list(unit = unit, width = min(size))
}

# A corner omitted from a child must lie on its new closing segment. Angular
# tolerance alone can hide a gap on one side and equal excess on the other.
surface__retains_corner <- function(part, corner, profile) {
    offset <- corner - part[1L, ]
    edge <- part[nrow(part), ] - part[1L, ]
    length_sq <- sum(edge^2)
    if (length_sq < profile$coordinate_distance^2) {
        return(FALSE)
    }
    along <- sum(offset * edge) / length_sq
    along > 0 &&
        along < 1 &&
        sum((offset - along * edge)^2) <= profile$plane_distance^2
}

# Split one current subpolygon along the chosen local axis. A parallel cut
# cannot cross another one. A ray ending on a second reflex consumes both
# turns immediately, before either child can request the same segment again.
surface__rectangular_cut <- function(xyz, axis, frame, profile) {
    n <- nrow(xyz)
    xy <- xyz[, frame$projection]
    incoming <- xy - xy[c(n, seq_len(n - 1L)), ]
    outgoing <- xy[c(2:n, 1L), ] - xy
    turn <- incoming[, 1L] * outgoing[, 2L] - incoming[, 2L] * outgoing[, 1L]
    reflex <- which(turn * sign(frame$signed_area) < 0)
    if (length(reflex) != (n - 4L) / 2L) {
        return(NULL)
    }

    # Start at a deterministic reflex and traverse so n -> 1 extends inward.
    # Use the actual edge direction even when the source has angular noise.
    i <- reflex[order(xyz[reflex, 1L], xyz[reflex, 2L], xyz[reflex, 3L])[1L]]
    edge <- xyz[i, ] - xyz[if (i == 1L) n else i - 1L, ]
    step <- if (abs(sum(edge * axis)) > sqrt(sum(edge^2)) / 2) 1L else -1L
    idx <- (i - 1L + step * (seq_len(n) - 1L)) %% n + 1L
    p <- xyz[idx, ]
    offset <- sweep(p, 2L, p[1L, ])
    ray <- -offset[n, ] / sqrt(sum(offset[n, ]^2))
    along <- as.vector(offset %*% ray)
    uv <- offset[, frame$projection]
    side <- (uv[, 1L] * uv[n, 2L] - uv[, 2L] * uv[n, 1L]) /
        sqrt(sum(uv[n, ]^2))
    side[abs(side) <= profile$intersection] <- 0

    # Include transverse endpoints so a collinear boundary stops the ray at
    # its near end. A nominally parallel edge crossing first (angular noise)
    # is ambiguous and must not be skipped in favour of a farther edge.
    edges <- 2:(n - 1L)
    product <- side[edges] * side[edges + 1L]
    edges <- edges[product < 0 | (product == 0 & edges %% 2L == 1L)]
    if (!length(edges) || any(side[edges] == side[edges + 1L])) {
        return(NULL)
    }
    fraction <- side[edges] / (side[edges] - side[edges + 1L])
    distance <- along[edges] + fraction * (along[edges + 1L] - along[edges])
    forward <- which(distance > 0)
    if (!length(forward)) {
        return(NULL)
    }
    nearest <- forward[which.min(distance[forward])]
    hit_edge <- edges[nearest]
    t <- fraction[nearest]
    length_m <- distance[nearest]
    if (hit_edge %% 2L == 0L || length_m < profile$coordinate_distance) {
        return(NULL)
    }
    if (t == 0 || t == 1) {
        # Each end of a reflex-to-reflex chord becomes straight in one
        # child. Reuse the corner in the other, without a duplicate vertex.
        end <- hit_edge + as.integer(t)
        if (!idx[end] %in% reflex) {
            return(NULL)
        }
        hit <- p[end, ]
        last <- if (t == 0) hit_edge - 1L else hit_edge + 1L
        first <- p[seq_len(last), , drop = FALSE]
        second <- p[seq.int(last + 1L, n), , drop = FALSE]
        straight <- if (t == 0) first else second
        if (!surface__retains_corner(straight, hit, profile)) {
            return(NULL)
        }
    } else {
        hit <- p[hit_edge, ] + t * (p[hit_edge + 1L, ] - p[hit_edge, ])
        first <- rbind(p[seq_len(hit_edge), ], hit)
        second <- rbind(hit, p[(hit_edge + 1L):n, ])
    }
    # Reject a projected crossing that leaves a gap in 3-D. Never shorten
    # the source edge or move the reflex to force the candidate to fit.
    if (
        min(nrow(first), nrow(second)) < 4L ||
            !surface__retains_corner(second, p[1L, ], profile) ||
            sqrt(sum((hit - p[1L, ] - length_m * ray)^2)) >
                profile$plane_distance
    ) {
        return(NULL)
    }
    if (step < 0L) {
        first <- first[nrow(first):1L, ]
        second <- second[nrow(second):1L, ]
    }
    list(first = first, second = second, hit = hit, length = length_m)
}

# A direction is all-or-nothing. Each cut removes at least one reflex, so
# (n - 4) / 2 bounds both the number of cuts and the pending stack depth.
surface__rectangular_partition <- function(frame, axis, profile) {
    limit <- (nrow(frame$coordinates) - 4L) %/% 2L
    pending <- rectangles <- vector("list", limit + 1L)
    hits <- matrix(0, limit, 3L)
    areas <- numeric(limit + 1L)
    count <- cuts <- 0L
    total <- 0
    width <- Inf
    top <- 1L
    pending[[top]] <- frame$coordinates
    while (top > 0L) {
        xyz <- pending[[top]]
        top <- top - 1L
        if (nrow(xyz) > 4L) {
            cut <- surface__rectangular_cut(xyz, axis, frame, profile)
            if (is.null(cut)) {
                return(NULL)
            }
            cuts <- cuts + 1L
            hits[cuts, ] <- cut$hit
            total <- total + cut$length
            pending[[top + 1L]] <- cut$first
            pending[[top + 2L]] <- cut$second
            top <- top + 2L
            next
        }

        # A valid source plane can mask a warped or undersized rectangle.
        edges <- surface__orthogonal_edges(xyz, profile)
        part <- geom__polygon_frame(xyz, profile$normal_magnitude)
        if (
            is.null(edges) ||
                !part$valid ||
                part$planarity_error > profile$planarity_distance ||
                part$area <= profile$area ||
                sum(part$normal * frame$normal) <= 0
        ) {
            return(NULL)
        }
        count <- count + 1L
        rectangles[[count]] <- xyz
        areas[count] <- part$area
        width <- min(width, edges$width)
    }
    if (abs(sum(areas) - frame$area) > profile$area) {
        return(NULL)
    }

    # Keep the largest piece first as for L-shaped roofs. Equal areas and
    # equal-cost partitions use geometry, never source traversal order.
    rectangles <- rectangles[seq_len(count)]
    centers <- vapply(rectangles, colMeans, numeric(3L))
    rank <- order(
        -round(areas[seq_len(count)] / profile$intersection),
        centers[1L, ],
        centers[2L, ],
        centers[3L, ]
    )
    list(
        xyz = do.call(rbind, rectangles[rank]),
        hits = hits[seq_len(cuts), , drop = FALSE],
        count = count,
        length = total,
        width = width
    )
}

# Compare complete partitions along the two wall directions of a simple
# orthogonal outline. The caller tries them in rank order against each shell.
surface__rectangular_partitions <- function(frame, profile) {
    xyz <- frame$coordinates
    n <- nrow(xyz)
    if (
        n < 6L ||
            n %% 2L != 0L ||
            !frame$valid ||
            frame$planarity_error > profile$planarity_distance
    ) {
        return(list())
    }
    edges <- surface__orthogonal_edges(xyz, profile)
    if (
        is.null(edges) ||
            geom__polygon_2d_self_intersects(
                frame$xy[, 1L],
                frame$xy[, 2L],
                profile$intersection
            )
    ) {
        return(list())
    }
    # Anchor both edge families at the same geometric corner regardless of
    # winding. Reject accumulated angular drift across a long contour.
    start <- order(xyz[, 1L], xyz[, 2L], xyz[, 3L])[1L]
    previous <- if (start == 1L) n else start - 1L
    axes <- edges$unit[c(start, previous), ]
    other <- 2L - (seq_len(n) - start) %% 2L
    if (
        any(
            abs(rowSums(edges$unit * axes[other, ])) > sin(profile$angle)
        )
    ) {
        return(list())
    }
    # Order axes by the two neighbours of the canonical corner. A stable
    # sort then resolves full ties even if both partitions use exactly the
    # same vertices (e.g. the two ways of dividing a cross).
    ends <- xyz[c(start %% n + 1L, previous), ]
    axes <- axes[order(ends[, 1L], ends[, 2L], ends[, 3L]), ]
    candidates <- Filter(
        Negate(is.null),
        list(
            surface__rectangular_partition(frame, axes[1L, ], profile),
            surface__rectangular_partition(frame, axes[2L, ], profile)
        )
    )
    if (length(candidates) < 2L) {
        return(candidates)
    }
    rank <- order(
        vapply(candidates, `[[`, integer(1L), "count"),
        round(
            vapply(candidates, `[[`, numeric(1L), "length") /
                profile$intersection
        ),
        -round(
            vapply(candidates, `[[`, numeric(1L), "width") /
                profile$intersection
        ),
        method = "radix"
    )
    candidates[rank]
}

# Partition a simple polygon by safe diagonals before considering triangulation.
# Resolve concave vertices after removing harmless straight points. NULL
# requests the established fallback for openings, crowded or unsupported input.
surface__partition_by_diagonals <- function(
    surface,
    avoid_points = data.table::data.table(),
    profile = eplus_geom__profile(),
    strategy = "shortest",
    frame = NULL
) {
    count <- nrow(surface)
    if (count < 3L || count > 128L || nrow(avoid_points) > 0L) {
        return(NULL)
    }
    coordinates <- if (!is.null(frame)) {
        frame$coordinates
    } else {
        geom__coordinates(surface)
    }
    if (
        anyNA(coordinates) ||
            any(!is.finite(coordinates)) ||
            # Check row-wise coordinate duplicates without data.frame coercion.
            collapse::any_duplicated(collapse::mctl(coordinates))
    ) {
        return(NULL)
    }
    # Ordinary convex decomposition must not turn a harmless straight point into
    # a required diagonal. Remove only redundant boundary vertices here.
    if (any(surface__redundant_vertices(coordinates, profile))) {
        surface <- data.table::copy(surface)
        data.table::set(surface, j = "PROTECTED", value = FALSE)
        surface <- surface__simplify_polygon(surface, profile)
        count <- nrow(surface)
        if (count < 3L) {
            return(NULL)
        }
        coordinates <- geom__coordinates(surface)
        if (anyNA(coordinates) || any(!is.finite(coordinates))) {
            return(NULL)
        }
        frame <- NULL
    }
    if (is.null(frame)) {
        frame <- geom__polygon_frame(coordinates, profile$normal_magnitude)
    }
    if (!frame$valid || frame$planarity_error > profile$planarity_distance) {
        return(NULL)
    }
    xy <- frame$xy
    if (anyNA(xy) || any(!is.finite(xy))) {
        return(NULL)
    }
    order <- seq_len(count)
    if (frame$signed_area < 0.0) {
        order <- rev(order)
    }
    angular <- sin(profile$angle)
    distance <- profile$coordinate_distance
    # Batch planar cross products classify turns and candidate endpoint angles.
    cross <- function(a, b) a[, 1L] * b[, 2L] - a[, 2L] * b[, 1L]
    # Polygon splitting is stateful; bounded stacks avoid growing row tables.
    pending <- vector("list", count)
    pending[[1L]] <- order
    queue <- 1L
    finished <- vector("list", count)
    total <- 0L
    while (queue > 0L) {
        vertices <- pending[[queue]]
        queue <- queue - 1L
        points <- xy[vertices, , drop = FALSE]
        n <- nrow(points)
        previous <- c(n, seq_len(n - 1L))
        following <- c(seq.int(2L, n), 1L)
        incoming <- points - points[previous, , drop = FALSE]
        outgoing <- points[following, , drop = FALSE] - points
        in_length <- sqrt(rowSums(incoming^2))
        out_length <- sqrt(rowSums(outgoing^2))
        if (any(in_length < distance)) {
            return(NULL)
        }
        turn <- cross(incoming, outgoing)
        threshold <- angular * in_length * out_length
        bad <- turn <= threshold
        # A reflex corner costs two unresolved turns, a straight junction one;
        # every accepted cut must reduce this nonnegative integer potential.
        weight <- as.integer(bad) + as.integer(turn < -threshold)
        if (!any(bad)) {
            total <- total + 1L
            finished[[total]] <- vertices
            next
        }
        # Only diagonals incident to unresolved vertices can reduce the number
        # of required parts. Score all such pairs together before visibility.
        pair <- which(upper.tri(matrix(FALSE, n, n)), arr.ind = TRUE)
        a <- pair[, 1L]
        b <- pair[, 2L]
        keep <- b != a + 1L & !(a == 1L & b == n) & (bad[a] | bad[b])
        pair <- pair[keep, , drop = FALSE]
        if (!nrow(pair)) {
            return(NULL)
        }
        a <- pair[, 1L]
        b <- pair[, 2L]
        direction <- points[b, , drop = FALSE] - points[a, , drop = FALSE]
        length <- sqrt(rowSums(direction^2))
        # An axis-aligned cut may replace a reflex corner by a straight one.
        # Permit that intermediate state only when total unresolved weight
        # decreases; final polygons still require every corner to be strict.
        first <- list(
            incoming[a, , drop = FALSE],
            -direction,
            incoming[b, , drop = FALSE],
            direction
        )
        second <- list(
            direction,
            outgoing[a, , drop = FALSE],
            -direction,
            outgoing[b, , drop = FALSE]
        )
        keep <- length >= distance
        benefit <- weight[a] + weight[b]
        for (endpoint in seq_len(4L)) {
            lhs <- first[[endpoint]]
            rhs <- second[[endpoint]]
            value <- cross(lhs, rhs)
            limit <- angular * sqrt(rowSums(lhs^2) * rowSums(rhs^2))
            straight <- abs(value) <= limit
            keep <- keep &
                value >= -limit &
                (!straight | rowSums(lhs * rhs) > 0)
            benefit <- benefit - as.integer(straight)
        }
        keep <- keep & benefit > 0L
        pair <- pair[keep, , drop = FALSE]
        length <- length[keep]
        benefit <- benefit[keep]
        if (!nrow(pair)) {
            return(NULL)
        }
        a <- pair[, 1L]
        b <- pair[, 2L]
        unresolved <- c(0L, cumsum(bad))
        inside <- unresolved[b] - unresolved[a + 1L]
        outside <- sum(bad) - inside - bad[a] - bad[b]
        secondary <- switch(
            strategy,
            shortest = length,
            longest = -length,
            balanced = pmax(inside, outside),
            stop("Unknown diagonal ranking strategy.")
        )
        ranked <- order(
            -benefit,
            secondary,
            length,
            a,
            b
        )
        selected <- NULL
        # Visibility tests are vectorized over edges; stop at the first safe
        # ranked cut rather than constructing all candidate polygon copies.
        for (candidate in ranked) {
            i <- a[[candidate]]
            j <- b[[candidate]]
            delta <- points[j, ] - points[i, ]
            relative <- sweep(points, 2L, points[i, ], "-")
            along <- as.vector(relative %*% delta / sum(delta^2))
            perpendicular <- abs(
                relative[, 1L] * delta[[2L]] - relative[, 2L] * delta[[1L]]
            ) /
                length[[candidate]]
            other <- setdiff(seq_len(n), c(i, j))
            if (
                any(
                    along[other] > 0 &
                        along[other] < 1 &
                        perpendicular[other] < distance
                )
            ) {
                next
            }
            # A proper intersection with any nonincident boundary edge makes
            # this chord exterior or crossing, even when endpoint angles fit.
            edges <- which(!seq_len(n) %in% c(i, j) & !following %in% c(i, j))
            segment <- outgoing[edges, , drop = FALSE]
            offset <- relative[edges, , drop = FALSE]
            denominator <- delta[[1L]] *
                segment[, 2L] -
                delta[[2L]] * segment[, 1L]
            active <- abs(denominator) > profile$intersection
            t <- cross(
                offset[active, , drop = FALSE],
                segment[active, , drop = FALSE]
            ) /
                denominator[active]
            u <- (offset[active, 1L] *
                delta[[2L]] -
                offset[active, 2L] * delta[[1L]]) /
                denominator[active]
            if (any(t >= 0 & t <= 1 & u >= 0 & u <= 1)) {
                next
            }
            selected <- c(i, j)
            break
        }
        if (is.null(selected)) {
            return(NULL)
        }
        i <- selected[[1L]]
        j <- selected[[2L]]
        pending[[queue + 1L]] <- vertices[i:j]
        pending[[queue + 2L]] <- vertices[c(j:n, seq_len(i))]
        queue <- queue + 2L
    }
    data.table::rbindlist(lapply(seq_len(total), function(part) {
        value <- data.table::copy(surface[finished[[part]]])
        data.table::set(value, j = "PART", value = part)
        data.table::set(
            value,
            j = "POINT_NO",
            value = seq_len(nrow(value)) - 1L
        )
        value
    }))
}

# Triangulate a simple planar polygon with ear clipping while retaining every
# protected boundary junction. Concave polygons and selected local junction
# repairs use this helper; ordinary convex source faces remain intact.
# Ordinary ear clipping is cubic; the window-clearance search may explore more
# states, so it is capped by the versioned geometry profile before falling back
# to deterministic ordinary clipping. Peer faces reuse identical part numbering.
surface__triangulate_polygon <- function(
    surface,
    avoid_points = data.table::data.table(),
    profile = eplus_geom__profile(),
    frame = NULL
) {
    tolerance <- profile$intersection
    distance_tolerance <- profile$coordinate_distance
    surface <- data.table::copy(surface)
    if (is.null(frame)) {
        frame <- geom__polygon_frame(surface, profile$normal_magnitude)
    }
    if (!frame$valid) {
        geom__unit_normal(surface, profile$normal_magnitude)
    }
    normal <- frame$normal
    projection <- frame$projection
    xy <- frame$xy
    if (frame$signed_area < 0.0) {
        # Normalize to counterclockwise order so positive cross products are
        # convex turns throughout the ear-clipping loop.
        surface <- surface[nrow(surface):1L]
        xy <- xy[nrow(xy):1L, , drop = FALSE]
    }

    inside_triangle <- function(point, a, b, c) {
        geom__cross_2d(a, b, point) >= -tolerance &&
            geom__cross_2d(b, c, point) >= -tolerance &&
            geom__cross_2d(c, a, point) >= -tolerance
    }

    # Score a candidate ear by its new diagonal's clearance from every window
    # corner on this host plane. Choosing the largest clearance prevents the
    # later window clipping step from creating sub-centimetre triangular slivers
    # that EnergyPlus necessarily collapses as degenerate surfaces.
    avoid_xy <- matrix(numeric(), nrow = 0L, ncol = 2L)
    if (nrow(avoid_points) > 0L) {
        avoid_xy <- geom__coordinates(avoid_points)[, projection, drop = FALSE]
    }
    diagonal_clearance <- function(start, end) {
        if (nrow(avoid_xy) == 0L) {
            return(Inf)
        }
        dir_x <- end[[1L]] - start[[1L]]
        dir_y <- end[[2L]] - start[[2L]]
        length_squared <- dir_x * dir_x + dir_y * dir_y
        rel_x <- avoid_xy[, 1L] - start[[1L]]
        rel_y <- avoid_xy[, 2L] - start[[2L]]
        position <- (rel_x * dir_x + rel_y * dir_y) / length_squared
        interior <- which(position > tolerance & position < 1.0 - tolerance)
        if (!length(interior)) {
            return(Inf)
        }
        proj_x <- rel_x[interior] - position[interior] * dir_x
        proj_y <- rel_y[interior] - position[interior] * dir_y
        min(sqrt(proj_x * proj_x + proj_y * proj_y))
    }

    # A convex host can be partitioned through one interior Steiner point. Try
    # deterministic interior candidates and retain a fan only when every radial
    # edge either clears all window corners by 1 cm or passes through a corner
    # exactly. This removes unavoidable near-corner diagonals in ordinary
    # boundary-only triangulations without changing the aggregate host area.
    if (
        nrow(avoid_xy) > 0L &&
            geom__polygon_is_convex(surface, profile$angle, frame = frame)
    ) {
        span <- apply(xy, 2L, range)
        grid <- expand.grid(
            X = seq(span[1L, 1L], span[2L, 1L], length.out = 11L),
            Y = seq(span[1L, 2L], span[2L, 2L], length.out = 11L)
        )
        # Window corners are valid Steiner centers. Starting all host radials
        # at an exact corner avoids a near-corner cut when no ordinary grid or
        # centroid candidate can maintain EnergyPlus's 1 cm vertex clearance.
        candidate_center <- unique(rbind(
            colMeans(xy),
            colMeans(avoid_xy),
            avoid_xy,
            as.matrix(grid)
        ))
        host_next <- seq_len(nrow(xy)) %% nrow(xy) + 1L
        inside <- apply(candidate_center, 1L, function(point) {
            all(vapply(
                seq_len(nrow(xy)),
                function(index) {
                    geom__cross_2d(
                        xy[index, ],
                        xy[host_next[[index]], ],
                        point
                    ) >
                        tolerance
                },
                logical(1L)
            ))
        })
        candidate_center <- candidate_center[inside, , drop = FALSE]
        if (nrow(candidate_center) > 0L) {
            clearance <- apply(candidate_center, 1L, function(center) {
                dx <- xy[, 1L] - center[[1L]]
                dy <- xy[, 2L] - center[[2L]]
                radial_length <- sqrt(dx * dx + dy * dy)
                if (any(radial_length < distance_tolerance)) {
                    return(-Inf)
                }
                radial <- vapply(
                    seq_len(nrow(xy)),
                    function(index) {
                        diagonal_clearance(center, xy[index, ])
                    },
                    numeric(1L)
                )
                radial[radial <= tolerance] <- Inf
                min(radial)
            })
            clear <- which(clearance >= distance_tolerance)
            if (length(clear) > 0L) {
                center_xy <- candidate_center[
                    clear[[which.max(clearance[clear])]],
                ]
                center_xyz <- numeric(3L)
                center_xyz[projection] <- center_xy
                omitted <- setdiff(1:3, projection)
                origin <- c(
                    surface$POINT_X[[1L]],
                    surface$POINT_Y[[1L]],
                    surface$POINT_Z[[1L]]
                )
                center_xyz[omitted] <- origin[omitted] -
                    sum(
                        normal[projection] *
                            (center_xyz[projection] - origin[projection])
                    ) /
                        normal[omitted]
                return(data.table::rbindlist(lapply(
                    seq_len(nrow(surface)),
                    function(part) {
                        following <- part %% nrow(surface) + 1L
                        value <- data.table::copy(surface[c(
                            part,
                            part,
                            following
                        )])
                        data.table::set(value, 1L, "POINT_X", center_xyz[[1L]])
                        data.table::set(value, 1L, "POINT_Y", center_xyz[[2L]])
                        data.table::set(value, 1L, "POINT_Z", center_xyz[[3L]])
                        data.table::set(value, NULL, "PART", part)
                        data.table::set(value, NULL, "POINT_NO", 0:2)
                        value
                    }
                )))
            }
        }
    }

    # Enumerate valid ears separately so a bounded backtracking search can avoid
    # a locally attractive diagonal that forces a later cut next to a window
    # corner. Failed polygon states are memoized by their remaining vertices.
    valid_ears <- function(remaining) {
        candidate <- list()
        for (position in seq_along(remaining)) {
            previous <- remaining[(position - 2L) %% length(remaining) + 1L]
            current <- remaining[[position]]
            following <- remaining[position %% length(remaining) + 1L]
            # A non-positive turn is concave or collinear and cannot be an ear.
            if (
                geom__cross_2d(
                    xy[previous, ],
                    xy[current, ],
                    xy[following, ]
                ) <=
                    tolerance
            ) {
                next
            }
            candidate_xy <- xy[c(previous, current, following), , drop = FALSE]
            triangle_next <- c(2L, 3L, 1L)
            if (
                any(
                    sqrt(rowSums(
                        (candidate_xy -
                            candidate_xy[triangle_next, , drop = FALSE])^2
                    )) <
                        distance_tolerance
                )
            ) {
                next
            }
            other <- setdiff(remaining, c(previous, current, following))
            contains <- vapply(
                other,
                function(index) {
                    inside_triangle(
                        xy[index, ],
                        xy[previous, ],
                        xy[current, ],
                        xy[following, ]
                    )
                },
                logical(1L)
            )
            # The diagonal from previous to following stays inside a simple
            # polygon only when no remaining vertex lies in the ear triangle.
            if (any(contains)) {
                next
            }

            candidate[[length(candidate) + 1L]] <- list(
                position = position,
                vertex = c(previous, current, following),
                clearance = diagonal_clearance(xy[previous, ], xy[following, ])
            )
        }
        candidate
    }
    failed_state <- new.env(hash = TRUE, parent = emptyenv())
    searched_states <- 0L
    find_clear_triangulation <- function(remaining) {
        if (length(remaining) == 3L) {
            return(list(remaining))
        }
        state <- paste(remaining, collapse = ",")
        if (isTRUE(failed_state[[state]])) {
            return(NULL)
        }
        searched_states <<- searched_states + 1L
        if (searched_states > profile$triangulation_max_states) {
            return(NULL)
        }

        candidate <- valid_ears(remaining)
        if (length(candidate) > 0L) {
            clearance <- vapply(candidate, `[[`, numeric(1L), "clearance")
            # A diagonal may either stay at least 1 cm from a window corner or
            # pass through it exactly. The exact case partitions the opening
            # without creating a finite-area sliver; the later boundary inset
            # handles EnergyPlus's zero-distance containment convention.
            safe <- which(
                clearance >= distance_tolerance | clearance <= tolerance
            )
            if (length(safe) > 0L) {
                safe <- safe[order(clearance[safe], decreasing = TRUE)]
                for (index in safe) {
                    selected <- candidate[[index]]
                    rest <- find_clear_triangulation(
                        remaining[-selected$position]
                    )
                    if (!is.null(rest)) {
                        return(c(list(selected$vertex), rest))
                    }
                }
            }
        }
        failed_state[[state]] <- TRUE
        NULL
    }

    remaining <- seq_len(nrow(surface))
    triangle <- find_clear_triangulation(remaining)
    if (is.null(triangle)) {
        # A pathological layout or the explicit state cap can make a fully clear
        # search unavailable. Deterministic ordinary clipping avoids unbounded
        # conversion time; downstream area checks still report geometry loss.
        triangle <- list()
        while (length(remaining) > 3L) {
            candidate <- valid_ears(remaining)
            if (length(candidate) == 0L) {
                stop("Could not triangulate a DeST surface polygon.")
            }
            clearance <- vapply(candidate, `[[`, numeric(1L), "clearance")
            selected <- candidate[[which.max(clearance)]]
            triangle[[length(triangle) + 1L]] <- selected$vertex
            remaining <- remaining[-selected$position]
        }
        triangle[[length(triangle) + 1L]] <- remaining
    }

    final_xy <- xy[triangle[[length(triangle)]], , drop = FALSE]
    if (
        any(
            sqrt(rowSums(
                (final_xy - final_xy[c(2L, 3L, 1L), , drop = FALSE])^2
            )) <
                distance_tolerance
        )
    ) {
        stop(
            "Could not triangulate a DeST surface without a sub-centimetre edge."
        )
    }

    data.table::rbindlist(lapply(seq_along(triangle), function(part) {
        value <- data.table::copy(surface[triangle[[part]]])
        data.table::set(value, NULL, "PART", part)
        data.table::set(value, NULL, "POINT_NO", 0:2)
        value
    }))
}

# Preserve convex regions with safe diagonals; triangulation remains the bounded
# fallback for openings and polygons the direct strategy cannot fully resolve.
surface__partition_polygon <- function(
    surface,
    avoid_points = data.table::data.table(),
    profile = eplus_geom__profile(),
    frame = NULL
) {
    direct <- surface__partition_by_diagonals(
        surface,
        avoid_points,
        profile,
        frame = frame
    )
    if (!is.null(direct)) {
        return(direct)
    }
    surface__triangulate_polygon(surface, avoid_points, profile, frame = frame)
}

# Compute CCW angle in [0, 2*pi) from 2-D vector `u` to `v`.
surface__ccw_angle_2d <- function(u, v) {
    ang <- atan2(
        u[[1L]] * v[[2L]] - u[[2L]] * v[[1L]],
        u[[1L]] * v[[1L]] + u[[2L]] * v[[2L]]
    )
    if (ang < 0.0) {
        ang <- ang + 2.0 * pi
    }
    ang
}

# Bridge all CW inner hole loops onto a CCW outer polygon using Eberly's
# rightmost-vertex horizontal ray visibility rule with fallback visibility
# scan across remaining unmerged holes. Returns list(xy, xyz).
surface__bridge_holes_2d <- function(
    outer_xy,
    outer_xyz,
    holes_xy,
    holes_xyz,
    profile
) {
    tol <- profile$intersection
    coord_tol <- 1e-10
    dist_min <- profile$coordinate_distance

    # Rotate each hole so its rightmost (tie-break lowest Y) vertex is first,
    # then process holes from largest max-X down to smallest max-X.
    n_holes <- length(holes_xy)
    hole_order <- vector("list", n_holes)
    max_x <- numeric(n_holes)
    min_y <- numeric(n_holes)
    for (k in seq_len(n_holes)) {
        hxy <- holes_xy[[k]]
        hxyz <- holes_xyz[[k]]
        m_idx <- order(-hxy[, 1L], hxy[, 2L])[[1L]]
        nh <- nrow(hxy)
        rot <- c(seq.int(m_idx, nh), seq_len(m_idx - 1L))
        holes_xy[[k]] <- hxy[rot, , drop = FALSE]
        holes_xyz[[k]] <- hxyz[rot, , drop = FALSE]
        max_x[[k]] <- holes_xy[[k]][1L, 1L]
        min_y[[k]] <- holes_xy[[k]][1L, 2L]
    }
    h_ord <- order(-max_x, min_y)
    holes_xy <- holes_xy[h_ord]
    holes_xyz <- holes_xyz[h_ord]

    segment_clear <- function(m_pt, p_pt, edge_list) {
        seg_dx <- p_pt[[1L]] - m_pt[[1L]]
        seg_dy <- p_pt[[2L]] - m_pt[[2L]]
        seg_len_sq <- seg_dx * seg_dx + seg_dy * seg_dy
        if (seg_len_sq <= coord_tol * coord_tol) {
            return(FALSE)
        }
        seg_len <- sqrt(seg_len_sq)
        for (poly in edge_list) {
            np <- nrow(poly)
            nxt <- c(seq.int(2L, np), 1L)
            # Reject if any non-endpoint vertex lies collinearly on interior of M->P.
            rel_x <- poly[, 1L] - m_pt[[1L]]
            rel_y <- poly[, 2L] - m_pt[[2L]]
            along <- (rel_x * seg_dx + rel_y * seg_dy) / seg_len_sq
            perp <- abs(rel_x * seg_dy - rel_y * seg_dx) / seg_len
            is_end <- (abs(poly[, 1L] - m_pt[[1L]]) <= coord_tol &
                abs(poly[, 2L] - m_pt[[2L]]) <= coord_tol) |
                (abs(poly[, 1L] - p_pt[[1L]]) <= coord_tol &
                    abs(poly[, 2L] - p_pt[[2L]]) <= coord_tol)
            if (any(!is_end & along > tol & along < 1.0 - tol & perp <= tol)) {
                return(FALSE)
            }
            for (ei in seq_len(np)) {
                a <- poly[ei, ]
                b <- poly[nxt[[ei]], ]
                a_is_end <- (max(abs(a - m_pt)) <= coord_tol) ||
                    (max(abs(a - p_pt)) <= coord_tol)
                b_is_end <- (max(abs(b - m_pt)) <= coord_tol) ||
                    (max(abs(b - p_pt)) <= coord_tol)
                if (a_is_end || b_is_end) {
                    next
                }
                if (geom__segments_properly_cross(m_pt, p_pt, a, b, tol)) {
                    return(FALSE)
                }
            }
        }
        TRUE
    }

    pick_occurrence <- function(cur_xy, cand_indices, m_pt, p_pt) {
        if (length(cand_indices) == 1L) {
            return(cand_indices[[1L]])
        }
        n <- nrow(cur_xy)
        target <- m_pt - p_pt
        best <- cand_indices[[1L]]
        best_score <- -Inf
        for (idx in cand_indices) {
            prev_i <- if (idx == 1L) n else idx - 1L
            next_i <- if (idx == n) 1L else idx + 1L
            d_out <- cur_xy[next_i, ] - p_pt
            d_back <- cur_xy[prev_i, ] - p_pt
            sector <- surface__ccw_angle_2d(d_out, d_back)
            if (sector <= tol) {
                sector <- 2.0 * pi
            }
            ang <- surface__ccw_angle_2d(d_out, target)
            if (ang > tol && ang < sector - tol) {
                margin <- min(ang, sector - ang)
                if (margin > best_score) {
                    best_score <- margin
                    best <- idx
                }
            }
        }
        best
    }

    cur_xy <- outer_xy
    cur_xyz <- outer_xyz

    for (hi in seq_len(n_holes)) {
        h_xy <- holes_xy[[hi]]
        h_xyz <- holes_xyz[[hi]]
        m_pt <- h_xy[1L, ]
        nc <- nrow(cur_xy)
        c_nxt <- c(seq.int(2L, nc), 1L)

        # Horizontal ray +X from M: collect crossing edges and exact-Y vertices.
        best_ix <- Inf
        hit_edge <- NA_integer_
        hit_vertex <- NA_integer_
        for (ei in seq_len(nc)) {
            a <- cur_xy[ei, ]
            b <- cur_xy[c_nxt[[ei]], ]
            if (
                abs(a[[2L]] - m_pt[[2L]]) <= coord_tol &&
                    a[[1L]] > m_pt[[1L]] + coord_tol
            ) {
                if (a[[1L]] < best_ix) {
                    best_ix <- a[[1L]]
                    hit_edge <- NA_integer_
                    hit_vertex <- ei
                }
            }
            if ((a[[2L]] > m_pt[[2L]]) != (b[[2L]] > m_pt[[2L]])) {
                t_val <- (m_pt[[2L]] - a[[2L]]) / (b[[2L]] - a[[2L]])
                ix <- a[[1L]] + t_val * (b[[1L]] - a[[1L]])
                if (ix > m_pt[[1L]] - coord_tol && ix < best_ix) {
                    best_ix <- ix
                    hit_edge <- ei
                    hit_vertex <- NA_integer_
                }
            }
        }

        primary_candidates <- integer()
        if (!is.na(hit_vertex)) {
            primary_candidates <- hit_vertex
        } else if (!is.na(hit_edge)) {
            a_i <- hit_edge
            b_i <- c_nxt[[hit_edge]]
            p0_i <- if (cur_xy[a_i, 1L] >= cur_xy[b_i, 1L]) a_i else b_i
            p0_pt <- cur_xy[p0_i, ]
            i_pt <- c(best_ix, m_pt[[2L]])
            # Collect reflex vertices of cur_xy strictly inside/on M-I-P0 triangle.
            prev_c <- c(nc, seq_len(nc - 1L))
            v_in <- cur_xy - cur_xy[prev_c, , drop = FALSE]
            v_out <- cur_xy[c_nxt, , drop = FALSE] - cur_xy
            is_reflex <- (v_in[, 1L] * v_out[, 2L] - v_in[, 2L] * v_out[, 1L]) <
                -tol
            sgn <- geom__cross_2d(m_pt, i_pt, p0_pt)
            ref_idx <- integer()
            ref_ang <- numeric()
            ref_dist <- numeric()
            if (abs(sgn) > tol) {
                for (vi in which(is_reflex)) {
                    if (vi == p0_i) {
                        next
                    }
                    r_pt <- cur_xy[vi, ]
                    c1 <- geom__cross_2d(m_pt, i_pt, r_pt)
                    c2 <- geom__cross_2d(i_pt, p0_pt, r_pt)
                    c3 <- geom__cross_2d(p0_pt, m_pt, r_pt)
                    inside_t <- if (sgn > 0) {
                        c1 >= -tol && c2 >= -tol && c3 >= -tol
                    } else {
                        c1 <= tol && c2 <= tol && c3 <= tol
                    }
                    if (inside_t) {
                        ref_idx <- c(ref_idx, vi)
                        ref_ang <- c(
                            ref_ang,
                            abs(atan2(
                                r_pt[[2L]] - m_pt[[2L]],
                                r_pt[[1L]] - m_pt[[1L]]
                            ))
                        )
                        ref_dist <- c(
                            ref_dist,
                            sqrt(sum((r_pt - m_pt)^2))
                        )
                    }
                }
            }
            if (length(ref_idx) > 0L) {
                ord_r <- order(ref_ang, ref_dist)
                primary_candidates <- c(ref_idx[ord_r], p0_i)
            } else {
                primary_candidates <- p0_i
            }
        }

        dists <- sqrt(
            (cur_xy[, 1L] - m_pt[[1L]])^2 + (cur_xy[, 2L] - m_pt[[2L]])^2
        )
        all_ord <- order(dists < dist_min, dists)
        cand_seq <- unique(c(primary_candidates, all_ord))

        edge_polys <- c(list(cur_xy), holes_xy[seq.int(hi, n_holes)])
        chosen <- NA_integer_
        for (vi in cand_seq) {
            p_pt <- cur_xy[vi, ]
            if (dists[[vi]] <= coord_tol) {
                next
            }
            if (segment_clear(m_pt, p_pt, edge_polys)) {
                chosen <- vi
                break
            }
        }
        if (is.na(chosen)) {
            stop(
                "Could not bridge structural inner hole to outer boundary without edge crossing.",
                call. = FALSE
            )
        }
        p_pt <- cur_xy[chosen, ]
        same_p <- which(
            abs(cur_xy[, 1L] - p_pt[[1L]]) <= coord_tol &
                abs(cur_xy[, 2L] - p_pt[[2L]]) <= coord_tol
        )
        p_occ <- pick_occurrence(cur_xy, same_p, m_pt, p_pt)

        # Splice closed hole loop H (M -> ... -> M) at p_occ.
        bridge_xy <- rbind(h_xy, h_xy[1L, , drop = FALSE])
        bridge_xyz <- rbind(h_xyz, h_xyz[1L, , drop = FALSE])
        pre <- seq_len(p_occ)
        post <- seq.int(p_occ, nc)
        cur_xy <- rbind(
            cur_xy[pre, , drop = FALSE],
            bridge_xy,
            cur_xy[post, , drop = FALSE]
        )
        cur_xyz <- rbind(
            cur_xyz[pre, , drop = FALSE],
            bridge_xyz,
            cur_xyz[post, , drop = FALSE]
        )
    }

    list(xy = cur_xy, xyz = cur_xyz)
}

# Ear-clip a hole-bridged CCW 2-D polygon into valid 3-D triangles. Explicitly
# handles repeated bridge vertices by collapsing zero-length spikes and excluding
# coincident copies of an ear's own vertices from interior point checks.
surface__ear_clip_bridged_xy <- function(xy, xyz, profile) {
    tol <- profile$intersection
    coord_tol <- 1e-10
    dist_tol <- profile$coordinate_distance

    # Collapse any back-to-back coincident or A->B->A spike vertices left by
    # splicing or clipping across a bridge.
    collapse_spikes <- function(pxy, pxyz) {
        repeat {
            n <- nrow(pxy)
            if (n < 3L) {
                return(list(xy = pxy, xyz = pxyz))
            }
            nxt <- c(seq.int(2L, n), 1L)
            dup <- abs(pxy[, 1L] - pxy[nxt, 1L]) <= coord_tol &
                abs(pxy[, 2L] - pxy[nxt, 2L]) <= coord_tol
            if (any(dup)) {
                drop_pos <- which(dup)[[1L]]
                pxy <- pxy[-drop_pos, , drop = FALSE]
                pxyz <- pxyz[-drop_pos, , drop = FALSE]
                next
            }
            prv <- c(n, seq_len(n - 1L))
            spike <- abs(pxy[prv, 1L] - pxy[nxt, 1L]) <= coord_tol &
                abs(pxy[prv, 2L] - pxy[nxt, 2L]) <= coord_tol
            if (any(spike)) {
                mid <- which(spike)[[1L]]
                drop_set <- unique(c(mid, nxt[[mid]]))
                pxy <- pxy[-drop_set, , drop = FALSE]
                pxyz <- pxyz[-drop_set, , drop = FALSE]
                next
            }
            return(list(xy = pxy, xyz = pxyz))
        }
    }

    cur <- collapse_spikes(xy, xyz)
    cur_xy <- cur$xy
    cur_xyz <- cur$xyz
    triangles <- vector("list", max(1L, nrow(cur_xy)))
    n_tri <- 0L

    while (nrow(cur_xy) > 3L) {
        n <- nrow(cur_xy)
        prv <- c(n, seq_len(n - 1L))
        nxt <- c(seq.int(2L, n), 1L)

        # Vectorized convex turn and edge lengths around current cycle.
        ax <- cur_xy[prv, 1L]
        ay <- cur_xy[prv, 2L]
        bx <- cur_xy[, 1L]
        by <- cur_xy[, 2L]
        cx <- cur_xy[nxt, 1L]
        cy <- cur_xy[nxt, 2L]
        cross_b <- (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)
        ear_candidates <- which(cross_b > tol)
        if (!length(ear_candidates)) {
            stop(
                "Could not find a convex ear while triangulating a polygon with holes.",
                call. = FALSE
            )
        }

        chosen <- NA_integer_
        fallback <- NA_integer_
        ex1 <- ax
        ey1 <- ay
        ex2 <- bx
        ey2 <- by
        # Also edge endpoints for crossing checks (cur_xy[i] -> cur_xy[nxt[i]]).
        sx <- cur_xy[, 1L]
        sy <- cur_xy[, 2L]
        ex <- cur_xy[nxt, 1L]
        ey <- cur_xy[nxt, 2L]

        for (pos in ear_candidates) {
            pa <- cur_xy[prv[[pos]], ]
            pb <- cur_xy[pos, ]
            pc <- cur_xy[nxt[[pos]], ]

            # Skip vertices equal in XY to pa, pb, or pc (e.g. second copy along
            # a bridge slit), then verify no remaining vertex lies inside/on ear.
            distinct <- !((abs(sx - pa[[1L]]) <= coord_tol &
                abs(sy - pa[[2L]]) <= coord_tol) |
                (abs(sx - pb[[1L]]) <= coord_tol &
                    abs(sy - pb[[2L]]) <= coord_tol) |
                (abs(sx - pc[[1L]]) <= coord_tol &
                    abs(sy - pc[[2L]]) <= coord_tol))
            if (any(distinct)) {
                vx <- sx[distinct]
                vy <- sy[distinct]
                c1 <- (pb[[1L]] - pa[[1L]]) *
                    (vy - pa[[2L]]) -
                    (pb[[2L]] - pa[[2L]]) * (vx - pa[[1L]])
                c2 <- (pc[[1L]] - pb[[1L]]) *
                    (vy - pb[[2L]]) -
                    (pc[[2L]] - pb[[2L]]) * (vx - pb[[1L]])
                c3 <- (pa[[1L]] - pc[[1L]]) *
                    (vy - pc[[2L]]) -
                    (pa[[2L]] - pc[[2L]]) * (vx - pc[[1L]])
                if (any(c1 >= -tol & c2 >= -tol & c3 >= -tol)) {
                    next
                }
            }

            # Verify closing diagonal (pa -> pc) crosses no non-incident edge.
            diag_dx <- pc[[1L]] - pa[[1L]]
            diag_dy <- pc[[2L]] - pa[[2L]]
            edge_cross <- FALSE
            end_pa <- (abs(sx - pa[[1L]]) <= coord_tol &
                abs(sy - pa[[2L]]) <= coord_tol) |
                (abs(ex - pa[[1L]]) <= coord_tol &
                    abs(ey - pa[[2L]]) <= coord_tol)
            end_pc <- (abs(sx - pc[[1L]]) <= coord_tol &
                abs(sy - pc[[2L]]) <= coord_tol) |
                (abs(ex - pc[[1L]]) <= coord_tol &
                    abs(ey - pc[[2L]]) <= coord_tol)
            ni <- which(!end_pa & !end_pc)
            if (length(ni) > 0L) {
                s_ni_x <- sx[ni]
                s_ni_y <- sy[ni]
                e_ni_x <- ex[ni]
                e_ni_y <- ey[ni]
                d1 <- diag_dx *
                    (s_ni_y - pa[[2L]]) -
                    diag_dy * (s_ni_x - pa[[1L]])
                d2 <- diag_dx *
                    (e_ni_y - pa[[2L]]) -
                    diag_dy * (e_ni_x - pa[[1L]])
                hit <- which(d1 * d2 < -tol)
                if (length(hit) > 0L) {
                    edx <- e_ni_x[hit] - s_ni_x[hit]
                    edy <- e_ni_y[hit] - s_ni_y[hit]
                    d3 <- edx *
                        (pa[[2L]] - s_ni_y[hit]) -
                        edy * (pa[[1L]] - s_ni_x[hit])
                    d4 <- edx *
                        (pc[[2L]] - s_ni_y[hit]) -
                        edy * (pc[[1L]] - s_ni_x[hit])
                    if (any(d3 * d4 < -tol)) {
                        edge_cross <- TRUE
                    }
                }
            }
            if (edge_cross) {
                next
            }

            tri_xyz <- cur_xyz[c(prv[[pos]], pos, nxt[[pos]]), , drop = FALSE]
            min_e <- geom__polygon_min_edge(tri_xyz)
            if (min_e >= dist_tol) {
                chosen <- pos
                break
            } else if (is.na(fallback)) {
                fallback <- pos
            }
        }

        pick <- if (!is.na(chosen)) chosen else fallback
        if (is.na(pick)) {
            stop(
                "Could not triangulate a DeST polygon with structural inner holes.",
                call. = FALSE
            )
        }
        tri_xyz <- cur_xyz[c(prv[[pick]], pick, nxt[[pick]]), , drop = FALSE]
        if (
            sqrt(sum(geom__newell_vector(tri_xyz)^2)) > profile$normal_magnitude
        ) {
            n_tri <- n_tri + 1L
            triangles[[n_tri]] <- tri_xyz
        }
        cur <- collapse_spikes(
            cur_xy[-pick, , drop = FALSE],
            cur_xyz[-pick, , drop = FALSE]
        )
        cur_xy <- cur$xy
        cur_xyz <- cur$xyz
    }

    if (
        nrow(cur_xy) == 3L &&
            sqrt(sum(geom__newell_vector(cur_xyz)^2)) > profile$normal_magnitude
    ) {
        n_tri <- n_tri + 1L
        triangles[[n_tri]] <- cur_xyz
    }

    triangles[seq_len(n_tri)]
}

# Partition one planar middle plane with one or more structural inner holes into
# simple convex EnergyPlus parts with zero holes, strictly conserving net area
# (outer_area - sum(hole_areas)). Used only for non-opening structural cutouts.
surface__partition_polygon_with_holes <- function(
    outer_coords,
    hole_coords_list,
    plane_id,
    profile = eplus_geom__profile(),
    outer_frame = NULL
) {
    if (is.null(outer_frame)) {
        outer_frame <- geom__polygon_frame(
            outer_coords,
            profile$normal_magnitude
        )
    }
    if (
        !outer_frame$valid ||
            outer_frame$planarity_error > profile$planarity_distance
    ) {
        abort(
            sprintf(
                "DeST middle plane %s has an invalid outer boundary for hole partitioning.",
                plane_id
            ),
            class = "destep_hole_partition_error"
        )
    }
    outer_coords <- outer_frame$coordinates
    outer_xy <- outer_frame$xy
    if (outer_frame$signed_area < 0.0) {
        outer_coords <- outer_coords[nrow(outer_coords):1L, , drop = FALSE]
        outer_xy <- outer_xy[nrow(outer_xy):1L, , drop = FALSE]
    }
    origin_dot_normal <- sum(outer_coords[1L, ] * outer_frame$normal)

    n_holes <- length(hole_coords_list)
    holes_xy <- vector("list", n_holes)
    holes_xyz <- vector("list", n_holes)
    hole_areas <- numeric(n_holes)
    for (k in seq_len(n_holes)) {
        hc <- geom__coordinates(hole_coords_list[[k]])
        hf <- geom__polygon_frame(hc, profile$normal_magnitude)
        if (!hf$valid || hf$area <= profile$area) {
            abort(
                sprintf(
                    "DeST middle plane %s has a degenerate structural inner hole.",
                    plane_id
                ),
                class = "destep_hole_partition_error"
            )
        }
        plane_err <- max(abs(
            as.vector(hc %*% outer_frame$normal) - origin_dot_normal
        ))
        if (!is.finite(plane_err) || plane_err > profile$planarity_distance) {
            abort(
                sprintf(
                    "DeST middle plane %s has a non-coplanar structural inner hole.",
                    plane_id
                ),
                class = "destep_hole_partition_error"
            )
        }
        # Normalize every hole to clockwise (signed_area < 0) in outer projection.
        hxy <- hc[, outer_frame$projection, drop = FALSE]
        if (geom__signed_area_2d(hxy) > 0.0) {
            hc <- hc[nrow(hc):1L, , drop = FALSE]
            hxy <- hxy[nrow(hxy):1L, , drop = FALSE]
        }
        holes_xy[[k]] <- hxy
        holes_xyz[[k]] <- hc
        hole_areas[[k]] <- hf$area
    }

    expected_net <- outer_frame$area - sum(hole_areas)
    if (!is.finite(expected_net) || expected_net <= profile$area) {
        abort(
            sprintf(
                "DeST middle plane %s net area after hole subtraction is non-positive.",
                plane_id
            ),
            class = "destep_hole_partition_error"
        )
    }

    bridged <- tryCatch(
        surface__bridge_holes_2d(
            outer_xy,
            outer_coords,
            holes_xy,
            holes_xyz,
            profile
        ),
        error = function(e) {
            abort(
                sprintf(
                    "Failed to bridge structural holes on plane %s: %s",
                    plane_id,
                    conditionMessage(e)
                ),
                class = "destep_hole_partition_error"
            )
        }
    )
    tris <- tryCatch(
        surface__ear_clip_bridged_xy(bridged$xy, bridged$xyz, profile),
        error = function(e) {
            abort(
                sprintf(
                    "Failed to triangulate bridged plane %s: %s",
                    plane_id,
                    conditionMessage(e)
                ),
                class = "destep_hole_partition_error"
            )
        }
    )
    if (length(tris) == 0L) {
        abort(
            sprintf(
                "DeST middle plane %s produced zero triangles after hole partitioning.",
                plane_id
            ),
            class = "destep_hole_partition_error"
        )
    }

    tri_dt <- data.table::rbindlist(lapply(seq_along(tris), function(part_i) {
        m <- tris[[part_i]]
        data.table::data.table(
            PLANE = plane_id,
            POINT_NO = 0:2,
            POINT_X = m[, 1L],
            POINT_Y = m[, 2L],
            POINT_Z = m[, 3L],
            PART = part_i
        )
    }))
    merged <- surface__merge_convex_parts(tri_dt, profile)

    # Verify strict net area preservation and EnergyPlus minimum edge length.
    g_part <- collapse::GRP(merged$PART, sort = FALSE)
    newell <- geom__newell_by_group(
        merged$POINT_X,
        merged$POINT_Y,
        merged$POINT_Z,
        g_part
    )
    total_area <- sum(newell$area)
    area_tol <- max(profile$area, outer_frame$area * 1e-5)
    if (abs(total_area - expected_net) > area_tol) {
        abort(
            sprintf(
                "DeST middle plane %s hole partitioning area mismatch (expected %.6f m2, got %.6f m2).",
                plane_id,
                expected_net,
                total_area
            ),
            class = "destep_hole_partition_error"
        )
    }
    part_rows <- collapse::gsplit(seq_len(nrow(merged)), g_part)
    part_min_edges <- vapply(
        part_rows,
        function(idx) {
            geom__polygon_min_edge(cbind(
                merged$POINT_X[idx],
                merged$POINT_Y[idx],
                merged$POINT_Z[idx]
            ))
        },
        numeric(1L)
    )
    if (any(part_min_edges < profile$coordinate_distance)) {
        abort(
            sprintf(
                "DeST middle plane %s hole partitioning produced a sub-centimetre edge (min %.6f m).",
                plane_id,
                min(part_min_edges)
            ),
            class = "destep_hole_partition_error"
        )
    }

    list(
        points = merged,
        audit = list(
            source_plane = as.integer(plane_id),
            hole_count = as.integer(n_holes),
            outer_area = outer_frame$area,
            hole_area = sum(hole_areas),
            net_area = total_area,
            part_count = length(g_part$groups[[1L]])
        )
    )
}

# Decompose a concave single-loop middle plane into convex sub-parts using raw
# uncollapsed vertex spacing so mixed sub-cm / super-cm L-ribbons preserve any
# valid super-cm leg while isolating only genuine sub-cm sliver legs.
surface__partition_raw_concave <- function(
    coords,
    profile = eplus_geom__profile(),
    frame = NULL
) {
    coords <- geom__coordinates(coords)
    raw_profile <- profile
    raw_profile$coordinate_distance <- profile$zero_distance
    dt <- data.table::data.table(
        PLANE = 1L,
        POINT_NO = seq_len(nrow(coords)) - 1L,
        POINT_X = coords[, 1L],
        POINT_Y = coords[, 2L],
        POINT_Z = coords[, 3L]
    )
    parts_dt <- surface__partition_polygon(
        dt,
        profile = raw_profile,
        frame = frame
    )
    parts_dt <- surface__merge_convex_parts(
        parts_dt,
        raw_profile,
        angle_tolerance = raw_profile$angle,
        distance_tolerance = raw_profile$zero_distance,
        planarity_tolerance = raw_profile$planarity_distance
    )
    g_part <- collapse::GRP(parts_dt$PART, sort = FALSE)
    part_rows <- collapse::gsplit(seq_len(nrow(parts_dt)), g_part)
    lapply(part_rows, function(idx) {
        cbind(
            parts_dt$POINT_X[idx],
            parts_dt$POINT_Y[idx],
            parts_dt$POINT_Z[idx]
        )
    })
}

# Merge adjacent triangulation parts with a deterministic greedy policy whenever
# deleting their common diagonal leaves one planar convex polygon. Retained
# collinear junctions prevent a merge from reopening a zone edge.
surface__merge_convex_parts <- function(
    surface,
    profile = eplus_geom__profile(),
    angle_tolerance = profile$angle,
    distance_tolerance = profile$coordinate_distance,
    planarity_tolerance = profile$planarity_distance
) {
    part_ids <- collapse::funique(surface$PART)
    if (length(part_ids) <= 1L) {
        return(surface)
    }
    surface <- data.table::copy(surface)

    # Stable coordinate indices remove input-row order from adjacency and tie
    # breaking. The representative row supplies non-coordinate metadata only.
    key <- geom__coord_key(surface$POINT_X, surface$POINT_Y, surface$POINT_Z)
    unique_key <- sort(collapse::funique(key))
    vertex <- collapse::fmatch(key, unique_key)
    representative <- collapse::fmatch(unique_key, key)
    coordinates <- geom__coordinates(collapse::ss(surface, representative))
    polygon <- collapse::gsplit(
        vertex,
        collapse::GRP(surface$PART, sort = FALSE)
    )

    # Canonical cycle starts make output part numbering reproducible without
    # reversing individual parts, because shared edges need opposite directions.
    canonical_cycle <- function(value) {
        first <- which.min(value)
        value[c(seq.int(first, length(value)), seq_len(first - 1L))]
    }
    polygon <- lapply(polygon, canonical_cycle)
    polygon_key <- function(value) paste(sort(value), collapse = ",")
    polygon <- polygon[order(vapply(polygon, polygon_key, character(1L)))]

    # Pack undirected integer vertex pairs into exact double keys to avoid
    # per-edge string formatting and strsplit() inside the merge loop.
    edge_stride <- as.double(nrow(coordinates)) + 1.0

    merge_boundary <- function(first, second) {
        first_next <- c(first[-1L], first[[1L]])
        second_next <- c(second[-1L], second[[1L]])
        start <- c(first, second)
        end <- c(first_next, second_next)
        edge <- pmin(start, end) + pmax(start, end) * edge_stride
        g_edge <- collapse::GRP(edge, sort = FALSE)
        repeated_idx <- collapse::whichv(g_edge$group.sizes, 2L)
        if (length(repeated_idx) != 1L) {
            return(NULL)
        }
        keep <- edge != g_edge$groups[[1L]][[repeated_idx]]
        start <- start[keep]
        end <- end[keep]

        n_edges <- length(start)
        boundary <- integer(n_edges)
        used <- logical(n_edges)
        count <- 0L
        current <- start[[1L]]
        origin <- current
        repeat {
            outgoing <- which(start == current & !used)
            if (length(outgoing) != 1L) {
                return(NULL)
            }
            selected <- outgoing[[1L]]
            count <- count + 1L
            if (count > n_edges) {
                return(NULL)
            }
            boundary[[count]] <- current
            used[[selected]] <- TRUE
            current <- end[[selected]]
            if (current == origin) {
                break
            }
        }
        if (count != n_edges || count < 3L) {
            return(NULL)
        }
        canonical_cycle(boundary)
    }
    merge_metrics <- function(boundary) {
        xyz <- coordinates[boundary, , drop = FALSE]
        frame <- geom__polygon_frame(xyz, profile$normal_magnitude)
        if (!frame$valid || frame$planarity_error > planarity_tolerance) {
            return(NULL)
        }

        following <- c(2:nrow(xyz), 1L)
        edge_length <- sqrt(rowSums((xyz[following, , drop = FALSE] - xyz)^2))
        if (any(edge_length < distance_tolerance)) {
            return(NULL)
        }

        # Collinear boundary points do not require a real exported diagonal.
        if (!geom__polygon_is_convex(xyz, angle_tolerance, frame = frame)) {
            return(NULL)
        }
        list(area = frame$area, key = paste(boundary, collapse = ","))
    }

    repeat {
        if (length(polygon) < 2L) {
            break
        }
        starts <- unlist(polygon, use.names = FALSE)
        ends <- unlist(
            lapply(polygon, function(value) c(value[-1L], value[[1L]])),
            use.names = FALSE
        )
        owners <- rep.int(seq_along(polygon), lengths(polygon))
        edge_lo <- pmin(starts, ends)
        edge_hi <- pmax(starts, ends)
        g_occ <- collapse::GRP(
            edge_lo + edge_hi * edge_stride,
            sort = FALSE,
            return.order = FALSE
        )
        pair_groups <- collapse::whichv(g_occ$group.sizes, 2L)
        if (!length(pair_groups)) {
            break
        }
        occ_owners <- collapse::gsplit(owners, g_occ)
        occ_starts <- g_occ$group.starts

        n_pairs <- length(pair_groups)
        candidate_first <- integer(n_pairs)
        candidate_second <- integer(n_pairs)
        candidate_boundary <- vector("list", n_pairs)
        candidate_removed <- integer(n_pairs)
        candidate_shared_length <- numeric(n_pairs)
        candidate_area <- numeric(n_pairs)
        candidate_key <- character(n_pairs)
        n_cand <- 0L
        for (grp_idx in pair_groups) {
            owner <- occ_owners[[grp_idx]]
            if (owner[[1L]] == owner[[2L]]) {
                next
            }
            first <- min(owner[[1L]], owner[[2L]])
            second <- max(owner[[1L]], owner[[2L]])
            boundary <- merge_boundary(polygon[[first]], polygon[[second]])
            if (is.null(boundary)) {
                next
            }
            metric <- merge_metrics(boundary)
            if (is.null(metric)) {
                next
            }
            edge_pos <- occ_starts[[grp_idx]]
            shared_length <- sqrt(sum(
                (coordinates[edge_lo[[edge_pos]], ] -
                    coordinates[edge_hi[[edge_pos]], ])^2
            ))
            n_cand <- n_cand + 1L
            candidate_first[[n_cand]] <- first
            candidate_second[[n_cand]] <- second
            candidate_boundary[[n_cand]] <- boundary
            candidate_removed[[n_cand]] <- length(polygon[[first]]) +
                length(polygon[[second]]) -
                length(boundary)
            candidate_shared_length[[n_cand]] <- shared_length
            candidate_area[[n_cand]] <- metric$area
            candidate_key[[n_cand]] <- metric$key
        }
        if (n_cand == 0L) {
            break
        }

        cand_idx <- seq_len(n_cand)
        selected <- order(
            -candidate_removed[cand_idx],
            -candidate_shared_length[cand_idx],
            -candidate_area[cand_idx],
            candidate_key[cand_idx]
        )[[1L]]
        polygon[[candidate_first[[selected]]]] <- candidate_boundary[[selected]]
        polygon[[candidate_second[[selected]]]] <- NULL
        polygon <- polygon[order(vapply(polygon, polygon_key, character(1L)))]
    }

    data.table::rbindlist(lapply(seq_along(polygon), function(part) {
        value <- data.table::copy(surface[representative[polygon[[part]]]])
        data.table::set(value, NULL, "PART", part)
        data.table::set(value, NULL, "POINT_NO", seq_len(nrow(value)) - 1L)
        value
    }))
}

# Decompose only explicit convex clipping consumer planes that are concave,
# merge redundant triangulation diagonals back into maximal convex regions, and
# attach deterministic PART / PART_COUNT columns to the plane point table.
# Optional `plane_frames` (list(planes, frames)) avoids rebuilding frames for
# planes already validated in surface__normalize_topology(). Optional
# `pre_split_planes` marks planes already split (e.g. hole-punched or L-ribbon
# split) that must keep their assigned PART values without re-decomposition.
surface__decompose_planes <- function(
    point,
    surface,
    window = data.table::data.table(),
    profile = eplus_geom__profile(),
    plane_frames = NULL,
    pre_split_planes = integer(),
    convex_planes = surface__convex_planes(surface, window, profile)
) {
    coordinate_columns <- geom__coordinate_columns()
    point <- data.table::copy(point)

    # Non-candidate planes never require convexity tests or decomposition; mark
    # PART = 1L in place unless PART is already populated for pre-split planes.
    data.table::setalloccol(point)
    has_pre_split <- length(pre_split_planes) > 0L && "PART" %in% names(point)
    if (!"PART" %in% names(point)) {
        data.table::set(
            point,
            NULL,
            "PART",
            if (nrow(point) > 0L) 1L else integer()
        )
    }
    if (nrow(point) > 0L && length(convex_planes) > 0L) {
        cand_rows <- collapse::whichNA(
            collapse::fmatch(point$PLANE, convex_planes),
            invert = TRUE
        )
        if (has_pre_split && length(cand_rows) > 0L) {
            cand_rows <- cand_rows[is.na(collapse::fmatch(
                point$PLANE[cand_rows],
                pre_split_planes
            ))]
        }
        if (length(cand_rows) > 0L) {
            g_cand <- collapse::GRP(point$PLANE[cand_rows], sort = FALSE)
            cand_planes <- g_cand$groups[[1L]]
            cand_groups <- collapse::gsplit(cand_rows, g_cand)
            pt_x <- as.double(point$POINT_X)
            pt_y <- as.double(point$POINT_Y)
            pt_z <- as.double(point$POINT_Z)
            empty_window <- window[0L]
            window_by_plane <- NULL
            n_cand <- length(cand_planes)
            frame_match <- if (!is.null(plane_frames)) {
                collapse::fmatch(cand_planes, plane_frames$planes)
            } else {
                rep.int(NA_integer_, n_cand)
            }
            split_list <- vector("list", n_cand)
            split_planes <- vector(typeof(cand_planes), n_cand)
            n_split <- 0L
            for (i in seq_len(n_cand)) {
                idx <- cand_groups[[i]]
                fm <- frame_match[[i]]
                p_frame <- if (!is.na(fm)) plane_frames$frames[[fm]] else NULL
                coords <- if (!is.null(p_frame)) {
                    p_frame$coordinates
                } else {
                    cbind(pt_x[idx], pt_y[idx], pt_z[idx])
                }
                if (
                    !geom__polygon_is_convex(
                        coords,
                        profile$angle,
                        frame = p_frame
                    )
                ) {
                    # Only consumers requiring convex clipping enter this branch.
                    # Prefer direct convex regions for shadow geometry. A
                    # protected point alone does not require this split: the
                    # later closure check decides which convex faces need repair.
                    if (is.null(window_by_plane) && nrow(window) > 0L) {
                        g_win <- collapse::GRP(window$PLANE, sort = FALSE)
                        window_by_plane <- list(
                            planes = g_win$groups[[1L]],
                            rows = collapse::gsplit(
                                seq_len(nrow(window)),
                                g_win
                            )
                        )
                    }
                    plane_id <- cand_planes[[i]]
                    avoid_points <- if (is.null(window_by_plane)) {
                        empty_window
                    } else {
                        win_idx <- collapse::fmatch(
                            plane_id,
                            window_by_plane$planes
                        )
                        if (is.na(win_idx)) {
                            empty_window
                        } else {
                            collapse::ss(
                                window,
                                window_by_plane$rows[[win_idx]]
                            )
                        }
                    }
                    part_dt <- surface__partition_polygon(
                        collapse::ss(
                            point,
                            idx,
                            c("PLANE", coordinate_columns)
                        ),
                        avoid_points,
                        profile,
                        frame = p_frame
                    )
                    n_split <- n_split + 1L
                    split_list[[n_split]] <- collapse::ss(
                        part_dt,
                        j = c("PLANE", coordinate_columns, "PART")
                    )
                    split_planes[[n_split]] <- plane_id
                }
            }
            if (n_split > 0L) {
                split_list <- split_list[seq_len(n_split)]
                split_planes <- split_planes[seq_len(n_split)]
                keep_rows <- collapse::whichNA(
                    collapse::fmatch(point$PLANE, split_planes)
                )
                point <- data.table::rbindlist(
                    c(list(collapse::ss(point, keep_rows)), split_list),
                    use.names = TRUE
                )
            }
        }
    }

    # Delete only triangulation diagonals whose removal leaves a planar convex
    # face; both room-side copies inherit the same deterministic partition.
    # Skip single-part planes without entering per-plane merge overhead.
    if (nrow(point) > 0L && !collapse::allv(point$PART, 1L)) {
        g_plane <- collapse::GRP(point$PLANE, sort = FALSE)
        part_counts <- collapse::fndistinct(
            point$PART,
            g_plane,
            na.rm = FALSE,
            use.g.names = FALSE
        )
        multi_idx <- which(part_counts > 1L)
        if (has_pre_split && length(multi_idx) > 0L) {
            keep_multi <- is.na(collapse::fmatch(
                g_plane$groups[[1L]][multi_idx],
                pre_split_planes
            ))
            multi_idx <- multi_idx[keep_multi]
        }
        if (length(multi_idx) > 0L) {
            multi_planes <- g_plane$groups[[1L]][multi_idx]
            is_multi <- !is.na(collapse::fmatch(point$PLANE, multi_planes))
            single_part <- collapse::ss(
                point,
                collapse::whichv(is_multi, FALSE)
            )
            multi_part <- collapse::ss(point, collapse::whichv(is_multi, TRUE))
            multi_part <- multi_part[,
                surface__merge_convex_parts(.SD, profile),
                by = "PLANE"
            ]
            point <- data.table::rbindlist(
                list(single_part, multi_part),
                use.names = TRUE
            )
        }
    }

    data.table::set(
        point,
        NULL,
        "PART_COUNT",
        if (nrow(point) > 0L) {
            collapse::fndistinct(
                point$PART,
                point$PLANE,
                TRA = "fill",
                na.rm = FALSE
            )
        } else {
            integer()
        }
    )
    point
}
