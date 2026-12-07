# Room-shell closure diagnosis and local edge-repair deep module.
# Depends strictly downward on R/conv-surface-decompose.R and R/geom-polygon.R;
# never calls back into R/conv-surface.R.

# Return TRUE if any two distinct vertices lie within `tol` on all three axes
# (L_inf <= tol). Uses an X-sorted sliding window in O(V log V) average time so
# Pass 1 can certify rooms whose vertices are separated by more than 1 cm.
surface__has_close_vertices <- function(x, y, z, tol) {
    n <- length(x)
    if (n <= 1L) {
        return(FALSE)
    }
    ord <- collapse::radixorderv(x)
    sx <- x[ord]
    if (all(diff(sx) > tol)) {
        return(FALSE)
    }
    sy <- y[ord]
    sz <- z[ord]
    right <- 1L
    for (left in seq_len(n - 1L)) {
        while (right < n && (sx[[right + 1L]] - sx[[left]]) <= tol) {
            right <- right + 1L
        }
        if (right > left) {
            cand <- seq.int(left + 1L, right)
            if (
                any(
                    abs(sy[cand] - sy[[left]]) <= tol &
                        abs(sz[cand] - sz[[left]]) <= tol
                )
            ) {
                return(TRUE)
            }
        }
    }
    FALSE
}

# Cluster exact-deduplicated 3-D vertices under EnergyPlus's first-appearance
# coordinate-wise L_inf tolerance (< tol). Short-circuits at micro-tolerances
# when coordinates are 1 mm-rounded; otherwise finds close pairs via an X-sorted
# sliding window in O(V log V) and replays greedy first-appearance assignment.
surface__cluster_vertices <- function(ex_x, ex_y, ex_z, tol) {
    n <- length(ex_x)
    if (n <= 1L) {
        return(list(
            exact_to_cluster = seq_len(n),
            ux = ex_x,
            uy = ex_y,
            uz = ex_z,
            n_unique = n
        ))
    }
    # Exact 1 mm-rounded distinct triples differ by >= 1e-3 m on at least one
    # axis, so no pair can lie within tol <= 1e-6.
    if (
        tol <= 1e-6 &&
            all(ex_x == round(ex_x, 3L)) &&
            all(ex_y == round(ex_y, 3L)) &&
            all(ex_z == round(ex_z, 3L))
    ) {
        return(list(
            exact_to_cluster = seq_len(n),
            ux = ex_x,
            uy = ex_y,
            uz = ex_z,
            n_unique = n
        ))
    }

    ord <- collapse::radixorderv(ex_x)
    sx <- ex_x[ord]
    if (all(diff(sx) >= tol)) {
        return(list(
            exact_to_cluster = seq_len(n),
            ux = ex_x,
            uy = ex_y,
            uz = ex_z,
            n_unique = n
        ))
    }

    sy <- ex_y[ord]
    sz <- ex_z[ord]
    cap <- max(16L, n)
    pair_lo <- integer(cap)
    pair_hi <- integer(cap)
    n_pairs <- 0L
    right <- 1L
    for (left in seq_len(n - 1L)) {
        # Use <= tol for window expansion to avoid 1-ULP boundary misses, then
        # apply the exact strict < tol check on all three axes.
        while (right < n && (sx[[right + 1L]] - sx[[left]]) <= tol) {
            right <- right + 1L
        }
        if (right > left) {
            cand <- seq.int(left + 1L, right)
            hits <- cand[
                abs(sx[cand] - sx[[left]]) < tol &
                    abs(sy[cand] - sy[[left]]) < tol &
                    abs(sz[cand] - sz[[left]]) < tol
            ]
            nh <- length(hits)
            if (nh > 0L) {
                if (n_pairs + nh > cap) {
                    cap <- max(2L * cap, n_pairs + nh)
                    length(pair_lo) <- cap
                    length(pair_hi) <- cap
                }
                orig_l <- ord[[left]]
                orig_h <- ord[hits]
                idx <- seq.int(n_pairs + 1L, n_pairs + nh)
                pair_lo[idx] <- pmin(orig_l, orig_h)
                pair_hi[idx] <- pmax(orig_l, orig_h)
                n_pairs <- n_pairs + nh
            }
        }
    }

    if (n_pairs == 0L) {
        return(list(
            exact_to_cluster = seq_len(n),
            ux = ex_x,
            uy = ex_y,
            uz = ex_z,
            n_unique = n
        ))
    }

    pair_lo <- pair_lo[seq_len(n_pairs)]
    pair_hi <- pair_hi[seq_len(n_pairs)]
    g_hi <- collapse::GRP(pair_hi, sort = FALSE)
    hi_vertices <- g_hi$groups[[1L]]
    hi_neighbors <- collapse::gsplit(pair_lo, g_hi)
    neighbor_slot <- integer(n)
    neighbor_slot[hi_vertices] <- seq_along(hi_vertices)

    exact_to_cluster <- integer(n)
    rep_cluster <- integer(n)
    ux <- numeric(n)
    uy <- numeric(n)
    uz <- numeric(n)
    n_unique <- 0L
    for (k in seq_len(n)) {
        slot <- neighbor_slot[[k]]
        if (slot > 0L) {
            nbr_clusters <- rep_cluster[hi_neighbors[[slot]]]
            active <- nbr_clusters[nbr_clusters > 0L]
            if (length(active) > 0L) {
                exact_to_cluster[[k]] <- min(active)
                next
            }
        }
        n_unique <- n_unique + 1L
        ux[[n_unique]] <- ex_x[[k]]
        uy[[n_unique]] <- ex_y[[k]]
        uz[[n_unique]] <- ex_z[[k]]
        exact_to_cluster[[k]] <- n_unique
        rep_cluster[[k]] <- n_unique
    }

    list(
        exact_to_cluster = exact_to_cluster,
        ux = ux[seq_len(n_unique)],
        uy = uy[seq_len(n_unique)],
        uz = uz[seq_len(n_unique)],
        n_unique = n_unique
    )
}

# Check room closure on a cleaned geometry copy using the compatibility profile.
# EnergyPlus removes coincident/collinear vertices before volume calculation;
# checking the uncleaned shell can miss a break exposed by that preprocessing.
# Its second closure pass accepts harmless T-junctions without exported splits.
# This profile-based check is supplemented by actual engine regression runs.
surface__energyplus_unclosed_rooms <- function(
    surface,
    profile = eplus_geom__profile(),
    details = FALSE,
    cleanup_cache = NULL,
    check_engine_tolerance = NULL
) {
    vertex_tolerance <- profile$closure_vertex_distance
    rooms <- unique(surface$ROOM)
    valid_rows <- which(
        surface$TYPE %in% c("Wall", "Floor", "Ceiling", "Roof")
    )
    filtered <- collapse::ss(surface, valid_rows)
    filt_oid <- filtered$OUTPUT_ID
    filt_x <- filtered$POINT_X
    filt_y <- filtered$POINT_Y
    filt_z <- filtered$POINT_Z
    has_plane_cache <- !is.null(cleanup_cache) &&
        !is.null(cleanup_cache$plane_cleaned) &&
        all(c("PLANE", "PART_COUNT") %in% names(filtered))
    if (has_plane_cache) {
        pc_planes <- cleanup_cache$plane_cleaned$planes
        pc_coords <- cleanup_cache$plane_cleaned$coords
        filt_plane <- filtered$PLANE
        filt_part_count <- filtered$PART_COUNT
    }
    oid_cache <- NULL
    coord_cache <- NULL
    if (!is.null(cleanup_cache)) {
        oid_cache <- cleanup_cache$oid
        if (is.null(oid_cache)) {
            oid_cache <- new.env(hash = TRUE, parent = emptyenv())
            cleanup_cache$oid <- oid_cache
        }
        coord_cache <- cleanup_cache$coord
        if (is.null(coord_cache)) {
            coord_cache <- new.env(hash = TRUE, parent = emptyenv())
            cleanup_cache$coord <- coord_cache
        }
    }
    room_row_groups <- list()
    room_group_match <- rep.int(NA_integer_, length(rooms))
    if (nrow(filtered) > 0L) {
        g_room <- collapse::GRP(filtered$ROOM, sort = FALSE)
        room_row_groups <- collapse::gsplit(seq_len(nrow(filtered)), g_room)
        room_group_match <- collapse::fmatch(rooms, g_room$groups[[1L]])
    }

    # Private copies keep source junction vertices available to the later repair.
    # A face that collapses during cleanup must make its room fail this check,
    # rather than disappearing from the room's inventory without a diagnostic.
    room_is_closed <- function(row_idx) {
        if (!length(row_idx)) {
            return(list(
                output_ids = filt_oid[0L],
                points = NULL,
                score = Inf,
                defects = Inf,
                first_defects = Inf,
                strict_closed = FALSE
            ))
        }
        g_oid <- collapse::GRP(filt_oid[row_idx], sort = FALSE)
        output_ids <- g_oid$groups[[1L]]
        n_faces <- length(output_ids)
        face_row_groups <- collapse::gsplit(row_idx, g_oid)
        oid_chr <- as.character(output_ids)
        # Locally cut faces reuse "-L<k>" OUTPUT_IDs across trial cuts and must
        # fall back to coordinate keys; untouched faces use PLANE or OUTPUT_ID.
        is_local <- grepl("-L", oid_chr, fixed = TRUE)
        plane_hits <- rep.int(NA_integer_, n_faces)
        if (has_plane_cache) {
            first_rows <- row_idx[g_oid$group.starts]
            unsplit_idx <- which(!is_local & filt_part_count[first_rows] == 1L)
            if (length(unsplit_idx) > 0L) {
                plane_hits[unsplit_idx] <- collapse::fmatch(
                    filt_plane[first_rows[unsplit_idx]],
                    pc_planes
                )
            }
        }
        faces <- vector("list", n_faces)
        face_nrows <- integer(n_faces)
        for (fi in seq_len(n_faces)) {
            ph <- plane_hits[[fi]]
            if (!is.na(ph)) {
                cleaned <- pc_coords[[ph]]
                faces[[fi]] <- cleaned
                face_nrows[[fi]] <- nrow(cleaned)
                next
            }
            if (!is.null(oid_cache) && !is_local[[fi]]) {
                cached <- oid_cache[[oid_chr[[fi]]]]
                if (!is.null(cached)) {
                    faces[[fi]] <- cached
                    face_nrows[[fi]] <- nrow(cached)
                    next
                }
            }
            f_idx <- face_row_groups[[fi]]
            px <- filt_x[f_idx]
            py <- filt_y[f_idx]
            pz <- filt_z[f_idx]
            key <- NULL
            if (!is.null(coord_cache) && is_local[[fi]]) {
                key <- paste(px, py, pz, sep = "/", collapse = "/")
                cached <- coord_cache[[key]]
                if (!is.null(cached)) {
                    faces[[fi]] <- cached
                    face_nrows[[fi]] <- nrow(cached)
                    next
                }
            }
            coords <- cbind(px, py, pz)
            keep <- surface__simplify_coordinates(coords, profile)
            cleaned <- if (length(keep) > 0L) {
                coords[keep, , drop = FALSE]
            } else {
                matrix(numeric(), nrow = 0L, ncol = 3L)
            }
            if (!is.null(cleanup_cache)) {
                if (!is_local[[fi]]) {
                    oid_cache[[oid_chr[[fi]]]] <- cleaned
                } else {
                    coord_cache[[key]] <- cleaned
                }
            }
            faces[[fi]] <- cleaned
            face_nrows[[fi]] <- nrow(cleaned)
        }
        if (n_faces == 0L || any(face_nrows < 3L)) {
            return(list(
                output_ids = output_ids,
                points = do.call(rbind, faces),
                score = Inf,
                defects = Inf,
                first_defects = Inf,
                strict_closed = FALSE
            ))
        }

        # EnergyPlus keeps the first coordinate in traversal order as the
        # representative of every coordinate-wise 1 cm vertex cluster. Deduplicate
        # exact coordinates in C via collapse::GRP first so tolerance clustering
        # runs only over distinct coordinates while preserving first-appearance
        # order.
        max_vertices <- sum(face_nrows)
        all_coords <- do.call(rbind, faces)
        all_x <- all_coords[, 1L]
        all_y <- all_coords[, 2L]
        all_z <- all_coords[, 3L]
        g_exact <- collapse::GRP(
            list(all_x, all_y, all_z),
            sort = FALSE
        )
        ex_x <- g_exact$groups[[1L]]
        ex_y <- g_exact$groups[[2L]]
        ex_z <- g_exact$groups[[3L]]

        clustered <- surface__cluster_vertices(
            ex_x,
            ex_y,
            ex_z,
            vertex_tolerance
        )
        n_unique <- clustered$n_unique
        all_vidx <- clustered$exact_to_cluster[g_exact$group.id]

        # Pack undirected vertex index pairs into exact double keys (valid up to
        # ~9e7 vertices per room) to avoid per-edge string formatting and splitting.
        stride <- as.double(n_unique) + 1.0
        face_ends <- cumsum(face_nrows)
        face_starts <- face_ends - face_nrows + 1L
        nxt_1 <- seq_len(max_vertices) + 1L
        nxt_1[face_ends] <- face_starts
        first_lo <- pmin(all_vidx, all_vidx[nxt_1])
        first_hi <- pmax(all_vidx, all_vidx[nxt_1])
        first_edge_id <- first_lo + first_hi * stride
        first_sizes <- if (length(first_edge_id)) {
            collapse::GRP(
                first_edge_id,
                sort = FALSE,
                return.groups = FALSE
            )$group.sizes
        } else {
            integer()
        }
        if (length(first_sizes) > 0L && collapse::allv(first_sizes, 2L)) {
            # If every edge already paired on Pass 1 and all distinct vertices
            # are separated by > engine tolerance on at least one axis, Pass 2
            # clustering produces identical vertex indices and closes directly.
            strict_closed <- !is.null(check_engine_tolerance) &&
                !surface__has_close_vertices(
                    ex_x,
                    ex_y,
                    ex_z,
                    check_engine_tolerance
                )
            return(list(
                output_ids = character(),
                points = matrix(numeric(), 0L, 3L),
                score = 0,
                defects = 0,
                first_defects = 0,
                strict_closed = strict_closed
            ))
        }

        ux_vec <- clustered$ux
        uy_vec <- clustered$uy
        uz_vec <- clustered$uz
        unique_vertices <- cbind(ux_vec, uy_vec, uz_vec)
        # Only a failed first pass receives every near-collinear room vertex.
        # This mirrors EnergyPlus's computationally intensive fallback and
        # avoids creating new high-count edges in an already closed shell.
        expanded_indices <- lapply(seq_along(faces), function(face_i) {
            face <- faces[[face_i]]
            f_idx <- all_vidx[seq.int(
                face_starts[[face_i]],
                face_ends[[face_i]]
            )]
            nr <- nrow(face)
            chunks <- vector("list", nr)
            following <- seq_len(nr) %% nr + 1L
            for (index in seq_len(nr)) {
                sx <- face[index, 1L]
                sy <- face[index, 2L]
                sz <- face[index, 3L]
                nxt_i <- following[[index]]
                ex <- face[nxt_i, 1L]
                ey <- face[nxt_i, 2L]
                ez <- face[nxt_i, 3L]
                dir_x <- ex - sx
                dir_y <- ey - sy
                dir_z <- ez - sz
                len_sq <- dir_x * dir_x + dir_y * dir_y + dir_z * dir_z
                edge_length <- sqrt(len_sq)
                if (edge_length <= profile$zero_distance) {
                    next
                }

                dx_s <- ux_vec - sx
                dy_s <- uy_vec - sy
                dz_s <- uz_vec - sz
                dx_e <- ux_vec - ex
                dy_e <- uy_vec - ey
                dz_e <- uz_vec - ez
                not_endpoint <- (abs(dx_s) >= vertex_tolerance |
                    abs(dy_s) >= vertex_tolerance |
                    abs(dz_s) >= vertex_tolerance) &
                    (abs(dx_e) >= vertex_tolerance |
                        abs(dy_e) >= vertex_tolerance |
                        abs(dz_e) >= vertex_tolerance)

                unit_x <- dir_x / edge_length
                unit_y <- dir_y / edge_length
                unit_z <- dir_z / edge_length
                proj <- dx_s * unit_x + dy_s * unit_y + dz_s * unit_z
                perp_x <- dx_s - proj * unit_x
                perp_y <- dy_s - proj * unit_y
                perp_z <- dz_s - proj * unit_z
                line_distance <- sqrt(
                    perp_x * perp_x + perp_y * perp_y + perp_z * perp_z
                )
                between_error <- abs(
                    edge_length -
                        sqrt(dx_s * dx_s + dy_s * dy_s + dz_s * dz_s) -
                        sqrt(dx_e * dx_e + dy_e * dy_e + dz_e * dz_e)
                )
                candidate <- which(
                    not_endpoint &
                        line_distance < vertex_tolerance &
                        between_error < vertex_tolerance
                )
                if (length(candidate) > 0L) {
                    position <- (dx_s[candidate] *
                        dir_x +
                        dy_s[candidate] * dir_y +
                        dz_s[candidate] * dir_z) /
                        len_sq
                    candidate <- candidate[order(position)]
                }
                chunks[[index]] <- c(f_idx[[index]], candidate)
            }
            expanded <- unlist(chunks, use.names = FALSE)
            if (length(expanded) > 1L) {
                expanded[c(TRUE, diff(expanded) != 0L)]
            } else {
                expanded
            }
        })
        exp_lens <- lengths(expanded_indices)
        total_exp <- sum(exp_lens)
        if (total_exp > 0L) {
            exp_flat <- unlist(expanded_indices, use.names = FALSE)
            nz_exp <- exp_lens[exp_lens > 0L]
            exp_ends <- cumsum(nz_exp)
            exp_starts <- exp_ends - nz_exp + 1L
            nxt_2 <- seq_len(total_exp) + 1L
            nxt_2[exp_ends] <- exp_starts
            second_lo <- pmin(exp_flat, exp_flat[nxt_2])
            second_hi <- pmax(exp_flat, exp_flat[nxt_2])
            second_edge_id <- second_lo + second_hi * stride
            second_grp <- collapse::GRP(second_edge_id, sort = FALSE)
            bad_grp_idx <- collapse::whichv(
                second_grp$group.sizes,
                2L,
                invert = TRUE
            )
        } else {
            second_edge_id <- numeric()
            second_grp <- NULL
            bad_grp_idx <- integer()
        }
        # T-junctions accepted by the engine's second pass require no repair.
        # First-pass edge differences are candidates only for a truly open room.
        if (!length(bad_grp_idx)) {
            return(list(
                output_ids = character(),
                points = matrix(numeric(), 0L, 3L),
                score = 0,
                defects = 0,
                first_defects = 0,
                strict_closed = FALSE
            ))
        }
        bad_edge_ids <- second_grp$groups[[1L]][bad_grp_idx]
        bad_starts <- second_grp$group.starts[bad_grp_idx]
        bad_lo <- second_lo[bad_starts]
        bad_hi <- second_hi[bad_starts]

        first_grp <- if (length(first_edge_id)) {
            collapse::GRP(first_edge_id, sort = FALSE)
        }
        first_bad_ids <- if (!is.null(first_grp)) {
            first_grp$groups[[1L]][collapse::whichv(
                first_grp$group.sizes,
                2L,
                invert = TRUE
            )]
        } else {
            numeric()
        }
        first_bad_faces <- logical(length(faces))
        if (length(first_bad_ids) > 0L) {
            is_first_bad_edge <- !is.na(collapse::fmatch(
                first_edge_id,
                first_bad_ids
            ))
            if (any(is_first_bad_edge)) {
                face_of_edge_1 <- rep.int(seq_along(faces), face_nrows)
                first_bad_faces[face_of_edge_1[is_first_bad_edge]] <- TRUE
            }
        }
        bad_faces <- logical(length(expanded_indices))
        is_bad_edge <- !is.na(collapse::fmatch(second_edge_id, bad_edge_ids))
        if (any(is_bad_edge)) {
            face_of_edge_2 <- rep.int(seq_along(expanded_indices), exp_lens)
            bad_faces[face_of_edge_2[is_bad_edge]] <- TRUE
        }
        vertices <- unique(as.vector(rbind(bad_lo, bad_hi)))
        list(
            output_ids = output_ids[bad_faces | first_bad_faces],
            bad_output_ids = output_ids[bad_faces],
            points = unique_vertices[vertices, , drop = FALSE],
            defects = length(bad_edge_ids),
            first_defects = length(first_bad_ids),
            score = 1000 * length(bad_edge_ids) + length(first_bad_ids),
            strict_closed = FALSE
        )
    }

    diagnostic <- lapply(seq_along(rooms), function(i) {
        grp_idx <- room_group_match[[i]]
        if (is.na(grp_idx)) {
            room_is_closed(integer())
        } else {
            room_is_closed(room_row_groups[[grp_idx]])
        }
    })
    failed <- lengths(lapply(diagnostic, `[[`, "output_ids")) > 0L
    if (!details) {
        return(rooms[failed])
    }
    points <- data.table::rbindlist(lapply(which(failed), function(index) {
        coordinate <- diagnostic[[index]]$points
        data.table::data.table(
            ROOM = rooms[[index]],
            POINT_X = coordinate[, 1L],
            POINT_Y = coordinate[, 2L],
            POINT_Z = coordinate[, 3L]
        )
    }))
    out <- list(
        rooms = rooms[failed],
        output_ids = unlist(
            lapply(diagnostic, `[[`, "output_ids"),
            use.names = FALSE
        ),
        bad_output_ids = unlist(
            lapply(diagnostic, `[[`, "bad_output_ids"),
            use.names = FALSE
        ),
        points = points,
        score = sum(vapply(diagnostic, `[[`, numeric(1L), "score")),
        defects = sum(vapply(diagnostic, `[[`, numeric(1L), "defects")),
        first_defects = sum(vapply(
            diagnostic,
            `[[`,
            numeric(1L),
            "first_defects"
        ))
    )
    if (!is.null(check_engine_tolerance)) {
        out$strict_closed_rooms <- rooms[vapply(
            diagnostic,
            `[[`,
            logical(1L),
            "strict_closed"
        )]
    }
    out
}

# Insert zone-local junction coordinates that lie in the interior of a polygon
# edge. This does not detect duplicate polygons; it only gives incident faces
# the same edge segmentation. Candidate points are limited to incident rooms
# and tested with vectorized projection, so the work is O(edges * candidates)
# per middle plane instead of comparing every point in the building.
surface__split_edges <- function(
    surface,
    all_coordinates,
    profile = eplus_geom__profile()
) {
    tolerance <- profile$plane_distance
    distance_tolerance <- profile$coordinate_distance
    surface <- data.table::copy(surface)
    coordinates <- geom__coordinates(surface)
    candidates <- geom__coordinates(all_coordinates)
    output <- vector("list", nrow(surface))

    for (index in seq_len(nrow(surface))) {
        following <- index %% nrow(surface) + 1L
        start <- coordinates[index, ]
        difference <- coordinates[following, ] - start
        length_squared <- sum(difference^2)
        if (length_squared <= tolerance^2) {
            # A repeated source endpoint needs only one copy. This does not
            # move any coordinate or import nearby geometry from another face.
            output[[index]] <- data.table::data.table(
                POINT_X = start[[1L]],
                POINT_Y = start[[2L]],
                POINT_Z = start[[3L]]
            )
            next
        }

        # For edge start A, direction d, and candidate P, the scalar projection
        # t = ((P - A) dot d) / (d dot d) locates P along the infinite edge line.
        # A point is strictly inside the segment when 0 < t < 1.
        rel_x <- candidates[, 1L] - start[[1L]]
        rel_y <- candidates[, 2L] - start[[2L]]
        rel_z <- candidates[, 3L] - start[[3L]]
        position <- (rel_x *
            difference[[1L]] +
            rel_y * difference[[2L]] +
            rel_z * difference[[3L]]) /
            length_squared
        # The residual (P - A) - t*d is the component perpendicular to the
        # edge. Its norm must be within tolerance for P to be collinear.
        proj_x <- rel_x - position * difference[[1L]]
        proj_y <- rel_y - position * difference[[2L]]
        proj_z <- rel_z - position * difference[[3L]]
        edge_length <- sqrt(length_squared)
        # EnergyPlus treats vertices less than 0.01 m apart as coincident. Do
        # not insert a junction that EnergyPlus would immediately collapse back
        # into either endpoint.
        on_segment <- position * edge_length >= distance_tolerance &
            (1.0 - position) * edge_length >= distance_tolerance &
            sqrt(proj_x * proj_x + proj_y * proj_y + proj_z * proj_z) <=
                tolerance
        interior <- which(on_segment)

        value <- data.table::data.table(
            POINT_X = start[[1L]],
            POINT_Y = start[[2L]],
            POINT_Z = start[[3L]]
        )
        if (length(interior) > 0L) {
            order <- interior[order(position[interior])]
            value <- data.table::rbindlist(list(
                value,
                all_coordinates[order]
            ))
        }
        output[[index]] <- value
    }

    output <- data.table::rbindlist(output)
    data.table::set(output, NULL, "POINT_NO", seq_len(nrow(output)) - 1L)
    output
}

# Enumerate valid single diagonals, leaving either resulting polygon concave
# when its consumer permits that. A local closure defect is not a requirement
# to convex-decompose every other corner of the same source face.
# Screens all diagonals on the 2-D projected xy matrix via O(1) prefix-sum
# shoelace areas and vectorized ray/crossing checks, materializing data.table
# slices only for valid cuts.
surface__local_cuts <- function(face, profile) {
    n <- nrow(face)
    if (n < 4L) {
        return(list())
    }
    frame <- geom__polygon_frame(face, profile$normal_magnitude)
    if (!frame$valid) {
        return(list())
    }
    xy <- frame$xy
    x <- xy[, 1L]
    y <- xy[, 2L]
    nxt <- c(seq.int(2L, n), 1L)
    x2 <- x[nxt]
    y2 <- y[nxt]
    edge_dx <- x2 - x
    edge_dy <- y2 - y

    # Build all non-adjacent diagonal index pairs (i < j, excluding (1, n)) in
    # deterministic lexicographical (i, j) order.
    counts <- seq.int(n - 2L, 1L)
    counts[[1L]] <- counts[[1L]] - 1L
    pair_i <- rep.int(seq_len(n - 2L), counts)
    pair_j <- pair_i + sequence(counts) + 1L

    # Prefix-sum 2-D shoelace cross terms yield both sub-polygon 3-D areas in
    # O(1) per diagonal via Area_3D = |Area_2D| / |n_omitted|.
    prefix <- c(0.0, cumsum(x * y2 - x2 * y))
    total_signed <- prefix[[n + 1L]] / 2.0
    omitted <- setdiff(1:3, frame$projection)
    area_scale <- 1.0 / abs(frame$normal[[omitted]])
    s1 <- ((prefix[pair_j] - prefix[pair_i]) +
        (x[pair_j] * y[pair_i] - x[pair_i] * y[pair_j])) /
        2.0
    s2 <- total_signed - s1
    area_first <- abs(s1) * area_scale
    area_second <- abs(s2) * area_scale
    cand_idx <- which(
        area_first > profile$area &
            area_second > profile$area &
            abs(area_first + area_second - frame$area) <= profile$area
    )
    if (!length(cand_idx)) {
        return(list())
    }

    tol_int <- profile$intersection
    edge_seq <- seq_len(n)
    result <- vector("list", length(cand_idx))
    n_valid <- 0L
    for (ci in cand_idx) {
        i <- pair_i[[ci]]
        j <- pair_j[[ci]]
        xi <- x[[i]]
        yi <- y[[i]]
        xj <- x[[j]]
        yj <- y[[j]]
        # Absolute areas alone cannot certify a valid diagonal. Its middle
        # must be inside and it must not cross another boundary segment.
        mx <- (xi + xj) / 2.0
        my <- (yi + yj) / 2.0
        st <- which((y > my) != (y2 > my))
        if (
            !length(st) ||
                (sum(mx < x[st] + (my - y[st]) * edge_dx[st] / edge_dy[st]) %%
                    2L) ==
                    0L
        ) {
            next
        }
        ni <- which(edge_seq != i & edge_seq != j & nxt != i & nxt != j)
        if (length(ni) > 0L) {
            dx <- xj - xi
            dy <- yj - yi
            c1 <- dx * (y[ni] - yi) - dy * (x[ni] - xi)
            c2 <- dx * (y2[ni] - yi) - dy * (x2[ni] - xi)
            cond1 <- c1 * c2 < -tol_int
            if (any(cond1)) {
                ni2 <- ni[cond1]
                edx <- edge_dx[ni2]
                edy <- edge_dy[ni2]
                c3 <- edx * (yi - y[ni2]) - edy * (xi - x[ni2])
                c4 <- edx * (yj - y[ni2]) - edy * (xj - x[ni2])
                if (any(c3 * c4 < -tol_int)) {
                    next
                }
            }
        }
        n_valid <- n_valid + 1L
        result[[n_valid]] <- list(
            collapse::ss(face, seq.int(i, j)),
            collapse::ss(face, c(seq.int(j, n), seq_len(i)))
        )
    }
    if (n_valid > 0L) result[seq_len(n_valid)] else list()
}

# Apply the same local cut to an explicit reciprocal pair, keeping all source
# identity, room, construction and boundary fields. New names affect only this
# pair; no neighbouring or coplanar source faces are merged or reassigned.
surface__apply_local_cut <- function(surface, id, parts) {
    base <- surface[surface$OUTPUT_ID == id, ]
    name <- base$NAME[[1L]]
    peer_name <- base$BOUNDARY_OBJECT[[1L]]
    paired <- base$BOUNDARY[[1L]] == "Surface" &&
        !is.na(peer_name) &&
        peer_name != name
    ids <- id
    if (paired) {
        ids <- c(ids, unique(surface$OUTPUT_ID[surface$NAME == peer_name]))
    }
    result <- list(surface[!surface$OUTPUT_ID %in% ids, ])
    coordinate_columns <- geom__coordinate_columns()
    for (member_id in ids) {
        member <- surface[surface$OUTPUT_ID == member_id, ]
        metadata <- member[
            1L,
            setdiff(names(member), coordinate_columns),
            with = FALSE
        ]
        for (k in seq_along(parts)) {
            geometry <- data.table::copy(parts[[k]][,
                coordinate_columns,
                with = FALSE
            ])
            data.table::set(
                geometry,
                j = "POINT_NO",
                value = seq_len(nrow(geometry)) - 1L
            )
            value <- data.table::copy(metadata)
            data.table::set(
                value,
                j = "OUTPUT_ID",
                value = paste0(member_id, "-L", k)
            )
            data.table::set(
                value,
                j = "NAME",
                value = paste0(member$NAME[[1L]], " [Local ", k, "]")
            )
            if (member$BOUNDARY[[1L]] == "Surface") {
                boundary <- if (paired) {
                    member$BOUNDARY_OBJECT[[1L]]
                } else {
                    member$NAME[[1L]]
                }
                data.table::set(
                    value,
                    j = "BOUNDARY_OBJECT",
                    value = paste0(boundary, " [Local ", k, "]")
                )
            }
            result[[length(result) + 1L]] <- cbind(
                value[rep(1L, nrow(geometry))],
                geometry
            )
        }
    }
    value <- data.table::rbindlist(result, fill = TRUE)
    data.table::setorderv(value, c("ID", "OUTPUT_ID", "POINT_NO"))
    # PART drives opening-to-host references; all pieces of one source face
    # receive fresh deterministic numbers after a cut.
    if (nrow(value) > 0L) {
        g_id <- collapse::GRP(value$ID, sort = FALSE)
        out_run <- data.table::rleid(value$OUTPUT_ID)
        part <- out_run -
            collapse::ffirst(out_run, g_id, na.rm = FALSE, TRA = "fill") +
            1L
        part_count <- collapse::fndistinct(
            part,
            g_id,
            na.rm = FALSE,
            TRA = "fill"
        )
    } else {
        part <- integer()
        part_count <- integer()
    }
    data.table::set(value, NULL, "PART", part)
    data.table::set(value, NULL, "PART_COUNT", part_count)
    # Flatten labels after successive local cuts. A recursive cut history must
    # not create unbounded EnergyPlus names; reciprocal references follow the
    # explicit old-to-new object mapping rather than string substitution.
    affected <- unique(surface$ID[surface$OUTPUT_ID %in% ids])
    renamed <- unique(
        value[
            value$ID %in% affected,
            c("OUTPUT_ID", "NAME", "ID", "PART"),
            with = FALSE
        ],
        by = "OUTPUT_ID"
    )
    base_names <- unique(
        surface[
            surface$ID %in% affected,
            c("ID", "ORIGINAL_NAME"),
            with = FALSE
        ],
        by = "ID"
    )
    names_new <- paste0(
        base_names$ORIGINAL_NAME[collapse::fmatch(renamed$ID, base_names$ID)],
        " [Local ",
        renamed$PART,
        "]"
    )
    object_index <- collapse::fmatch(value$NAME, renamed$NAME)
    rows <- collapse::whichNA(object_index, invert = TRUE)
    data.table::set(
        value,
        i = rows,
        j = "NAME",
        value = names_new[object_index[rows]]
    )
    peer_index <- collapse::fmatch(value$BOUNDARY_OBJECT, renamed$NAME)
    rows <- collapse::whichNA(peer_index, invert = TRUE)
    data.table::set(
        value,
        i = rows,
        j = "BOUNDARY_OBJECT",
        value = names_new[peer_index[rows]]
    )
    value
}

# Check each source opening against proposed host pieces before accepting a
# local cut. The real opening converter subsequently enforces the same area
# invariant; this avoids selecting a repair known to discard part of a window.
surface__cut_preserves_openings <- function(parts, window, profile) {
    all(vapply(
        unique(window$OPENING_ID),
        function(id) {
            original <- window[window$OPENING_ID == id, ]
            areas <- vapply(
                parts,
                function(part) {
                    clipped <- tryCatch(
                        geom__clip_polygon(original, part, profile),
                        error = function(e) NULL
                    )
                    if (is.null(clipped)) 0 else geom__polygon_area(clipped)
                },
                numeric(1L)
            )
            area <- geom__polygon_area(original)
            abs(sum(areas) - area) <= max(profile$area, area * 1e-8)
        },
        logical(1L)
    ))
}

# Once the complete shared-room graph closes, remove provisional cuts again.
# Whole source planes have priority; then rewind each accepted local operation.
# A cut is retained only when its removal would reintroduce a closure defect.
surface__restore_local_cuts <- function(
    value,
    original,
    history,
    profile,
    cleanup_cache
) {
    if (!length(history)) {
        return(value)
    }
    # Only planes touched by accepted local cuts can have fewer pieces in
    # original than in value; avoid scanning untouched planes across the model.
    affected_planes <- collapse::funique(unlist(
        lapply(history, function(item) item$PLANE[[1L]]),
        use.names = FALSE
    ))
    affected_rows <- collapse::whichNA(
        collapse::fmatch(original$PLANE, affected_planes),
        invert = TRUE
    )
    original_affected <- collapse::ss(original, affected_rows)
    g_orig <- collapse::GRP(original_affected$PLANE, sort = FALSE)
    orig_row_groups <- collapse::gsplit(
        seq_len(nrow(original_affected)),
        g_orig
    )
    roles <- original_affected$TYPE[g_orig$group.starts]
    priority <- collapse::fmatch(roles, c("Roof", "Floor", "Ceiling", "Wall"))
    replacements <- c(
        lapply(orig_row_groups[order(priority)], function(idx) {
            collapse::ss(original_affected, idx)
        }),
        rev(history)
    )
    for (replacement in replacements) {
        plane <- replacement$PLANE[[1L]]
        plane_rows <- collapse::whichv(value$PLANE, plane)
        current <- collapse::ss(value, plane_rows)
        if (
            collapse::fnunique(replacement$OUTPUT_ID) >=
                collapse::fnunique(current$OUTPUT_ID)
        ) {
            next
        }
        other_rows <- collapse::whichv(value$PLANE, plane, invert = TRUE)
        candidate <- data.table::rbindlist(
            list(collapse::ss(value, other_rows), replacement),
            fill = TRUE
        )
        rooms <- collapse::funique(current$ROOM)
        room_rows <- collapse::whichNA(
            collapse::fmatch(candidate$ROOM, rooms),
            invert = TRUE
        )
        if (
            !length(surface__energyplus_unclosed_rooms(
                collapse::ss(candidate, room_rows),
                profile,
                cleanup_cache = cleanup_cache
            ))
        ) {
            value <- candidate
        }
    }
    data.table::setorderv(value, c("ID", "OUTPUT_ID", "POINT_NO"))
    value
}

# Repair only actual cleanup-induced source-shell defects. Running every trial
# at source tolerance prevents an unrelated engine-tolerance warning from
# pulling a closed room into the repair when another room genuinely fails.
surface__repair_source_edges <- function(
    surface,
    window,
    profile,
    cleanup_cache = NULL,
    engine_tolerance = NULL
) {
    value <- data.table::copy(surface)
    # Cache only identical XYZ polygons within this call; trial cuts cannot
    # reuse a different polygon, and the cache never escapes to the caller.
    if (is.null(cleanup_cache)) {
        cleanup_cache <- new.env(hash = TRUE, parent = emptyenv())
    }
    settled <- character()
    max_iter <- 64L
    history <- vector("list", max_iter)
    n_history <- 0L
    for (iteration in seq_len(max_iter)) {
        diagnostic <- surface__energyplus_unclosed_rooms(
            value,
            profile,
            details = TRUE,
            cleanup_cache = cleanup_cache,
            check_engine_tolerance = engine_tolerance
        )
        if (!length(diagnostic$rooms)) {
            used_history <- if (n_history > 0L) {
                history[seq_len(n_history)]
            } else {
                list()
            }
            repaired <- surface__restore_local_cuts(
                value,
                surface,
                used_history,
                profile,
                cleanup_cache
            )
            if (!is.null(engine_tolerance)) {
                strict_rooms <- diagnostic$strict_closed_rooms
                if (n_history > 0L && length(strict_rooms) > 0L) {
                    touched_rooms <- collapse::funique(unlist(
                        lapply(used_history, function(item) item$ROOM),
                        use.names = FALSE
                    ))
                    strict_rooms <- setdiff(strict_rooms, touched_rooms)
                }
                cleanup_cache$strict_closed_rooms <- strict_rooms
            }
            return(repaired)
        }
        objects <- unique(
            value[
                value$OUTPUT_ID %in% diagnostic$output_ids,
                c("OUTPUT_ID", "NAME", "TYPE", "PLANE"),
                with = FALSE
            ],
            by = "OUTPUT_ID"
        )
        objects <- objects[
            order(
                # Repair final-pass failing edges before considering harmless
                # first-pass T-junctions elsewhere in the same room.
                !objects$OUTPUT_ID %in% diagnostic$bad_output_ids,
                collapse::fmatch(
                    objects$TYPE,
                    c("Floor", "Ceiling", "Wall", "Roof")
                ),
                objects$PLANE %in% window$PLANE
            ),
        ]
        accepted <- FALSE
        for (id in objects$OUTPUT_ID) {
            face <- collapse::ss(value, collapse::whichv(value$OUTPUT_ID, id))
            # Unchanged rooms are already closed. Recheck only the failed
            # rooms and the actual reciprocal neighbour affected by this cut.
            peer_name <- face$BOUNDARY_OBJECT[[1L]]
            peer_rooms <- if (!is.na(peer_name)) {
                value$ROOM[collapse::whichv(value$NAME, peer_name)]
            } else {
                character()
            }
            active_rooms <- collapse::funique(c(diagnostic$rooms, peer_rooms))
            active_value <- collapse::ss(
                value,
                collapse::whichNA(
                    collapse::fmatch(value$ROOM, active_rooms),
                    invert = TRUE
                )
            )
            # Reintroduce exact boundary junctions only on the candidate face.
            # These are source points, not projected or nearby replacement XYZs.
            room_points <- collapse::funique(collapse::ss(
                active_value,
                j = c("POINT_X", "POINT_Y", "POINT_Z")
            ))
            split <- surface__split_edges(face, room_points, profile)
            choices <- surface__local_cuts(split, profile)
            avoid <- if (nrow(window) > 0L) {
                collapse::ss(
                    window,
                    collapse::whichv(window$PLANE, face$PLANE[[1L]])
                )
            } else {
                window[0L]
            }
            has_junction <- nrow(split) > nrow(face) ||
                any(surface__redundant_vertices(split, profile))
            if (has_junction && geom__polygon_is_convex(split, profile$angle)) {
                # A near-collinear junction can be missed by every diagonal
                # between existing vertices. A planar interior fan is another
                # exact representation; it is accepted only if closure improves.
                center <- colMeans(geom__coordinates(split))
                fan <- lapply(seq_len(nrow(split)), function(k) {
                    triangle <- data.table::copy(split[c(
                        k,
                        k,
                        k %% nrow(split) + 1L
                    )])
                    for (axis in seq_along(center)) {
                        data.table::set(
                            triangle,
                            i = 1L,
                            j = c("POINT_X", "POINT_Y", "POINT_Z")[[axis]],
                            value = center[[axis]]
                        )
                    }
                    triangle
                })
                representable <- vapply(
                    fan,
                    function(triangle) {
                        xyz <- geom__coordinates(triangle)
                        geom__polygon_area(triangle) > profile$area &&
                            all(
                                sqrt(rowSums((xyz - xyz[c(2L, 3L, 1L), ])^2)) >=
                                    profile$coordinate_distance
                            )
                    },
                    logical(1L)
                )
                if (all(representable)) {
                    choices[[length(choices) + 1L]] <- fan
                }
            }
            if (nrow(avoid) && has_junction) {
                fallback <- surface__triangulate_polygon(split, avoid, profile)
                choices[[length(choices) + 1L]] <- lapply(
                    unique(fallback$PART),
                    function(part) fallback[fallback$PART == part, ]
                )
            }
            untouched_parts <- if (nrow(avoid) > 0L) {
                untouched_rows <- which(
                    active_value$ID == face$ID[[1L]] &
                        active_value$OUTPUT_ID != id
                )
                if (length(untouched_rows) > 0L) {
                    untouched <- collapse::ss(active_value, untouched_rows)
                    split(untouched, untouched$OUTPUT_ID)
                } else {
                    list()
                }
            } else {
                list()
            }
            for (parts in choices) {
                # A necessary wall repair must also preserve its openings.
                # Check the complete source-side partition: other host pieces
                # still carry their original share of a crossing opening.
                if (
                    nrow(avoid) &&
                        !surface__cut_preserves_openings(
                            c(parts, untouched_parts),
                            avoid,
                            profile
                        )
                ) {
                    next
                }
                # Evaluate trial cuts on the affected-room subset only; commit
                # to the full building table only when a cut is accepted.
                trial_active <- surface__apply_local_cut(
                    active_value,
                    id,
                    parts
                )
                check <- surface__energyplus_unclosed_rooms(
                    trial_active,
                    profile,
                    details = TRUE,
                    cleanup_cache = cleanup_cache
                )
                resolved <- setdiff(diagnostic$rooms, check$rooms)
                # Refining a shared slab may expose its neighbour's latent
                # cleanup defect. Permit that dependency only when it closes
                # an original failing room and never reopens a settled room.
                transfers_to_peer <- length(resolved) > 0L &&
                    !any(check$rooms %in% settled) &&
                    all(check$rooms %in% active_rooms)
                improves <- check$defects < diagnostic$defects ||
                    (check$defects == diagnostic$defects &&
                        check$first_defects < diagnostic$first_defects)
                if (
                    !any(check$rooms %in% settled) &&
                        (improves || transfers_to_peer)
                ) {
                    n_history <- n_history + 1L
                    history[[n_history]] <- data.table::copy(collapse::ss(
                        value,
                        collapse::whichv(value$PLANE, face$PLANE[[1L]])
                    ))
                    value <- surface__apply_local_cut(value, id, parts)
                    settled <- unique(c(settled, resolved))
                    accepted <- TRUE
                    break
                }
            }
            if (accepted) break
        }
        if (!accepted) break
    }
    remaining <- surface__energyplus_unclosed_rooms(
        value,
        profile,
        cleanup_cache = cleanup_cache
    )
    if (length(remaining)) {
        stop(
            sprintf(
                "Could not preserve a closed EnergyPlus shell for DeST room(s): %s.",
                paste(remaining, collapse = ", ")
            ),
            call. = FALSE
        )
    }
    value
}

# Preserve cleaned source shells and report wider engine-tolerance ambiguities.
# Only a real source-tolerance failure is allowed to trigger local subdivision.
surface__repair_local_edges <- function(
    surface,
    window,
    profile,
    cleanup_cache = NULL
) {
    # Engine volume diagnostics use a much wider tolerance than source polygon
    # arithmetic. Nearby distinct edges can be counted more than twice in that
    # fallback even when the cleaned source shell is closed. Splitting whole
    # rooms to suppress this diagnostic would change valid source discretization.
    source_profile <- profile
    source_profile$closure_vertex_distance <- profile$plane_distance
    # Polygon simplification depends on coordinate/angle/normal tolerances, not
    # closure_vertex_distance, so both passes safely share one cleanup cache.
    if (is.null(cleanup_cache)) {
        cleanup_cache <- new.env(hash = TRUE, parent = emptyenv())
    }
    cleanup_cache$strict_closed_rooms <- NULL
    value <- surface__repair_source_edges(
        surface,
        window,
        source_profile,
        cleanup_cache = cleanup_cache,
        engine_tolerance = profile$closure_vertex_distance
    )
    # Skip Pass 2 re-evaluation on rooms already certified closed on Pass 1
    # with minimum inter-vertex L_inf separation > closure_vertex_distance.
    certified <- cleanup_cache$strict_closed_rooms
    if (length(certified) > 0L) {
        check_rows <- collapse::whichNA(
            collapse::fmatch(value$ROOM, certified)
        )
        engine_open <- if (length(check_rows) > 0L) {
            surface__energyplus_unclosed_rooms(
                collapse::ss(value, check_rows),
                profile,
                cleanup_cache = cleanup_cache
            )
        } else {
            character()
        }
    } else {
        engine_open <- surface__energyplus_unclosed_rooms(
            value,
            profile,
            cleanup_cache = cleanup_cache
        )
    }
    if (length(engine_open)) {
        warn(
            sprintf(
                paste0(
                    "Room shell(s) %s close at the source geometry tolerance ",
                    "but fail the EnergyPlus 1 cm closure diagnostic. ",
                    "Source outlines are preserved; inspect native geometry ",
                    "diagnostics for near-coincident edges."
                ),
                paste(engine_open, collapse = ", ")
            ),
            class = "destep_geometry_closure_tolerance",
            rooms = engine_open,
            source_tolerance_m = profile$plane_distance,
            engine_tolerance_m = profile$closure_vertex_distance
        )
    }
    value
}
