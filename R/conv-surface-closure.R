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
    # axis, so no pair can lie within tol <= 1e-4.
    if (
        tol <= 1e-4 &&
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
    check_engine_tolerance = NULL,
    per_room = FALSE,
    include_points = TRUE,
    simplify = TRUE
) {
    vertex_tolerance <- profile$closure_vertex_distance
    rooms <- collapse::funique(surface$ROOM)
    valid_rows <- which(
        surface$TYPE %in% EP_HEAT_TRANSFER_SURFACE_TYPES
    )
    filtered <- collapse::ss(surface, valid_rows)
    filt_oid <- filtered$OUTPUT_ID
    filt_x <- filtered$POINT_X
    filt_y <- filtered$POINT_Y
    filt_z <- filtered$POINT_Z
    has_plane_cache <- isTRUE(simplify) &&
        !is.null(cleanup_cache) &&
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
    if (isTRUE(simplify) && !is.null(cleanup_cache)) {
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
            cleaned <- if (isTRUE(simplify)) {
                keep <- surface__simplify_coordinates(coords, profile)
                if (length(keep) > 0L) {
                    coords[keep, , drop = FALSE]
                } else {
                    matrix(numeric(), nrow = 0L, ncol = 3L)
                }
            } else {
                coords
            }
            if (isTRUE(simplify) && !is.null(cleanup_cache)) {
                if (!is_local[[fi]]) {
                    oid_cache[[oid_chr[[fi]]]] <- cleaned
                } else {
                    coord_cache[[key]] <- cleaned
                }
            }
            faces[[fi]] <- cleaned
            face_nrows[[fi]] <- nrow(cleaned)
        }
        max_vertices <- sum(face_nrows)
        if (n_faces == 0L || any(face_nrows < 3L)) {
            pts_mat <- if (n_faces == 0L) {
                NULL
            } else {
                mat <- matrix(0.0, nrow = max_vertices, ncol = 3L)
                if (max_vertices > 0L) {
                    f_ends <- cumsum(face_nrows)
                    f_starts <- f_ends - face_nrows + 1L
                    for (fi in seq_len(n_faces)) {
                        nr <- face_nrows[[fi]]
                        if (nr > 0L) {
                            mat[seq.int(f_starts[[fi]], f_ends[[fi]]), ] <-
                                faces[[fi]]
                        }
                    }
                }
                mat
            }
            return(list(
                output_ids = output_ids,
                points = pts_mat,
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
        # order. Assemble flat XYZ vectors directly without do.call(rbind, ...).
        face_ends <- cumsum(face_nrows)
        face_starts <- face_ends - face_nrows + 1L
        all_x <- numeric(max_vertices)
        all_y <- numeric(max_vertices)
        all_z <- numeric(max_vertices)
        for (fi in seq_len(n_faces)) {
            nr <- face_nrows[[fi]]
            if (nr > 0L) {
                f_mat <- faces[[fi]]
                rng <- seq.int(face_starts[[fi]], face_ends[[fi]])
                all_x[rng] <- f_mat[, 1L]
                all_y[rng] <- f_mat[, 2L]
                all_z[rng] <- f_mat[, 3L]
            }
        }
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
        # Any vertex satisfying line_distance < tol and between_error < tol
        # lies within 1.5 * tol of the edge AABB on every axis; pad by 2 * tol
        # for a conservative pre-filter before projection/distance math.
        aabb_pad <- 2.0 * vertex_tolerance
        ex_all <- all_x[nxt_1]
        ey_all <- all_y[nxt_1]
        ez_all <- all_z[nxt_1]
        dir_x_all <- ex_all - all_x
        dir_y_all <- ey_all - all_y
        dir_z_all <- ez_all - all_z
        len_sq_all <- dir_x_all *
            dir_x_all +
            dir_y_all * dir_y_all +
            dir_z_all * dir_z_all
        edge_len_all <- sqrt(len_sq_all)
        e_x_lo <- pmin(all_x, ex_all) - aabb_pad
        e_x_hi <- pmax(all_x, ex_all) + aabb_pad
        e_y_lo <- pmin(all_y, ey_all) - aabb_pad
        e_y_hi <- pmax(all_y, ey_all) + aabb_pad
        e_z_lo <- pmin(all_z, ez_all) - aabb_pad
        e_z_hi <- pmax(all_z, ez_all) + aabb_pad
        v_nxt_all <- all_vidx[nxt_1]
        zero_dist <- profile$zero_distance

        expanded_indices <- vector("list", n_faces)
        for (face_i in seq_len(n_faces)) {
            f_start <- face_starts[[face_i]]
            f_end <- face_ends[[face_i]]
            nr <- face_nrows[[face_i]]
            f_rng <- seq.int(f_start, f_end)
            fx <- all_x[f_rng]
            fy <- all_y[f_rng]
            fz <- all_z[f_rng]
            # Narrow room vertices axis-by-axis to the padded face AABB so
            # axis-aligned walls/slabs discard most room vertices immediately.
            face_cand <- which(
                ux_vec >= min(fx) - aabb_pad & ux_vec <= max(fx) + aabb_pad
            )
            if (length(face_cand) > 0L) {
                fy_lo <- min(fy) - aabb_pad
                fy_hi <- max(fy) + aabb_pad
                f_uy_0 <- uy_vec[face_cand]
                face_cand <- face_cand[f_uy_0 >= fy_lo & f_uy_0 <= fy_hi]
            }
            if (length(face_cand) > 0L) {
                fz_lo <- min(fz) - aabb_pad
                fz_hi <- max(fz) + aabb_pad
                f_uz_0 <- uz_vec[face_cand]
                face_cand <- face_cand[f_uz_0 >= fz_lo & f_uz_0 <= fz_hi]
            }
            n_fc <- length(face_cand)
            if (n_fc > 0L) {
                f_ux <- ux_vec[face_cand]
                f_uy <- uy_vec[face_cand]
                f_uz <- uz_vec[face_cand]
            }

            chunks <- vector("list", nr)
            for (k in seq_len(nr)) {
                g_i <- f_start + k - 1L
                edge_length <- edge_len_all[[g_i]]
                if (edge_length <= zero_dist) {
                    next
                }
                v_s <- all_vidx[[g_i]]
                if (n_fc <= 2L) {
                    # The two endpoints' own cluster reps are always inside the
                    # face AABB and fail `not_endpoint`, so <= 2 face candidates
                    # can contain an interior point only if one is neither endpoint.
                    v_e <- v_nxt_all[[g_i]]
                    if (
                        n_fc == 0L || all(face_cand == v_s | face_cand == v_e)
                    ) {
                        chunks[[k]] <- v_s
                        next
                    }
                }
                v_e <- v_nxt_all[[g_i]]
                ec <- which(
                    face_cand != v_s &
                        face_cand != v_e &
                        f_ux >= e_x_lo[[g_i]] &
                        f_ux <= e_x_hi[[g_i]] &
                        f_uy >= e_y_lo[[g_i]] &
                        f_uy <= e_y_hi[[g_i]] &
                        f_uz >= e_z_lo[[g_i]] &
                        f_uz <= e_z_hi[[g_i]]
                )
                if (!length(ec)) {
                    chunks[[k]] <- v_s
                    next
                }

                sx <- all_x[[g_i]]
                sy <- all_y[[g_i]]
                sz <- all_z[[g_i]]
                ex <- ex_all[[g_i]]
                ey <- ey_all[[g_i]]
                ez <- ez_all[[g_i]]
                dx_s <- f_ux[ec] - sx
                dy_s <- f_uy[ec] - sy
                dz_s <- f_uz[ec] - sz
                dx_e <- f_ux[ec] - ex
                dy_e <- f_uy[ec] - ey
                dz_e <- f_uz[ec] - ez
                not_endpoint <- (abs(dx_s) >= vertex_tolerance |
                    abs(dy_s) >= vertex_tolerance |
                    abs(dz_s) >= vertex_tolerance) &
                    (abs(dx_e) >= vertex_tolerance |
                        abs(dy_e) >= vertex_tolerance |
                        abs(dz_e) >= vertex_tolerance)

                dir_x <- dir_x_all[[g_i]]
                dir_y <- dir_y_all[[g_i]]
                dir_z <- dir_z_all[[g_i]]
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
                hits <- which(
                    not_endpoint &
                        line_distance < vertex_tolerance &
                        between_error < vertex_tolerance
                )
                if (length(hits) > 0L) {
                    candidate <- face_cand[ec[hits]]
                    position <- (dx_s[hits] *
                        dir_x +
                        dy_s[hits] * dir_y +
                        dz_s[hits] * dir_z) /
                        len_sq_all[[g_i]]
                    candidate <- candidate[order(position)]
                    chunks[[k]] <- c(v_s, candidate)
                } else {
                    chunks[[k]] <- v_s
                }
            }
            expanded <- unlist(chunks, use.names = FALSE)
            expanded_indices[[face_i]] <- if (length(expanded) > 1L) {
                expanded[c(TRUE, diff(expanded) != 0L)]
            } else {
                expanded
            }
        }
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
    points <- if (isTRUE(include_points)) {
        data.table::rbindlist(lapply(which(failed), function(index) {
            coordinate <- diagnostic[[index]]$points
            data.table::data.table(
                ROOM = rooms[[index]],
                POINT_X = coordinate[, 1L],
                POINT_Y = coordinate[, 2L],
                POINT_Z = coordinate[, 3L]
            )
        }))
    } else {
        NULL
    }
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
    if (isTRUE(per_room)) {
        out$room_names <- rooms
        out$by_room <- diagnostic
    }
    out
}

# Match each new endpoint to a complete chain of incident edges. Distances
# along the source edge define the common subdivision. Keep both outlines in
# their own planes, even when CAD endpoints only agree per coordinate.
surface__shared_junctions <- function(outline, hits, shell, profile) {
    neighbours <- shell$neighbours
    raw <- shell$raw
    if (!nrow(neighbours)) {
        return(NULL)
    }
    tol <- profile$source_closure_distance
    exact <- profile$plane_distance
    xyz <- geom__coordinates(outline)
    edge <- xyz[c(2:nrow(xyz), 1L), ] - xyz
    span <- sqrt(rowSums(edge^2))
    unit <- edge / span
    other <- geom__coordinates(neighbours)
    # Each part is a separate ring, including previously accepted cuts.
    rings <- collapse::GRP(
        list(neighbours$PLANE, neighbours$PART),
        sort = FALSE
    )
    ends <- rings$group.starts + rings$group.sizes - 1L
    following <- seq_len(nrow(other)) + 1L
    following[ends] <- rings$group.starts
    pending <- vector("list", nrow(hits))
    for (j in seq_len(nrow(hits))) {
        hit <- hits[j, ]
        delta <- -sweep(xyz, 2L, hit)
        # A chord ending at another reflex adds no edge junction.
        if (any(rowSums(delta^2) <= exact^2)) {
            next
        }
        distance <- rowSums(delta * unit)
        i <- which(
            distance > 0 &
                distance < span &
                rowSums((delta - distance * unit)^2) <= exact^2
        )
        if (length(i) != 1L) {
            return(NULL)
        }

        # Clip collinear intervals to the hit edge. Each open subsegment
        # needs exactly one neighbour, even if a long edge spans several faces.
        dir <- unit[i, ]
        rel <- sweep(other, 2L, xyz[i, ])
        along <- as.vector(rel %*% dir)
        on_line <- rowSums(abs(rel - tcrossprod(along, dir)) >= tol) == 0L
        lo <- pmax(0, pmin(along, along[following]))
        hi <- pmin(span[i], pmax(along, along[following]))
        rows <- which(on_line & on_line[following] & hi - lo > exact)
        rows <- rows[order(lo[rows])]
        if (
            !length(rows) ||
                any(abs(c(lo[rows], span[i]) - c(0, hi[rows])) >= tol)
        ) {
            return(NULL)
        }

        # Include straight source vertices removed by cleanup, but only on
        # the corresponding edges. Never snap a nearby room point to a cut.
        planes <- c(outline$PLANE[1L], neighbours$PLANE[rows])
        vertices <- rbind(
            geom__coordinates(collapse::ss(raw, which(raw$PLANE %in% planes))),
            other[c(rows, following[rows]), , drop = FALSE],
            hits
        )
        offset <- sweep(vertices, 2L, hit)
        step <- as.vector(offset %*% dir)
        short <- abs(step) > exact & abs(step) < profile$coordinate_distance
        if (
            any(
                short &
                    rowSums(abs(offset - tcrossprod(step, dir)) >= tol) == 0L
            )
        ) {
            return(NULL)
        }

        # The closure pass measures perpendicular distance to the line in
        # 3-D. At a missed T, interpolate on the neighbour's actual edge.
        k <- rows[
            lo[rows] + exact < distance[i] & hi[rows] - exact > distance[i]
        ]
        if (!length(k)) {
            next
        }
        if (length(k) != 1L) {
            return(NULL)
        }
        end <- following[k]
        t <- (distance[i] - along[k]) / (along[end] - along[k])
        point <- other[k, ] + t * (other[end, ] - other[k, ])
        if (sum((point - hit)^2) >= tol^2) {
            pending[[j]] <- data.table::data.table(
                PLANE = neighbours$PLANE[k],
                POINT_X = point[1L],
                POINT_Y = point[2L],
                POINT_Z = point[3L]
            )
        }
    }
    data.table::rbindlist(pending)
}

# Continue a junction across a rectangular neighbour in its own plane.
# The ring starts at the new junction, followed by the four old corners.
# Interpolate on the opposite edge without shifting either source outline.
surface__perpendicular_cut <- function(ring, profile) {
    if (nrow(ring) != 5L) {
        return(NULL)
    }
    edges <- surface__orthogonal_edges(ring[-1L, ], profile)
    if (is.null(edges)) {
        return(NULL)
    }
    along <- edges$unit[4L, ]
    opposite <- ring[4L, ] - ring[3L, ]
    fraction <- sum((ring[1L, ] - ring[3L, ]) * along) / sum(opposite * along)
    if (fraction <= 0 || fraction >= 1) {
        return(NULL)
    }
    hit <- ring[3L, ] + fraction * opposite
    list(rbind(ring[1:3, ], hit), rbind(hit, ring[c(4L, 5L, 1L), ]))
}

# Make missed junctions survive collinear cleanup. Both room sides use one
# middle-plane partition, including any new points on the opposite edge.
surface__sync_junctions <- function(face, junctions, profile, straight) {
    if (
        !collapse::allv(face$PART, 1L) ||
            !geom__polygon_is_convex(face, profile$angle)
    ) {
        return(NULL)
    }
    parts <- vector("list", nrow(junctions) + 1L)
    exits <- if (straight) matrix(0, nrow(junctions), 3L)
    # Fix traversal before choosing diagonals so reversing the slab ring
    # cannot swap the paired part names.
    parts[[1L]] <- geom__canonicalize_polygon(face, profile$normal_magnitude)
    exact <- profile
    exact$source_closure_distance <- profile$plane_distance
    for (j in seq_len(nrow(junctions))) {
        point <- collapse::ss(junctions, j)
        for (i in seq_len(j)) {
            split <- surface__split_edges(parts[[i]], point, exact)
            if (nrow(split) > nrow(parts[[i]])) break
        }
        if (nrow(split) != nrow(parts[[i]]) + 1L) {
            return(NULL)
        }

        # Rotate to the junction so both strategies share the same winding.
        xyz <- geom__coordinates(split)
        d2 <- rowSums(sweep(xyz, 2L, geom__coordinates(point)[1L, ])^2)
        n <- nrow(split)
        idx <- (which.min(d2) + seq_len(n) - 2L) %% n + 1L
        if (straight) {
            pair <- surface__perpendicular_cut(xyz[idx, ], profile)
            if (is.null(pair)) {
                return(NULL)
            }
            exits[j, ] <- pair[[2L]][1L, ]
        } else {
            # The shortest diagonal to an existing corner introduces no
            # further boundary vertices on a non-rectangular or blocked face.
            corners <- idx[3:(n - 1L)]
            best <- corners[order(
                d2[corners],
                xyz[corners, 1L],
                xyz[corners, 2L],
                xyz[corners, 3L]
            )][1L]
            k <- match(best, idx)
            pair <- list(xyz[idx[1:k], ], xyz[idx[c(k:n, 1L)], ])
        }
        # Recheck both children in 3-D. An almost planar parent can
        # otherwise hide a warped or degenerate sliver.
        frames <- lapply(pair, geom__polygon_frame, profile$normal_magnitude)
        valid <- vapply(
            frames,
            function(frame) {
                frame$valid &&
                    frame$area > profile$area &&
                    frame$planarity_error <= profile$planarity_distance &&
                    (!straight ||
                        !is.null(surface__orthogonal_edges(
                            frame$coordinates,
                            profile
                        ))) &&
                    !any(surface__redundant_vertices(
                        frame$coordinates,
                        profile
                    ))
            },
            logical(1L)
        )
        if (!all(valid)) {
            return(NULL)
        }
        area <- frames[[1L]]$area + frames[[2L]]$area
        if (abs(area - geom__polygon_area(parts[[i]])) > profile$area) {
            return(NULL)
        }
        parts[[i]] <- pair[[1L]]
        parts[[j + 1L]] <- pair[[2L]]
    }
    pieces <- data.table::rbindlist(lapply(seq_along(parts), function(i) {
        part <- parts[[i]]
        data.table::data.table(
            PLANE = face$PLANE[1L],
            POINT_NO = seq_len(nrow(part)) - 1L,
            POINT_X = part[, 1L],
            POINT_Y = part[, 2L],
            POINT_Z = part[, 3L],
            PART = i
        )
    }))
    list(parts = pieces, exits = exits)
}

# Materialize a private trial for all rooms on either side of a changed plane.
# This also checks the previously accepted partitions in those rooms.
surface__rectangle_trial <- function(shell, changes) {
    trial <- collapse::join(
        shell$metadata,
        data.table::rbindlist(
            list(shell$neighbours, changes),
            use.names = TRUE
        ),
        on = "PLANE",
        how = "inner",
        multiple = TRUE,
        verbose = 0L
    )
    data.table::setorderv(trial, c("ID", "PART", "POINT_NO"))
    data.table::set(
        trial,
        j = "OUTPUT_ID",
        value = sprintf("%s-%d", trial$ID, trial$PART)
    )
    trial
}

# Try complete wall-aligned partitions before ordinary decomposition. Keep
# compatible T-junctions virtual. Commit all affected planes together only
# after the source and engine closure passes succeed in every touched room.
surface__closed_rectangles <- function(
    point,
    source,
    metadata,
    frames,
    eligible,
    profile,
    protected
) {
    idx <- which(frames$planes %in% eligible)
    candidates <- lapply(
        frames$frames[idx],
        surface__rectangular_partitions,
        profile = profile
    )
    keep <- lengths(candidates) > 0L
    if (!any(keep)) {
        return(data.table::data.table())
    }
    planes <- frames$planes[idx[keep]]
    candidates <- candidates[keep]
    # Include the far side of each incident plane for shared slab/wall trials.
    rooms <- metadata$ROOM[metadata$PLANE %in% planes]
    adjacent <- metadata$PLANE[metadata$ROOM %in% rooms]
    touched <- metadata$ROOM[metadata$PLANE %in% adjacent]
    metadata <- collapse::ss(
        metadata,
        which(metadata$ROOM %in% touched),
        c("ID", "ROOM", "TYPE", "PLANE")
    )
    by_plane <- split(
        collapse::ss(point, which(point$PLANE %in% metadata$PLANE)),
        by = "PLANE"
    )
    rows <- which(source$ROOM %in% touched)
    raw_by_room <- split(
        collapse::ss(
            source,
            rows,
            c("ROOM", "PLANE", "POINT_X", "POINT_Y", "POINT_Z")
        ),
        by = "ROOM"
    )
    source_profile <- profile
    source_profile$closure_vertex_distance <- profile$source_closure_distance
    # Reuse the same neighbours for coverage and both closure passes.
    # Only a physical split requires gathering the other room as well.
    shell_for <- function(
        changed,
        rooms = unique(metadata$ROOM[metadata$PLANE %in% changed])
    ) {
        local <- collapse::ss(metadata, which(metadata$ROOM %in% rooms))
        adjacent <- setdiff(local$PLANE, changed)
        list(
            metadata = local,
            neighbours = data.table::rbindlist(
                by_plane[as.character(adjacent)],
                use.names = TRUE
            ),
            raw = data.table::rbindlist(raw_by_room[as.character(rooms)])
        )
    }
    # Each new point on the opposite edge must be a harmless T in
    # every incident room. Never propagate a split to a second neighbour.
    sync_plane <- function(hits, rooms, prefer_straight) {
        neighbour <- hits$PLANE[1L]
        face <- by_plane[[as.character(neighbour)]]
        incident <- unique(metadata$ROOM[metadata$PLANE == neighbour])
        compatible <- function(points, room) {
            other <- surface__shared_junctions(
                face,
                points,
                shell_for(neighbour, room),
                profile
            )
            !is.null(other) && !nrow(other)
        }
        for (room in setdiff(incident, rooms)) {
            if (!compatible(geom__coordinates(hits), room)) return(NULL)
        }
        if (prefer_straight) {
            direct <- surface__sync_junctions(face, hits, profile, TRUE)
            if (
                !is.null(direct) &&
                    all(vapply(
                        incident,
                        function(room) compatible(direct$exits, room),
                        logical(1L)
                    ))
            ) {
                return(direct)
            }
        }
        surface__sync_junctions(face, hits, profile, FALSE)
    }

    # A failed closure pass discards all provisional edges. Retry the
    # original wall cut with existing corners before changing direction.
    sync_trial <- function(parts, junctions, rooms) {
        by_neighbour <- split(junctions, by = "PLANE")
        touched <- shell_for(c(parts$PLANE, junctions$PLANE))
        for (prefer_straight in c(TRUE, FALSE)) {
            synced <- lapply(
                by_neighbour,
                sync_plane,
                rooms = rooms,
                prefer_straight = prefer_straight
            )
            if (any(lengths(synced) == 0L)) {
                return(NULL)
            }
            changes <- data.table::rbindlist(
                c(list(parts), lapply(synced, "[[", "parts")),
                use.names = TRUE
            )
            trial <- surface__rectangle_trial(touched, changes)
            if (
                !length(surface__energyplus_unclosed_rooms(
                    trial,
                    source_profile
                )) &&
                    !length(surface__energyplus_unclosed_rooms(trial, profile))
            ) {
                return(changes)
            }
            if (!any(lengths(lapply(synced, "[[", "exits")))) break
        }
        NULL
    }
    accepted <- vector("list", length(planes))
    for (i in seq_along(planes)) {
        plane <- planes[[i]]
        shell <- shell_for(plane)
        for (cut in candidates[[i]]) {
            junctions <- surface__shared_junctions(
                by_plane[[as.character(plane)]],
                cut$hits,
                shell,
                profile
            )
            if (is.null(junctions)) {
                next
            }
            parts <- data.table::data.table(
                PLANE = plane,
                POINT_NO = rep(0:3, cut$count),
                POINT_X = cut$xyz[, 1L],
                POINT_Y = cut$xyz[, 2L],
                POINT_Z = cut$xyz[, 3L],
                PART = rep(seq_len(cut$count), each = 4L)
            )
            trial <- surface__rectangle_trial(shell, parts)
            if (
                length(surface__energyplus_unclosed_rooms(
                    trial,
                    source_profile
                ))
            ) {
                if (!nrow(junctions) || any(junctions$PLANE %in% protected)) {
                    next
                }
                parts <- sync_trial(parts, junctions, shell$metadata$ROOM)
                if (is.null(parts)) next
            } else if (
                length(surface__energyplus_unclosed_rooms(trial, profile))
            ) {
                next
            }
            accepted[[i]] <- parts
            updates <- split(parts, by = "PLANE")
            by_plane[names(updates)] <- updates
            break
        }
    }
    data.table::rbindlist(accepted)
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
    source_tol <- if (!is.null(profile$source_closure_distance)) {
        profile$source_closure_distance
    } else {
        profile$plane_distance
    }
    tolerance <- min(profile$closure_vertex_distance, source_tol)
    distance_tolerance <- profile$coordinate_distance
    coordinates <- geom__coordinates(surface)
    nr <- nrow(coordinates)
    if (nr == 0L) {
        return(data.table::data.table(
            POINT_X = numeric(),
            POINT_Y = numeric(),
            POINT_Z = numeric(),
            POINT_NO = integer()
        ))
    }
    candidates <- geom__coordinates(all_coordinates)
    cx <- candidates[, 1L]
    cy <- candidates[, 2L]
    cz <- candidates[, 3L]
    has_cand <- length(cx) > 0L
    aabb_pad <- 2.0 * tolerance
    tol_sq <- tolerance * tolerance

    sx_all <- coordinates[, 1L]
    sy_all <- coordinates[, 2L]
    sz_all <- coordinates[, 3L]
    following <- seq_len(nr) %% nr + 1L
    out_x <- vector("list", nr)
    out_y <- vector("list", nr)
    out_z <- vector("list", nr)

    for (index in seq_len(nr)) {
        nxt <- following[[index]]
        sx <- sx_all[[index]]
        sy <- sy_all[[index]]
        sz <- sz_all[[index]]
        ex <- sx_all[[nxt]]
        ey <- sy_all[[nxt]]
        ez <- sz_all[[nxt]]
        dx <- ex - sx
        dy <- ey - sy
        dz <- ez - sz
        length_squared <- dx * dx + dy * dy + dz * dz
        if (length_squared <= tol_sq || !has_cand) {
            # A repeated source endpoint needs only one copy. This does not
            # move any coordinate or import nearby geometry from another face.
            out_x[[index]] <- sx
            out_y[[index]] <- sy
            out_z[[index]] <- sz
            next
        }

        # Filter candidates to the padded edge AABB before projecting.
        ex_lo <- (if (sx < ex) sx else ex) - aabb_pad
        ex_hi <- (if (sx > ex) sx else ex) + aabb_pad
        ey_lo <- (if (sy < ey) sy else ey) - aabb_pad
        ey_hi <- (if (sy > ey) sy else ey) + aabb_pad
        ez_lo <- (if (sz < ez) sz else ez) - aabb_pad
        ez_hi <- (if (sz > ez) sz else ez) + aabb_pad
        cand_idx <- which(
            cx >= ex_lo &
                cx <= ex_hi &
                cy >= ey_lo &
                cy <= ey_hi &
                cz >= ez_lo &
                cz <= ez_hi
        )
        if (!length(cand_idx)) {
            out_x[[index]] <- sx
            out_y[[index]] <- sy
            out_z[[index]] <- sz
            next
        }

        # For edge start A, direction d, and candidate P, the scalar projection
        # t = ((P - A) dot d) / (d dot d) locates P along the infinite edge line.
        # A point is strictly inside the segment when 0 < t < 1.
        rel_x <- cx[cand_idx] - sx
        rel_y <- cy[cand_idx] - sy
        rel_z <- cz[cand_idx] - sz
        position <- (rel_x * dx + rel_y * dy + rel_z * dz) / length_squared
        # The residual (P - A) - t*d is the component perpendicular to the
        # edge. Its norm must be within tolerance for P to be collinear.
        proj_x <- rel_x - position * dx
        proj_y <- rel_y - position * dy
        proj_z <- rel_z - position * dz
        edge_length <- sqrt(length_squared)
        # EnergyPlus treats vertices less than 0.01 m apart as coincident. Do
        # not insert a junction that EnergyPlus would immediately collapse back
        # into either endpoint.
        hits <- which(
            position * edge_length >= distance_tolerance &
                (1.0 - position) * edge_length >= distance_tolerance &
                sqrt(proj_x * proj_x + proj_y * proj_y + proj_z * proj_z) <=
                    tolerance
        )
        if (length(hits) > 0L) {
            ord <- hits[order(position[hits])]
            ins <- cand_idx[ord]
            out_x[[index]] <- c(sx, cx[ins])
            out_y[[index]] <- c(sy, cy[ins])
            out_z[[index]] <- c(sz, cz[ins])
        } else {
            out_x[[index]] <- sx
            out_y[[index]] <- sy
            out_z[[index]] <- sz
        }
    }

    px <- unlist(out_x, use.names = FALSE)
    data.table::data.table(
        POINT_X = px,
        POINT_Y = unlist(out_y, use.names = FALSE),
        POINT_Z = unlist(out_z, use.names = FALSE),
        POINT_NO = seq_along(px) - 1L
    )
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

# Build a lightweight geometry-only trial table for 1-2 touched rooms by
# splicing proposed cut parts in place of the 1-2 cut OUTPUT_IDs. Avoids full
# metadata copying, PART/PART_COUNT renumbering, NAME flattening, and sorting
# on rejected trial cuts.
surface__apply_trial_cut <- function(untouched_geom, member_meta, parts) {
    n_members <- nrow(member_meta)
    n_parts <- length(parts)
    part_nrows <- vapply(parts, nrow, integer(1L))
    part_total <- sum(part_nrows)
    total_new <- n_members * part_total

    part_x <- numeric(part_total)
    part_y <- numeric(part_total)
    part_z <- numeric(part_total)
    p_ends <- cumsum(part_nrows)
    p_starts <- p_ends - part_nrows + 1L
    for (k in seq_len(n_parts)) {
        nr <- part_nrows[[k]]
        if (nr > 0L) {
            rng <- seq.int(p_starts[[k]], p_ends[[k]])
            pk <- parts[[k]]
            part_x[rng] <- pk$POINT_X
            part_y[rng] <- pk$POINT_Y
            part_z[rng] <- pk$POINT_Z
        }
    }

    oid_vec <- character(total_new)
    room_vec <- vector(typeof(member_meta$ROOM), total_new)
    type_vec <- vector(typeof(member_meta$TYPE), total_new)
    has_plane <- "PLANE" %in% names(untouched_geom)
    if (has_plane) {
        plane_vec <- vector(typeof(member_meta$PLANE), total_new)
        part_count_vec <- rep.int(n_parts, total_new)
    }
    pos <- 0L
    for (m in seq_len(n_members)) {
        m_oid <- member_meta$OUTPUT_ID[[m]]
        m_room <- member_meta$ROOM[[m]]
        m_type <- member_meta$TYPE[[m]]
        m_plane <- if (has_plane) member_meta$PLANE[[m]] else NULL
        m_oids <- paste0(m_oid, "-L", seq_len(n_parts))
        m_rng <- seq.int(pos + 1L, pos + part_total)
        oid_vec[m_rng] <- rep.int(m_oids, part_nrows)
        room_vec[m_rng] <- m_room
        type_vec[m_rng] <- m_type
        if (has_plane) {
            plane_vec[m_rng] <- m_plane
        }
        pos <- pos + part_total
    }

    new_dt <- if (has_plane) {
        data.table::data.table(
            ROOM = room_vec,
            TYPE = type_vec,
            OUTPUT_ID = oid_vec,
            PLANE = plane_vec,
            PART_COUNT = part_count_vec,
            POINT_X = rep.int(part_x, n_members),
            POINT_Y = rep.int(part_y, n_members),
            POINT_Z = rep.int(part_z, n_members)
        )
    } else {
        data.table::data.table(
            ROOM = room_vec,
            TYPE = type_vec,
            OUTPUT_ID = oid_vec,
            POINT_X = rep.int(part_x, n_members),
            POINT_Y = rep.int(part_y, n_members),
            POINT_Z = rep.int(part_z, n_members)
        )
    }
    data.table::rbindlist(list(untouched_geom, new_dt), use.names = TRUE)
}

# Apply the same local cut to an explicit reciprocal pair, keeping all source
# identity, room, construction and boundary fields. New names affect only this
# pair; no neighbouring or coplanar source faces are merged or reassigned.
surface__apply_local_cut <- function(surface, id, parts) {
    base_rows <- collapse::whichv(surface$OUTPUT_ID, id)
    base <- collapse::ss(surface, base_rows)
    name <- base$NAME[[1L]]
    peer_name <- base$BOUNDARY_OBJECT[[1L]]
    paired <- base$BOUNDARY[[1L]] == "Surface" &&
        !is.na(peer_name) &&
        peer_name != name
    ids <- id
    if (paired) {
        peer_rows <- collapse::whichv(surface$NAME, peer_name)
        ids <- c(ids, collapse::funique(surface$OUTPUT_ID[peer_rows]))
    }
    id_mask <- !is.na(collapse::fmatch(surface$OUTPUT_ID, ids))
    affected <- collapse::funique(surface$ID[id_mask])
    aff_mask <- !is.na(collapse::fmatch(surface$ID, affected))
    aff_surface <- collapse::ss(surface, collapse::whichv(aff_mask, TRUE))
    unaff_surface <- collapse::ss(surface, collapse::whichv(aff_mask, FALSE))

    coordinate_columns <- geom__coordinate_columns()
    meta_cols <- setdiff(names(aff_surface), coordinate_columns)
    aff_keep <- collapse::whichNA(collapse::fmatch(aff_surface$OUTPUT_ID, ids))
    n_parts <- length(parts)
    aff_chunks <- vector("list", 1L + length(ids) * n_parts)
    aff_chunks[[1L]] <- collapse::ss(aff_surface, aff_keep)
    slot <- 1L
    for (member_id in ids) {
        member_rows <- collapse::whichv(aff_surface$OUTPUT_ID, member_id)
        member <- collapse::ss(aff_surface, member_rows)
        metadata <- collapse::ss(member, 1L, meta_cols)
        member_name <- member$NAME[[1L]]
        member_boundary <- member$BOUNDARY[[1L]]
        member_peer <- member$BOUNDARY_OBJECT[[1L]]
        for (k in seq_len(n_parts)) {
            pk <- parts[[k]]
            nr <- nrow(pk)
            row_dt <- collapse::ss(metadata, rep.int(1L, nr))
            data.table::setalloccol(row_dt)
            data.table::set(
                row_dt,
                NULL,
                "OUTPUT_ID",
                rep.int(paste0(member_id, "-L", k), nr)
            )
            data.table::set(
                row_dt,
                NULL,
                "NAME",
                rep.int(paste0(member_name, " [Local ", k, "]"), nr)
            )
            if (member_boundary == "Surface") {
                boundary <- if (paired) member_peer else member_name
                data.table::set(
                    row_dt,
                    NULL,
                    "BOUNDARY_OBJECT",
                    rep.int(paste0(boundary, " [Local ", k, "]"), nr)
                )
            }
            data.table::set(row_dt, NULL, "POINT_NO", seq_len(nr) - 1L)
            data.table::set(row_dt, NULL, "POINT_X", pk$POINT_X)
            data.table::set(row_dt, NULL, "POINT_Y", pk$POINT_Y)
            data.table::set(row_dt, NULL, "POINT_Z", pk$POINT_Z)
            slot <- slot + 1L
            aff_chunks[[slot]] <- row_dt
        }
    }
    aff_value <- data.table::rbindlist(
        aff_chunks,
        use.names = TRUE,
        fill = TRUE
    )
    data.table::setorderv(aff_value, c("ID", "OUTPUT_ID", "POINT_NO"))

    has_part_cols <- all(c("PART", "PART_COUNT") %in% names(surface))
    if (has_part_cols) {
        # PART drives opening-to-host references; recompute only for affected
        # source IDs rather than re-grouping the entire building table.
        if (nrow(aff_value) > 0L) {
            g_id <- collapse::GRP(aff_value$ID, sort = FALSE)
            out_run <- data.table::rleid(aff_value$OUTPUT_ID)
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
        data.table::set(aff_value, NULL, "PART", part)
        data.table::set(aff_value, NULL, "PART_COUNT", part_count)
    }

    # Flatten labels after successive local cuts. A recursive cut history must
    # not create unbounded EnergyPlus names; reciprocal references follow the
    # explicit old-to-new object mapping rather than string substitution.
    value <- data.table::rbindlist(
        list(unaff_surface, aff_value),
        use.names = TRUE,
        fill = TRUE
    )
    data.table::setorderv(value, c("ID", "OUTPUT_ID", "POINT_NO"))
    if (!has_part_cols) {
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
        aff_value <- collapse::ss(
            value,
            collapse::whichNA(
                collapse::fmatch(value$ID, affected),
                invert = TRUE
            )
        )
    }

    g_ren <- collapse::GRP(aff_value$OUTPUT_ID, sort = FALSE)
    ren_starts <- g_ren$group.starts
    ren_name <- aff_value$NAME[ren_starts]
    ren_id <- aff_value$ID[ren_starts]
    ren_part <- aff_value$PART[ren_starts]

    g_base <- collapse::GRP(aff_surface$ID, sort = FALSE)
    base_ids <- g_base$groups[[1L]]
    base_orig <- aff_surface$ORIGINAL_NAME[g_base$group.starts]
    names_new <- paste0(
        base_orig[collapse::fmatch(ren_id, base_ids)],
        " [Local ",
        ren_part,
        "]"
    )
    object_index <- collapse::fmatch(value$NAME, ren_name)
    rows <- collapse::whichNA(object_index, invert = TRUE)
    if (length(rows) > 0L) {
        data.table::set(
            value,
            i = rows,
            j = "NAME",
            value = names_new[object_index[rows]]
        )
    }
    peer_index <- collapse::fmatch(value$BOUNDARY_OBJECT, ren_name)
    rows <- collapse::whichNA(peer_index, invert = TRUE)
    if (length(rows) > 0L) {
        data.table::set(
            value,
            i = rows,
            j = "BOUNDARY_OBJECT",
            value = names_new[peer_index[rows]]
        )
    }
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
        # Evaluate closure strictly on the 1-2 rooms touching `plane`; only copy
        # and update the full building table when the restore is accepted.
        rooms <- collapse::funique(c(current$ROOM, replacement$ROOM))
        room_rows <- collapse::whichNA(
            collapse::fmatch(value$ROOM, rooms),
            invert = TRUE
        )
        room_other_rows <- room_rows[value$PLANE[room_rows] != plane]
        room_candidate <- data.table::rbindlist(
            list(collapse::ss(value, room_other_rows), replacement),
            use.names = TRUE,
            fill = TRUE
        )
        if (
            !length(surface__energyplus_unclosed_rooms(
                room_candidate,
                profile,
                cleanup_cache = cleanup_cache
            ))
        ) {
            other_rows <- collapse::whichv(value$PLANE, plane, invert = TRUE)
            value <- data.table::rbindlist(
                list(collapse::ss(value, other_rows), replacement),
                use.names = TRUE,
                fill = TRUE
            )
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
    engine_tolerance = NULL,
    sliver_adjusted_rooms = character(),
    raw_surface = NULL
) {
    value <- data.table::copy(surface)
    # Cache only identical XYZ polygons within this call; trial cuts cannot
    # reuse a different polygon, and the cache never escapes to the caller.
    if (is.null(cleanup_cache)) {
        cleanup_cache <- new.env(hash = TRUE, parent = emptyenv())
    }
    cleanup_cache$source_unclosed_rooms <- data.table::data.table(
        room = character(),
        defects_source = integer(),
        defects_engine = integer()
    )
    # Check the entire building once up front, then maintain per-room closure
    # diagnostics incrementally by updating only the 1-2 rooms touched by each
    # accepted local cut.
    init_diag <- surface__energyplus_unclosed_rooms(
        value,
        profile,
        details = TRUE,
        cleanup_cache = cleanup_cache,
        check_engine_tolerance = engine_tolerance,
        per_room = TRUE,
        include_points = FALSE
    )
    all_rooms <- init_diag$room_names
    room_diag <- init_diag$by_room
    room_failed <- lengths(lapply(room_diag, `[[`, "output_ids")) > 0L
    initial_strict_closed <- init_diag$strict_closed_rooms

    # Rooms whose only source-tolerance gap comes from an omitted sub-cm sliver
    # or simplified sub-cm notch close cleanly at EnergyPlus's 0.01 m tolerance.
    # Only those explicit sliver_adjusted_rooms are checked at 0.01 m here.
    if (!is.null(engine_tolerance) && length(sliver_adjusted_rooms) > 0L) {
        cand_sliver <- intersect(all_rooms[room_failed], sliver_adjusted_rooms)
        if (length(cand_sliver) > 0L) {
            eng_profile <- profile
            eng_profile$closure_vertex_distance <- engine_tolerance
            check_rows <- collapse::whichNA(
                collapse::fmatch(value$ROOM, cand_sliver),
                invert = TRUE
            )
            still_open_eng <- if (length(check_rows) > 0L) {
                surface__energyplus_unclosed_rooms(
                    collapse::ss(value, check_rows),
                    eng_profile,
                    cleanup_cache = cleanup_cache
                )
            } else {
                character()
            }
            welded <- setdiff(cand_sliver, still_open_eng)
            if (length(welded) > 0L) {
                welded_slots <- collapse::fmatch(welded, all_rooms)
                for (ws in welded_slots) {
                    room_diag[[ws]] <- list(
                        output_ids = character(),
                        bad_output_ids = character(),
                        points = matrix(numeric(), 0L, 3L),
                        score = 0,
                        defects = 0,
                        first_defects = 0,
                        strict_closed = TRUE
                    )
                }
                room_failed[welded_slots] <- FALSE
                initial_strict_closed <- unique(c(
                    initial_strict_closed,
                    welded
                ))
            }
        }
    }

    # Rooms that already fail 0.01 m closure on unsimplified source geometry are
    # pre-existing DeST CAD shell defects, not converter-induced breaks. Retain
    # their source geometry untouched with an explicit diagnostic rather than
    # burning local-cut iterations or aborting conversion.
    if (
        any(room_failed) && !is.null(raw_surface) && !is.null(engine_tolerance)
    ) {
        cand_raw <- all_rooms[room_failed]
        raw_rows <- collapse::whichNA(
            collapse::fmatch(raw_surface$ROOM, cand_raw),
            invert = TRUE
        )
        if (length(raw_rows) > 0L) {
            eng_profile <- profile
            eng_profile$closure_vertex_distance <- engine_tolerance
            raw_diag <- surface__energyplus_unclosed_rooms(
                collapse::ss(raw_surface, raw_rows),
                eng_profile,
                details = TRUE,
                per_room = TRUE,
                include_points = FALSE,
                simplify = FALSE
            )
            src_open <- raw_diag$rooms
            if (length(src_open) > 0L) {
                open_slots <- collapse::fmatch(src_open, all_rooms)
                raw_slots <- collapse::fmatch(src_open, raw_diag$room_names)
                def_src <- vapply(
                    open_slots,
                    function(s) as.integer(room_diag[[s]]$defects),
                    integer(1L)
                )
                def_eng <- vapply(
                    raw_slots,
                    function(s) as.integer(raw_diag$by_room[[s]]$defects),
                    integer(1L)
                )
                cleanup_cache$source_unclosed_rooms <- data.table::data.table(
                    room = as.character(src_open),
                    defects_source = def_src,
                    defects_engine = def_eng
                )
                for (ws in open_slots) {
                    room_diag[[ws]] <- list(
                        output_ids = character(),
                        bad_output_ids = character(),
                        points = matrix(numeric(), 0L, 3L),
                        score = 0,
                        defects = 0,
                        first_defects = 0,
                        strict_closed = TRUE
                    )
                }
                room_failed[open_slots] <- FALSE
                initial_strict_closed <- unique(c(
                    initial_strict_closed,
                    src_open
                ))
            }
        }
    }

    has_plane_cols <- all(c("PLANE", "PART_COUNT") %in% names(value))
    geom_cols <- if (has_plane_cols) {
        c(
            "ROOM",
            "TYPE",
            "OUTPUT_ID",
            "PLANE",
            "PART_COUNT",
            "POINT_X",
            "POINT_Y",
            "POINT_Z"
        )
    } else {
        c("ROOM", "TYPE", "OUTPUT_ID", "POINT_X", "POINT_Y", "POINT_Z")
    }
    win_planes <- if (nrow(window) > 0L) {
        collapse::funique(window$PLANE)
    } else {
        window$PLANE[0L]
    }
    win_by_plane <- if (nrow(window) > 0L) {
        g_win <- collapse::GRP(window$PLANE, sort = FALSE)
        list(
            planes = g_win$groups[[1L]],
            rows = collapse::gsplit(seq_len(nrow(window)), g_win)
        )
    } else {
        NULL
    }
    empty_window <- window[0L]

    settled <- character()
    max_iter <- 64L
    history <- vector("list", max_iter)
    n_history <- 0L
    for (iteration in seq_len(max_iter)) {
        failed_idx <- which(room_failed)
        if (!length(failed_idx)) {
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
                strict_rooms <- initial_strict_closed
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
        diag_output_ids <- unlist(
            lapply(room_diag[failed_idx], `[[`, "output_ids"),
            use.names = FALSE
        )
        diag_bad_output_ids <- unlist(
            lapply(room_diag[failed_idx], `[[`, "bad_output_ids"),
            use.names = FALSE
        )

        # Index faces and rooms once per iteration rather than scanning `value`
        # inside the candidate-face loop.
        g_oid <- collapse::GRP(value$OUTPUT_ID, sort = FALSE)
        oid_ids <- g_oid$groups[[1L]]
        oid_starts <- g_oid$group.starts
        oid_rows <- collapse::gsplit(seq_len(nrow(value)), g_oid)
        face_names <- value$NAME[oid_starts]
        face_rooms <- value$ROOM[oid_starts]
        face_types <- value$TYPE[oid_starts]
        face_planes <- value$PLANE[oid_starts]

        g_room <- collapse::GRP(value$ROOM, sort = FALSE)
        room_grp_names <- g_room$groups[[1L]]
        room_rows_list <- collapse::gsplit(seq_len(nrow(value)), g_room)

        obj_slots <- collapse::whichNA(
            collapse::fmatch(oid_ids, diag_output_ids),
            invert = TRUE
        )
        obj_oids <- oid_ids[obj_slots]
        obj_ord <- order(
            # Repair final-pass failing edges before considering harmless
            # first-pass T-junctions elsewhere in the same room.
            is.na(collapse::fmatch(obj_oids, diag_bad_output_ids)),
            collapse::fmatch(
                face_types[obj_slots],
                c("Floor", "Ceiling", "Wall", "Roof")
            ),
            !is.na(collapse::fmatch(face_planes[obj_slots], win_planes))
        )
        ordered_slots <- obj_slots[obj_ord]

        accepted <- FALSE
        for (o_slot in ordered_slots) {
            id <- oid_ids[[o_slot]]
            face <- collapse::ss(value, oid_rows[[o_slot]])
            face_room <- face$ROOM[[1L]]
            face_name <- face$NAME[[1L]]
            peer_name <- face$BOUNDARY_OBJECT[[1L]]
            paired <- face$BOUNDARY[[1L]] == "Surface" &&
                !is.na(peer_name) &&
                peer_name != face_name
            peer_slots <- if (!is.na(peer_name)) {
                collapse::whichv(face_names, peer_name)
            } else {
                integer()
            }
            peer_rooms <- if (length(peer_slots) > 0L) {
                face_rooms[peer_slots]
            } else {
                character()
            }
            # Restrict trial evaluation strictly to the 1-2 rooms touched by
            # this candidate cut (face's own room plus its reciprocal peer).
            touched_rooms <- collapse::funique(c(face_room, peer_rooms))
            touched_grp <- collapse::fmatch(touched_rooms, room_grp_names)
            touched_grp <- collapse::na_rm(touched_grp)
            touched_row_idx <- unlist(
                room_rows_list[touched_grp],
                use.names = FALSE
            )
            touched_value <- collapse::ss(value, touched_row_idx)
            touched_slots <- collapse::fmatch(touched_rooms, all_rooms)
            old_touched_defects <- sum(vapply(
                room_diag[touched_slots],
                `[[`,
                numeric(1L),
                "defects"
            ))
            old_touched_first_defects <- sum(vapply(
                room_diag[touched_slots],
                `[[`,
                numeric(1L),
                "first_defects"
            ))
            old_touched_failed <- touched_rooms[room_failed[touched_slots]]

            # Reintroduce exact boundary junctions only on the candidate face.
            # These are source points, not projected or nearby replacement XYZs.
            room_points <- collapse::funique(collapse::ss(
                touched_value,
                j = c("POINT_X", "POINT_Y", "POINT_Z")
            ))
            split <- surface__split_edges(face, room_points, profile)
            choices <- surface__local_cuts(split, profile)
            avoid <- if (!is.null(win_by_plane)) {
                w_slot <- collapse::fmatch(
                    face$PLANE[[1L]],
                    win_by_plane$planes
                )
                if (is.na(w_slot)) {
                    empty_window
                } else {
                    collapse::ss(window, win_by_plane$rows[[w_slot]])
                }
            } else {
                empty_window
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
            if (!length(choices)) {
                next
            }
            untouched_parts <- if (nrow(avoid) > 0L) {
                untouched_rows <- which(
                    touched_value$ID == face$ID[[1L]] &
                        touched_value$OUTPUT_ID != id
                )
                if (length(untouched_rows) > 0L) {
                    untouched <- collapse::ss(touched_value, untouched_rows)
                    split(untouched, untouched$OUTPUT_ID)
                } else {
                    list()
                }
            } else {
                list()
            }

            # Prepare invariant trial-cut geometry once for all choices of `id`.
            cut_ids <- if (paired && length(peer_slots) > 0L) {
                c(id, oid_ids[peer_slots])
            } else {
                id
            }
            touched_geom <- collapse::ss(touched_value, j = geom_cols)
            cut_mask <- !is.na(collapse::fmatch(
                touched_geom$OUTPUT_ID,
                cut_ids
            ))
            untouched_geom <- collapse::ss(
                touched_geom,
                collapse::whichv(cut_mask, FALSE)
            )
            member_first <- collapse::fmatch(cut_ids, touched_geom$OUTPUT_ID)
            member_meta <- collapse::ss(
                touched_geom,
                member_first,
                if (has_plane_cols) {
                    c("OUTPUT_ID", "ROOM", "TYPE", "PLANE")
                } else {
                    c("OUTPUT_ID", "ROOM", "TYPE")
                }
            )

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
                # Evaluate trial cuts on the lightweight 1-2 room subset only;
                # commit to the full building table only when a cut is accepted.
                trial_touched <- surface__apply_trial_cut(
                    untouched_geom,
                    member_meta,
                    parts
                )
                check_touched <- surface__energyplus_unclosed_rooms(
                    trial_touched,
                    profile,
                    details = TRUE,
                    cleanup_cache = cleanup_cache,
                    per_room = TRUE,
                    include_points = FALSE
                )
                resolved <- setdiff(old_touched_failed, check_touched$rooms)
                reopens_settled <- any(check_touched$rooms %in% settled)
                # Refining a shared slab may expose its neighbour's latent
                # cleanup defect. Permit that dependency only when it closes
                # an original failing room and never reopens a settled room.
                transfers_to_peer <- length(resolved) > 0L && !reopens_settled
                improves <- check_touched$defects < old_touched_defects ||
                    (check_touched$defects == old_touched_defects &&
                        check_touched$first_defects < old_touched_first_defects)
                if (!reopens_settled && (improves || transfers_to_peer)) {
                    n_history <- n_history + 1L
                    history[[n_history]] <- data.table::copy(collapse::ss(
                        value,
                        collapse::whichv(value$PLANE, face$PLANE[[1L]])
                    ))
                    value <- surface__apply_local_cut(value, id, parts)
                    upd_slots <- collapse::fmatch(
                        check_touched$room_names,
                        all_rooms
                    )
                    for (ui in seq_along(upd_slots)) {
                        slot <- upd_slots[[ui]]
                        d_room <- check_touched$by_room[[ui]]
                        room_diag[[slot]] <- d_room
                        room_failed[[slot]] <- length(d_room$output_ids) > 0L
                    }
                    settled <- unique(c(settled, resolved))
                    accepted <- TRUE
                    break
                }
            }
            if (accepted) break
        }
        if (!accepted) break
    }
    remaining <- all_rooms[room_failed]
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
    cleanup_cache = NULL,
    sliver_adjusted_rooms = character(),
    raw_surface = NULL
) {
    # Engine volume diagnostics use a much wider tolerance than source polygon
    # arithmetic. Nearby distinct edges can be counted more than twice in that
    # fallback even when the cleaned source shell is closed. Splitting whole
    # rooms to suppress this diagnostic would change valid source discretization.
    source_tol <- if (!is.null(profile$source_closure_distance)) {
        profile$source_closure_distance
    } else {
        profile$plane_distance
    }
    source_profile <- profile
    source_profile$closure_vertex_distance <- source_tol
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
        engine_tolerance = profile$closure_vertex_distance,
        sliver_adjusted_rooms = sliver_adjusted_rooms,
        raw_surface = raw_surface
    )
    src_unclosed <- cleanup_cache$source_unclosed_rooms
    if (!is.null(src_unclosed) && nrow(src_unclosed) > 0L) {
        warn(
            sprintf(
                paste0(
                    "Room shell(s) %s are already unclosed at the EnergyPlus ",
                    "0.01 m tolerance in the source DeST database. Source ",
                    "outlines and ROOM.VOLUME are preserved; see ",
                    "destep_audit(idf)$surface_geometry_repairs$unclosed_source_rooms."
                ),
                paste(src_unclosed$room, collapse = ", ")
            ),
            class = "destep_source_unclosed_shell",
            rooms = data.table::copy(src_unclosed)
        )
    }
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
    if (!is.null(src_unclosed) && nrow(src_unclosed) > 0L) {
        engine_open <- setdiff(engine_open, src_unclosed$room)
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
            source_tolerance_m = source_tol,
            engine_tolerance_m = profile$closure_vertex_distance
        )
    }
    value
}
