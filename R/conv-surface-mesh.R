# Check room closure on a cleaned geometry copy using the compatibility profile.
# EnergyPlus removes coincident/collinear vertices before volume calculation;
# checking the uncleaned shell can miss a break exposed by that preprocessing.
# Its second closure pass accepts harmless T-junctions without exported splits.
# This profile-based check is supplemented by actual engine regression runs.
surface__energyplus_unclosed_rooms <- function(
    surface,
    profile = eplus_geom__profile(),
    details = FALSE,
    cleanup_cache = NULL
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
                first_defects = Inf
            ))
        }
        g_oid <- collapse::GRP(filt_oid[row_idx], sort = FALSE)
        output_ids <- g_oid$groups[[1L]]
        face_row_groups <- collapse::gsplit(row_idx, g_oid)
        faces <- lapply(face_row_groups, function(f_idx) {
            px <- filt_x[f_idx]
            py <- filt_y[f_idx]
            pz <- filt_z[f_idx]
            key <- paste(px, py, pz, sep = "/", collapse = "/")
            if (!is.null(cleanup_cache)) {
                cached <- cleanup_cache[[key]]
                if (!is.null(cached)) {
                    return(cached)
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
                cleanup_cache[[key]] <- cleaned
            }
            cleaned
        })
        face_nrows <- vapply(faces, nrow, integer(1L))
        if (length(faces) == 0L || any(face_nrows < 3L)) {
            return(list(
                output_ids = output_ids,
                points = do.call(rbind, faces),
                score = Inf,
                defects = Inf,
                first_defects = Inf
            ))
        }

        # EnergyPlus keeps the first coordinate in traversal order as the
        # representative of every coordinate-wise 1 cm vertex cluster. Deduplicate
        # exact coordinates in C via collapse::GRP first so tolerance clustering
        # runs only over distinct coordinates while preserving first-appearance order.
        max_vertices <- sum(face_nrows)
        all_coords <- do.call(rbind, faces)
        all_x <- all_coords[, 1L]
        all_y <- all_coords[, 2L]
        all_z <- all_coords[, 3L]
        g_exact <- collapse::GRP(
            list(all_x, all_y, all_z),
            sort = FALSE
        )
        n_exact <- g_exact$N.groups
        ex_x <- g_exact$groups[[1L]]
        ex_y <- g_exact$groups[[2L]]
        ex_z <- g_exact$groups[[3L]]

        ux <- numeric(n_exact)
        uy <- numeric(n_exact)
        uz <- numeric(n_exact)
        exact_to_cluster <- integer(n_exact)
        n_unique <- 0L
        for (k in seq_len(n_exact)) {
            px <- ex_x[[k]]
            py <- ex_y[[k]]
            pz <- ex_z[[k]]
            if (n_unique > 0L) {
                idx <- seq_len(n_unique)
                close <- which(
                    abs(ux[idx] - px) < vertex_tolerance &
                        abs(uy[idx] - py) < vertex_tolerance &
                        abs(uz[idx] - pz) < vertex_tolerance
                )
                if (length(close) > 0L) {
                    exact_to_cluster[[k]] <- close[[1L]]
                    next
                }
            }
            n_unique <- n_unique + 1L
            ux[[n_unique]] <- px
            uy[[n_unique]] <- py
            uz[[n_unique]] <- pz
            exact_to_cluster[[k]] <- n_unique
        }
        all_vidx <- exact_to_cluster[g_exact$group.id]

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
            return(list(
                output_ids = character(),
                points = matrix(numeric(), 0L, 3L),
                score = 0,
                defects = 0,
                first_defects = 0
            ))
        }

        ux_vec <- ux[seq_len(n_unique)]
        uy_vec <- uy[seq_len(n_unique)]
        uz_vec <- uz[seq_len(n_unique)]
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
                first_defects = 0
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
            score = 1000 * length(bad_edge_ids) + length(first_bad_ids)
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
    list(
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

    merge_boundary <- function(first, second) {
        first_next <- c(first[-1L], first[[1L]])
        second_next <- c(second[-1L], second[[1L]])
        start <- c(first, second)
        end <- c(first_next, second_next)
        edge <- geom__edge_key(start, end)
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
        g_occ <- collapse::GRP(geom__edge_key(starts, ends), sort = FALSE)
        pair_groups <- collapse::whichv(g_occ$group.sizes, 2L)
        if (!length(pair_groups)) {
            break
        }
        occ_owners <- collapse::gsplit(owners, g_occ)
        occ_edges <- g_occ$groups[[1L]]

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
            endpoint <- as.integer(strsplit(
                occ_edges[[grp_idx]],
                "/",
                fixed = TRUE
            )[[1L]])
            shared_length <- sqrt(sum(
                (coordinates[endpoint[[1L]], ] -
                    coordinates[endpoint[[2L]], ])^2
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
    candidates <- collapse::qM(
        all_coordinates[, c("POINT_X", "POINT_Y", "POINT_Z"), with = FALSE]
    )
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

# Triangulate a simple planar polygon with ear clipping while retaining every
# protected boundary junction. Concave polygons and selected local junction
# repairs use this helper; ordinary convex source faces remain intact.
# Ordinary ear clipping is cubic; the window-clearance search may explore more
# states, so it is capped by the versioned geometry profile before falling back
# to deterministic ordinary clipping. Peer faces reuse identical part numbering.
surface__triangulate_polygon <- function(
    surface,
    avoid_points = data.table::data.table(),
    profile = eplus_geom__profile()
) {
    tolerance <- profile$intersection
    distance_tolerance <- profile$coordinate_distance
    surface <- data.table::copy(surface)
    frame <- geom__polygon_frame(surface, profile$normal_magnitude)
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
        avoid_xy <- collapse::qM(
            avoid_points[, c("POINT_X", "POINT_Y", "POINT_Z"), with = FALSE]
        )[, projection, drop = FALSE]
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
            geom__polygon_is_convex(surface, profile$angle)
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

# Matrix-native vertex cleanup returning surviving row indices (or integer() if
# the polygon collapses). Avoids per-face data.table construction in hot closure
# and normalization loops while keeping identical tolerances and ordering.
surface__simplify_coordinates <- function(
    coords,
    profile = eplus_geom__profile(),
    protected = NULL
) {
    distance_tolerance <- profile$coordinate_distance
    keep_idx <- seq_len(nrow(coords))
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

    if (nrow(cur) >= 3L) {
        # Vertex cleanup can collapse a very narrow source polygon into one line even
        # when its remaining edges are long. Omit the zero-area face before any
        # normal or convexity calculation tries to interpret it.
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
