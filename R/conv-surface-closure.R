# Room-shell closure diagnosis and local edge-repair deep module.
# Depends strictly downward on R/conv-surface-decompose.R and R/geom-polygon.R;
# never calls back into R/conv-surface.R.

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
surface__local_cuts <- function(face, profile) {
    n <- nrow(face)
    if (n < 4L) {
        return(list())
    }
    frame <- geom__polygon_frame(face)
    xy <- frame$xy
    result <- list()
    for (i in seq_len(n - 2L)) {
        for (j in seq.int(i + 2L, n)) {
            if (i == 1L && j == n) {
                next
            }
            first <- face[seq.int(i, j)]
            second <- face[c(seq.int(j, n), seq_len(i))]
            area_first <- geom__polygon_area(first)
            area_second <- geom__polygon_area(second)
            if (area_first <= profile$area || area_second <= profile$area) {
                next
            }
            # Absolute areas alone cannot certify a valid diagonal. Its middle
            # must be inside and it must not cross another boundary segment.
            middle <- (xy[i, ] + xy[j, ]) / 2
            inside <- FALSE
            crosses <- FALSE
            for (k in seq_len(n)) {
                following <- k %% n + 1L
                a <- xy[k, ]
                b <- xy[following, ]
                if (
                    (a[[2L]] > middle[[2L]]) != (b[[2L]] > middle[[2L]]) &&
                        middle[[1L]] <
                            a[[1L]] +
                                (middle[[2L]] - a[[2L]]) *
                                    (b[[1L]] - a[[1L]]) /
                                    (b[[2L]] - a[[2L]])
                ) {
                    inside <- !inside
                }
                if (
                    !k %in% c(i, j) &&
                        !following %in% c(i, j) &&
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
                !inside ||
                    crosses ||
                    abs(area_first + area_second - frame$area) > profile$area
            ) {
                next
            }
            result[[length(result) + 1L]] <- list(first, second)
        }
    }
    result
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
    cleanup_cache = NULL
) {
    value <- data.table::copy(surface)
    # Cache only identical XYZ polygons within this call; trial cuts cannot
    # reuse a different polygon, and the cache never escapes to the caller.
    if (is.null(cleanup_cache)) {
        cleanup_cache <- new.env(hash = TRUE, parent = emptyenv())
    }
    settled <- character()
    history <- list()
    for (iteration in seq_len(64L)) {
        diagnostic <- surface__energyplus_unclosed_rooms(
            value,
            profile,
            details = TRUE,
            cleanup_cache = cleanup_cache
        )
        if (!length(diagnostic$rooms)) {
            return(surface__restore_local_cuts(
                value,
                surface,
                history,
                profile,
                cleanup_cache
            ))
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
            face <- value[value$OUTPUT_ID == id, ]
            # Unchanged rooms are already closed. Recheck only the failed
            # rooms and the actual reciprocal neighbour affected by this cut.
            active_rooms <- unique(c(
                diagnostic$rooms,
                value$ROOM[value$NAME == face$BOUNDARY_OBJECT[[1L]]]
            ))
            # Reintroduce exact boundary junctions only on the candidate face.
            # These are source points, not projected or nearby replacement XYZs.
            room_points <- unique(value[
                value$ROOM %in% active_rooms,
                c("POINT_X", "POINT_Y", "POINT_Z"),
                with = FALSE
            ])
            split <- surface__split_edges(face, room_points, profile)
            choices <- surface__local_cuts(split, profile)
            avoid <- window[window$PLANE == face$PLANE[[1L]], ]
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
            for (parts in choices) {
                # A necessary wall repair must also preserve its openings.
                # Check the complete source-side partition: other host pieces
                # still carry their original share of a crossing opening.
                untouched <- value[
                    value$ID == face$ID[[1L]] & value$OUTPUT_ID != id,
                ]
                host_parts <- c(parts, split(untouched, untouched$OUTPUT_ID))
                if (
                    nrow(avoid) &&
                        !surface__cut_preserves_openings(
                            host_parts,
                            avoid,
                            profile
                        )
                ) {
                    next
                }
                candidate <- surface__apply_local_cut(value, id, parts)
                check <- surface__energyplus_unclosed_rooms(
                    candidate[candidate$ROOM %in% active_rooms, ],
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
                    history[[length(history) + 1L]] <- data.table::copy(
                        value[value$PLANE == face$PLANE[[1L]], ]
                    )
                    value <- candidate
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
surface__repair_local_edges <- function(surface, window, profile) {
    # Engine volume diagnostics use a much wider tolerance than source polygon
    # arithmetic. Nearby distinct edges can be counted more than twice in that
    # fallback even when the cleaned source shell is closed. Splitting whole
    # rooms to suppress this diagnostic would change valid source discretization.
    source_profile <- profile
    source_profile$closure_vertex_distance <- profile$plane_distance
    # Polygon simplification depends on coordinate/angle/normal tolerances, not
    # closure_vertex_distance, so both passes safely share one cleanup cache.
    cleanup_cache <- new.env(hash = TRUE, parent = emptyenv())
    value <- surface__repair_source_edges(
        surface,
        window,
        source_profile,
        cleanup_cache = cleanup_cache
    )
    engine_open <- surface__energyplus_unclosed_rooms(
        value,
        profile,
        cleanup_cache = cleanup_cache
    )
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
