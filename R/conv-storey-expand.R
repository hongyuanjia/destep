# Expand STOREY.MULTIPLE > 1 storeys along the Z axis into independent EnergyPlus
# zones, rewire inter-storey horizontal boundary pairs across Topologies A, B,
# and C, and clone zone-owned records and structured conversion facts.

# Signal an explicit unsupported-storey-expansion error so callers can
# distinguish non-prismatic, cross-storey void, ground-contact, physical-HVAC,
# or >100-character naming blocks from generic bugs.
storey_expand__abort <- function(message, details = NULL) {
    abort(
        message,
        class = "destep_storey_expand_unsupported",
        details = details
    )
}

# Validate object names against EnergyPlus's 100-character IDD limit and
# uniqueness within a namespace before emitting IDF records.
storey_expand__check_names <- function(
    names_vec,
    context,
    max_chars = 100L,
    check_unique = TRUE
) {
    if (length(names_vec) == 0L) {
        return(invisible(NULL))
    }
    chr <- as.character(names_vec)
    bad_empty <- is.na(chr) | !nzchar(chr)
    if (any(bad_empty)) {
        storey_expand__abort(sprintf(
            "Storey expansion produced empty or missing %s name(s).",
            context
        ))
    }
    too_long <- which(nchar(chr, type = "bytes") > max_chars)
    if (length(too_long) > 0L) {
        sample_names <- utils::head(chr[too_long], 5L)
        storey_expand__abort(sprintf(
            "Expanded %s name(s) exceed EnergyPlus's %d-character limit: %s.",
            context,
            max_chars,
            paste(sample_names, collapse = ", ")
        ))
    }
    if (isTRUE(check_unique) && collapse::any_duplicated(chr)) {
        dups <- collapse::funique(chr[collapse::fduplicated(chr)])
        storey_expand__abort(sprintf(
            "Storey expansion produced duplicate %s name(s): %s.",
            context,
            paste(utils::head(dups, 5L), collapse = ", ")
        ))
    }
    invisible(NULL)
}

# Build one deterministic ::L<k> suffix (or _L<k> for Erl-safe EMS symbols).
storey_expand__suffix_names <- function(names_vec, k, sep = "::L") {
    paste0(as.character(names_vec), sep, as.integer(k))
}

# Resolve IDD field indices for a named EnergyPlus class once per expansion
# call using the cached per-version IDD schema.
storey_expand__field_indices <- function(ep, class, fields) {
    schema <- conv__idd_class_schema(ep, class)
    norm <- tolower(gsub("[^[:alnum:]]+", "_", fields))
    pos <- collapse::fmatch(norm, schema$field_name_us)
    if (anyNA(pos)) {
        pos_exact <- collapse::fmatch(fields, schema$field_name)
        miss <- collapse::whichNA(pos)
        pos[miss] <- pos_exact[miss]
    }
    if (anyNA(pos)) {
        missing <- fields[collapse::whichNA(pos)]
        storey_expand__abort(sprintf(
            "Could not resolve IDD field(s) %s for class '%s'.",
            paste(missing, collapse = ", "),
            class
        ))
    }
    stats::setNames(as.integer(schema$field_index[pos]), fields)
}

# Resolve the target IDD field index of a zone-reference field whose display name
# changed across EnergyPlus versions (e.g., Space / SpaceList additions).
storey_expand__zone_field_index <- function(ep, class) {
    schema <- conv__idd_class_schema(ep, class)
    candidates <- c(
        "zone_or_zonelist_or_space_or_spacelist_name",
        "zone_or_zonelist_name",
        "zone_or_space_name",
        "zone_name"
    )
    hits <- collapse::fmatch(candidates, schema$field_name_us)
    found <- collapse::na_rm(hits)
    if (length(found) == 0L) {
        storey_expand__abort(sprintf(
            "Could not resolve zone-reference field index for class '%s'.",
            class
        ))
    }
    as.integer(schema$field_index[[found[[1L]]]])
}

# Resolve the target IDD field index of the first matching candidate field name.
storey_expand__first_field_index <- function(ep, class, candidates) {
    schema <- conv__idd_class_schema(ep, class)
    norm <- tolower(gsub("[^[:alnum:]]+", "_", candidates))
    hits <- collapse::fmatch(norm, schema$field_name_us)
    found <- collapse::na_rm(hits)
    if (length(found) == 0L) {
        storey_expand__abort(sprintf(
            "Could not resolve field (%s) for class '%s'.",
            paste(candidates, collapse = " / "),
            class
        ))
    }
    as.integer(schema$field_index[[found[[1L]]]])
}

# Aggregate audited horizontal geometry repair deltas (omitted sub-cm slivers
# and simplified sub-cm notches) by (room, side_role) so prismatic balance
# validation restores exact source areas before checking |raw_fl - raw_cl|.
storey_expand__horizontal_repair_deltas <- function(dest, geometry_repairs) {
    empty_dt <- data.table::data.table(
        room = character(),
        side_role = character(),
        signed_delta = numeric(),
        abs_delta = numeric()
    )
    if (is.null(geometry_repairs) || !is.list(geometry_repairs)) {
        return(empty_dt)
    }
    os <- geometry_repairs$omitted_slivers
    sn <- geometry_repairs$simplified_notches
    has_os <- data.table::is.data.table(os) && nrow(os) > 0L
    has_sn <- data.table::is.data.table(sn) && nrow(sn) > 0L
    if (!has_os && !has_sn) {
        return(empty_dt)
    }

    plane_chunks <- vector("list", as.integer(has_os) + as.integer(has_sn))
    ci <- 0L
    if (has_os) {
        ci <- ci + 1L
        plane_chunks[[ci]] <- data.table::data.table(
            source_plane = as.integer(os$source_plane),
            signed_delta = as.numeric(os$raw_area),
            abs_delta = abs(as.numeric(os$raw_area))
        )
    }
    if (has_sn) {
        ci <- ci + 1L
        sd <- as.numeric(sn$raw_area) - as.numeric(sn$kept_area)
        plane_chunks[[ci]] <- data.table::data.table(
            source_plane = as.integer(sn$source_plane),
            signed_delta = sd,
            abs_delta = abs(sd)
        )
    }
    plane_all <- data.table::rbindlist(plane_chunks)
    valid_p <- which(
        !is.na(plane_all$source_plane) &
            is.finite(plane_all$signed_delta) &
            is.finite(plane_all$abs_delta)
    )
    if (length(valid_p) == 0L) {
        return(empty_dt)
    }
    plane_all <- collapse::ss(plane_all, valid_p)
    g_p <- collapse::GRP(plane_all$source_plane, sort = FALSE)
    plane_dt <- data.table::data.table(
        plane = g_p$groups[[1L]],
        signed_delta = collapse::fsum(
            plane_all$signed_delta,
            g_p,
            na.rm = FALSE,
            use.g.names = FALSE
        ),
        abs_delta = collapse::fsum(
            plane_all$abs_delta,
            g_p,
            na.rm = FALSE,
            use.g.names = FALSE
        )
    )

    in_list <- paste(plane_dt$plane, collapse = ", ")
    horiz_kinds <- paste(
        c(
            DEST_ENCLOSURE_KIND$roof,
            DEST_ENCLOSURE_KIND$floor,
            DEST_ENCLOSURE_KIND$ground_floor,
            DEST_ENCLOSURE_KIND$air_floor
        ),
        collapse = ", "
    )
    ext_types <- paste(DEST_SURFACE_TYPE$exterior_exposed, collapse = ", ")
    map_df <- DBI::dbGetQuery(
        dest,
        sprintf(
            "
            SELECT DISTINCT
                ROOM.NAME AS room,
                E.PLANE AS plane,
                CASE
                    WHEN E.KIND = %d THEN 'Ceiling'
                    WHEN E.KIND = %d OR E.KIND = %d THEN 'Floor'
                    WHEN E.KIND = %d AND S.AZIMUTH = %g THEN 'Floor'
                    WHEN E.KIND = %d THEN 'Ceiling'
                END AS side_role
            FROM (
                SELECT SIDE1 AS SURFACE_ID, KIND, MIDDLE_PLANE AS PLANE
                FROM MAIN_ENCLOSURE
                WHERE MIDDLE_PLANE IN (%s)
                UNION ALL
                SELECT SIDE2 AS SURFACE_ID, KIND, MIDDLE_PLANE AS PLANE
                FROM MAIN_ENCLOSURE
                WHERE MIDDLE_PLANE IN (%s)
            ) E
            INNER JOIN SURFACE S
                ON E.SURFACE_ID = S.SURFACE_ID
            INNER JOIN ROOM
                ON S.OF_ROOM = ROOM.ID
            WHERE S.TYPE NOT IN (%s)
                AND E.KIND IN (%s)
            ",
            DEST_ENCLOSURE_KIND$roof,
            DEST_ENCLOSURE_KIND$floor,
            DEST_ENCLOSURE_KIND$air_floor,
            DEST_ENCLOSURE_KIND$ground_floor,
            DEST_AZIMUTH_SENTINEL$floor_down,
            DEST_ENCLOSURE_KIND$ground_floor,
            in_list,
            in_list,
            ext_types,
            horiz_kinds
        )
    )
    if (nrow(map_df) == 0L) {
        return(empty_dt)
    }
    p_idx <- collapse::fmatch(as.integer(map_df$plane), plane_dt$plane)
    keep_m <- collapse::whichNA(p_idx, invert = TRUE)
    if (length(keep_m) == 0L) {
        return(empty_dt)
    }
    rm_vec <- as.character(map_df$room[keep_m])
    sr_vec <- as.character(map_df$side_role[keep_m])
    sd_vec <- plane_dt$signed_delta[p_idx[keep_m]]
    ad_vec <- plane_dt$abs_delta[p_idx[keep_m]]
    g_rs <- collapse::GRP(list(room = rm_vec, side_role = sr_vec), sort = FALSE)
    data.table::data.table(
        room = g_rs$groups$room,
        side_role = g_rs$groups$side_role,
        signed_delta = collapse::fsum(
            sd_vec,
            g_rs,
            na.rm = FALSE,
            use.g.names = FALSE
        ),
        abs_delta = collapse::fsum(
            ad_vec,
            g_rs,
            na.rm = FALSE,
            use.g.names = FALSE
        )
    )
}

# Validate STOREY records, sort storeys by surf_z_min ascending anchored at z = 0,
# compute DeltaZ_base(i), and fail closed on physical HVAC, multi-storey voids,
# repeated ground contact, or non-prismatic rooms (|fl_area - cl_area| > 0.01 m2
# after restoring bounded audited horizontal geometry repairs).
storey_expand__validate_and_plan <- function(
    dest,
    zone_table,
    surface_table,
    hvac_mode,
    geometry_repairs = NULL
) {
    storey_dt <- data.table::copy(db__read_table_cached(dest, "STOREY"))
    if (is.null(storey_dt) || nrow(storey_dt) == 0L) {
        return(list(
            has_multi = FALSE,
            storeys = data.table::data.table(),
            room_storey = integer(),
            surface_areas = numeric(),
            surface_oids = character(),
            surface_room_topology = list()
        ))
    }

    mult_num <- suppressWarnings(as.numeric(storey_dt$MULTIPLE))
    if (
        any(!is.finite(mult_num) | mult_num < 1 | mult_num != floor(mult_num))
    ) {
        storey_expand__abort(
            "storey_multiplier = 'expand' requires positive integer STOREY.MULTIPLE values."
        )
    }
    mult_int <- as.integer(mult_num)
    has_multi <- any(mult_int > 1L)

    if (identical(hvac_mode, "physical") && has_multi) {
        storey_expand__abort(
            paste(
                "storey_multiplier = 'expand' does not currently support physical",
                "HVAC air-loop models when STOREY.MULTIPLE > 1."
            )
        )
    }

    height_num <- suppressWarnings(as.numeric(storey_dt$HEIGHT))
    if (has_multi && any(!is.finite(height_num) | height_num <= 0)) {
        bad_ids <- storey_dt$ID[!is.finite(height_num) | height_num <= 0]
        storey_expand__abort(sprintf(
            "storey_multiplier = 'expand' requires positive finite STOREY.HEIGHT; invalid storey ID(s): %s.",
            paste(bad_ids, collapse = ", ")
        ))
    }

    if (is.null(surface_table) || nrow(surface_table) == 0L) {
        if (has_multi) {
            storey_expand__abort(
                "Cannot expand STOREY.MULTIPLE > 1 without converted surface geometry."
            )
        }
        s_plan <- data.table::data.table(
            storey_id = as.integer(storey_dt$ID),
            storey_name = as.character(storey_dt$NAME),
            multiplier = mult_int,
            height_m = height_num,
            z_min_m = rep(NA_real_, nrow(storey_dt)),
            z_max_m = rep(NA_real_, nrow(storey_dt)),
            delta_z_base_m = rep(0.0, nrow(storey_dt)),
            sort_rank = seq_len(nrow(storey_dt)),
            topology = rep("single", nrow(storey_dt)),
            rooms = integer(nrow(storey_dt))
        )
        return(list(
            has_multi = FALSE,
            storeys = s_plan,
            surface_areas = numeric(),
            surface_oids = character(),
            room_info = data.table::data.table()
        ))
    }

    # Compute per-storey surf_z_min and surf_z_max from converted surfaces.
    valid_s <- collapse::whichNA(surface_table$STOREY_ID, invert = TRUE)
    if (length(valid_s) != nrow(surface_table)) {
        storey_expand__abort(
            "Every converted BuildingSurface:Detailed row must map to a valid STOREY.ID."
        )
    }
    g_st <- collapse::GRP(surface_table$STOREY_ID, sort = FALSE)
    st_ids_surf <- g_st$groups[[1L]]
    st_zmin_surf <- collapse::fmin(
        surface_table$POINT_Z,
        g_st,
        na.rm = FALSE,
        use.g.names = FALSE
    )
    st_zmax_surf <- collapse::fmax(
        surface_table$POINT_Z,
        g_st,
        na.rm = FALSE,
        use.g.names = FALSE
    )

    st_pos <- collapse::fmatch(storey_dt$ID, st_ids_surf)
    z_min <- st_zmin_surf[st_pos]
    z_max <- st_zmax_surf[st_pos]

    if (has_multi && anyNA(z_min[mult_int > 1L])) {
        missing_s <- storey_dt$ID[mult_int > 1L & is.na(z_min)]
        storey_expand__abort(sprintf(
            "Storey %s has STOREY.MULTIPLE > 1 but no converted surfaces.",
            paste(missing_s, collapse = ", ")
        ))
    }

    # Count source rooms per storey from zone_table.
    room_counts <- integer(nrow(storey_dt))
    if (!is.null(zone_table) && nrow(zone_table) > 0L) {
        g_zr <- collapse::GRP(zone_table$STOREY_NAME, sort = FALSE)
        m_zr <- collapse::fmatch(storey_dt$NAME, g_zr$groups[[1L]])
        hit_zr <- collapse::whichNA(m_zr, invert = TRUE)
        room_counts[hit_zr] <- g_zr$group.sizes[m_zr[hit_zr]]
    }

    # Sort storeys by surf_z_min ascending (NA z_min placed last), then z_max,
    # then STOREY.ID.
    ord <- order(
        is.na(z_min),
        z_min,
        z_max,
        storey_dt$ID
    )
    s_plan <- data.table::data.table(
        storey_id = as.integer(storey_dt$ID[ord]),
        storey_name = as.character(storey_dt$NAME[ord]),
        multiplier = mult_int[ord],
        height_m = height_num[ord],
        z_min_m = z_min[ord],
        z_max_m = z_max[ord],
        delta_z_base_m = rep(0.0, nrow(storey_dt)),
        sort_rank = seq_len(nrow(storey_dt)),
        topology = rep("single", nrow(storey_dt)),
        rooms = room_counts[ord]
    )

    # Reject storeys straddling z = 0 when multiplied.
    straddling <- which(
        s_plan$multiplier > 1L &
            !is.na(s_plan$z_min_m) &
            s_plan$z_min_m < -1e-4 &
            s_plan$z_max_m > 1e-4
    )
    if (length(straddling) > 0L) {
        storey_expand__abort(sprintf(
            "Multiplied storey(s) %s straddle z = 0 m and cannot be stacked.",
            paste(s_plan$storey_id[straddling], collapse = ", ")
        ))
    }

    # Accumulate DeltaZ_base anchored at z = 0:
    # - Above-ground storeys (z_min >= -1e-4): sum_{j < i, z_min >= 0} (M_j - 1) * H_j
    # - Underground storeys (z_max <= 1e-4): downward accumulation if M > 1.
    above <- which(!is.na(s_plan$z_min_m) & s_plan$z_min_m >= -1e-4)
    if (length(above) > 0L) {
        cum_dz <- 0.0
        for (idx in above) {
            data.table::set(s_plan, idx, "delta_z_base_m", cum_dz)
            if (s_plan$multiplier[[idx]] > 1L) {
                cum_dz <- cum_dz +
                    (s_plan$multiplier[[idx]] - 1.0) * s_plan$height_m[[idx]]
            }
        }
    }
    below <- rev(which(!is.na(s_plan$z_max_m) & s_plan$z_max_m <= 1e-4))
    if (length(below) > 0L) {
        cum_down <- 0.0
        for (idx in below) {
            if (s_plan$multiplier[[idx]] > 1L) {
                cum_down <- cum_down -
                    (s_plan$multiplier[[idx]] - 1.0) * s_plan$height_m[[idx]]
            }
            data.table::set(s_plan, idx, "delta_z_base_m", cum_down)
        }
    }

    # Precompute per-OUTPUT_ID areas via Newell vector once.
    g_oid <- collapse::GRP(surface_table$OUTPUT_ID, sort = FALSE)
    oid_ids <- g_oid$groups[[1L]]
    oid_starts <- g_oid$group.starts
    oid_newell <- geom__newell_by_group(
        surface_table$POINT_X,
        surface_table$POINT_Y,
        surface_table$POINT_Z,
        g_oid
    )
    oid_area <- oid_newell$area
    oid_zmin <- collapse::fmin(
        surface_table$POINT_Z,
        g_oid,
        na.rm = FALSE,
        use.g.names = FALSE
    )
    oid_zmax <- collapse::fmax(
        surface_table$POINT_Z,
        g_oid,
        na.rm = FALSE,
        use.g.names = FALSE
    )

    surf_meta <- data.table::data.table(
        output_id = oid_ids,
        id = surface_table$ID[oid_starts],
        plane = surface_table$PLANE[oid_starts],
        name = surface_table$NAME[oid_starts],
        room = surface_table$ROOM[oid_starts],
        storey_id = as.integer(surface_table$STOREY_ID[oid_starts]),
        type = surface_table$TYPE[oid_starts],
        kind = as.integer(surface_table$KIND_ENCLOSURE[oid_starts]),
        boundary = surface_table$BOUNDARY[oid_starts],
        boundary_object = surface_table$BOUNDARY_OBJECT[oid_starts],
        area = oid_area,
        zmin = oid_zmin,
        zmax = oid_zmax
    )

    if (has_multi) {
        # 1) Reject Ground contacts on any multiplied storey.
        multi_sids <- s_plan$storey_id[s_plan$multiplier > 1L]
        ground_bad <- surf_meta[
            surf_meta$storey_id %in% multi_sids & surf_meta$boundary == "Ground"
        ]
        if (nrow(ground_bad) > 0L) {
            storey_expand__abort(sprintf(
                "Multiplied storey(s) %s contain Ground boundary surface(s) (%s), which cannot be stacked.",
                paste(unique(ground_bad$storey_id), collapse = ", "),
                paste(utils::head(ground_bad$name, 5L), collapse = ", ")
            ))
        }

        # 2) Validate all rooms against storey height / multi-storey voids.
        g_rm <- collapse::GRP(surf_meta$room, sort = FALSE)
        rm_names <- g_rm$groups[[1L]]
        rm_sid <- surf_meta$storey_id[g_rm$group.starts]
        rm_zmin <- collapse::fmin(
            surf_meta$zmin,
            g_rm,
            na.rm = FALSE,
            use.g.names = FALSE
        )
        rm_zmax <- collapse::fmax(
            surf_meta$zmax,
            g_rm,
            na.rm = FALSE,
            use.g.names = FALSE
        )
        rm_s_idx <- collapse::fmatch(rm_sid, s_plan$storey_id)
        rm_mult <- s_plan$multiplier[rm_s_idx]
        rm_h <- s_plan$height_m[rm_s_idx]
        rm_st_zmin <- s_plan$z_min_m[rm_s_idx]
        rm_st_zmax <- s_plan$z_max_m[rm_s_idx]

        # Check rooms on M > 1 storeys match storey Z bounds and height.
        bad_void_multi <- which(
            rm_mult > 1L &
                (abs((rm_zmax - rm_zmin) - rm_h) > 0.05 |
                    abs(rm_zmin - rm_st_zmin) > 0.05 |
                    abs(rm_zmax - rm_st_zmax) > 0.05)
        )
        if (length(bad_void_multi) > 0L) {
            storey_expand__abort(sprintf(
                "Multi-storey void or height mismatch on multiplied storey room(s): %s.",
                paste(
                    sprintf(
                        "%s (storey %d, dz=%.3f m vs H=%.3f m)",
                        rm_names[bad_void_multi],
                        rm_sid[bad_void_multi],
                        rm_zmax[bad_void_multi] - rm_zmin[bad_void_multi],
                        rm_h[bad_void_multi]
                    ),
                    collapse = "; "
                )
            ))
        }

        # Check M == 1 rooms do not span vertically across any M > 1 storey.
        multi_zmin <- s_plan$z_min_m[s_plan$multiplier > 1L]
        multi_zmax <- s_plan$z_max_m[s_plan$multiplier > 1L]
        for (r_i in which(rm_mult == 1L)) {
            spans_multi <- any(
                multi_zmin >= rm_zmin[[r_i]] + 0.05 &
                    multi_zmax <= rm_zmax[[r_i]] + 0.05 &
                    (rm_zmax[[r_i]] - rm_zmin[[r_i]]) > rm_h[[r_i]] + 0.05
            )
            if (spans_multi) {
                storey_expand__abort(sprintf(
                    "Room '%s' (storey %d, z=[%.3f, %.3f]) spans across multiplied storey(s) as a multi-storey void.",
                    rm_names[[r_i]],
                    rm_sid[[r_i]],
                    rm_zmin[[r_i]],
                    rm_zmax[[r_i]]
                ))
            }
        }

        # Check all rooms on M > 1 storeys in zone_table appear in surface_table.
        if (!is.null(zone_table) && nrow(zone_table) > 0L) {
            multi_zone_names <- zone_table$NAME[
                zone_table$STOREY_NAME %in%
                    s_plan$storey_name[s_plan$multiplier > 1L]
            ]
            missing_zones <- setdiff(multi_zone_names, rm_names)
            if (length(missing_zones) > 0L) {
                storey_expand__abort(sprintf(
                    "Multiplied storey room(s) have no converted surface geometry: %s.",
                    paste(missing_zones, collapse = ", ")
                ))
            }
        }

        # 3) Check cross-storey Surface boundaries: must connect adjacent sorted
        #    storeys on horizontal Floor/Ceiling faces when touching or crossing
        #    any multiplied storey.
        peer_idx <- collapse::fmatch(surf_meta$boundary_object, surf_meta$name)
        is_surf <- surf_meta$boundary == "Surface"
        if (any(is_surf & is.na(peer_idx))) {
            storey_expand__abort(
                "Surface boundary peer could not be resolved during storey expansion validation."
            )
        }
        cross_rows <- which(
            is_surf &
                surf_meta$storey_id != surf_meta$storey_id[peer_idx]
        )
        if (length(cross_rows) > 0L) {
            r1 <- s_plan$sort_rank[collapse::fmatch(
                surf_meta$storey_id[cross_rows],
                s_plan$storey_id
            )]
            r2 <- s_plan$sort_rank[collapse::fmatch(
                surf_meta$storey_id[peer_idx[cross_rows]],
                s_plan$storey_id
            )]
            lo_r <- pmin(r1, r2)
            hi_r <- pmax(r1, r2)
            touches_multi <- vapply(
                seq_along(cross_rows),
                function(idx) {
                    any(
                        s_plan$multiplier[seq.int(lo_r[[idx]], hi_r[[idx]])] >
                            1L
                    )
                },
                logical(1L)
            )
            bad_non_adj <- which(touches_multi & (hi_r - lo_r != 1L))
            if (length(bad_non_adj) > 0L) {
                bad_s <- surf_meta$name[cross_rows[bad_non_adj]]
                storey_expand__abort(sprintf(
                    "Cross-storey Surface boundary(s) span non-adjacent storeys across multiplied levels: %s.",
                    paste(utils::head(bad_s, 5L), collapse = ", ")
                ))
            }
            bad_wall <- which(
                touches_multi &
                    !surf_meta$type[cross_rows] %in% c("Floor", "Ceiling")
            )
            if (length(bad_wall) > 0L) {
                bad_s <- surf_meta$name[cross_rows[bad_wall]]
                storey_expand__abort(sprintf(
                    "Non-horizontal cross-storey Surface boundary(s) on multiplied levels are unsupported: %s.",
                    paste(utils::head(bad_s, 5L), collapse = ", ")
                ))
            }
        }

        # 4) Check per-room prismatic floor/ceiling area balance and flatness on
        #    every M > 1 storey (|fl_area - cl_area| <= 0.01 m2, or balanced
        #    within 0.01 m2 after restoring bounded audited sub-cm horizontal
        #    geometry repairs).
        multi_meta <- surf_meta[surf_meta$storey_id %in% multi_sids]
        multi_rooms <- unique(multi_meta[,
            c("room", "storey_id"),
            with = FALSE
        ])
        n_mr <- nrow(multi_rooms)
        fl_areas <- numeric(n_mr)
        cl_areas <- numeric(n_mr)
        fl_repair_signed <- numeric(n_mr)
        cl_repair_signed <- numeric(n_mr)
        fl_repair_abs <- numeric(n_mr)
        cl_repair_abs <- numeric(n_mr)
        topo_kind <- character(n_mr)
        bad_msgs <- character(n_mr)
        n_bad <- 0L

        repair_dt <- storey_expand__horizontal_repair_deltas(
            dest,
            geometry_repairs
        )
        if (nrow(repair_dt) > 0L) {
            fl_r_idx <- which(repair_dt$side_role == "Floor")
            if (length(fl_r_idx) > 0L) {
                m_fl <- collapse::fmatch(
                    repair_dt$room[fl_r_idx],
                    multi_rooms$room
                )
                hit <- collapse::whichNA(m_fl, invert = TRUE)
                if (length(hit) > 0L) {
                    fl_repair_signed[m_fl[hit]] <- repair_dt$signed_delta[
                        fl_r_idx[hit]
                    ]
                    fl_repair_abs[m_fl[hit]] <- repair_dt$abs_delta[
                        fl_r_idx[hit]
                    ]
                }
            }
            cl_r_idx <- which(repair_dt$side_role == "Ceiling")
            if (length(cl_r_idx) > 0L) {
                m_cl <- collapse::fmatch(
                    repair_dt$room[cl_r_idx],
                    multi_rooms$room
                )
                hit <- collapse::whichNA(m_cl, invert = TRUE)
                if (length(hit) > 0L) {
                    cl_repair_signed[m_cl[hit]] <- repair_dt$signed_delta[
                        cl_r_idx[hit]
                    ]
                    cl_repair_abs[m_cl[hit]] <- repair_dt$abs_delta[
                        cl_r_idx[hit]
                    ]
                }
            }
        }

        rm_idx_mm <- collapse::fmatch(multi_meta$room, multi_rooms$room)
        fl_mask <- multi_meta$type == "Floor"
        cl_mask <- multi_meta$type %in% c("Ceiling", "Roof")
        if (any(fl_mask)) {
            g_fl <- collapse::GRP(rm_idx_mm[fl_mask], sort = FALSE)
            fl_areas[g_fl$groups[[1L]]] <- collapse::fsum(
                multi_meta$area[fl_mask],
                g_fl,
                na.rm = FALSE,
                use.g.names = FALSE
            )
        }
        if (any(cl_mask)) {
            g_cl <- collapse::GRP(rm_idx_mm[cl_mask], sort = FALSE)
            cl_areas[g_cl$groups[[1L]]] <- collapse::fsum(
                multi_meta$area[cl_mask],
                g_cl,
                na.rm = FALSE,
                use.g.names = FALSE
            )
        }

        for (i in seq_len(n_mr)) {
            rname <- multi_rooms$room[[i]]
            sid <- multi_rooms$storey_id[[i]]
            fa <- fl_areas[[i]]
            ca <- cl_areas[[i]]
            diff_a <- abs(fa - ca)
            raw_fa <- fa + fl_repair_signed[[i]]
            raw_ca <- ca + cl_repair_signed[[i]]
            raw_diff <- abs(raw_fa - raw_ca)
            room_repair_abs <- fl_repair_abs[[i]] + cl_repair_abs[[i]]
            room_ref_area <- max(raw_fa, raw_ca)
            repair_within_cap <- room_repair_abs <= 0.10 &&
                room_ref_area > 0 &&
                (room_repair_abs / room_ref_area) <= 0.005
            area_balanced <- diff_a <= 0.01 ||
                (raw_diff <= 0.01 && repair_within_cap)
            r_rows <- collapse::whichv(multi_meta$room, rname)
            r_fl <- r_rows[multi_meta$type[r_rows] == "Floor"]
            r_cl <- r_rows[multi_meta$type[r_rows] %in% c("Ceiling", "Roof")]
            s_idx <- collapse::fmatch(sid, s_plan$storey_id)
            s_zmin <- s_plan$z_min_m[[s_idx]]
            s_zmax <- s_plan$z_max_m[[s_idx]]

            fl_flat <- length(r_fl) > 0L &&
                all(abs(multi_meta$zmin[r_fl] - s_zmin) <= 0.01) &&
                all(abs(multi_meta$zmax[r_fl] - s_zmin) <= 0.01)
            cl_flat <- length(r_cl) > 0L &&
                all(abs(multi_meta$zmin[r_cl] - s_zmax) <= 0.01) &&
                all(abs(multi_meta$zmax[r_cl] - s_zmax) <= 0.01)

            if (fa <= 0 || ca <= 0 || !area_balanced || !fl_flat || !cl_flat) {
                n_bad <- n_bad + 1L
                bad_msgs[[n_bad]] <- sprintf(
                    "storey %d room '%s' (fl=%.4f m2, cl=%.4f m2, |diff|=%.4f m2)",
                    sid,
                    rname,
                    fa,
                    ca,
                    diff_a
                )
                next
            }

            has_ext_horiz <- any(
                multi_meta$kind[c(r_fl, r_cl)] %in%
                    c(
                        DEST_ENCLOSURE_KIND$roof,
                        DEST_ENCLOSURE_KIND$air_floor
                    )
            ) ||
                any(multi_meta$boundary[c(r_fl, r_cl)] != "Surface")
            if (has_ext_horiz) {
                topo_kind[[i]] <- "C"
            } else if (
                length(r_fl) == 1L &&
                    length(r_cl) == 1L &&
                    fl_repair_abs[[i]] == 0 &&
                    cl_repair_abs[[i]] == 0
            ) {
                topo_kind[[i]] <- "A"
            } else {
                topo_kind[[i]] <- "B"
            }
        }

        if (n_bad > 0L) {
            storey_expand__abort(sprintf(
                "Non-prismatic or non-flat horizontal room(s) cannot be expanded with storey_multiplier = 'expand': %s.",
                paste(bad_msgs[seq_len(n_bad)], collapse = "; ")
            ))
        }

        # Summarize storey topology: C > B > A.
        for (idx in which(s_plan$multiplier > 1L)) {
            sid <- s_plan$storey_id[[idx]]
            kinds <- topo_kind[multi_rooms$storey_id == sid]
            st_topo <- if ("C" %in% kinds) {
                "C"
            } else if ("B" %in% kinds) {
                "B"
            } else {
                "A"
            }
            data.table::set(s_plan, idx, "topology", st_topo)
        }
        room_repairs <- data.table::data.table(
            room = multi_rooms$room,
            fl_repair_abs = fl_repair_abs,
            cl_repair_abs = cl_repair_abs
        )
    } else {
        room_repairs <- data.table::data.table(
            room = character(),
            fl_repair_abs = numeric(),
            cl_repair_abs = numeric()
        )
    }

    list(
        has_multi = has_multi,
        storeys = s_plan,
        surf_meta = surf_meta,
        room_repairs = room_repairs
    )
}

# Resolve the canonical KIND=5 (SYS_MIDDLEFLOOR) base construction and side
# properties on a storey (or across the whole building) for synthesized k<->k+1
# internal interfaces in Topology B/C.
storey_expand__middlefloor_spec <- function(surface_table, storey_id) {
    k5 <- surface_table[
        surface_table$KIND_ENCLOSURE == DEST_ENCLOSURE_KIND$ground_floor
    ]
    if (nrow(k5) == 0L) {
        return(NULL)
    }
    st_k5 <- k5[k5$STOREY_ID == storey_id]
    pool <- if (nrow(st_k5) > 0L) st_k5 else k5

    cl_rows <- pool[pool$TYPE == "Ceiling"]
    fl_rows <- pool[pool$TYPE == "Floor"]
    ref_cl <- if (nrow(cl_rows) > 0L) cl_rows[1L] else pool[1L]
    ref_fl <- if (nrow(fl_rows) > 0L) fl_rows[1L] else pool[1L]

    rev_suf <- EP_SURFACE_PROP$reverse_suffix
    strip_rev <- function(nm) {
        if (endsWith(nm, rev_suf)) {
            substr(nm, 1L, nchar(nm) - nchar(rev_suf))
        } else {
            nm
        }
    }
    base_name <- if ("BASE_CONSTRUCTION" %in% names(ref_cl)) {
        strip_rev(ref_cl$BASE_CONSTRUCTION[[1L]])
    } else {
        strip_rev(ref_cl$CONSTRUCTION[[1L]])
    }

    cl_is_rev <- grepl(
        EP_SURFACE_PROP$reverse_suffix,
        if ("BASE_CONSTRUCTION" %in% names(ref_cl)) {
            ref_cl$BASE_CONSTRUCTION[[1L]]
        } else {
            ref_cl$CONSTRUCTION[[1L]]
        },
        fixed = TRUE
    )
    fl_is_rev <- if (nrow(fl_rows) > 0L) {
        grepl(
            EP_SURFACE_PROP$reverse_suffix,
            if ("BASE_CONSTRUCTION" %in% names(ref_fl)) {
                ref_fl$BASE_CONSTRUCTION[[1L]]
            } else {
                ref_fl$CONSTRUCTION[[1L]]
            },
            fixed = TRUE
        )
    } else {
        !cl_is_rev
    }

    list(
        ceiling_base_const = surface_property__reverse_construction_name(
            base_name,
            cl_is_rev
        ),
        floor_base_const = surface_property__reverse_construction_name(
            base_name,
            fl_is_rev
        ),
        ceiling_side = as.integer(ref_cl$SIDE[[1L]]),
        floor_side = if (nrow(fl_rows) > 0L) {
            as.integer(ref_fl$SIDE[[1L]])
        } else if (as.integer(ref_cl$SIDE[[1L]]) == 1L) {
            2L
        } else {
            1L
        },
        ceiling_inside_solar = as.numeric(ref_cl$INSIDE_SOLAR_ABSORPTANCE[[
            1L
        ]]),
        ceiling_inside_thermal = as.numeric(
            ref_cl$INSIDE_THERMAL_ABSORPTANCE[[1L]]
        ),
        ceiling_inside_conv = as.numeric(
            ref_cl$INSIDE_CONVECTION_COEFFICIENT[[1L]]
        ),
        floor_inside_solar = as.numeric(ref_fl$INSIDE_SOLAR_ABSORPTANCE[[1L]]),
        floor_inside_thermal = as.numeric(
            ref_fl$INSIDE_THERMAL_ABSORPTANCE[[1L]]
        ),
        floor_inside_conv = as.numeric(
            ref_fl$INSIDE_CONVECTION_COEFFICIENT[[1L]]
        )
    )
}

# Reorder a single-polygon coordinate slice into reverse vertex order while
# preserving POINT_NO = 0..(n-1) so Ceiling (+Z) flips cleanly to Floor (-Z) or
# vice versa.
storey_expand__flip_face_rows <- function(face_dt) {
    n <- nrow(face_dt)
    out <- data.table::copy(face_dt[rev(seq_len(n))])
    data.table::set(out, NULL, "POINT_NO", seq_len(n) - 1L)
    out
}

# Expand BuildingSurface:Detailed table and regenerate deferred surface &
# convection records across single and multiplied storeys.
storey_expand__surfaces <- function(
    dest,
    ep,
    surface_table,
    plan,
    geometry_profile,
    surface_convection
) {
    s_plan <- plan$storeys
    n_st <- nrow(s_plan)
    converted_roofs <- integer(n_st)
    converted_airfloors <- integer(n_st)
    synthesized_ifaces <- integer(n_st)

    if (is.null(surface_table) || nrow(surface_table) == 0L) {
        return(list(
            surface_table = surface_table,
            records = NULL,
            converted_roofs = converted_roofs,
            converted_airfloors = converted_airfloors,
            synthesized_ifaces = synthesized_ifaces
        ))
    }

    south_direction <- building__south_direction(dest)
    st_idx_by_row <- collapse::fmatch(surface_table$STOREY_ID, s_plan$storey_id)
    surf_meta <- plan$surf_meta
    peer_meta_idx <- collapse::fmatch(
        surf_meta$boundary_object,
        surf_meta$name
    )
    meta_st_idx <- collapse::fmatch(surf_meta$storey_id, s_plan$storey_id)

    # Precompute peer storey info per original OUTPUT_ID.
    peer_sid <- data.table::fifelse(
        surf_meta$boundary == "Surface",
        surf_meta$storey_id[peer_meta_idx],
        NA_integer_
    )
    peer_s_idx <- collapse::fmatch(peer_sid, s_plan$storey_id)
    peer_mult <- data.table::fifelse(
        is.na(peer_s_idx),
        1L,
        s_plan$multiplier[peer_s_idx]
    )
    peer_rank <- data.table::fifelse(
        is.na(peer_s_idx),
        NA_integer_,
        s_plan$sort_rank[peer_s_idx]
    )
    own_rank <- s_plan$sort_rank[meta_st_idx]

    # Map original OUTPUT_ID -> updated BOUNDARY_OBJECT when connecting across
    # storey boundaries.
    resolve_cross_peer <- function(oid_idx) {
        bnd <- surf_meta$boundary[oid_idx]
        obj <- surf_meta$boundary_object[oid_idx]
        pm <- peer_mult[oid_idx]
        pr <- peer_rank[oid_idx]
        or <- own_rank[oid_idx]
        need_suffix <- bnd == "Surface" & !is.na(pr) & pr != or & pm > 1L
        data.table::fifelse(
            need_suffix,
            data.table::fifelse(
                pr > or,
                storey_expand__suffix_names(obj, 1L),
                storey_expand__suffix_names(obj, pm)
            ),
            obj
        )
    }

    # Split surface_table by OUTPUT_ID once for O(1) polygon slicing.
    g_oid <- collapse::GRP(surface_table$OUTPUT_ID, sort = FALSE)
    oid_rows <- collapse::gsplit(seq_len(nrow(surface_table)), g_oid)
    oid_names <- g_oid$groups[[1L]]
    meta_pos <- collapse::fmatch(oid_names, surf_meta$output_id)

    cap_chunks <- max(
        16L,
        1L + sum(s_plan$multiplier) * 5L + nrow(surf_meta) * 2L
    )
    chunks <- vector("list", cap_chunks)
    n_chunks <- 0L
    push_chunk <- function(dt) {
        if (!is.null(dt) && nrow(dt) > 0L) {
            if (n_chunks >= length(chunks)) {
                length(chunks) <<- length(chunks) * 2L
            }
            n_chunks <<- n_chunks + 1L
            chunks[[n_chunks]] <<- dt
        }
    }

    # 1) Unmultiplied storeys (M == 1): translate by delta_z_base and update
    #    cross-storey BOUNDARY_OBJECT pointing into M > 1 neighbours.
    single_s_idx <- which(s_plan$multiplier == 1L)
    if (length(single_s_idx) > 0L) {
        single_sids <- s_plan$storey_id[single_s_idx]
        single_row_mask <- surface_table$STOREY_ID %in% single_sids
        if (any(single_row_mask)) {
            single_dt <- data.table::copy(collapse::ss(
                surface_table,
                which(single_row_mask)
            ))
            s_m <- collapse::fmatch(single_dt$STOREY_ID, s_plan$storey_id)
            dz <- s_plan$delta_z_base_m[s_m]
            data.table::set(
                single_dt,
                NULL,
                "POINT_Z",
                as.double(single_dt$POINT_Z) + dz
            )
            data.table::set(single_dt, NULL, "STOREY_MULTIPLIER", 1L)
            # Update cross-storey peers into multiplied storeys.
            sg_oid <- collapse::GRP(single_dt$OUTPUT_ID, sort = FALSE)
            sg_m <- collapse::fmatch(sg_oid$groups[[1L]], surf_meta$output_id)
            new_bnd <- resolve_cross_peer(sg_m)
            data.table::set(
                single_dt,
                NULL,
                "BOUNDARY_OBJECT",
                new_bnd[sg_oid$group.id]
            )
            push_chunk(single_dt)
        }
    }

    # 2) Multiplied storeys (M > 1): clone walls, preserve k = 1 bottom and
    #    k = M top, and build matched internal k <-> k+1 interfaces.
    multi_s_idx <- which(s_plan$multiplier > 1L)
    synth_oid_by_st <- vector("list", length(multi_s_idx))
    for (pos_s in seq_along(multi_s_idx)) {
        s_i <- multi_s_idx[[pos_s]]
        sid <- s_plan$storey_id[[s_i]]
        sname <- s_plan$storey_name[[s_i]]
        M <- s_plan$multiplier[[s_i]]
        H <- s_plan$height_m[[s_i]]
        dz_base <- s_plan$delta_z_base_m[[s_i]]
        s_zmin <- s_plan$z_min_m[[s_i]]
        s_zmax <- s_plan$z_max_m[[s_i]]

        s_meta_rows <- collapse::whichv(surf_meta$storey_id, sid)
        wall_m <- s_meta_rows[surf_meta$type[s_meta_rows] == "Wall"]
        fl_m <- s_meta_rows[surf_meta$type[s_meta_rows] == "Floor"]
        cl_m <- s_meta_rows[
            surf_meta$type[s_meta_rows] %in% c("Ceiling", "Roof")
        ]

        # Helper to extract & clone a set of surf_meta indices for copy k.
        clone_slice <- function(m_indices, k, boundary_objs = NULL) {
            if (length(m_indices) == 0L) {
                return(NULL)
            }
            o_idx <- collapse::fmatch(surf_meta$output_id[m_indices], oid_names)
            row_ids <- unlist(oid_rows[o_idx], use.names = FALSE)
            dt <- data.table::copy(collapse::ss(surface_table, row_ids))
            dz <- dz_base + (k - 1.0) * H
            data.table::set(dt, NULL, "POINT_Z", as.double(dt$POINT_Z) + dz)
            data.table::set(
                dt,
                NULL,
                "NAME",
                storey_expand__suffix_names(dt$NAME, k)
            )
            data.table::set(
                dt,
                NULL,
                "ROOM",
                storey_expand__suffix_names(dt$ROOM, k)
            )
            data.table::set(
                dt,
                NULL,
                "OUTPUT_ID",
                storey_expand__suffix_names(dt$OUTPUT_ID, k)
            )
            data.table::set(
                dt,
                NULL,
                "STOREY_NAME",
                storey_expand__suffix_names(dt$STOREY_NAME, k)
            )
            data.table::set(dt, NULL, "STOREY_MULTIPLIER", 1L)
            if (is.null(boundary_objs)) {
                is_s <- dt$BOUNDARY == "Surface"
                if (any(is_s)) {
                    s_pos <- which(is_s)
                    data.table::set(
                        dt,
                        s_pos,
                        "BOUNDARY_OBJECT",
                        storey_expand__suffix_names(
                            dt$BOUNDARY_OBJECT[s_pos],
                            k
                        )
                    )
                }
            } else {
                counts <- lengths(oid_rows[o_idx])
                data.table::set(
                    dt,
                    NULL,
                    "BOUNDARY_OBJECT",
                    rep.int(boundary_objs, counts)
                )
            }
            dt
        }

        # 2a) Walls cloned 1..M.
        for (k in seq_len(M)) {
            push_chunk(clone_slice(wall_m, k))
        }

        # 2b) k = 1 Floor faces (external/adjacent bottom boundary).
        push_chunk(clone_slice(
            fl_m,
            1L,
            boundary_objs = resolve_cross_peer(fl_m)
        ))

        # 2c) k = M Ceiling/Roof faces (external/adjacent top boundary).
        push_chunk(clone_slice(
            cl_m,
            M,
            boundary_objs = resolve_cross_peer(cl_m)
        ))

        # 2d) Internal k <-> k+1 horizontal interfaces per room (k = 1..M-1).
        rooms_in_s <- unique(surf_meta$room[s_meta_rows])
        synth_oid_by_room <- vector("list", length(rooms_in_s))
        mid_spec <- NULL
        need_mid <- FALSE

        for (r_i in seq_along(rooms_in_s)) {
            rname <- rooms_in_s[[r_i]]
            r_fl <- fl_m[surf_meta$room[fl_m] == rname]
            r_cl <- cl_m[surf_meta$room[cl_m] == rname]
            rr_idx <- if (
                !is.null(plan$room_repairs) && nrow(plan$room_repairs) > 0L
            ) {
                collapse::fmatch(rname, plan$room_repairs$room)
            } else {
                NA_integer_
            }
            room_fl_rep <- if (!is.na(rr_idx)) {
                plan$room_repairs$fl_repair_abs[[rr_idx]]
            } else {
                0
            }
            room_cl_rep <- if (!is.na(rr_idx)) {
                plan$room_repairs$cl_repair_abs[[rr_idx]]
            } else {
                0
            }
            is_topo_a <- length(r_fl) == 1L &&
                length(r_cl) == 1L &&
                surf_meta$boundary[r_fl] == "Surface" &&
                surf_meta$boundary[r_cl] == "Surface" &&
                surf_meta$kind[r_fl] == DEST_ENCLOSURE_KIND$ground_floor &&
                surf_meta$kind[r_cl] == DEST_ENCLOSURE_KIND$ground_floor &&
                room_fl_rep == 0 &&
                room_cl_rep == 0
            if (is_topo_a) {
                # EnergyPlus requires paired Surface boundaries to have matching
                # vertex counts and reversed XY vertices; fall back to Topology B
                # synthesis if floor and ceiling carry different T-junction nodes.
                fl_pts <- oid_rows[[collapse::fmatch(
                    surf_meta$output_id[r_fl],
                    oid_names
                )]]
                cl_pts <- oid_rows[[collapse::fmatch(
                    surf_meta$output_id[r_cl],
                    oid_names
                )]]
                n_v <- length(fl_pts)
                if (n_v != length(cl_pts) || n_v < 3L) {
                    is_topo_a <- FALSE
                } else {
                    fx <- surface_table$POINT_X[fl_pts]
                    fy <- surface_table$POINT_Y[fl_pts]
                    cx <- surface_table$POINT_X[cl_pts]
                    cy <- surface_table$POINT_Y[cl_pts]
                    rev_fx <- rev(fx)
                    rev_fy <- rev(fy)
                    starts <- which(
                        abs(rev_fx - cx[[1L]]) <= 0.01 &
                            abs(rev_fy - cy[[1L]]) <= 0.01
                    )
                    matched <- FALSE
                    for (st_i in starts) {
                        idx_cyc <- ((seq_len(n_v) - 1L + st_i - 1L) %% n_v) + 1L
                        if (
                            all(abs(rev_fx[idx_cyc] - cx) <= 0.01) &&
                                all(abs(rev_fy[idx_cyc] - cy) <= 0.01)
                        ) {
                            matched <- TRUE
                            break
                        }
                    }
                    if (!matched) {
                        is_topo_a <- FALSE
                    }
                }
            }

            if (is_topo_a) {
                fl_name <- surf_meta$name[r_fl]
                cl_name <- surf_meta$name[r_cl]
                for (k in seq_len(M - 1L)) {
                    push_chunk(clone_slice(
                        r_cl,
                        k,
                        boundary_objs = storey_expand__suffix_names(
                            fl_name,
                            k + 1L
                        )
                    ))
                    push_chunk(clone_slice(
                        r_fl,
                        k + 1L,
                        boundary_objs = storey_expand__suffix_names(cl_name, k)
                    ))
                }
                next
            }

            # Topology B or C: choose canonical unsplit/fewer-part template.
            if (!need_mid) {
                mid_spec <- storey_expand__middlefloor_spec(surface_table, sid)
                if (is.null(mid_spec)) {
                    storey_expand__abort(sprintf(
                        "Cannot synthesize internal SYS_MIDDLEFLOOR interfaces on storey %d: no KIND=5 construction found in source model.",
                        sid
                    ))
                }
                need_mid <- TRUE
            }

            n_roof_r <- sum(surf_meta$kind[r_cl] == DEST_ENCLOSURE_KIND$roof)
            n_air_r <- sum(
                surf_meta$kind[r_fl] == DEST_ENCLOSURE_KIND$air_floor
            )
            converted_roofs[[s_i]] <- converted_roofs[[s_i]] +
                as.integer((M - 1L) * n_roof_r)
            converted_airfloors[[s_i]] <- converted_airfloors[[s_i]] +
                as.integer((M - 1L) * n_air_r)

            n_cl_planes <- length(unique(surf_meta$plane[r_cl]))
            n_fl_planes <- length(unique(surf_meta$plane[r_fl]))
            # Prefer the side with smaller audited horizontal geometry repair so
            # omitted slivers or simplified notches are not replicated across
            # the M - 1 synthesized internal storey interfaces.
            use_ceiling_template <- if (room_cl_rep < room_fl_rep) {
                TRUE
            } else if (room_fl_rep < room_cl_rep) {
                FALSE
            } else if (n_cl_planes == 1L && n_fl_planes > 1L) {
                TRUE
            } else if (n_fl_planes == 1L && n_cl_planes > 1L) {
                FALSE
            } else {
                length(r_cl) <= length(r_fl)
            }
            tmpl_m <- if (use_ceiling_template) r_cl else r_fl
            tmpl_o_idx <- collapse::fmatch(
                surf_meta$output_id[tmpl_m],
                oid_names
            )

            # Build normalized upward (+Z) and downward (-Z) template slices.
            n_parts <- length(tmpl_o_idx)
            synthesized_ifaces[[s_i]] <- synthesized_ifaces[[s_i]] +
                as.integer((M - 1L) * n_parts)
            room_safe_id <- gsub("[^[:alnum:]_-]", "_", rname)
            up_parts <- vector("list", n_parts)
            dn_parts <- vector("list", n_parts)
            for (p in seq_len(n_parts)) {
                raw_part <- data.table::copy(
                    collapse::ss(surface_table, oid_rows[[tmpl_o_idx[[p]]]])
                )
                if (use_ceiling_template) {
                    up_p <- raw_part
                    dn_p <- storey_expand__flip_face_rows(raw_part)
                } else {
                    dn_p <- raw_part
                    up_p <- storey_expand__flip_face_rows(raw_part)
                }
                up_parts[[p]] <- up_p
                dn_parts[[p]] <- dn_p
            }

            room_oids <- character(2L * (M - 1L) * n_parts)
            oi <- 0L
            for (k in seq_len(M - 1L)) {
                z_iface <- s_zmax + dz_base + (k - 1.0) * H
                for (p in seq_len(n_parts)) {
                    c_name <- sprintf("%s::L%d::IC%d", rname, k, p)
                    f_name <- sprintf("%s::L%d::IF%d", rname, k + 1L, p)
                    c_oid <- sprintf("EXPAND-%s-L%d-IC%d", room_safe_id, k, p)
                    f_oid <- sprintf(
                        "EXPAND-%s-L%d-IF%d",
                        room_safe_id,
                        k + 1L,
                        p
                    )
                    room_oids[[oi + 1L]] <- c_oid
                    room_oids[[oi + 2L]] <- f_oid
                    oi <- oi + 2L

                    up_k <- data.table::copy(up_parts[[p]])
                    data.table::set(
                        up_k,
                        NULL,
                        "POINT_Z",
                        rep(z_iface, nrow(up_k))
                    )
                    data.table::set(up_k, NULL, "NAME", c_name)
                    data.table::set(up_k, NULL, "ORIGINAL_NAME", c_name)
                    data.table::set(up_k, NULL, "OUTPUT_ID", c_oid)
                    data.table::set(
                        up_k,
                        NULL,
                        "ROOM",
                        storey_expand__suffix_names(rname, k)
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "STOREY_NAME",
                        storey_expand__suffix_names(sname, k)
                    )
                    data.table::set(up_k, NULL, "STOREY_MULTIPLIER", 1L)
                    data.table::set(up_k, NULL, "TYPE", "Ceiling")
                    data.table::set(
                        up_k,
                        NULL,
                        "KIND_ENCLOSURE",
                        DEST_ENCLOSURE_KIND$ground_floor
                    )
                    data.table::set(up_k, NULL, "SIDE", mid_spec$ceiling_side)
                    data.table::set(up_k, NULL, "BOUNDARY", "Surface")
                    data.table::set(up_k, NULL, "BOUNDARY_OBJECT", f_name)
                    data.table::set(
                        up_k,
                        NULL,
                        "AZIMUTH",
                        DEST_AZIMUTH_SENTINEL$roof_up
                    )
                    data.table::set(up_k, NULL, "TILT", 0)
                    data.table::set(
                        up_k,
                        NULL,
                        "BASE_CONSTRUCTION",
                        mid_spec$ceiling_base_const
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "CONSTRUCTION",
                        mid_spec$ceiling_base_const
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "INSIDE_SOLAR_ABSORPTANCE",
                        mid_spec$ceiling_inside_solar
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "INSIDE_THERMAL_ABSORPTANCE",
                        mid_spec$ceiling_inside_thermal
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "INSIDE_CONVECTION_COEFFICIENT",
                        mid_spec$ceiling_inside_conv
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "OUTSIDE_SOLAR_ABSORPTANCE",
                        mid_spec$floor_inside_solar
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "OUTSIDE_THERMAL_ABSORPTANCE",
                        mid_spec$floor_inside_thermal
                    )
                    data.table::set(
                        up_k,
                        NULL,
                        "OUTSIDE_CONVECTION_COEFFICIENT",
                        mid_spec$floor_inside_conv
                    )
                    push_chunk(up_k)

                    dn_k <- data.table::copy(dn_parts[[p]])
                    data.table::set(
                        dn_k,
                        NULL,
                        "POINT_Z",
                        rep(z_iface, nrow(dn_k))
                    )
                    data.table::set(dn_k, NULL, "NAME", f_name)
                    data.table::set(dn_k, NULL, "ORIGINAL_NAME", f_name)
                    data.table::set(dn_k, NULL, "OUTPUT_ID", f_oid)
                    data.table::set(
                        dn_k,
                        NULL,
                        "ROOM",
                        storey_expand__suffix_names(rname, k + 1L)
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "STOREY_NAME",
                        storey_expand__suffix_names(sname, k + 1L)
                    )
                    data.table::set(dn_k, NULL, "STOREY_MULTIPLIER", 1L)
                    data.table::set(dn_k, NULL, "TYPE", "Floor")
                    data.table::set(
                        dn_k,
                        NULL,
                        "KIND_ENCLOSURE",
                        DEST_ENCLOSURE_KIND$ground_floor
                    )
                    data.table::set(dn_k, NULL, "SIDE", mid_spec$floor_side)
                    data.table::set(dn_k, NULL, "BOUNDARY", "Surface")
                    data.table::set(dn_k, NULL, "BOUNDARY_OBJECT", c_name)
                    data.table::set(
                        dn_k,
                        NULL,
                        "AZIMUTH",
                        DEST_AZIMUTH_SENTINEL$floor_down
                    )
                    data.table::set(dn_k, NULL, "TILT", 180)
                    data.table::set(
                        dn_k,
                        NULL,
                        "BASE_CONSTRUCTION",
                        mid_spec$floor_base_const
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "CONSTRUCTION",
                        mid_spec$floor_base_const
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "INSIDE_SOLAR_ABSORPTANCE",
                        mid_spec$floor_inside_solar
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "INSIDE_THERMAL_ABSORPTANCE",
                        mid_spec$floor_inside_thermal
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "INSIDE_CONVECTION_COEFFICIENT",
                        mid_spec$floor_inside_conv
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "OUTSIDE_SOLAR_ABSORPTANCE",
                        mid_spec$ceiling_inside_solar
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "OUTSIDE_THERMAL_ABSORPTANCE",
                        mid_spec$ceiling_inside_thermal
                    )
                    data.table::set(
                        dn_k,
                        NULL,
                        "OUTSIDE_CONVECTION_COEFFICIENT",
                        mid_spec$ceiling_inside_conv
                    )
                    push_chunk(dn_k)
                }
            }
            synth_oid_by_room[[r_i]] <- room_oids
        }
        synth_oid_by_st[[pos_s]] <- unlist(synth_oid_by_room, use.names = FALSE)
    }

    synth_oids <- unlist(synth_oid_by_st, use.names = FALSE)
    expanded_surface <- data.table::rbindlist(
        chunks[seq_len(n_chunks)],
        use.names = TRUE
    )
    if (length(synth_oids) > 0L) {
        # Re-orient only synthesized horizontal interfaces to ensure canonical
        # UpperLeftCorner / Counterclockwise winding for EnergyPlus.
        synth_rows <- which(expanded_surface$OUTPUT_ID %in% synth_oids)
        other_rows <- which(!expanded_surface$OUTPUT_ID %in% synth_oids)
        oriented_synth <- geom__orient_polygons_by_group(
            collapse::ss(expanded_surface, synth_rows),
            "OUTPUT_ID",
            south_direction,
            geometry_profile
        )
        expanded_surface <- data.table::rbindlist(
            list(
                collapse::ss(expanded_surface, other_rows),
                oriented_synth
            ),
            use.names = TRUE
        )
    }

    # Reset CONSTRUCTION to BASE_CONSTRUCTION before recomputing reciprocal
    # exposed-face variants across all updated boundary pairs.
    if ("BASE_CONSTRUCTION" %in% names(expanded_surface)) {
        data.table::set(
            expanded_surface,
            NULL,
            "CONSTRUCTION",
            expanded_surface$BASE_CONSTRUCTION
        )
    }
    expanded_surface <- surface_property__assign_constructions(expanded_surface)
    surface__validate_peer_references(expanded_surface)

    g_exp_s <- collapse::GRP(expanded_surface$OUTPUT_ID, sort = FALSE)
    storey_expand__check_names(
        expanded_surface$NAME[g_exp_s$group.starts],
        "BuildingSurface:Detailed"
    )

    surf_records <- surface__object_records(expanded_surface, ep)
    conv_records <- if (identical(surface_convection, "dest")) {
        surface_property__convection_records(expanded_surface)
    }
    record_list <- list(
        surface = if (nrow(surf_records) > 0L) surf_records,
        convection = if (!is.null(conv_records) && nrow(conv_records) > 0L) {
            conv_records
        }
    )

    list(
        surface_table = expanded_surface,
        records = record_list,
        converted_roofs = converted_roofs,
        converted_airfloors = converted_airfloors,
        synthesized_ifaces = synthesized_ifaces
    )
}

# Expand Window or Door subsurface tables and regenerate deferred
# FenestrationSurface:Detailed and SurfaceProperty:ConvectionCoefficients.
storey_expand__subsurfaces <- function(
    sub_table,
    surface_type,
    orig_surface_storey,
    orig_surface_type,
    plan,
    surface_convection
) {
    if (is.null(sub_table) || nrow(sub_table) == 0L) {
        return(list(table = sub_table, records = NULL))
    }
    s_plan <- plan$storeys
    sub_sid <- orig_surface_storey[as.character(sub_table$SURFACE_ID)]
    sub_stype <- orig_surface_type[as.character(sub_table$SURFACE_ID)]
    if (anyNA(sub_sid)) {
        storey_expand__abort(sprintf(
            "Could not resolve storey ownership for %s host surface.",
            tolower(surface_type)
        ))
    }
    s_idx <- collapse::fmatch(sub_sid, s_plan$storey_id)
    sub_mult <- s_plan$multiplier[s_idx]

    bad_horiz <- which(sub_mult > 1L & sub_stype != "Wall")
    if (length(bad_horiz) > 0L) {
        storey_expand__abort(sprintf(
            "Multiplied storey %s(s) on horizontal Floor/Ceiling/Roof host(s) are unsupported: %s.",
            tolower(surface_type),
            paste(unique(sub_table$NAME[bad_horiz]), collapse = ", ")
        ))
    }

    single_rows <- which(sub_mult == 1L)
    multi_rows <- which(sub_mult > 1L)
    n_m_chunks <- if (length(multi_rows) > 0L) {
        sum(s_plan$multiplier[unique(s_idx[multi_rows])])
    } else {
        0L
    }
    chunks <- vector(
        "list",
        as.integer(length(single_rows) > 0L) + n_m_chunks
    )
    ci <- 0L
    if (length(single_rows) > 0L) {
        dt1 <- data.table::copy(collapse::ss(sub_table, single_rows))
        dz <- s_plan$delta_z_base_m[s_idx[single_rows]]
        data.table::set(dt1, NULL, "POINT_Z", as.double(dt1$POINT_Z) + dz)
        ci <- ci + 1L
        chunks[[ci]] <- dt1
    }

    if (length(multi_rows) > 0L) {
        sub_m <- collapse::ss(sub_table, multi_rows)
        m_s_idx <- s_idx[multi_rows]
        g_m_s <- collapse::GRP(m_s_idx, sort = FALSE)
        s_groups <- collapse::gsplit(seq_len(nrow(sub_m)), g_m_s)
        for (gi in seq_along(g_m_s$groups[[1L]])) {
            si <- g_m_s$groups[[1L]][[gi]]
            M <- s_plan$multiplier[[si]]
            H <- s_plan$height_m[[si]]
            dz_base <- s_plan$delta_z_base_m[[si]]
            base_dt <- collapse::ss(sub_m, s_groups[[gi]])
            for (k in seq_len(M)) {
                dtk <- data.table::copy(base_dt)
                dz <- dz_base + (k - 1.0) * H
                data.table::set(
                    dtk,
                    NULL,
                    "POINT_Z",
                    as.double(dtk$POINT_Z) + dz
                )
                data.table::set(
                    dtk,
                    NULL,
                    "NAME",
                    storey_expand__suffix_names(dtk$NAME, k)
                )
                data.table::set(
                    dtk,
                    NULL,
                    "SURFACE_NAME",
                    storey_expand__suffix_names(dtk$SURFACE_NAME, k)
                )
                data.table::set(
                    dtk,
                    NULL,
                    "OUTPUT_ID",
                    storey_expand__suffix_names(dtk$OUTPUT_ID, k)
                )
                data.table::set(
                    dtk,
                    NULL,
                    "OUTPUT_PART_ID",
                    storey_expand__suffix_names(dtk$OUTPUT_PART_ID, k)
                )
                has_bnd <- collapse::whichNA(dtk$BOUNDARY_OBJECT, invert = TRUE)
                if (length(has_bnd) > 0L) {
                    data.table::set(
                        dtk,
                        has_bnd,
                        "BOUNDARY_OBJECT",
                        storey_expand__suffix_names(
                            dtk$BOUNDARY_OBJECT[has_bnd],
                            k
                        )
                    )
                }
                ci <- ci + 1L
                chunks[[ci]] <- dtk
            }
        }
    }

    expanded_sub <- data.table::rbindlist(chunks[seq_len(ci)], use.names = TRUE)
    g_sub <- collapse::GRP(expanded_sub$OUTPUT_PART_ID, sort = FALSE)
    storey_expand__check_names(
        expanded_sub$NAME[g_sub$group.starts],
        sprintf("FenestrationSurface:Detailed (%s)", surface_type)
    )

    opening_records <- subsurface__object_records(expanded_sub, surface_type)
    conv_records <- if (identical(surface_convection, "dest")) {
        surface_property__convection_records(expanded_sub, kind = "subsurface")
    }
    record_list <- list(
        opening = if (nrow(opening_records) > 0L) opening_records,
        convection = if (!is.null(conv_records) && nrow(conv_records) > 0L) {
            conv_records
        }
    )
    list(table = expanded_sub, records = record_list)
}

# Clone or translate a deferred long-table record fragment whose objects map
# 1:1 to source rooms (or shading base surfaces). `obj_map` returns for each
# object index `o` in the fragment: list(mult, dz, suffix_k) or copy counts.
storey_expand__clone_record_entry <- function(
    entry,
    obj_copies_list,
    rewrite_fn
) {
    dt <- entry$records
    if (is.null(dt) || nrow(dt) == 0L) {
        return(entry)
    }
    grp <- collapse::GRP(
        list(as.integer(dt$id), as.character(dt$class)),
        sort = FALSE,
        return.groups = TRUE
    )
    n_obj <- grp$N.groups
    row_groups <- collapse::gsplit(seq_len(nrow(dt)), grp)

    comments_list <- if (!is.null(entry$comments)) {
        conv__resolve_fragment_comments(entry$comments, grp, n_obj)
    }

    has_comments <- !is.null(comments_list)
    total_copies <- sum(vapply(
        obj_copies_list,
        function(sp) {
            if (is.null(sp) || sp$mode != "clone") {
                1L
            } else {
                as.integer(sp$mult)
            }
        },
        integer(1L)
    ))
    out_chunks <- vector("list", total_copies)
    out_comments <- if (has_comments) vector("list", total_copies) else list()
    next_id <- 0L

    for (o in seq_len(n_obj)) {
        spec <- obj_copies_list[[o]]
        rows <- row_groups[[o]]
        base_obj <- collapse::ss(dt, rows)
        cmt <- if (has_comments) comments_list[[o]] else NULL

        if (is.null(spec) || spec$mode == "keep") {
            next_id <- next_id + 1L
            obj_copy <- data.table::copy(base_obj)
            data.table::set(
                obj_copy,
                NULL,
                "id",
                rep.int(next_id, nrow(obj_copy))
            )
            out_chunks[[next_id]] <- obj_copy
            if (has_comments) out_comments[[next_id]] <- cmt
        } else if (spec$mode == "rewrite_one") {
            next_id <- next_id + 1L
            obj_copy <- rewrite_fn(data.table::copy(base_obj), spec)
            data.table::set(
                obj_copy,
                NULL,
                "id",
                rep.int(next_id, nrow(obj_copy))
            )
            out_chunks[[next_id]] <- obj_copy
            if (has_comments) out_comments[[next_id]] <- cmt
        } else if (spec$mode == "clone") {
            for (k in seq_len(spec$mult)) {
                next_id <- next_id + 1L
                obj_copy <- rewrite_fn(data.table::copy(base_obj), spec, k)
                data.table::set(
                    obj_copy,
                    NULL,
                    "id",
                    rep.int(next_id, nrow(obj_copy))
                )
                out_chunks[[next_id]] <- obj_copy
                if (has_comments) out_comments[[next_id]] <- cmt
            }
        }
    }

    out_dt <- if (next_id > 0L) {
        data.table::rbindlist(out_chunks[seq_len(next_id)], use.names = TRUE)
    } else {
        dt[0L]
    }
    list(
        records = out_dt,
        comments = if (has_comments) out_comments else NULL
    )
}

# Expand Shading:Zone:Detailed, ShadingProperty:Reflectance, and check
# Shading:Building:Detailed against shifted Z envelopes.
storey_expand__shading <- function(
    shading,
    orig_window_table,
    orig_surface_storey,
    plan
) {
    if (is.null(shading)) {
        return(NULL)
    }
    s_plan <- plan$storeys
    prov <- data.table::copy(shading$facts$table)
    rec <- shading$records

    # Reject standalone Shading:Building:Detailed if any multiplied storey shifts
    # above or intersects the standalone shading elevation range.
    if (!is.null(rec$building_geometry) && nrow(rec$building_geometry) > 0L) {
        bg <- rec$building_geometry
        z_rows <- which(bg$index >= 4L & ((bg$index - 4L) %% 3L == 2L))
        bg_zmax <- max(as.numeric(bg$value[z_rows]), na.rm = TRUE)
        shifted_zmin <- min(
            s_plan$z_min_m[s_plan$multiplier > 1L],
            na.rm = TRUE
        )
        if (is.finite(shifted_zmin) && bg_zmax > shifted_zmin + 1e-4) {
            storey_expand__abort(
                "Standalone Shading:Building:Detailed polygons overlapping or above multiplied storeys are unsupported in storey_multiplier = 'expand'."
            )
        }
    }

    # Build lookup from window SURFACE_NAME -> storey index.
    win_surf_s_idx <- integer()
    if (!is.null(orig_window_table) && nrow(orig_window_table) > 0L) {
        win_u <- unique(orig_window_table[,
            c("SURFACE_NAME", "SURFACE_ID"),
            with = FALSE
        ])
        win_sid <- orig_surface_storey[as.character(win_u$SURFACE_ID)]
        win_surf_s_idx <- stats::setNames(
            collapse::fmatch(win_sid, s_plan$storey_id),
            win_u$SURFACE_NAME
        )
    }

    # Map SHADING_NAME -> storey index via Shading:Zone:Detailed base_surface.
    sh_s_idx_map <- integer()
    if (!is.null(rec$geometry) && nrow(rec$geometry) > 0L) {
        g_sh <- collapse::GRP(rec$geometry$id, sort = FALSE)
        sh_groups <- collapse::gsplit(seq_len(nrow(rec$geometry)), g_sh)
        specs <- lapply(sh_groups, function(rows) {
            dt <- collapse::ss(rec$geometry, rows)
            sh_nm <- dt$value[dt$index == 1L][[1L]]
            base_sf <- dt$value[dt$index == 2L][[1L]]
            si <- unname(win_surf_s_idx[base_sf])
            if (length(si) != 1L || is.na(si)) {
                storey_expand__abort(sprintf(
                    "Could not resolve storey for Shading:Zone:Detailed '%s'.",
                    sh_nm
                ))
            }
            sh_s_idx_map[[sh_nm]] <<- si
            M <- s_plan$multiplier[[si]]
            if (M == 1L) {
                list(
                    mode = "rewrite_one",
                    dz = s_plan$delta_z_base_m[[si]]
                )
            } else {
                list(
                    mode = "clone",
                    mult = M,
                    dz_base = s_plan$delta_z_base_m[[si]],
                    height = s_plan$height_m[[si]]
                )
            }
        })
        rec$geometry <- storey_expand__clone_record_entry(
            list(records = rec$geometry, comments = NULL),
            specs,
            function(obj, spec, k = 1L) {
                dz <- if (spec$mode == "rewrite_one") {
                    spec$dz
                } else {
                    spec$dz_base + (k - 1.0) * spec$height
                }
                z_rows <- which(
                    obj$index >= 5L & ((obj$index - 5L) %% 3L == 2L)
                )
                if (length(z_rows) > 0L && dz != 0.0) {
                    data.table::set(
                        obj,
                        z_rows,
                        "value",
                        sprintf("%.17g", as.numeric(obj$value[z_rows]) + dz)
                    )
                }
                if (spec$mode == "clone") {
                    nm_row <- which(obj$index %in% c(1L, 2L))
                    data.table::set(
                        obj,
                        nm_row,
                        "value",
                        storey_expand__suffix_names(obj$value[nm_row], k)
                    )
                    if ("name" %in% names(obj)) {
                        data.table::set(
                            obj,
                            NULL,
                            "name",
                            storey_expand__suffix_names(obj$name, k)
                        )
                    }
                }
                obj
            }
        )$records
        sh_names <- rec$geometry$value[rec$geometry$index == 1L]
        storey_expand__check_names(sh_names, "Shading:Zone:Detailed")
    }

    if (!is.null(rec$reflectance) && nrow(rec$reflectance) > 0L) {
        g_rf <- collapse::GRP(rec$reflectance$id, sort = FALSE)
        rf_groups <- collapse::gsplit(seq_len(nrow(rec$reflectance)), g_rf)
        specs <- lapply(rf_groups, function(rows) {
            dt <- collapse::ss(rec$reflectance, rows)
            sh_nm <- dt$value[dt$index == 1L][[1L]]
            si <- unname(sh_s_idx_map[sh_nm])
            if (
                length(si) != 1L || is.na(si) || s_plan$multiplier[[si]] == 1L
            ) {
                list(mode = "keep")
            } else {
                list(mode = "clone", mult = s_plan$multiplier[[si]])
            }
        })
        rec$reflectance <- storey_expand__clone_record_entry(
            list(records = rec$reflectance, comments = NULL),
            specs,
            function(obj, spec, k = 1L) {
                r1 <- which(obj$index == 1L)
                data.table::set(
                    obj,
                    r1,
                    "value",
                    storey_expand__suffix_names(obj$value[r1], k)
                )
                obj
            }
        )$records
    }

    if (!is.null(prov) && nrow(prov) > 0L) {
        si_vec <- unname(as.integer(sh_s_idx_map[prov$SHADING_NAME]))
        m_vec <- rep.int(1L, nrow(prov))
        valid_si <- collapse::whichNA(si_vec, invert = TRUE)
        if (length(valid_si) > 0L) {
            m_vec[valid_si] <- as.integer(s_plan$multiplier[si_vec[valid_si]])
        }
        m_vec[is.na(m_vec) | m_vec < 1L] <- 1L
        if (any(m_vec > 1L)) {
            prov <- data.table::copy(collapse::ss(
                prov,
                rep.int(seq_len(nrow(prov)), m_vec)
            ))
            k_seq <- sequence(m_vec)
            exp_idx <- which(rep.int(m_vec > 1L, m_vec))
            data.table::set(
                prov,
                exp_idx,
                "SHADING_NAME",
                storey_expand__suffix_names(
                    prov$SHADING_NAME[exp_idx],
                    k_seq[exp_idx]
                )
            )
            if ("WINDOW_NAME" %in% names(prov)) {
                has_win <- exp_idx[collapse::whichNA(
                    prov$WINDOW_NAME[exp_idx],
                    invert = TRUE
                )]
                if (length(has_win) > 0L) {
                    data.table::set(
                        prov,
                        has_win,
                        "WINDOW_NAME",
                        storey_expand__suffix_names(
                            prov$WINDOW_NAME[has_win],
                            k_seq[has_win]
                        )
                    )
                }
            }
        }
    }

    conv__result(records = rec, facts = list(table = prov))
}

# Build a fast named lookup vector ROOM_NAME -> multiplier (integer).
storey_expand__room_mult_map <- function(zone_table, plan) {
    s_plan <- plan$storeys
    s_idx <- collapse::fmatch(zone_table$STOREY_NAME, s_plan$storey_name)
    stats::setNames(s_plan$multiplier[s_idx], zone_table$NAME)
}

# Build a fast named lookup vector ROOM_NAME -> sort_rank (integer).
storey_expand__room_rank_map <- function(zone_table, plan) {
    s_plan <- plan$storeys
    s_idx <- collapse::fmatch(zone_table$STOREY_NAME, s_plan$storey_name)
    stats::setNames(s_plan$sort_rank[s_idx], zone_table$NAME)
}

# Generic cloning helper for single-zone deferred record tables/bundles where
# each object maps to a room via a field index (or lookup table on Name).
storey_expand__expand_zone_records <- function(
    record_obj,
    room_mult,
    zone_map_fn,
    suffix_indices_fn,
    context_label
) {
    entries <- conv__flatten_record_entries(record_obj)
    if (length(entries) == 0L) {
        return(NULL)
    }
    out_entries <- vector("list", length(entries))
    for (ei in seq_along(entries)) {
        entry <- entries[[ei]]
        dt <- entry$records
        grp <- collapse::GRP(
            list(as.integer(dt$id), as.character(dt$class)),
            sort = FALSE,
            return.groups = TRUE
        )
        n_obj <- grp$N.groups
        row_groups <- collapse::gsplit(seq_len(nrow(dt)), grp)
        specs <- vector("list", n_obj)
        for (o in seq_len(n_obj)) {
            obj <- collapse::ss(dt, row_groups[[o]])
            cls <- obj$class[[1L]]
            rm_name <- zone_map_fn(obj, cls)
            if (is.null(rm_name) || is.na(rm_name)) {
                specs[[o]] <- list(mode = "keep")
            } else {
                m <- unname(room_mult[rm_name])
                if (length(m) != 1L || is.na(m) || m <= 1L) {
                    specs[[o]] <- list(mode = "keep")
                } else {
                    specs[[o]] <- list(
                        mode = "clone",
                        mult = as.integer(m),
                        indices = suffix_indices_fn(cls, obj)
                    )
                }
            }
        }
        cloned <- storey_expand__clone_record_entry(
            entry,
            specs,
            function(obj, spec, k = 1L) {
                hit <- which(obj$index %in% spec$indices)
                if (length(hit) > 0L) {
                    data.table::set(
                        obj,
                        hit,
                        "value",
                        storey_expand__suffix_names(obj$value[hit], k)
                    )
                }
                obj
            }
        )
        # Validate length/uniqueness of field 1 (Name) for cloned objects.
        if (nrow(cloned$records) > 0L) {
            f1 <- cloned$records$value[cloned$records$index == 1L]
            storey_expand__check_names(f1, context_label, check_unique = FALSE)
        }
        out_entries[[ei]] <- cloned
    }
    out_entries
}

# Expand zone_table and Zone / ZoneList / ZoneGroup records.
storey_expand__zones <- function(ep, zone, plan) {
    if (is.null(zone)) {
        return(NULL)
    }
    s_plan <- plan$storeys
    room <- data.table::copy(zone$facts$table)
    s_idx <- collapse::fmatch(room$STOREY_NAME, s_plan$storey_name)
    room_ord <- order(s_plan$sort_rank[s_idx], seq_len(nrow(room)))
    room <- collapse::ss(room, room_ord)
    s_idx <- s_idx[room_ord]

    m_vec <- as.integer(s_plan$multiplier[s_idx])
    m_vec[is.na(m_vec) | m_vec < 1L] <- 1L
    expanded_room <- data.table::copy(collapse::ss(
        room,
        rep.int(seq_len(nrow(room)), m_vec)
    ))
    k_seq <- sequence(m_vec)
    exp_idx <- which(rep.int(m_vec > 1L, m_vec))
    if (length(exp_idx) > 0L) {
        data.table::set(
            expanded_room,
            exp_idx,
            "NAME",
            storey_expand__suffix_names(
                expanded_room$NAME[exp_idx],
                k_seq[exp_idx]
            )
        )
        data.table::set(
            expanded_room,
            exp_idx,
            "STOREY_NAME",
            storey_expand__suffix_names(
                expanded_room$STOREY_NAME[exp_idx],
                k_seq[exp_idx]
            )
        )
    }
    data.table::set(
        expanded_room,
        NULL,
        "STOREY_MULTIPLIER",
        rep.int(1L, nrow(expanded_room))
    )
    storey_expand__check_names(expanded_room$NAME, "Zone")
    storey_expand__check_names(
        unique(expanded_room$STOREY_NAME),
        "ZoneList / ZoneGroup"
    )
    records <- zone__records_from_table(ep, expanded_room)
    conv__result(records = records, facts = list(table = expanded_room))
}

# Expand Furniture (InternalMass + SurfaceProperty:ConvectionCoefficients),
# keeping shared Material and Construction singletons untouched.
storey_expand__furniture <- function(ep, furniture, room_mult) {
    if (is.null(furniture)) {
        return(NULL)
    }
    mass_zone_idx <- storey_expand__zone_field_index(ep, "InternalMass")
    out <- storey_expand__expand_zone_records(
        furniture$records,
        room_mult,
        zone_map_fn = function(obj, cls) {
            if (cls == "InternalMass") {
                obj$value[obj$index == mass_zone_idx][[1L]]
            } else if (cls == "SurfaceProperty:ConvectionCoefficients") {
                nm <- obj$value[obj$index == 1L][[1L]]
                sub(" DeST Furniture$", "", nm)
            } else {
                NULL
            }
        },
        suffix_indices_fn = function(cls, obj) {
            if (cls == "InternalMass") {
                c(1L, mass_zone_idx)
            } else {
                1L
            }
        },
        context_label = "InternalMass"
    )
    conv__result(
        records = out,
        facts = furniture$facts,
        audit = furniture$audit
    )
}

# Expand DesignSpecification:OutdoorAir objects.
storey_expand__outdoor_air <- function(outdoor_air, room_mult) {
    if (is.null(outdoor_air)) {
        return(NULL)
    }
    tbl <- outdoor_air$facts$table
    name_to_room <- stats::setNames(
        tbl$ROOM_NAME,
        tbl$ENERGYPLUS_OUTDOOR_AIR_NAME
    )
    out <- storey_expand__expand_zone_records(
        outdoor_air$records,
        room_mult,
        zone_map_fn = function(obj, cls) {
            unname(name_to_room[obj$value[obj$index == 1L][[1L]]])
        },
        suffix_indices_fn = function(cls, obj) 1L,
        context_label = "DesignSpecification:OutdoorAir"
    )
    conv__result(records = out, facts = outdoor_air$facts)
}

# Expand a per-zone fact data.table across storey multipliers, suffixing each
# named zone/object column cleanly for multiplied layers.
storey_expand__zone_table <- function(
    dt,
    room_mult,
    suffix_cols = "zone_name"
) {
    if (is.null(dt) || nrow(dt) == 0L) {
        return(dt)
    }
    m <- unname(as.integer(room_mult[dt$zone_name]))
    m[is.na(m) | m < 1L] <- 1L
    if (all(m == 1L)) {
        return(data.table::copy(dt))
    }
    out <- data.table::copy(collapse::ss(dt, rep.int(seq_len(nrow(dt)), m)))
    k_seq <- sequence(m)
    exp_idx <- which(rep.int(m > 1L, m))
    for (col in suffix_cols) {
        vals <- out[[col]][exp_idx]
        keep <- collapse::whichNA(vals, invert = TRUE)
        if (length(keep) > 0L) {
            tgt <- exp_idx[keep]
            data.table::set(
                out,
                tgt,
                col,
                storey_expand__suffix_names(vals[keep], k_seq[tgt])
            )
        }
    }
    out
}

# Expand ZoneControl:Thermostat records, thermostat_records, and
# thermostat_tolerance_records.
storey_expand__thermostat <- function(ep, thermostat, room_mult) {
    if (is.null(thermostat)) {
        return(NULL)
    }
    ctrl_zone_idx <- storey_expand__zone_field_index(
        ep,
        "ZoneControl:Thermostat"
    )
    out <- storey_expand__expand_zone_records(
        thermostat$records,
        room_mult,
        zone_map_fn = function(obj, cls) {
            if (cls == "ZoneControl:Thermostat") {
                obj$value[obj$index == ctrl_zone_idx][[1L]]
            } else {
                NULL
            }
        },
        suffix_indices_fn = function(cls, obj) c(1L, ctrl_zone_idx),
        context_label = "ZoneControl:Thermostat"
    )

    facts <- thermostat$facts
    facts$thermostat_records <- storey_expand__zone_table(
        thermostat$facts$thermostat_records,
        room_mult,
        suffix_cols = c("zone_name", "control_name")
    )
    facts$thermostat_tolerance_records <- storey_expand__zone_table(
        thermostat$facts$thermostat_tolerance_records,
        room_mult,
        suffix_cols = "zone_name"
    )
    conv__result(records = out, facts = facts)
}

# Expand ZoneControl:Humidistat, ZoneHVAC:IdealLoadsAirSystem,
# ZoneHVAC:EquipmentList, ZoneHVAC:EquipmentConnections, and ideal_loads_records.
storey_expand__ideal_loads <- function(ep, ideal_loads, room_mult) {
    if (is.null(ideal_loads)) {
        return(NULL)
    }
    tbl <- ideal_loads$facts$table
    il_to_room <- stats::setNames(
        tbl$ROOM_NAME,
        tbl$ENERGYPLUS_IDEAL_LOADS_NAME
    )
    eq_to_room <- stats::setNames(
        tbl$ROOM_NAME,
        tbl$ENERGYPLUS_EQUIPMENT_LIST_NAME
    )

    hum_zone_idx <- storey_expand__zone_field_index(
        ep,
        "ZoneControl:Humidistat"
    )
    il_idx <- storey_expand__field_indices(
        ep,
        "ZoneHVAC:IdealLoadsAirSystem",
        c(
            "Name",
            "Zone Supply Air Node Name",
            "Zone Exhaust Air Node Name",
            "Design Specification Outdoor Air Object Name"
        )
    )
    eq_idx <- storey_expand__field_indices(
        ep,
        "ZoneHVAC:EquipmentList",
        c("Name", "Zone Equipment 1 Name")
    )
    conn_idx <- storey_expand__field_indices(
        ep,
        "ZoneHVAC:EquipmentConnections",
        c(
            "Zone Name",
            "Zone Conditioning Equipment List Name",
            "Zone Air Inlet Node or NodeList Name",
            "Zone Air Exhaust Node or NodeList Name",
            "Zone Air Node Name",
            "Zone Return Air Node or NodeList Name"
        )
    )

    out <- storey_expand__expand_zone_records(
        ideal_loads$records,
        room_mult,
        zone_map_fn = function(obj, cls) {
            if (cls == "ZoneControl:Humidistat") {
                obj$value[obj$index == hum_zone_idx][[1L]]
            } else if (cls == "ZoneHVAC:IdealLoadsAirSystem") {
                unname(il_to_room[obj$value[obj$index == il_idx[["Name"]]][[
                    1L
                ]]])
            } else if (cls == "ZoneHVAC:EquipmentList") {
                unname(eq_to_room[obj$value[obj$index == eq_idx[["Name"]]][[
                    1L
                ]]])
            } else if (cls == "ZoneHVAC:EquipmentConnections") {
                obj$value[obj$index == conn_idx[["Zone Name"]]][[1L]]
            } else {
                NULL
            }
        },
        suffix_indices_fn = function(cls, obj) {
            if (cls == "ZoneControl:Humidistat") {
                c(1L, hum_zone_idx)
            } else if (cls == "ZoneHVAC:IdealLoadsAirSystem") {
                cands <- unname(il_idx)
                cands[
                    cands %in% obj$index[nzchar(obj$value) & !is.na(obj$value)]
                ]
            } else if (cls == "ZoneHVAC:EquipmentList") {
                unname(eq_idx)
            } else if (cls == "ZoneHVAC:EquipmentConnections") {
                unname(conn_idx)
            } else {
                integer()
            }
        },
        context_label = "IdealLoads"
    )

    il_out <- storey_expand__zone_table(
        ideal_loads$facts$ideal_loads_records,
        room_mult,
        suffix_cols = c("zone_name", "object_name")
    )

    facts <- ideal_loads$facts
    facts$ideal_loads_records <- il_out
    conv__result(records = out, facts = facts)
}

# Expand ZoneVentilation:DesignFlowRate and ZoneCrossMixing (same-storey cloned
# 1..M; cross-storey allowed only between adjacent boundary copies; cross-storey
# spanning non-adjacent levels when any touched/intermediate storey has M > 1
# fails closed).
storey_expand__ventilation <- function(
    ep,
    ventilation,
    room_mult,
    room_rank
) {
    if (is.null(ventilation)) {
        return(NULL)
    }
    vent_zone_idx <- storey_expand__zone_field_index(
        ep,
        "ZoneVentilation:DesignFlowRate"
    )
    mix_idx <- c(
        "Name" = 1L,
        "Zone Name" = storey_expand__zone_field_index(ep, "ZoneCrossMixing"),
        "Source Zone Name" = storey_expand__first_field_index(
            ep,
            "ZoneCrossMixing",
            c("Source Zone or Space Name", "Source Zone Name")
        )
    )

    entries <- conv__flatten_record_entries(ventilation$records)
    out_entries <- vector("list", length(entries))
    for (ei in seq_along(entries)) {
        entry <- entries[[ei]]
        dt <- entry$records
        grp <- collapse::GRP(
            list(as.integer(dt$id), as.character(dt$class)),
            sort = FALSE,
            return.groups = TRUE
        )
        n_obj <- grp$N.groups
        row_groups <- collapse::gsplit(seq_len(nrow(dt)), grp)
        specs <- vector("list", n_obj)

        for (o in seq_len(n_obj)) {
            obj <- collapse::ss(dt, row_groups[[o]])
            cls <- obj$class[[1L]]
            if (cls == "ZoneVentilation:DesignFlowRate") {
                rm <- obj$value[obj$index == vent_zone_idx][[1L]]
                m <- unname(room_mult[rm])
                if (length(m) == 1L && !is.na(m) && m > 1L) {
                    specs[[o]] <- list(
                        mode = "clone",
                        mult = as.integer(m),
                        cls = cls
                    )
                } else {
                    specs[[o]] <- list(mode = "keep")
                }
            } else if (cls == "ZoneCrossMixing") {
                z1 <- obj$value[obj$index == mix_idx[["Zone Name"]]][[1L]]
                z2 <- obj$value[obj$index == mix_idx[["Source Zone Name"]]][[
                    1L
                ]]
                m1 <- unname(room_mult[z1])
                m2 <- unname(room_mult[z2])
                rk1 <- unname(room_rank[z1])
                rk2 <- unname(room_rank[z2])
                if (
                    length(m1) != 1L ||
                        is.na(m1) ||
                        length(m2) != 1L ||
                        is.na(m2)
                ) {
                    specs[[o]] <- list(mode = "keep")
                } else if (rk1 == rk2) {
                    if (m1 > 1L) {
                        specs[[o]] <- list(
                            mode = "clone",
                            mult = as.integer(m1),
                            cls = cls
                        )
                    } else {
                        specs[[o]] <- list(mode = "keep")
                    }
                } else if (m1 == 1L && m2 == 1L && abs(rk1 - rk2) == 1L) {
                    specs[[o]] <- list(mode = "keep")
                } else if (abs(rk1 - rk2) == 1L) {
                    z1_new <- if (m1 > 1L) {
                        storey_expand__suffix_names(
                            z1,
                            if (rk1 > rk2) 1L else m1
                        )
                    } else {
                        z1
                    }
                    z2_new <- if (m2 > 1L) {
                        storey_expand__suffix_names(
                            z2,
                            if (rk2 > rk1) 1L else m2
                        )
                    } else {
                        z2
                    }
                    specs[[o]] <- list(
                        mode = "rewrite_one",
                        cls = cls,
                        z1 = z1_new,
                        z2 = z2_new
                    )
                } else {
                    storey_expand__abort(sprintf(
                        "Cross-storey ZoneCrossMixing '%s' (%s <-> %s) spans non-adjacent storeys across multiplied levels.",
                        obj$value[obj$index == 1L][[1L]],
                        z1,
                        z2
                    ))
                }
            } else {
                specs[[o]] <- list(mode = "keep")
            }
        }

        cloned <- storey_expand__clone_record_entry(
            entry,
            specs,
            function(obj, spec, k = 1L) {
                if (spec$mode == "rewrite_one") {
                    i1 <- which(obj$index == mix_idx[["Zone Name"]])
                    i2 <- which(obj$index == mix_idx[["Source Zone Name"]])
                    data.table::set(obj, i1, "value", spec$z1)
                    data.table::set(obj, i2, "value", spec$z2)
                } else if (spec$cls == "ZoneVentilation:DesignFlowRate") {
                    hit <- which(obj$index %in% c(1L, vent_zone_idx))
                    data.table::set(
                        obj,
                        hit,
                        "value",
                        storey_expand__suffix_names(obj$value[hit], k)
                    )
                } else if (spec$cls == "ZoneCrossMixing") {
                    hit <- which(obj$index %in% unname(mix_idx))
                    data.table::set(
                        obj,
                        hit,
                        "value",
                        storey_expand__suffix_names(obj$value[hit], k)
                    )
                }
                obj
            }
        )
        if (nrow(cloned$records) > 0L) {
            f1 <- cloned$records$value[cloned$records$index == 1L]
            storey_expand__check_names(
                f1,
                "Ventilation / ZoneCrossMixing",
                check_unique = FALSE
            )
        }
        out_entries[[ei]] <- cloned
    }

    # Expand ventilation_records (used by state_controls__ventilation),
    # mixing_records (used by audit$interzone_mixing), and relation table.
    vr_out <- storey_expand__zone_table(
        ventilation$facts$ventilation_records,
        room_mult,
        suffix_cols = c("zone_name", "object_name")
    )

    mr <- ventilation$audit$mixing_records
    mr_out <- if (!is.null(mr) && nrow(mr) > 0L) {
        mr_chunks <- vector("list", nrow(mr))
        for (i in seq_len(nrow(mr))) {
            z1 <- mr$zone_name[[i]]
            z2 <- mr$source_zone_name[[i]]
            m1 <- unname(room_mult[z1])
            rk1 <- unname(room_rank[z1])
            rk2 <- unname(room_rank[z2])
            if (length(m1) == 1L && !is.na(m1) && !is.na(rk1) && !is.na(rk2)) {
                if (rk1 == rk2 && m1 > 1L) {
                    k_seq <- seq_len(m1)
                    rep_dt <- mr[rep.int(i, m1)]
                    data.table::set(
                        rep_dt,
                        NULL,
                        "zone_name",
                        storey_expand__suffix_names(z1, k_seq)
                    )
                    data.table::set(
                        rep_dt,
                        NULL,
                        "source_zone_name",
                        storey_expand__suffix_names(z2, k_seq)
                    )
                    data.table::set(
                        rep_dt,
                        NULL,
                        "object_name",
                        storey_expand__suffix_names(mr$object_name[[i]], k_seq)
                    )
                    mr_chunks[[i]] <- rep_dt
                } else if (rk1 != rk2) {
                    m2 <- unname(room_mult[z2])
                    row_i <- data.table::copy(mr[i])
                    if (m1 > 1L) {
                        data.table::set(
                            row_i,
                            NULL,
                            "zone_name",
                            storey_expand__suffix_names(
                                z1,
                                if (rk1 > rk2) 1L else m1
                            )
                        )
                    }
                    if (!is.na(m2) && m2 > 1L) {
                        data.table::set(
                            row_i,
                            NULL,
                            "source_zone_name",
                            storey_expand__suffix_names(
                                z2,
                                if (rk2 > rk1) 1L else m2
                            )
                        )
                    }
                    mr_chunks[[i]] <- row_i
                } else {
                    mr_chunks[[i]] <- mr[i]
                }
            } else {
                mr_chunks[[i]] <- mr[i]
            }
        }
        data.table::rbindlist(mr_chunks, use.names = TRUE)
    } else {
        mr
    }

    rel_tbl <- ventilation$facts$table
    rel_out <- if (!is.null(rel_tbl) && nrow(rel_tbl) > 0L) {
        rel_chunks <- vector("list", nrow(rel_tbl))
        for (i in seq_len(nrow(rel_tbl))) {
            row_i <- rel_tbl[i]
            if (!is.na(row_i$SKIP_REASON)) {
                rel_chunks[[i]] <- row_i
                next
            }
            z1 <- row_i$ROOM_NAME
            m1 <- unname(room_mult[z1])
            if (identical(row_i$RELATION_KIND, "outdoor")) {
                if (length(m1) == 1L && !is.na(m1) && m1 > 1L) {
                    k_seq <- seq_len(m1)
                    rep_dt <- row_i[rep.int(1L, m1)]
                    data.table::set(
                        rep_dt,
                        NULL,
                        "ROOM_NAME",
                        storey_expand__suffix_names(z1, k_seq)
                    )
                    data.table::set(
                        rep_dt,
                        NULL,
                        "ENERGYPLUS_NAME",
                        storey_expand__suffix_names(
                            row_i$ENERGYPLUS_NAME,
                            k_seq
                        )
                    )
                    if (!is.na(row_i$RANGE_ENERGYPLUS_NAME)) {
                        data.table::set(
                            rep_dt,
                            NULL,
                            "RANGE_ENERGYPLUS_NAME",
                            storey_expand__suffix_names(
                                row_i$RANGE_ENERGYPLUS_NAME,
                                k_seq
                            )
                        )
                    }
                    rel_chunks[[i]] <- rep_dt
                } else {
                    rel_chunks[[i]] <- row_i
                }
            } else if (identical(row_i$RELATION_KIND, "interzone")) {
                z2 <- row_i$RELA_ROOM_NAME
                rk1 <- unname(room_rank[z1])
                rk2 <- unname(room_rank[z2])
                if (
                    length(m1) == 1L &&
                        !is.na(m1) &&
                        !is.na(rk1) &&
                        !is.na(rk2) &&
                        rk1 == rk2 &&
                        m1 > 1L
                ) {
                    k_seq <- seq_len(m1)
                    rep_dt <- row_i[rep.int(1L, m1)]
                    data.table::set(
                        rep_dt,
                        NULL,
                        "ROOM_NAME",
                        storey_expand__suffix_names(z1, k_seq)
                    )
                    data.table::set(
                        rep_dt,
                        NULL,
                        "RELA_ROOM_NAME",
                        storey_expand__suffix_names(z2, k_seq)
                    )
                    data.table::set(
                        rep_dt,
                        NULL,
                        "ENERGYPLUS_NAME",
                        storey_expand__suffix_names(
                            row_i$ENERGYPLUS_NAME,
                            k_seq
                        )
                    )
                    rel_chunks[[i]] <- rep_dt
                } else if (!is.na(rk1) && !is.na(rk2) && rk1 != rk2) {
                    m2 <- unname(room_mult[z2])
                    cp <- data.table::copy(row_i)
                    if (m1 > 1L) {
                        data.table::set(
                            cp,
                            NULL,
                            "ROOM_NAME",
                            storey_expand__suffix_names(
                                z1,
                                if (rk1 > rk2) 1L else m1
                            )
                        )
                    }
                    if (!is.na(m2) && m2 > 1L) {
                        data.table::set(
                            cp,
                            NULL,
                            "RELA_ROOM_NAME",
                            storey_expand__suffix_names(
                                z2,
                                if (rk2 > rk1) 1L else m2
                            )
                        )
                    }
                    rel_chunks[[i]] <- cp
                } else {
                    rel_chunks[[i]] <- row_i
                }
            } else {
                rel_chunks[[i]] <- row_i
            }
        }
        data.table::rbindlist(rel_chunks, use.names = TRUE)
    } else {
        rel_tbl
    }

    facts <- ventilation$facts
    facts$table <- rel_out
    facts$ventilation_records <- vr_out
    audit <- ventilation$audit
    audit$mixing_records <- mr_out
    conv__result(records = out_entries, facts = facts, audit = audit)
}

# Expand internal gains (People, Lights, ElectricEquipment, OtherEquipment
# lighting ratio & moisture companions, and moisture EMS) plus people_records
# and ems_provenance.
storey_expand__internal_gains <- function(
    ep,
    internal_gains,
    room_mult,
    options
) {
    if (is.null(internal_gains)) {
        return(NULL)
    }
    temperature_feedback <- identical(
        options$occupant_sensible,
        "temperature_feedback"
    )
    people_zone_idx <- storey_expand__zone_field_index(ep, "People")
    lights_zone_idx <- storey_expand__zone_field_index(ep, "Lights")
    equip_zone_idx <- storey_expand__zone_field_index(ep, "ElectricEquipment")
    other_zone_idx <- storey_expand__zone_field_index(ep, "OtherEquipment")
    people_act_idx <- storey_expand__field_indices(
        ep,
        "People",
        "Activity Level Schedule Name"
    )[["Activity Level Schedule Name"]]

    # Map moisture EMS prefixes (e.g. "DeST_Moisture_1", "DeST_People_Moisture_2")
    # -> zone_name from ems_provenance.
    orig_prov <- internal_gains$audit$ems_provenance
    ems_prefix_to_zone <- if (!is.null(orig_prov) && nrow(orig_prov) > 0L) {
        stats::setNames(
            orig_prov$zone_name,
            sub("_Control$", "", orig_prov$program)
        )
    } else {
        character()
    }
    extract_ems_prefix <- function(nm) {
        sub(
            "_(Temperature|Schedule|Area|Power|Control|Manager)$",
            "",
            nm
        )
    }

    # Build deterministic expanded activity schedule mapping when temperature
    # feedback is enabled so each cloned People zone gets its own unique
    # DeST_People_Feedback_<idx>_Activity schedule name.
    pr <- internal_gains$facts$people_records
    act_sched_map <- list()
    pr_out <- pr
    if (!is.null(pr) && nrow(pr) > 0L) {
        if (isTRUE(temperature_feedback)) {
            # Assign one sequential feedback index per unique (expanded_zone, orig_sched).
            pr_chunks <- vector("list", nrow(pr))
            fb_counter <- 0L
            seen_fb <- new.env(hash = TRUE, parent = emptyenv())
            for (i in seq_len(nrow(pr))) {
                z <- pr$zone_name[[i]]
                orig_s <- pr$activity_schedule_name[[i]]
                m <- unname(room_mult[z])
                if (length(m) != 1L || is.na(m) || m <= 1L) {
                    key <- paste0(z, "\r", orig_s)
                    new_s <- seen_fb[[key]]
                    if (is.null(new_s)) {
                        fb_counter <- fb_counter + 1L
                        new_s <- sprintf(
                            "%s%d_Activity",
                            EP_EMS_PREFIXES$people_feedback,
                            fb_counter
                        )
                        seen_fb[[key]] <- new_s
                    }
                    act_sched_map[[paste0(orig_s, "\r1")]] <- new_s
                    row_i <- data.table::copy(pr[i])
                    data.table::set(
                        row_i,
                        NULL,
                        "activity_schedule_name",
                        new_s
                    )
                    pr_chunks[[i]] <- row_i
                } else {
                    k_seq <- seq_len(m)
                    rep_dt <- pr[rep.int(i, m)]
                    new_names <- character(m)
                    for (k in k_seq) {
                        zk <- storey_expand__suffix_names(z, k)
                        key <- paste0(zk, "\r", orig_s)
                        new_s <- seen_fb[[key]]
                        if (is.null(new_s)) {
                            fb_counter <- fb_counter + 1L
                            new_s <- sprintf(
                                "%s%d_Activity",
                                EP_EMS_PREFIXES$people_feedback,
                                fb_counter
                            )
                            seen_fb[[key]] <- new_s
                        }
                        new_names[[k]] <- new_s
                        act_sched_map[[paste0(orig_s, "\r", k)]] <- new_s
                    }
                    data.table::set(
                        rep_dt,
                        NULL,
                        "zone_name",
                        storey_expand__suffix_names(z, k_seq)
                    )
                    data.table::set(
                        rep_dt,
                        NULL,
                        "people_name",
                        storey_expand__suffix_names(pr$people_name[[i]], k_seq)
                    )
                    data.table::set(
                        rep_dt,
                        NULL,
                        "activity_schedule_name",
                        new_names
                    )
                    pr_chunks[[i]] <- rep_dt
                }
            }
            pr_out <- data.table::rbindlist(pr_chunks, use.names = TRUE)
        } else {
            pr_out <- storey_expand__zone_table(
                pr,
                room_mult,
                suffix_cols = c("zone_name", "people_name")
            )
        }
    }

    entries <- conv__flatten_record_entries(internal_gains$records)
    out_entries <- vector("list", length(entries))
    for (ei in seq_along(entries)) {
        entry <- entries[[ei]]
        dt <- entry$records
        grp <- collapse::GRP(
            list(as.integer(dt$id), as.character(dt$class)),
            sort = FALSE,
            return.groups = TRUE
        )
        n_obj <- grp$N.groups
        row_groups <- collapse::gsplit(seq_len(nrow(dt)), grp)
        specs <- vector("list", n_obj)

        for (o in seq_len(n_obj)) {
            obj <- collapse::ss(dt, row_groups[[o]])
            cls <- obj$class[[1L]]
            if (cls == "Schedule:Constant") {
                specs[[o]] <- list(mode = "keep")
            } else if (cls == "People") {
                rm <- obj$value[obj$index == people_zone_idx][[1L]]
                m <- unname(room_mult[rm])
                if (length(m) == 1L && !is.na(m) && m > 1L) {
                    specs[[o]] <- list(
                        mode = "clone",
                        mult = as.integer(m),
                        cls = cls
                    )
                } else if (isTRUE(temperature_feedback)) {
                    specs[[o]] <- list(mode = "rewrite_one", cls = cls)
                } else {
                    specs[[o]] <- list(mode = "keep")
                }
            } else if (
                cls %in% c("Lights", "ElectricEquipment", "OtherEquipment")
            ) {
                z_idx <- switch(
                    cls,
                    Lights = lights_zone_idx,
                    ElectricEquipment = equip_zone_idx,
                    OtherEquipment = other_zone_idx
                )
                rm <- obj$value[obj$index == z_idx][[1L]]
                m <- unname(room_mult[rm])
                if (length(m) == 1L && !is.na(m) && m > 1L) {
                    specs[[o]] <- list(
                        mode = "clone",
                        mult = as.integer(m),
                        cls = cls,
                        z_idx = z_idx
                    )
                } else {
                    specs[[o]] <- list(mode = "keep")
                }
            } else if (startsWith(cls, "EnergyManagementSystem:")) {
                nm <- obj$value[obj$index == 1L][[1L]]
                pref <- extract_ems_prefix(nm)
                rm <- unname(ems_prefix_to_zone[pref])
                m <- if (length(rm) == 1L && !is.na(rm)) {
                    unname(room_mult[rm])
                } else {
                    1L
                }
                if (length(m) == 1L && !is.na(m) && m > 1L) {
                    specs[[o]] <- list(
                        mode = "clone",
                        mult = as.integer(m),
                        cls = cls,
                        prefix = pref
                    )
                } else {
                    specs[[o]] <- list(mode = "keep")
                }
            } else {
                specs[[o]] <- list(mode = "keep")
            }
        }

        cloned <- storey_expand__clone_record_entry(
            entry,
            specs,
            function(obj, spec, k = 1L) {
                cls <- spec$cls
                if (cls == "People") {
                    if (spec$mode == "clone") {
                        hit <- which(obj$index %in% c(1L, people_zone_idx))
                        data.table::set(
                            obj,
                            hit,
                            "value",
                            storey_expand__suffix_names(obj$value[hit], k)
                        )
                    }
                    if (isTRUE(temperature_feedback)) {
                        act_row <- which(obj$index == people_act_idx)
                        if (length(act_row) == 1L) {
                            orig_s <- obj$value[[act_row]]
                            mapped <- act_sched_map[[paste0(orig_s, "\r", k)]]
                            if (!is.null(mapped)) {
                                data.table::set(obj, act_row, "value", mapped)
                            }
                        }
                    }
                } else if (
                    cls %in% c("Lights", "ElectricEquipment", "OtherEquipment")
                ) {
                    hit <- which(obj$index %in% c(1L, spec$z_idx))
                    data.table::set(
                        obj,
                        hit,
                        "value",
                        storey_expand__suffix_names(obj$value[hit], k)
                    )
                } else if (startsWith(cls, "EnergyManagementSystem:")) {
                    pref_old <- paste0(spec$prefix, "_")
                    pref_new <- paste0(spec$prefix, "_L", k, "_")
                    if (cls == "EnergyManagementSystem:Sensor") {
                        r1 <- which(obj$index == 1L)
                        data.table::set(
                            obj,
                            r1,
                            "value",
                            sub(pref_old, pref_new, obj$value[r1], fixed = TRUE)
                        )
                        r3 <- which(obj$index == 3L)
                        if (
                            length(r3) == 1L &&
                                identical(
                                    obj$value[[r3]],
                                    "Zone Air Temperature"
                                )
                        ) {
                            r2 <- which(obj$index == 2L)
                            data.table::set(
                                obj,
                                r2,
                                "value",
                                storey_expand__suffix_names(obj$value[r2], k)
                            )
                        }
                    } else if (
                        cls == "EnergyManagementSystem:InternalVariable"
                    ) {
                        r1 <- which(obj$index == 1L)
                        data.table::set(
                            obj,
                            r1,
                            "value",
                            sub(pref_old, pref_new, obj$value[r1], fixed = TRUE)
                        )
                        r2 <- which(obj$index == 2L)
                        data.table::set(
                            obj,
                            r2,
                            "value",
                            storey_expand__suffix_names(obj$value[r2], k)
                        )
                    } else if (cls == "EnergyManagementSystem:Actuator") {
                        r1 <- which(obj$index == 1L)
                        data.table::set(
                            obj,
                            r1,
                            "value",
                            sub(pref_old, pref_new, obj$value[r1], fixed = TRUE)
                        )
                        r2 <- which(obj$index == 2L)
                        data.table::set(
                            obj,
                            r2,
                            "value",
                            storey_expand__suffix_names(obj$value[r2], k)
                        )
                    } else if (cls == "EnergyManagementSystem:Program") {
                        data.table::set(
                            obj,
                            NULL,
                            "value",
                            gsub(pref_old, pref_new, obj$value, fixed = TRUE)
                        )
                    } else if (
                        cls == "EnergyManagementSystem:ProgramCallingManager"
                    ) {
                        r_nm <- which(obj$index %in% c(1L, 3L))
                        data.table::set(
                            obj,
                            r_nm,
                            "value",
                            sub(
                                pref_old,
                                pref_new,
                                obj$value[r_nm],
                                fixed = TRUE
                            )
                        )
                    }
                }
                obj
            }
        )
        if (nrow(cloned$records) > 0L) {
            f1 <- cloned$records$value[cloned$records$index == 1L]
            storey_expand__check_names(
                f1,
                "InternalGains",
                check_unique = FALSE
            )
        }
        out_entries[[ei]] <- cloned
    }

    # Expand moisture EMS provenance.
    prov_out <- if (!is.null(orig_prov) && nrow(orig_prov) > 0L) {
        m <- unname(as.integer(room_mult[orig_prov$zone_name]))
        m[is.na(m) | m < 1L] <- 1L
        if (all(m == 1L)) {
            data.table::copy(orig_prov)
        } else {
            out_p <- data.table::copy(collapse::ss(
                orig_prov,
                rep.int(seq_len(nrow(orig_prov)), m)
            ))
            k_seq <- sequence(m)
            exp_idx <- which(rep.int(m > 1L, m))
            pref <- sub("_Control$", "", out_p$program[exp_idx])
            data.table::set(
                out_p,
                exp_idx,
                "program",
                paste0(pref, "_L", k_seq[exp_idx], "_Control")
            )
            data.table::set(
                out_p,
                exp_idx,
                "zone_name",
                storey_expand__suffix_names(
                    out_p$zone_name[exp_idx],
                    k_seq[exp_idx]
                )
            )
            data.table::set(
                out_p,
                exp_idx,
                "object_name",
                storey_expand__suffix_names(
                    out_p$object_name[exp_idx],
                    k_seq[exp_idx]
                )
            )
            out_p
        }
    } else {
        orig_prov
    }

    facts <- internal_gains$facts
    facts$people_records <- pr_out
    audit <- internal_gains$audit
    audit$ems_provenance <- prov_out
    conv__result(records = out_entries, facts = facts, audit = audit)
}

# Build concise IDF Version comment line describing storey expansion totals.
storey_expand__comments <- function(storey_expansion) {
    if (
        is.null(storey_expansion) ||
            !identical(storey_expansion$mode, "expand")
    ) {
        return(character())
    }
    st <- storey_expansion$storeys
    tot <- storey_expansion$totals
    n_multi <- if (is.data.frame(st) && nrow(st) > 0L) {
        sum(st$multiplier > 1L)
    } else {
        0L
    }
    n_roof <- if (is.data.frame(st) && nrow(st) > 0L) {
        sum(st$converted_internal_roofs)
    } else {
        0L
    }
    n_air <- if (is.data.frame(st) && nrow(st) > 0L) {
        sum(st$converted_internal_airfloors)
    } else {
        0L
    }
    sprintf(
        "destep storey expansion: expanded %d storey(s) (%d -> %d zones; floor area %.2f m2; volume %.2f m3; converted %d internal roof(s), %d internal airfloor(s))",
        as.integer(n_multi),
        as.integer(tot$source_zones),
        as.integer(tot$expanded_zones),
        as.numeric(tot$expanded_floor_area_m2),
        as.numeric(tot$expanded_volume_m3),
        as.integer(n_roof),
        as.integer(n_air)
    )
}

# Apply Z-stacking, boundary rewiring, and object/fact cloning for
# storey_multiplier = "expand" before const__convert() and state_controls__apply().
storey_expand__apply <- function(
    dest,
    ep,
    zone,
    surface,
    window,
    door,
    shading,
    furniture,
    ventilation,
    thermostat,
    outdoor_air,
    ideal_loads,
    internal_gains,
    hvac,
    surface_convection,
    options
) {
    surface_table <- if (!is.null(surface)) surface$facts$table
    window_table <- if (!is.null(window)) window$facts$table
    door_table <- if (!is.null(door)) door$facts$table
    zone_table <- if (!is.null(zone)) zone$facts$table

    plan <- storey_expand__validate_and_plan(
        dest = dest,
        zone_table = zone_table,
        surface_table = surface_table,
        hvac_mode = hvac,
        geometry_repairs = if (!is.null(surface)) {
            surface$audit$geometry_repairs
        }
    )

    # Record original surface ID -> (STOREY_ID, TYPE) before expansion rewrites.
    orig_surface_storey <- integer()
    orig_surface_type <- character()
    if (!is.null(surface_table) && nrow(surface_table) > 0L) {
        u_sf <- unique(surface_table[,
            c("ID", "STOREY_ID", "TYPE"),
            with = FALSE
        ])
        orig_surface_storey <- stats::setNames(
            as.integer(u_sf$STOREY_ID),
            as.character(u_sf$ID)
        )
        orig_surface_type <- stats::setNames(
            as.character(u_sf$TYPE),
            as.character(u_sf$ID)
        )
    }

    room_mult <- if (!is.null(zone_table) && nrow(zone_table) > 0L) {
        storey_expand__room_mult_map(zone_table, plan)
    } else {
        integer()
    }
    room_rank <- if (!is.null(zone_table) && nrow(zone_table) > 0L) {
        storey_expand__room_rank_map(zone_table, plan)
    } else {
        integer()
    }

    exp_zone <- storey_expand__zones(ep, zone, plan)
    exp_surface_res <- storey_expand__surfaces(
        dest = dest,
        ep = ep,
        surface_table = surface_table,
        plan = plan,
        geometry_profile = eplus_geom__profile(ep$version()),
        surface_convection = surface_convection
    )
    exp_surface <- if (!is.null(surface)) {
        conv__result(
            records = exp_surface_res$records,
            facts = list(table = exp_surface_res$surface_table),
            audit = list(
                boundary_diagnostics = audit__empty_surface_boundaries(),
                geometry_repairs = surface$audit$geometry_repairs
            )
        )
    }
    exp_window <- if (!is.null(window)) {
        w_res <- storey_expand__subsurfaces(
            sub_table = window_table,
            surface_type = "Window",
            orig_surface_storey = orig_surface_storey,
            orig_surface_type = orig_surface_type,
            plan = plan,
            surface_convection = surface_convection
        )
        conv__result(
            records = w_res$records,
            facts = list(table = w_res$table)
        )
    }
    exp_door <- if (!is.null(door)) {
        d_res <- storey_expand__subsurfaces(
            sub_table = door_table,
            surface_type = "Door",
            orig_surface_storey = orig_surface_storey,
            orig_surface_type = orig_surface_type,
            plan = plan,
            surface_convection = surface_convection
        )
        conv__result(
            records = d_res$records,
            facts = list(table = d_res$table)
        )
    }
    exp_shading <- storey_expand__shading(
        shading = shading,
        orig_window_table = window_table,
        orig_surface_storey = orig_surface_storey,
        plan = plan
    )
    exp_furniture <- storey_expand__furniture(ep, furniture, room_mult)
    exp_outdoor_air <- storey_expand__outdoor_air(outdoor_air, room_mult)
    exp_thermostat <- storey_expand__thermostat(ep, thermostat, room_mult)
    exp_ideal_loads <- storey_expand__ideal_loads(ep, ideal_loads, room_mult)
    exp_ventilation <- storey_expand__ventilation(
        ep = ep,
        ventilation = ventilation,
        room_mult = room_mult,
        room_rank = room_rank
    )
    exp_internal_gains <- storey_expand__internal_gains(
        ep = ep,
        internal_gains = internal_gains,
        room_mult = room_mult,
        options = options
    )

    # Check shared AllShadingAndHTSurfNames uniqueness across expanded
    # BuildingSurface:Detailed, FenestrationSurface:Detailed, and Shading:*.
    all_geom_names <- c(
        if (
            !is.null(exp_surface_res$surface_table) &&
                nrow(exp_surface_res$surface_table) > 0L
        ) {
            unique(exp_surface_res$surface_table$NAME)
        },
        if (!is.null(exp_window) && nrow(exp_window$facts$table) > 0L) {
            unique(exp_window$facts$table$NAME)
        },
        if (!is.null(exp_door) && nrow(exp_door$facts$table) > 0L) {
            unique(exp_door$facts$table$NAME)
        },
        if (!is.null(exp_shading) && nrow(exp_shading$facts$table) > 0L) {
            unique(exp_shading$facts$table$SHADING_NAME)
        }
    )
    storey_expand__check_names(
        all_geom_names,
        "AllShadingAndHTSurfNames",
        check_unique = TRUE
    )

    # Build per-storey audit summary and global area/volume invariants.
    st_tbl <- data.table::copy(plan$storeys)
    data.table::set(
        st_tbl,
        NULL,
        "expanded_zones",
        as.integer(st_tbl$rooms * st_tbl$multiplier)
    )
    data.table::set(
        st_tbl,
        NULL,
        "converted_internal_roofs",
        as.integer(exp_surface_res$converted_roofs)
    )
    data.table::set(
        st_tbl,
        NULL,
        "converted_internal_airfloors",
        as.integer(exp_surface_res$converted_airfloors)
    )
    data.table::set(
        st_tbl,
        NULL,
        "synthesized_internal_interfaces",
        as.integer(exp_surface_res$synthesized_ifaces)
    )
    data.table::set(st_tbl, NULL, "sort_rank", NULL)

    exp_z_tbl <- if (!is.null(exp_zone)) exp_zone$facts$table else NULL
    src_z_count <- if (!is.null(zone_table)) nrow(zone_table) else 0L
    exp_z_count <- if (!is.null(exp_z_tbl)) nrow(exp_z_tbl) else 0L
    expected_area <- if (!is.null(zone_table) && nrow(zone_table) > 0L) {
        sum(
            as.numeric(zone_table$AREA) *
                as.numeric(zone_table$STOREY_MULTIPLIER)
        )
    } else {
        0.0
    }
    expanded_area <- if (!is.null(exp_z_tbl) && nrow(exp_z_tbl) > 0L) {
        sum(as.numeric(exp_z_tbl$AREA))
    } else {
        0.0
    }
    expected_vol <- if (!is.null(zone_table) && nrow(zone_table) > 0L) {
        sum(
            as.numeric(zone_table$VOLUME) *
                as.numeric(zone_table$STOREY_MULTIPLIER)
        )
    } else {
        0.0
    }
    expanded_vol <- if (!is.null(exp_z_tbl) && nrow(exp_z_tbl) > 0L) {
        sum(as.numeric(exp_z_tbl$VOLUME))
    } else {
        0.0
    }

    audit <- list(
        mode = "expand",
        storeys = st_tbl,
        totals = list(
            source_zones = as.integer(src_z_count),
            expanded_zones = as.integer(exp_z_count),
            expected_floor_area_m2 = expected_area,
            expanded_floor_area_m2 = expanded_area,
            expected_volume_m3 = expected_vol,
            expanded_volume_m3 = expanded_vol
        )
    )

    list(
        zone = exp_zone,
        surface = exp_surface,
        surface_table = exp_surface_res$surface_table,
        window = exp_window,
        window_table = if (!is.null(exp_window)) exp_window$facts$table,
        door = exp_door,
        door_table = if (!is.null(exp_door)) exp_door$facts$table,
        shading = exp_shading,
        furniture = exp_furniture,
        outdoor_air = exp_outdoor_air,
        thermostat = exp_thermostat,
        ideal_loads = exp_ideal_loads,
        ventilation = exp_ventilation,
        internal_gains = exp_internal_gains,
        audit = audit
    )
}
