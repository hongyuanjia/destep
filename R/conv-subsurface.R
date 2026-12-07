# Split windows with the exact host parts produced by surface conversion. The
# same deterministic part number is used on both sides of an interzone opening,
# allowing reciprocal FenestrationSurface references after clipping.
subsurface__split_by_surface <- function(
    subsurface,
    surface = NULL,
    profile = eplus_geom__profile(),
    source_geometry = NULL,
    preserve_orientation = FALSE,
    return_fast_ids = FALSE
) {
    # Keep a per-source-side invariant before clipping. Checking only whether
    # one piece survives allows a valid window to lose a thin strip silently.
    src_ux <- NULL
    src_uy <- NULL
    src_uz <- NULL
    src_area <- NULL
    if (nrow(subsurface) > 0L) {
        g_exp <- collapse::GRP(subsurface$OUTPUT_ID, sort = FALSE)
        exp_ids <- g_exp$groups[[1L]]
        exp_starts <- g_exp$group.starts
        if (!is.null(source_geometry)) {
            src_match <- if (identical(exp_ids, source_geometry$ids)) {
                seq_along(exp_ids)
            } else {
                collapse::fmatch(exp_ids, source_geometry$ids)
            }
            if (!anyNA(src_match)) {
                src_ux <- source_geometry$ux[src_match]
                src_uy <- source_geometry$uy[src_match]
                src_uz <- source_geometry$uz[src_match]
                src_area <- source_geometry$area[src_match]
            }
        }
        if (is.null(src_area)) {
            exp_newell <- geom__newell_by_group(
                subsurface$POINT_X,
                subsurface$POINT_Y,
                subsurface$POINT_Z,
                g_exp
            )
            src_area <- exp_newell$area
        }
        expected <- data.table::data.table(
            OUTPUT_ID = exp_ids,
            ORIGINAL_NAME = subsurface$ORIGINAL_NAME[exp_starts],
            SOURCE_ID = if ("ID" %in% names(subsurface)) {
                subsurface$ID[exp_starts]
            } else {
                exp_ids
            },
            SOURCE_AREA = src_area
        )
    } else {
        g_exp <- NULL
        expected <- data.table::data.table(
            OUTPUT_ID = subsurface$OUTPUT_ID[0L],
            ORIGINAL_NAME = subsurface$ORIGINAL_NAME[0L],
            SOURCE_ID = if ("ID" %in% names(subsurface)) {
                subsurface$ID[0L]
            } else {
                subsurface$OUTPUT_ID[0L]
            },
            SOURCE_AREA = numeric()
        )
    }
    fast_output_ids <- expected$OUTPUT_ID[0L]
    all_fast_unchanged <- FALSE
    if (is.null(surface)) {
        data.table::setalloccol(subsurface)
        data.table::set(
            subsurface,
            NULL,
            "PART",
            if (nrow(subsurface) > 0L) 1L else integer()
        )
        fast_output_ids <- expected$OUTPUT_ID
        all_fast_unchanged <- TRUE
    } else if (nrow(subsurface) > 0L) {
        coordinate_columns <- geom__coordinate_columns()
        # Pre-index host rows by surface ID once to avoid O(N_open * N_surf)
        # table scans inside the per-subsurface grouping loop.
        g_surf <- if (nrow(surface) > 0L) {
            collapse::GRP(surface$ID, sort = FALSE)
        }
        surf_ids <- if (!is.null(g_surf)) {
            g_surf$groups[[1L]]
        } else {
            surface$ID[0L]
        }
        surf_rows <- if (!is.null(g_surf)) {
            collapse::gsplit(seq_len(nrow(surface)), g_surf)
        } else {
            list()
        }
        surf_x <- as.double(surface$POINT_X)
        surf_y <- as.double(surface$POINT_Y)
        surf_z <- as.double(surface$POINT_Z)
        surf_part <- surface$PART
        surf_name <- surface$NAME
        sub_x <- as.double(subsurface$POINT_X)
        sub_y <- as.double(subsurface$POINT_Y)
        sub_z <- as.double(subsurface$POINT_Z)

        # Cache per-host part partitions and polygon frames across openings on
        # the same host wall so multi-window walls compute host geometry once.
        host_cache <- vector("list", length(surf_ids))
        get_host_info <- function(host_idx) {
            cached <- host_cache[[host_idx]]
            if (!is.null(cached)) {
                return(cached)
            }
            host_row_ids <- surf_rows[[host_idx]]
            g_part <- collapse::GRP(surf_part[host_row_ids], sort = FALSE)
            part_ids <- g_part$groups[[1L]]
            part_row_groups <- collapse::gsplit(host_row_ids, g_part)
            part_names <- surf_name[vapply(
                part_row_groups,
                `[[`,
                integer(1L),
                1L
            )]
            info <- list(
                part_ids = part_ids,
                part_row_groups = part_row_groups,
                part_names = part_names,
                part_geom = vector("list", length(part_ids))
            )
            host_cache[[host_idx]] <<- info
            info
        }
        get_part_geom <- function(host_idx, h_info, p_idx) {
            cached <- h_info$part_geom[[p_idx]]
            if (!is.null(cached)) {
                return(cached)
            }
            p_rows <- h_info$part_row_groups[[p_idx]]
            p_xyz <- cbind(surf_x[p_rows], surf_y[p_rows], surf_z[p_rows])
            pg <- geom__prepare_convex_host(p_xyz, profile)
            host_cache[[host_idx]]$part_geom[[p_idx]] <<- pg
            pg
        }

        sub_row_groups <- collapse::gsplit(seq_len(nrow(subsurface)), g_exp)
        n_sub <- length(sub_row_groups)
        fast_rows <- vector("list", n_sub)
        fast_part <- integer(n_sub)
        fast_surf_name <- character(n_sub)
        fast_hit <- logical(n_sub)
        slow_results <- vector("list", n_sub)

        for (i in seq_len(n_sub)) {
            s_rows <- sub_row_groups[[i]]
            first_row <- s_rows[[1L]]
            host_idx <- collapse::fmatch(
                subsurface$SURFACE_ID[[first_row]],
                surf_ids
            )
            if (is.na(host_idx)) {
                stop(sprintf(
                    "Could not find the EnergyPlus host for DeST subsurface '%s'.",
                    subsurface$ORIGINAL_NAME[[first_row]]
                ))
            }
            h_info <- get_host_info(host_idx)
            part_ids <- h_info$part_ids

            # Fast path: single convex planar host part and strictly interior
            # coplanar 4-vertex rectangular opening. Reuses precomputed Newell
            # normal/area when supplied and preserves already-oriented vertex
            # order instead of running a discarded sprintf canonicalization.
            if (length(part_ids) == 1L && length(s_rows) == 4L) {
                pg <- get_part_geom(host_idx, h_info, 1L)
                rot <- geom__interior_rectangle_order(
                    cbind(sub_x[s_rows], sub_y[s_rows], sub_z[s_rows]),
                    pg,
                    profile,
                    unit_normal = if (!is.null(src_ux)) {
                        c(src_ux[[i]], src_uy[[i]], src_uz[[i]])
                    } else {
                        NULL
                    },
                    area = if (!is.null(src_area)) src_area[[i]] else NULL,
                    canonical = !isTRUE(preserve_orientation)
                )
                if (!is.null(rot)) {
                    fast_rows[[i]] <- s_rows[rot]
                    fast_part[[i]] <- part_ids[[1L]]
                    fast_surf_name[[i]] <- h_info$part_names[[1L]]
                    fast_hit[[i]] <- TRUE
                    next
                }
            }

            source <- collapse::ss(subsurface, s_rows)
            part_row_groups <- h_info$part_row_groups
            part <- lapply(seq_along(part_ids), function(p_idx) {
                part_id <- part_ids[[p_idx]]
                host_part <- collapse::ss(surface, part_row_groups[[p_idx]])
                pg <- get_part_geom(host_idx, h_info, p_idx)
                clipped <- geom__clip_polygon(
                    source,
                    host_part,
                    profile,
                    prepared_host = pg
                )
                if (is.null(clipped)) {
                    return(NULL)
                }
                # Canonical winding and start coordinates make reciprocal subsurface
                # sides choose the same diagonal and subpart numbering.
                clipped <- geom__canonicalize_polygon(
                    clipped,
                    profile$normal_magnitude
                )
                # Preserve rectangles as one EnergyPlus subsurface. Other
                # polygons are triangulated because EnergyPlus may replace a
                # four-sided non-rectangle with an equivalent rectangle.
                clipped_part <- if (
                    nrow(clipped) <= 3L ||
                        geom__polygon_is_rectangle(
                            clipped,
                            angle_tolerance = profile$angle,
                            distance_tolerance = profile$coordinate_distance,
                            planarity_tolerance = profile$planarity_distance
                        )
                ) {
                    list(clipped)
                } else {
                    if (!geom__polygon_is_convex(clipped, profile$angle)) {
                        stop(paste(
                            "DeST windows with concave polygons are not",
                            "supported by EnergyPlus subsurface conversion."
                        ))
                    }
                    # The clipped subject and host are convex, so a canonical
                    # first-vertex fan stays inside the polygon and is identical
                    # for reciprocal room-side copies.
                    lapply(
                        seq.int(2L, nrow(clipped) - 1L),
                        function(index) {
                            value <- data.table::copy(
                                clipped[c(1L, index, index + 1L)]
                            )
                            data.table::set(value, NULL, "POINT_NO", 0:2)
                            value
                        }
                    )
                }
                metadata <- source[
                    1L,
                    setdiff(names(source), coordinate_columns),
                    with = FALSE
                ]
                data.table::rbindlist(lapply(
                    seq_along(clipped_part),
                    function(index) {
                        value <- clipped_part[[index]]
                        part_metadata <- data.table::copy(metadata)
                        data.table::setalloccol(part_metadata)
                        data.table::set(
                            part_metadata,
                            NULL,
                            "PART",
                            part_id
                        )
                        data.table::set(
                            part_metadata,
                            NULL,
                            "SUBPART",
                            index
                        )
                        data.table::set(
                            part_metadata,
                            NULL,
                            "SURFACE_NAME",
                            host_part$NAME[[1L]]
                        )
                        cbind(part_metadata[rep(1L, nrow(value))], value)
                    }
                ))
            })
            slow_results[[i]] <- data.table::rbindlist(part, fill = TRUE)
        }

        combined <- list()
        fast_idx <- which(fast_hit)
        slow_idx <- which(!fast_hit)
        fast_output_ids <- expected$OUTPUT_ID[fast_idx]
        all_fast_unchanged <- length(slow_idx) == 0L
        if (length(fast_idx) > 0L) {
            fast_dt <- collapse::ss(
                subsurface,
                unlist(fast_rows[fast_idx], use.names = FALSE)
            )
            data.table::setalloccol(fast_dt)
            data.table::set(
                fast_dt,
                NULL,
                "PART",
                rep(fast_part[fast_idx], each = 4L)
            )
            data.table::set(fast_dt, NULL, "SUBPART", 1L)
            data.table::set(
                fast_dt,
                NULL,
                "SURFACE_NAME",
                rep(fast_surf_name[fast_idx], each = 4L)
            )
            data.table::set(
                fast_dt,
                NULL,
                "POINT_NO",
                rep.int(0:3, length(fast_idx))
            )
            data.table::setcolorder(
                fast_dt,
                c(
                    "OUTPUT_ID",
                    setdiff(
                        names(fast_dt),
                        c("OUTPUT_ID", coordinate_columns)
                    ),
                    "POINT_X",
                    "POINT_Y",
                    "POINT_Z",
                    "POINT_NO"
                )
            )
            combined[[length(combined) + 1L]] <- fast_dt
        }
        if (length(slow_idx) > 0L) {
            slow_non_null <- Filter(
                function(x) !is.null(x) && nrow(x) > 0L,
                slow_results[slow_idx]
            )
            if (length(slow_non_null) > 0L) {
                combined <- c(combined, slow_non_null)
            }
        }
        subsurface <- if (length(combined) > 0L) {
            data.table::rbindlist(combined, use.names = TRUE, fill = TRUE)
        } else {
            subsurface[0L]
        }
    }

    # A subsurface completely outside its converted host indicates inconsistent
    # source geometry or an incorrect host mapping. Failing here prevents a
    # valid DeST opening from disappearing silently during clipping.
    if (!all_fast_unchanged) {
        missing <- expected[!subsurface, on = "OUTPUT_ID"]
        if (nrow(missing) > 0L) {
            stop(sprintf(
                "Could not place DeST subsurface '%s' on any converted host surface.",
                missing$ORIGINAL_NAME[[1L]]
            ))
        }
    }

    if (!"SUBPART" %in% names(subsurface)) {
        data.table::setalloccol(subsurface)
        data.table::set(
            subsurface,
            j = "SUBPART",
            value = if (nrow(subsurface) > 0L) 1L else integer()
        )
    }
    # Hosts are nonoverlapping source-preserving partitions. Consequently the
    # sum of clipped piece areas must equal the original opening; an outside
    # source portion or discarded sub-centimetre strip is an error, not a repair.
    # Fast-path interior rectangles keep their exact 4 source vertices without
    # clipping, so only slow-path pieces need post-clip Newell area checks.
    if (nrow(subsurface) > 0L) {
        if (all_fast_unchanged) {
            output_area <- expected$SOURCE_AREA
        } else {
            output_area <- expected$SOURCE_AREA
            slow_mask <- is.na(collapse::fmatch(
                subsurface$OUTPUT_ID,
                fast_output_ids
            ))
            slow_rows <- collapse::whichv(slow_mask, TRUE)
            if (length(slow_rows) > 0L) {
                g_piece <- collapse::GRP(
                    list(
                        subsurface$OUTPUT_ID[slow_rows],
                        subsurface$PART[slow_rows],
                        subsurface$SUBPART[slow_rows]
                    ),
                    sort = FALSE
                )
                piece_area <- geom__newell_by_group(
                    subsurface$POINT_X[slow_rows],
                    subsurface$POINT_Y[slow_rows],
                    subsurface$POINT_Z[slow_rows],
                    g_piece
                )$area
                g_pieces <- collapse::GRP(g_piece$groups[[1L]], sort = FALSE)
                total_area <- collapse::fsum(
                    piece_area,
                    g = g_pieces,
                    na.rm = FALSE,
                    use.g.names = FALSE
                )
                slow_exp_idx <- collapse::fmatch(
                    g_pieces$groups[[1L]],
                    expected$OUTPUT_ID
                )
                output_area[slow_exp_idx] <- total_area
            }
        }
    } else {
        output_area <- numeric()
    }
    lost <- abs(expected$SOURCE_AREA - output_area) >
        pmax(profile$area, expected$SOURCE_AREA * 1e-8)
    if (any(lost)) {
        row <- which(lost)[[1L]]
        abort(
            sprintf(
                paste(
                    "DeST subsurface '%s' (source ID %s) changes area during host clipping:",
                    "source %.9g m2, output %.9g m2. Check source containment or host partition;",
                    "partial opening loss is not permitted."
                ),
                expected$ORIGINAL_NAME[[row]],
                expected$SOURCE_ID[[row]],
                expected$SOURCE_AREA[[row]],
                output_area[[row]]
            ),
            class = "destep_subsurface_coverage_loss",
            source_id = expected$SOURCE_ID[[row]],
            source_area = expected$SOURCE_AREA[[row]],
            output_area = output_area[[row]]
        )
    }

    data.table::setorderv(
        subsurface,
        c("OUTPUT_ID", "PART", "SUBPART", "POINT_NO")
    )
    if (nrow(subsurface) > 0L) {
        g_out <- collapse::GRP(subsurface$OUTPUT_ID, sort = FALSE)
        # Rows are already ordered by (OUTPUT_ID, PART, SUBPART), so runs of
        # (OUTPUT_ID, PART, SUBPART) are contiguous within each OUTPUT_ID.
        piece_run <- data.table::rleid(
            subsurface$OUTPUT_ID,
            subsurface$PART,
            subsurface$SUBPART
        )
        piece_first <- collapse::ffirst(
            piece_run,
            g_out,
            na.rm = FALSE,
            TRA = "fill"
        )
        piece <- piece_run - piece_first + 1L
        part_count <- collapse::fndistinct(
            piece,
            g_out,
            TRA = "fill",
            na.rm = FALSE
        )
    } else {
        piece <- integer()
        part_count <- integer()
    }
    data.table::set(subsurface, NULL, "PIECE", piece)
    data.table::set(subsurface, NULL, "PART_COUNT", part_count)
    data.table::set(
        subsurface,
        NULL,
        "NAME",
        data.table::fcase(
            subsurface$INTERZONE & subsurface$PART_COUNT > 1L                                            ,
            sprintf("%s [Side %d Part %d]", subsurface$ORIGINAL_NAME, subsurface$SIDE, subsurface$PIECE) ,
            subsurface$INTERZONE                                                                         ,
            sprintf("%s [%d]", subsurface$ORIGINAL_NAME, subsurface$SIDE)                                ,
            subsurface$PART_COUNT > 1L                                                                   ,
            sprintf("%s [Part %d]", subsurface$ORIGINAL_NAME, subsurface$PIECE)                          ,
            default = subsurface$ORIGINAL_NAME
        )
    )
    data.table::set(
        subsurface,
        NULL,
        "BOUNDARY_OBJECT",
        data.table::fcase(
            subsurface$INTERZONE & subsurface$PART_COUNT > 1L                                                 ,
            sprintf("%s [Side %d Part %d]", subsurface$ORIGINAL_NAME, 3L - subsurface$SIDE, subsurface$PIECE) ,
            subsurface$INTERZONE                                                                              ,
            sprintf("%s [%d]", subsurface$ORIGINAL_NAME, 3L - subsurface$SIDE)                                ,
            default = NA_character_
        )
    )
    data.table::set(
        subsurface,
        NULL,
        "OUTPUT_PART_ID",
        sprintf("%s-%d", subsurface$OUTPUT_ID, subsurface$PIECE)
    )
    data.table::setorderv(subsurface, c("OUTPUT_ID", "PIECE", "POINT_NO"))
    if (isTRUE(return_fast_ids)) {
        return(list(table = subsurface, fast_output_ids = fast_output_ids))
    }
    subsurface
}

# Expand one room-facing copy of every DeST subsurface from its SIDE1/SIDE2 source
# columns. A shared implementation keeps exterior and interzone classification
# identical for both directions.
subsurface__expand_side <- function(subsurface, side) {
    checkmate::assert_choice(side, c(1L, 2L))

    # Keep both side mappings explicit. The DeST field names are fixed, and
    # direct data.table column references make the direction of every copied
    # property visible at the call site.
    if (side == 1L) {
        value <- collapse::ss(
            subsurface,
            which(
                !subsurface$SIDE1_SURFACE_TYPE %in%
                    DEST_SURFACE_TYPE$exterior_exposed
            )
        )
        data.table::setalloccol(value)
        data.table::set(value, NULL, "ORIGINAL_NAME", value$NAME)
        data.table::set(value, NULL, "SIDE", 1L)
        data.table::set(value, NULL, "SURFACE_ID", value$SIDE1_SURFACE_ID)
        data.table::set(value, NULL, "SURFACE_NAME", value$SIDE1_SURFACE_NAME)
        data.table::set(value, NULL, "AZIMUTH", value$SIDE1_AZIMUTH)
        data.table::set(value, NULL, "TILT", value$SIDE1_TILT)
        data.table::set(
            value,
            NULL,
            "INSIDE_CONVECTION_COEFFICIENT",
            value$SIDE1_CONVECTION_COEFFICIENT
        )
        data.table::set(
            value,
            NULL,
            "OUTSIDE_CONVECTION_COEFFICIENT",
            value$SIDE2_CONVECTION_COEFFICIENT
        )
        data.table::set(
            value,
            NULL,
            "INTERZONE",
            !value$SIDE2_SURFACE_TYPE %in% DEST_SURFACE_TYPE$exterior_exposed
        )
        data.table::set(value, NULL, "BOUNDARY_OBJECT", NA_character_)
    } else {
        value <- collapse::ss(
            subsurface,
            which(
                !subsurface$SIDE2_SURFACE_TYPE %in%
                    DEST_SURFACE_TYPE$exterior_exposed
            )
        )
        data.table::setalloccol(value)
        data.table::set(value, NULL, "ORIGINAL_NAME", value$NAME)
        data.table::set(value, NULL, "SIDE", 2L)
        data.table::set(value, NULL, "SURFACE_ID", value$SIDE2_SURFACE_ID)
        data.table::set(value, NULL, "SURFACE_NAME", value$SIDE2_SURFACE_NAME)
        data.table::set(value, NULL, "AZIMUTH", value$SIDE2_AZIMUTH)
        data.table::set(value, NULL, "TILT", value$SIDE2_TILT)
        data.table::set(
            value,
            NULL,
            "INSIDE_CONVECTION_COEFFICIENT",
            value$SIDE2_CONVECTION_COEFFICIENT
        )
        data.table::set(
            value,
            NULL,
            "OUTSIDE_CONVECTION_COEFFICIENT",
            value$SIDE1_CONVECTION_COEFFICIENT
        )
        data.table::set(
            value,
            NULL,
            "INTERZONE",
            !value$SIDE1_SURFACE_TYPE %in% DEST_SURFACE_TYPE$exterior_exposed
        )
        data.table::set(value, NULL, "BOUNDARY_OBJECT", NA_character_)
    }
    if (nrow(value) == 0L) {
        return(value)
    }
    value
}

# Read DeST window geometry and resolve the same detailed or aggregate
# aggregate construction used by the construction converter.
window__source_table <- function(dest) {
    window <- DBI::dbGetQuery(
        dest,
        sprintf(
            "
        WITH WIN_CONST AS (
            SELECT
                W.ID,
                CASE
                    WHEN W.WINDOW_CONSTRUCTION != 0 THEN W.WINDOW_CONSTRUCTION
                    ELSE D.LONG
                END AS WINDOW_CONSTRUCTION
            FROM WINDOW W
            LEFT JOIN DEFAULT_SETTING D
            ON W.WINDOW_CONSTRUCTION = 0 AND
               %s
        )
        SELECT
            W.ID           AS ID,
            W.NAME         AS NAME,
            W.TYPE         AS TYPE,
            SW.CNAME       AS CONSTRUCTION,
            E.SIDE1        AS SIDE1_SURFACE_ID,
            H1.NAME        AS SIDE1_SURFACE_NAME,
            S1.TYPE        AS SIDE1_SURFACE_TYPE,
            S1.AZIMUTH     AS SIDE1_AZIMUTH,
            S1.TILT        AS SIDE1_TILT,
            S1.VENTILATION_COEF AS SIDE1_CONVECTION_COEFFICIENT,
            E.SIDE2        AS SIDE2_SURFACE_ID,
            H2.NAME        AS SIDE2_SURFACE_NAME,
            S2.TYPE        AS SIDE2_SURFACE_TYPE,
            S2.AZIMUTH     AS SIDE2_AZIMUTH,
            S2.TILT        AS SIDE2_TILT,
            S2.VENTILATION_COEF AS SIDE2_CONVECTION_COEFFICIENT,
            L.POINT_NO     AS POINT_NO,
            ROUND(P.X, 3)  AS POINT_X,
            ROUND(P.Y, 3)  AS POINT_Y,
            ROUND(P.Z, 3)  AS POINT_Z
        FROM WINDOW W
        LEFT JOIN MAIN_ENCLOSURE E
        ON W.OF_ENCLOSURE = E.ID
        LEFT JOIN SURFACE H1
        ON E.SIDE1 = H1.SURFACE_ID
        LEFT JOIN SURFACE H2
        ON E.SIDE2 = H2.SURFACE_ID
        LEFT JOIN SURFACE S1
        ON W.SIDE1 = S1.SURFACE_ID
        LEFT JOIN SURFACE S2
        ON W.SIDE2 = S2.SURFACE_ID
        LEFT JOIN WIN_CONST WC
        ON W.ID = WC.ID
        LEFT JOIN SYS_WINDOW SW
        ON WC.WINDOW_CONSTRUCTION = SW.WINDOW_ID
        %s
        ORDER BY W.ID, L.POINT_NO
        ",
            sql__default_setting_on("WINDOW", "WINDOW_CONSTRUCTION", "D"),
            sql__plane_loop_points_joins("W.MIDDLE_PLANE", join = "LEFT")
        )
    )

    data.table::setDT(window)

    # The referenced active type must be valid. A SYS_WINDOW reference is not
    # a verified replacement for missing or invalid WINDOW_TYPE_DATA inputs.
    window_type <- window__type_performance(dest)
    if (nrow(window_type) > 0L) {
        idx <- collapse::fmatch(window$ID, window_type$WINDOW_ID)
        matched <- collapse::whichNA(idx, invert = TRUE)
        if (length(matched) > 0L) {
            data.table::set(
                window,
                matched,
                "CONSTRUCTION",
                window_type$TYPE_CONSTRUCTION_NAME[idx[matched]]
            )
        }
    }

    window
}

# Read DeST door geometry and resolve default construction references.
# Keep host references for placement, but read heat-transfer properties from
# the door's own faces. Native DeST uses these independently of the host wall.
door__source_table <- function(dest) {
    has_glazing_fields <- db_has_fields(
        dest,
        "SYS_DOOR",
        c("APP_FLAG", "APP_ID")
    )
    surface_type_expr <- if (has_glazing_fields) {
        "CASE WHEN COALESCE(SD.APP_FLAG, 0) = 1 AND COALESCE(SD.APP_ID, 0) != 0 THEN 'GlassDoor' ELSE 'Door' END"
    } else {
        "'Door'"
    }
    door <- DBI::dbGetQuery(
        dest,
        sprintf(
            "
        WITH DOOR_CONST AS (
            SELECT
                DR.ID,
                CASE
                    WHEN DR.DOOR_CONSTRUCTION != 0 THEN DR.DOOR_CONSTRUCTION
                    ELSE D.LONG
                END AS DOOR_CONSTRUCTION
            FROM DOOR DR
            LEFT JOIN DEFAULT_SETTING D
            ON DR.DOOR_CONSTRUCTION = 0 AND
               %s
        )
        SELECT
            DR.ID          AS ID,
            DR.NAME        AS NAME,
            SD.CNAME       AS CONSTRUCTION,
            %s             AS SURFACE_TYPE,
            E.SIDE1        AS SIDE1_SURFACE_ID,
            H1.NAME        AS SIDE1_SURFACE_NAME,
            H1.TYPE        AS SIDE1_SURFACE_TYPE,
            H1.AZIMUTH     AS SIDE1_AZIMUTH,
            H1.TILT        AS SIDE1_TILT,
            S1.ABSORB_COEF AS SIDE1_SOLAR_ABSORPTANCE,
            S1.BLACKNESS   AS SIDE1_THERMAL_ABSORPTANCE,
            S1.VENTILATION_COEF AS SIDE1_CONVECTION_COEFFICIENT,
            E.SIDE2        AS SIDE2_SURFACE_ID,
            H2.NAME        AS SIDE2_SURFACE_NAME,
            H2.TYPE        AS SIDE2_SURFACE_TYPE,
            H2.AZIMUTH     AS SIDE2_AZIMUTH,
            H2.TILT        AS SIDE2_TILT,
            S2.ABSORB_COEF AS SIDE2_SOLAR_ABSORPTANCE,
            S2.BLACKNESS   AS SIDE2_THERMAL_ABSORPTANCE,
            S2.VENTILATION_COEF AS SIDE2_CONVECTION_COEFFICIENT,
            L.POINT_NO     AS POINT_NO,
            ROUND(P.X, 3)  AS POINT_X,
            ROUND(P.Y, 3)  AS POINT_Y,
            ROUND(P.Z, 3)  AS POINT_Z
        FROM DOOR DR
        LEFT JOIN MAIN_ENCLOSURE E
        ON DR.OF_ENCLOSURE = E.ID
        LEFT JOIN SURFACE S1
        ON DR.SIDE1 = S1.SURFACE_ID
        LEFT JOIN SURFACE S2
        ON DR.SIDE2 = S2.SURFACE_ID
        LEFT JOIN SURFACE H1
        ON E.SIDE1 = H1.SURFACE_ID
        LEFT JOIN SURFACE H2
        ON E.SIDE2 = H2.SURFACE_ID
        LEFT JOIN DOOR_CONST DC
        ON DR.ID = DC.ID
        LEFT JOIN SYS_DOOR SD
        ON DC.DOOR_CONSTRUCTION = SD.DOOR_ID
        %s
        ORDER BY DR.ID, L.POINT_NO
        ",
            sql__default_setting_on("DOOR", "DOOR_CONSTRUCTION", "D"),
            surface_type_expr,
            sql__plane_loop_points_joins("DR.MIDDLE_PLANE", join = "LEFT")
        )
    )
    data.table::setDT(door)
    door
}

# Build the long field table expected by conv__load() for all final
# FenestrationSurface:Detailed parts in one vectorized pass.
subsurface__object_records <- function(subsurface, surface_type) {
    checkmate::assert_choice(surface_type, c("Window", "Door"))
    if (nrow(subsurface) == 0L) {
        return(data.table::data.table())
    }

    g <- collapse::GRP(subsurface$OUTPUT_PART_ID, sort = FALSE)
    n_obj <- g$N.groups
    starts <- g$group.starts
    counts <- g$group.sizes
    n_verts <- collapse::fmax(
        subsurface$POINT_NO,
        g,
        na.rm = FALSE,
        use.g.names = FALSE
    ) +
        1L

    ids <- seq_len(n_obj)
    part_surface_type <- if ("SURFACE_TYPE" %in% names(subsurface)) {
        as.character(subsurface$SURFACE_TYPE[starts])
    } else {
        rep.int(surface_type, n_obj)
    }
    boundary_obj <- subsurface$BOUNDARY_OBJECT[starts]
    has_boundary_obj <- collapse::whichNA(boundary_obj, invert = TRUE)

    # Sort vertices by POINT_NO within each piece, preserving OUTPUT_PART_ID order.
    ord <- collapse::radixorderv(list(g$group.id, subsurface$POINT_NO))
    vertex_id <- g$group.id[ord]
    vertex_offset <- 3L * (sequence(counts) - 1L)

    parts <- list(
        data.table::data.table(
            id = rep.int(ids, 5L),
            class = "FenestrationSurface:Detailed",
            index = rep(c(1L, 2L, 3L, 4L, 9L), each = n_obj),
            value = c(
                as.character(subsurface$NAME[starts]),
                part_surface_type,
                as.character(subsurface$CONSTRUCTION[starts]),
                as.character(subsurface$SURFACE_NAME[starts]),
                as.character(n_verts)
            )
        ),
        if (length(has_boundary_obj) > 0L) {
            data.table::data.table(
                id = ids[has_boundary_obj],
                class = "FenestrationSurface:Detailed",
                index = rep.int(5L, length(has_boundary_obj)),
                value = as.character(boundary_obj[has_boundary_obj])
            )
        },
        data.table::data.table(
            id = rep.int(vertex_id, 3L),
            class = "FenestrationSurface:Detailed",
            index = c(
                10L + vertex_offset,
                11L + vertex_offset,
                12L + vertex_offset
            ),
            value = c(
                as.character(as.double(subsurface$POINT_X[ord])),
                as.character(as.double(subsurface$POINT_Y[ord])),
                as.character(as.double(subsurface$POINT_Z[ord]))
            )
        )
    )
    records <- data.table::rbindlist(Filter(Negate(is.null), parts))
    data.table::setorderv(records, c("id", "index"))
    records
}

# Convert one DeST opening table into room-facing EnergyPlus subsurfaces.
subsurface__convert <- function(
    source,
    dest,
    ep,
    surface_type,
    surface = NULL,
    geometry_profile = eplus_geom__profile(ep$version()),
    surface_convection = "dest",
    compile = TRUE
) {
    checkmate::assert_data_table(source, min.rows = 1L)
    checkmate::assert_choice(surface_type, c("Window", "Door"))
    checkmate::assert_flag(compile)
    surface_convection <- match.arg(surface_convection, c("dest", "energyplus"))

    # One middle-plane polygon becomes one room-facing copy for an exterior
    # opening and two reciprocal copies for an interzone opening.
    side1 <- subsurface__expand_side(source, 1L)
    side2 <- subsurface__expand_side(source, 2L)
    subsurface <- data.table::rbindlist(list(side1, side2), fill = TRUE)
    data.table::set(
        subsurface,
        NULL,
        "OUTPUT_ID",
        sprintf("%s-%d", subsurface$ID, subsurface$SIDE)
    )
    # DeST layers follow the same SIDE1-to-SIDE2 direction as their enclosure.
    # SIDE1 therefore references the explicit reversed construction stack.
    data.table::set(
        subsurface,
        NULL,
        "CONSTRUCTION",
        surface_property__reverse_construction_name(
            subsurface$CONSTRUCTION,
            subsurface$SIDE == 1L
        )
    )
    subsurface <- surface_property__assign_subsurface_constructions(subsurface)
    data.table::setorderv(subsurface, c("OUTPUT_ID", "POINT_NO"))

    # Apply the parent-surface direction metadata once before clipping and
    # preserve that exact orientation on fast-path strictly interior rectangles,
    # re-orienting only clipped/triangulated slow-path pieces afterwards.
    south_direction <- building__south_direction(dest)
    oriented <- geom__orient_polygons_by_group(
        subsurface,
        "OUTPUT_ID",
        south_direction,
        geometry_profile,
        return_geometry = TRUE
    )
    split_res <- subsurface__split_by_surface(
        oriented$table,
        surface,
        geometry_profile,
        source_geometry = oriented$geometry,
        preserve_orientation = TRUE,
        return_fast_ids = TRUE
    )
    subsurface <- split_res$table
    fast_output_ids <- split_res$fast_output_ids
    if (nrow(subsurface) > 0L) {
        is_fast <- !is.na(collapse::fmatch(
            subsurface$OUTPUT_ID,
            fast_output_ids
        ))
        if (all(is_fast)) {
            data.table::setcolorder(
                subsurface,
                c(
                    "OUTPUT_PART_ID",
                    setdiff(names(subsurface), "OUTPUT_PART_ID")
                )
            )
        } else if (!any(is_fast)) {
            subsurface <- geom__orient_polygons_by_group(
                subsurface,
                "OUTPUT_PART_ID",
                south_direction,
                geometry_profile
            )
        } else {
            fast_part <- collapse::ss(
                subsurface,
                collapse::whichv(is_fast, TRUE)
            )
            data.table::setcolorder(
                fast_part,
                c(
                    "OUTPUT_PART_ID",
                    setdiff(names(fast_part), "OUTPUT_PART_ID")
                )
            )
            slow_part <- geom__orient_polygons_by_group(
                collapse::ss(subsurface, collapse::whichv(is_fast, FALSE)),
                "OUTPUT_PART_ID",
                south_direction,
                geometry_profile
            )
            subsurface <- data.table::rbindlist(
                list(fast_part, slow_part),
                use.names = TRUE
            )
            data.table::setorderv(
                subsurface,
                c("OUTPUT_ID", "PIECE", "POINT_NO")
            )
        }
    } else {
        data.table::setcolorder(
            subsurface,
            c("OUTPUT_PART_ID", setdiff(names(subsurface), "OUTPUT_PART_ID"))
        )
    }
    assert_unique_name(
        subsurface$NAME[subsurface$POINT_NO == 0L],
        tolower(surface_type)
    )

    opening_records <- subsurface__object_records(subsurface, surface_type)
    # Use the same explicit film policy for windows and opaque doors as for
    # their hosts; do not remove unrelated furniture exchange definitions.
    convection_records <- if (surface_convection == "dest") {
        surface_property__convection_records(
            subsurface,
            kind = "subsurface"
        )
    }
    record_list <- list(
        opening = if (nrow(opening_records) > 0L) opening_records,
        convection = if (
            !is.null(convection_records) && nrow(convection_records) > 0L
        ) {
            convection_records
        }
    )
    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = list(table = subsurface)
        ))
    }
    out <- conv__compile_records(ep, record_list)
    conv__result(
        objects = out,
        facts = list(table = subsurface)
    )
}

# Warn when DeST window-level transmitted-solar fractions cannot be projected
# to an equivalent EnergyPlus input. The warning prevents a documented source
# concept from being omitted silently while the mapping remains unresolved.
window__warn_transmitted_solar_distribution <- function(dest) {
    audit <- solar__source_audit(dest)
    if (!nrow(audit$bindings)) {
        return(invisible(FALSE))
    }
    # Reduced schemas without a mode field have no selected source mode to
    # warn about; the public conversion audit still records the missing field.
    if (all(audit$bindings$SOURCE_STATUS == "missing_binding_field")) {
        return(invisible(FALSE))
    }
    warn(
        "DeST window transmitted-solar distribution weights are audit-only; EnergyPlus determines the target receiving-surface distribution. See destep_audit(idf)$solar for saved bindings, weights, unresolved references and receiver metadata.",
        class = "destep_unsupported_solar_distribution",
        distributions = data.table::copy(audit$bindings)
    )
    invisible(TRUE)
}

# WINDOW -> FenestrationSurface:Detailed.
window__convert <- function(
    dest,
    ep,
    surface = NULL,
    geometry_profile = eplus_geom__profile(ep$version()),
    surface_convection = "dest",
    compile = TRUE
) {
    if (!db_has_rows(dest, "WINDOW")) {
        return(NULL)
    }

    window__warn_transmitted_solar_distribution(dest)

    # Detailed and aggregate window constructions share the same geometry path.
    source <- window__source_table(dest)
    subsurface__convert(
        source,
        dest,
        ep,
        "Window",
        surface,
        geometry_profile,
        surface_convection,
        compile = compile
    )
}

# DOOR -> FenestrationSurface:Detailed.
door__convert <- function(
    dest,
    ep,
    surface = NULL,
    geometry_profile = eplus_geom__profile(ep$version()),
    surface_convection = "dest",
    compile = TRUE
) {
    if (!db_has_rows(dest, "DOOR")) {
        return(NULL)
    }

    source <- door__source_table(dest)
    subsurface__convert(
        source,
        dest,
        ep,
        "Door",
        surface,
        geometry_profile,
        surface_convection,
        compile = compile
    )
}
