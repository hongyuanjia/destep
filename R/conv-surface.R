# Read the two room-side copies of every DeST enclosure on their shared middle
# plane. Nearby but topologically unrelated vertices keep their source coordinates.
surface__source_table <- function(dest, geometry_profile) {
    surface__validate_source_references(dest)
    # NOTE: In DeST, the main enclosure table is used to store the relationship
    # between surfaces and the rooms they belong to. Different from EnergyPlus,
    # 'adjacent' surfaces in DeST have different locations. The distance between
    # the outer surface and the inner surface is the thickness of the
    # construction. Here, the 'MIDDLE_PLANE' column in 'MAIN_ENCLOSURE' table
    # is used to get the vertices of adjacent surfaces
    surface <- DBI::dbGetQuery(
        dest,
        sprintf(
            "
        SELECT
            E.ENCLOSURE_ID                                AS ENCLOSURE_ID,
            E.SURFACE_ID                                   AS ID,
            E.PLANE                                        AS PLANE,
            S.NAME                                         AS NAME,
            E.KIND                                         AS KIND_ENCLOSURE,
            S.TYPE                                         AS TYPE_SURFACE,
            -- KIND describes the construction role, but KIND 5 is a shared
            -- floor/ceiling construction whose room-side role depends on its
            -- DeST direction sentinel. KIND 6 is an exposed floor and must not
            -- be treated as a roof, otherwise its normal is forced upward.
            CASE
                WHEN E.KIND = %d OR E.KIND = %d THEN 'Wall'
                WHEN E.KIND = %d                THEN 'Roof'
                WHEN E.KIND = %d                THEN 'Floor'
                WHEN E.KIND = %d AND S.AZIMUTH = %g THEN 'Floor'
                WHEN E.KIND = %d                THEN 'Ceiling'
                WHEN E.KIND = %d                THEN 'Floor'
            END                                            AS TYPE,
            E.SIDE                                         AS SIDE,
            E.CONSTRUCTION                                 AS CONSTRUCTION,
            COALESCE(ROOM.NAME, OUTSIDE.NAME, GROUND.NAME) AS ROOM,
            -- DeST represents outdoors and ground as peer pseudo-surfaces
            -- (TYPE 1 and 2). Only a peer that is another room surface maps to
            -- EnergyPlus's Surface boundary condition and needs a peer name.
            CASE
                WHEN PEER.TYPE = %d THEN 'Outdoors'
                WHEN PEER.TYPE = %d THEN 'Ground'
                ELSE 'Surface'
            END                                            AS BOUNDARY,
            CASE
                WHEN PEER.TYPE NOT IN (%d, %d) THEN PEER.NAME
            END                                            AS BOUNDARY_OBJECT,
            STOREY.ID                                      AS STOREY_ID,
            STOREY.NAME                                    AS STOREY_NAME,
            STOREY.MULTIPLE                                AS STOREY_MULTIPLIER,
            -- Keep the source direction metadata so vertex winding is derived
            -- from DeST geometry instead of assuming SIDE 1 or SIDE 2 is out.
            S.AZIMUTH                                      AS AZIMUTH,
            S.TILT                                         AS TILT,
            -- The current DeST SURFACE row is the room-side face. Its peer
            -- supplies exterior properties only when that peer is outdoors.
            S.ABSORB_COEF                                  AS INSIDE_SOLAR_ABSORPTANCE,
            S.BLACKNESS                                    AS INSIDE_THERMAL_ABSORPTANCE,
            S.VENTILATION_COEF                             AS INSIDE_CONVECTION_COEFFICIENT,
            PEER.ABSORB_COEF                               AS OUTSIDE_SOLAR_ABSORPTANCE,
            PEER.BLACKNESS                                 AS OUTSIDE_THERMAL_ABSORPTANCE,
            PEER.VENTILATION_COEF                          AS OUTSIDE_CONVECTION_COEFFICIENT,
            L.POINT_NO                                     AS POINT_NO,
            ROUND(P.X, 3)                                  AS POINT_X,
            ROUND(P.Y, 3)                                  AS POINT_Y,
            ROUND(P.Z, 3)                                  AS POINT_Z
        FROM (
            SELECT
                ENCLOSURE_ID, SURFACE_ID, PEER_ID, S.KIND, SIDE,
                C.CNAME AS CONSTRUCTION, PLANE
            FROM (
                -- get both side surfaces
                SELECT ID AS ENCLOSURE_ID, SIDE1 AS SURFACE_ID,
                    SIDE2 AS PEER_ID, KIND, 1 AS SIDE, CONSTRUCTION,
                    MIDDLE_PLANE AS PLANE
                FROM MAIN_ENCLOSURE
                UNION ALL
                SELECT ID AS ENCLOSURE_ID, SIDE2 AS SURFACE_ID,
                    SIDE1 AS PEER_ID, KIND, 2 AS SIDE, CONSTRUCTION,
                    MIDDLE_PLANE AS PLANE
                FROM MAIN_ENCLOSURE
            ) S
            -- get construction name
            LEFT JOIN (
                %s
            ) C
            ON S.CONSTRUCTION = C.STRUCT_ID AND S.KIND = C.KIND
        ) E
        LEFT JOIN SURFACE S
        ON E.SURFACE_ID = S.SURFACE_ID
        LEFT JOIN SURFACE PEER
        ON E.PEER_ID = PEER.SURFACE_ID
        -- get room name
        LEFT JOIN ROOM
        ON S.OF_ROOM = ROOM.ID
        LEFT JOIN STOREY
        ON ROOM.OF_STOREY = STOREY.ID
        LEFT JOIN OUTSIDE
        ON S.TYPE = %d AND S.OF_ROOM = OUTSIDE.OUTSIDE_ID
        LEFT JOIN GROUND
        ON S.TYPE = %d AND S.OF_ROOM = GROUND.GROUND_ID
        %s
        ",
            DEST_ENCLOSURE_KIND$outwall,
            DEST_ENCLOSURE_KIND$inwall,
            DEST_ENCLOSURE_KIND$roof,
            DEST_ENCLOSURE_KIND$floor,
            DEST_ENCLOSURE_KIND$ground_floor,
            DEST_AZIMUTH_SENTINEL$floor_down,
            DEST_ENCLOSURE_KIND$ground_floor,
            DEST_ENCLOSURE_KIND$air_floor,
            DEST_SURFACE_TYPE$outdoors,
            DEST_SURFACE_TYPE$ground,
            DEST_SURFACE_TYPE$outdoors,
            DEST_SURFACE_TYPE$ground,
            sql__opaque_enclosure_union(),
            DEST_SURFACE_TYPE$outdoors,
            DEST_SURFACE_TYPE$ground,
            sql__plane_loop_points_joins("E.PLANE", join = "LEFT")
        )
    )
    assert_unique_name(surface$NAME[surface$POINT_NO == 0L], "surface")
    data.table::setDT(surface)
    # DeST exterior-wall, roof, and exposed-floor libraries are already stored
    # from outdoors to indoors. Preserve that order only on a true outdoor
    # boundary; the same construction kinds can also occur between rooms, where
    # the reciprocal SIDE1 reversal is still required. Inner-wall layers ascend
    # from SIDE1 to SIDE2, so EnergyPlus's outside-to-inside convention likewise
    # requires SIDE1 to use the reverse stack and SIDE2 to retain the source stack.
    is_reversed <- surface$SIDE == 1L &
        !(surface$KIND_ENCLOSURE %in%
            c(
                DEST_ENCLOSURE_KIND$outwall,
                DEST_ENCLOSURE_KIND$roof,
                DEST_ENCLOSURE_KIND$air_floor
            ) &
            surface$BOUNDARY == "Outdoors")
    data.table::set(
        surface,
        NULL,
        "CONSTRUCTION",
        surface_property__reverse_construction_name(
            surface$CONSTRUCTION,
            is_reversed
        )
    )
    data.table::setorderv(surface, c("ID", "POINT_NO"))
    surface__canonical_source_vertices(surface, geometry_profile)
}

# Read both window and door outlines for host clipping and local-cut protection.
# Prefix source IDs by table so independently numbered doors/windows stay distinct.
surface__opening_table <- function(dest) {
    tables <- c("WINDOW", "DOOR")
    rows <- lapply(tables, function(table) {
        if (!db_has_rows(dest, table)) {
            return(NULL)
        }
        data.table::setDT(DBI::dbGetQuery(
            dest,
            sprintf(
                "
        SELECT
            '%s/' || W.ID AS OPENING_ID,
            E.MIDDLE_PLANE AS PLANE,
            L.POINT_NO,
            ROUND(P.X, 3) AS POINT_X,
            ROUND(P.Y, 3) AS POINT_Y,
            ROUND(P.Z, 3) AS POINT_Z
        FROM %s W
        INNER JOIN MAIN_ENCLOSURE E ON W.OF_ENCLOSURE = E.ID
        %s
        ORDER BY W.ID, L.POINT_NO
    ",
                table,
                table,
                sql__plane_loop_points_joins("W.MIDDLE_PLANE", join = "INNER")
            )
        ))
    })
    data.table::rbindlist(rows)
}

# Build the long field table expected by conv__load() for all normalized
# BuildingSurface:Detailed objects in one vectorized pass.
surface__object_records <- function(surface, ep) {
    if (nrow(surface) == 0L) {
        return(data.table::data.table())
    }

    g <- collapse::GRP(surface$OUTPUT_ID, sort = FALSE)
    n_obj <- g$N.groups
    starts <- g$group.starts
    counts <- g$group.sizes
    n_verts <- collapse::fmax(
        surface$POINT_NO,
        g,
        na.rm = FALSE,
        use.g.names = FALSE
    ) +
        1L

    ids <- seq_len(n_obj)
    # EnergyPlus 9.6 inserted optional Space Name at index 5, shifting fields
    # 5+ (Outside Boundary Condition through Vertices) by +1.
    offset <- if (ep$version() >= "9.6.0") 1L else 0L
    boundary <- surface$BOUNDARY[starts]
    is_outdoors <- boundary == "Outdoors"
    boundary_obj <- surface$BOUNDARY_OBJECT[starts]
    has_boundary_obj <- collapse::whichNA(boundary_obj, invert = TRUE)

    # Sort vertices by POINT_NO within each object, preserving OUTPUT_ID order.
    ord <- collapse::radixorderv(list(g$group.id, surface$POINT_NO))
    vertex_id <- g$group.id[ord]
    vertex_start <- 11L + offset
    vertex_offset <- 3L * (sequence(counts) - 1L)

    parts <- list(
        data.table::data.table(
            id = rep.int(ids, 9L),
            class = "BuildingSurface:Detailed",
            index = rep(
                c(
                    1L,
                    2L,
                    3L,
                    4L,
                    5L + offset,
                    7L + offset,
                    8L + offset,
                    9L + offset,
                    10L + offset
                ),
                each = n_obj
            ),
            value = c(
                as.character(surface$NAME[starts]),
                as.character(surface$TYPE[starts]),
                as.character(surface$CONSTRUCTION[starts]),
                as.character(surface$ROOM[starts]),
                as.character(boundary),
                data.table::fifelse(is_outdoors, "SunExposed", "NoSun"),
                data.table::fifelse(is_outdoors, "WindExposed", "NoWind"),
                rep.int("Autocalculate", n_obj),
                as.character(n_verts)
            )
        ),
        if (length(has_boundary_obj) > 0L) {
            data.table::data.table(
                id = ids[has_boundary_obj],
                class = "BuildingSurface:Detailed",
                index = rep.int(6L + offset, length(has_boundary_obj)),
                value = as.character(boundary_obj[has_boundary_obj])
            )
        },
        data.table::data.table(
            id = rep.int(vertex_id, 3L),
            class = "BuildingSurface:Detailed",
            index = c(
                vertex_start + vertex_offset,
                vertex_start + vertex_offset + 1L,
                vertex_start + vertex_offset + 2L
            ),
            value = c(
                as.character(as.double(surface$POINT_X[ord])),
                as.character(as.double(surface$POINT_Y[ord])),
                as.character(as.double(surface$POINT_Z[ord]))
            )
        )
    )
    records <- data.table::rbindlist(Filter(Negate(is.null), parts))
    data.table::setorderv(records, c("id", "index"))
    records
}

# SURFACE|MAIN_ENCLOSURE|PLANE -> BuildingSurface:Detailed
surface__convert <- function(
    dest,
    ep,
    geometry_profile = eplus_geom__profile(ep$version()),
    surface_convection = "dest"
) {
    surface_convection <- match.arg(surface_convection, c("dest", "energyplus"))
    surface <- surface__source_table(dest, geometry_profile)
    window <- surface__opening_table(dest)

    # Normalize shared middle planes once, preferring complete source polygons.
    # Repair only junctions that fail closure when
    # removable vertices are cleaned as part of target geometry processing.
    surface <- surface__normalize_topology(
        surface,
        window,
        geometry_profile
    )
    # remove the surface indicating outside environment and grounds
    surface <- collapse::ss(
        surface,
        which(!surface$TYPE_SURFACE %in% DEST_SURFACE_TYPE$exterior_exposed)
    )
    surface <- surface__preserve_boundaries(
        surface,
        window,
        geometry_profile
    )
    # Construction names depend on the final boundary role because only an
    # outdoor face has an exposed exterior absorptance.
    surface <- surface_property__assign_constructions(surface)

    # Orient every polygon from DeST's source azimuth and tilt. This also makes
    # exposed floors face downward without relying on enclosure side numbers.
    south_direction <- building__south_direction(dest)
    surface <- geom__orient_polygons_by_group(
        surface,
        "OUTPUT_ID",
        south_direction,
        geometry_profile
    )

    # TODO: how does DeST handle the case when the surface is both a floor and a ceiling?
    # TODO: how does EnergyPlus handle "empty floor slab"?

    surface_records <- surface__object_records(surface, ep)
    building_surface <- if (nrow(surface_records) > 0L) {
        conv__load(dest, ep, surface_records)
    }
    # Omitting these overrides selects EnergyPlus's own surface algorithms;
    # source geometry and construction properties remain the same.
    convection <- if (surface_convection == "dest") {
        convection_records <- surface_property__convection_records(surface)
        if (nrow(convection_records) > 0L) {
            conv__load(dest, ep, convection_records)
        }
    }
    out <- conv__combine_outputs(
        list(surface = building_surface, convection = convection),
        table = surface
    )

    # always attach the table to the output in case it is useful later
    attr(out, "table") <- surface
    pairs <- surface__multiplier_pairs(surface)
    attr(out, "boundary_diagnostics") <- pairs
    if (nrow(pairs) > 0L) {
        warning(
            sprintf(
                paste(
                    "Preserved %d source interzone surface pair(s) joining unequal",
                    "storey multipliers. Representative-zone boundaries are unchanged;",
                    "multiplier-weighted whole-building heat transfer cannot be assumed",
                    "physically balanced. See attr(idf, 'conversion')$surface_boundaries."
                ),
                nrow(pairs)
            ),
            call. = FALSE
        )
    }

    out
}

# Build one canonical polygon per source middle plane. Concavity alone does
# not require decomposition; only explicit clipping consumers select parts.
# A failed room shell is handled later by individual, verified local cuts.
surface__normalize_topology <- function(
    surface,
    window = data.table::data.table(),
    profile = eplus_geom__profile()
) {
    coordinate_columns <- geom__coordinate_columns()
    convex_planes <- surface__convex_planes(
        surface,
        window,
        profile
    )
    # Separate per-surface metadata from middle-plane coordinates so a shared
    # polygon is normalized once and then copied consistently to both rooms.
    metadata <- unique(
        surface[, setdiff(names(surface), coordinate_columns), with = FALSE],
        by = "ID"
    )
    # Window parents need a stable unsuffixed part name because every
    # FenestrationSurface:Detailed object references exactly one base surface.
    window_plane <- unique(window$PLANE)
    point <- unique(
        surface[, c("PLANE", coordinate_columns), with = FALSE],
        by = c("PLANE", "POINT_NO")
    )
    # Canonical source planes already share their boundary vertices. EnergyPlus
    # accepts harmless T-junctions in its second closure pass; do not insert or
    # protect points from every other face in the room before any failure exists.
    if (nrow(point) > 0L) {
        g_pt <- collapse::GRP(point$PLANE, sort = FALSE)
        pt_planes <- g_pt$groups[[1L]]
        pt_rows <- collapse::gsplit(seq_len(nrow(point)), g_pt)
        pt_x <- as.double(point$POINT_X)
        pt_y <- as.double(point$POINT_Y)
        pt_z <- as.double(point$POINT_Z)
        kept_rows <- vector("list", length(pt_planes))
        kept_sizes <- integer(length(pt_planes))
        for (i in seq_along(pt_planes)) {
            idx <- pt_rows[[i]]
            plane_id <- pt_planes[[i]]
            coords <- cbind(pt_x[idx], pt_y[idx], pt_z[idx])
            frame <- surface__validate_outline(coords, profile, plane_id)
            keep <- surface__simplify_coordinates(coords, profile)
            if (
                length(keep) >= 3L &&
                    length(keep) < nrow(coords) &&
                    abs(
                        geom__polygon_area(coords[keep, , drop = FALSE]) -
                            frame$area
                    ) >
                        profile$area
            ) {
                stop(
                    sprintf(
                        "DeST middle plane %s loses area during vertex cleanup.",
                        plane_id
                    ),
                    call. = FALSE
                )
            }
            if (length(keep) < 3L) {
                stop(
                    sprintf(
                        "DeST middle plane %s collapses under EnergyPlus vertex cleanup; the source face cannot be silently omitted.",
                        plane_id
                    ),
                    call. = FALSE
                )
            }
            kept_rows[[i]] <- idx[keep]
            kept_sizes[[i]] <- length(keep)
        }
        point <- collapse::ss(point, unlist(kept_rows, use.names = FALSE))
        data.table::set(point, NULL, "POINT_NO", sequence(kept_sizes) - 1L)
    }

    # Non-candidate planes never require convexity tests or decomposition; mark
    # PART = 1L in place and test convexity only on explicit convex_planes.
    data.table::setalloccol(point)
    data.table::set(
        point,
        NULL,
        "PART",
        if (nrow(point) > 0L) 1L else integer()
    )
    if (nrow(point) > 0L && length(convex_planes) > 0L) {
        cand_rows <- collapse::whichNA(
            collapse::fmatch(point$PLANE, convex_planes),
            invert = TRUE
        )
        if (length(cand_rows) > 0L) {
            g_cand <- collapse::GRP(point$PLANE[cand_rows], sort = FALSE)
            cand_planes <- g_cand$groups[[1L]]
            cand_groups <- collapse::gsplit(cand_rows, g_cand)
            pt_x <- as.double(point$POINT_X)
            pt_y <- as.double(point$POINT_Y)
            pt_z <- as.double(point$POINT_Z)
            empty_window <- window[0L]
            window_by_plane <- NULL
            split_list <- list()
            split_planes <- cand_planes[0L]
            for (i in seq_along(cand_planes)) {
                idx <- cand_groups[[i]]
                coords <- cbind(pt_x[idx], pt_y[idx], pt_z[idx])
                if (!geom__polygon_is_convex(coords, profile$angle)) {
                    # Only consumers requiring convex clipping enter this branch.
                    # Prefer direct convex regions for shadow geometry. A protected
                    # point alone does not require this split: the later closure
                    # check decides which convex faces need junction repair.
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
                        profile
                    )
                    split_list[[length(split_list) + 1L]] <- collapse::ss(
                        part_dt,
                        j = c("PLANE", coordinate_columns, "PART")
                    )
                    split_planes[[length(split_planes) + 1L]] <- plane_id
                }
            }
            if (length(split_list) > 0L) {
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

    surface <- collapse::join(
        metadata,
        point,
        on = "PLANE",
        how = "inner",
        multiple = TRUE,
        verbose = 0L
    )
    data.table::set(surface, NULL, "ORIGINAL_NAME", surface$NAME)
    # Part 1 of a window host keeps the original name used by the window. Other
    # parts receive deterministic suffixes, mirrored in reciprocal references.
    data.table::set(
        surface,
        NULL,
        "PRESERVE_BASE_NAME",
        surface$PLANE %in% window_plane & surface$PART == 1L
    )
    rename_rows <- which(surface$PART_COUNT > 1L & !surface$PRESERVE_BASE_NAME)
    if (length(rename_rows) > 0L) {
        data.table::set(
            surface,
            rename_rows,
            "NAME",
            sprintf(
                "%s [%d]",
                surface$NAME[rename_rows],
                surface$PART[rename_rows]
            )
        )
        boundary_rows <- rename_rows[
            collapse::whichNA(
                surface$BOUNDARY_OBJECT[rename_rows],
                invert = TRUE
            )
        ]
        if (length(boundary_rows) > 0L) {
            data.table::set(
                surface,
                boundary_rows,
                "BOUNDARY_OBJECT",
                sprintf(
                    "%s [%d]",
                    surface$BOUNDARY_OBJECT[boundary_rows],
                    surface$PART[boundary_rows]
                )
            )
        }
    }
    data.table::set(
        surface,
        NULL,
        "OUTPUT_ID",
        sprintf("%s-%d", surface$ID, surface$PART)
    )
    data.table::setorderv(surface, c("ID", "PART", "POINT_NO"))
    surface
}
