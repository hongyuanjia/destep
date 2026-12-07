# Surface conversion orchestration, SQL loading, source/peer validation & audit,
# and BuildingSurface:Detailed IDF record emission.
# Depends strictly downward on R/conv-surface-decompose.R, R/conv-surface-closure.R,
# R/conv-surface-property.R, and R/geom-polygon.R.

# Reject missing explicit face/plane references before joins turn them into
# incomplete geometry. The condition records the enclosure, field and saved ID;
# the read-only check never changes source ownership or creates missing geometry.
surface__validate_source_references <- function(dest) {
    references <- DBI::dbGetQuery(
        dest,
        "
        SELECT E.ID AS enclosure_id, 'SIDE1' AS field, E.SIDE1 AS reference
        FROM MAIN_ENCLOSURE E
        LEFT JOIN SURFACE S ON E.SIDE1 = S.SURFACE_ID
        WHERE S.SURFACE_ID IS NULL
        UNION ALL
        SELECT E.ID, 'SIDE2', E.SIDE2
        FROM MAIN_ENCLOSURE E
        LEFT JOIN SURFACE S ON E.SIDE2 = S.SURFACE_ID
        WHERE S.SURFACE_ID IS NULL
        UNION ALL
        SELECT E.ID, 'MIDDLE_PLANE', E.MIDDLE_PLANE
        FROM MAIN_ENCLOSURE E
        LEFT JOIN PLANE P ON E.MIDDLE_PLANE = P.PLANE_ID
        WHERE P.PLANE_ID IS NULL
        ORDER BY enclosure_id, field
        "
    )
    if (nrow(references) == 0L) {
        return(invisible(NULL))
    }
    abort(
        paste(
            sprintf(
                "MAIN_ENCLOSURE %s has missing %s reference (%s).",
                references$enclosure_id,
                references$field,
                references$reference
            ),
            collapse = " "
        ),
        class = "destep_invalid_surface_references",
        references = references
    )
}

# Canonicalize only vertices with the same explicit middle-plane/index identity.
# A spatial tolerance is not permission to merge unrelated source points. Both
# room-side copies already read the same PLANE polygon, so inconsistent copies
# indicate invalid input rather than a nearest-neighbour repair opportunity.
surface__canonical_source_vertices <- function(
    surface,
    profile = eplus_geom__profile()
) {
    value <- data.table::copy(surface)
    if (!all(c("PLANE", "POINT_NO") %in% names(value)) || nrow(value) == 0L) {
        return(value)
    }
    # Group directly on (PLANE, POINT_NO) in C without string concatenation so
    # every vertex copy is checked against its first-appearance representative.
    g <- collapse::GRP(
        list(value$PLANE, value$POINT_NO),
        sort = FALSE,
        return.order = FALSE
    )
    ref_row <- g$group.starts[g$group.id]
    tol <- profile$zero_distance
    px <- as.double(value$POINT_X)
    py <- as.double(value$POINT_Y)
    pz <- as.double(value$POINT_Z)
    inconsistent <- which(
        abs(px - px[ref_row]) > tol |
            abs(py - py[ref_row]) > tol |
            abs(pz - pz[ref_row]) > tol
    )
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

# Validate the saved graph before repair, and its derived graph afterwards.
# A missing peer is an input error, not a reason to search for geometric cuts.
surface__validate_peer_references <- function(surface) {
    reference <- unique(surface[,
        c("NAME", "BOUNDARY", "BOUNDARY_OBJECT"),
        with = FALSE
    ])
    peer <- collapse::fmatch(reference$BOUNDARY_OBJECT, reference$NAME)
    interior <- collapse::whichv(reference$BOUNDARY, "Surface")
    back <- reference$BOUNDARY_OBJECT[peer[interior]]
    if (
        anyNA(peer[interior]) ||
            anyNA(back) ||
            any(reference$BOUNDARY[peer[interior]] != "Surface") ||
            any(back != reference$NAME[interior])
    ) {
        stop(
            "Source surface boundary references must exist and be reciprocal.",
            call. = FALSE
        )
    }
    invisible(NULL)
}

# Preserve the saved representative-zone boundary graph independently of storey
# multipliers. Geometry repair may split a face, but never changes its source
# peer, construction, outdoor exposure, or ground contact to balance weights.
surface__preserve_boundaries <- function(
    surface,
    window = data.table::data.table(),
    profile = eplus_geom__profile(),
    cleanup_cache = NULL
) {
    surface <- data.table::copy(surface)
    for (field in c(
        "TYPE",
        "SIDE",
        "CONSTRUCTION",
        "BOUNDARY",
        "BOUNDARY_OBJECT"
    )) {
        data.table::set(
            surface,
            j = paste0("SOURCE_", field),
            value = surface[[field]]
        )
    }
    data.table::set(surface, j = "BOUNDARY_MODE", value = "source")
    surface__validate_peer_references(surface)
    surface <- if (is.null(cleanup_cache)) {
        surface__repair_local_edges(surface, window, profile)
    } else {
        surface__repair_local_edges(
            surface,
            window,
            profile,
            cleanup_cache = cleanup_cache
        )
    }
    surface__validate_peer_references(surface)
    surface
}

# List each original interzone pair once, regardless of its geometric parts.
# Unequal multiplicities are retained but cannot represent balanced physical
# whole-building transfer merely by weighting the representative zone outputs.
surface__multiplier_pairs <- function(surface) {
    columns <- c(
        "ID",
        "NAME",
        "ROOM",
        "STOREY_ID",
        "STOREY_MULTIPLIER",
        "BOUNDARY",
        "BOUNDARY_OBJECT"
    )
    object <- unique(surface[, columns, with = FALSE], by = "NAME")
    peer <- collapse::fmatch(object$BOUNDARY_OBJECT, object$NAME)
    row <- which(
        object$BOUNDARY == "Surface" &
            !is.na(peer) &
            object$ID < object$ID[peer] &
            object$STOREY_MULTIPLIER != object$STOREY_MULTIPLIER[peer]
    )
    result <- data.table::data.table(
        source_surface = object$ID[row],
        peer_source_surface = object$ID[peer[row]],
        room = object$ROOM[row],
        peer_room = object$ROOM[peer[row]],
        storey = object$STOREY_ID[row],
        peer_storey = object$STOREY_ID[peer[row]],
        multiplier = object$STOREY_MULTIPLIER[row],
        peer_multiplier = object$STOREY_MULTIPLIER[peer[row]]
    )
    result <- unique(result, by = c("source_surface", "peer_source_surface"))
    data.table::setorderv(result, c("source_surface", "peer_source_surface"))
    result
}

# Retain source identities and exact output ownership for reviewing each local
# split. This is an audit of exported objects, not another input or shadow model.
surface__geometry_audit <- function(surface) {
    if (is.null(surface) || nrow(surface) == 0L) {
        return(data.table::data.table(
            output_id = character(),
            source_surface = integer(),
            source_plane = integer(),
            target_name = character(),
            room = character(),
            type = character(),
            construction = character(),
            boundary = character(),
            peer = character(),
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
        output_id = g$groups[[1L]],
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
    surface_convection = "dest",
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    surface_convection <- match.arg(surface_convection, c("dest", "energyplus"))
    surface <- surface__source_table(dest, geometry_profile)
    window <- surface__opening_table(dest)

    # Normalize shared middle planes once, preferring complete source polygons.
    # Reuse precomputed plane cleanup results across closure repair so untouched
    # single-part planes avoid repeated vertex simplification and key hashing.
    cleanup_cache <- new.env(hash = TRUE, parent = emptyenv())
    surface <- surface__normalize_topology(
        surface,
        window,
        geometry_profile,
        cleanup_cache = cleanup_cache
    )
    # remove the surface indicating outside environment and grounds
    surface <- collapse::ss(
        surface,
        which(!surface$TYPE_SURFACE %in% DEST_SURFACE_TYPE$exterior_exposed)
    )
    surface <- surface__preserve_boundaries(
        surface,
        window,
        geometry_profile,
        cleanup_cache = cleanup_cache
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
    # Omitting these overrides selects EnergyPlus's own surface algorithms;
    # source geometry and construction properties remain the same.
    convection_records <- if (surface_convection == "dest") {
        surface_property__convection_records(surface)
    }
    record_list <- list(
        surface = if (nrow(surface_records) > 0L) surface_records,
        convection = if (
            !is.null(convection_records) && nrow(convection_records) > 0L
        ) {
            convection_records
        }
    )

    pairs <- surface__multiplier_pairs(surface)
    if (nrow(pairs) > 0L) {
        warn(
            sprintf(
                paste(
                    "Preserved %d source interzone surface pair(s) joining unequal",
                    "storey multipliers. Representative-zone boundaries are unchanged;",
                    "multiplier-weighted whole-building heat transfer cannot be assumed",
                    "physically balanced. See destep_audit(idf)$surface_boundaries."
                ),
                nrow(pairs)
            ),
            class = "destep_unequal_storey_multipliers",
            pairs = data.table::copy(pairs)
        )
    }

    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = list(table = surface),
            audit = list(boundary_diagnostics = pairs)
        ))
    }

    out <- conv__compile_records(ep, record_list)
    conv__result(
        objects = out,
        facts = list(table = surface),
        audit = list(boundary_diagnostics = pairs)
    )
}

# Build one canonical polygon per source middle plane. Concavity alone does
# not require decomposition; only explicit clipping consumers select parts.
# A failed room shell is handled later by individual, verified local cuts.
# When `cleanup_cache` is supplied, untouched post-normalization plane matrices
# are seeded for integer PLANE lookup in downstream closure checks.
surface__normalize_topology <- function(
    surface,
    window = data.table::data.table(),
    profile = eplus_geom__profile(),
    cleanup_cache = NULL
) {
    coordinate_columns <- geom__coordinate_columns()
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
    plane_frames <- NULL
    pt_planes <- point$PLANE[0L]
    plane_cleaned <- list()
    if (nrow(point) > 0L) {
        g_pt <- collapse::GRP(point$PLANE, sort = FALSE)
        pt_planes <- g_pt$groups[[1L]]
        pt_rows <- collapse::gsplit(seq_len(nrow(point)), g_pt)
        pt_x <- as.double(point$POINT_X)
        pt_y <- as.double(point$POINT_Y)
        pt_z <- as.double(point$POINT_Z)
        n_planes <- length(pt_planes)
        kept_rows <- vector("list", n_planes)
        kept_sizes <- integer(n_planes)
        frame_list <- vector("list", n_planes)
        plane_cleaned <- vector("list", n_planes)
        for (i in seq_len(n_planes)) {
            idx <- pt_rows[[i]]
            plane_id <- pt_planes[[i]]
            coords <- cbind(pt_x[idx], pt_y[idx], pt_z[idx])
            frame <- surface__validate_outline(coords, profile, plane_id)
            keep <- surface__simplify_coordinates(
                coords,
                profile,
                input_valid = TRUE
            )
            if (length(keep) < 3L) {
                stop(
                    sprintf(
                        "DeST middle plane %s collapses under EnergyPlus vertex cleanup; the source face cannot be silently omitted.",
                        plane_id
                    ),
                    call. = FALSE
                )
            }
            if (length(keep) < nrow(coords)) {
                kept_coords <- coords[keep, , drop = FALSE]
                kept_frame <- geom__polygon_frame(
                    kept_coords,
                    profile$normal_magnitude
                )
                if (abs(kept_frame$area - frame$area) > profile$area) {
                    stop(
                        sprintf(
                            "DeST middle plane %s loses area during vertex cleanup.",
                            plane_id
                        ),
                        call. = FALSE
                    )
                }
            } else {
                kept_coords <- coords
                kept_frame <- frame
            }
            frame_list[[i]] <- kept_frame
            plane_cleaned[[i]] <- kept_coords
            kept_rows[[i]] <- idx[keep]
            kept_sizes[[i]] <- length(keep)
        }
        point <- collapse::ss(point, unlist(kept_rows, use.names = FALSE))
        data.table::set(point, NULL, "POINT_NO", sequence(kept_sizes) - 1L)
        plane_frames <- list(planes = pt_planes, frames = frame_list)
    }

    point <- surface__decompose_planes(
        point,
        surface,
        window,
        profile,
        plane_frames = plane_frames
    )
    if (!is.null(cleanup_cache) && nrow(point) > 0L && length(pt_planes) > 0L) {
        # Only planes left unsplit (PART_COUNT == 1L) still match their
        # pre-decomposition simplified coordinates verbatim.
        g_post <- collapse::GRP(point$PLANE, sort = FALSE)
        unsplit <- point$PART_COUNT[g_post$group.starts] == 1L
        if (any(unsplit)) {
            unsplit_planes <- g_post$groups[[1L]][unsplit]
            hit <- collapse::fmatch(unsplit_planes, pt_planes)
            cleanup_cache$plane_cleaned <- list(
                planes = pt_planes[hit],
                coords = plane_cleaned[hit]
            )
        }
    }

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
