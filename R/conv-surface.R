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
                WHEN E.KIND = 1 OR E.KIND = 2 THEN 'Wall'
                WHEN E.KIND = 3               THEN 'Roof'
                WHEN E.KIND = 4               THEN 'Floor'
                WHEN E.KIND = 5 AND S.AZIMUTH = 999 THEN 'Floor'
                WHEN E.KIND = 5               THEN 'Ceiling'
                WHEN E.KIND = 6               THEN 'Floor'
            END                                            AS TYPE,
            E.SIDE                                         AS SIDE,
            -- DeST exterior-wall, roof, and exposed-floor libraries are already
            -- stored from outdoors to indoors. Preserve that order only on a
            -- true outdoor boundary; the same construction kinds can also occur
            -- between rooms, where the reciprocal SIDE1 reversal is still
            -- required. Inner-wall layers ascend from SIDE1 to SIDE2, so
            -- EnergyPlus's outside-to-inside convention likewise requires
            -- SIDE1 to use the reverse stack and SIDE2 to retain the source
            -- stack.
            CASE
                WHEN E.KIND IN (1, 3, 6) AND PEER.TYPE = 1
                    THEN E.CONSTRUCTION
                WHEN E.SIDE = 1 THEN E.CONSTRUCTION || ' [Reverse]'
                ELSE E.CONSTRUCTION
            END                                            AS CONSTRUCTION,
            COALESCE(ROOM.NAME, OUTSIDE.NAME, GROUND.NAME) AS ROOM,
            -- DeST represents outdoors and ground as peer pseudo-surfaces
            -- (TYPE 1 and 2). Only a peer that is another room surface maps to
            -- EnergyPlus's Surface boundary condition and needs a peer name.
            CASE
                WHEN PEER.TYPE = 1 THEN 'Outdoors'
                WHEN PEER.TYPE = 2 THEN 'Ground'
                ELSE 'Surface'
            END                                            AS BOUNDARY,
            CASE
                WHEN PEER.TYPE NOT IN (1, 2) THEN PEER.NAME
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
                SELECT STRUCT_ID, CNAME, 1 AS KIND
                FROM SYS_OUTWALL
                UNION
                SELECT STRUCT_ID, CNAME, 2 AS KIND
                FROM SYS_INWALL
                UNION
                SELECT STRUCT_ID, CNAME, 3 AS KIND
                FROM SYS_ROOF
                UNION
                SELECT STRUCT_ID, CNAME, 4 AS KIND
                FROM SYS_GROUNDFLOOR
                UNION
                SELECT STRUCT_ID, CNAME, 5 AS KIND
                FROM SYS_MIDDLEFLOOR
                UNION
                SELECT STRUCT_ID, CNAME, 6 AS KIND
                FROM SYS_AIRFLOOR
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
        ON S.TYPE = 1 AND S.OF_ROOM = OUTSIDE.OUTSIDE_ID
        LEFT JOIN GROUND
        ON S.TYPE = 2 AND S.OF_ROOM = GROUND.GROUND_ID
        LEFT JOIN PLANE P
        ON E.PLANE = P.PLANE_ID
        LEFT JOIN GEOMETRY G
        ON P.GEOMETRY = G.GEOMETRY_ID
        LEFT JOIN LOOP_POINT L
        ON G.BOUNDARY_LOOP_ID = L.LOOP_ID
        LEFT JOIN POINT P
        ON L.POINT = P.POINT_ID
        "
    )
    assert_unique_name(surface$NAME[surface$POINT_NO == 0L], "surface")
    data.table::setDT(surface)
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
        INNER JOIN PLANE PL ON W.MIDDLE_PLANE = PL.PLANE_ID
        INNER JOIN GEOMETRY G ON PL.GEOMETRY = G.GEOMETRY_ID
        INNER JOIN LOOP_POINT L ON G.BOUNDARY_LOOP_ID = L.LOOP_ID
        INNER JOIN POINT P ON L.POINT = P.POINT_ID
        ORDER BY W.ID, L.POINT_NO
    ",
                table,
                table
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
    # EnergyPlus 9.5 and earlier do not expose the Space Name field at index 5.
    offset <- if (ep$version() > "9.5") 1L else 0L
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

# Validate one coefficient per exported surface and reduce duplicated vertex
# rows to the object-level property records used by the following converters.
surface_property__object_table <- function(surface) {
    fields <- c(
        "OUTPUT_ID",
        "NAME",
        "KIND_ENCLOSURE",
        "CONSTRUCTION",
        "BOUNDARY",
        "BOUNDARY_OBJECT",
        "INSIDE_SOLAR_ABSORPTANCE",
        "INSIDE_THERMAL_ABSORPTANCE",
        "INSIDE_CONVECTION_COEFFICIENT",
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE",
        "OUTSIDE_CONVECTION_COEFFICIENT"
    )
    missing <- setdiff(fields, names(surface))
    if (length(missing) > 0L) {
        stop(
            sprintf(
                "Surface property fields are missing: %s.",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    object <- unique(surface[, fields, with = FALSE])
    if (collapse::any_duplicated(object$OUTPUT_ID)) {
        duplicate <- collapse::funique(
            object$OUTPUT_ID[collapse::fduplicated(
                object$OUTPUT_ID,
                all = TRUE
            )]
        )
        stop(
            sprintf(
                "Exported DeST surface(s) have inconsistent properties: %s.",
                paste(utils::head(duplicate, 10L), collapse = ", ")
            ),
            call. = FALSE
        )
    }

    numeric_fields <- setdiff(
        fields,
        c(
            "OUTPUT_ID",
            "NAME",
            "KIND_ENCLOSURE",
            "CONSTRUCTION",
            "BOUNDARY",
            "BOUNDARY_OBJECT"
        )
    )
    dt_force_numeric(object, numeric_fields)
    object
}

# Give each distinct exposed-face absorptance tuple a deterministic construction
# name. The matching material and Construction clones are created later by the
# construction converter, after all source layers have been resolved.
surface_property__assign_constructions <- function(surface) {
    surface <- data.table::copy(surface)
    object <- surface_property__object_table(surface)

    outside_fields <- c(
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE"
    )
    # Zero on an exposed-floor outside face is a literal source coefficient.
    # Native ground-reflection checks distinguish alpha=0 from alpha=0.6;
    # borrowing a wall's properties would introduce an absent solar gain.
    # Apply only the EnergyPlus thermal-absorptance limit below.
    invalid_inside <- object$OUTPUT_ID[
        !is.finite(object$INSIDE_SOLAR_ABSORPTANCE) |
            object$INSIDE_SOLAR_ABSORPTANCE < 0.0 |
            object$INSIDE_SOLAR_ABSORPTANCE > 1.0 |
            !is.finite(object$INSIDE_THERMAL_ABSORPTANCE) |
            object$INSIDE_THERMAL_ABSORPTANCE < 0.0 |
            object$INSIDE_THERMAL_ABSORPTANCE > 1.0
    ]
    invalid_outside <- object$OUTPUT_ID[
        object$BOUNDARY == "Outdoors" &
            (!is.finite(object$OUTSIDE_SOLAR_ABSORPTANCE) |
                object$OUTSIDE_SOLAR_ABSORPTANCE < 0.0 |
                object$OUTSIDE_SOLAR_ABSORPTANCE > 1.0 |
                !is.finite(object$OUTSIDE_THERMAL_ABSORPTANCE) |
                object$OUTSIDE_THERMAL_ABSORPTANCE < 0.0 |
                object$OUTSIDE_THERMAL_ABSORPTANCE > 1.0)
    ]
    invalid <- collapse::funique(c(invalid_inside, invalid_outside))
    if (length(invalid) > 0L) {
        stop(
            sprintf(
                "Invalid DeST surface absorptance or blackness for surface(s): %s.",
                paste(utils::head(invalid, 10L), collapse = ", ")
            ),
            call. = FALSE
        )
    }

    # EnergyPlus requires thermal absorptance to be greater than zero and no
    # greater than 0.99999. Preserve DeST's limiting values using the nearest
    # representable inputs used by every supported EnergyPlus version.
    thermal_fields <- c(
        "INSIDE_THERMAL_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE"
    )
    for (field in thermal_fields) {
        finite_idx <- which(is.finite(object[[field]]))
        data.table::set(
            object,
            finite_idx,
            field,
            pmin(pmax(object[[field]][finite_idx], 1e-6), 0.99999)
        )
    }

    # An interzone construction must remain the exact reverse of its peer.
    # Populate its outside material face from the peer's room-side properties;
    # ground is the only boundary without a radiatively exposed second face.
    peer_index <- collapse::fmatch(object$BOUNDARY_OBJECT, object$NAME)
    interzone <- object$BOUNDARY == "Surface" &
        object$NAME != object$BOUNDARY_OBJECT
    if (any(interzone & is.na(peer_index))) {
        stop(
            "Could not resolve an interzone surface property peer.",
            call. = FALSE
        )
    }
    interzone_rows <- collapse::whichv(interzone, TRUE)
    if (length(interzone_rows) > 0L) {
        peer_rows <- peer_index[interzone_rows]
        data.table::set(
            object,
            interzone_rows,
            "OUTSIDE_SOLAR_ABSORPTANCE",
            object$INSIDE_SOLAR_ABSORPTANCE[peer_rows]
        )
        data.table::set(
            object,
            interzone_rows,
            "OUTSIDE_THERMAL_ABSORPTANCE",
            object$INSIDE_THERMAL_ABSORPTANCE[peer_rows]
        )
    }
    self_rows <- collapse::whichv(
        object$BOUNDARY == "Surface" & object$NAME == object$BOUNDARY_OBJECT,
        TRUE
    )
    if (length(self_rows) > 0L) {
        data.table::set(
            object,
            self_rows,
            "OUTSIDE_SOLAR_ABSORPTANCE",
            object$INSIDE_SOLAR_ABSORPTANCE[self_rows]
        )
        data.table::set(
            object,
            self_rows,
            "OUTSIDE_THERMAL_ABSORPTANCE",
            object$INSIDE_THERMAL_ABSORPTANCE[self_rows]
        )
    }
    ground_rows <- collapse::whichv(object$BOUNDARY, "Ground")
    if (length(ground_rows) > 0L) {
        for (field in outside_fields) {
            data.table::set(object, ground_rows, field, NA_real_)
        }
    }
    has_outside <- is.finite(object$OUTSIDE_SOLAR_ABSORPTANCE) &
        is.finite(object$OUTSIDE_THERMAL_ABSORPTANCE)
    data.table::set(object, NULL, "BASE_CONSTRUCTION", object$CONSTRUCTION)
    outside_suffix <- data.table::fifelse(
        has_outside,
        sprintf(
            " o-a%.15g-e%.15g",
            object$OUTSIDE_SOLAR_ABSORPTANCE,
            object$OUTSIDE_THERMAL_ABSORPTANCE
        ),
        ""
    )
    data.table::set(
        object,
        NULL,
        "CONSTRUCTION",
        sprintf(
            "%s [DeST i-a%.15g-e%.15g%s]",
            object$BASE_CONSTRUCTION,
            object$INSIDE_SOLAR_ABSORPTANCE,
            object$INSIDE_THERMAL_ABSORPTANCE,
            outside_suffix
        )
    )

    # Reuse the original construction only when DeST requests the exact
    # EnergyPlus defaults on every exposed face.
    default_rows <- which(
        object$INSIDE_SOLAR_ABSORPTANCE == 0.7 &
            object$INSIDE_THERMAL_ABSORPTANCE == 0.9 &
            (!has_outside |
                (object$OUTSIDE_SOLAR_ABSORPTANCE == 0.7 &
                    object$OUTSIDE_THERMAL_ABSORPTANCE == 0.9))
    )
    if (length(default_rows) > 0L) {
        data.table::set(
            object,
            default_rows,
            "CONSTRUCTION",
            object$BASE_CONSTRUCTION[default_rows]
        )
    }
    match_idx <- collapse::fmatch(surface$OUTPUT_ID, object$OUTPUT_ID)
    for (field in c(
        "BASE_CONSTRUCTION",
        "CONSTRUCTION",
        "INSIDE_SOLAR_ABSORPTANCE",
        "INSIDE_THERMAL_ABSORPTANCE",
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE"
    )) {
        data.table::set(surface, NULL, field, object[[field]][match_idx])
    }
    surface
}

# Validate DeST film coefficients on every exported opaque surface before
# emitting SurfaceProperty:ConvectionCoefficients records.
surface_property__convection_table <- function(surface) {
    object <- surface_property__object_table(surface)
    invalid_inside <- object$OUTPUT_ID[
        !is.finite(object$INSIDE_CONVECTION_COEFFICIENT) |
            object$INSIDE_CONVECTION_COEFFICIENT < 0.1
    ]
    invalid_outside <- object$OUTPUT_ID[
        object$BOUNDARY == "Outdoors" &
            (!is.finite(object$OUTSIDE_CONVECTION_COEFFICIENT) |
                object$OUTSIDE_CONVECTION_COEFFICIENT < 0.1)
    ]
    invalid <- collapse::funique(c(invalid_inside, invalid_outside))
    if (length(invalid) > 0L) {
        stop(
            sprintf(
                "Invalid DeST convection coefficient for surface(s): %s.",
                paste(utils::head(invalid, 10L), collapse = ", ")
            ),
            call. = FALSE
        )
    }
    object
}

# Convert DeST's fixed room-side and outdoor-side film coefficients to one
# SurfaceProperty value list per exported opaque surface.
surface_property__convection_values <- function(surface) {
    object <- surface_property__convection_table(surface)
    surf_names <- object$NAME
    inside <- object$INSIDE_CONVECTION_COEFFICIENT
    outside <- object$OUTSIDE_CONVECTION_COEFFICIENT
    is_outdoors <- object$BOUNDARY == "Outdoors"

    lapply(seq_len(nrow(object)), function(index) {
        value <- list(
            surface_name = surf_names[[index]],
            convection_coefficient_1_location = "Inside",
            convection_coefficient_1_type = "Value",
            convection_coefficient_1 = inside[[index]]
        )
        if (is_outdoors[[index]]) {
            value <- c(
                value,
                list(
                    convection_coefficient_2_location = "Outside",
                    convection_coefficient_2_type = "Value",
                    convection_coefficient_2 = outside[[index]]
                )
            )
        }
        value
    })
}

# Build the long field table expected by conv__load() for all opaque-surface
# SurfaceProperty:ConvectionCoefficients objects in one vectorized pass.
surface_property__convection_records <- function(surface) {
    object <- surface_property__convection_table(surface)
    n_obj <- nrow(object)
    if (n_obj == 0L) {
        return(data.table::data.table())
    }
    ids <- seq_len(n_obj)
    out_idx <- collapse::whichv(object$BOUNDARY, "Outdoors")
    n_out <- length(out_idx)

    records <- data.table::data.table(
        id = c(rep.int(ids, 4L), rep.int(out_idx, 3L)),
        class = "SurfaceProperty:ConvectionCoefficients",
        index = c(
            rep(c(1L, 2L, 3L, 4L), each = n_obj),
            rep(c(7L, 8L, 9L), each = n_out)
        ),
        value = c(
            as.character(object$NAME),
            rep.int("Inside", n_obj),
            rep.int("Value", n_obj),
            as.character(object$INSIDE_CONVECTION_COEFFICIENT),
            rep.int("Outside", n_out),
            rep.int("Value", n_out),
            as.character(object$OUTSIDE_CONVECTION_COEFFICIENT[out_idx])
        )
    )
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
        which(!surface$TYPE_SURFACE %in% c(1L, 2L))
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
    south_direction <- geom__south_direction(dest)
    surface <- surface[,
        geom__orient_surface_polygon(.SD, south_direction, geometry_profile),
        by = "OUTPUT_ID"
    ]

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
            face <- data.table::data.table(
                POINT_X = px,
                POINT_Y = py,
                POINT_Z = pz
            )
            cleaned <- geom__coordinates(surface__simplify_polygon(
                face,
                profile
            ))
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
        # representative of every coordinate-wise 1 cm vertex cluster.
        max_vertices <- sum(face_nrows)
        ux <- numeric(max_vertices)
        uy <- numeric(max_vertices)
        uz <- numeric(max_vertices)
        n_unique <- 0L
        vertex_cache <- new.env(hash = TRUE, parent = emptyenv())
        vertex_index <- function(px, py, pz) {
            key <- paste(px, py, pz, sep = "/")
            cached <- vertex_cache[[key]]
            if (!is.null(cached)) {
                return(cached)
            }
            if (n_unique > 0L) {
                idx <- seq_len(n_unique)
                close <- which(
                    abs(ux[idx] - px) < vertex_tolerance &
                        abs(uy[idx] - py) < vertex_tolerance &
                        abs(uz[idx] - pz) < vertex_tolerance
                )
                if (length(close) > 0L) {
                    vertex_cache[[key]] <- close[[1L]]
                    return(close[[1L]])
                }
            }
            n_unique <<- n_unique + 1L
            ux[[n_unique]] <<- px
            uy[[n_unique]] <<- py
            uz[[n_unique]] <<- pz
            vertex_cache[[key]] <- n_unique
            n_unique
        }
        face_indices <- lapply(faces, function(face) {
            nr <- nrow(face)
            out <- integer(nr)
            for (r in seq_len(nr)) {
                out[[r]] <- vertex_index(face[r, 1L], face[r, 2L], face[r, 3L])
            }
            out
        })
        edge_keys_all <- function(indices) {
            starts <- unlist(indices, use.names = FALSE)
            if (!length(starts)) {
                return(character())
            }
            ends <- unlist(
                lapply(indices, function(index) {
                    if (!length(index)) {
                        return(integer())
                    }
                    c(index[-1L], index[[1L]])
                }),
                use.names = FALSE
            )
            geom__edge_key(starts, ends)
        }

        first_edges <- edge_keys_all(face_indices)
        first_sizes <- if (length(first_edges)) {
            collapse::GRP(
                first_edges,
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

        unique_vertices <- cbind(
            ux[seq_len(n_unique)],
            uy[seq_len(n_unique)],
            uz[seq_len(n_unique)]
        )
        # Only a failed first pass receives every near-collinear room vertex.
        # This mirrors EnergyPlus's computationally intensive fallback and
        # avoids creating new high-count edges in an already closed shell.
        expanded_indices <- lapply(seq_along(faces), function(face_i) {
            face <- faces[[face_i]]
            f_idx <- face_indices[[face_i]]
            nr <- nrow(face)
            chunks <- vector("list", nr)
            following <- seq_len(nr) %% nr + 1L
            for (index in seq_len(nr)) {
                start <- face[index, ]
                end <- face[following[[index]], ]
                direction <- end - start
                edge_length <- sqrt(sum(direction^2))
                if (edge_length <= profile$zero_distance) {
                    next
                }

                start_distance <- abs(sweep(
                    unique_vertices,
                    2L,
                    start,
                    "-"
                ))
                end_distance <- abs(sweep(
                    unique_vertices,
                    2L,
                    end,
                    "-"
                ))
                not_endpoint <- rowSums(start_distance >= vertex_tolerance) >
                    0L &
                    rowSums(end_distance >= vertex_tolerance) > 0L
                relative <- sweep(unique_vertices, 2L, start, "-")
                unit <- direction / edge_length
                perpendicular <- relative -
                    outer(
                        as.vector(relative %*% unit),
                        unit
                    )
                line_distance <- sqrt(rowSums(perpendicular^2))
                between_error <- abs(
                    edge_length -
                        sqrt(rowSums(relative^2)) -
                        sqrt(rowSums(end_distance^2))
                )
                candidate <- which(
                    not_endpoint &
                        line_distance < vertex_tolerance &
                        between_error < vertex_tolerance
                )
                if (length(candidate) > 0L) {
                    position <- as.vector(
                        relative[candidate, , drop = FALSE] %*% direction
                    ) /
                        sum(direction^2)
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
        second_edges <- edge_keys_all(expanded_indices)
        second_grp <- if (length(second_edges)) {
            collapse::GRP(second_edges, sort = FALSE)
        }
        bad_edges <- if (!is.null(second_grp)) {
            second_grp$groups[[1L]][collapse::whichv(
                second_grp$group.sizes,
                2L,
                invert = TRUE
            )]
        } else {
            character()
        }
        # T-junctions accepted by the engine's second pass require no repair.
        # First-pass edge differences are candidates only for a truly open room.
        if (!length(bad_edges)) {
            return(list(
                output_ids = character(),
                points = matrix(numeric(), 0L, 3L),
                score = 0,
                defects = 0,
                first_defects = 0
            ))
        }
        first_grp <- if (length(first_edges)) {
            collapse::GRP(first_edges, sort = FALSE)
        }
        first_bad <- if (!is.null(first_grp)) {
            first_grp$groups[[1L]][collapse::whichv(
                first_grp$group.sizes,
                2L,
                invert = TRUE
            )]
        } else {
            character()
        }
        first_bad_faces <- vapply(
            face_indices,
            function(index) {
                if (!length(index)) {
                    return(FALSE)
                }
                following <- c(index[-1L], index[[1L]])
                any(geom__edge_key(index, following) %in% first_bad)
            },
            logical(1L)
        )
        bad_faces <- vapply(
            expanded_indices,
            function(index) {
                if (!length(index)) {
                    return(FALSE)
                }
                following <- c(index[-1L], index[[1L]])
                any(geom__edge_key(index, following) %in% bad_edges)
            },
            logical(1L)
        )
        vertices <- unique(as.integer(unlist(strsplit(
            bad_edges,
            "/",
            fixed = TRUE
        ))))
        list(
            output_ids = output_ids[bad_faces | first_bad_faces],
            bad_output_ids = output_ids[bad_faces],
            points = unique_vertices[vertices, , drop = FALSE],
            defects = length(bad_edges),
            first_defects = length(first_bad),
            score = 1000 * length(bad_edges) + length(first_bad)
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
    key <- sprintf(
        "%.12f|%.12f|%.12f",
        surface$POINT_X,
        surface$POINT_Y,
        surface$POINT_Z
    )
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
        previous <- c(nrow(xyz), seq_len(nrow(xyz) - 1L))
        incoming <- xyz - xyz[previous, , drop = FALSE]
        outgoing <- xyz[following, , drop = FALSE] - xyz
        incoming_length <- sqrt(rowSums(incoming^2))
        outgoing_length <- sqrt(rowSums(outgoing^2))
        if (
            any(incoming_length < distance_tolerance) ||
                any(outgoing_length < distance_tolerance)
        ) {
            return(NULL)
        }

        xy <- frame$xy
        xy_in <- xy - xy[previous, , drop = FALSE]
        xy_out <- xy[following, , drop = FALSE] - xy
        turn <- xy_in[, 1L] * xy_out[, 2L] - xy_in[, 2L] * xy_out[, 1L]
        scale <- incoming_length * outgoing_length
        # Collinear boundary points do not require a real exported diagonal.
        turns <- turn[abs(turn) > sin(angle_tolerance) * scale]
        if (!length(turns) || !(all(turns > 0.0) || all(turns < 0.0))) {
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
    point <- point[,
        {
            surface__validate_outline(.SD, profile, .BY$PLANE)
            value <- surface__simplify_polygon(.SD, profile)
            if (
                nrow(value) >= 3L &&
                    abs(
                        geom__polygon_area(value) -
                            geom__polygon_area(.SD)
                    ) >
                        profile$area
            ) {
                stop(
                    sprintf(
                        "DeST middle plane %s loses area during vertex cleanup.",
                        .BY$PLANE
                    ),
                    call. = FALSE
                )
            }
            if (nrow(value) < 3L) {
                stop(
                    sprintf(
                        "DeST middle plane %s collapses under EnergyPlus vertex cleanup; the source face cannot be silently omitted.",
                        .BY$PLANE
                    ),
                    call. = FALSE
                )
            }
            value
        },
        by = "PLANE"
    ]
    empty_window <- window[0L]
    window_by_plane <- if (nrow(window) > 0L) {
        g_win <- collapse::GRP(window$PLANE, sort = FALSE)
        list(
            planes = g_win$groups[[1L]],
            rows = collapse::gsplit(seq_len(nrow(window)), g_win)
        )
    }
    point <- point[,
        {
            concave <- !geom__polygon_is_convex(.SD, profile$angle)
            if (concave && .BY$PLANE %in% convex_planes) {
                # Only consumers requiring convex clipping enter this branch.
                # Prefer direct convex regions for shadow geometry. A protected
                # point alone does not require this split: the later closure
                # check decides which convex faces need junction repair.
                avoid_points <- if (is.null(window_by_plane)) {
                    empty_window
                } else {
                    win_idx <- collapse::fmatch(
                        .BY$PLANE,
                        window_by_plane$planes
                    )
                    if (is.na(win_idx)) {
                        empty_window
                    } else {
                        collapse::ss(window, window_by_plane$rows[[win_idx]])
                    }
                }
                surface__partition_polygon(.SD, avoid_points, profile)
            } else {
                copy <- data.table::copy(.SD)
                data.table::set(copy, NULL, "PART", 1L)
                data.table::set(
                    copy,
                    NULL,
                    "POINT_NO",
                    seq_len(nrow(copy)) - 1L
                )
                copy
            }
        },
        by = "PLANE"
    ]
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
        relative <- sweep(candidates, 2L, start, "-")
        position <- as.vector(relative %*% difference / length_squared)
        # The residual (P - A) - t*d is the component perpendicular to the
        # edge. Its norm must be within tolerance for P to be collinear.
        projected <- relative -
            position * rep(difference, each = nrow(relative))
        edge_length <- sqrt(length_squared)
        # EnergyPlus treats vertices less than 0.01 m apart as coincident. Do
        # not insert a junction that EnergyPlus would immediately collapse back
        # into either endpoint.
        on_segment <- position * edge_length >= distance_tolerance &
            (1.0 - position) * edge_length >= distance_tolerance &
            sqrt(rowSums(projected^2)) <= tolerance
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
        direction <- end - start
        length_squared <- sum(direction^2)
        relative <- sweep(avoid_xy, 2L, start, "-")
        position <- as.vector(relative %*% direction / length_squared)
        projected <- relative - position * rep(direction, each = nrow(relative))
        interior <- position > tolerance & position < 1.0 - tolerance
        if (!any(interior)) {
            return(Inf)
        }
        min(sqrt(rowSums(projected[interior, , drop = FALSE]^2)))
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
                radial_length <- sqrt(rowSums(sweep(xy, 2L, center, "-")^2))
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

# Remove redundant vertices from one ordered DeST surface polygon while
# retaining turns and at least the three vertices needed for a valid face.
surface__simplify_polygon <- function(
    surface,
    profile = eplus_geom__profile()
) {
    distance_tolerance <- profile$coordinate_distance
    surface <- data.table::copy(surface)

    repeat {
        n_vertex <- nrow(surface)
        coordinates <- geom__coordinates(surface)
        following <- seq_len(n_vertex) %% n_vertex + 1L
        short_edge <- which(
            sqrt(rowSums(
                (coordinates - coordinates[following, , drop = FALSE])^2
            )) <
                distance_tolerance
        )
        if (n_vertex <= 3L) {
            # A triangle with a sub-centimetre edge becomes a line after
            # EnergyPlus merges the two endpoints. The source face is already
            # below EnergyPlus's representable resolution, so omit the sliver.
            if (length(short_edge) > 0L) {
                return(surface[0L])
            }
            break
        }
        if (length(short_edge) > 0L) {
            # EnergyPlus collapses sub-centimetre edges even when their endpoint
            # is a topology junction. Remove exactly one endpoint per iteration
            # before part creation so no exported triangle can become degenerate.
            remove <- following[short_edge[[1L]]]
            surface <- surface[-remove]
            next
        }

        redundant <- surface__redundant_vertices(surface, profile)
        if ("PROTECTED" %in% names(surface)) {
            redundant <- redundant & !surface$PROTECTED
        }

        if (!any(redundant) || n_vertex - sum(redundant) < 3L) {
            break
        }
        surface <- surface[!redundant]
    }

    if (nrow(surface) >= 3L) {
        # Vertex cleanup can collapse a very narrow source polygon into one line even
        # when its remaining edges are long. Omit the zero-area face before any
        # normal or convexity calculation tries to interpret it.
        if (
            sqrt(sum(geom__newell_vector(surface)^2)) <=
                profile$normal_magnitude
        ) {
            return(surface[0L])
        }
    }

    data.table::set(surface, NULL, "POINT_NO", seq_len(nrow(surface)) - 1L)
    surface
}
