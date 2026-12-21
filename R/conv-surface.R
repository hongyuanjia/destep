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
surface__validate_outline <- function(
    value,
    profile,
    plane,
    max_planarity = profile$planarity_distance
) {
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
    if (frame$planarity_error > max_planarity) {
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
    cleanup_cache = NULL,
    sliver_adjusted_rooms = character(),
    raw_surface = NULL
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
    surface <- if (
        length(sliver_adjusted_rooms) > 0L || !is.null(raw_surface)
    ) {
        surface__repair_local_edges(
            surface,
            window,
            profile,
            cleanup_cache = cleanup_cache,
            sliver_adjusted_rooms = sliver_adjusted_rooms,
            raw_surface = raw_surface
        )
    } else if (is.null(cleanup_cache)) {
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
            -- KIND describes the construction role, but KIND 4 (SYS_GROUNDFLOOR)
            -- is also used by DeST for underground basement walls (TILT = 90)
            -- and earth-covered ceilings (AZIMUTH = -999), while KIND 5 is a
            -- shared floor/ceiling construction whose room-side role depends on
            -- its DeST direction sentinel. KIND 6 is an exposed floor and must
            -- not be treated as a roof, otherwise its normal is forced upward.
            CASE
                WHEN E.KIND = %d OR E.KIND = %d THEN 'Wall'
                WHEN E.KIND = %d                THEN 'Roof'
                WHEN E.KIND = %d AND S.AZIMUTH = %g THEN 'Roof'
                WHEN E.KIND = %d AND S.TILT >= 45 AND S.TILT <= 135 THEN 'Wall'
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
            P.X                                            AS POINT_X,
            P.Y                                            AS POINT_Y,
            P.Z                                            AS POINT_Z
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
            DEST_AZIMUTH_SENTINEL$roof_up,
            DEST_ENCLOSURE_KIND$floor,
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

# Check whether the database provides the full opening source schema needed to
# share one cached 6-table opening query across surface__opening_table() and
# window__source_table() / door__source_table().
surface__has_opening_source_schema <- function(dest, table) {
    geom_schema <- list(
        MAIN_ENCLOSURE = c("ID", "SIDE1", "SIDE2", "MIDDLE_PLANE"),
        PLANE = c("PLANE_ID", "GEOMETRY"),
        GEOMETRY = c("GEOMETRY_ID", "BOUNDARY_LOOP_ID"),
        LOOP_POINT = c("LOOP_ID", "POINT", "POINT_NO"),
        POINT = c("POINT_ID", "X", "Y", "Z"),
        DEFAULT_SETTING = c("TABLE_NAME", "FIELD_NAME", "TYPE", "LONG")
    )
    if (identical(table, "WINDOW")) {
        required <- c(
            list(
                WINDOW = c(
                    "ID",
                    "NAME",
                    "TYPE",
                    "WINDOW_CONSTRUCTION",
                    "OF_ENCLOSURE",
                    "SIDE1",
                    "SIDE2",
                    "MIDDLE_PLANE"
                ),
                SURFACE = c(
                    "SURFACE_ID",
                    "NAME",
                    "TYPE",
                    "AZIMUTH",
                    "TILT",
                    "VENTILATION_COEF"
                ),
                SYS_WINDOW = c("WINDOW_ID", "CNAME")
            ),
            geom_schema
        )
    } else {
        required <- c(
            list(
                DOOR = c(
                    "ID",
                    "NAME",
                    "DOOR_CONSTRUCTION",
                    "OF_ENCLOSURE",
                    "SIDE1",
                    "SIDE2",
                    "MIDDLE_PLANE"
                ),
                SURFACE = c(
                    "SURFACE_ID",
                    "NAME",
                    "TYPE",
                    "AZIMUTH",
                    "TILT",
                    "ABSORB_COEF",
                    "BLACKNESS",
                    "VENTILATION_COEF"
                ),
                SYS_DOOR = c("DOOR_ID", "CNAME")
            ),
            geom_schema
        )
    }
    db_has_schema(dest, required)
}

# Read and cache the shared 6-table WINDOW or DOOR opening geometry + host +
# construction join once per conversion so surface__opening_table() and
# window__source_table() / door__source_table() never execute it twice.
# Returns a read-only cached data.table; callers that mutate must copy first.
surface__opening_source_table <- function(dest, table) {
    table <- match.arg(table, c("WINDOW", "DOOR"))
    conv__cache_get(dest, paste0("opening_source:", table), function() {
        enclosure_plane_expr <- if (
            db_has_fields(dest, "MAIN_ENCLOSURE", "MIDDLE_PLANE")
        ) {
            "E.MIDDLE_PLANE"
        } else {
            "NULL"
        }
        if (identical(table, "WINDOW")) {
            sql <- sprintf(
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
            P.X            AS POINT_X,
            P.Y            AS POINT_Y,
            P.Z            AS POINT_Z,
            E.ID           AS ENCLOSURE_ID,
            %s             AS ENCLOSURE_PLANE,
            P.POINT_ID     AS POINT_ID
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
                enclosure_plane_expr,
                sql__plane_loop_points_joins("W.MIDDLE_PLANE", join = "LEFT")
            )
        } else {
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
            sql <- sprintf(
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
            P.X            AS POINT_X,
            P.Y            AS POINT_Y,
            P.Z            AS POINT_Z,
            E.ID           AS ENCLOSURE_ID,
            %s             AS ENCLOSURE_PLANE,
            P.POINT_ID     AS POINT_ID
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
                enclosure_plane_expr,
                sql__plane_loop_points_joins("DR.MIDDLE_PLANE", join = "LEFT")
            )
        }
        data.table::setDT(DBI::dbGetQuery(dest, sql))
    })
}

# Read both window and door outlines for host clipping and local-cut protection.
# Prefix source IDs by table so independently numbered doors/windows stay distinct.
# Reuses surface__opening_source_table() whenever the full opening schema is
# present so surface and subsurface conversion share one cached 6-table join.
surface__opening_table <- function(dest) {
    tables <- c("WINDOW", "DOOR")
    rows <- lapply(tables, function(table) {
        if (!db_has_rows(dest, table)) {
            return(NULL)
        }
        if (surface__has_opening_source_schema(dest, table)) {
            src <- surface__opening_source_table(dest, table)
            keep <- which(!is.na(src$ENCLOSURE_ID) & !is.na(src$POINT_ID))
            if (length(keep) == 0L) {
                return(data.table::data.table(
                    OPENING_ID = character(),
                    PLANE = integer(),
                    POINT_NO = integer(),
                    POINT_X = numeric(),
                    POINT_Y = numeric(),
                    POINT_Z = numeric()
                ))
            }
            return(data.table::data.table(
                OPENING_ID = paste0(table, "/", src$ID[keep]),
                PLANE = src$ENCLOSURE_PLANE[keep],
                POINT_NO = src$POINT_NO[keep],
                POINT_X = src$POINT_X[keep],
                POINT_Y = src$POINT_Y[keep],
                POINT_Z = src$POINT_Z[keep]
            ))
        }
        data.table::setDT(DBI::dbGetQuery(
            dest,
            sprintf(
                "
        SELECT
            '%s/' || W.ID AS OPENING_ID,
            E.MIDDLE_PLANE AS PLANE,
            L.POINT_NO,
            P.X AS POINT_X,
            P.Y AS POINT_Y,
            P.Z AS POINT_Z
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

# Canonical sorted 3-D coordinate signature for matching inner LOOP_POINT loops
# against converted WINDOW / DOOR opening outlines on the same middle plane.
surface__polygon_matches_opening <- function(
    hole_coords,
    opening_coords,
    profile
) {
    match_tol <- max(
        if (!is.null(profile$source_closure_distance)) {
            profile$source_closure_distance
        } else {
            1e-5
        },
        1e-4
    )
    sort_coords <- function(m) {
        ord <- order(m[, 1L], m[, 2L], m[, 3L])
        m[ord, , drop = FALSE]
    }
    if (nrow(hole_coords) == nrow(opening_coords)) {
        hs <- sort_coords(hole_coords)
        os <- sort_coords(opening_coords)
        if (max(abs(hs - os)) <= match_tol) {
            return(TRUE)
        }
    }
    hk <- surface__simplify_coordinates(hole_coords, profile)
    ok <- surface__simplify_coordinates(opening_coords, profile)
    if (length(hk) == 0L || length(hk) != length(ok)) {
        return(FALSE)
    }
    hs <- sort_coords(hole_coords[hk, , drop = FALSE])
    os <- sort_coords(opening_coords[ok, , drop = FALSE])
    max(abs(hs - os)) <= match_tol
}

# Read structural inner hole loops from LOOP_POINT.OF_GEOMETRY (loops whose
# LOOP_ID differs from GEOMETRY.BOUNDARY_LOOP_ID), excluding inner loops that
# correspond to WINDOW or DOOR openings (which EnergyPlus subtracts directly).
surface__hole_table <- function(
    dest,
    window = data.table::data.table(),
    profile = eplus_geom__profile()
) {
    empty_holes <- data.table::data.table(
        PLANE = integer(),
        LOOP_ID = integer(),
        POINT_NO = integer(),
        POINT_X = numeric(),
        POINT_Y = numeric(),
        POINT_Z = numeric()
    )
    if (!inherits(dest, "DBIConnection")) {
        return(empty_holes)
    }
    required <- list(
        MAIN_ENCLOSURE = c("ID", "KIND", "MIDDLE_PLANE"),
        PLANE = c("PLANE_ID", "GEOMETRY"),
        GEOMETRY = c("GEOMETRY_ID", "BOUNDARY_LOOP_ID"),
        LOOP_POINT = c("LOOP_ID", "POINT", "POINT_NO", "OF_GEOMETRY"),
        POINT = c("POINT_ID", "X", "Y", "Z")
    )
    if (!db_has_schema(dest, required)) {
        return(empty_holes)
    }
    holes <- DBI::dbGetQuery(
        dest,
        sprintf(
            "
        SELECT DISTINCT
            E.MIDDLE_PLANE AS PLANE,
            L.LOOP_ID      AS LOOP_ID,
            L.POINT_NO     AS POINT_NO,
            P.X            AS POINT_X,
            P.Y            AS POINT_Y,
            P.Z            AS POINT_Z
        FROM MAIN_ENCLOSURE E
        INNER JOIN PLANE PL ON E.MIDDLE_PLANE = PL.PLANE_ID
        INNER JOIN GEOMETRY G ON PL.GEOMETRY = G.GEOMETRY_ID
        INNER JOIN LOOP_POINT L
            ON L.OF_GEOMETRY = G.GEOMETRY_ID
            AND L.LOOP_ID != G.BOUNDARY_LOOP_ID
        INNER JOIN POINT P ON L.POINT = P.POINT_ID
        WHERE E.KIND IN (%d, %d, %d, %d)
        ORDER BY E.MIDDLE_PLANE, L.LOOP_ID, L.POINT_NO
        ",
            DEST_ENCLOSURE_KIND$roof,
            DEST_ENCLOSURE_KIND$ground_floor,
            DEST_ENCLOSURE_KIND$floor,
            DEST_ENCLOSURE_KIND$air_floor
        )
    )
    if (nrow(holes) == 0L) {
        return(empty_holes)
    }
    data.table::setDT(holes)
    dt_force_numeric(holes, c("POINT_X", "POINT_Y", "POINT_Z"))
    if (is.null(window) || nrow(window) == 0L) {
        return(holes)
    }

    shared_planes <- intersect(unique(holes$PLANE), unique(window$PLANE))
    if (length(shared_planes) == 0L) {
        return(holes)
    }

    keep_mask <- rep(TRUE, nrow(holes))
    for (p in shared_planes) {
        win_rows <- collapse::whichv(window$PLANE, p)
        w_sub <- collapse::ss(window, win_rows)
        g_w <- collapse::GRP(w_sub$OPENING_ID, sort = FALSE)
        w_groups <- collapse::gsplit(seq_len(nrow(w_sub)), g_w)
        w_mats <- lapply(w_groups, function(idx) {
            cbind(
                w_sub$POINT_X[idx],
                w_sub$POINT_Y[idx],
                w_sub$POINT_Z[idx]
            )
        })

        h_rows <- collapse::whichv(holes$PLANE, p)
        h_sub <- collapse::ss(holes, h_rows)
        g_h <- collapse::GRP(h_sub$LOOP_ID, sort = FALSE)
        h_groups <- collapse::gsplit(seq_len(nrow(h_sub)), g_h)
        for (hg in h_groups) {
            h_mat <- cbind(
                h_sub$POINT_X[hg],
                h_sub$POINT_Y[hg],
                h_sub$POINT_Z[hg]
            )
            matched <- any(vapply(
                w_mats,
                function(wm) {
                    surface__polygon_matches_opening(h_mat, wm, profile)
                },
                logical(1L)
            ))
            if (matched) {
                keep_mask[h_rows[hg]] <- FALSE
            }
        }
    }
    collapse::ss(holes, which(keep_mask))
}

# Build concise IDF Version comments summarizing applied structural hole cuts,
# bounded sub-cm notch simplifications, and omitted degenerate slivers.
surface__geometry_repair_comments <- function(repairs) {
    if (is.null(repairs) || !is.list(repairs)) {
        return(character())
    }
    out <- character()
    if (
        !is.null(repairs$structural_holes) &&
            nrow(repairs$structural_holes) > 0L
    ) {
        sh <- repairs$structural_holes
        out <- c(
            out,
            sprintf(
                "destep structural holes: punched %d hole(s) across %d slab plane(s) into %d convex part(s) (total hole area %.2f m2)",
                sum(sh$hole_count),
                nrow(sh),
                sum(sh$part_count),
                sum(sh$hole_area)
            )
        )
    }
    if (
        !is.null(repairs$simplified_notches) &&
            nrow(repairs$simplified_notches) > 0L
    ) {
        sn <- repairs$simplified_notches
        out <- c(
            out,
            sprintf(
                "destep sub-cm notch cleanup: simplified %d plane(s) (max area delta %.6f m2)",
                nrow(sn),
                max(sn$area_delta)
            )
        )
    }
    if (
        !is.null(repairs$omitted_slivers) && nrow(repairs$omitted_slivers) > 0L
    ) {
        os <- repairs$omitted_slivers
        out <- c(
            out,
            sprintf(
                "destep omitted sub-cm slivers: %d degenerate piece(s) across plane(s) %s (total area %.5f m2)",
                nrow(os),
                paste(unique(os$source_plane), collapse = ","),
                sum(os$raw_area)
            )
        )
    }
    if (
        !is.null(repairs$unclosed_source_rooms) &&
            nrow(repairs$unclosed_source_rooms) > 0L
    ) {
        ur <- repairs$unclosed_source_rooms
        out <- c(
            out,
            sprintf(
                "destep pre-existing unclosed source shells: %d room(s) (%s); source outlines and ROOM.VOLUME preserved",
                nrow(ur),
                paste(ur$room, collapse = ", ")
            )
        )
    }
    out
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
                # 1: Name
                as.character(surface$NAME[starts]),
                # 2: Surface Type
                as.character(surface$TYPE[starts]),
                # 3: Construction Name
                as.character(surface$CONSTRUCTION[starts]),
                # 4: Zone Name
                as.character(surface$ROOM[starts]),
                # 5 (6 in >= 9.6, Space Name inserted at 5): Outside Boundary Condition
                as.character(boundary),
                # 7 (8 in >= 9.6): Sun Exposure
                data.table::fifelse(is_outdoors, "SunExposed", "NoSun"),
                # 8 (9 in >= 9.6): Wind Exposure
                data.table::fifelse(is_outdoors, "WindExposed", "NoWind"),
                # 9 (10 in >= 9.6): View Factor to Ground
                rep.int("Autocalculate", n_obj),
                # 10 (11 in >= 9.6): Number of Vertices
                as.character(n_verts)
            )
        ),
        if (length(has_boundary_obj) > 0L) {
            data.table::data.table(
                id = ids[has_boundary_obj],
                class = "BuildingSurface:Detailed",
                index = rep.int(6L + offset, length(has_boundary_obj)),
                # 6 (7 in >= 9.6): Outside Boundary Condition Object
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
                # 11+ (12+ in >= 9.6): Vertex k X-coordinate
                as.character(as.double(surface$POINT_X[ord])),
                # 12+ (13+ in >= 9.6): Vertex k Y-coordinate
                as.character(as.double(surface$POINT_Y[ord])),
                # 13+ (14+ in >= 9.6): Vertex k Z-coordinate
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
    compile = TRUE,
    expand_storeys = FALSE
) {
    checkmate::assert_flag(compile)
    surface_convection <- match.arg(surface_convection, c("dest", "energyplus"))
    surface <- surface__source_table(dest, geometry_profile)
    window <- surface__opening_table(dest)
    holes <- surface__hole_table(dest, window, geometry_profile)

    # Normalize shared middle planes once, preferring complete source polygons.
    # Reuse precomputed plane cleanup results across closure repair so untouched
    # single-part planes avoid repeated vertex simplification and key hashing.
    cleanup_cache <- new.env(hash = TRUE, parent = emptyenv())
    norm <- surface__normalize_topology(
        surface,
        window,
        geometry_profile,
        cleanup_cache = cleanup_cache,
        holes = holes,
        return_diagnostics = TRUE,
        expand_storeys = expand_storeys
    )
    if (data.table::is.data.table(norm)) {
        surface <- norm
        repairs <- list(
            structural_holes = data.table::data.table(
                source_plane = integer(),
                hole_count = integer(),
                outer_area = numeric(),
                hole_area = numeric(),
                net_area = numeric(),
                part_count = integer()
            ),
            omitted_slivers = data.table::data.table(
                source_plane = integer(),
                enclosure_ids = character(),
                rooms = character(),
                kind_enclosure = integer(),
                part_index = integer(),
                raw_area = numeric(),
                sliver_width = numeric(),
                reason = character()
            ),
            simplified_notches = data.table::data.table(
                source_plane = integer(),
                raw_area = numeric(),
                kept_area = numeric(),
                area_delta = numeric(),
                relative_delta = numeric()
            ),
            unclosed_source_rooms = data.table::data.table(
                room = character(),
                defects_source = integer(),
                defects_engine = integer()
            )
        )
        sliver_adjusted_rooms <- character()
        raw_real_surface <- NULL
    } else {
        surface <- norm$surface
        repairs <- norm$repairs
        sliver_adjusted_rooms <- norm$sliver_adjusted_rooms
        raw_real_surface <- norm$raw_real_surface
    }
    if (nrow(repairs$omitted_slivers) > 0L) {
        os <- repairs$omitted_slivers
        warn(
            sprintf(
                paste(
                    "Omitted %d degenerate sub-centimetre middle-plane sliver(s)",
                    "(plane(s) %s; total raw area %.5f m2; max width %.2f mm)",
                    "that collapse under EnergyPlus 0.01 m vertex cleanup.",
                    "See destep_audit(idf)$surface_geometry_repairs$omitted_slivers."
                ),
                nrow(os),
                paste(unique(os$source_plane), collapse = ", "),
                sum(os$raw_area),
                1000 * max(os$sliver_width)
            ),
            class = "destep_omitted_degenerate_sliver",
            slivers = data.table::copy(os)
        )
    }
    # remove the surface indicating outside environment and grounds
    surface <- collapse::ss(
        surface,
        which(!surface$TYPE_SURFACE %in% DEST_SURFACE_TYPE$exterior_exposed)
    )
    surface <- surface__preserve_boundaries(
        surface,
        window,
        geometry_profile,
        cleanup_cache = cleanup_cache,
        sliver_adjusted_rooms = sliver_adjusted_rooms,
        raw_surface = raw_real_surface
    )
    if (
        !is.null(cleanup_cache$source_unclosed_rooms) &&
            nrow(cleanup_cache$source_unclosed_rooms) > 0L
    ) {
        repairs$unclosed_source_rooms <- cleanup_cache$source_unclosed_rooms
    }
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
            audit = list(
                boundary_diagnostics = pairs,
                geometry_repairs = repairs
            )
        ))
    }

    out <- conv__compile_records(ep, record_list)
    conv__result(
        objects = out,
        facts = list(table = surface),
        audit = list(
            boundary_diagnostics = pairs,
            geometry_repairs = repairs
        )
    )
}

# Clean up one single-loop coordinate matrix under EnergyPlus's vertex rules
# with principled area-preservation checks: collinear-only cleanup allows
# angle-induced floating-point drift up to 1e-6 * area, while non-opening slabs
# allow bounded sub-cm step notch simplification (<= 0.5% relative and <= 0.05 m2).
surface__cleanup_single_loop <- function(
    coords,
    plane_id,
    is_opening_host,
    profile,
    frame = NULL
) {
    if (is.null(frame)) {
        frame <- surface__validate_outline(coords, profile, plane_id)
    }
    has_short_edge <- geom__polygon_min_edge(coords) <
        profile$coordinate_distance
    keep <- surface__simplify_coordinates(coords, profile, input_valid = TRUE)
    if (length(keep) < 3L) {
        return(list(
            status = "collapsed",
            coords = coords[integer(), , drop = FALSE],
            frame = frame,
            has_short_edge = has_short_edge,
            area_delta = frame$area
        ))
    }
    if (length(keep) == nrow(coords)) {
        return(list(
            status = "clean",
            coords = coords,
            frame = frame,
            has_short_edge = has_short_edge,
            area_delta = 0.0
        ))
    }
    kept_coords <- coords[keep, , drop = FALSE]
    kept_frame <- geom__polygon_frame(kept_coords, profile$normal_magnitude)
    area_delta <- abs(kept_frame$area - frame$area)
    if (!has_short_edge) {
        collinear_tol <- max(profile$area, frame$area * 1e-6)
        if (kept_frame$valid && area_delta <= collinear_tol) {
            return(list(
                status = "clean",
                coords = kept_coords,
                frame = kept_frame,
                has_short_edge = FALSE,
                area_delta = area_delta
            ))
        }
        return(list(
            status = "area_loss",
            coords = kept_coords,
            frame = kept_frame,
            has_short_edge = FALSE,
            area_delta = area_delta
        ))
    }
    if (kept_frame$valid && area_delta <= profile$area) {
        return(list(
            status = "clean",
            coords = kept_coords,
            frame = kept_frame,
            has_short_edge = TRUE,
            area_delta = area_delta
        ))
    }
    rel_delta <- if (frame$area > 0.0) area_delta / frame$area else Inf
    if (
        !isTRUE(is_opening_host) &&
            kept_frame$valid &&
            kept_frame$area > profile$area &&
            area_delta <= 0.05 &&
            rel_delta <= 0.005
    ) {
        return(list(
            status = "notch_simplified",
            coords = kept_coords,
            frame = kept_frame,
            has_short_edge = TRUE,
            raw_area = frame$area,
            kept_area = kept_frame$area,
            area_delta = area_delta,
            relative_delta = rel_delta
        ))
    }
    list(
        status = "area_loss",
        coords = kept_coords,
        frame = kept_frame,
        has_short_edge = TRUE,
        area_delta = area_delta
    )
}

# Build one canonical polygon per source middle plane. Concavity alone does
# not require decomposition; only explicit clipping consumers, structural inner
# hole slabs, and mixed sub-cm L-ribbons are pre-split here.
# When `cleanup_cache` is supplied, untouched post-normalization plane matrices
# are seeded for integer PLANE lookup in downstream closure checks.
surface__normalize_topology <- function(
    surface,
    window = data.table::data.table(),
    profile = eplus_geom__profile(),
    cleanup_cache = NULL,
    holes = NULL,
    return_diagnostics = FALSE,
    expand_storeys = FALSE
) {
    coordinate_columns <- geom__coordinate_columns()
    # Separate per-surface metadata from middle-plane coordinates so a shared
    # polygon is normalized once and then copied consistently to both rooms.
    metadata <- unique(
        surface[, setdiff(names(surface), coordinate_columns), with = FALSE],
        by = "ID"
    )
    window_plane <- unique(window$PLANE)
    point <- unique(
        surface[, c("PLANE", coordinate_columns), with = FALSE],
        by = c("PLANE", "POINT_NO")
    )

    empty_repairs <- list(
        structural_holes = data.table::data.table(
            source_plane = integer(),
            hole_count = integer(),
            outer_area = numeric(),
            hole_area = numeric(),
            net_area = numeric(),
            part_count = integer()
        ),
        omitted_slivers = data.table::data.table(
            source_plane = integer(),
            enclosure_ids = character(),
            rooms = character(),
            kind_enclosure = integer(),
            part_index = integer(),
            raw_area = numeric(),
            sliver_width = numeric(),
            reason = character()
        ),
        simplified_notches = data.table::data.table(
            source_plane = integer(),
            raw_area = numeric(),
            kept_area = numeric(),
            area_delta = numeric(),
            relative_delta = numeric()
        ),
        unclosed_source_rooms = data.table::data.table(
            room = character(),
            defects_source = integer(),
            defects_engine = integer()
        )
    )

    plane_frames <- NULL
    pt_planes <- point$PLANE[0L]
    plane_cleaned <- list()
    pre_split_planes <- integer()
    hole_audit_rows <- list()
    sliver_audit_rows <- list()
    notch_audit_rows <- list()
    sliver_adjusted_rooms <- character()

    if (nrow(point) > 0L) {
        g_pt <- collapse::GRP(point$PLANE, sort = FALSE)
        pt_planes <- g_pt$groups[[1L]]
        pt_rows <- collapse::gsplit(seq_len(nrow(point)), g_pt)
        pt_x <- as.double(point$POINT_X)
        pt_y <- as.double(point$POINT_Y)
        pt_z <- as.double(point$POINT_Z)
        n_planes <- length(pt_planes)

        # Index structural inner holes by plane once.
        hole_by_plane <- list()
        if (!is.null(holes) && nrow(holes) > 0L) {
            g_hp <- collapse::GRP(holes$PLANE, sort = FALSE)
            hp_planes <- g_hp$groups[[1L]]
            hp_groups <- collapse::gsplit(seq_len(nrow(holes)), g_hp)
            for (hi in seq_along(hp_planes)) {
                h_dt <- collapse::ss(holes, hp_groups[[hi]])
                g_hl <- collapse::GRP(h_dt$LOOP_ID, sort = FALSE)
                hl_groups <- collapse::gsplit(seq_len(nrow(h_dt)), g_hl)
                hole_by_plane[[as.character(hp_planes[[hi]])]] <- lapply(
                    hl_groups,
                    function(hidx) {
                        cbind(
                            h_dt$POINT_X[hidx],
                            h_dt$POINT_Y[hidx],
                            h_dt$POINT_Z[hidx]
                        )
                    }
                )
            }
        }

        # Validate outer frames and estimate per-room floor/envelope area for
        # relative sliver bounds before per-plane cleanup.
        raw_frames <- vector("list", n_planes)
        raw_coords_list <- vector("list", n_planes)
        plane_areas <- numeric(n_planes)
        mild_warp_lim <- if (!is.null(profile$mild_warp_distance)) {
            profile$mild_warp_distance
        } else {
            profile$planarity_distance
        }
        for (i in seq_len(n_planes)) {
            plane_id <- pt_planes[[i]]
            idx <- pt_rows[[i]]
            coords <- cbind(pt_x[idx], pt_y[idx], pt_z[idx])
            raw_coords_list[[i]] <- coords
            is_open_or_holed <- (plane_id %in% window_plane) ||
                !is.null(hole_by_plane[[as.character(plane_id)]])
            max_plan <- if (is_open_or_holed) {
                profile$planarity_distance
            } else {
                mild_warp_lim
            }
            raw_frames[[i]] <- surface__validate_outline(
                coords,
                profile,
                plane_id,
                max_planarity = max_plan
            )
            plane_areas[[i]] <- raw_frames[[i]]$area
        }

        # Precompute each real room's floor area (fallback: total face area) and
        # map plane -> incident metadata for bounded sliver checks.
        real_mask <- if ("TYPE_SURFACE" %in% names(metadata)) {
            !metadata$TYPE_SURFACE %in% DEST_SURFACE_TYPE$exterior_exposed
        } else {
            rep(TRUE, nrow(metadata))
        }
        meta_real <- collapse::ss(metadata, which(real_mask))
        room_area_map <- numeric()
        if (nrow(meta_real) > 0L) {
            p_area <- plane_areas[collapse::fmatch(meta_real$PLANE, pt_planes)]
            floor_mask <- meta_real$TYPE == "Floor"
            use_floor <- if (any(floor_mask)) {
                collapse::fsum(
                    p_area[floor_mask],
                    meta_real$ROOM[floor_mask],
                    na.rm = TRUE
                )
            } else {
                numeric()
            }
            all_room_areas <- collapse::fsum(
                p_area,
                meta_real$ROOM,
                na.rm = TRUE
            )
            room_area_map <- all_room_areas
            if (length(use_floor) > 0L) {
                hit_r <- intersect(names(use_floor), names(room_area_map))
                room_area_map[hit_r] <- use_floor[hit_r]
            }
        }

        can_omit_sliver <- function(
            part_coords,
            part_frame,
            is_opening_host,
            inc_rooms
        ) {
            if (isTRUE(is_opening_host) || length(inc_rooms) == 0L) {
                return(list(ok = FALSE, width = Inf, area = Inf))
            }
            width <- geom__polygon_caliper_width(part_coords, part_frame)
            p_area <- if (isTRUE(part_frame$valid)) {
                part_frame$area
            } else {
                geom__polygon_area(part_coords)
            }
            room_areas <- unname(room_area_map[inc_rooms])
            room_areas <- room_areas[!is.na(room_areas) & room_areas > 0.0]
            if (length(room_areas) == 0L) {
                return(list(ok = FALSE, width = width, area = p_area))
            }
            min_room <- min(room_areas)
            ok <- width < profile$coordinate_distance &&
                p_area < 0.25 &&
                p_area < 0.01 * min_room
            list(ok = ok, width = width, area = p_area)
        }

        point_chunks <- vector("list", n_planes)
        raw_point_chunks <- if (isTRUE(return_diagnostics)) {
            vector("list", n_planes)
        }
        frame_planes <- integer()
        frame_list <- list()
        clean_planes <- integer()
        clean_coords <- list()
        sliver_rooms_acc <- character()

        for (i in seq_len(n_planes)) {
            plane_id <- pt_planes[[i]]
            coords <- raw_coords_list[[i]]
            frame <- raw_frames[[i]]
            is_opening_host <- plane_id %in% window_plane
            meta_rows <- collapse::whichv(metadata$PLANE, plane_id)
            inc_rooms <- unique(metadata$ROOM[
                meta_rows[
                    if ("TYPE_SURFACE" %in% names(metadata)) {
                        !metadata$TYPE_SURFACE[meta_rows] %in%
                            DEST_SURFACE_TYPE$exterior_exposed
                    } else {
                        seq_along(meta_rows)
                    }
                ]
            ])
            encl_str <- paste(
                unique(metadata$ENCLOSURE_ID[meta_rows]),
                collapse = ","
            )
            room_str <- paste(inc_rooms, collapse = ", ")
            kind_val <- if (
                "KIND_ENCLOSURE" %in% names(metadata) && length(meta_rows) > 0L
            ) {
                as.integer(metadata$KIND_ENCLOSURE[[meta_rows[[1L]]]])
            } else {
                NA_integer_
            }

            if (!is.null(raw_point_chunks)) {
                raw_point_chunks[[i]] <- data.table::data.table(
                    PLANE = plane_id,
                    POINT_NO = seq_len(nrow(coords)) - 1L,
                    POINT_X = coords[, 1L],
                    POINT_Y = coords[, 2L],
                    POINT_Z = coords[, 3L],
                    PART = 1L
                )
            }
            plane_holes <- hole_by_plane[[as.character(plane_id)]]
            if (!is.null(plane_holes) && length(plane_holes) > 0L) {
                outer_res <- surface__cleanup_single_loop(
                    coords,
                    plane_id,
                    is_opening_host,
                    profile,
                    frame = frame
                )
                if (!outer_res$status %in% c("clean", "notch_simplified")) {
                    stop(
                        sprintf(
                            "DeST middle plane %s collapses or loses area under vertex cleanup before hole partitioning.",
                            plane_id
                        ),
                        call. = FALSE
                    )
                }
                if (identical(outer_res$status, "notch_simplified")) {
                    notch_audit_rows[[length(notch_audit_rows) + 1L]] <- list(
                        source_plane = as.integer(plane_id),
                        raw_area = outer_res$raw_area,
                        kept_area = outer_res$kept_area,
                        area_delta = outer_res$area_delta,
                        relative_delta = outer_res$relative_delta
                    )
                    sliver_rooms_acc <- c(sliver_rooms_acc, inc_rooms)
                }
                clean_holes <- lapply(seq_along(plane_holes), function(hk) {
                    hc <- plane_holes[[hk]]
                    hf <- geom__polygon_frame(hc, profile$normal_magnitude)
                    hr <- surface__cleanup_single_loop(
                        hc,
                        plane_id,
                        FALSE,
                        profile,
                        frame = hf
                    )
                    if (!hr$status %in% c("clean", "notch_simplified")) {
                        stop(
                            sprintf(
                                "DeST middle plane %s structural inner hole %d fails vertex cleanup.",
                                plane_id,
                                hk
                            ),
                            call. = FALSE
                        )
                    }
                    hr$coords
                })
                hp <- surface__partition_polygon_with_holes(
                    outer_res$coords,
                    clean_holes,
                    plane_id,
                    profile,
                    outer_frame = outer_res$frame
                )
                point_chunks[[i]] <- hp$points
                if (!is.null(raw_point_chunks)) {
                    raw_point_chunks[[i]] <- hp$points
                }
                pre_split_planes <- c(pre_split_planes, plane_id)
                hole_audit_rows[[length(hole_audit_rows) + 1L]] <- hp$audit
                next
            }

            res <- surface__cleanup_single_loop(
                coords,
                plane_id,
                is_opening_host,
                profile,
                frame = frame
            )
            if (res$status %in% c("clean", "notch_simplified")) {
                kc <- res$coords
                if (identical(res$status, "notch_simplified")) {
                    notch_audit_rows[[length(notch_audit_rows) + 1L]] <- list(
                        source_plane = as.integer(plane_id),
                        raw_area = res$raw_area,
                        kept_area = res$kept_area,
                        area_delta = res$area_delta,
                        relative_delta = res$relative_delta
                    )
                    sliver_rooms_acc <- c(sliver_rooms_acc, inc_rooms)
                }
                if (res$frame$planarity_error > profile$planarity_distance) {
                    tri_input <- data.table::data.table(
                        PLANE = plane_id,
                        POINT_NO = seq_len(nrow(kc)) - 1L,
                        POINT_X = kc[, 1L],
                        POINT_Y = kc[, 2L],
                        POINT_Z = kc[, 3L]
                    )
                    tri_parts <- surface__triangulate_polygon(
                        tri_input,
                        profile = profile,
                        frame = res$frame
                    )
                    point_chunks[[i]] <- collapse::ss(
                        tri_parts,
                        j = c("PLANE", coordinate_columns, "PART")
                    )
                    pre_split_planes <- c(pre_split_planes, plane_id)
                } else {
                    point_chunks[[i]] <- data.table::data.table(
                        PLANE = plane_id,
                        POINT_NO = seq_len(nrow(kc)) - 1L,
                        POINT_X = kc[, 1L],
                        POINT_Y = kc[, 2L],
                        POINT_Z = kc[, 3L],
                        PART = 1L
                    )
                    frame_planes <- c(frame_planes, plane_id)
                    frame_list[[length(frame_list) + 1L]] <- res$frame
                    clean_planes <- c(clean_planes, plane_id)
                    clean_coords[[length(clean_coords) + 1L]] <- kc
                }
                next
            }

            # Single-loop failure: split mixed concave L-ribbons before cleanup,
            # or omit bounded non-opening sub-cm slivers with full audit trail.
            if (
                res$has_short_edge &&
                    !is_opening_host &&
                    !geom__polygon_is_convex(
                        coords,
                        profile$angle,
                        frame = frame
                    )
            ) {
                raw_parts <- surface__partition_raw_concave(
                    coords,
                    profile,
                    frame
                )
                surviving <- list()
                for (pi in seq_along(raw_parts)) {
                    pc <- raw_parts[[pi]]
                    pf <- geom__polygon_frame(pc, profile$normal_magnitude)
                    pr <- surface__cleanup_single_loop(
                        pc,
                        plane_id,
                        FALSE,
                        profile,
                        frame = pf
                    )
                    if (pr$status %in% c("clean", "notch_simplified")) {
                        surviving[[length(surviving) + 1L]] <- pr$coords
                        if (identical(pr$status, "notch_simplified")) {
                            notch_audit_rows[[
                                length(notch_audit_rows) + 1L
                            ]] <- list(
                                source_plane = as.integer(plane_id),
                                raw_area = pr$raw_area,
                                kept_area = pr$kept_area,
                                area_delta = pr$area_delta,
                                relative_delta = pr$relative_delta
                            )
                            sliver_rooms_acc <- c(sliver_rooms_acc, inc_rooms)
                        }
                    } else {
                        chk <- can_omit_sliver(
                            pc,
                            pf,
                            is_opening_host,
                            inc_rooms
                        )
                        if (!chk$ok) {
                            stop(
                                sprintf(
                                    "DeST middle plane %s loses area during vertex cleanup.",
                                    plane_id
                                ),
                                call. = FALSE
                            )
                        }
                        sliver_audit_rows[[
                            length(sliver_audit_rows) + 1L
                        ]] <- list(
                            source_plane = as.integer(plane_id),
                            enclosure_ids = encl_str,
                            rooms = room_str,
                            kind_enclosure = kind_val,
                            part_index = as.integer(pi),
                            raw_area = chk$area,
                            sliver_width = chk$width,
                            reason = "concave_ribbon_sub_cm_part"
                        )
                        sliver_rooms_acc <- c(sliver_rooms_acc, inc_rooms)
                    }
                }
                if (length(surviving) > 0L) {
                    point_chunks[[i]] <- data.table::rbindlist(lapply(
                        seq_along(surviving),
                        function(sp_i) {
                            sc <- surviving[[sp_i]]
                            data.table::data.table(
                                PLANE = plane_id,
                                POINT_NO = seq_len(nrow(sc)) - 1L,
                                POINT_X = sc[, 1L],
                                POINT_Y = sc[, 2L],
                                POINT_Z = sc[, 3L],
                                PART = sp_i
                            )
                        }
                    ))
                    pre_split_planes <- c(pre_split_planes, plane_id)
                }
                next
            }

            if (res$has_short_edge) {
                chk <- can_omit_sliver(
                    coords,
                    frame,
                    is_opening_host,
                    inc_rooms
                )
                if (chk$ok) {
                    sliver_audit_rows[[length(sliver_audit_rows) + 1L]] <- list(
                        source_plane = as.integer(plane_id),
                        enclosure_ids = encl_str,
                        rooms = room_str,
                        kind_enclosure = kind_val,
                        part_index = 1L,
                        raw_area = chk$area,
                        sliver_width = chk$width,
                        reason = if (identical(res$status, "collapsed")) {
                            "sub_cm_sliver_collapsed"
                        } else {
                            "sub_cm_sliver_area_loss"
                        }
                    )
                    sliver_rooms_acc <- c(sliver_rooms_acc, inc_rooms)
                    next
                }
            }

            if (identical(res$status, "collapsed")) {
                stop(
                    sprintf(
                        "DeST middle plane %s collapses under EnergyPlus vertex cleanup; the source face cannot be silently omitted.",
                        plane_id
                    ),
                    call. = FALSE
                )
            }
            stop(
                sprintf(
                    "DeST middle plane %s loses area during vertex cleanup.",
                    plane_id
                ),
                call. = FALSE
            )
        }

        non_empty <- Filter(Negate(is.null), point_chunks)
        point <- if (length(non_empty) > 0L) {
            data.table::rbindlist(non_empty, use.names = TRUE)
        } else {
            data.table::data.table(
                PLANE = pt_planes[0L],
                POINT_NO = integer(),
                POINT_X = numeric(),
                POINT_Y = numeric(),
                POINT_Z = numeric(),
                PART = integer()
            )
        }
        pt_planes <- clean_planes
        plane_cleaned <- clean_coords
        plane_frames <- list(planes = frame_planes, frames = frame_list)
        sliver_adjusted_rooms <- unique(sliver_rooms_acc)
    }

    # Only clean, single-loop clipping consumers without openings can add a
    # new edge endpoint. All other planes keep the existing decomposition.
    convex_planes <- surface__convex_planes(surface, window, profile)
    if (length(pt_planes)) {
        # Expansion can replace a repeated floor or ceiling with the opposite
        # template. Never rely on a physical junction that a copy could lose.
        protected <- c(window_plane, pre_split_planes)
        if (expand_storeys) {
            repeated <- meta_real$STOREY_MULTIPLIER > 1L &
                meta_real$TYPE %in% c("Floor", "Ceiling", "Roof")
            protected <- c(protected, meta_real$PLANE[repeated])
        }
        rectangles <- surface__closed_rectangles(
            point,
            surface,
            meta_real,
            plane_frames,
            setdiff(convex_planes, window_plane),
            profile,
            protected = protected
        )
        if (nrow(rectangles) > 0L) {
            selected <- unique(rectangles$PLANE)
            point <- data.table::rbindlist(
                list(
                    collapse::ss(point, which(!point$PLANE %in% selected)),
                    rectangles
                ),
                use.names = TRUE
            )
            pre_split_planes <- c(pre_split_planes, selected)
        }
    }
    point <- surface__decompose_planes(
        point,
        surface,
        window,
        profile,
        plane_frames = plane_frames,
        pre_split_planes = pre_split_planes,
        convex_planes = convex_planes
    )
    if (!is.null(cleanup_cache) && nrow(point) > 0L && length(pt_planes) > 0L) {
        # Only planes left unsplit (PART_COUNT == 1L) still match their
        # pre-decomposition simplified coordinates verbatim.
        g_post <- collapse::GRP(point$PLANE, sort = FALSE)
        unsplit <- point$PART_COUNT[g_post$group.starts] == 1L
        if (any(unsplit)) {
            unsplit_planes <- g_post$groups[[1L]][unsplit]
            hit <- collapse::fmatch(unsplit_planes, pt_planes)
            keep_hit <- which(!is.na(hit))
            if (length(keep_hit) > 0L) {
                cleanup_cache$plane_cleaned <- list(
                    planes = pt_planes[hit[keep_hit]],
                    coords = plane_cleaned[hit[keep_hit]]
                )
            }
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

    if (!isTRUE(return_diagnostics)) {
        return(surface)
    }

    repairs <- list(
        structural_holes = if (length(hole_audit_rows) > 0L) {
            data.table::rbindlist(hole_audit_rows)
        } else {
            empty_repairs$structural_holes
        },
        omitted_slivers = if (length(sliver_audit_rows) > 0L) {
            data.table::rbindlist(sliver_audit_rows)
        } else {
            empty_repairs$omitted_slivers
        },
        simplified_notches = if (length(notch_audit_rows) > 0L) {
            data.table::rbindlist(notch_audit_rows)
        } else {
            empty_repairs$simplified_notches
        }
    )
    raw_real_surface <- if (isTRUE(return_diagnostics) && nrow(point) > 0L) {
        raw_pt <- data.table::rbindlist(raw_point_chunks, use.names = TRUE)
        raw_surf <- collapse::join(
            collapse::ss(
                metadata,
                which(
                    !metadata$TYPE_SURFACE %in%
                        DEST_SURFACE_TYPE$exterior_exposed
                )
            ),
            raw_pt,
            on = "PLANE",
            how = "inner",
            multiple = TRUE,
            verbose = 0L
        )
        data.table::set(
            raw_surf,
            NULL,
            "OUTPUT_ID",
            sprintf("%s-%d", raw_surf$ID, raw_surf$PART)
        )
        collapse::ss(
            raw_surf,
            j = c("ROOM", "TYPE", "OUTPUT_ID", "POINT_X", "POINT_Y", "POINT_Z")
        )
    } else {
        NULL
    }
    list(
        surface = surface,
        repairs = repairs,
        sliver_adjusted_rooms = sliver_adjusted_rooms,
        raw_real_surface = raw_real_surface
    )
}
