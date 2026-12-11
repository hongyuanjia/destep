# Read opaque and transparent layers for every distinct DeST door
# construction referenced directly or through the default setting.
const__door_layers <- function(dest) {
    glass_ratio_expr <- if (db_has_fields(dest, "SYS_DOOR", "GLASS_RAT")) {
        "S.GLASS_RAT"
    } else {
        "NULL"
    }
    DBI::dbGetQuery(
        dest,
        sprintf(
            "
        WITH DR AS (
            SELECT DOOR_CONSTRUCTION, MIN(OF_ENCLOSURE) AS OF_ENCLOSURE
            FROM DOOR
            WHERE DOOR_CONSTRUCTION != 0
            GROUP BY DOOR_CONSTRUCTION
            UNION
            SELECT D.LONG AS DOOR_CONSTRUCTION, DR.OF_ENCLOSURE
            FROM DOOR DR
            LEFT JOIN DEFAULT_SETTING D
            ON DR.DOOR_CONSTRUCTION = 0 AND
               %s
            WHERE D.LONG IS NOT NULL
        )
        SELECT * FROM (
            SELECT
                S.DOOR_ID             AS ID,
                S.CNAME               AS NAME,
                -- use KIND = -2 to indicate that the construction is a door
                %d                    AS KIND,
                -- mark the normal layer as 0
                0                     AS LAYER_NO,
                -- DeST stores the door-body material thickness in millimetres
                -- in GAP_LENGTH; the host wall thickness is unrelated.
                S.GAP_LENGTH          AS LENGTH,
                S.MATERIAL_ID         AS MATERIAL_ID,
                M.CNAME               AS MATERIAL_NAME,
                M.CONDUCTIVITY        AS MATERIAL_CONDUCTIVITY,
                M.DENSITY             AS MATERIAL_DENSITY,
                M.SPECIFIC_HEAT       AS MATERIAL_SPECIFIC_HEAT,
                NULL                  AS MATERIAL_GROUP,
                NULL                  AS MATERIAL_EXTINCTION_COEFFICIENT,
                NULL                  AS MATERIAL_REFRACTIVE_INDEX,
                NULL                  AS MATERIAL_EMISSIVITY,
                %s                    AS GLASS_RATIO
            FROM DR D
            LEFT JOIN SYS_DOOR S
            ON D.DOOR_CONSTRUCTION = S.DOOR_ID
            LEFT JOIN SYS_MATERIAL M
            ON S.MATERIAL_ID = M.MATERIAL_ID
        ) WHERE ID IS NOT NULL -- in case there are no doors
        UNION
        SELECT * FROM (
            SELECT
                S.DOOR_ID             AS ID,
                S.CNAME               AS NAME,
                -- use KIND = -2 to indicate that the construction is a door
                %d                    AS KIND,
                -- mark the glaze layer as 1
                1                     AS LAYER_NO,
                M.THICK               AS LENGTH,
                S.APP_ID              AS MATERIAL_ID,
                M.CNAME               AS MATERIAL_NAME,
                M.CONDUCTIVITY        AS MATERIAL_CONDUCTIVITY,
                M.DENSITY             AS MATERIAL_DENSITY,
                M.SPECIFIC_HEAT       AS MATERIAL_SPECIFIC_HEAT,
                M.GROUP_ID            AS MATERIAL_GROUP,
                M.EX_COEF             AS MATERIAL_EXTINCTION_COEFFICIENT,
                M.RF_COEF             AS MATERIAL_REFRACTIVE_INDEX,
                M.EMISSIVITY          AS MATERIAL_EMISSIVITY,
                %s                    AS GLASS_RATIO
            FROM DR D
            LEFT JOIN SYS_DOOR S
            ON D.DOOR_CONSTRUCTION = S.DOOR_ID AND S.APP_ID != 0 AND S.APP_FLAG = 1
            LEFT JOIN SYS_APP_MATERIAL M
            -- APP_ID identifies the transparent material; MATERIAL_ID is the
            -- separate opaque door-body material.
            ON S.APP_ID = M.APP_MATERIAL_ID
        ) WHERE ID IS NOT NULL -- in case there are no glaze layers
        ",
            sql__default_setting_on("DOOR", "DOOR_CONSTRUCTION", "D"),
            DEST_ENCLOSURE_KIND$door,
            glass_ratio_expr,
            DEST_ENCLOSURE_KIND$door,
            glass_ratio_expr
        )
    )
}

# Read every opaque construction layer referenced by MAIN_ENCLOSURE, resolving
# DeST's construction table from the enclosure kind.
const__opaque_layers <- function(dest) {
    # The construction ID refers to different tables based on the kind of the
    # construction:
    #
    # KIND = 1 -> SYS_OUTWALL     -> SYS_OUTWALL_MATERIAL     -> MATERIAL
    # KIND = 2 -> SYS_INWALL      -> SYS_INWALL_MATERIAL      -> MATERIAL
    # KIND = 3 -> SYS_ROOF        -> SYS_ROOF_MATERIAL        -> MATERIAL
    # KIND = 4 -> SYS_GROUNDFLOOR -> SYS_GROUNDFLOOR_MATERIAL -> MATERIAL
    # KIND = 5 -> SYS_MIDDLEFLOOR -> SYS_MIDDLEFLOOR_MATERIAL -> MATERIAL
    # KIND = 6 -> SYS_AIRFLOOR    -> SYS_AIRFLOOR_MATERIAL    -> MATERIAL
    # TODO: translate Chinese names?
    DBI::dbGetQuery(
        dest,
        sprintf(
            "
        WITH SYS_CONST AS (
            %s
        ),
        SYS_CONST_MATERIAL AS (
            %s
        ),
        CONST AS (
            SELECT DISTINCT CONSTRUCTION, KIND FROM MAIN_ENCLOSURE WHERE CONSTRUCTION != 0
            UNION
            SELECT DISTINCT D.LONG AS CONSTRUCTION, E.KIND
            FROM MAIN_ENCLOSURE E
            LEFT JOIN DEFAULT_SETTING D
            -- handle default construction
            ON E.CONSTRUCTION = 0 AND E.KIND = D.KIND AND
            %s
            WHERE D.LONG IS NOT NULL
        )
        SELECT
            C.STRUCT_ID     AS ID,
            C.CNAME         AS NAME,
            CONST.KIND      AS KIND,
            CM.LAYER_NO     AS LAYER_NO,
            CM.LENGTH       AS LENGTH,
            CM.MATERIAL_ID  AS MATERIAL_ID,
            M.CNAME         AS MATERIAL_NAME,
            M.CONDUCTIVITY  AS MATERIAL_CONDUCTIVITY,
            M.DENSITY       AS MATERIAL_DENSITY,
            M.SPECIFIC_HEAT AS MATERIAL_SPECIFIC_HEAT
        FROM CONST
        LEFT JOIN SYS_CONST C
        ON CONST.CONSTRUCTION = C.STRUCT_ID AND CONST.KIND = C.KIND
        LEFT JOIN SYS_CONST_MATERIAL CM
        ON C.STRUCT_ID = CM.STRUCT_ID AND C.KIND = CM.KIND
        LEFT JOIN SYS_MATERIAL M
        ON CM.MATERIAL_ID = M.MATERIAL_ID
        ",
            sql__opaque_enclosure_union(material = FALSE),
            sql__opaque_enclosure_union(material = TRUE),
            sql__default_setting_on("MAIN_ENCLOSURE", "CONSTRUCTION", "D")
        )
    )
}

# Append the soil layer that DeST adds automatically when serializing a
# ground-floor construction for Calload. Source ACCDB construction tables omit
# this layer, so it must be restored before normal/reverse stacks are derived.
const__append_dest_ground_soil <- function(layer) {
    layer <- if (data.table::is.data.table(layer)) {
        data.table::copy(layer)
    } else {
        collapse::qDT(layer, keep.attr = TRUE)
    }
    ground <- collapse::ss(
        layer,
        collapse::whichv(layer$KIND, DEST_ENCLOSURE_KIND$floor)
    )
    if (nrow(ground) == 0L) {
        return(layer)
    }

    material_id <- -900000004L
    material_name <- "DeST Automatic Soil"
    added_rows <- which(
        ground$MATERIAL_ID == material_id &
            ground$MATERIAL_NAME == material_name
    )
    # Idempotence belongs to each construction, not the whole input table.
    # A physical soil layer in the source is not this synthetic serialization
    # layer: identical names/properties do not establish that it replaces it.
    if (length(added_rows) > 0L) {
        added_match <- collapse::fmatch(
            list(ground$ID, ground$KIND),
            list(ground$ID[added_rows], ground$KIND[added_rows])
        )
        ground <- collapse::ss(ground, collapse::whichNA(added_match))
    }
    if (nrow(ground) == 0L) {
        return(layer)
    }

    # Properties alone cannot identify whether an exported physical soil layer
    # already includes the implicit soil. Preserve explicit inputs and diagnose
    # possible duplication instead of silently deleting a real material layer.
    matching_soil <- which(
        abs(ground$LENGTH - 1200) < 1e-8 &
            abs(ground$MATERIAL_CONDUCTIVITY - 0.93) < 1e-8 &
            abs(ground$MATERIAL_DENSITY - 1800) < 1e-8 &
            abs(ground$MATERIAL_SPECIFIC_HEAT - 1010) < 1e-8
    )
    if (length(matching_soil)) {
        warn(
            sprintf(
                paste(
                    "Construction(s) %s contain an explicit layer matching DeST automatic soil.",
                    "The explicit layer is retained and implicit soil added; verify whether",
                    "the source export already includes that implicit layer."
                ),
                paste(
                    collapse::funique(ground$ID[matching_soil]),
                    collapse = ", "
                )
            ),
            class = "destep_explicit_ground_soil"
        )
    }

    # DeST stores ground-floor source layers from the room side towards the
    # ground. Appending soil here consequently places it first in the reversed
    # outside-to-inside EnergyPlus construction used by the room-side surface.
    g_soil <- collapse::GRP(ground, c("ID", "KIND"), sort = FALSE)
    soil <- collapse::qDT(g_soil$groups)
    data.table::set(
        soil,
        NULL,
        "NAME",
        collapse::ffirst(
            ground$NAME,
            g_soil,
            na.rm = FALSE,
            use.g.names = FALSE
        )
    )
    data.table::set(
        soil,
        NULL,
        "LAYER_NO",
        collapse::fmax(
            ground$LAYER_NO,
            g_soil,
            na.rm = TRUE,
            use.g.names = FALSE
        ) +
            1L
    )
    data.table::set(soil, NULL, "LENGTH", 1200.0)
    data.table::set(soil, NULL, "MATERIAL_ID", material_id)
    data.table::set(soil, NULL, "MATERIAL_NAME", material_name)
    data.table::set(soil, NULL, "MATERIAL_CONDUCTIVITY", 0.93)
    data.table::set(soil, NULL, "MATERIAL_DENSITY", 1800.0)
    data.table::set(soil, NULL, "MATERIAL_SPECIFIC_HEAT", 1010.0)

    data.table::rbindlist(list(layer, soil), use.names = TRUE, fill = TRUE)
}

# Format material names with thickness suffixes. Use rounded millimetre names
# by default for backwards-stable naming, falling back to exact thickness only
# when distinct sub-millimetre thicknesses would otherwise collide.
const__format_thickness_names <- function(names, lengths) {
    rounded <- paste0(names, " ", round(lengths), "mm")
    if (length(names) <= 1L) {
        return(rounded)
    }
    g <- collapse::GRP(rounded, sort = FALSE)
    n_distinct <- collapse::fndistinct(
        lengths,
        g,
        na.rm = FALSE,
        TRA = "fill"
    )
    colliding <- collapse::whichv(n_distinct > 1L, TRUE)
    if (length(colliding) > 0L) {
        rounded[colliding] <- sprintf(
            "%s %gmm",
            names[colliding],
            as.double(lengths[colliding])
        )
    }
    rounded
}

# Normalize the referenced opaque and door DeST layers before EnergyPlus
# object tables are derived from them.
const__prepare_layers <- function(dest) {
    const__assert_ground_scope(dest)
    const <- const__opaque_layers(dest)
    data.table::setDT(const)
    const <- const__append_dest_ground_soil(const)

    # DOOR -> SYS_DOOR -> SYS_MATERIAL / SYS_APP_MATERIAL
    # Opaque doors use LAYER_NO = 0 (Surface Type = Door). Glazed doors
    # (APP_FLAG = 1 and APP_ID != 0) carry LAYER_NO = 1 and emit a glazing-only
    # Construction for Surface Type = GlassDoor in const__door_objects().
    door <- const__door_layers(dest)

    assert_unique_name(const$NAME[const$LAYER_NO == 0L], "construction")
    assert_unique_name(door$NAME[door$LAYER_NO == 0L], "door")

    data.table::setDT(const)
    data.table::setDT(door)
    # Layer order is semantic, so make it deterministic before building both
    # the source-direction and reversed EnergyPlus construction stacks.
    data.table::setorderv(const, c("ID", "KIND", "LAYER_NO"))
    data.table::setorderv(door, c("ID", "LAYER_NO"))

    # Append thickness to material names because EnergyPlus binds each material
    # object to one thickness. Preserve exact thickness when sub-millimetre
    # variants would otherwise collide after rounding.
    if (nrow(const) > 0L) {
        data.table::set(
            const,
            NULL,
            "MATERIAL_NAME",
            const__format_thickness_names(const$MATERIAL_NAME, const$LENGTH)
        )
    }
    if (nrow(door) > 0L) {
        data.table::set(
            door,
            NULL,
            "MATERIAL_NAME",
            const__format_thickness_names(door$MATERIAL_NAME, door$LENGTH)
        )
    }

    list(
        const = const,
        door = door
    )
}

# Return the normalized columns shared by opaque, glazing, and gas material
# object tables.
const__material_columns <- function() {
    c(
        "MATERIAL_ID",
        "LENGTH",
        "MATERIAL_NAME",
        "MATERIAL_CONDUCTIVITY",
        "MATERIAL_DENSITY",
        "MATERIAL_SPECIFIC_HEAT",
        "MATERIAL_GROUP",
        "MATERIAL_EXTINCTION_COEFFICIENT",
        "MATERIAL_REFRACTIVE_INDEX",
        "MATERIAL_EMISSIVITY"
    )
}

# Build the normal and reversed EnergyPlus Construction objects for a layered
# DeST construction. The optional kind marks non-opaque construction classes.
const__layered_constructions <- function(layer, by, kind = NULL) {
    if (nrow(layer) == 0L) {
        return(data.table::data.table())
    }

    normal <- layer[,
        by = by,
        list(
            name = .SD[["NAME"]][[1L]],
            value = list(c(
                # 1: Name
                .SD[["NAME"]][[1L]],
                # 2+: Outside Layer, Layer 2, ...
                .SD[["MATERIAL_NAME"]]
            ))
        )
    ]
    # Retain an explicit reciprocal stack for ground and interzone SIDE1
    # faces. Exterior walls and roofs use the normal outside-to-inside stack.
    reverse <- layer[,
        by = by,
        list(
            name = surface_property__reverse_construction_name(.SD[["NAME"]][[
                1L
            ]]),
            value = list(c(
                # 1: Name
                surface_property__reverse_construction_name(.SD[["NAME"]][[
                    1L
                ]]),
                # 2+: Outside Layer, Layer 2, ... (reversed)
                rev(.SD[["MATERIAL_NAME"]])
            ))
        )
    ]
    if (!is.null(kind)) {
        data.table::set(normal, NULL, "KIND", kind)
        data.table::set(reverse, NULL, "KIND", kind)
    }

    data.table::rbindlist(list(normal, reverse), use.names = TRUE, fill = TRUE)
}

# Select one material record for each material-and-thickness combination after
# applying an optional row mask for glazing, gas, or door-layer roles.
const__material_table <- function(layer, rows = NULL) {
    if (nrow(layer) == 0L) {
        return(data.table::data.table())
    }
    if (!is.null(rows)) {
        layer <- layer[rows]
    }
    columns <- intersect(const__material_columns(), names(layer))
    unique(
        layer[, .SD, .SDcols = columns],
        by = c("MATERIAL_ID", "LENGTH")
    )
}

# Build door constructions and separate opaque doors (Surface Type = Door)
# from glazed doors (Surface Type = GlassDoor). EnergyPlus forbids mixing
# opaque Material and WindowMaterial:* layers in one Construction, so glazed
# doors use their glazing layer only rather than stacking the opaque door body.
const__door_objects <- function(door) {
    if (nrow(door) == 0L) {
        empty <- data.table::data.table()
        return(list(construction = empty, material = empty, glazing = empty))
    }

    glazed_rows <- collapse::whichv(door$LAYER_NO, 1L)
    glazed_ids <- unique(door$ID[glazed_rows])
    if (length(glazed_ids) > 0L && "GLASS_RATIO" %in% names(door)) {
        ratios <- as.double(door$GLASS_RATIO[glazed_rows])
        partial <- which(is.finite(ratios) & ratios > 0 & ratios < 1)
        if (length(partial) > 0L) {
            warn(
                sprintf(
                    paste(
                        "Glazed DeST door construction(s) %s specify a partial",
                        "glass ratio (0 < GLASS_RAT < 1) and are mapped to",
                        "EnergyPlus GlassDoor using only the glazing layer;",
                        "opaque frame area is not modeled separately."
                    ),
                    paste(
                        unique(door$NAME[glazed_rows[partial]]),
                        collapse = ", "
                    )
                ),
                class = "destep_glazed_door_approximation"
            )
        }
    }

    is_glazed_opaque <- door$LAYER_NO == 0L & door$ID %in% glazed_ids
    construction_layers <- collapse::ss(
        door,
        collapse::whichv(is_glazed_opaque, FALSE)
    )
    opaque_rows <- door$LAYER_NO == 0L & !is_glazed_opaque

    # Door polygons can face either DeST enclosure side, so retain the same
    # explicit normal and reversed construction stacks used by other layers.
    construction <- const__layered_constructions(
        construction_layers,
        "ID",
        kind = DEST_ENCLOSURE_KIND$door
    )

    list(
        construction = construction,
        material = const__material_table(door, opaque_rows),
        glazing = const__material_table(door, door$LAYER_NO == 1L)
    )
}

# Derive deduplicated EnergyPlus construction and material tables from the
# normalized opaque and door layers, splicing optional window constructions
# in deterministic (opaque, window, door) order before property cloning.
const__object_tables <- function(source, window_construction = NULL) {
    opaque_const <- const__layered_constructions(
        source$const,
        c("ID", "KIND")
    )
    door <- const__door_objects(source$door)

    dt_const <- data.table::rbindlist(
        Filter(
            Negate(is.null),
            list(
                opaque_const,
                window_construction,
                door$construction
            )
        ),
        use.names = TRUE,
        fill = TRUE
    )
    if (nrow(dt_const) > 0L) {
        dt_const <- unique(dt_const, by = c("ID", "KIND", "name"))
    }
    dt_mat <- unique(
        data.table::rbindlist(
            list(
                const__material_table(source$const),
                door$material
            ),
            use.names = TRUE,
            fill = TRUE
        ),
        by = c("MATERIAL_ID", "LENGTH")
    )
    if (nrow(dt_mat) > 0L) {
        # Store EnergyPlus defaults explicitly so exposed-layer clones can
        # change only the DeST properties that have direct thermal meanings.
        data.table::set(
            dt_mat,
            NULL,
            "THERMAL_ABSORPTANCE",
            EP_SURFACE_PROP$default_thermal_abs
        )
        data.table::set(
            dt_mat,
            NULL,
            "SOLAR_ABSORPTANCE",
            EP_SURFACE_PROP$default_solar_abs
        )
        data.table::set(
            dt_mat,
            NULL,
            "VISIBLE_ABSORPTANCE",
            EP_SURFACE_PROP$default_solar_abs
        )
    }

    list(
        construction = dt_const,
        material = dt_mat,
        glazing = door$glazing,
        air = data.table::data.table()
    )
}

# MAIN_ENCLOSURE$CONSTRUCTION -> Construction -> Material
# Accepts an optional pre-extracted surface_properties spec table (from
# surface_property__extract_specs()) to apply exposed-face property clones.
const__convert <- function(
    dest,
    ep,
    surface_properties = NULL,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    if (!db_has_rows(dest, "MAIN_ENCLOSURE")) {
        return(NULL)
    }

    source <- const__prepare_layers(dest)
    window_const <- window__convert_constructions(dest, ep, compile = FALSE)
    object <- const__object_tables(source, window_const$construction)
    specs <- surface_property__extract_specs(surface_properties)
    object <- surface_property__apply_constructions(object, specs)
    const_records <- const__assemble_objects(
        ep,
        object$material,
        object$glazing,
        object$air,
        object$construction,
        compile = FALSE
    )
    record_list <- list(
        const = const_records,
        window_glazing = window_const$glazing
    )

    opening_schedules <- const__opening_schedule_audit(dest)
    if (nrow(opening_schedules) > 0L) {
        warn(
            sprintf(
                paste(
                    "DeST opening schedule(s) on %i window/door record(s) are not",
                    "mapped to EnergyPlus FenestrationSurface:Detailed (no",
                    "AirflowNetwork opening model is generated): %s."
                ),
                nrow(opening_schedules),
                paste(
                    sprintf(
                        "%s %d (SCHEDULE=%d)",
                        opening_schedules$OBJECT_TYPE,
                        opening_schedules$OBJECT_ID,
                        opening_schedules$SCHEDULE_ID
                    ),
                    collapse = "; "
                )
            ),
            class = "destep_unconverted_opening_schedule",
            schedules = opening_schedules
        )
    }

    source_table <- data.table::rbindlist(
        list(
            source$const,
            window_const$simple_glazing,
            source$door
        ),
        fill = TRUE
    )

    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = list(table = source_table),
            audit = list(
                windows = window_const$diagnostics,
                opening_schedules = opening_schedules
            )
        ))
    }

    conv__result(
        objects = conv__compile_records(ep, record_list),
        facts = list(table = source_table),
        audit = list(
            windows = window_const$diagnostics,
            opening_schedules = opening_schedules
        )
    )
}

# Audit non-zero DeST WINDOW.SCHEDULE / DOOR.SCHEDULE opening-schedule
# references so unconverted opening-control metadata is reported explicitly
# instead of being silently ignored.
const__opening_schedule_audit <- function(dest) {
    empty <- data.table::data.table(
        OBJECT_TYPE = character(),
        OBJECT_ID = integer(),
        OBJECT_NAME = character(),
        SCHEDULE_ID = integer(),
        SCHEDULE_NAME = character()
    )
    has_sched_tbl <- db_has_schema(
        dest,
        list(SCHEDULE_YEAR = c("SCHEDULE_ID", "NAME"))
    )

    rows <- lapply(c("WINDOW", "DOOR"), function(tbl) {
        if (
            !db_has_rows(dest, tbl) ||
                !db_has_schema(
                    dest,
                    stats::setNames(list(c("ID", "SCHEDULE")), tbl)
                )
        ) {
            return(NULL)
        }
        name_expr <- if (db_has_fields(dest, tbl, "NAME")) "T.NAME" else "NULL"
        res <- data.table::setDT(DBI::dbGetQuery(
            dest,
            sprintf(
                "
            SELECT
                '%s' AS OBJECT_TYPE,
                T.ID AS OBJECT_ID,
                %s AS OBJECT_NAME,
                T.SCHEDULE AS SCHEDULE_ID
            FROM %s T
            WHERE T.SCHEDULE IS NOT NULL AND T.SCHEDULE != 0
            ORDER BY T.ID
        ",
                tbl,
                name_expr,
                tbl
            )
        ))
        if (nrow(res) == 0L) {
            return(NULL)
        }
        sched_name <- if (has_sched_tbl) {
            sched_index <- schedule_store__index(dest)
            sched_index$NAME[db__match_key(
                res$SCHEDULE_ID,
                sched_index$SCHEDULE_ID
            )]
        } else {
            rep(NA_character_, nrow(res))
        }
        data.table::set(res, NULL, "SCHEDULE_NAME", as.character(sched_name))
        data.table::set(res, NULL, "OBJECT_ID", as.integer(res$OBJECT_ID))
        data.table::set(res, NULL, "OBJECT_NAME", as.character(res$OBJECT_NAME))
        data.table::set(res, NULL, "SCHEDULE_ID", as.integer(res$SCHEDULE_ID))
        data.table::set(
            res,
            NULL,
            "SCHEDULE_NAME",
            as.character(res$SCHEDULE_NAME)
        )
        res
    })
    rows <- Filter(Negate(is.null), rows)
    if (length(rows) == 0L) {
        return(empty)
    }
    data.table::rbindlist(rows, use.names = TRUE)
}

# Ground contact is a surface boundary, not a construction-library name.
# Calload's automatic 1200 mm soil layer is verified only for KIND=4 ground
# floors (SYS_GROUNDFLOOR). For KIND=1 exterior walls touching GROUND
# (SURFACE.TYPE=2), native soil-layer thickness, layer orientation, and
# shared-construction splitting remain unverified; reject explicitly with a
# structured diagnostic instead of inventing unverified wall soil physics.
const__assert_ground_scope <- function(dest) {
    if (
        !db_has_fields(
            dest,
            "MAIN_ENCLOSURE",
            c("ID", "KIND", "SIDE1", "SIDE2")
        ) ||
            !db_has_fields(dest, "SURFACE", c("SURFACE_ID", "TYPE"))
    ) {
        return(invisible(NULL))
    }
    has_const <- db_has_fields(dest, "MAIN_ENCLOSURE", "CONSTRUCTION")
    const_expr <- if (has_const) "E.CONSTRUCTION" else "NULL"
    unsupported <- data.table::setDT(DBI::dbGetQuery(
        dest,
        sprintf(
            "
        SELECT DISTINCT
            E.ID,
            E.KIND,
            %s AS CONSTRUCTION,
            S.SURFACE_ID AS GROUND_SURFACE_ID,
            CASE WHEN S.SURFACE_ID = E.SIDE1 THEN 1 ELSE 2 END AS GROUND_SIDE
        FROM MAIN_ENCLOSURE E
        JOIN SURFACE S ON S.SURFACE_ID = E.SIDE1 OR S.SURFACE_ID = E.SIDE2
        WHERE S.TYPE = %d AND E.KIND != %d
        ORDER BY E.ID, S.SURFACE_ID
    ",
            const_expr,
            DEST_SURFACE_TYPE$ground,
            DEST_ENCLOSURE_KIND$floor
        )
    ))
    if (nrow(unsupported)) {
        summary_rows <- unique(unsupported[, c("ID", "KIND"), with = FALSE])
        abort(
            sprintf(
                paste(
                    "Automatic soil is currently verified only for KIND=4 ground floors.",
                    "Ground-contact enclosure(s) require verified boundary-specific soil stacks: %s."
                ),
                paste(
                    sprintf("%s (KIND=%s)", summary_rows$ID, summary_rows$KIND),
                    collapse = "; "
                )
            ),
            class = "destep_unsupported_ground_enclosure",
            enclosures = unsupported
        )
    }
    invisible(NULL)
}

# Identify DeST's explicit thermally massless material encodings. Verified DeST
# inputs use either equal density and specific-heat dummies of 0.1 or 10, or a
# physical density paired with a specific heat of zero or 1e-5, for R-only
# layers. A density of 10 with a physical specific heat remains a normal
# Material.
const__is_no_mass_material <- function(material) {
    tolerance <- 1e-6
    finite <- is.finite(material$MATERIAL_DENSITY) &
        is.finite(material$MATERIAL_SPECIFIC_HEAT)
    sentinel <- vapply(
        c(0.1, 10.0),
        function(value) {
            abs(material$MATERIAL_DENSITY - value) <= tolerance &
                abs(material$MATERIAL_SPECIFIC_HEAT - value) <= tolerance
        },
        logical(length(material$MATERIAL_DENSITY))
    )
    near_zero_specific_heat <-
        abs(material$MATERIAL_SPECIFIC_HEAT) <= tolerance |
        abs(material$MATERIAL_SPECIFIC_HEAT - 1e-5) <= tolerance

    finite &
        material$MATERIAL_DENSITY > 0.0 &
        (rowSums(sentinel) > 0L | near_zero_specific_heat)
}

# Identify ordinary DeST glazing records that provide every physical input
# required by WindowMaterial:Glazing:RefractionExtinctionMethod.
const__is_refraction_glazing <- function(glazing) {
    required <- c(
        "MATERIAL_GROUP",
        "LENGTH",
        "MATERIAL_CONDUCTIVITY",
        "MATERIAL_EXTINCTION_COEFFICIENT",
        "MATERIAL_REFRACTIVE_INDEX",
        "MATERIAL_EMISSIVITY"
    )
    if (!all(required %in% names(glazing))) {
        return(rep(FALSE, nrow(glazing)))
    }

    ordinary <- grepl(
        "\u666e\u901a\u73bb\u7483|ordinary glass|normal glass|clear glass",
        glazing$MATERIAL_GROUP,
        ignore.case = TRUE
    )
    ordinary[collapse::whichNA(ordinary)] <- FALSE
    ordinary &
        is.finite(glazing$LENGTH) &
        glazing$LENGTH > 0.0 &
        is.finite(glazing$MATERIAL_CONDUCTIVITY) &
        glazing$MATERIAL_CONDUCTIVITY > 0.0 &
        is.finite(glazing$MATERIAL_EXTINCTION_COEFFICIENT) &
        glazing$MATERIAL_EXTINCTION_COEFFICIENT >= 0.0 &
        is.finite(glazing$MATERIAL_REFRACTIVE_INDEX) &
        glazing$MATERIAL_REFRACTIVE_INDEX > 1.0 &
        is.finite(glazing$MATERIAL_EMISSIVITY) &
        glazing$MATERIAL_EMISSIVITY > 0.0 &
        glazing$MATERIAL_EMISSIVITY < 1.0
}

# Assemble opaque, door-glazing, gas, and construction classes after source
# layers and surface-property clones have been resolved.
const__assemble_objects <- function(
    ep,
    dt_mat,
    dt_glaze,
    dt_air,
    dt_const,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    no_mass_row <- const__is_no_mass_material(dt_mat)
    no_mass <- dt_mat[no_mass_row]
    dt_mat <- dt_mat[!no_mass_row]

    refraction_row <- const__is_refraction_glazing(dt_glaze)
    refraction_glazing <- dt_glaze[refraction_row]
    unsupported_glazing <- dt_glaze[!refraction_row]

    if (nrow(unsupported_glazing) > 0L) {
        stop(
            sprintf(
                paste(
                    "Cannot convert DeST glazing without supported",
                    "ordinary-glass optical inputs: %s. Check group, thickness,",
                    "conductivity, extinction coefficient, refractive index and emissivity."
                ),
                paste(
                    sprintf(
                        "%s (material ID %s)",
                        unsupported_glazing$MATERIAL_NAME,
                        unsupported_glazing$MATERIAL_ID
                    ),
                    collapse = ", "
                )
            ),
            call. = FALSE
        )
    }

    material_records <- if (nrow(dt_mat) > 0L) {
        conv__spec_records(
            ep,
            "Material",
            list(
                name = dt_mat$MATERIAL_NAME,
                # NOTE: here we use "MediumSmooth" for roughness
                roughness = "MediumSmooth",
                # DeST construction lengths are stored in millimetres, while
                # EnergyPlus Material thickness is expressed in metres.
                thickness = dt_mat$LENGTH / 1000,
                conductivity = dt_mat$MATERIAL_CONDUCTIVITY,
                density = dt_mat$MATERIAL_DENSITY,
                specific_heat = dt_mat$MATERIAL_SPECIFIC_HEAT,
                thermal_absorptance = dt_mat$THERMAL_ABSORPTANCE,
                solar_absorptance = dt_mat$SOLAR_ABSORPTANCE,
                # DeST has no separately evidenced visible absorptance field.
                visible_absorptance = dt_mat$VISIBLE_ABSORPTANCE
            )
        )
    }

    refraction_records <- if (nrow(refraction_glazing) > 0L) {
        conv__spec_records(
            ep,
            "WindowMaterial:Glazing:RefractionExtinctionMethod",
            list(
                name = refraction_glazing$MATERIAL_NAME,
                thickness = refraction_glazing$LENGTH / 1000,
                solar_index_of_refraction = refraction_glazing$MATERIAL_REFRACTIVE_INDEX,
                # DeST stores EX_COEF per millimetre alongside layer lengths
                # in millimetres; EnergyPlus requires the coefficient per metre.
                solar_extinction_coefficient = refraction_glazing$MATERIAL_EXTINCTION_COEFFICIENT *
                    1000,
                visible_index_of_refraction = refraction_glazing$MATERIAL_REFRACTIVE_INDEX,
                visible_extinction_coefficient = refraction_glazing$MATERIAL_EXTINCTION_COEFFICIENT *
                    1000,
                infrared_transmittance_at_normal_incidence = 0.0,
                infrared_hemispherical_emissivity = refraction_glazing$MATERIAL_EMISSIVITY,
                conductivity = refraction_glazing$MATERIAL_CONDUCTIVITY
            )
        )
    }

    air_records <- if (nrow(dt_air) > 0L) {
        conv__spec_records(
            ep,
            "WindowMaterial:Gas",
            list(
                name = dt_air$MATERIAL_NAME,
                gas_type = "Air",
                thickness = round(dt_air$LENGTH / 1000, 4L)
            )
        )
    }

    # Build variable-length Construction layer stacks directly as long-table
    # records so compilation is deferred to the caller's single batched load.
    construction_records <- if (nrow(dt_const) > 0L) {
        const_values <- dt_const$value
        const_lengths <- lengths(const_values)
        data.table::data.table(
            id = rep.int(seq_along(const_values), const_lengths),
            class = "Construction",
            index = sequence(const_lengths),
            value = unlist(const_values, use.names = FALSE)
        )
    }

    # Material:NoMass objects remain after Construction so mixed
    # Material/NoMass constructions retain deterministic object identifiers.
    no_mass_records <- if (nrow(no_mass) > 0L) {
        conv__spec_records(
            ep,
            "Material:NoMass",
            list(
                name = no_mass$MATERIAL_NAME,
                roughness = "MediumSmooth",
                # DeST stores the R-only layer as ordinary thickness and
                # conductivity fields, so preserve R = d / k explicitly.
                thermal_resistance = no_mass$LENGTH /
                    1000 /
                    no_mass$MATERIAL_CONDUCTIVITY,
                thermal_absorptance = no_mass$THERMAL_ABSORPTANCE,
                solar_absorptance = no_mass$SOLAR_ABSORPTANCE,
                visible_absorptance = no_mass$VISIBLE_ABSORPTANCE
            )
        )
    }

    record_list <- list(
        material = material_records,
        refraction_glazing = refraction_records,
        air = air_records,
        construction = construction_records,
        no_mass = no_mass_records
    )
    if (!compile) {
        return(record_list)
    }
    conv__compile_records(ep, record_list)
}
