# Resolve the aggregate thermal and optical properties of every DeST window.
# The returned table is shared by construction and fenestration conversion so
# both paths apply exactly the same validity checks.
const__window_type_performance <- function(dest) {
    data.table::copy(conv__cache_get(
        dest,
        "const_window_type_performance",
        function() {
            window <- DBI::dbGetQuery(
                dest,
                "SELECT ID AS WINDOW_ID, TYPE AS TYPE_ID,
                        WINDOW_CONSTRUCTION AS DETAILED_CONSTRUCTION_ID
                 FROM WINDOW"
            )
            data.table::setDT(window)
            if (nrow(window) == 0L) {
                # Preserve a stable schema so models without windows can pass through
                # the same downstream construction code without special-case branches.
                empty_cols <- list(
                    TYPE_NAME = character(),
                    K = double(),
                    SC = double(),
                    LIGHT_TRANS_RATIO = double(),
                    SOURCE_LIGHT_TRANS_RATIO = double(),
                    TYPE_RECORD_FOUND = logical(),
                    SHGC = double(),
                    TYPE_DATA_VALID = logical(),
                    SIMPLE_GLAZING_NAME = character(),
                    TYPE_CONSTRUCTION_NAME = character(),
                    FALLBACK_REASON = character()
                )
                for (col in names(empty_cols)) {
                    data.table::set(window, NULL, col, empty_cols[[col]])
                }
                return(window__effective_performance(dest, window))
            }

            tables <- db_list_tables(dest)
            # A zero construction reference means DeST expects the matching default.
            # Resolve it here because invalid type records must fall back to the same
            # detailed construction that the original window would have used.
            if (
                "DEFAULT_SETTING" %in%
                    tables &&
                    db_has_fields(
                        dest,
                        "DEFAULT_SETTING",
                        c("TABLE_NAME", "FIELD_NAME", "TYPE", "LONG")
                    )
            ) {
                default <- DBI::dbGetQuery(
                    dest,
                    "SELECT DISTINCT LONG
                     FROM DEFAULT_SETTING
                     WHERE TABLE_NAME = 'WINDOW'
                       AND FIELD_NAME = 'WINDOW_CONSTRUCTION'
                       AND TYPE = 2
                       AND LONG IS NOT NULL"
                )$LONG
                if (length(default) > 1L) {
                    stop(
                        "Multiple default DeST window constructions were found."
                    )
                }
                if (length(default) == 1L) {
                    zero_rows <- collapse::whichv(
                        window$DETAILED_CONSTRUCTION_ID,
                        0L
                    )
                    if (length(zero_rows) > 0L) {
                        data.table::set(
                            window,
                            zero_rows,
                            "DETAILED_CONSTRUCTION_ID",
                            default[[1L]]
                        )
                    }
                }
            }

            # The verified positive TYPE N2 consumers use SC rather than the stored
            # visible fields. Their absence must not make an otherwise complete type
            # disappear; unsupported branches retain their explicit VT approximation.
            required <- c("ID", "NAME", "K", "SC")
            has_type_data <- "WINDOW_TYPE_DATA" %in%
                tables &&
                db_has_fields(dest, "WINDOW_TYPE_DATA", required)
            if (has_type_data) {
                visible <- if (
                    db_has_fields(dest, "WINDOW_TYPE_DATA", "LIGHT_TRANS_RATIO")
                ) {
                    "LIGHT_TRANS_RATIO"
                } else {
                    "NULL AS LIGHT_TRANS_RATIO"
                }
                type <- DBI::dbGetQuery(
                    dest,
                    paste0(
                        "SELECT ID AS TYPE_ID, NAME AS TYPE_NAME, K, SC, ",
                        visible,
                        " FROM WINDOW_TYPE_DATA"
                    )
                )
                data.table::setDT(type)
                if (collapse::any_duplicated(type$TYPE_ID)) {
                    dup_ids <- collapse::funique(
                        type$TYPE_ID[collapse::fduplicated(
                            type$TYPE_ID,
                            all = TRUE
                        )]
                    )
                    stop(
                        sprintf(
                            "Duplicate WINDOW_TYPE_DATA.ID reference(s): %s.",
                            paste(dup_ids, collapse = ", ")
                        ),
                        call. = FALSE
                    )
                }
                type_match <- collapse::fmatch(window$TYPE_ID, type$TYPE_ID)
                data.table::set(
                    window,
                    NULL,
                    "TYPE_NAME",
                    type$TYPE_NAME[type_match]
                )
                data.table::set(window, NULL, "K", type$K[type_match])
                data.table::set(window, NULL, "SC", type$SC[type_match])
                data.table::set(
                    window,
                    NULL,
                    "LIGHT_TRANS_RATIO",
                    type$LIGHT_TRANS_RATIO[type_match]
                )
                data.table::set(
                    window,
                    NULL,
                    "TYPE_RECORD_FOUND",
                    !is.na(type_match)
                )
            } else {
                data.table::set(window, NULL, "TYPE_NAME", NA_character_)
                data.table::set(window, NULL, "K", NA_real_)
                data.table::set(window, NULL, "SC", NA_real_)
                data.table::set(window, NULL, "LIGHT_TRANS_RATIO", NA_real_)
                data.table::set(window, NULL, "TYPE_RECORD_FOUND", FALSE)
            }

            # SQLite/Access drivers can expose numeric columns using different R
            # storage modes, so normalize them before applying physical bounds.
            for (column in c("K", "SC", "LIGHT_TRANS_RATIO")) {
                data.table::set(
                    window,
                    NULL,
                    column,
                    as.double(window[[column]])
                )
            }
            # Keep the original placeholder, including invalid or absent values, before
            # sanitizing the legacy fallback VT. Effective SC-derived VT is separate.
            data.table::set(
                window,
                NULL,
                "SOURCE_LIGHT_TRANS_RATIO",
                window$LIGHT_TRANS_RATIO
            )
            shgc <- 0.87 * window$SC
            data.table::set(window, NULL, "SHGC", shgc)
            data.table::set(
                window,
                NULL,
                "TYPE_DATA_VALID",
                is.finite(window$K) &
                    window$K > 0.0 &
                    is.finite(shgc) &
                    shgc > 0.0 &
                    shgc <= 1.0
            )
            bad_vt <- which(
                !is.finite(window$LIGHT_TRANS_RATIO) |
                    window$LIGHT_TRANS_RATIO <= 0.0 |
                    window$LIGHT_TRANS_RATIO > 1.0
            )
            if (length(bad_vt) > 0L) {
                data.table::set(window, bad_vt, "LIGHT_TRANS_RATIO", NA_real_)
            }

            # EnergyPlus object names are derived from the stable, normalized DeST
            # type name. The suffixes also keep them distinct from SYS_WINDOW objects.
            missing_name <- which(
                is.na(window$TYPE_NAME) | !nzchar(window$TYPE_NAME)
            )
            if (length(missing_name) > 0L) {
                data.table::set(
                    window,
                    missing_name,
                    "TYPE_NAME",
                    sprintf("Window Type Data %s", window$TYPE_ID[missing_name])
                )
            }
            data.table::set(
                window,
                NULL,
                "SIMPLE_GLAZING_NAME",
                sprintf("%s Simple Glazing", window$TYPE_NAME)
            )
            data.table::set(
                window,
                NULL,
                "TYPE_CONSTRUCTION_NAME",
                sprintf("%s Simple Glazing Construction", window$TYPE_NAME)
            )
            if (!has_type_data) {
                data.table::set(
                    window,
                    NULL,
                    "FALLBACK_REASON",
                    "missing WINDOW_TYPE_DATA table or required fields"
                )
            } else {
                data.table::set(
                    window,
                    NULL,
                    "FALLBACK_REASON",
                    data.table::fcase(
                        !window$TYPE_RECORD_FOUND                   ,
                        "missing WINDOW_TYPE_DATA record"           ,
                        !is.finite(window$K) | window$K <= 0.0      ,
                        "invalid K value"                           ,
                        !is.finite(shgc) | shgc <= 0.0 | shgc > 1.0 ,
                        "invalid SC value"                          ,
                        default = NA_character_
                    )
                )
            }
            # A missing or invalid active type cannot be repaired with an unverified
            # SYS_WINDOW stack. Report the source window and type before object creation.
            invalid <- collapse::ss(
                window,
                collapse::whichv(window$TYPE_DATA_VALID, FALSE)
            )
            if (nrow(invalid)) {
                stop(
                    sprintf(
                        "Cannot convert DeST window type input: %s.",
                        paste(
                            sprintf(
                                "WINDOW.ID=%s TYPE=%s (%s)",
                                invalid$WINDOW_ID,
                                invalid$TYPE_ID,
                                invalid$FALLBACK_REASON
                            ),
                            collapse = "; "
                        )
                    ),
                    call. = FALSE
                )
            }
            window__effective_performance(dest, window)
        }
    ))
}

# Preserve the physical window-face inputs that SimpleGlazing cannot express,
# alongside the aggregate K/SC values used to create each target material.
const__window_diagnostics <- function(dest, window_type) {
    if (nrow(window_type) == 0L) {
        return(data.table::data.table())
    }
    face <- data.table::setDT(DBI::dbGetQuery(
        dest,
        "SELECT W.ID AS WINDOW_ID,
                S1.BLACKNESS AS SIDE1_BLACKNESS,
                S2.BLACKNESS AS SIDE2_BLACKNESS
         FROM WINDOW W
         LEFT JOIN SURFACE S1 ON W.SIDE1 = S1.SURFACE_ID
         LEFT JOIN SURFACE S2 ON W.SIDE2 = S2.SURFACE_ID"
    ))
    index <- collapse::fmatch(window_type$WINDOW_ID, face$WINDOW_ID)
    if (anyNA(index) || collapse::any_duplicated(face$WINDOW_ID)) {
        stop(
            "Could not resolve one source face pair per WINDOW.ID.",
            call. = FALSE
        )
    }
    output <- data.table::data.table(
        WINDOW_ID = window_type$WINDOW_ID,
        TYPE_ID = window_type$TYPE_ID,
        TYPE_NAME = window_type$TYPE_NAME,
        SIMPLE_GLAZING_NAME = window_type$SIMPLE_GLAZING_NAME,
        K = window_type$K,
        SC = window_type$SC,
        NOMINAL_SHGC = window_type$SHGC,
        SIDE1_BLACKNESS = as.double(face$SIDE1_BLACKNESS[index]),
        SIDE2_BLACKNESS = as.double(face$SIDE2_BLACKNESS[index]),
        REPRESENTATION = window_type$REPRESENTATION,
        UNREPRESENTED = data.table::fifelse(
            window_type$DETAILED_EQUIVALENT,
            "physical panes; angular interpolation; grey spectra; diffuse integration; absorption location; glass heat capacity; asymmetric back optics; native daylighting room reflection",
            "physical panes; angular/diffuse optics; absorption location; glass heat capacity; two face BLACKNESS values"
        )
    )
    for (name in c(
        "ROW_K",
        "SOURCE_ROW_K_PRESENT",
        "LAYER_NUM",
        "DETAILED_EQUIVALENT",
        "GLASS_RESISTANCE",
        "NORMAL_SOLAR_TAU",
        "NORMAL_SOLAR_RHO",
        "SOURCE_LIGHT_TRANS_RATIO",
        "SOURCE_LIGHT_REFLECT_RATIO",
        "SOURCE_VISIBLE_USAGE",
        "NORMAL_VISIBLE_TAU",
        "NORMAL_VISIBLE_RHO",
        "NATIVE_DIFFUSE_TAU",
        "NATIVE_DIFFUSE_ALPHA",
        "TYPE_CONSTRUCTION_NAME"
    )) {
        data.table::set(output, NULL, name, window_type[[name]])
    }
    output
}

# Read opaque and transparent layers for every distinct DeST door
# construction referenced directly or through the default setting.
const__door_layers <- function(dest) {
    DBI::dbGetQuery(
        dest,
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
               D.TABLE_NAME = 'DOOR' AND D.FIELD_NAME = 'DOOR_CONSTRUCTION' AND D.TYPE = 2
            WHERE D.LONG IS NOT NULL
        )
        SELECT * FROM (
            SELECT
                S.DOOR_ID             AS ID,
                S.CNAME               AS NAME,
                -- use KIND = -2 to indicate that the construction is a door
                -2                    AS KIND,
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
                NULL                  AS MATERIAL_EMISSIVITY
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
                -2                    AS KIND,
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
                M.EMISSIVITY          AS MATERIAL_EMISSIVITY
            FROM DOOR D
            LEFT JOIN SYS_DOOR S
            ON D.DOOR_CONSTRUCTION = S.DOOR_ID AND S.APP_ID != 0 AND S.APP_FLAG = 1
            LEFT JOIN SYS_APP_MATERIAL M
            -- APP_ID identifies the transparent material; MATERIAL_ID is the
            -- separate opaque door-body material.
            ON S.APP_ID = M.APP_MATERIAL_ID
        ) WHERE ID IS NOT NULL -- in case there are no glaze layers
        "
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
        "
        WITH SYS_CONST AS (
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
        ),
        SYS_CONST_MATERIAL AS (
            SELECT STRUCT_ID, 1 AS KIND, MATERIAL_ID, LAYER_NO, LENGTH
            FROM SYS_OUTWALL_MATERIAL
            UNION
            SELECT STRUCT_ID, 2 AS KIND, MATERIAL_ID, LAYER_NO, LENGTH
            FROM SYS_INWALL_MATERIAL
            UNION
            SELECT STRUCT_ID, 3 AS KIND, MATERIAL_ID, LAYER_NO, LENGTH
            FROM SYS_ROOF_MATERIAL
            UNION
            SELECT STRUCT_ID, 4 AS KIND, MATERIAL_ID, LAYER_NO, LENGTH
            FROM SYS_GROUNDFLOOR_MATERIAL
            UNION
            SELECT STRUCT_ID, 5 AS KIND, MATERIAL_ID, LAYER_NO, LENGTH
            FROM SYS_MIDDLEFLOOR_MATERIAL
            UNION
            SELECT STRUCT_ID, 6 AS KIND, MATERIAL_ID, LAYER_NO, LENGTH
            FROM SYS_AIRFLOOR_MATERIAL
        ),
        CONST AS (
            SELECT DISTINCT CONSTRUCTION, KIND FROM MAIN_ENCLOSURE WHERE CONSTRUCTION != 0
            UNION
            SELECT DISTINCT D.LONG AS CONSTRUCTION, E.KIND
            FROM MAIN_ENCLOSURE E
            LEFT JOIN DEFAULT_SETTING D
            -- handle default construction
            ON E.CONSTRUCTION = 0 AND E.KIND = D.KIND AND
            D.TABLE_NAME = 'MAIN_ENCLOSURE' AND D.FIELD_NAME = 'CONSTRUCTION' AND D.TYPE = 2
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
        "
    )
}

# Append the soil layer that DeST adds automatically when serializing a
# ground-floor construction for Calload. Source ACCDB construction tables omit
# this layer, so it must be restored before normal/reverse stacks are derived.
const__append_dest_ground_soil <- function(layer) {
    layer <- if (data.table::is.data.table(layer)) {
        data.table::copy(layer)
    } else {
        data.table::as.data.table(layer)
    }
    ground <- collapse::ss(layer, collapse::whichv(layer$KIND, 4L))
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
        warning(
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
            call. = FALSE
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

# Normalize the referenced DeST layers before EnergyPlus object tables are
# derived from them. Active windows use validated aggregate type inputs.
const__prepare_layers <- function(dest) {
    const__assert_ground_scope(dest)
    const <- const__opaque_layers(dest)
    const <- const__append_dest_ground_soil(const)

    # Detailed SYS_WINDOW records are not proven to replace an invalid active
    # WINDOW_TYPE_DATA row. Never load them as an implicit fallback.
    window_type <- const__window_type_performance(dest)

    # DOOR -> SYS_DOOR -> SYS_MATERIAL
    # TODO: GlazedDoor or Door?
    # NOTE: Doors only have a single layer in DeST. There are 'APP_ID' and
    # 'APP_FLAG' values to indicate if there are glazings in the door. Here we
    # form the data in the same format as normal construction: mark the normal
    # layer as 0 and the glaze layer as 1.
    door <- const__door_layers(dest)

    assert_unique_name(const$NAME[const$LAYER_NO == 0L], "construction")
    assert_unique_name(door$NAME[door$LAYER_NO == 0L], "door")

    data.table::setDT(const)
    data.table::setDT(door)
    # Layer order is semantic, so make it deterministic before building both
    # the source-direction and reversed EnergyPlus construction stacks.
    data.table::setorderv(const, c("ID", "KIND", "LAYER_NO"))
    data.table::setorderv(door, c("ID", "LAYER_NO"))

    # NOTE: Here we append thickness to material names. This is because the
    # same material can be used with different thicknesses. But in EnergyPlus,
    # each material binds to a specific thickness. During conversion, we have to
    # create a new material with each thickness. Appending the thickness to the
    # material name should make them unique, since duplicated names have been
    # handled by 'conv__update_names()'
    if (nrow(const) > 0L) {
        data.table::set(
            const,
            NULL,
            "MATERIAL_NAME",
            with(const, paste0(MATERIAL_NAME, " ", round(LENGTH), "mm"))
        )
    }
    # Door body and glazing materials can also vary by thickness, so apply the
    # same stable suffix used for opaque materials.
    if (nrow(door) > 0L) {
        data.table::set(
            door,
            NULL,
            "MATERIAL_NAME",
            with(door, paste0(MATERIAL_NAME, " ", round(LENGTH), "mm"))
        )
    }

    list(
        const = const,
        window_type = window_type,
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
        list(name = NAME[[1L]], value = list(c(NAME[[1L]], MATERIAL_NAME)))
    ]
    # Retain an explicit reciprocal stack for ground and interzone SIDE1
    # faces. Exterior walls and roofs use the normal outside-to-inside stack.
    reverse <- layer[,
        by = by,
        list(
            name = sprintf("%s [Reverse]", NAME[[1L]]),
            value = list(c(
                sprintf("%s [Reverse]", NAME[[1L]]),
                rev(MATERIAL_NAME)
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

# Build one construction per effective window property variant; ordered side
# emissivities and row K must not be discarded by deduplicating solely by TYPE.
const__window_type_objects <- function(window_type) {
    window_type <- data.table::copy(window_type)
    if (!"DETAILED_EQUIVALENT" %in% names(window_type)) {
        data.table::set(
            window_type,
            NULL,
            "DETAILED_EQUIVALENT",
            rep(FALSE, nrow(window_type))
        )
    }
    glazing <- unique(
        collapse::ss(
            window_type,
            collapse::whichv(window_type$TYPE_DATA_VALID, TRUE)
        ),
        by = "TYPE_CONSTRUCTION_NAME"
    )
    if (nrow(glazing) == 0L) {
        return(list(
            construction = data.table::data.table(),
            glazing = glazing
        ))
    }

    # Validate one thermal mapping per distinct source type before generating
    # objects, retaining the window IDs in errors from target U-factor bounds.
    target_u <- vapply(
        seq_len(nrow(glazing)),
        function(index) {
            if (glazing$DETAILED_EQUIVALENT[[index]]) {
                return(NA_real_)
            }
            tryCatch(
                const__simple_glazing_u_factor(
                    glazing$K[[index]],
                    if ("GLASS_RESISTANCE" %in% names(glazing)) {
                        glazing$GLASS_RESISTANCE[[index]]
                    }
                ),
                error = function(condition) {
                    type_id <- glazing$TYPE_ID[[index]]
                    stop(
                        sprintf(
                            "WINDOW_TYPE_DATA.ID=%s (WINDOW.ID=%s): %s",
                            type_id,
                            paste(
                                window_type$WINDOW_ID[collapse::whichv(
                                    window_type$TYPE_ID,
                                    type_id
                                )],
                                collapse = ","
                            ),
                            conditionMessage(condition)
                        ),
                        call. = FALSE
                    )
                }
            )
        },
        numeric(1L)
    )
    data.table::set(glazing, NULL, "TARGET_U_FACTOR", target_u)

    assert_unique_name(
        glazing$TYPE_CONSTRUCTION_NAME,
        "window type construction"
    )
    assert_unique_name(
        glazing$SIMPLE_GLAZING_NAME,
        "simple glazing material"
    )
    normal <- data.table::data.table(
        ID = glazing$TYPE_ID,
        KIND = -3L,
        name = glazing$TYPE_CONSTRUCTION_NAME,
        value = Map(
            c,
            glazing$TYPE_CONSTRUCTION_NAME,
            glazing$SIMPLE_GLAZING_NAME
        )
    )
    # Reciprocal detailed windows need a material with swapped emissivities;
    # the aggregate simple model remains direction-independent.
    reverse_material <- data.table::fifelse(
        glazing$DETAILED_EQUIVALENT,
        paste0(glazing$SIMPLE_GLAZING_NAME, " [Reverse]"),
        glazing$SIMPLE_GLAZING_NAME
    )
    reverse_name <- sprintf("%s [Reverse]", glazing$TYPE_CONSTRUCTION_NAME)
    reverse <- data.table::data.table(
        ID = glazing$TYPE_ID,
        KIND = -3L,
        name = reverse_name,
        value = Map(c, reverse_name, reverse_material)
    )

    list(
        construction = data.table::rbindlist(list(normal, reverse)),
        glazing = glazing
    )
}

# Build door constructions and separate their opaque body from the optional
# glazing layer used by WindowMaterial:Glazing.
const__door_objects <- function(door) {
    if (nrow(door) == 0L) {
        empty <- data.table::data.table()
        return(list(construction = empty, material = empty, glazing = empty))
    }

    # Door polygons can face either DeST enclosure side, so retain the same
    # explicit normal and reversed construction stacks used by other layers.
    construction <- const__layered_constructions(
        door,
        "ID",
        kind = -2L
    )

    list(
        construction = construction,
        material = const__material_table(door, door$LAYER_NO == 0L),
        glazing = const__material_table(door, door$LAYER_NO == 1L)
    )
}

# Derive deduplicated EnergyPlus construction and material tables from the
# normalized DeST source layers.
const__object_tables <- function(source) {
    opaque_const <- const__layered_constructions(
        source$const,
        c("ID", "KIND")
    )
    window_type <- const__window_type_objects(source$window_type)
    door <- const__door_objects(source$door)

    dt_const <- unique(
        data.table::rbindlist(
            list(
                opaque_const,
                window_type$construction,
                door$construction
            ),
            use.names = TRUE,
            fill = TRUE
        ),
        by = c("ID", "KIND", "name")
    )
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
        data.table::set(dt_mat, NULL, "THERMAL_ABSORPTANCE", 0.9)
        data.table::set(dt_mat, NULL, "SOLAR_ABSORPTANCE", 0.7)
        data.table::set(dt_mat, NULL, "VISIBLE_ABSORPTANCE", 0.7)
    }

    list(
        construction = dt_const,
        material = dt_mat,
        glazing = door$glazing,
        air = data.table::data.table(),
        simple_glazing = window_type$glazing[
            !window_type$glazing$DETAILED_EQUIVALENT
        ],
        effective_glazing = window_type$glazing[
            window_type$glazing$DETAILED_EQUIVALENT
        ]
    )
}

# Clone only the exposed layers needed by distinct DeST surface properties.
# Original materials and constructions remain available to windows, doors, or
# other surfaces that do not request the same absorptance tuple.
const__apply_surface_properties <- function(object, surface) {
    if (
        is.null(surface) ||
            nrow(surface) == 0L ||
            !"BASE_CONSTRUCTION" %in% names(surface)
    ) {
        return(object)
    }

    variant_cols <- c(
        "BASE_CONSTRUCTION",
        "CONSTRUCTION",
        "INSIDE_SOLAR_ABSORPTANCE",
        "INSIDE_THERMAL_ABSORPTANCE",
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE"
    )
    changed_rows <- which(surface$CONSTRUCTION != surface$BASE_CONSTRUCTION)
    if (length(changed_rows) == 0L) {
        return(object)
    }
    variant <- unique(
        collapse::ss(surface, changed_rows, variant_cols)
    )
    n_var <- nrow(variant)
    if (n_var == 0L) {
        return(object)
    }

    material <- data.table::copy(object$material)
    construction <- data.table::copy(object$construction)
    n_orig_mat <- nrow(material)
    n_orig_const <- nrow(construction)

    # Pre-index base construction and material names in O(N) hash environments
    # (-1L marks duplicates) so cloning V variants runs in O(V) with one final
    # rbindlist() per table instead of quadratic repeated scans and copies.
    const_map <- new.env(hash = TRUE, parent = emptyenv())
    const_names <- construction$name
    for (k in seq_len(n_orig_const)) {
        nm <- const_names[[k]]
        if (!is.na(nm) && nzchar(nm)) {
            const_map[[nm]] <- if (
                exists(nm, envir = const_map, inherits = FALSE)
            ) {
                -1L
            } else {
                k
            }
        }
    }
    mat_map <- new.env(hash = TRUE, parent = emptyenv())
    mat_names <- material$MATERIAL_NAME
    for (k in seq_len(n_orig_mat)) {
        nm <- mat_names[[k]]
        if (!is.na(nm) && nzchar(nm)) {
            mat_map[[nm]] <- if (
                exists(nm, envir = mat_map, inherits = FALSE)
            ) {
                -1L
            } else {
                k
            }
        }
    }

    # Preallocate append buffers: each variant adds 1 construction and <= 2 materials.
    max_new_mat <- 2L * n_var
    mat_src_idx <- integer(max_new_mat)
    mat_new_name <- character(max_new_mat)
    mat_new_len <- numeric(max_new_mat)
    mat_new_solar <- numeric(max_new_mat)
    mat_new_thermal <- numeric(max_new_mat)
    n_new_mat <- 0L

    const_src_idx <- integer(n_var)
    const_new_name <- character(n_var)
    const_new_value <- vector("list", n_var)

    v_base <- variant$BASE_CONSTRUCTION
    v_const <- variant$CONSTRUCTION
    v_in_s <- variant$INSIDE_SOLAR_ABSORPTANCE
    v_in_t <- variant$INSIDE_THERMAL_ABSORPTANCE
    v_out_s <- variant$OUTSIDE_SOLAR_ABSORPTANCE
    v_out_t <- variant$OUTSIDE_THERMAL_ABSORPTANCE
    orig_const_values <- construction$value
    orig_mat_lengths <- material$LENGTH

    lookup_map <- function(env, nm) {
        if (is.na(nm) || !nzchar(nm)) {
            return(NULL)
        }
        if (exists(nm, envir = env, inherits = FALSE)) {
            get(nm, envir = env, inherits = FALSE)
        } else {
            NULL
        }
    }

    for (index in seq_len(n_var)) {
        base_const <- v_base[[index]]
        source_index <- lookup_map(const_map, base_const)
        if (is.null(source_index) || source_index < 0L) {
            stop(
                sprintf(
                    "Could not resolve one base construction named '%s'.",
                    base_const
                ),
                call. = FALSE
            )
        }

        source_val <- if (source_index <= n_orig_const) {
            orig_const_values[[source_index]]
        } else {
            const_new_value[[source_index - n_orig_const]]
        }
        layer <- source_val[-1L]
        source_layer <- layer
        in_solar <- v_in_s[[index]]
        in_thermal <- v_in_t[[index]]
        out_solar <- v_out_s[[index]]
        out_thermal <- v_out_t[[index]]
        has_outside <- is.finite(out_solar) && is.finite(out_thermal)
        split_single_layer <- length(layer) == 1L &&
            has_outside &&
            (out_solar != in_solar || out_thermal != in_thermal)
        if (split_single_layer) {
            # Two half-thickness clones preserve total resistance and heat
            # capacity while exposing independent material properties.
            base_name <- source_layer[[1L]]
            material_index <- lookup_map(mat_map, base_name)
            if (is.null(material_index) || material_index < 0L) {
                stop(
                    sprintf(
                        "Could not resolve one base material named '%s'.",
                        base_name
                    ),
                    call. = FALSE
                )
            }
            base_src <- if (material_index <= n_orig_mat) {
                material_index
            } else {
                mat_src_idx[[material_index - n_orig_mat]]
            }
            base_len <- if (material_index <= n_orig_mat) {
                orig_mat_lengths[[material_index]]
            } else {
                mat_new_len[[material_index - n_orig_mat]]
            }
            face_labels <- c("Outside", "Inside")
            face_solar <- c(out_solar, in_solar)
            face_thermal <- c(out_thermal, in_thermal)
            layer <- character(2L)
            for (face_index in 1:2) {
                clone_name <- sprintf(
                    "%s [DeST %s a%.15g-e%.15g]",
                    base_name,
                    face_labels[[face_index]],
                    face_solar[[face_index]],
                    face_thermal[[face_index]]
                )
                if (is.null(lookup_map(mat_map, clone_name))) {
                    n_new_mat <- n_new_mat + 1L
                    mat_src_idx[[n_new_mat]] <- base_src
                    mat_new_name[[n_new_mat]] <- clone_name
                    mat_new_len[[n_new_mat]] <- base_len / 2.0
                    mat_new_solar[[n_new_mat]] <- face_solar[[face_index]]
                    mat_new_thermal[[n_new_mat]] <- face_thermal[[face_index]]
                    mat_map[[clone_name]] <- n_orig_mat + n_new_mat
                }
                layer[[face_index]] <- clone_name
            }
            exposed_pos <- integer()
        } else if (has_outside) {
            exposed_pos <- c(1L, length(layer))
            exposed_solar <- c(out_solar, in_solar)
            exposed_thermal <- c(out_thermal, in_thermal)
        } else {
            exposed_pos <- length(layer)
            exposed_solar <- in_solar
            exposed_thermal <- in_thermal
        }

        for (f_i in seq_along(exposed_pos)) {
            # Read from the immutable source stack because a one-layer
            # construction can expose the same material on both faces.
            pos <- exposed_pos[[f_i]]
            base_name <- source_layer[[pos]]
            material_index <- lookup_map(mat_map, base_name)
            if (is.null(material_index) || material_index < 0L) {
                stop(
                    sprintf(
                        "Could not resolve one base material named '%s'.",
                        base_name
                    ),
                    call. = FALSE
                )
            }
            clone_name <- sprintf(
                "%s [DeST a%.15g-e%.15g]",
                base_name,
                exposed_solar[[f_i]],
                exposed_thermal[[f_i]]
            )
            existing <- lookup_map(mat_map, clone_name)
            if (is.null(existing)) {
                base_src <- if (material_index <= n_orig_mat) {
                    material_index
                } else {
                    mat_src_idx[[material_index - n_orig_mat]]
                }
                base_len <- if (material_index <= n_orig_mat) {
                    orig_mat_lengths[[material_index]]
                } else {
                    mat_new_len[[material_index - n_orig_mat]]
                }
                n_new_mat <- n_new_mat + 1L
                mat_src_idx[[n_new_mat]] <- base_src
                mat_new_name[[n_new_mat]] <- clone_name
                mat_new_len[[n_new_mat]] <- base_len
                mat_new_solar[[n_new_mat]] <- exposed_solar[[f_i]]
                mat_new_thermal[[n_new_mat]] <- exposed_thermal[[f_i]]
                mat_map[[clone_name]] <- n_orig_mat + n_new_mat
            } else if (existing < 0L) {
                stop(
                    sprintf(
                        "Duplicated cloned material name '%s'.",
                        clone_name
                    ),
                    call. = FALSE
                )
            }
            layer[[pos]] <- clone_name
        }

        const_name <- v_const[[index]]
        const_src_idx[[index]] <- if (source_index <= n_orig_const) {
            source_index
        } else {
            const_src_idx[[source_index - n_orig_const]]
        }
        const_new_name[[index]] <- const_name
        const_new_value[[index]] <- c(const_name, layer)
        if (!is.na(const_name) && nzchar(const_name)) {
            const_map[[const_name]] <- if (
                exists(const_name, envir = const_map, inherits = FALSE)
            ) {
                -1L
            } else {
                n_orig_const + index
            }
        }
    }

    if (n_new_mat > 0L) {
        m_seq <- seq_len(n_new_mat)
        added_mat <- collapse::ss(material, mat_src_idx[m_seq])
        data.table::set(added_mat, NULL, "LENGTH", mat_new_len[m_seq])
        data.table::set(added_mat, NULL, "MATERIAL_NAME", mat_new_name[m_seq])
        data.table::set(
            added_mat,
            NULL,
            "SOLAR_ABSORPTANCE",
            mat_new_solar[m_seq]
        )
        data.table::set(
            added_mat,
            NULL,
            "THERMAL_ABSORPTANCE",
            mat_new_thermal[m_seq]
        )
        material <- data.table::rbindlist(
            list(material, added_mat),
            use.names = TRUE,
            fill = TRUE
        )
    }

    added_const <- collapse::ss(construction, const_src_idx)
    data.table::set(added_const, NULL, "name", const_new_name)
    data.table::set(added_const, NULL, "value", const_new_value)
    construction <- data.table::rbindlist(
        list(construction, added_const),
        use.names = TRUE,
        fill = TRUE
    )

    object$material <- material
    object$construction <- construction
    object
}

# MAIN_ENCLOSURE$CONSTRUCTION -> Construction -> Material
const__convert <- function(
    dest,
    ep,
    surface = NULL,
    subsurface = NULL
) {
    if (!db_has_rows(dest, "MAIN_ENCLOSURE")) {
        return(NULL)
    }

    source <- const__prepare_layers(dest)
    object <- const__object_tables(source)
    property <- data.table::rbindlist(
        Filter(Negate(is.null), list(surface, subsurface)),
        use.names = TRUE,
        fill = TRUE
    )
    object <- const__apply_surface_properties(object, property)
    out <- const__assemble_objects(
        dest,
        ep,
        object$material,
        object$simple_glazing,
        object$glazing,
        object$air,
        object$construction
    )
    out <- conv__combine_outputs(Filter(
        Negate(is.null),
        list(
            out,
            window__equivalent_objects(dest, ep, object$effective_glazing)
        )
    ))

    # Retain one source row per window in the conversion audit; the target
    # SimpleGlazing object has no fields for the two source face emissivities.
    windows <- const__window_diagnostics(dest, source$window_type)
    by_type <- if (nrow(windows)) {
        windows[,
            .(
                WINDOW_IDS = paste(.SD[["WINDOW_ID"]], collapse = ","),
                SOURCE_BLACKNESS = paste(
                    sprintf(
                        "%s:%s/%s",
                        .SD[["WINDOW_ID"]],
                        .SD[["SIDE1_BLACKNESS"]],
                        .SD[["SIDE2_BLACKNESS"]]
                    ),
                    collapse = "; "
                )
            ),
            by = c("TYPE_ID", "SIMPLE_GLAZING_NAME", "K", "SC", "NOMINAL_SHGC"),
            .SDcols = c("WINDOW_ID", "SIDE1_BLACKNESS", "SIDE2_BLACKNESS")
        ]
    } else {
        data.table::data.table()
    }

    # Aggregate K/SC does not identify physical panes or their absorptance.
    # Persist the chosen equivalence in the IDF, not only in an R attribute.
    simple <- collapse::whichv(
        out$object$class_name,
        "WindowMaterial:SimpleGlazingSystem"
    )
    if (length(simple)) {
        if (length(simple) != nrow(object$simple_glazing)) {
            stop("SimpleGlazing object count differs from source window types.")
        }
        type_index <- collapse::fmatch(
            object$simple_glazing$SIMPLE_GLAZING_NAME,
            by_type$SIMPLE_GLAZING_NAME
        )
        if (anyNA(type_index)) {
            stop(
                "SimpleGlazing object cannot be matched to a source window type."
            )
        }
        bt_type_id <- by_type$TYPE_ID
        bt_win_ids <- by_type$WINDOW_IDS
        bt_k <- by_type$K
        bt_sc <- by_type$SC
        bt_shgc <- by_type$NOMINAL_SHGC
        bt_black <- by_type$SOURCE_BLACKNESS
        data.table::set(
            out$object,
            simple,
            "comment",
            lapply(type_index, function(index) {
                c(
                    sprintf(
                        "DeST WINDOW_TYPE_DATA.ID=%s; WINDOW.ID=%s; K=%.9g W/(m2 K); SC=%.9g; nominal SHGC=%.9g.",
                        bt_type_id[[index]],
                        bt_win_ids[[index]],
                        bt_k[[index]],
                        bt_sc[[index]],
                        bt_shgc[[index]]
                    ),
                    "Equivalent glazing from active WINDOW.TYPE -> WINDOW_TYPE_DATA K/SC.",
                    "Positive TYPE N2 glass resistance is max(1/type_U - .157861, 1e-6)/row_K; other branches use (1/type_U - 1/8.7 - 1/23.3)/row_K.",
                    "SHGC = 0.87 * SC is an assumed aggregate mapping; it is not verified native solar transmittance.",
                    "Physical panes, angular/diffuse response and absorption location are not recovered from K/SC.",
                    "Verified positive TYPE N2 uses SC-derived visible transmittance even when SimpleGlazing remains necessary; other native visible branches are unverified.",
                    paste0(
                        "Source WINDOW face BLACKNESS (WINDOW.ID:side1/side2) = ",
                        bt_black[[index]],
                        "; neither value is expressed by SimpleGlazing."
                    )
                )
            })
        )
    }

    attr(out, "windows") <- windows

    # always attach the table to the output in case it is useful later
    attr(out, "table") <- data.table::rbindlist(
        list(
            source$const,
            object$simple_glazing,
            source$door
        ),
        fill = TRUE
    )

    out
}

# Ground contact is a surface boundary, not a construction-library name.
# A wall construction may also be used above ground; adding soil to that shared
# stack would damage those surfaces. Reject the unevidenced case explicitly
# until native wall order and boundary-specific construction splitting are tested.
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
    unsupported <- DBI::dbGetQuery(
        dest,
        "
        SELECT DISTINCT E.ID, E.KIND FROM MAIN_ENCLOSURE E
        JOIN SURFACE S ON S.SURFACE_ID = E.SIDE1 OR S.SURFACE_ID = E.SIDE2
        WHERE S.TYPE = 2 AND E.KIND != 4 ORDER BY E.ID
    "
    )
    if (nrow(unsupported)) {
        stop(
            sprintf(
                paste(
                    "Automatic soil is currently verified only for KIND=4 ground floors.",
                    "Ground-contact enclosure(s) require verified boundary-specific soil stacks: %s."
                ),
                paste(
                    sprintf("%s (KIND=%s)", unsupported$ID, unsupported$KIND),
                    collapse = "; "
                )
            ),
            call. = FALSE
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

# Warn when SimpleGlazingSystem will be simulated by EnergyPlus releases that
# predate the angular-reflectance correction introduced in version 9.4.
const__warn_simple_glazing_version <- function(ep, glazing_count) {
    if (glazing_count == 0L) {
        return(invisible(NULL))
    }

    version <- numeric_version(as.character(ep$version()))
    if (
        version >= numeric_version("9.0.0") &&
            version < numeric_version("9.4.0")
    ) {
        warning(
            paste(
                "EnergyPlus 9.0-9.3 contain a known",
                "WindowMaterial:SimpleGlazingSystem angular-reflectance",
                "defect that was corrected in EnergyPlus 9.4.",
                "Transition the converted IDF to EnergyPlus 9.4 or later",
                "before using its simulation results."
            ),
            call. = FALSE
        )
    }
    invisible(NULL)
}

# Convert the DeST whole-window K value to an EnergyPlus simple-glazing U value
# with the same glass-to-glass thermal resistance. DeST removes nominal films
# of 1/8.7 + 1/23.3 m2 K/W; EnergyPlus uses U-dependent winter-film correlations
# (Engineering Reference, Simple Window Model, step 1). Copying K directly
# therefore changes material resistance even when actual surface films match.
const__simple_glazing_u_factor <- function(k, resistance = NULL) {
    # These are the correlations used by MaterialGlass in EnergyPlus, before
    # the separate user-supplied surface convection coefficients are applied.
    glass_resistance <- function(u) {
        inside <- data.table::fifelse(
            u < 5.85,
            1 / (0.359073 * log(u) + 6.949915),
            1 / (1.788041 * u - 2.886625)
        )
        1 / u - inside - 1 / (0.025342 * u + 29.163853)
    }
    target <- if (is.null(resistance)) {
        1 / k - 1 / 8.7 - 1 / 23.3
    } else {
        resistance
    }
    # The winter-film fit changes branches at U=5.85 and is not globally
    # monotonic. Prefer the lower-U root; use the second branch only for the
    # small resistance interval below the first branch's minimum.
    lower <- 1e-6
    first_upper <- 5.85 - 1e-10
    second_lower <- 5.85
    second_upper <- 6.4
    valid <- is.finite(k) &
        k > 0 &
        is.finite(target) &
        target >= glass_resistance(second_lower) &
        target <= glass_resistance(lower)
    if (any(!valid)) {
        stop(
            sprintf(
                paste(
                    "DeST window K value(s) cannot preserve glass thermal",
                    "resistance in EnergyPlus SimpleGlazingSystem: %s.",
                    "Provide a supported detailed glazing construction."
                ),
                paste(k[!valid], collapse = ", ")
            ),
            call. = FALSE
        )
    }
    vapply(
        target,
        function(resistance) {
            interval <- if (resistance >= glass_resistance(first_upper)) {
                c(lower, first_upper)
            } else {
                c(second_lower, second_upper)
            }
            stats::uniroot(
                function(u) glass_resistance(u) - resistance,
                interval,
                tol = 1e-12
            )$root
        },
        numeric(1L),
        USE.NAMES = FALSE
    )
}

# Assemble the heterogeneous material and construction classes after the
# converter has normalized every source table and resolved its fallbacks.
const__assemble_objects <- function(
    dest,
    ep,
    dt_mat,
    win_type_glazing,
    dt_glaze,
    dt_air,
    dt_const
) {
    no_mass_row <- const__is_no_mass_material(dt_mat)
    no_mass <- dt_mat[no_mass_row]
    dt_mat <- dt_mat[!no_mass_row]

    const__warn_simple_glazing_version(ep, nrow(win_type_glazing))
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

    material_output <- if (nrow(dt_mat) > 0L) {
        conv__add(
            dest,
            ep,
            "Material" := list(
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

    # WINDOW_TYPE_DATA describes whole-window performance rather than
    # individual panes. Emit one equivalent simple glazing system per type.
    simple_glazing_output <- if (nrow(win_type_glazing) > 0L) {
        sg_names <- win_type_glazing$SIMPLE_GLAZING_NAME
        sg_u <- win_type_glazing$TARGET_U_FACTOR
        sg_shgc <- win_type_glazing$SHGC
        sg_vt <- win_type_glazing$LIGHT_TRANS_RATIO
        sg_values <- lapply(seq_len(nrow(win_type_glazing)), function(index) {
            list(
                name = sg_names[[index]],
                u_factor = sg_u[[index]],
                solar_heat_gain_coefficient = sg_shgc[[index]],
                visible_transmittance = if (!is.na(sg_vt[[index]])) {
                    sg_vt[[index]]
                }
            )
        })
        conv__add_objects(
            dest,
            ep,
            "WindowMaterial:SimpleGlazingSystem",
            sg_values
        )
    }

    refraction_output <- if (nrow(refraction_glazing) > 0L) {
        conv__add(
            dest,
            ep,
            "WindowMaterial:Glazing:RefractionExtinctionMethod" := list(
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

    air_output <- if (nrow(dt_air) > 0L) {
        conv__add(
            dest,
            ep,
            "WindowMaterial:Gas" := list(
                name = dt_air$MATERIAL_NAME,
                gas_type = "Air",
                thickness = round(dt_air$LENGTH / 1000, 4L)
            )
        )
    }

    # Expand variable-length Construction layer stacks in one long-table load.
    construction_output <- if (nrow(dt_const) > 0L) {
        const_values <- dt_const$value
        const_lengths <- lengths(const_values)
        const_records <- data.table::data.table(
            id = rep.int(seq_along(const_values), const_lengths),
            class = "Construction",
            index = sequence(const_lengths),
            value = unlist(const_values, use.names = FALSE)
        )
        conv__load(dest, ep, const_records)
    }

    # Material:NoMass objects remain after Construction so mixed
    # Material/NoMass constructions retain deterministic object identifiers.
    no_mass_output <- if (nrow(no_mass) > 0L) {
        conv__add(
            dest,
            ep,
            "Material:NoMass" := list(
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

    conv__combine_outputs(list(
        material = material_output,
        simple_glazing = simple_glazing_output,
        refraction_glazing = refraction_output,
        air = air_output,
        construction = construction_output,
        no_mass = no_mass_output
    ))
}
