# Read opaque and transparent layers for every distinct DeST door
# construction referenced directly or through the default setting.
const__door_layers <- function(dest) {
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
                M.EMISSIVITY          AS MATERIAL_EMISSIVITY
            FROM DOOR D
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
            DEST_ENCLOSURE_KIND$door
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
        data.table::as.data.table(layer)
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

# Normalize the referenced opaque and door DeST layers before EnergyPlus
# object tables are derived from them.
const__prepare_layers <- function(dest) {
    const__assert_ground_scope(dest)
    const <- const__opaque_layers(dest)
    const <- const__append_dest_ground_soil(const)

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
            name = surface_property__reverse_construction_name(NAME[[1L]]),
            value = list(c(
                surface_property__reverse_construction_name(NAME[[1L]]),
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

# Build door constructions and separate their opaque body from the optional
# glazing layer used by WindowMaterial:Glazing:RefractionExtinctionMethod.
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
        kind = DEST_ENCLOSURE_KIND$door
    )

    list(
        construction = construction,
        material = const__material_table(door, door$LAYER_NO == 0L),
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
# Accepts either a pre-extracted surface_properties spec table (from
# surface_property__extract_specs()) or raw surface/subsurface tables for
# compatibility until conv.R passes extracted specs directly.
const__convert <- function(
    dest,
    ep,
    surface = NULL,
    subsurface = NULL,
    surface_properties = NULL
) {
    if (!db_has_rows(dest, "MAIN_ENCLOSURE")) {
        return(NULL)
    }

    source <- const__prepare_layers(dest)
    window_const <- window__convert_constructions(dest, ep)
    object <- const__object_tables(source, window_const$construction)
    specs <- if (!is.null(surface_properties)) {
        surface_property__extract_specs(surface_properties)
    } else {
        surface_property__extract_specs(surface, subsurface)
    }
    object <- surface_property__apply_constructions(object, specs)
    out <- const__assemble_objects(
        dest,
        ep,
        object$material,
        object$glazing,
        object$air,
        object$construction
    )
    out <- conv__combine_outputs(list(
        out,
        window_const$glazing
    ))

    attr(out, "windows") <- window_const$diagnostics

    # always attach the table to the output in case it is useful later
    attr(out, "table") <- data.table::rbindlist(
        list(
            source$const,
            window_const$simple_glazing,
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
        sprintf(
            "
        SELECT DISTINCT E.ID, E.KIND FROM MAIN_ENCLOSURE E
        JOIN SURFACE S ON S.SURFACE_ID = E.SIDE1 OR S.SURFACE_ID = E.SIDE2
        WHERE S.TYPE = %d AND E.KIND != %d ORDER BY E.ID
    ",
            DEST_SURFACE_TYPE$ground,
            DEST_ENCLOSURE_KIND$floor
        )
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

# Assemble opaque, door-glazing, gas, and construction classes after source
# layers and surface-property clones have been resolved.
const__assemble_objects <- function(
    dest,
    ep,
    dt_mat,
    dt_glaze,
    dt_air,
    dt_const
) {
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
        refraction_glazing = refraction_output,
        air = air_output,
        construction = construction_output,
        no_mass = no_mass_output
    ))
}
