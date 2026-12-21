# SQLite in-place name normalization for DeST tables before IDF conversion.
# EnergyPlus requires unique non-empty object names within each class, whereas
# DeST often stores NULL or '.' placeholders and repeats names across owners.

MAP_ID_NAME <- list(
    AC_SYS = c(id = "AC_SYS_ID", name = "NAME", prefix = "AC Sys"),
    AHU = c(id = "AHU_ID", name = "NAME", prefix = "AHU"),
    AIR_SUPPLY_PORT = c(id = "ID", name = "NAME", prefix = "Air Supply Port"),
    BOILER = c(id = "BOILER_ID", name = "NAME", prefix = "Boiler"),
    BUILDING = c(id = "BUILDING_ID", name = "NAME", prefix = "Building"),
    CHILLER = c(id = "CHILLER_ID", name = "NAME", prefix = "Chiller"),
    COOLINGTOWER = c(
        id = "COOLINGTOWER_ID",
        name = "NAME",
        prefix = "Cooling Tower"
    ),
    DEFAULT_COEF = c(
        id = "DEFAULT_COEF_ID",
        name = "COEF_NAME",
        prefix = "Coef"
    ),
    DIST_MODE = c(id = "DIST_MODE_ID", name = "NAME", prefix = "Dist Mode"),
    DOOR = c(id = "ID", name = "NAME", prefix = "Door"),
    DUCT = c(id = "ID", name = "NAME", prefix = "Duct"),
    DUCTNET = c(id = "ID", name = "NAME", prefix = "Duct Net"),
    DUCT_JOINT = c(id = "ID", name = "NAME", prefix = "Duct Joint"),
    DUCT_TERMINAL = c(id = "ID", name = "NAME", prefix = "Duct Terminal"),
    ENERGY_DEVICE = c(id = "ID", name = "NAME", prefix = "Energy Device"),
    ENERGY_HOTWATER = c(id = "ID", name = "NAME", prefix = "Energy Hot Water"),
    ENERGY_LIFT_ESCALATOR = c(
        id = "ID",
        name = "NAME",
        prefix = "Energy Lift Escalator"
    ),
    ENERGY_PUMP_FAN = c(id = "ID", name = "NAME", prefix = "Energy Pump Fan"),
    ENERGY_PUMP_GROUP = c(
        id = "ID",
        name = "NAME",
        prefix = "Energy Pump Group"
    ),
    ENVIRONMENT = c(
        id = "ENVIRONMENT_ID",
        name = "NAME",
        prefix = "Environment"
    ),
    EQUIPMENT_GAINS = c(
        id = "GAIN_ID",
        name = "NAME",
        prefix = "Equipment Gains"
    ),
    EQUIPMENT_TEMP = c(id = "ID", name = "NAME", prefix = "Equipment Temp"),
    FAN_COIL = c(id = "ID", name = "NAME", prefix = "Fan Coil"),
    GROUND = c(id = "GROUND_ID", name = "NAME", prefix = "Ground"),
    HACNET_BRANCH = c(id = "BRANCH_ID", name = "NAME", prefix = "Branch"),
    HACNET_NODE = c(id = "NODE_ID", name = "NAME", prefix = "Node"),
    HACNET_PUMP = c(id = "PUMP_ID", name = "NAME", prefix = "Pump"),
    HACNET_SUBNET = c(id = "SUBNET_ID", name = "NAME", prefix = "Subnet"),
    HACNET_TERMINAL = c(id = "TERMINAL_ID", name = "NAME", prefix = "Terminal"),
    HACNET_VALVE = c(id = "VALVE_ID", name = "NAME", prefix = "Valve"),
    HEATEXCHANGER = c(
        id = "HEATEXCHANGER_ID",
        name = "NAME",
        prefix = "Heat Exchanger"
    ),
    HEATING_PIPE = c(
        id = "HEATING_PIPE_ID",
        name = "NAME",
        prefix = "Heating Pipe"
    ),
    HEATING_SYSTEM = c(
        id = "HEATING_SYSTEM_ID",
        name = "NAME",
        prefix = "Heating System"
    ),
    LIB_BOILER = c(id = "LIB_BOILER_ID", name = "NAME", prefix = "Lib Boiler"),
    LIB_CHILLER = c(
        id = "LIB_CHILLER_ID",
        name = "NAME",
        prefix = "Lib Chiller"
    ),
    LIB_COOLINGTOWER = c(
        id = "LIB_COOLINGTOWER_ID",
        name = "NAME",
        prefix = "Lib Cooling Tower"
    ),
    LIB_CURVE = c(id = "LIB_CURVE_ID", name = "NAME", prefix = "Lib Curve"),
    LIB_HEATEXCHANGER = c(
        id = "LIB_HEATEXCHANGER_ID",
        name = "NAME",
        prefix = "Lib Heat Exchanger"
    ),
    LIB_PHASE_CHANGE_MAT = c(
        id = "LIB_PHASE_CHANGE_MAT_ID",
        name = "NAME",
        prefix = "Lib Phase Change Mat"
    ),
    LIB_PRODUCT = c(id = "PRODUCT_ID", name = "NAME", prefix = "Lib Product"),
    LIB_PUMP = c(id = "LIB_PUMP_ID", name = "NAME", prefix = "Lib Pump"),
    LIB_ROOFUNIT_DEVICE = c(
        id = "ID",
        name = "NAME",
        prefix = "Lib Roof Unit Device"
    ),
    LIB_SHADING = c(id = "ID", name = "NAME", prefix = "Lib Shading"),
    LIB_SOLAR_ENERGY_COLLECTOR = c(
        id = "LIB_SOLAR_ENERGY_COLLECTOR_ID",
        name = "NAME",
        prefix = "Lib Solar Energy Collector"
    ),
    LIB_VRV_SOURCE = c(id = "ID", name = "NAME", prefix = "Lib VRV Source"),
    LIB_VRV_TERMINAL = c(id = "ID", name = "NAME", prefix = "Lib VRV Terminal"),
    LIB_WIND_RATIO_MODEL = c(
        id = "ID",
        name = "NAME",
        prefix = "Lib Wind Ratio Model"
    ),
    LIB_WIND_RATIO_TYPE = c(
        id = "ID",
        name = "NAME",
        prefix = "Lib Wind Ratio Type"
    ),
    LIGHT_GAINS = c(id = "GAIN_ID", name = "NAME", prefix = "Light"),
    OCCUPANT_GAINS = c(id = "GAIN_ID", name = "NAME", prefix = "Occupant"),
    OUTSIDE = c(id = "OUTSIDE_ID", name = "NAME", prefix = "Outside"),
    PUMP = c(id = "PUMP_ID", name = "NAME", prefix = "Pump"),
    ROOM = c(id = "ID", name = "NAME", prefix = "Room"),
    ROOM_GROUP = c(id = "ROOM_GROUP_ID", name = "NAME", prefix = "Room Group"),
    SCHEDULE_YEAR = c(
        id = "SCHEDULE_ID",
        name = "NAME",
        prefix = "Schedule Year"
    ),
    SHADING = c(id = "ID", name = "NAME", prefix = "Shading"),
    SKY = c(id = "SKY_ID", name = "NAME", prefix = "Sky"),
    STOREY = c(id = "ID", name = "NAME", prefix = "Storey"),
    SURFACE = c(id = "SURFACE_ID", name = "NAME", prefix = "Surface"),
    SYS_AIRFLOOR = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Airfloor"),
    SYS_APP_MATERIAL = c(
        id = "APP_MATERIAL_ID",
        name = "CNAME",
        prefix = "Sys App Material"
    ),
    SYS_CITY = c(id = "CITY_ID", name = "CNAME", prefix = "Sys City"),
    SYS_CURTAIN = c(id = "CURTAIN_ID", name = "CNAME", prefix = "Sys Curtain"),
    SYS_DOOR = c(id = "DOOR_ID", name = "CNAME", prefix = "Sys Door"),
    SYS_GROUNDFLOOR = c(
        id = "STRUCT_ID",
        name = "CNAME",
        prefix = "Sys Groundfloor"
    ),
    SYS_GROUPS = c(id = "TYPE", name = "CNAME", prefix = "Sys Groups"),
    SYS_INWALL = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Inwall"),
    SYS_MATERIAL = c(
        id = "MATERIAL_ID",
        name = "CNAME",
        prefix = "Sys Material"
    ),
    SYS_MIDDLEFLOOR = c(
        id = "STRUCT_ID",
        name = "CNAME",
        prefix = "Sys Middlefloor"
    ),
    SYS_OUTWALL = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Outwall"),
    SYS_ROOF = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Roof"),
    SYS_SHADING = c(id = "SHIELD_ID", name = "CNAME", prefix = "Sys Shading"),
    SYS_WINDOW = c(id = "WINDOW_ID", name = "CNAME", prefix = "Sys Window"),
    VRV_SOURCE = c(id = "ID", name = "NAME", prefix = "VRV Source"),
    VRV_TERMINAL = c(id = "ID", name = "NAME", prefix = "VRV Terminal"),
    WATER_SYS = c(id = "WATER_SYS_ID", name = "NAME", prefix = "Water Sys"),
    WATER_SYSTEM = c(
        id = "WATER_SYSTEM_ID",
        name = "NAME",
        prefix = "Water System"
    ),
    WINDOW = c(id = "ID", name = "NAME", prefix = "Window"),
    WINDOW_TYPE_DATA = c(id = "ID", name = "NAME", prefix = "Window Type Data")
)

# Enclosure-kind prefixes prepended unconditionally to non-empty opaque
# construction catalog tables because one DeST construction identifier can
# appear across multiple EnergyPlus construction scopes.
CONV_CONSTRUCTION_NAME_PREFIXES <- c(
    SYS_OUTWALL = "ExtWall",
    SYS_INWALL = "IntWall",
    SYS_ROOF = "Roof",
    SYS_GROUNDFLOOR = "GroundFloor",
    SYS_MIDDLEFLOOR = "Ceiling",
    SYS_AIRFLOOR = "Airfloor"
)

# Return the subset of MAP_ID_NAME tables whose normalized NAME/CNAME values
# are actually consumed by to_idf() converters or contextual name prefixes,
# skipping static catalog and unconverted tables.
conv__used_name_tables <- function() {
    c(
        "AC_SYS",
        "AHU",
        "BUILDING",
        "DOOR",
        "ENVIRONMENT",
        "GROUND",
        "OUTSIDE",
        "ROOM",
        "ROOM_GROUP",
        "SCHEDULE_YEAR",
        "SHADING",
        "STOREY",
        "SURFACE",
        "SYS_AIRFLOOR",
        "SYS_APP_MATERIAL",
        "SYS_DOOR",
        "SYS_GROUNDFLOOR",
        "SYS_INWALL",
        "SYS_MATERIAL",
        "SYS_MIDDLEFLOOR",
        "SYS_OUTWALL",
        "SYS_ROOF",
        "SYS_WINDOW",
        "WINDOW",
        "WINDOW_TYPE_DATA"
    )
}

# Return tables eligible for the lightweight read-only clean-table precheck
# before attach_temp materialization and name normalization: SCHEDULE_YEAR
# (large BLOB payloads) and all SYS_* catalog tables consumed by to_idf().
conv__precheck_name_tables <- function() {
    c(
        "SCHEDULE_YEAR",
        grep("^SYS_", conv__used_name_tables(), value = TRUE)
    )
}

# Inspect only the name column of one MAP_ID_NAME table to determine whether
# conv__update_names() would mutate any row. Empty tables, missing tables, and
# unprefixed tables with unique non-NULL, non-'.' (and ASCII when requested)
# names return FALSE so attach_temp working copies keep them read-only on disk
# and conv__update_names() skips unnecessary writes and ROW_NUMBER() sorts.
conv__table_needs_name_update <- function(dest, table, ascii_only = FALSE) {
    checkmate::assert_flag(ascii_only)
    input <- MAP_ID_NAME[[table]]
    if (
        is.null(input) ||
            !db__table_exists(dest, table) ||
            !db_has_fields(dest, table, c(input[["id"]], input[["name"]]))
    ) {
        return(FALSE)
    }
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    names_col <- DBI::dbGetQuery(
        dest,
        sprintf("SELECT %s FROM %s", q_name, q_table)
    )[[1L]]
    if (length(names_col) == 0L) {
        return(FALSE)
    }
    if (table %in% names(CONV_CONSTRUCTION_NAME_PREFIXES)) {
        return(TRUE)
    }
    if (anyNA(names_col)) {
        return(TRUE)
    }
    if (!is.character(names_col)) {
        names_col <- as.character(names_col)
    }
    collapse::anyv(names_col, ".") ||
        collapse::any_duplicated(names_col) ||
        (ascii_only && conv__has_non_ascii(names_col))
}

# Resolve requested DeST name-bearing tables and enforce the dependency order
# required by room and surface prefixes.
conv__resolve_name_tables <- function(dest, tables, existing_tables = NULL) {
    if (is.null(tables)) {
        if (is.null(existing_tables)) {
            existing_tables <- db_list_tables(dest)
        }
        # It is possible that some supported tables are absent from a model.
        tables <- MAP_ID_NAME[names(MAP_ID_NAME) %in% existing_tables]
    } else {
        if (!is_character(tables)) {
            stop(sprintf(
                "'tables' should be NULL or a character vector but found '%s'",
                class(tables)[1L]
            ))
        }

        tables <- unique(tables)
        matched <- collapse::fmatch(tables, names(MAP_ID_NAME), nomatch = 0L)
        if (any(matched == 0L)) {
            warning(sprintf(
                "Ignore table(s) that do not have name or currently not supported: %s",
                paste(tables[matched == 0L], collapse = ", ")
            ))
        }
        tables <- MAP_ID_NAME[matched]
    }

    if (length(tables) == 0L) {
        return(tables)
    }

    dependencies <- intersect(
        c("BUILDING", "OUTSIDE", "GROUND", "SHADING", "ROOM", "SURFACE"),
        names(tables)
    )
    c(tables[dependencies], tables[setdiff(names(tables), dependencies)])
}

# Replace NULL or '.' placeholder names in one DeST table with its prefix,
# restricting writes to rows that actually need default filling.
conv__fill_default_names <- function(dest, table, name_col, prefix) {
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, name_col))
    q_prefix <- as.character(DBI::dbQuoteString(dest, prefix))
    DBI::dbExecute(
        dest,
        sprintf(
            "UPDATE %s SET %s = %s WHERE %s IS NULL OR %s = '.'",
            q_table,
            q_name,
            q_prefix,
            q_name,
            q_name
        )
    )
    invisible(NULL)
}

# Fill missing DeST names with table-specific defaults while preserving the
# special storey numbering convention for above- and below-ground levels.
# A WHERE predicate avoids both a pre-check COUNT(*) pass and whole-table rewrites.
conv__fill_missing_names <- function(dest, table, input) {
    if (table == "STOREY") {
        q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
        q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
        q_prefix <- as.character(DBI::dbQuoteString(
            dest,
            paste0(input[["prefix"]], " ")
        ))
        DBI::dbExecute(
            dest,
            sprintf(
                "
            UPDATE %s
            SET %s = %s || CASE
                WHEN NO >= 0 THEN CAST(NO + 1 AS TEXT)
                ELSE 'B' || CAST(NO AS TEXT)
            END
            WHERE %s IS NULL OR %s = '.'
            ",
                q_table,
                q_name,
                q_prefix,
                q_name,
                q_name
            )
        )
    } else {
        conv__fill_default_names(
            dest,
            table,
            input[["name"]],
            input[["prefix"]]
        )
    }

    invisible(NULL)
}

# Prefix room names with their owning building when DeST contains more than one
# building and bare room names would otherwise collide across the model.
conv__prefix_room_names <- function(dest, input) {
    q_id <- as.character(DBI::dbQuoteIdentifier(dest, input[["id"]]))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_bldg_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$BUILDING[["name"]]
    ))
    q_storey_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$STOREY[["id"]]
    ))
    q_bldg_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$BUILDING[["id"]]
    ))

    # RSQLite (>= 2.2.1) bundles SQLite 3.33+, so UPDATE ... FROM joins rooms
    # to their owning buildings in one pass without correlated subqueries.
    DBI::dbExecute(
        dest,
        sprintf(
            "
            WITH TMP AS (
                SELECT ROOM.%s AS _ROOM_ID, BUILDING.%s AS _BLDG_NAME
                FROM ROOM
                LEFT JOIN STOREY ON ROOM.OF_STOREY = STOREY.%s
                LEFT JOIN BUILDING ON STOREY.OF_BUILDING = BUILDING.%s
            )
            UPDATE ROOM
            SET %s = TMP._BLDG_NAME || ' ' || ROOM.%s
            FROM TMP
            WHERE TMP._ROOM_ID = ROOM.%s
            ",
            q_id,
            q_bldg_name,
            q_storey_id,
            q_bldg_id,
            q_name,
            q_name,
            q_id
        )
    )
    invisible(NULL)
}

# Prefix storey names with their owning building in multi-building models.
conv__prefix_storey_names <- function(dest, input) {
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_bldg_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$BUILDING[["id"]]
    ))
    DBI::dbExecute(
        dest,
        sprintf(
            "
        UPDATE STOREY
        SET %s = (
            SELECT NAME FROM BUILDING
            WHERE STOREY.OF_BUILDING = BUILDING.%s
        ) || ' ' || %s
        ",
            q_name,
            q_bldg_id,
            q_name
        )
    )
}

# Derive surface names from the adjacent room or boundary plus the DeST
# enclosure kind, then fall back to the generic surface prefix.
conv__prefix_surface_names <- function(dest, input) {
    q_id <- as.character(DBI::dbQuoteIdentifier(dest, input[["id"]]))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_prefix <- as.character(DBI::dbQuoteString(dest, input[["prefix"]]))
    q_room_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$ROOM[["name"]]
    ))
    q_out_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$OUTSIDE[["name"]]
    ))
    q_gnd_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$GROUND[["name"]]
    ))
    q_shd_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$SHADING[["name"]]
    ))
    q_room_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$ROOM[["id"]]
    ))
    q_out_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$OUTSIDE[["id"]]
    ))
    q_gnd_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$GROUND[["id"]]
    ))
    q_shd_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$SHADING[["id"]]
    ))

    has_orient <- all(
        c("AZIMUTH", "TILT") %in% DBI::dbListFields(dest, "SURFACE")
    )
    ground_kind_sql <- if (has_orient) {
        sprintf(
            "WHEN E.KIND = %d AND S.AZIMUTH = %g THEN 'Roof'
            WHEN E.KIND = %d AND S.TILT >= 45 AND S.TILT <= 135 THEN 'Wall'
            WHEN E.KIND = %d THEN 'Floor'",
            DEST_ENCLOSURE_KIND$floor,
            DEST_AZIMUTH_SENTINEL$roof_up,
            DEST_ENCLOSURE_KIND$floor,
            DEST_ENCLOSURE_KIND$floor
        )
    } else {
        sprintf("WHEN E.KIND = %d THEN 'Floor'", DEST_ENCLOSURE_KIND$floor)
    }
    kind_case <- sprintf(
        "CASE
            WHEN E.KIND = %d OR E.KIND = %d THEN 'Wall'
            WHEN E.KIND = %d OR E.KIND = %d THEN 'Roof'
            %s
            WHEN E.KIND = %d THEN 'Ceiling'
        END",
        DEST_ENCLOSURE_KIND$outwall,
        DEST_ENCLOSURE_KIND$inwall,
        DEST_ENCLOSURE_KIND$roof,
        DEST_ENCLOSURE_KIND$air_floor,
        ground_kind_sql,
        DEST_ENCLOSURE_KIND$ground_floor
    )
    owner_joins <- sprintf(
        "LEFT JOIN (
            SELECT SIDE1 AS SIDE, KIND FROM MAIN_ENCLOSURE
            UNION ALL
            SELECT SIDE2 AS SIDE, KIND FROM MAIN_ENCLOSURE
        ) E
        ON S.SURFACE_ID = E.SIDE
        LEFT JOIN ROOM
        ON S.OF_ROOM = ROOM.%s
        LEFT JOIN OUTSIDE
        ON S.TYPE = %d AND S.OF_ROOM = OUTSIDE.%s
        LEFT JOIN GROUND
        ON S.TYPE = %d AND S.OF_ROOM = GROUND.%s
        LEFT JOIN SHADING
        ON S.TYPE = %d AND S.OF_ROOM = SHADING.%s",
        q_room_id,
        DEST_SURFACE_TYPE$outdoors,
        q_out_id,
        DEST_SURFACE_TYPE$ground,
        q_gnd_id,
        DEST_SURFACE_TYPE$shading,
        q_shd_id
    )

    # Use UPDATE ... FROM (SQLite 3.33+, guaranteed by RSQLite >= 2.2.1) to
    # join derived names and apply the generic fallback in a single pass.
    DBI::dbExecute(
        dest,
        sprintf(
            "
            WITH TMP AS (
                SELECT
                    S.%s AS _SURF_ID,
                    COALESCE(
                        ROOM.%s, OUTSIDE.%s, GROUND.%s, SHADING.%s
                    ) || ' ' ||
                    %s AS _NEW_NAME
                FROM SURFACE S
                %s
            )
            UPDATE SURFACE
            SET %s = CASE
                WHEN TMP._NEW_NAME IS NULL OR TMP._NEW_NAME = '.' THEN %s
                ELSE TMP._NEW_NAME
            END
            FROM TMP
            WHERE SURFACE.%s = TMP._SURF_ID
            ",
            q_id,
            q_room_name,
            q_out_name,
            q_gnd_name,
            q_shd_name,
            kind_case,
            owner_joins,
            q_name,
            q_prefix,
            q_id
        )
    )
    invisible(NULL)
}

# Add the enclosure kind to construction-library names because one DeST
# construction identifier can occur in several EnergyPlus construction scopes.
conv__prefix_construction_names <- function(dest, table, input) {
    prefix <- unname(CONV_CONSTRUCTION_NAME_PREFIXES[table])
    if (length(prefix) == 0L || is.na(prefix)) {
        return(invisible(NULL))
    }

    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_prefix <- as.character(DBI::dbQuoteString(dest, paste0(prefix, " - ")))
    DBI::dbExecute(
        dest,
        sprintf(
            "UPDATE %s SET %s = %s || %s",
            q_table,
            q_name,
            q_prefix,
            q_name
        )
    )
    invisible(NULL)
}

# Check whether a DeST table exists and contains more than one row without
# scanning past the second record.
conv__has_multiple_rows <- function(dest, table) {
    if (!db__table_exists(dest, table)) {
        return(FALSE)
    }
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    nrow(DBI::dbGetQuery(
        dest,
        sprintf("SELECT 1 FROM %s LIMIT 2", q_table)
    )) >
        1L
}

# Apply table-specific contextual prefixes after empty names have been filled.
conv__prefix_contextual_names <- function(
    dest,
    table,
    input,
    multi_building = NULL
) {
    if (table == "ROOM" || table == "STOREY") {
        if (is.null(multi_building)) {
            multi_building <- conv__has_multiple_rows(dest, "BUILDING")
        }
        if (multi_building) {
            if (table == "ROOM") {
                conv__prefix_room_names(dest, input)
            } else {
                conv__prefix_storey_names(dest, input)
            }
        }
    } else if (table == "SURFACE" && conv__has_multiple_rows(dest, "ROOM")) {
        conv__prefix_surface_names(dest, input)
    } else {
        conv__prefix_construction_names(dest, table, input)
    }
    invisible(NULL)
}

# Add stable numeric suffixes to duplicate names using each table's primary key
# as the deterministic ordering column.
conv__deduplicate_names <- function(dest, table, input) {
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_id <- as.character(DBI::dbQuoteIdentifier(dest, input[["id"]]))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))

    # Update only duplicated rows via UPDATE ... FROM (SQLite 3.33+, guaranteed
    # by RSQLite >= 2.2.1) instead of scanning every row in a correlated CTE.
    DBI::dbExecute(
        dest,
        sprintf(
            "WITH TMP AS (
                SELECT
                    %s AS _ROW_ID,
                    ' ' || CAST(SUFFIX - 1 AS TEXT) AS SUFFIX
                FROM (
                    SELECT
                        %s,
                        ROW_NUMBER() OVER (PARTITION BY %s ORDER BY %s) AS SUFFIX
                    FROM %s
                )
                WHERE SUFFIX > 1
            )
            UPDATE %s
            SET %s = %s || TMP.SUFFIX
            FROM TMP
            WHERE %s.%s = TMP._ROW_ID",
            q_id,
            q_id,
            q_name,
            q_id,
            q_table,
            q_table,
            q_name,
            q_name,
            q_table,
            q_id
        )
    )
    invisible(NULL)
}

# Return 1-based positions of elements containing any non-ASCII character
# (outside 0x01-0x7F), ignoring NA values. EnergyPlus <= 9.0.1 rejects
# non-ASCII object names even when an IDF passes schema validation.
conv__which_non_ascii <- function(x) {
    if (length(x) == 0L) {
        return(integer())
    }
    non_na <- collapse::whichNA(x, invert = TRUE)
    if (length(non_na) == 0L) {
        return(integer())
    }
    vals <- x[non_na]
    if (!is.character(vals)) {
        vals <- as.character(vals)
    }
    non_na[grepl("[^\\x01-\\x7f]", vals, perl = TRUE)]
}

# Predicate checking whether any non-NA element contains a non-ASCII character.
conv__has_non_ascii <- function(x) {
    length(conv__which_non_ascii(x)) > 0L
}

# Replace non-ASCII names in one DeST table with deterministic pure-ASCII
# identifiers (`DeST <prefix> <id>`) reserved against existing ASCII names.
# Using a distinct "DeST " prefix avoids collisions with `<prefix> <k>` names
# produced later by conv__fill_missing_names() and conv__deduplicate_names(),
# and leaves pure-ASCII, NULL, and '.' rows untouched.
conv__sanitize_non_ascii_names <- function(dest, table, input) {
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_id <- as.character(DBI::dbQuoteIdentifier(dest, input[["id"]]))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    rows <- DBI::dbGetQuery(
        dest,
        sprintf(
            "SELECT rowid AS _ROWID, %s AS _ID, %s AS _NAME FROM %s",
            q_id,
            q_name,
            q_table
        )
    )
    bad <- conv__which_non_ascii(rows[["_NAME"]])
    if (length(bad) == 0L) {
        return(invisible(NULL))
    }

    ids_chr <- as.character(rows[["_ID"]][bad])
    bad_id <- is.na(ids_chr) |
        !nzchar(ids_chr) |
        grepl("[^\\x01-\\x7f]", ids_chr, perl = TRUE)
    if (any(bad_id)) {
        ids_chr[bad_id] <- as.character(rows[["_ROWID"]][bad[bad_id]])
    }
    candidates <- sprintf("DeST %s %s", input[["prefix"]], ids_chr)
    existing_ascii <- as.character(rows[["_NAME"]][-bad])
    replacements <- reserve_unique_names(candidates, existing = existing_ascii)

    DBI::dbExecute(
        dest,
        sprintf("UPDATE %s SET %s = ? WHERE rowid = ?", q_table, q_name),
        params = list(replacements, rows[["_ROWID"]][bad])
    )
    invisible(NULL)
}

# Sanitize non-ASCII ROOM_RELATION.NAME values without filling NULL or '.'
# placeholders, so unnamed relations continue deriving room-based ventilation
# and mixing names from already-normalized ASCII ROOM.NAME values.
conv__sanitize_room_relation_names <- function(dest) {
    if (
        !db__table_exists(dest, "ROOM_RELATION") ||
            !db_has_fields(dest, "ROOM_RELATION", c("ID", "NAME"))
    ) {
        return(invisible(NULL))
    }
    conv__sanitize_non_ascii_names(
        dest,
        "ROOM_RELATION",
        c(id = "ID", name = "NAME", prefix = "Room Relation")
    )
}

#' Update NAME column in DeST tables
#'
#' @details
#' In EnergyPlus, object names have to be unique in the scope of their belonging
#' class. However, in DeST, 'NAME' column is likely empty or '.' for most table.
#' This function can be called before actual conversion starts to update the
#' values in 'NAME' column and make sure they follow EnergyPlus requirements.
#'
#' The updating process consists of three steps (plus optional ASCII
#' sanitization for EnergyPlus <= 9.0.1 targets):
#'
#' 1. Fill empty name column with a prefix if the name is empty or '.'. The
#'    prefix is based on the table name.
#' 2. When `ascii_only = TRUE`, replace non-ASCII names with deterministic
#'    pure-ASCII identifiers (`DeST <prefix> <id>`) so all downstream converters
#'    and EMS references emit consistent ASCII names without post-commit
#'    renaming.
#' 3. Add contextual parent prefixes for dependent tables (such as building
#'    prefixes on rooms/storeys and room prefixes on surfaces).
#' 4. Add suffix to the names if there are duplicated names.
#'
#' @param dest \[DBIConnection\] A SQLite database connection to the DeST model.
#'
#' @param tables \[character\] Vector of table names to update. If `NULL`, which
#'       is the default, all tables will be updated.
#'
#' @param ascii_only \[logical\] When `TRUE`, replace non-ASCII names in source
#'       tables with deterministic pure-ASCII identifiers for EnergyPlus
#'       <= 9.0.1 targets. Default is `FALSE`.
#'
#' @return \[DBIConnection\] The same database connection object.
#'
#' @keywords internal
conv__update_names <- function(dest, tables = NULL, ascii_only = FALSE) {
    checkmate::assert_flag(ascii_only)
    existing_tables <- db_list_tables(dest)
    sanitize_room_relation <- FALSE
    if (isTRUE(ascii_only)) {
        if (is.null(tables)) {
            sanitize_room_relation <- "ROOM_RELATION" %in% existing_tables
        } else if (is_character(tables) && "ROOM_RELATION" %in% tables) {
            sanitize_room_relation <- "ROOM_RELATION" %in% existing_tables
            tables <- setdiff(tables, "ROOM_RELATION")
        }
    }

    tables <- if (is.character(tables) && length(tables) == 0L) {
        list()
    } else {
        conv__resolve_name_tables(dest, tables, existing_tables)
    }
    if (length(tables) == 0L && !sanitize_room_relation) {
        message("No matched table name found. Skip.")
        return(dest)
    }

    # Wrap all name updates in a single transaction instead of one commit per
    # table, and reuse existing_tables and multi_building across tables.
    multi_building <- NULL
    DBI::dbWithTransaction(dest, {
        for (i in seq_along(tables)) {
            table <- names(tables)[[i]]
            input <- tables[[i]]

            if (
                !table %in% existing_tables ||
                    !db_has_fields(
                        dest,
                        table,
                        c(input[["id"]], input[["name"]])
                    )
            ) {
                next
            }
            quoted <- as.character(DBI::dbQuoteIdentifier(dest, table))
            # For static SYS_* catalog tables and SCHEDULE_YEAR, inspect only
            # the name column first so clean tables avoid full-table UPDATE
            # scans and ROW_NUMBER() window sorts, while prefixed opaque
            # construction tables still receive their enclosure-kind prefixes
            # and skip ROW_NUMBER() when names are already unique and complete.
            if (table == "SCHEDULE_YEAR" || startsWith(table, "SYS_")) {
                q_name <- as.character(DBI::dbQuoteIdentifier(
                    dest,
                    input[["name"]]
                ))
                names_col <- DBI::dbGetQuery(
                    dest,
                    sprintf("SELECT %s FROM %s", q_name, quoted)
                )[[1L]]
                if (length(names_col) == 0L) {
                    next
                }
                has_prefix <- table %in% names(CONV_CONSTRUCTION_NAME_PREFIXES)
                has_na <- anyNA(names_col)
                names_chr <- if (is.character(names_col)) {
                    names_col
                } else {
                    as.character(names_col)
                }
                has_missing <- has_na || collapse::anyv(names_chr, ".")
                has_dups <- collapse::any_duplicated(names_chr)
                has_non_ascii <- isTRUE(ascii_only) &&
                    conv__has_non_ascii(names_chr)
                if (
                    !has_prefix &&
                        !has_missing &&
                        !has_dups &&
                        !has_non_ascii
                ) {
                    next
                }
                if (has_missing) {
                    conv__fill_missing_names(dest, table, input)
                }
                if (has_non_ascii) {
                    conv__sanitize_non_ascii_names(dest, table, input)
                }
                if (has_prefix) {
                    conv__prefix_construction_names(dest, table, input)
                }
                if (has_missing || has_dups) {
                    conv__deduplicate_names(dest, table, input)
                }
                next
            }

            has_rows <- nrow(DBI::dbGetQuery(
                dest,
                paste0("SELECT 1 FROM ", quoted, " LIMIT 1")
            )) >
                0L
            if (!has_rows) {
                next
            }

            conv__fill_missing_names(dest, table, input)

            if (isTRUE(ascii_only)) {
                conv__sanitize_non_ascii_names(dest, table, input)
            }

            if (is.null(multi_building) && table %in% c("ROOM", "STOREY")) {
                multi_building <- "BUILDING" %in%
                    existing_tables &&
                    conv__has_multiple_rows(dest, "BUILDING")
            }
            conv__prefix_contextual_names(
                dest,
                table,
                input,
                multi_building = multi_building
            )

            # Guard against isolated single-table updates where a parent table
            # (BUILDING, ROOM, OUTSIDE, GROUND, or SHADING) was not included in
            # `tables` and contributed a non-ASCII prefix during step 3.
            if (
                isTRUE(ascii_only) && table %in% c("ROOM", "STOREY", "SURFACE")
            ) {
                conv__sanitize_non_ascii_names(dest, table, input)
            }

            conv__deduplicate_names(dest, table, input)
        }

        if (sanitize_room_relation) {
            conv__sanitize_room_relation_names(dest)
        }
    })

    dest
}
