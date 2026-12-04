is_scalar <- function(x) {
    length(x) == 1L
}

is_integerish <- function(x) {
    (is.integer(x) || (is.double(x) && all(x %% 1 == 0))) && !anyNA(x)
}

is_character <- function(x) {
    is.character(x) && !anyNA(x)
}

is_string <- function(x) {
    is_scalar(x) && is_character(x)
}

is_flag <- function(x) {
    is_scalar(x) && is.logical(x) && !is.na(x)
}

# Return database table names, reusing the active per-conversion cache when
# available so repeated schema checks avoid redundant SQLite metadata queries.
db_list_tables <- function(dest) {
    cache <- conv__cache_env(dest)
    if (!is.null(cache)) {
        return(cache$db_tables)
    }
    DBI::dbListTables(dest)
}

# Return column names for one DeST table, caching per table during an active
# read-only conversion pass.
db_list_fields <- function(dest, table) {
    cache <- conv__cache_env(dest)
    if (is.null(cache) || !nzchar(table)) {
        return(DBI::dbListFields(dest, table))
    }
    if (exists(table, envir = cache$db_fields, inherits = FALSE)) {
        return(get(table, envir = cache$db_fields, inherits = FALSE))
    }
    fields <- DBI::dbListFields(dest, table)
    assign(table, fields, envir = cache$db_fields)
    fields
}

# Test whether a DeST table exists and contains at least one row without
# exposing SQL identifier construction to individual converters.
db_has_rows <- function(dest, table) {
    cache <- conv__cache_env(dest)
    if (!is.null(cache) && nzchar(table)) {
        if (exists(table, envir = cache$db_has_rows, inherits = FALSE)) {
            return(get(table, envir = cache$db_has_rows, inherits = FALSE))
        }
        if (!table %in% cache$db_tables) {
            assign(table, FALSE, envir = cache$db_has_rows)
            return(FALSE)
        }
        quoted <- as.character(DBI::dbQuoteIdentifier(dest, table))
        has_rows <- if (inherits(dest, "SQLiteConnection")) {
            nrow(DBI::dbGetQuery(
                dest,
                paste0("SELECT 1 FROM ", quoted, " LIMIT 1")
            )) >
                0L
        } else {
            DBI::dbGetQuery(
                dest,
                paste0("SELECT COUNT(*) AS N FROM ", quoted)
            )$N[[1L]] >
                0L
        }
        assign(table, has_rows, envir = cache$db_has_rows)
        return(has_rows)
    }
    if (!table %in% DBI::dbListTables(dest)) {
        return(FALSE)
    }
    quoted <- as.character(DBI::dbQuoteIdentifier(dest, table))
    if (inherits(dest, "SQLiteConnection")) {
        nrow(DBI::dbGetQuery(
            dest,
            paste0("SELECT 1 FROM ", quoted, " LIMIT 1")
        )) >
            0L
    } else {
        DBI::dbGetQuery(
            dest,
            paste0("SELECT COUNT(*) AS N FROM ", quoted)
        )$N[[1L]] >
            0L
    }
}

# Check optional DeST schema fields before a converter builds dependent SQL.
db_has_fields <- function(dest, table, fields) {
    all(fields %in% db_list_fields(dest, table))
}

# Normalize driver-dependent numeric column types in place for data.table
# conversion pipelines.
dt_force_numeric <- function(dt, cols) {
    for (col in cols) {
        data.table::set(dt, NULL, col, as.numeric(dt[[col]]))
    }
    invisible(dt)
}

# Show a bounded sample of integer identifiers so validation errors remain
# useful without becoming unreadably long.
fmt_integer_sample <- function(x, n = 10L) {
    x <- sort(unique(as.integer(x)))
    out <- paste(utils::head(x, n), collapse = ", ")
    if (length(x) > n) {
        out <- paste0(out, ", ...")
    }
    out
}

# Reject duplicate EnergyPlus object names before object assembly obscures the
# originating DeST records.
assert_unique_name <- function(names, type) {
    if (anyDuplicated(names)) {
        stop(sprintf(
            "Duplicated %s names found: [%s]. This should already be handled when updating the names.",
            type,
            paste(unique(names[duplicated(names)]), collapse = ", ")
        ))
    }
}

# Add stable ordinal suffixes to repeated names while preserving input order.
make_unique_name <- function(name) {
    spl_name <- collapse::gsplit(name, name)
    spl_name <- .mapply(
        function(name, len) {
            if (len == 1L) name else sprintf("%s (%d)", name, seq_len(len))
        },
        list(name = spl_name, len = collapse::vlengths(spl_name)),
        NULL
    )
    collapse::greorder(un_list(spl_name), name)
}

# Flatten list values with package-wide defaults that avoid accidental names.
un_list <- function(lst, recursive = FALSE, use.names = FALSE) {
    unlist(lst, recursive = recursive, use.names = use.names)
}

abort <- function(message, class = NULL, call = NULL, ...) {
    ori <- getOption("warning.length")
    options(warning.length = 8170L)
    on.exit(options(warning.length = ori), add = TRUE)

    stop(errorCondition(message, ..., class = class, call = call))
}

warn <- function(message, class = NULL, call = NULL, ...) {
    ori <- getOption("warning.length")
    options(warning.length = 8170L)
    on.exit(options(warning.length = ori), add = TRUE)

    warning(warningCondition(message, ..., class = class, call = call))
}

# Register data.table NSE symbols and column names used across converter modules.
utils::globalVariables(c(
    ".",
    ".BY",
    ".N",
    ".SD",
    ":=",
    "J",
    "..dimensions",
    "ACTIVE",
    "ACTIVITY_LEVEL",
    "ACTIVITY_SCHEDULE_NAME",
    "AREA",
    "BASE_CONSTRUCTION",
    "BOUNDARY",
    "BOUNDARY_OBJECT",
    "COEFFICIENT",
    "CONSTRUCTION",
    "DATA",
    "DEG",
    "DEGL",
    "DEGR",
    "DETAILED_CONSTRUCTION_ID",
    "FALLBACK_REASON",
    "ID",
    "INSIDE_CONVECTION_COEFFICIENT",
    "INSIDE_SOLAR_ABSORPTANCE",
    "INSIDE_THERMAL_ABSORPTANCE",
    "INTERZONE",
    "IS_AC_ROOM",
    "K",
    "KIND",
    "LAYER_NO",
    "LENGTH",
    "LIGHT_TRANS_RATIO",
    "MATERIAL_ID",
    "MATERIAL_NAME",
    "MIN_REQUIRE_FRESH_AIR",
    "N",
    "NAME",
    "Name",
    "ONE_FACE_AREA",
    "ORIGINAL_NAME",
    "OUTPUT_ID",
    "OUTPUT_PART_ID",
    "OUTSIDE_CONVECTION_COEFFICIENT",
    "OUTSIDE_SOLAR_ABSORPTANCE",
    "OUTSIDE_THERMAL_ABSORPTANCE",
    "PART",
    "PART_COUNT",
    "PIECE",
    "PLANE",
    "POINT_NO",
    "POINT_X",
    "POINT_Y",
    "POINT_Z",
    "PRESERVE_BASE_NAME",
    "ROOM",
    "ROOM_NAME",
    "SC",
    "SCHEDULE_ID",
    "SHGC",
    "SIDE",
    "SIDE1_AZIMUTH",
    "SIDE1_CONVECTION_COEFFICIENT",
    "SIDE1_SOLAR_ABSORPTANCE",
    "SIDE1_SURFACE_ID",
    "SIDE1_SURFACE_NAME",
    "SIDE1_SURFACE_TYPE",
    "SIDE1_THERMAL_ABSORPTANCE",
    "SIDE1_TILT",
    "SIDE2_AZIMUTH",
    "SIDE2_CONVECTION_COEFFICIENT",
    "SIDE2_SOLAR_ABSORPTANCE",
    "SIDE2_SURFACE_ID",
    "SIDE2_SURFACE_NAME",
    "SIDE2_SURFACE_TYPE",
    "SIDE2_THERMAL_ABSORPTANCE",
    "SIDE2_TILT",
    "SIMPLE_GLAZING_NAME",
    "STOREY_MULTIPLIER",
    "SUBPART",
    "SURFACE_NAME",
    "TYPE",
    "TYPE_CONSTRUCTION_NAME",
    "TYPE_DATA_VALID",
    "TYPE_ID",
    "TYPE_NAME",
    "TYPE_RECORD_FOUND",
    "WINDOW_ID",
    "WINDOW_NAME",
    "Zone Name",
    "i.BASE_CONSTRUCTION",
    "i.CONSTRUCTION",
    "i.INSIDE_SOLAR_ABSORPTANCE",
    "i.INSIDE_THERMAL_ABSORPTANCE",
    "i.OUTSIDE_SOLAR_ABSORPTANCE",
    "i.OUTSIDE_THERMAL_ABSORPTANCE",
    "id",
    "maximum_air_changes_per_hour",
    "maximum_supply_flow_m3_s",
    "minimum_air_changes_per_hour",
    "minimum_supply_flow_m3_s",
    "name",
    "source_minimum_supply_flow_m3_s",
    "volume_m3",
    "zone_name"
))
