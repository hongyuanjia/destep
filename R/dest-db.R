# DeST Source-DB & Conversion-Cache module.
# Sits above pure leaf utilities (R/utils.R), shared constants
# (R/dest-constants.R), and Access ingestion (R/read.R) to centralize:
# - Per-conversion cache lifecycle keyed by active DBIConnection pointer
# - Cached DeST schema/metadata inspection and validation
# - Source database opening across DBI connections, SQLite files, and Access files
# - Shared DeST SQL fragment builders

# Package-private registry mapping active DBIConnection pointer identities to
# per-conversion cache environments. Keeping state keyed by external pointer
# avoids mutating S4 connection objects while isolating concurrent or repeated
# conversions.
.conv_cache_registry <- new.env(parent = emptyenv())

# Return a stable registry key for an S4 database connection with an external
# pointer slot, or NULL when caching cannot be keyed safely.
conv__cache_key <- function(dest) {
    if (isS4(dest)) {
        ptr <- attr(dest, "ptr", exact = TRUE)
        if (typeof(ptr) == "externalptr") {
            return(format(ptr))
        }
    }
    NULL
}

# Return the active per-conversion cache environment for a connection, or NULL
# when called outside a managed to_idf() run (e.g., standalone unit tests).
conv__cache_env <- function(dest) {
    key <- conv__cache_key(dest)
    if (is.null(key)) {
        return(NULL)
    }
    .conv_cache_registry[[key]]
}

# Initialize a fresh per-conversion cache environment for a read-only database
# snapshot. Must be called only after tmpdb mutations have completed.
conv__cache_init <- function(dest) {
    key <- conv__cache_key(dest)
    if (is.null(key)) {
        return(invisible(NULL))
    }
    cache <- new.env(parent = emptyenv())
    cache$db_tables <- DBI::dbListTables(dest)
    cache$db_fields <- new.env(parent = emptyenv())
    cache$db_has_rows <- new.env(parent = emptyenv())
    .conv_cache_registry[[key]] <- cache
    invisible(cache)
}

# Remove the per-conversion cache associated with a database connection.
conv__cache_clear <- function(dest) {
    key <- conv__cache_key(dest)
    if (
        !is.null(key) &&
            exists(key, envir = .conv_cache_registry, inherits = FALSE)
    ) {
        rm(list = key, envir = .conv_cache_registry)
    }
    invisible(NULL)
}

# Retrieve or compute a cached value for the active conversion. Falls back to
# calling compute() directly when no conversion cache is active so standalone
# unit tests work without signature changes.
conv__cache_get <- function(dest, key, compute) {
    cache <- conv__cache_env(dest)
    if (is.null(cache)) {
        return(compute())
    }
    if (exists(key, envir = cache, inherits = FALSE)) {
        return(get(key, envir = cache, inherits = FALSE))
    }
    value <- compute()
    assign(key, value, envir = cache)
    value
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
    query_has_rows <- function(conn, tbl) {
        quoted <- as.character(DBI::dbQuoteIdentifier(conn, tbl))
        if (inherits(conn, "SQLiteConnection")) {
            nrow(DBI::dbGetQuery(
                conn,
                paste0("SELECT 1 FROM ", quoted, " LIMIT 1")
            )) >
                0L
        } else {
            DBI::dbGetQuery(
                conn,
                paste0("SELECT COUNT(*) AS N FROM ", quoted)
            )$N[[1L]] >
                0L
        }
    }

    cache <- conv__cache_env(dest)
    if (!is.null(cache) && nzchar(table)) {
        if (exists(table, envir = cache$db_has_rows, inherits = FALSE)) {
            return(get(table, envir = cache$db_has_rows, inherits = FALSE))
        }
        if (!table %in% cache$db_tables) {
            assign(table, FALSE, envir = cache$db_has_rows)
            return(FALSE)
        }
        has_rows <- query_has_rows(dest, table)
        assign(table, has_rows, envir = cache$db_has_rows)
        return(has_rows)
    }
    if (!table %in% DBI::dbListTables(dest)) {
        return(FALSE)
    }
    query_has_rows(dest, table)
}

# Check optional DeST schema fields before a converter builds dependent SQL.
db_has_fields <- function(dest, table, fields) {
    all(fields %in% db_list_fields(dest, table))
}

# Check whether every table and required column in a named schema specification
# exists in the DeST connection, using the per-conversion metadata cache.
db_has_schema <- function(dest, required) {
    tables <- db_list_tables(dest)
    for (table in names(required)) {
        if (!table %in% tables) {
            return(FALSE)
        }
        fields <- required[[table]]
        if (length(fields) > 0L && !db_has_fields(dest, table, fields)) {
            return(FALSE)
        }
    }
    TRUE
}

# Validate that all required tables and columns exist in a DeST connection,
# aborting with a clear diagnostic naming missing tables or fields.
db_assert_schema <- function(dest, required, context = NULL, class = NULL) {
    tables <- db_list_tables(dest)
    issues <- character()
    for (table in names(required)) {
        if (!table %in% tables) {
            issues <- c(
                issues,
                sprintf("%s table is missing", table)
            )
            next
        }
        fields <- required[[table]]
        if (length(fields) > 0L) {
            missing <- setdiff(fields, db_list_fields(dest, table))
            if (length(missing) > 0L) {
                issues <- c(
                    issues,
                    sprintf(
                        "%s is missing required field(s): %s",
                        table,
                        paste(missing, collapse = ", ")
                    )
                )
            }
        }
    }
    if (length(issues) > 0L) {
        detail <- paste(issues, collapse = "; ")
        msg <- if (is.null(context) || !nzchar(context)) {
            detail
        } else {
            paste0(context, ": ", detail)
        }
        abort(msg, class = class)
    }
    invisible(TRUE)
}

# Open a DeST database source from an existing DBI connection, a SQLite path,
# or an Access (.accdb/.mdb) path. Returns list(conn, own) so callers only
# disconnect connections they opened.
db_open_source <- function(path, allow_access = TRUE, allow_sqlite = TRUE) {
    if (inherits(path, "DBIConnection")) {
        if (!DBI::dbIsValid(path)) {
            abort("`dest` is not a valid DBI connection.")
        }
        return(list(conn = path, own = FALSE))
    }

    if (!is_string(path)) {
        msg <- if (allow_access && allow_sqlite) {
            "`dest` must be a DBI connection or a path to a DeST database."
        } else if (allow_sqlite) {
            "`dest` must be a DBI connection or a path to a SQLite database."
        } else {
            "`dest` must be a DBI connection or a path to an Access database."
        }
        abort(msg)
    }

    ext <- tolower(tools::file_ext(path))
    is_access <- ext %in% c("accdb", "mdb")
    if (is_access) {
        if (!allow_access) {
            abort(paste(
                "`dest` must be a DBI connection or a SQLite database.",
                "Convert Access files with read_dest() first."
            ))
        }
        if (!file.exists(path)) {
            abort(paste0("DeST database does not exist: ", path))
        }
        return(list(conn = read_dest(path), own = TRUE))
    }

    if (!allow_sqlite) {
        abort("`dest` must be a DBI connection or a DeST Access database.")
    }
    if (!file.exists(path)) {
        prefix <- if (allow_access) {
            "DeST database does not exist: "
        } else {
            "SQLite database does not exist: "
        }
        abort(paste0(prefix, path))
    }

    list(conn = DBI::dbConnect(RSQLite::SQLite(), path), own = TRUE)
}

# Build the recurring PLANE -> GEOMETRY -> LOOP_POINT -> POINT join sequence
# (or GEOMETRY -> LOOP_POINT -> POINT when plane_col is NULL and geom_col is
# supplied directly) used by surface, subsurface, and shading geometry queries.
sql__plane_loop_points_joins <- function(
    plane_col = NULL,
    geom_col = NULL,
    join = "LEFT",
    plane_alias = "PL",
    geom_alias = "G",
    loop_alias = "L",
    point_alias = "P"
) {
    join <- match.arg(toupper(join), c("LEFT", "INNER"))
    joins <- character()
    if (!is.null(plane_col)) {
        joins <- c(
            joins,
            sprintf(
                "%s JOIN PLANE %s ON %s = %s.PLANE_ID",
                join,
                plane_alias,
                plane_col,
                plane_alias
            )
        )
        geom_lhs <- sprintf("%s.GEOMETRY", plane_alias)
    } else if (!is.null(geom_col)) {
        geom_lhs <- geom_col
    } else {
        abort("Either `plane_col` or `geom_col` must be supplied.")
    }
    joins <- c(
        joins,
        sprintf(
            "%s JOIN GEOMETRY %s ON %s = %s.GEOMETRY_ID",
            join,
            geom_alias,
            geom_lhs,
            geom_alias
        ),
        sprintf(
            "%s JOIN LOOP_POINT %s ON %s.BOUNDARY_LOOP_ID = %s.LOOP_ID",
            join,
            loop_alias,
            geom_alias,
            loop_alias
        ),
        sprintf(
            "%s JOIN POINT %s ON %s.POINT = %s.POINT_ID",
            join,
            point_alias,
            loop_alias,
            point_alias
        )
    )
    paste(joins, collapse = "\n")
}

# Build the recurring DEFAULT_SETTING filter predicate matching a DeST table,
# field, and setting type (defaulting to DEST_DEFAULT_SETTING_TYPE = 2).
sql__default_setting_on <- function(
    table_name,
    field_name,
    alias = "D",
    type = DEST_DEFAULT_SETTING_TYPE
) {
    prefix <- if (is.null(alias) || !nzchar(alias)) "" else paste0(alias, ".")
    sprintf(
        "%sTABLE_NAME = '%s' AND %sFIELD_NAME = '%s' AND %sTYPE = %d",
        prefix,
        table_name,
        prefix,
        field_name,
        prefix,
        as.integer(type)
    )
}

# Build the six-table opaque construction UNION across DeST's per-kind SYS_*
# construction tables (or their *_MATERIAL layer tables when material = TRUE).
sql__opaque_enclosure_union <- function(material = FALSE) {
    tables <- c(
        "SYS_OUTWALL",
        "SYS_INWALL",
        "SYS_ROOF",
        "SYS_GROUNDFLOOR",
        "SYS_MIDDLEFLOOR",
        "SYS_AIRFLOOR"
    )
    kinds <- c(
        DEST_ENCLOSURE_KIND$outwall,
        DEST_ENCLOSURE_KIND$inwall,
        DEST_ENCLOSURE_KIND$roof,
        DEST_ENCLOSURE_KIND$floor,
        DEST_ENCLOSURE_KIND$ground_floor,
        DEST_ENCLOSURE_KIND$air_floor
    )
    if (isTRUE(material)) {
        clauses <- sprintf(
            "SELECT STRUCT_ID, %d AS KIND, MATERIAL_ID, LAYER_NO, LENGTH FROM %s_MATERIAL",
            kinds,
            tables
        )
    } else {
        clauses <- sprintf(
            "SELECT STRUCT_ID, CNAME, %d AS KIND FROM %s",
            kinds,
            tables
        )
    }
    paste(clauses, collapse = "\nUNION\n")
}
