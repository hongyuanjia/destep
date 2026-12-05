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

# Register data.table and eplusr NSE symbols still referenced across converter modules.
utils::globalVariables(c(
    ".",
    ".BY",
    ".SD",
    ":=",
    "J",
    "ACTIVE",
    "ACTIVITY_LEVEL",
    "ACTIVITY_SCHEDULE_NAME",
    "LENGTH",
    "MATERIAL_NAME",
    "NAME",
    "ORIGINAL_NAME",
    "OUTPUT_ID",
    "PART",
    "PART_COUNT"
))
