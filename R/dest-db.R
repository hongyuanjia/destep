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
    cache$db_tables <- db__list_tables_uncached(dest)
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

# Query all visible table/view names across main, temp, and any attached SQLite
# schemas (such as read-only `src` in working-copy overlays) because RSQLite's
# DBI::dbListTables() only inspects main and temp.
db__list_tables_uncached <- function(dest) {
    tables <- DBI::dbListTables(dest)
    if (!inherits(dest, "SQLiteConnection")) {
        return(tables)
    }
    dbs <- DBI::dbGetQuery(dest, "PRAGMA database_list")$name
    attached <- setdiff(dbs, c("main", "temp"))
    if (length(attached) == 0L) {
        return(tables)
    }
    extra <- vector("list", length(attached))
    for (i in seq_along(attached)) {
        schema <- as.character(DBI::dbQuoteIdentifier(dest, attached[[i]]))
        extra[[i]] <- DBI::dbGetQuery(
            dest,
            paste0(
                "SELECT name FROM ",
                schema,
                ".sqlite_master WHERE type IN ('table', 'view') ",
                "AND name NOT LIKE 'sqlite_%'"
            )
        )$name
    }
    collapse::funique(c(tables, un_list(extra)))
}

# Return database table names, reusing the active per-conversion cache when
# available so repeated schema checks avoid redundant SQLite metadata queries.
db_list_tables <- function(dest) {
    cache <- conv__cache_env(dest)
    if (!is.null(cache)) {
        return(cache$db_tables)
    }
    db__list_tables_uncached(dest)
}

# Check whether a table exists in any visible schema of a DeST connection
# (main, temp, or attached read-only source), using the active cache if present.
db__table_exists <- function(dest, table) {
    is_string(table) && nzchar(table) && table %in% db_list_tables(dest)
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
    if (!is.null(cache) && is_string(table) && nzchar(table)) {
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
    if (!db__table_exists(dest, table)) {
        return(FALSE)
    }
    query_has_rows(dest, table)
}

# Read one lightweight DeST source table once per active conversion, returning
# a read-only cached data.table snapshot. Also populates the active db_has_rows
# cache so subsequent existence checks avoid extra SQL roundtrips. Callers must
# NOT mutate the returned data.table in place without calling data.table::copy().
db__read_table_cached <- function(dest, table) {
    checkmate::assert_class(dest, "DBIConnection")
    checkmate::assert_string(table, min.chars = 1L)
    conv__cache_get(dest, paste0("source_table:", table), function() {
        if (!db__table_exists(dest, table)) {
            return(data.table::data.table())
        }
        quoted <- as.character(DBI::dbQuoteIdentifier(dest, table))
        out <- data.table::setDT(DBI::dbGetQuery(
            dest,
            paste0("SELECT * FROM ", quoted)
        ))
        cache <- conv__cache_env(dest)
        if (!is.null(cache)) {
            assign(table, nrow(out) > 0L, envir = cache$db_has_rows)
        }
        out
    })
}

# Match join keys with SQL LEFT JOIN NULL semantics: missing keys in `x` never
# match missing keys in `table`, while non-missing keys use fast C hashing.
db__match_key <- function(x, table) {
    if (length(x) == 0L) {
        return(integer())
    }
    if (length(table) == 0L) {
        return(rep.int(NA_integer_, length(x)))
    }
    idx <- collapse::fmatch(x, table)
    if (anyNA(x)) {
        idx[collapse::whichNA(x)] <- NA_integer_
    }
    idx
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
db_assert_schema <- function(
    dest,
    required,
    context = NULL,
    class = "destep_invalid_source_schema"
) {
    tables <- db_list_tables(dest)
    req_names <- names(required)
    issues <- character(length(req_names))
    n_issues <- 0L
    for (table in req_names) {
        if (!table %in% tables) {
            n_issues <- n_issues + 1L
            issues[[n_issues]] <- sprintf("%s table is missing", table)
            next
        }
        fields <- required[[table]]
        if (length(fields) > 0L) {
            missing <- setdiff(fields, db_list_fields(dest, table))
            if (length(missing) > 0L) {
                n_issues <- n_issues + 1L
                issues[[n_issues]] <- sprintf(
                    "%s is missing required field(s): %s",
                    table,
                    paste(missing, collapse = ", ")
                )
            }
        }
    }
    if (n_issues > 0L) {
        detail <- paste(issues[seq_len(n_issues)], collapse = "; ")
        msg <- if (is.null(context) || !nzchar(context)) {
            detail
        } else {
            paste0(context, ": ", detail)
        }
        abort(
            msg,
            class = if (is.null(class)) {
                "destep_invalid_source_schema"
            } else {
                class
            }
        )
    }
    invisible(TRUE)
}

# Build a SQLite read-only URI (`file:...?mode=ro`) with reserved URI characters
# percent-encoded so ATTACH DATABASE enforces disk immutability even on paths
# containing spaces, '#', '?', '%', or Windows drive letters.
db__sqlite_ro_uri <- function(path) {
    norm <- normalizePath(path, winslash = "/", mustWork = TRUE)
    norm <- gsub("%", "%25", norm, fixed = TRUE)
    norm <- gsub("#", "%23", norm, fixed = TRUE)
    norm <- gsub("?", "%3F", norm, fixed = TRUE)
    if (grepl("^[A-Za-z]:/", norm)) {
        paste0("file:///", norm, "?mode=ro")
    } else {
        paste0("file:", norm, "?mode=ro")
    }
}

# Create a :memory: SQLite working copy that attaches a disk SQLite database
# read-only as `src` and materializes TEMP tables only for existing
# `mutable_tables`. Unqualified SELECT/JOIN queries resolve `temp` ahead of
# `src`, while read-only BLOB tables and dead freelist pages stay untouched on
# disk and uncopied in RAM.
db__create_attach_working_copy <- function(path, mutable_tables) {
    work_conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    succeeded <- FALSE
    on.exit(
        {
            if (!succeeded && DBI::dbIsValid(work_conn)) {
                DBI::dbDisconnect(work_conn)
            }
        },
        add = TRUE
    )

    uri <- db__sqlite_ro_uri(path)
    DBI::dbExecute(
        work_conn,
        paste0(
            "ATTACH DATABASE ",
            DBI::dbQuoteString(work_conn, uri),
            " AS src"
        )
    )

    mutable_tables <- collapse::funique(mutable_tables)
    if (length(mutable_tables) > 0L) {
        src_tables <- DBI::dbGetQuery(
            work_conn,
            paste0(
                "SELECT name FROM src.sqlite_master ",
                "WHERE type IN ('table', 'view') ",
                "AND name NOT LIKE 'sqlite_%'"
            )
        )$name
        to_copy <- intersect(mutable_tables, src_tables)
        if (length(to_copy) > 0L) {
            DBI::dbWithTransaction(work_conn, {
                for (tbl in to_copy) {
                    q_tbl <- as.character(DBI::dbQuoteIdentifier(
                        work_conn,
                        tbl
                    ))
                    DBI::dbExecute(
                        work_conn,
                        paste0(
                            "CREATE TEMP TABLE ",
                            q_tbl,
                            " AS SELECT * FROM src.",
                            q_tbl
                        )
                    )
                }
            })
        }
    }

    succeeded <- TRUE
    work_conn
}

# Clone an existing SQLite connection into a fresh :memory: database while
# ensuring no handle leaks if copying fails.
db__create_copied_working_copy <- function(conn) {
    work_conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    succeeded <- FALSE
    on.exit(
        {
            if (!succeeded && DBI::dbIsValid(work_conn)) {
                DBI::dbDisconnect(work_conn)
            }
        },
        add = TRUE
    )
    RSQLite::sqliteCopyDatabase(conn, work_conn)
    succeeded <- TRUE
    work_conn
}

# Validate that a non-Access source path is a readable regular file beginning
# with the 16-byte SQLite 3 magic header ("SQLite format 3\000"), rejecting
# directories, empty files, unreadable paths, and non-SQLite formats upfront
# before DBI::dbConnect() defers format errors to downstream SQL queries.
db__validate_sqlite_file <- function(path) {
    if (dir.exists(path) || isTRUE(file.info(path)$isdir)) {
        abort(
            sprintf(
                "DeST database path is a directory, not a SQLite file: %s",
                path
            ),
            class = "destep_invalid_source_format"
        )
    }
    if (file.access(path, mode = 4L) != 0L) {
        abort(
            sprintf("SQLite database file is not readable: %s", path),
            class = "destep_invalid_source_format"
        )
    }

    sqlite_magic <- c(charToRaw("SQLite format 3"), as.raw(0x00))
    header <- tryCatch(
        readBin(path, what = "raw", n = length(sqlite_magic)),
        error = function(e) {
            abort(
                sprintf(
                    "Failed to read SQLite database header from '%s': %s",
                    path,
                    conditionMessage(e)
                ),
                class = "destep_invalid_source_format"
            )
        }
    )

    if (!identical(header, sqlite_magic)) {
        abort(
            sprintf("DeST database is not a valid SQLite 3 file: %s", path),
            class = "destep_invalid_source_format"
        )
    }
    invisible(TRUE)
}

# Open a DeST database source from an existing DBI connection, a SQLite path,
# or an Access (.accdb/.mdb) path. Optional `tables` scopes Access ingestion to
# the intersection of requested and existing tables so callers that only need a
# subset (such as to_epw() or to_idf()) skip exporting unrelated tables.
# `verbose` is forwarded to Access ingestion so callers control progress output.
# Returns list(conn, own, ephemeral, path, source_type) so callers manage
# connection lifetime and working-copy strategy without guessing provenance.
db_open_source <- function(
    path,
    tables = NULL,
    verbose = FALSE
) {
    assert_arg(checkmate::check_flag(verbose), "verbose")

    if (!is.null(tables)) {
        if (
            !is_character(tables) ||
                length(tables) == 0L ||
                any(!nzchar(tables))
        ) {
            abort(
                "`tables` must be NULL or a non-empty character vector without missing or empty names.",
                class = "destep_invalid_table_names"
            )
        }
        tables <- collapse::funique(tables)
    }

    if (inherits(path, "DBIConnection")) {
        if (!DBI::dbIsValid(path)) {
            abort(
                "`dest` is not a valid DBI connection.",
                class = "destep_invalid_source_connection"
            )
        }
        return(list(
            conn = path,
            own = FALSE,
            ephemeral = FALSE,
            path = NULL,
            source_type = "connection"
        ))
    }

    if (!is_string(path) || !nzchar(path)) {
        abort(
            "`dest` must be a DBI connection or a path to a DeST database.",
            class = "destep_invalid_source"
        )
    }

    if (!file.exists(path)) {
        abort(
            paste0("DeST database does not exist: ", path),
            class = "destep_source_file_not_found"
        )
    }
    if (dir.exists(path)) {
        abort(
            sprintf("DeST database path is a directory, not a file: %s", path),
            class = "destep_invalid_source_format"
        )
    }

    ext <- tolower(tools::file_ext(path))
    is_access <- ext %in% c("accdb", "mdb")
    if (is_access) {
        conn <- read__dest_tables(
            path,
            tables = tables,
            sqlite = ":memory:",
            verbose = verbose,
            allow_missing = !is.null(tables)
        )
        return(list(
            conn = conn,
            own = TRUE,
            ephemeral = TRUE,
            path = NULL,
            source_type = "access"
        ))
    }

    db__validate_sqlite_file(path)

    list(
        conn = DBI::dbConnect(RSQLite::SQLite(), path),
        own = TRUE,
        ephemeral = FALSE,
        path = normalizePath(path, winslash = "/", mustWork = TRUE),
        source_type = "sqlite"
    )
}

# Prepare an isolated mutable working copy from an opened DeST source:
# - copy = FALSE: mutate source$conn directly (`own = FALSE`, `strategy = "direct"`).
# - copy = TRUE on an owned ephemeral :memory: DB (from Access ingest): reuse
#   directly with zero copy (`own = FALSE`, `strategy = "zero_copy"`).
# - copy = TRUE on a file-backed SQLite source with explicit `mutable_tables`:
#   attach the source file read-only and copy only existing `mutable_tables`
#   into TEMP tables (`own = TRUE`, `strategy = "attach_temp"`).
# - copy = TRUE on a caller-owned DBIConnection (or unspecified `mutable_tables`):
#   clone with RSQLite::sqliteCopyDatabase() (`own = TRUE`, `strategy = "sqlite_copy"`).
db__prepare_working_copy <- function(
    source,
    copy = TRUE,
    mutable_tables = NULL
) {
    if (!is_flag(copy)) {
        abort(
            "`copy` must be a single logical value of TRUE or FALSE.",
            class = "destep_invalid_argument"
        )
    }
    if (!is.null(mutable_tables)) {
        if (!is_character(mutable_tables) || any(!nzchar(mutable_tables))) {
            abort(
                "`mutable_tables` must be NULL or a character vector without missing or empty names.",
                class = "destep_invalid_table_names"
            )
        }
    }

    if (inherits(source, "DBIConnection")) {
        source <- list(
            conn = source,
            own = FALSE,
            ephemeral = FALSE,
            path = NULL,
            source_type = "connection"
        )
    }
    if (!is.list(source) || !inherits(source$conn, "DBIConnection")) {
        abort(
            "`source` must be a valid DBI connection or a source descriptor returned by db_open_source().",
            class = "destep_invalid_source"
        )
    }
    if (!DBI::dbIsValid(source$conn)) {
        abort(
            "`source$conn` is not a valid DBI connection.",
            class = "destep_invalid_source_connection"
        )
    }

    if (!copy) {
        return(list(conn = source$conn, own = FALSE, strategy = "direct"))
    }
    if (isTRUE(source$own) && isTRUE(source$ephemeral)) {
        return(list(conn = source$conn, own = FALSE, strategy = "zero_copy"))
    }
    if (
        isTRUE(source$own) &&
            is_string(source$path) &&
            nzchar(source$path) &&
            !is.null(mutable_tables)
    ) {
        work_conn <- db__create_attach_working_copy(
            source$path,
            mutable_tables
        )
        return(list(conn = work_conn, own = TRUE, strategy = "attach_temp"))
    }

    work_conn <- db__create_copied_working_copy(source$conn)
    list(conn = work_conn, own = TRUE, strategy = "sqlite_copy")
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
