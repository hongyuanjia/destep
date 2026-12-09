# Normalize requested or discovered Access tables consistently across the ODBC
# and MDBTools backends, including exclusion of Microsoft system tables.
read__normalize_tables <- function(tables) {
    if (!is.character(tables) || anyNA(tables)) {
        abort(
            "'tables' should be a character vector with no missing values",
            "destep_invalid_table_names"
        )
    }

    tables <- setdiff(
        unique(tables),
        c(
            "MSysAccessStorage",
            "MSysAccessXML",
            "MSysACEs",
            "MSysComplexColumns",
            "MSysNavPaneGroupCategories",
            "MSysNavPaneGroups",
            "MSysNavPaneGroupToObjects",
            "MSysNavPaneObjectIDs",
            "MSysObjects",
            "MSysQueries",
            "MSysRelationships",
            "MSysResources"
        )
    )
    if (length(tables) == 0L) {
        abort("No tables to convert", "destep_no_tables_to_convert")
    }
    tables
}

# Own a target SQLite connection until conversion succeeds. On success the
# caller receives the live connection; on failure no unreachable handle leaks.
read__with_sqlite_target <- function(sqlite, convert) {
    conn <- DBI::dbConnect(RSQLite::SQLite(), sqlite)
    succeeded <- FALSE
    on.exit(
        {
            if (!succeeded && DBI::dbIsValid(conn)) {
                DBI::dbDisconnect(conn)
            }
        },
        add = TRUE
    )

    convert(conn)
    succeeded <- TRUE
    conn
}

#' Read tables from a DeST model and convert to SQLite
#'
#' @param accdb \[string\] Path to the DeST model file. Usually a Microsoft
#'       Access database file with `.accdb` extension.
#'
#' @param tables \[character\] Vector of table names to read from the DeST
#'        model. If `NULL`, which is the default, all tables will be read.
#'
#' @param sqlite \[string\] Path to the SQLite database file. If `:memory:`,
#'        which is the default, a temporary in-memory database will be created.
#'
#' @param verbose \[logical\] Whether to print information about the conversion
#'       process. Default is `FALSE`.
#'
#' @param drop \[logical\] Whether to drop tables in the SQLite database if
#'        they already exist. Default is `TRUE`.
#'
#' @return \[DBIConnection\] A SQLite database connection with all specified tables.
#'
#' @note Tables with the same name will be overwritten in the SQLite database.
#'
#' @details
#' The function converts a Microsoft Access database (`.accdb` or `.mdb`) to SQLite
#' using the following approach:
#'
#' 1. **Driver Selection**: The function tries to use ODBC drivers first:
#'    - On Windows: Primarily uses "`Microsoft Access Driver (*.mdb, *.accdb)`"
#'    - On macOS/Linux: Tries to find available drivers like "`MDBTools Driver`"
#'
#' 2. **Fallback Mechanism**: If ODBC connection fails, on non-Windows systems,
#'    the function falls back to using MDBTools command-line utilities
#'
#' 3. **Table Selection**:
#'    - If `tables = NULL`, all tables are read except for system tables (MSys*)
#'    - Otherwise, only the specified tables are processed
#'
#' 4. **Data Transfer**: For each table:
#'    - Optionally drops existing table in target SQLite database
#'    - Reads the entire table from Access
#'    - Writes the data to SQLite
#'
#' 5. **Schema Handling**:
#'    - Column names and data values are transferred to SQLite
#'    - SQLite column types are inferred from the imported data
#'    - Access-specific indexes, relationships, constraints, default values,
#'      queries, forms, reports, and macros are not preserved
#'
#' For systems without proper ODBC drivers (especially on macOS and Linux),
#' consider installing one of the following:
#' - `MDBTools`: Open-source utilities for reading Access databases
#' - Commercial drivers: `Actual Technologies` (macOS, read-only),
#'   `Easysoft ODBC-Access` (Linux/UNIX, read-write),
#'   `Devart ODBC Driver for Microsoft Access` (Windows/macOS/Linux, read-write),
#'   or `CData ODBC Driver for Microsoft Access` (Windows/macOS/Linux, read-write)
#'
#' @export
read_dest <- function(
    accdb,
    tables = NULL,
    sqlite = ":memory:",
    verbose = FALSE,
    drop = TRUE
) {
    read__dest_tables(
        accdb = accdb,
        tables = tables,
        sqlite = sqlite,
        verbose = verbose,
        drop = drop,
        allow_missing = FALSE
    )
}

# Shared Access-to-SQLite ingestion entry point used by read_dest() and
# db_open_source(). When allow_missing = TRUE, requested tables are intersected
# with tables actually present in the Access database so declarative caller
# scopes tolerate absent optional tables while still failing if none match.
read__dest_tables <- function(
    accdb,
    tables = NULL,
    sqlite = ":memory:",
    verbose = FALSE,
    drop = TRUE,
    allow_missing = FALSE
) {
    # TODO: support DBIConnection input
    if (!is_string(accdb)) {
        abort(
            "'accdb' should be a single file path string",
            "destep_invalid_accdb_path"
        )
    }

    # make sure that the file exists before attempting to connect
    if (!file.exists(accdb)) {
        abort(
            sprintf("Input 'accdb' file '%s' did not exist", accdb),
            "destep_accdb_file_not_found"
        )
    }

    if (!is.null(tables) && !is_character(tables)) {
        abort(
            "'tables' should be a character vector",
            "destep_invalid_argument"
        )
    }

    if (!is_flag(drop)) {
        abort(
            "'drop' should be a single logical value of 'TRUE' or 'FALSE'",
            "destep_invalid_argument"
        )
    }

    if (!is_flag(verbose)) {
        abort(
            "'verbose' should be a single logical value of 'TRUE' or 'FALSE'",
            "destep_invalid_argument"
        )
    }

    if (!is_flag(allow_missing)) {
        abort(
            "'allow_missing' should be a single logical value of 'TRUE' or 'FALSE'",
            "destep_invalid_argument"
        )
    }

    # Try to use ODBC first
    if (.Platform$OS.type == "windows") {
        # On Windows, we only use ODBC
        read__access_to_sqlite_odbc(
            accdb,
            sqlite,
            tables,
            drop,
            verbose,
            allow_missing = allow_missing
        )
    } else {
        # On non-Windows, we try ODBC first, then MDBTools
        fall_back <- function(e) {
            if (verbose) {
                cli::cli_alert_warning(paste0(
                    "ODBC connection failed with error: ",
                    e$message
                ))
                cli::cli_alert_info(
                    "Falling back to MDBTools command-line utilities..."
                )
            }
            read__access_to_sqlite_mdbtools(
                accdb,
                sqlite,
                tables,
                drop,
                verbose,
                allow_missing = allow_missing
            )
        }
        tryCatch(
            read__access_to_sqlite_odbc(
                accdb,
                sqlite,
                tables,
                drop,
                verbose,
                allow_missing = allow_missing
            ),
            destep_odbc_driver_missing = fall_back,
            destep_odbc_connection_failed = fall_back,
            destep_list_tables_failed = fall_back,
            destep_invalid_attribute_option_identifier = fall_back
        )
    }
}

#' Connect to Microsoft Access database using ODBC
#'
#' @inheritParams read_dest
#' @param allow_missing If `TRUE`, silently omit requested `tables` that do not
#'   exist in the Access source rather than erroring.
#'
#' @keywords internal
read__access_to_sqlite_odbc <- function(
    accdb,
    sqlite = ":memory:",
    tables = NULL,
    drop = TRUE,
    verbose = FALSE,
    allow_missing = FALSE
) {
    # check for available ODBC drivers
    odbc_drivers <- odbc::odbcListDrivers()

    # select the driver based on current platform
    if (.Platform$OS.type == "windows") {
        possible_drivers <- c(
            "Microsoft Access Driver (*.mdb, *.accdb)",
            "Microsoft Access Driver (*.mdb)",
            "Microsoft Access Driver (*.accdb)",
            "Actual Access Driver",
            "Easysoft Access ODBC Driver",
            "LibreOffice Base Driver"
        )
    } else {
        # try to find a UnixODBC driver
        possible_drivers <- c(
            "MDBTools Driver",
            "Actual Access Driver",
            "Easysoft Access ODBC Driver",
            "LibreOffice Base Driver"
        )
    }
    driver <- intersect(possible_drivers, odbc_drivers$name)
    if (length(driver) == 0L) {
        msg <- "No suitable ODBC driver for Access found."
        if (.Platform$OS.type == "windows") {
            msg <- paste(
                msg,
                "Please install Microsoft Access or another Access-compatible ODBC driver."
            )
        } else {
            msg <- paste(
                msg,
                "Please install mdbtools or another Access-compatible ODBC driver."
            )
            if (Sys.info()["sysname"] == "Darwin") {
                msg <- paste(
                    msg,
                    "You can also install 'mdbtools' with ODBC driver support via 'brew':\n",
                    "    brew install hongyuanjia/mdbtools-odbc/mdbtools"
                )
            } else {
                msg <- paste(
                    msg,
                    "You can also install 'mdbtools' ODBC driver via your package manager."
                )
                msg <- paste(
                    msg,
                    "For Debian/Ubuntu:\n    sudo apt-get install odbc-mdbtools"
                )
            }
        }
        abort(msg, "destep_odbc_driver_missing")
    }

    if (verbose) {
        cli::cli_alert_info(sprintf("Using ODBC driver: '%s'", driver[1L]))
    }

    # connect to the Access database
    if (verbose) {
        cli::cli_progress_step("Connecting to the Access database")
    }
    conn_accdb <- tryCatch(
        DBI::dbConnect(odbc::odbc(), driver = driver[1L], dbq = accdb),
        error = function(e) {
            abort(
                paste0("Failed to connect using ODBC: ", e$message),
                class = "destep_odbc_connection_failed"
            )
        }
    )

    on.exit(DBI::dbDisconnect(conn_accdb), add = TRUE)

    available <- NULL
    if (is.null(tables) || isTRUE(allow_missing)) {
        available <- tryCatch(
            DBI::dbListTables(conn_accdb, table_type = "TABLE"),
            error = function(e) {
                abort(
                    paste0(
                        "Failed to list tables from Access database: ",
                        e$message
                    ),
                    class = "destep_list_tables_failed"
                )
            }
        )
    }
    if (is.null(tables)) {
        tables <- read__normalize_tables(available)
    } else {
        tables <- read__normalize_tables(tables)
        if (isTRUE(allow_missing)) {
            tables <- intersect(tables, available)
            if (length(tables) == 0L) {
                abort(
                    sprintf(
                        "None of the requested table(s) were found in '%s'",
                        accdb
                    ),
                    "destep_no_tables_to_convert"
                )
            }
        }
    }

    read__with_sqlite_target(sqlite, function(conn_sql) {
        tryCatch(
            DBI::dbWithTransaction(conn_sql, {
                if (verbose) {
                    i <- 0L
                    n <- length(tables)
                    tbl <- tables[[1L]]
                    step <- cli::cli_progress_step(
                        "Converting Microsoft Access database to SQLite [{i}/{n} table{?s}]: {.code {tbl}} ",
                        "Converting Microsoft Access database to SQLite [{i}/{n} table{?s}]",
                        spinner = TRUE
                    )
                }
                for (tbl in tables) {
                    # drop table if exists
                    if (drop) {
                        DBI::dbExecute(
                            conn_sql,
                            paste0(
                                "DROP TABLE IF EXISTS ",
                                DBI::dbQuoteIdentifier(conn_sql, tbl)
                            )
                        )
                    }

                    # TODO: get the schema

                    DBI::dbWriteTable(
                        conn_sql,
                        tbl,
                        DBI::dbReadTable(conn_accdb, tbl, check.names = FALSE)
                    )
                    if (verbose) {
                        i <- i + 1L
                        cli::cli_progress_update(id = step)
                    }
                }
            }),
            error = function(e) {
                if (grepl("Invalid attribute/option identifier", e$message)) {
                    abort(
                        sprintf(
                            "Failed to convert Microsoft Access database to SQLite: %s",
                            e$message
                        ),
                        "destep_invalid_attribute_option_identifier"
                    )
                } else {
                    stop(e)
                }
            }
        )
    })
}

# Unquote a table name extracted from an mdb-schema CREATE TABLE header line.
read__unquote_schema_table <- function(header) {
    name <- trimws(sub("^CREATE TABLE\\s+", "", header))
    name <- trimws(sub("\\($", "", name))
    if (startsWith(name, "`") && endsWith(name, "`") && nchar(name) >= 2L) {
        gsub("``", "`", substr(name, 2L, nchar(name) - 1L), fixed = TRUE)
    } else if (
        startsWith(name, "\"") && endsWith(name, "\"") && nchar(name) >= 2L
    ) {
        gsub("\"\"", "\"", substr(name, 2L, nchar(name) - 1L), fixed = TRUE)
    } else if (
        startsWith(name, "[") && endsWith(name, "]") && nchar(name) >= 2L
    ) {
        substr(name, 2L, nchar(name) - 1L)
    } else {
        name
    }
}

# Parse full-database `mdb-schema <accdb> sqlite` output into a named vector of
# single-table CREATE TABLE DDL statements keyed by unquoted Access table name.
read__parse_mdb_schemas <- function(schema_lines) {
    if (length(schema_lines) == 0L) {
        empty <- character()
        names(empty) <- character()
        return(empty)
    }

    clean <- schema_lines[
        nzchar(schema_lines) & !startsWith(schema_lines, "--")
    ]
    starts <- which(startsWith(clean, "CREATE TABLE "))
    if (length(starts) == 0L) {
        empty <- character()
        names(empty) <- character()
        return(empty)
    }

    next_starts <- c(starts[-1L] - 1L, length(clean))
    n_tables <- length(starts)
    ddls <- character(n_tables)
    tbl_names <- character(n_tables)

    for (i in seq_len(n_tables)) {
        start_idx <- starts[[i]]
        limit_idx <- next_starts[[i]]
        block <- clean[start_idx:limit_idx]
        # Stop at the closing ");" of the CREATE TABLE statement so trailing
        # indexes or extra DDL emitted by older/newer mdbtools are excluded.
        close_rel <- which(grepl("\\);\\s*$", block))
        if (length(close_rel) > 0L) {
            block <- block[seq_len(close_rel[[1L]])]
        }
        ddls[[i]] <- paste0(block, collapse = "\n")
        tbl_names[[i]] <- read__unquote_schema_table(clean[[start_idx]])
    }

    names(ddls) <- tbl_names
    ddls
}

# Dump all Access table schemas in a single mdb-schema subprocess instead of
# spawning one subprocess per table.
read__dump_mdb_schemas <- function(mdb_schema, mdb_schema_args, accdb) {
    schema <- system2(
        mdb_schema,
        c(mdb_schema_args, shQuote(accdb), "sqlite"),
        stdout = TRUE,
        stderr = TRUE
    )
    if (!is.null(attr(schema, "status"))) {
        abort(
            sprintf(
                "Failed to dump schema from '%s': %s",
                accdb,
                paste(schema, collapse = "\n")
            ),
            "destep_mdb_schema_failed"
        )
    }
    read__parse_mdb_schemas(schema)
}

# Combine consecutive single-row INSERT statements sharing the same table/column
# header into multi-row VALUES batches so SQLite avoids per-row statement setup.
# Already-batched multi-row statements from modern mdbtools are kept untouched.
# Uses byte-mode matching and slicing (useBytes = TRUE / "bytes" encoding) to
# avoid scanning multi-megabyte hex BLOB payloads as UTF-8 characters.
read__batch_mdb_inserts <- function(stmts, batch_size = 500L) {
    n <- length(stmts)
    if (n <= 1L || batch_size <= 1L) {
        return(stmts)
    }

    first <- stmts[[1L]]
    # Modern mdbtools (>= 1.0) already emits 1000-row batched INSERT statements.
    if (grepl("), (", first, fixed = TRUE, useBytes = TRUE)) {
        return(stmts)
    }

    first_bytes <- first
    Encoding(first_bytes) <- "bytes"
    val_pos <- regexpr(" VALUES (", first_bytes, fixed = TRUE, useBytes = TRUE)
    if (val_pos < 1L) {
        return(stmts)
    }

    # Prefix includes " VALUES " so each extracted value begins with "(".
    prefix_bytes <- as.integer(val_pos) + 7L
    prefix <- substr(first_bytes, 1L, prefix_bytes)
    Encoding(prefix) <- "UTF-8"
    trimmed <- stmts
    Encoding(trimmed) <- "UTF-8"
    if (!all(startsWith(trimmed, prefix))) {
        return(stmts)
    }

    # Trim trailing whitespace only on statements not already ending with ";",
    # avoiding full-vector regex copies across large BLOB tables.
    needs_trim <- !endsWith(trimmed, ";")
    if (any(needs_trim)) {
        trimmed[needs_trim] <- sub(
            "[ \t\r\n]+$",
            "",
            trimmed[needs_trim],
            perl = TRUE,
            useBytes = TRUE
        )
        Encoding(trimmed) <- "UTF-8"
    }
    if (!all(endsWith(trimmed, ";"))) {
        return(stmts)
    }

    trimmed_bytes <- trimmed
    Encoding(trimmed_bytes) <- "bytes"
    tuples <- substr(
        trimmed_bytes,
        prefix_bytes + 1L,
        nchar(trimmed_bytes, type = "bytes") - 1L
    )
    Encoding(tuples) <- "UTF-8"

    n_batches <- as.integer(ceiling(n / batch_size))
    batched <- character(n_batches)
    for (b in seq_len(n_batches)) {
        lo <- (b - 1L) * batch_size + 1L
        hi <- min(b * batch_size, n)
        batched[[b]] <- paste0(
            prefix,
            paste(tuples[lo:hi], collapse = ", "),
            ";"
        )
    }
    Encoding(batched) <- "UTF-8"
    batched
}

# Split `mdb-export -I sqlite` SQL output into executable SQLite statements
# without stripping embedded newlines inside text literals (e.g. ROOM_TYPE_DATA).
# Slices statements directly from PCRE2 delimiter positions in byte mode so each
# statement retains its leading "INSERT INTO " and trailing ";" in one pass
# without strsplit() plus two full-size paste0() restoration copies.
read__split_mdb_inserts <- function(sql, batch_size = 500L) {
    if (length(sql) == 0L) {
        return(character())
    }
    if (length(sql) > 1L) {
        sql <- paste(sql, collapse = "\n")
    }
    if (
        !nzchar(sql) ||
            (nchar(sql, type = "bytes") < 16L && !nzchar(trimws(sql)))
    ) {
        return(character())
    }

    sql_bytes <- sql
    Encoding(sql_bytes) <- "bytes"
    matches <- gregexpr(
        ";(?:\r?\n)?INSERT INTO ",
        sql_bytes,
        perl = TRUE,
        useBytes = TRUE
    )[[1L]]
    if (matches[[1L]] < 1L) {
        return(sql)
    }

    # "INSERT INTO " is 12 ASCII bytes; slice directly from each statement's
    # start byte to its terminating ";" byte in one pass.
    match_lens <- attr(matches, "match.length")
    n_m <- length(matches)
    insert_prefix_bytes <- 12L
    starts <- c(1L, matches + match_lens - insert_prefix_bytes)
    ends <- c(matches, nchar(sql_bytes, type = "bytes"))
    stmts <- substr(rep.int(sql_bytes, n_m + 1L), starts, ends)
    rm(sql, sql_bytes)
    Encoding(stmts) <- "UTF-8"

    read__batch_mdb_inserts(stmts, batch_size = batch_size)
}

# Execute an `mdb-export -I sqlite` SQL dump file into `conn` in pure R.
# Files at or below `chunk_bytes` are loaded in one readChar() syscall; larger
# multi-statement BLOB dumps stream chunk-by-chunk at statement boundaries so
# peak RAM stays bounded by chunk size plus the largest single statement.
read__execute_mdb_sql_file <- function(
    conn,
    sql_file,
    batch_size = 500L,
    chunk_bytes = 8L * 1024L * 1024L
) {
    sz <- file.info(sql_file)$size
    if (is.na(sz) || sz == 0) {
        return(invisible(0L))
    }

    if (sz <= chunk_bytes) {
        txt <- readChar(sql_file, sz, useBytes = TRUE)
        Encoding(txt) <- "UTF-8"
        stmts <- read__split_mdb_inserts(txt, batch_size = batch_size)
        for (stmt in stmts) {
            DBI::dbExecute(conn, stmt)
        }
        return(invisible(length(stmts)))
    }

    con <- file(sql_file, open = "rb")
    on.exit(close(con), add = TRUE)

    carry_parts <- list()
    prev_tail <- ""
    Encoding(prev_tail) <- "bytes"
    insert_prefix_bytes <- 12L
    # Longest delimiter (";\r\nINSERT INTO ") is 15 bytes; keeping a 15-byte
    # tail overlap catches delimiters split across adjacent chunks without
    # re-scanning earlier chunks.
    overlap_bytes <- 15L
    executed <- 0L

    repeat {
        chunk <- readChar(con, nchars = chunk_bytes, useBytes = TRUE)
        if (length(chunk) == 0L || !nzchar(chunk)) {
            break
        }
        Encoding(chunk) <- "bytes"
        probe <- if (nzchar(prev_tail)) paste0(prev_tail, chunk) else chunk
        Encoding(probe) <- "bytes"
        if (
            regexpr(
                ";(?:\r?\n)?INSERT INTO ",
                probe,
                perl = TRUE,
                useBytes = TRUE
            )[[1L]] <
                1L
        ) {
            carry_parts[[length(carry_parts) + 1L]] <- chunk
            probe_len <- nchar(probe, type = "bytes")
            prev_tail <- substr(
                probe,
                max(1L, probe_len - overlap_bytes + 1L),
                probe_len
            )
            Encoding(prev_tail) <- "bytes"
            next
        }

        buf <- if (length(carry_parts) > 0L) {
            paste(
                c(unlist(carry_parts, use.names = FALSE), chunk),
                collapse = ""
            )
        } else {
            chunk
        }
        Encoding(buf) <- "bytes"
        matches <- gregexpr(
            ";(?:\r?\n)?INSERT INTO ",
            buf,
            perl = TRUE,
            useBytes = TRUE
        )[[1L]]
        match_lens <- attr(matches, "match.length")
        n_m <- length(matches)
        starts <- c(1L, matches[-n_m] + match_lens[-n_m] - insert_prefix_bytes)
        complete <- substr(rep.int(buf, n_m), starts, matches)
        Encoding(complete) <- "UTF-8"

        buf_len <- nchar(buf, type = "bytes")
        tail_start <- matches[[n_m]] + match_lens[[n_m]] - insert_prefix_bytes
        tail_part <- substr(buf, tail_start, buf_len)
        Encoding(tail_part) <- "bytes"
        carry_parts <- list(tail_part)
        tail_len <- nchar(tail_part, type = "bytes")
        prev_tail <- substr(
            tail_part,
            max(1L, tail_len - overlap_bytes + 1L),
            tail_len
        )
        Encoding(prev_tail) <- "bytes"
        rm(buf)

        batched <- read__batch_mdb_inserts(complete, batch_size = batch_size)
        for (stmt in batched) {
            DBI::dbExecute(conn, stmt)
            executed <- executed + 1L
        }
    }

    if (length(carry_parts) > 0L) {
        last <- if (length(carry_parts) == 1L) {
            carry_parts[[1L]]
        } else {
            paste(unlist(carry_parts, use.names = FALSE), collapse = "")
        }
        Encoding(last) <- "UTF-8"
        if (
            nzchar(last) &&
                grepl("[^ \t\r\n]", last, perl = TRUE, useBytes = TRUE)
        ) {
            DBI::dbExecute(conn, last)
            executed <- executed + 1L
        }
    }
    invisible(executed)
}

# Export one Access table to `sql_file` via pure R system2() without invoking
# any external shell scripts.
read__export_mdb_table <- function(mdb_export, accdb, tbl, sql_file, err_file) {
    rc <- system2(
        mdb_export,
        c(
            "-I",
            "sqlite",
            "-b",
            "hex",
            "-D",
            "%F",
            "-T",
            shQuote("%F %H:%M:%S"),
            shQuote(accdb),
            shQuote(tbl)
        ),
        stdout = sql_file,
        stderr = err_file
    )
    if (!identical(rc, 0L)) {
        err_msg <- if (file.exists(err_file)) {
            paste(readLines(err_file, warn = FALSE), collapse = "\n")
        } else {
            ""
        }
        abort(
            sprintf(
                "Failed to export data of table '%s' from '%s': %s",
                tbl,
                accdb,
                err_msg
            ),
            "destep_mdb_export_failed"
        )
    }
    sql_file
}

#' Convert Microsoft Access database to SQLite using mdbtools
#'
#' @inheritParams read_dest
#' @param allow_missing If `TRUE`, silently omit requested `tables` that do not
#'   exist in the Access source rather than erroring.
#'
#' @note This function requires 'mdbtools' installed and can be found in PATH,
#'       which means that it only works on macOS and Linux. For Windows, use
#'       [read__access_to_sqlite_odbc()] instead.
#'
#' @keywords internal
read__access_to_sqlite_mdbtools <- function(
    accdb,
    sqlite = ":memory:",
    tables = NULL,
    drop = TRUE,
    verbose = FALSE,
    allow_missing = FALSE
) {
    # use mdbtools on macOS and Linux
    mdbtools <- c(
        Sys.which("mdb-tables"),
        Sys.which("mdb-schema"),
        Sys.which("mdb-export")
    )

    if (any(miss <- mdbtools == "")) {
        abort(
            sprintf(
                paste(
                    "'%s' executable was not found on system PATH.",
                    "Please install 'mdbtools' and try again."
                ),
                names(miss)[miss][[1L]]
            ),
            "destep_mdbtools_not_found"
        )
    }

    # NOTE: In mdbtools v1.0.1, index and primary key output to the SQLite
    # schema writer backend was added. The feature is enabled by default which
    # complex the schema extraction logic. So here we explicitly disable the
    # feature.
    # See: https://github.com/mdbtools/mdbtools/pull/402
    mdb_schema_ver <- system2(
        mdbtools["mdb-schema"],
        "--version",
        stdout = TRUE,
        stderr = TRUE
    )
    if (!is.null(attr(mdb_schema_ver, "status"))) {
        abort(
            "Failed to get the version of 'mdb-schema'.",
            "destep_mdbtools_schema_version_failed"
        )
    }
    mdb_schema_ver <- numeric_version(sub(
        "mdbtools v",
        "",
        mdb_schema_ver,
        fixed = TRUE
    ))
    if (mdb_schema_ver > "1.0.0") {
        mdb_schema_args <- c(
            "--no-drop-table",
            "--no-not-null",
            "--no-default-values",
            "--no-not_empty",
            "--no-comments",
            "--no-relations",
            "--no-indexes"
        )
    } else {
        mdb_schema_args <- c(
            "--no-drop-table",
            "--no-not-null",
            "--no-default-values",
            "--no-not_empty",
            "--no-comments"
        )
    }

    if (is.null(tables)) {
        if (verbose) {
            cli::cli_progress_message(
                "Listing tables from Microsoft Access database..."
            )
        }
        tables <- system2(
            mdbtools["mdb-tables"],
            args = c("-1", shQuote(accdb)),
            stdout = TRUE,
            stderr = TRUE
        )

        if (!is.null(attr(tables, "status"))) {
            abort(
                sprintf("Failed to list tables from '%s': %s", accdb, tables),
                "destep_mdb_tables_failed"
            )
        }
    }
    tables <- read__normalize_tables(tables)

    # Dump all table schemas in a single mdb-schema call instead of spawning
    # one subprocess per table.
    schemas <- read__dump_mdb_schemas(
        mdbtools[["mdb-schema"]],
        mdb_schema_args,
        accdb
    )
    if (isTRUE(allow_missing)) {
        tables <- intersect(tables, names(schemas))
        if (length(tables) == 0L) {
            abort(
                sprintf(
                    "None of the requested table(s) were found in '%s'",
                    accdb
                ),
                "destep_no_tables_to_convert"
            )
        }
    } else {
        missing_tables <- setdiff(tables, names(schemas))
        if (length(missing_tables) > 0L) {
            abort(
                sprintf(
                    "Failed to dump schema of table '%s' from '%s': table not found",
                    missing_tables[[1L]],
                    accdb
                ),
                "destep_mdb_schema_failed"
            )
        }
    }

    sql_file <- tempfile("destep-mdb-export-", fileext = ".sql")
    err_file <- tempfile("destep-mdb-export-", fileext = ".err")
    on.exit(unlink(c(sql_file, err_file)), add = TRUE)

    # issue warnings immediately when they occur
    old <- getOption("warn")
    options("warn" = 1L)
    on.exit(options(warn = old), add = TRUE)

    read__with_sqlite_target(sqlite, function(conn) {
        DBI::dbWithTransaction(conn, {
            if (verbose) {
                i <- 0L
                n <- length(tables)
                tbl <- tables[[1L]]
                step <- cli::cli_progress_step(
                    "Converting Microsoft Access database to SQLite [{i}/{n} table{?s}]: {.code {tbl}} ",
                    "Converting Microsoft Access database to SQLite [{i}/{n} table{?s}]",
                    spinner = TRUE
                )
            }
            for (idx in seq_along(tables)) {
                tbl <- tables[[idx]]
                if (verbose) {
                    i <- idx
                    cli::cli_progress_update(id = step)
                }

                # drop table if exists
                if (drop) {
                    DBI::dbExecute(
                        conn,
                        paste0(
                            "DROP TABLE IF EXISTS ",
                            DBI::dbQuoteIdentifier(conn, tbl)
                        )
                    )
                }

                DBI::dbExecute(conn, schemas[[tbl]])

                read__export_mdb_table(
                    mdbtools[["mdb-export"]],
                    accdb,
                    tbl,
                    sql_file,
                    err_file
                )
                read__execute_mdb_sql_file(conn, sql_file)
            }
        })
    })
}
