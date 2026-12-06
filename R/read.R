# Normalize requested or discovered Access tables consistently across the ODBC
# and MDBTools backends, including exclusion of Microsoft system tables.
read__normalize_tables <- function(tables) {
    if (!is.character(tables) || anyNA(tables)) {
        abort(
            "'tables' should be a character vector with no missing values",
            "error_invalid_table_names"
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
        abort("No tables to convert", "error_no_tables_to_convert")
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
    # TODO: support DBIConnection input
    if (!is_string(accdb)) {
        abort(
            "'accdb' should be a single file path string",
            "error_invalid_accdb_path"
        )
    }

    # make sure that the file exists before attempting to connect
    if (!file.exists(accdb)) {
        abort(
            sprintf("Input 'accdb' file '%s' did not exist", accdb),
            "error_accdb_file_not_found"
        )
    }

    if (!is.null(tables) && !is_character(tables)) {
        abort("'tables' should be a character vector", "error_invalid_argument")
    }

    if (!is_flag(drop)) {
        abort(
            "'drop' should be a single logical value of 'TRUE' or 'FALSE'",
            "error_invalid_argument"
        )
    }

    if (!is_flag(verbose)) {
        abort(
            "'verbose' should be a single logical value of 'TRUE' or 'FALSE'",
            "error_invalid_argument"
        )
    }

    # Try to use ODBC first
    if (.Platform$OS.type == "windows") {
        # On Windows, we only use ODBC
        read__access_to_sqlite_odbc(accdb, sqlite, tables, drop, verbose)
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
                verbose
            )
        }
        tryCatch(
            read__access_to_sqlite_odbc(accdb, sqlite, tables, drop, verbose),
            error_odbc_driver_missing = fall_back,
            error_odbc_connection_failed = fall_back,
            error_list_tables_failed = fall_back,
            error_invalid_attribute_option_identifier = fall_back
        )
    }
}

#' Connect to Microsoft Access database using ODBC
#'
#' @inheritParams read_dest
#'
#' @keywords internal
read__access_to_sqlite_odbc <- function(
    accdb,
    sqlite = ":memory:",
    tables = NULL,
    drop = TRUE,
    verbose = FALSE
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
        abort(msg, "error_odbc_driver_missing")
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
                class = "error_odbc_connection_failed"
            )
        }
    )

    on.exit(DBI::dbDisconnect(conn_accdb), add = TRUE)

    if (is.null(tables)) {
        tables <- tryCatch(
            DBI::dbListTables(conn_accdb),
            error = function(e) {
                abort(
                    paste0(
                        "Failed to list tables from Access database: ",
                        e$message
                    ),
                    class = "error_list_tables_failed"
                )
            }
        )
    }
    tables <- read__normalize_tables(tables)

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
                        DBI::dbReadTable(conn_accdb, tbl)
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
                        "error_invalid_attribute_option_identifier"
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
            "error_mdb_schema_failed"
        )
    }
    read__parse_mdb_schemas(schema)
}

# Combine consecutive single-row INSERT statements sharing the same table/column
# header into multi-row VALUES batches so SQLite avoids per-row statement setup.
# Already-batched multi-row statements from modern mdbtools are kept untouched.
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

    val_pos <- regexpr(" VALUES (", first, fixed = TRUE)
    if (val_pos < 1L) {
        return(stmts)
    }

    # Prefix includes " VALUES " so each extracted value begins with "(".
    prefix_len <- as.integer(val_pos) + 7L
    prefix <- substr(first, 1L, prefix_len)
    if (!all(startsWith(stmts, prefix))) {
        return(stmts)
    }

    trimmed <- sub("[ \t\r\n]+$", "", stmts)
    if (!all(endsWith(trimmed, ";"))) {
        return(stmts)
    }

    tuples <- substr(
        trimmed,
        prefix_len + 1L,
        nchar(trimmed) - 1L
    )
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
    batched
}

# Split `mdb-export -I sqlite` SQL output into executable SQLite statements
# without stripping embedded newlines inside text literals (e.g. ROOM_TYPE_DATA).
read__split_mdb_inserts <- function(sql, batch_size = 500L) {
    if (length(sql) == 0L || !nzchar(sql[[1L]])) {
        return(character())
    }
    if (length(sql) > 1L) {
        sql <- paste(sql, collapse = "\n")
    }
    if (nchar(sql, type = "bytes") < 16L && !nzchar(trimws(sql))) {
        return(character())
    }

    # Check common statement delimiters emitted by mdb-export while avoiding any
    # copy/scan on single-statement tables such as the 40+ MB SCHEDULE_YEAR.
    sep <- NULL
    if (grepl(";\nINSERT INTO ", sql, fixed = TRUE, useBytes = TRUE)) {
        sep <- ";\nINSERT INTO "
    } else if (grepl(";\r\nINSERT INTO ", sql, fixed = TRUE, useBytes = TRUE)) {
        sep <- ";\r\nINSERT INTO "
    } else if (grepl(";INSERT INTO ", sql, fixed = TRUE, useBytes = TRUE)) {
        sep <- ";INSERT INTO "
    }

    if (is.null(sep)) {
        return(sql)
    }

    stmts <- strsplit(sql, sep, fixed = TRUE, useBytes = TRUE)[[1L]]
    len <- length(stmts)
    if (len > 1L) {
        stmts[[1L]] <- paste0(stmts[[1L]], ";")
        stmts[-1L] <- paste0("INSERT INTO ", stmts[-1L])
        if (len > 2L) {
            stmts[2L:(len - 1L)] <- paste0(stmts[2L:(len - 1L)], ";")
        }
    }

    read__batch_mdb_inserts(stmts, batch_size = batch_size)
}

# Export requested Access tables to per-table SQL files in `out_dir`.
# On Unix systems (macOS/Linux, where mdbtools is supported; Windows uses ODBC
# via read__access_to_sqlite_odbc()), uses bounded parallel POSIX sh workers
# for multi-table imports and isolates BLOB-bearing tables (such as
# SCHEDULE_YEAR) on their own worker. Falls back to sequential system2() on
# non-Unix platforms, small table counts, or when `sh` is unavailable.
read__export_mdb_tables <- function(
    mdb_export,
    accdb,
    tables,
    schemas,
    out_dir
) {
    n_tables <- length(tables)
    sql_files <- file.path(out_dir, paste0(seq_len(n_tables), ".sql"))
    err_files <- file.path(out_dir, paste0(seq_len(n_tables), ".err"))

    is_unix <- identical(.Platform$OS.type, "unix")
    sh_bin <- if (is_unix) Sys.which("sh") else ""
    workers <- if (!is_unix || n_tables <= 4L || !nzchar(sh_bin)) {
        1L
    } else if (nzchar(Sys.getenv("_R_CHECK_LIMIT_CORES_", unset = ""))) {
        2L
    } else {
        min(4L, n_tables)
    }

    if (workers <= 1L) {
        for (i in seq_len(n_tables)) {
            tbl <- tables[[i]]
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
                stdout = sql_files[[i]],
                stderr = err_files[[i]]
            )
            if (!identical(rc, 0L)) {
                err_msg <- if (file.exists(err_files[[i]])) {
                    paste(
                        readLines(err_files[[i]], warn = FALSE),
                        collapse = "\n"
                    )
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
                    "error_mdb_export_failed"
                )
            }
        }
        return(sql_files)
    }

    has_blob <- vapply(
        schemas[tables],
        function(ddl) grepl("\\bBLOB\\b", ddl, ignore.case = TRUE),
        logical(1L)
    )
    if (any(has_blob) && any(!has_blob)) {
        blob_idx <- which(has_blob)
        other_idx <- which(!has_blob)
        other_chunks <- split(
            other_idx,
            (seq_along(other_idx) - 1L) %% (workers - 1L)
        )
        chunks <- c(list(blob_idx), unname(other_chunks))
    } else {
        chunks <- unname(split(
            seq_len(n_tables),
            (seq_len(n_tables) - 1L) %% workers
        ))
    }

    worker_script <- file.path(out_dir, "export_worker.sh")
    writeLines(
        c(
            "mdb_export=\"$1\"",
            "accdb=\"$2\"",
            "outdir=\"$3\"",
            "shift 3",
            "for pair in \"$@\"; do",
            "    idx=\"${pair%%:*}\"",
            "    tbl=\"${pair#*:}\"",
            "    \"$mdb_export\" -I sqlite -b hex -D \"%F\" -T \"%F %H:%M:%S\" \"$accdb\" \"$tbl\" > \"$outdir/$idx.sql\" 2> \"$outdir/$idx.err\" || {",
            "        printf '%s\\n' \"$idx\" > \"$outdir/$idx.fail\"",
            "        exit 1",
            "    }",
            "done"
        ),
        worker_script
    )

    launch_script <- file.path(out_dir, "export_launch.sh")
    non_empty_chunks <- Filter(length, chunks)
    n_chunks <- length(non_empty_chunks)
    launch_lines <- character(n_chunks + 6L)
    launch_lines[[1L]] <- "pids=\"\""
    sh_q <- function(x) shQuote(x, type = "sh")
    for (ci in seq_len(n_chunks)) {
        chunk <- non_empty_chunks[[ci]]
        pairs <- paste(
            sh_q(paste0(chunk, ":", tables[chunk])),
            collapse = " "
        )
        launch_lines[[ci + 1L]] <- sprintf(
            "%s %s %s %s %s %s & pids=\"$pids $!\"",
            sh_q(sh_bin),
            sh_q(worker_script),
            sh_q(mdb_export),
            sh_q(accdb),
            sh_q(out_dir),
            pairs
        )
    }
    launch_lines[(n_chunks + 2L):(n_chunks + 6L)] <- c(
        "rc=0",
        "for p in $pids; do",
        "    wait \"$p\" || rc=1",
        "done",
        "exit $rc"
    )
    writeLines(launch_lines, launch_script)

    rc <- system2(sh_bin, sh_q(launch_script))
    if (!identical(rc, 0L)) {
        fail_files <- list.files(
            out_dir,
            pattern = "\\.fail$",
            full.names = TRUE
        )
        fail_idx <- if (length(fail_files) > 0L) {
            suppressWarnings(as.integer(readLines(
                fail_files[[1L]],
                n = 1L,
                warn = FALSE
            )))
        } else {
            NA_integer_
        }
        tbl <- if (!is.na(fail_idx) && fail_idx >= 1L && fail_idx <= n_tables) {
            tables[[fail_idx]]
        } else {
            tables[[1L]]
        }
        err_msg <- if (
            !is.na(fail_idx) &&
                fail_idx >= 1L &&
                fail_idx <= n_tables &&
                file.exists(err_files[[fail_idx]])
        ) {
            paste(
                readLines(err_files[[fail_idx]], warn = FALSE),
                collapse = "\n"
            )
        } else {
            sprintf("mdb-export worker exited with status %s", rc)
        }
        abort(
            sprintf(
                "Failed to export data of table '%s' from '%s': %s",
                tbl,
                accdb,
                err_msg
            ),
            "error_mdb_export_failed"
        )
    }

    sql_files
}

#' Convert Microsoft Access database to SQLite using mdbtools
#'
#' @inheritParams read_dest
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
    verbose = FALSE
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
            "error_mdbtools_not_found"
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
            "error_mdbtools_schema_version_failed"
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
                "error_mdb_tables_failed"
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
    missing_tables <- setdiff(tables, names(schemas))
    if (length(missing_tables) > 0L) {
        abort(
            sprintf(
                "Failed to dump schema of table '%s' from '%s': table not found",
                missing_tables[[1L]],
                accdb
            ),
            "error_mdb_schema_failed"
        )
    }

    export_dir <- tempfile("destep-mdb-export-")
    dir.create(export_dir, recursive = TRUE)
    on.exit(unlink(export_dir, recursive = TRUE), add = TRUE)

    if (verbose) {
        export_step <- cli::cli_progress_step(
            "Exporting Microsoft Access tables with mdbtools..."
        )
    }
    export_files <- read__export_mdb_tables(
        mdbtools[["mdb-export"]],
        accdb,
        tables,
        schemas,
        export_dir
    )
    if (verbose) {
        cli::cli_progress_done(id = export_step)
    }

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

                sql_file <- export_files[[idx]]
                sz <- file.info(sql_file)$size
                if (is.na(sz) || sz == 0) {
                    next()
                }

                txt <- readChar(sql_file, sz, useBytes = TRUE)
                Encoding(txt) <- "UTF-8"
                stmts <- read__split_mdb_inserts(txt)
                for (stmt in stmts) {
                    DBI::dbExecute(conn, stmt)
                }
            }
        })
    })
}
