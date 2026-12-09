test_that("Access backends reject empty table selections consistently", {
    expect_error(
        read__normalize_tables(character()),
        class = "destep_no_tables_to_convert"
    )
    expect_error(
        read__normalize_tables(c("ROOM", NA_character_)),
        class = "destep_invalid_table_names"
    )
    expect_equal(
        read__normalize_tables(c("ROOM", "ROOM", "MSysObjects")),
        "ROOM"
    )
})

test_that("target SQLite connections close only after failed conversion", {
    captured <- new.env(parent = emptyenv())
    expect_error(
        read__with_sqlite_target(":memory:", function(conn) {
            captured$conn <- conn
            stop("injected conversion failure")
        }),
        "injected conversion failure"
    )
    expect_false(DBI::dbIsValid(captured$conn))

    conn <- read__with_sqlite_target(":memory:", function(conn) {
        DBI::dbExecute(conn, "CREATE TABLE converted (id INTEGER)")
    })
    on.exit(DBI::dbDisconnect(conn), add = TRUE)
    expect_true(DBI::dbIsValid(conn))
    expect_true("converted" %in% DBI::dbListTables(conn))
})

test_that("read_dest()", {
    skip_on_cran()
    path <- ensure_dest_test_file()

    # can stop if invalid file input
    expect_error(
        dest <- read_dest(1),
        "single file path",
        class = "destep_invalid_accdb_path"
    )

    # can stop if file does not exist
    expect_error(
        dest <- read_dest(tempfile()),
        "did not exist",
        class = "destep_accdb_file_not_found"
    )

    # invalid flags and table arguments use destep_invalid_argument
    expect_error(
        read_dest(path, tables = 1L),
        class = "destep_invalid_argument"
    )
    expect_error(
        read_dest(path, drop = NA),
        class = "destep_invalid_argument"
    )
    expect_error(
        read_dest(path, verbose = "yes"),
        class = "destep_invalid_argument"
    )

    # can read specific tables
    expect_s4_class(dest <- read_dest(path, "WINDOW"), "SQLiteConnection")
    expect_equal(DBI::dbListTables(dest), "WINDOW")
    DBI::dbDisconnect(dest)

    # can read all tables
    expect_message(expect_s4_class(
        dest <- read_dest(path, verbose = TRUE),
        "SQLiteConnection"
    ))
    expect_true("WINDOW" %in% DBI::dbListTables(dest))
    # Verify BLOB integrity (SCHEDULE_YEAR.DATA) and empty table preservation
    sched <- DBI::dbGetQuery(
        dest,
        "SELECT SCHEDULE_ID, DATA FROM SCHEDULE_YEAR LIMIT 5"
    )
    expect_gt(nrow(sched), 0L)
    expect_true(all(vapply(
        sched$DATA,
        function(x) is.raw(x) && length(x) > 0L,
        logical(1L)
    )))
    expect_true("AC_SYS" %in% DBI::dbListTables(dest))
    expect_equal(
        DBI::dbGetQuery(dest, "SELECT COUNT(*) AS N FROM AC_SYS")$N,
        0L
    )
    DBI::dbDisconnect(dest)

    # requesting a missing table fails with destep_mdb_schema_failed when
    # mdbtools CLI utilities are available (macOS/Linux)
    if (all(nzchar(Sys.which(c("mdb-tables", "mdb-schema", "mdb-export"))))) {
        expect_error(
            read__access_to_sqlite_mdbtools(
                path,
                tables = "NO_SUCH_DEST_TABLE"
            ),
            class = "destep_mdb_schema_failed"
        )
        expect_error(
            read__access_to_sqlite_mdbtools(
                path,
                tables = "NO_SUCH_DEST_TABLE",
                allow_missing = TRUE
            ),
            class = "destep_no_tables_to_convert"
        )
    }

    # allow_missing = TRUE intersects requested tables with existing Access tables
    scoped <- read__dest_tables(
        path,
        tables = c("WINDOW", "NO_SUCH_OPTIONAL_TABLE"),
        allow_missing = TRUE
    )
    on.exit(
        if (DBI::dbIsValid(scoped)) {
            DBI::dbDisconnect(scoped)
        },
        add = TRUE
    )
    expect_equal(DBI::dbListTables(scoped), "WINDOW")
    expect_equal(
        DBI::dbGetQuery(scoped, "SELECT COUNT(*) AS N FROM WINDOW")$N,
        45L
    )
    DBI::dbDisconnect(scoped)

    expect_error(
        read__dest_tables(
            path,
            tables = "NO_SUCH_OPTIONAL_TABLE",
            allow_missing = TRUE
        ),
        class = "destep_no_tables_to_convert"
    )
})

test_that("read__parse_mdb_schemas splits multi-table schema output cleanly", {
    expect_equal(
        read__parse_mdb_schemas(character()),
        structure(character(), names = character())
    )

    lines <- c(
        "-- MDB Tools header comment",
        "",
        "CREATE TABLE `ROOM`",
        " (",
        "\t`ID`\tINTEGER,",
        "\t`NAME`\tvarchar",
        ");",
        "CREATE INDEX idx_room ON `ROOM` (`ID`);",
        "",
        "CREATE TABLE `Conversion Errors`",
        " (",
        "\t`Object Name`\tvarchar,",
        "\t`Payload`\tBLOB",
        ");",
        "CREATE TABLE \"QUOTED_TBL\" (",
        "\t\"A\"\tINTEGER",
        ");",
        "CREATE TABLE [BRACKET_TBL] (",
        "\t[B]\tREAL",
        ");"
    )

    parsed <- read__parse_mdb_schemas(lines)
    expect_equal(
        names(parsed),
        c("ROOM", "Conversion Errors", "QUOTED_TBL", "BRACKET_TBL")
    )
    expect_false(grepl("CREATE INDEX", parsed[["ROOM"]], fixed = TRUE))
    expect_true(grepl("BLOB", parsed[["Conversion Errors"]], fixed = TRUE))

    conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn), add = TRUE)
    for (ddl in parsed) {
        DBI::dbExecute(conn, ddl)
    }
    expect_setequal(DBI::dbListTables(conn), names(parsed))
})

test_that("read__split_mdb_inserts preserves newlines, BLOBs, and batches single-row inserts", {
    expect_equal(read__split_mdb_inserts(character()), character())
    expect_equal(read__split_mdb_inserts("   \n"), character())

    # Single statement with embedded newline in UTF-8 string and hex BLOB
    single <- paste0(
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES ",
        "(1,\"空房间\n（库房）\",X'0102ff'), (2,\"quote\"\"here;\",NULL);\n"
    )
    out_single <- read__split_mdb_inserts(single)
    expect_length(out_single, 1L)
    expect_identical(out_single, single)

    # Single-row INSERTs (older mdbtools style) are batched into multi-row VALUES
    rows <- paste0(
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (",
        1:5,
        ",\"",
        c("甲", "乙\n丙", "a;b", "", "丁"),
        "\",",
        c("X'0a0b'", "NULL", "X'ff'", "NULL", "X'00'"),
        ");"
    )
    batched <- read__split_mdb_inserts(
        paste(rows, collapse = "\n"),
        batch_size = 2L
    )
    expect_length(batched, 3L)

    conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn), add = TRUE)
    DBI::dbExecute(
        conn,
        "CREATE TABLE `T` (`ID` INTEGER, `NAME` varchar, `DATA` BLOB)"
    )
    for (stmt in batched) {
        DBI::dbExecute(conn, stmt)
    }
    res <- DBI::dbReadTable(conn, "T")
    expect_equal(res$ID, 1:5)
    expect_equal(res$NAME, c("甲", "乙\n丙", "a;b", "", "丁"))
    expect_identical(res$DATA[[1L]], as.raw(c(0x0a, 0x0b)))
    expect_null(res$DATA[[2L]])
    expect_identical(res$DATA[[3L]], as.raw(0xff))

    # Already-batched multi-row statements stay as separate batches
    multi <- paste(
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (1,\"a\",NULL), (2,\"b\",NULL);",
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (3,\"c\",NULL), (4,\"d\",NULL);",
        sep = "\n"
    )
    out_multi <- read__split_mdb_inserts(multi, batch_size = 10L)
    expect_length(out_multi, 2L)

    # Single-pass delimiter detection handles CRLF and compact ';' separators
    multi_crlf <- paste(
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (1,\"a\",NULL);",
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (2,\"b\",NULL);",
        sep = "\r\n"
    )
    out_crlf <- read__split_mdb_inserts(multi_crlf, batch_size = 1L)
    expect_length(out_crlf, 2L)
    expect_true(all(startsWith(out_crlf, "INSERT INTO `T`")))
    expect_true(all(endsWith(out_crlf, ";")))

    multi_compact <- paste0(
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (1,\"a\",NULL);",
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (2,\"b\",NULL);"
    )
    out_compact <- read__split_mdb_inserts(multi_compact, batch_size = 1L)
    expect_length(out_compact, 2L)
    expect_true(all(startsWith(out_compact, "INSERT INTO `T`")))
    expect_true(all(endsWith(out_compact, ";")))

    # Empty string, mixed delimiters, UTF-8 table names, and large hex BLOBs
    expect_equal(read__split_mdb_inserts(""), character())
    blob_hex <- paste0(
        "X'",
        paste(rep("0123456789abcdef", 1095L), collapse = ""),
        "'"
    )
    utf8_rows <- paste0(
        "INSERT INTO `\u8868T` (`ID`, `NAME`, `DATA`) VALUES (",
        1:3,
        ",\"",
        c("semi;colon;\nnewline", "\u7a7a\u8c03\u65f6\u95f4\u8868", "plain"),
        "\",",
        c(blob_hex, "NULL", blob_hex),
        ");"
    )
    mixed_sql <- paste0(
        utf8_rows[[1L]],
        "\r\n",
        utf8_rows[[2L]],
        "\n",
        utf8_rows[[3L]],
        "\n"
    )
    mixed_batched <- read__split_mdb_inserts(mixed_sql, batch_size = 2L)
    expect_length(mixed_batched, 2L)

    conn2 <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn2), add = TRUE)
    DBI::dbExecute(
        conn2,
        "CREATE TABLE `\u8868T` (`ID` INTEGER, `NAME` varchar, `DATA` BLOB)"
    )
    for (stmt in mixed_batched) {
        DBI::dbExecute(conn2, stmt)
    }
    res2 <- DBI::dbReadTable(conn2, "\u8868T")
    expect_equal(res2$ID, 1:3)
    expect_equal(
        res2$NAME,
        c("semi;colon;\nnewline", "\u7a7a\u8c03\u65f6\u95f4\u8868", "plain")
    )
    expect_equal(length(res2$DATA[[1L]]), 8760L)
    expect_null(res2$DATA[[2L]])
    expect_identical(res2$DATA[[1L]], res2$DATA[[3L]])
})

test_that("read__execute_mdb_sql_file streams chunks across UTF-8, delimiter, and BLOB boundaries", {
    conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(conn), add = TRUE)
    DBI::dbExecute(
        conn,
        "CREATE TABLE `T` (`ID` INTEGER, `NAME` varchar, `DATA` BLOB)"
    )

    # Empty and whitespace-only files execute zero statements cleanly.
    empty_file <- tempfile("destep-empty-", fileext = ".sql")
    ws_file <- tempfile("destep-ws-", fileext = ".sql")
    on.exit(unlink(c(empty_file, ws_file)), add = TRUE)
    file.create(empty_file)
    writeBin(charToRaw(paste(rep(" \n", 40L), collapse = "")), ws_file)
    expect_identical(read__execute_mdb_sql_file(conn, empty_file), 0L)
    expect_identical(
        read__execute_mdb_sql_file(conn, ws_file, chunk_bytes = 23L),
        0L
    )

    # Tiny chunk_bytes = 37 forces splits inside multi-byte UTF-8 chars, inside
    # ";\nINSERT INTO " delimiters, and across multi-chunk hex BLOB rows.
    blob_hex <- paste0("X'", paste(rep("deadbeef", 64L), collapse = ""), "'")
    rows <- paste0(
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES (",
        1:5,
        ",\"",
        c(
            "\u7532",
            "\u4e59\n\u4e19;semi",
            "\u7a7a\u8c03\u623f\u95f4",
            "",
            "\u4e01"
        ),
        "\",",
        c("X'0a0b'", "NULL", blob_hex, "NULL", "X'ff'"),
        ");"
    )
    sql_file <- tempfile("destep-chunked-", fileext = ".sql")
    on.exit(unlink(sql_file), add = TRUE)
    writeBin(charToRaw(paste0(paste(rows, collapse = "\n"), "\n")), sql_file)

    read__execute_mdb_sql_file(
        conn,
        sql_file,
        batch_size = 2L,
        chunk_bytes = 37L
    )
    res <- DBI::dbReadTable(conn, "T")
    expect_equal(res$ID, 1:5)
    expect_equal(
        res$NAME,
        c(
            "\u7532",
            "\u4e59\n\u4e19;semi",
            "\u7a7a\u8c03\u623f\u95f4",
            "",
            "\u4e01"
        )
    )
    expect_identical(res$DATA[[1L]], as.raw(c(0x0a, 0x0b)))
    expect_null(res$DATA[[2L]])
    expect_equal(length(res$DATA[[3L]]), 256L)
    expect_identical(res$DATA[[5L]], as.raw(0xff))

    # Single large statement spanning multiple chunks (modern mdbtools style).
    DBI::dbExecute(conn, "DELETE FROM `T`")
    single_file <- tempfile("destep-single-chunked-", fileext = ".sql")
    on.exit(unlink(single_file), add = TRUE)
    single_sql <- paste0(
        "INSERT INTO `T` (`ID`, `NAME`, `DATA`) VALUES ",
        "(10,\"\u5355\u884c\n\u6d4b\u8bd5\",",
        blob_hex,
        "), (11,\"semi;ok\",NULL);\n"
    )
    writeBin(charToRaw(single_sql), single_file)
    read__execute_mdb_sql_file(conn, single_file, chunk_bytes = 37L)
    res_single <- DBI::dbReadTable(conn, "T")
    expect_equal(res_single$ID, c(10L, 11L))
    expect_equal(res_single$NAME, c("\u5355\u884c\n\u6d4b\u8bd5", "semi;ok"))
    expect_equal(length(res_single$DATA[[1L]]), 256L)
})

test_that("read__access_to_sqlite_odbc requests base tables and preserves verbatim column names", {
    seen <- new.env(parent = emptyenv())
    seen$table_type <- NULL
    seen$check_names <- logical()
    mock_con <- structure(list(), class = "destep_mock_odbc")
    orig_connect <- DBI::dbConnect
    orig_disconnect <- DBI::dbDisconnect
    orig_list_tables <- DBI::dbListTables
    orig_read_table <- DBI::dbReadTable

    testthat::local_mocked_bindings(
        odbcListDrivers = function(...) {
            data.frame(
                name = c(
                    "Microsoft Access Driver (*.mdb, *.accdb)",
                    "MDBTools Driver"
                ),
                stringsAsFactors = FALSE
            )
        },
        odbc = function(...) "mock_odbc_drv",
        .package = "odbc"
    )
    testthat::local_mocked_bindings(
        dbConnect = function(drv, ...) {
            if (identical(drv, "mock_odbc_drv")) {
                return(mock_con)
            }
            orig_connect(drv, ...)
        },
        dbDisconnect = function(conn, ...) {
            if (inherits(conn, "destep_mock_odbc")) {
                return(TRUE)
            }
            orig_disconnect(conn, ...)
        },
        dbListTables = function(conn, table_type = NULL, ...) {
            if (inherits(conn, "destep_mock_odbc")) {
                seen$table_type <- table_type
                return(c("ROOM", "Conversion Errors", "MSysObjects"))
            }
            orig_list_tables(conn, ...)
        },
        dbReadTable = function(conn, name, check.names = TRUE, ...) {
            if (inherits(conn, "destep_mock_odbc")) {
                seen$check_names <- c(seen$check_names, check.names)
                if (identical(name, "Conversion Errors")) {
                    return(stats::setNames(
                        data.frame(
                            "Table",
                            "ROOM",
                            "ok",
                            stringsAsFactors = FALSE
                        ),
                        c("Object Type", "Object Name", "Error Description")
                    ))
                }
                return(data.frame(ID = 1L))
            }
            orig_read_table(conn, name, check.names = check.names, ...)
        },
        .package = "DBI"
    )

    out <- read__access_to_sqlite_odbc("dummy.accdb", sqlite = ":memory:")
    on.exit(DBI::dbDisconnect(out), add = TRUE)

    expect_identical(seen$table_type, "TABLE")
    expect_identical(seen$check_names, c(FALSE, FALSE))
    expect_setequal(DBI::dbListTables(out), c("ROOM", "Conversion Errors"))
    expect_identical(
        DBI::dbListFields(out, "Conversion Errors"),
        c("Object Type", "Object Name", "Error Description")
    )
})
