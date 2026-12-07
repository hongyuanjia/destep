test_that("db_open_source validates inputs and tracks source provenance", {
    mem <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(
        if (DBI::dbIsValid(mem)) {
            DBI::dbDisconnect(mem)
        },
        add = TRUE
    )

    src_conn <- db_open_source(mem)
    expect_identical(src_conn$conn, mem)
    expect_false(src_conn$own)
    expect_false(src_conn$ephemeral)
    expect_null(src_conn$path)
    expect_equal(src_conn$source_type, "connection")

    expect_error(
        db_open_source(mem, tables = character()),
        "`tables`",
        class = "destep_invalid_table_names"
    )
    expect_error(
        db_open_source(mem, tables = c("ROOM", NA_character_)),
        "`tables`",
        class = "destep_invalid_table_names"
    )
    expect_error(
        db_open_source(mem, tables = c("ROOM", "")),
        "`tables`",
        class = "destep_invalid_table_names"
    )
    expect_error(
        db_open_source(mem, tables = 1L),
        "`tables`",
        class = "destep_invalid_table_names"
    )
    expect_error(
        db_open_source(123),
        class = "destep_invalid_source"
    )
    expect_error(
        db_open_source(""),
        class = "destep_invalid_source"
    )
    expect_error(
        db_open_source(mem, verbose = "yes"),
        class = "destep_invalid_argument"
    )
    expect_error(
        db_open_source(mem, verbose = NA),
        class = "destep_invalid_argument"
    )
    expect_error(
        db_open_source(tempfile(fileext = ".sqlite")),
        class = "destep_source_file_not_found"
    )

    # Reject directories, empty files, and non-SQLite regular files upfront
    err_dir <- expect_error(
        db_open_source(tempdir()),
        class = "destep_invalid_source_format"
    )
    expect_s3_class(err_dir, "destep_error")

    fake_accdb_dir <- tempfile("destep-dir-", fileext = ".accdb")
    dir.create(fake_accdb_dir)
    on.exit(unlink(fake_accdb_dir, recursive = TRUE), add = TRUE)
    expect_error(
        db_open_source(fake_accdb_dir),
        class = "destep_invalid_source_format"
    )

    empty_file <- tempfile("destep-empty-", fileext = ".sqlite")
    file.create(empty_file)
    on.exit(unlink(empty_file), add = TRUE)
    expect_error(
        db_open_source(empty_file),
        class = "destep_invalid_source_format"
    )

    csv_file <- tempfile("destep-not-sqlite-", fileext = ".csv")
    writeLines(c("id,name", "1,room"), csv_file)
    on.exit(unlink(csv_file), add = TRUE)
    expect_error(
        db_open_source(csv_file),
        class = "destep_invalid_source_format"
    )

    # Reject unreadable regular SQLite files when permissions block reading
    if (.Platform$OS.type == "unix") {
        unreadable_sql <- tempfile("destep-unreadable-", fileext = ".sqlite")
        seed_unreadable <- DBI::dbConnect(RSQLite::SQLite(), unreadable_sql)
        DBI::dbExecute(seed_unreadable, "CREATE TABLE T (ID INTEGER)")
        DBI::dbDisconnect(seed_unreadable)
        Sys.chmod(unreadable_sql, mode = "000")
        on.exit(
            {
                if (file.exists(unreadable_sql)) {
                    Sys.chmod(unreadable_sql, mode = "644")
                    unlink(unreadable_sql)
                }
            },
            add = TRUE
        )
        if (file.access(unreadable_sql, mode = 4L) != 0L) {
            expect_error(
                db_open_source(unreadable_sql),
                class = "destep_invalid_source_format"
            )
        }
    }

    # Valid SQLite 3 files with 0 tables still open cleanly
    empty_sqlite <- tempfile("destep-zero-tables-", fileext = ".sqlite")
    on.exit(unlink(empty_sqlite), add = TRUE)
    seed_empty <- DBI::dbConnect(RSQLite::SQLite(), empty_sqlite)
    DBI::dbExecute(seed_empty, "CREATE TABLE TMP_INIT (ID INTEGER)")
    DBI::dbExecute(seed_empty, "DROP TABLE TMP_INIT")
    DBI::dbDisconnect(seed_empty)

    src_empty_sql <- db_open_source(empty_sqlite)
    on.exit(
        if (DBI::dbIsValid(src_empty_sql$conn)) {
            DBI::dbDisconnect(src_empty_sql$conn)
        },
        add = TRUE
    )
    expect_equal(src_empty_sql$source_type, "sqlite")
    expect_equal(db_list_tables(src_empty_sql$conn), character())

    DBI::dbDisconnect(mem)
    expect_error(
        db_open_source(mem),
        "valid DBI connection",
        class = "destep_invalid_source_connection"
    )

    sqlite_path <- tempfile("destep-src-", fileext = ".sqlite")
    on.exit(unlink(sqlite_path), add = TRUE)
    seed <- DBI::dbConnect(RSQLite::SQLite(), sqlite_path)
    DBI::dbExecute(seed, "CREATE TABLE ROOM (ID INTEGER, NAME TEXT)")
    DBI::dbDisconnect(seed)

    src_file <- db_open_source(sqlite_path)
    on.exit(
        if (DBI::dbIsValid(src_file$conn)) {
            DBI::dbDisconnect(src_file$conn)
        },
        add = TRUE
    )
    expect_true(src_file$own)
    expect_false(src_file$ephemeral)
    expect_equal(
        src_file$path,
        normalizePath(sqlite_path, winslash = "/", mustWork = TRUE)
    )
    expect_equal(src_file$source_type, "sqlite")
})

test_that("db__prepare_working_copy isolates file-backed SQLite via read-only ATTACH and TEMP overlays", {
    sqlite_path <- tempfile("destep space #1 %20-", fileext = ".sqlite")
    on.exit(unlink(sqlite_path), add = TRUE)

    seed <- DBI::dbConnect(RSQLite::SQLite(), sqlite_path)
    DBI::dbExecute(
        seed,
        "CREATE TABLE BUILDING (BUILDING_ID INTEGER, NAME TEXT)"
    )
    DBI::dbExecute(seed, "INSERT INTO BUILDING VALUES (1, 'Tower A')")
    DBI::dbExecute(
        seed,
        "CREATE TABLE ROOM (ID INTEGER, BUILDING_ID INTEGER, NAME TEXT)"
    )
    DBI::dbExecute(seed, "INSERT INTO ROOM VALUES (10, 1, '.')")
    DBI::dbExecute(seed, "CREATE TABLE EMPTY_TBL (ID INTEGER)")
    DBI::dbExecute(
        seed,
        "CREATE TABLE SCHEDULE_YEAR (SCHEDULE_ID INTEGER, NAME TEXT, DATA BLOB)"
    )
    DBI::dbExecute(
        seed,
        "INSERT INTO SCHEDULE_YEAR VALUES (1, 'Sched 1', X'01020304')"
    )
    DBI::dbDisconnect(seed)

    md5_before <- unname(tools::md5sum(sqlite_path))

    source <- db_open_source(sqlite_path)
    on.exit(
        if (DBI::dbIsValid(source$conn)) {
            DBI::dbDisconnect(source$conn)
        },
        add = TRUE
    )

    work <- db__prepare_working_copy(
        source,
        copy = TRUE,
        mutable_tables = c("ROOM", "EMPTY_TBL", "OPTIONAL_MISSING_TBL")
    )
    on.exit(
        if (isTRUE(work$own) && DBI::dbIsValid(work$conn)) {
            DBI::dbDisconnect(work$conn)
        },
        add = TRUE
    )

    expect_true(work$own)
    expect_equal(work$strategy, "attach_temp")
    # Only existing mutable tables are materialized as TEMP tables
    expect_setequal(DBI::dbListTables(work$conn), c("ROOM", "EMPTY_TBL"))

    # Metadata helpers see both TEMP and attached read-only src tables seamlessly
    expected_tables <- c("BUILDING", "ROOM", "EMPTY_TBL", "SCHEDULE_YEAR")
    expect_setequal(db_list_tables(work$conn), expected_tables)
    expect_equal(length(db_list_tables(work$conn)), length(expected_tables))
    expect_true(db__table_exists(work$conn, "ROOM"))
    expect_true(db__table_exists(work$conn, "SCHEDULE_YEAR"))
    expect_false(db__table_exists(work$conn, "OPTIONAL_MISSING_TBL"))
    expect_false(db__table_exists(work$conn, ""))
    expect_true(db_has_rows(work$conn, "ROOM"))
    expect_true(db_has_rows(work$conn, "SCHEDULE_YEAR"))
    expect_false(db_has_rows(work$conn, "EMPTY_TBL"))
    expect_false(db_has_rows(work$conn, "NO_SUCH_TABLE"))
    expect_true(db_has_schema(
        work$conn,
        list(
            ROOM = c("ID", "NAME"),
            SCHEDULE_YEAR = c("SCHEDULE_ID", "DATA")
        )
    ))
    expect_true(db_assert_schema(
        work$conn,
        list(BUILDING = c("BUILDING_ID", "NAME"), ROOM = "ID")
    ))
    expect_error(
        db_assert_schema(
            work$conn,
            list(
                NO_SUCH_TABLE = "ID",
                BUILDING = c("BUILDING_ID", "MISSING_COL")
            ),
            context = "test check"
        ),
        "test check: NO_SUCH_TABLE table is missing; BUILDING is missing required field\\(s\\): MISSING_COL",
        class = "destep_invalid_source_schema"
    )

    # Mutating a TEMP table inside a transaction updates only the working copy
    DBI::dbWithTransaction(work$conn, {
        DBI::dbExecute(
            work$conn,
            "UPDATE ROOM SET NAME = 'Office 1' WHERE ID = 10"
        )
    })
    joined <- DBI::dbGetQuery(
        work$conn,
        paste(
            "SELECT R.NAME AS ROOM_NAME, B.NAME AS BLDG_NAME",
            "FROM ROOM R INNER JOIN BUILDING B ON R.BUILDING_ID = B.BUILDING_ID"
        )
    )
    expect_equal(joined$ROOM_NAME, "Office 1")
    expect_equal(joined$BLDG_NAME, "Tower A")

    # Read-only BLOB table in src is readable without copying and rejects writes
    blob_row <- DBI::dbGetQuery(
        work$conn,
        "SELECT SCHEDULE_ID, DATA FROM SCHEDULE_YEAR"
    )
    expect_identical(blob_row$DATA[[1L]], as.raw(c(0x01, 0x02, 0x03, 0x04)))
    expect_error(
        DBI::dbExecute(work$conn, "UPDATE SCHEDULE_YEAR SET NAME = 'hack'"),
        "readonly"
    )

    # Conversion cache over attach_temp exposes both TEMP and src tables
    conv__cache_init(work$conn)
    on.exit(conv__cache_clear(work$conn), add = TRUE, after = FALSE)
    expect_setequal(db_list_tables(work$conn), expected_tables)
    expect_true(db__table_exists(work$conn, "SCHEDULE_YEAR"))
    expect_true(db_has_rows(work$conn, "SCHEDULE_YEAR"))
    expect_false(db_has_rows(work$conn, "EMPTY_TBL"))
    expect_equal(
        db_list_fields(work$conn, "SCHEDULE_YEAR"),
        c("SCHEDULE_ID", "NAME", "DATA")
    )

    # Original connection and on-disk SQLite file remain 100% untouched
    expect_equal(
        DBI::dbGetQuery(
            source$conn,
            "SELECT NAME FROM ROOM WHERE ID = 10"
        )$NAME,
        "."
    )
    DBI::dbDisconnect(work$conn)
    DBI::dbDisconnect(source$conn)
    expect_identical(unname(tools::md5sum(sqlite_path)), md5_before)
})

test_that("db__prepare_working_copy handles direct, zero_copy, sqlite_copy, and empty mutable_tables", {
    # Ephemeral owned :memory: source uses zero-copy path
    ephemeral_conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(
        if (DBI::dbIsValid(ephemeral_conn)) {
            DBI::dbDisconnect(ephemeral_conn)
        },
        add = TRUE
    )
    DBI::dbExecute(ephemeral_conn, "CREATE TABLE ROOM (ID INTEGER, NAME TEXT)")
    DBI::dbExecute(ephemeral_conn, "INSERT INTO ROOM VALUES (1, 'R1')")

    ephemeral_src <- list(
        conn = ephemeral_conn,
        own = TRUE,
        ephemeral = TRUE,
        path = NULL,
        source_type = "access"
    )
    work_zero <- db__prepare_working_copy(
        ephemeral_src,
        copy = TRUE,
        mutable_tables = "ROOM"
    )
    expect_identical(work_zero$conn, ephemeral_conn)
    expect_false(work_zero$own)
    expect_equal(work_zero$strategy, "zero_copy")

    # copy = FALSE always uses direct strategy without owning a new connection
    work_direct <- db__prepare_working_copy(ephemeral_src, copy = FALSE)
    expect_identical(work_direct$conn, ephemeral_conn)
    expect_false(work_direct$own)
    expect_equal(work_direct$strategy, "direct")

    # Caller-owned DBIConnection keeps full sqliteCopyDatabase() isolation
    caller_src <- db_open_source(ephemeral_conn)
    work_copy <- db__prepare_working_copy(
        caller_src,
        copy = TRUE,
        mutable_tables = "ROOM"
    )
    on.exit(
        if (DBI::dbIsValid(work_copy$conn)) {
            DBI::dbDisconnect(work_copy$conn)
        },
        add = TRUE
    )
    expect_true(work_copy$own)
    expect_equal(work_copy$strategy, "sqlite_copy")
    DBI::dbExecute(work_copy$conn, "UPDATE ROOM SET NAME = 'Changed'")
    expect_equal(DBI::dbReadTable(ephemeral_conn, "ROOM")$NAME, "R1")
    expect_equal(DBI::dbReadTable(work_copy$conn, "ROOM")$NAME, "Changed")

    # File-backed SQLite with mutable_tables = character(0) creates 0 TEMP tables
    sqlite_path <- tempfile("destep-ro-", fileext = ".sqlite")
    on.exit(unlink(sqlite_path), add = TRUE)
    seed <- DBI::dbConnect(RSQLite::SQLite(), sqlite_path)
    DBI::dbExecute(seed, "CREATE TABLE T (ID INTEGER)")
    DBI::dbExecute(seed, "INSERT INTO T VALUES (42)")
    DBI::dbDisconnect(seed)

    file_src <- db_open_source(sqlite_path)
    on.exit(
        if (DBI::dbIsValid(file_src$conn)) {
            DBI::dbDisconnect(file_src$conn)
        },
        add = TRUE
    )
    work_ro <- db__prepare_working_copy(
        file_src,
        copy = TRUE,
        mutable_tables = character()
    )
    on.exit(
        if (DBI::dbIsValid(work_ro$conn)) {
            DBI::dbDisconnect(work_ro$conn)
        },
        add = TRUE
    )
    expect_equal(work_ro$strategy, "attach_temp")
    expect_equal(DBI::dbListTables(work_ro$conn), character())
    expect_equal(db_list_tables(work_ro$conn), "T")
    expect_equal(DBI::dbGetQuery(work_ro$conn, "SELECT ID FROM T")$ID, 42L)

    # File-backed SQLite with mutable_tables = NULL falls back to sqlite_copy
    work_full <- db__prepare_working_copy(file_src, copy = TRUE)
    on.exit(
        if (DBI::dbIsValid(work_full$conn)) {
            DBI::dbDisconnect(work_full$conn)
        },
        add = TRUE
    )
    expect_equal(work_full$strategy, "sqlite_copy")
    expect_true(work_full$own)
    DBI::dbExecute(work_full$conn, "UPDATE T SET ID = 99")
    expect_equal(DBI::dbGetQuery(file_src$conn, "SELECT ID FROM T")$ID, 42L)
})

test_that("db_open_source scopes Access tables and prepares zero-copy working copy", {
    skip_on_cran()
    path <- ensure_dest_test_file()

    # Requesting existing + missing optional tables intersects cleanly
    source <- db_open_source(
        path,
        tables = c(
            "CLIMATE_DATA",
            "ENVIRONMENT",
            "SYS_CITY",
            "OPTIONAL_NONEXISTENT_TABLE"
        )
    )
    on.exit(
        if (DBI::dbIsValid(source$conn)) {
            DBI::dbDisconnect(source$conn)
        },
        add = TRUE
    )
    expect_true(source$own)
    expect_true(source$ephemeral)
    expect_null(source$path)
    expect_equal(source$source_type, "access")
    expect_setequal(
        db_list_tables(source$conn),
        c("CLIMATE_DATA", "ENVIRONMENT", "SYS_CITY")
    )
    expect_equal(
        DBI::dbGetQuery(
            source$conn,
            "SELECT COUNT(*) AS N FROM CLIMATE_DATA"
        )$N,
        8760L
    )

    # Ephemeral Access source reuses connection with zero copy
    work <- db__prepare_working_copy(
        source,
        copy = TRUE,
        mutable_tables = c("ENVIRONMENT")
    )
    expect_identical(work$conn, source$conn)
    expect_false(work$own)
    expect_equal(work$strategy, "zero_copy")

    # Requesting only non-existent tables fails cleanly
    expect_error(
        db_open_source(
            path,
            tables = c("NO_SUCH_TABLE_A", "NO_SUCH_TABLE_B")
        ),
        class = "destep_no_tables_to_convert"
    )

    # verbose = TRUE forwards progress reporting to Access ingestion
    expect_message(
        src_verbose <- db_open_source(
            path,
            tables = "ENVIRONMENT",
            verbose = TRUE
        )
    )
    on.exit(
        if (DBI::dbIsValid(src_verbose$conn)) {
            DBI::dbDisconnect(src_verbose$conn)
        },
        add = TRUE
    )
    expect_equal(db_list_tables(src_verbose$conn), "ENVIRONMENT")
})

test_that("db_open_source forwards verbose and tables to Access ingestion", {
    fake_accdb <- tempfile("destep-mock-", fileext = ".accdb")
    file.create(fake_accdb)
    on.exit(unlink(fake_accdb), add = TRUE)

    calls <- list()
    local_mocked_bindings(
        read__dest_tables = function(
            accdb,
            tables = NULL,
            sqlite = ":memory:",
            verbose = FALSE,
            drop = TRUE,
            allow_missing = FALSE
        ) {
            calls[[length(calls) + 1L]] <<- list(
                accdb = accdb,
                tables = tables,
                sqlite = sqlite,
                verbose = verbose,
                allow_missing = allow_missing
            )
            DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        }
    )

    src_quiet <- db_open_source(fake_accdb, tables = c("ROOM", "ROOM"))
    on.exit(DBI::dbDisconnect(src_quiet$conn), add = TRUE)
    expect_equal(src_quiet$source_type, "access")
    expect_true(src_quiet$own)
    expect_true(src_quiet$ephemeral)

    src_verbose <- db_open_source(fake_accdb, verbose = TRUE)
    on.exit(DBI::dbDisconnect(src_verbose$conn), add = TRUE)

    expect_length(calls, 2L)
    expect_false(calls[[1L]]$verbose)
    expect_identical(calls[[1L]]$tables, "ROOM")
    expect_true(calls[[1L]]$allow_missing)
    expect_true(calls[[2L]]$verbose)
    expect_null(calls[[2L]]$tables)
    expect_false(calls[[2L]]$allow_missing)

    # Verify to_idf(verbose = TRUE) forwards verbose to db_open_source()
    captured_verbose <- NULL
    local_mocked_bindings(
        db_open_source = function(path, tables = NULL, verbose = FALSE) {
            captured_verbose <<- verbose
            abort("stop_after_open", class = "destep_test_sentinel")
        }
    )
    expect_error(
        suppressMessages(to_idf(fake_accdb, ver = "23.1", verbose = TRUE)),
        class = "destep_test_sentinel"
    )
    expect_true(captured_verbose)
})

test_that("db__prepare_working_copy works on the real SQLite fixture without touching disk", {
    skip_on_cran()
    path_sql <- destep_test_fixture_file(
        "CoA_Chongqin_2015.sql",
        "DESTEP_TEST_SQLITE"
    )
    if (!file.exists(path_sql)) {
        skip("Real DeST SQLite fixture is not available.")
    }

    md5_before <- unname(tools::md5sum(path_sql))
    source <- db_open_source(path_sql)
    on.exit(
        if (DBI::dbIsValid(source$conn)) {
            DBI::dbDisconnect(source$conn)
        },
        add = TRUE
    )

    mutable <- setdiff(conv__used_name_tables(), "SCHEDULE_YEAR")
    work <- db__prepare_working_copy(
        source,
        copy = TRUE,
        mutable_tables = mutable
    )
    on.exit(
        if (isTRUE(work$own) && DBI::dbIsValid(work$conn)) {
            DBI::dbDisconnect(work$conn)
        },
        add = TRUE
    )

    expect_equal(work$strategy, "attach_temp")
    expect_false("SCHEDULE_YEAR" %in% DBI::dbListTables(work$conn))
    expect_setequal(
        db_list_tables(work$conn),
        DBI::dbListTables(source$conn)
    )

    # Binding restoration and name normalization mutate TEMP tables cleanly
    window__restore_bindings(work$conn)
    conv__update_names(work$conn, tables = mutable)

    # Read-only SCHEDULE_YEAR BLOBs remain intact
    sched <- DBI::dbGetQuery(
        work$conn,
        "SELECT SCHEDULE_ID, DATA FROM SCHEDULE_YEAR LIMIT 3"
    )
    expect_equal(nrow(sched), 3L)
    expect_true(all(vapply(
        sched$DATA,
        function(x) is.raw(x) && length(x) > 0L,
        logical(1L)
    )))

    DBI::dbDisconnect(work$conn)
    DBI::dbDisconnect(source$conn)
    expect_identical(unname(tools::md5sum(path_sql)), md5_before)
})
