test_that("DeST schema catalog has the expected shape", {
    catalog <- schema__catalog()
    tables <- catalog$tables
    fields <- catalog$fields
    fields_cn <- schema__read_tsv("fields_cn.tsv")
    observations <- catalog$observations

    expect_named(catalog, c("tables", "fields", "observations"))
    expect_s3_class(tables, "data.frame")
    expect_s3_class(fields, "data.frame")
    expect_s3_class(fields_cn, "data.frame")
    expect_s3_class(observations, "data.frame")
    expect_named(
        tables,
        c(
            "table",
            "category",
            "status",
            "primary_key",
            "converter",
            "used_by",
            "energyplus_classes",
            "future_energyplus_classes",
            "candidate_energyplus_classes",
            "semantics",
            "notes"
        )
    )
    expect_named(
        fields,
        c("table", "field", "ordinal", "role", "semantics", "notes")
    )
    expect_named(
        fields_cn,
        c(
            "source_model",
            "table",
            "field",
            "ordinal",
            "description_cn"
        )
    )
    expect_named(observations, c("source_model", "table", "rows", "notes"))
    expect_gt(nrow(tables), 0L)
    expect_gt(nrow(fields), 0L)
    expect_gt(nrow(fields_cn), 0L)
    expect_gt(nrow(observations), 0L)
    expect_equal(anyDuplicated(tables$table), 0L)
    expect_equal(
        anyDuplicated(paste(fields$table, fields$field, sep = "\r")),
        0L
    )
    expect_equal(
        anyDuplicated(paste(
            fields_cn$source_model,
            fields_cn$table,
            fields_cn$field,
            sep = "\r"
        )),
        0L
    )
    expect_equal(
        anyDuplicated(paste(
            observations$source_model,
            observations$table,
            sep = "\r"
        )),
        0L
    )
    expect_true(all(fields$table %in% tables$table))
    expect_true(all(nzchar(tables$semantics)))
    expect_false(any(grepl("[\u4e00-\u9fff]", tables$semantics)))
    expect_true(all(nzchar(fields$semantics)))
    expect_false(any(grepl("[\u4e00-\u9fff]", fields$semantics)))
    expect_true(all(observations$table %in% tables$table))

    field_cn_ordinal <- suppressWarnings(as.integer(fields_cn$ordinal))
    expect_false(anyNA(field_cn_ordinal))
    for (field_group in split(
        fields_cn,
        paste(fields_cn$source_model, fields_cn$table)
    )) {
        expect_equal(
            as.integer(field_group$ordinal),
            seq_len(nrow(field_group))
        )
    }

    fixture_fields_cn <- fields_cn[
        fields_cn$source_model == "CoA_Chongqin_2015",
    ]
    catalog_field_key <- paste(fields$table, fields$field, sep = "\r")
    fixture_field_key <- paste(
        fixture_fields_cn$table,
        fixture_fields_cn$field,
        sep = "\r"
    )
    expect_true(all(catalog_field_key %in% fixture_field_key))
    expect_equal(
        fixture_fields_cn$description_cn[
            fixture_fields_cn$table == "ROOM_RELATION" &
                fixture_fields_cn$field == "VENT_TYPE"
        ],
        "通风定义的含义：0:换气次数；1:附加换气次数范围"
    )
    expect_equal(
        fixture_fields_cn$description_cn[
            fixture_fields_cn$table == "ROOM" &
                fixture_fields_cn$field == "TYPE"
        ],
        "房间类型(用于人员负荷的参考) 对应ROOM_TYPE_DATA表"
    )
    expect_equal(
        fixture_fields_cn$description_cn[
            fixture_fields_cn$table == "ROOM" &
                fixture_fields_cn$field == "AREA"
        ],
        "面积（单位：m2）"
    )

    required_tables <- c(
        "BUILDING",
        "ENVIRONMENT",
        "STOREY",
        "ROOM",
        "SURFACE",
        "ROOM_TYPE_DATA",
        "ROOM_RELATION",
        "MAIN_ENCLOSURE",
        "PLANE",
        "GEOMETRY",
        "LOOP_POINT",
        "POINT",
        "SCHEDULE_YEAR",
        "WINDOW",
        "OCCUPANT_GAINS",
        "LIGHT_GAINS",
        "EQUIPMENT_GAINS"
    )
    expect_true(all(required_tables %in% tables$table))

    converted_tables <- tables$table[tables$status == "converted"]
    expect_true(all(
        c(
            "BUILDING",
            "ENVIRONMENT",
            "ROOM",
            "SURFACE",
            "MAIN_ENCLOSURE",
            "SCHEDULE_YEAR",
            "WINDOW",
            "DOOR",
            "SYS_DOOR",
            "SHADING",
            "ROOM_GROUP",
            "ROOM_TYPE_DATA",
            "ROOM_RELATION",
            "WINDOW_TYPE_DATA",
            "CLIMATE_DATA",
            "GROUND_DATA",
            "AC_SYS",
            "AHU"
        ) %in%
            converted_tables
    ))
    expect_false(any(
        c(
            "SYS_WINDOW",
            "OCCUPANT_GAINS",
            "LIGHT_GAINS",
            "EQUIPMENT_GAINS"
        ) %in%
            converted_tables
    ))
    expect_match(
        tables$energyplus_classes[tables$table == "ROOM_RELATION"],
        "ZoneCrossMixing",
        fixed = TRUE
    )
    expect_match(
        tables$energyplus_classes[tables$table == "SHADING"],
        "Shading:Building:Detailed",
        fixed = TRUE
    )
    expect_match(
        tables$energyplus_classes[tables$table == "SURFACE"],
        "Shading:Building:Detailed",
        fixed = TRUE
    )

    for (table_name in tables$table) {
        # DeST native tables use UPPER_SNAKE_CASE; "Conversion Errors" is the
        # Microsoft Access .mdb->.accdb upgrade log present in 18 prototypes.
        expect_true(
            grepl("^[A-Z0-9_]+$", table_name) ||
                identical(table_name, "Conversion Errors")
        )
        expect_gt(sum(fields$table == table_name), 0L)
        expect_equal(
            as.integer(fields$ordinal[fields$table == table_name]),
            seq_len(sum(fields$table == table_name))
        )
    }
})

test_that("DeST schema catalog matches the real fixture schema", {
    skip_on_cran()
    catalog <- schema__catalog()
    tables <- catalog$tables
    fields <- catalog$fields
    observations <- catalog$observations

    dest <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    fixture_name <- "CoA_Chongqin_2015"
    fixture_tables <- DBI::dbListTables(dest)

    for (table_name in tables$table) {
        expect_true(table_name %in% fixture_tables)

        fixture_columns <- DBI::dbListFields(dest, table_name)
        catalog_columns <- fields$field[fields$table == table_name]
        expect_true(all(catalog_columns %in% fixture_columns))

        rows <- observations$rows[
            observations$table == table_name &
                observations$source_model == fixture_name
        ]
        if (length(rows) && nzchar(rows)) {
            count <- DBI::dbGetQuery(
                dest,
                sprintf("SELECT COUNT(*) AS N FROM `%s`", table_name)
            )$N[[1L]]
            expect_equal(count, as.integer(rows))
        }
    }
})

test_that("destep_schema_coverage summarizes ad hoc SQLite databases", {
    sqlite <- tempfile(fileext = ".sqlite")
    con <- DBI::dbConnect(RSQLite::SQLite(), sqlite)
    on.exit(
        {
            if (DBI::dbIsValid(con)) {
                DBI::dbDisconnect(con)
            }
        },
        add = TRUE
    )

    DBI::dbExecute(
        con,
        "CREATE TABLE BUILDING (BUILDING_ID INTEGER, NAME TEXT)"
    )
    DBI::dbExecute(con, "INSERT INTO BUILDING VALUES (1, 'Demo')")
    DBI::dbExecute(con, "CREATE TABLE CUSTOM_TABLE (ID INTEGER, VALUE TEXT)")
    DBI::dbExecute(con, "INSERT INTO CUSTOM_TABLE VALUES (1, 'x')")

    coverage <- destep_schema_coverage(con)

    expect_s3_class(coverage, "destep_schema_coverage")
    expect_named(coverage, c("tables", "fields"))
    printed <- capture.output(res <- print(coverage))
    expect_identical(res, coverage)
    expect_lte(length(printed), 8L)
    expect_true(any(grepl("<destep_schema_coverage>", printed, fixed = TRUE)))
    expect_true(any(grepl(
        "2 in database (2 non-empty) | 1 cataloged (1 converted, 0 supporting, 0 unsupported)",
        printed,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "1 uncataloged tables (1 non-empty)",
        printed,
        fixed = TRUE
    )))

    # Cataloged breakdown counts only cataloged DB tables (converted + supporting
    # + unsupported == cataloged) and keeps uncataloged DB tables separate.
    con_mix <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con_mix), add = TRUE)
    DBI::dbExecute(
        con_mix,
        "CREATE TABLE BUILDING (BUILDING_ID INTEGER, NAME TEXT)"
    )
    DBI::dbExecute(con_mix, "INSERT INTO BUILDING VALUES (1, 'Demo')")
    DBI::dbExecute(con_mix, "CREATE TABLE STOREY (ID INTEGER)")
    DBI::dbExecute(con_mix, "CREATE TABLE VRV_SOURCE (ID INTEGER)")
    DBI::dbExecute(con_mix, "INSERT INTO VRV_SOURCE VALUES (1)")
    DBI::dbExecute(con_mix, "CREATE TABLE CUSTOM_UNCATALOGED (ID INTEGER)")
    DBI::dbExecute(con_mix, "INSERT INTO CUSTOM_UNCATALOGED VALUES (1)")
    DBI::dbExecute(con_mix, "CREATE TABLE CUSTOM_EMPTY (ID INTEGER)")
    mix_printed <- capture.output(print(destep_schema_coverage(con_mix)))
    expect_true(any(grepl(
        "5 in database (3 non-empty) | 3 cataloged (1 converted, 1 supporting, 1 unsupported)",
        mix_printed,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "2 uncataloged tables (1 non-empty)",
        mix_printed,
        fixed = TRUE
    )))
    expect_named(
        coverage$tables,
        c(
            "table",
            "in_database",
            "rows",
            "is_non_empty",
            "in_catalog",
            "status",
            "category",
            "converter",
            "used_by",
            "energyplus_classes",
            "is_converted",
            "notes"
        )
    )
    expect_named(
        coverage$fields,
        c(
            "table",
            "field",
            "ordinal",
            "in_database",
            "in_catalog",
            "role",
            "semantics",
            "notes"
        )
    )
    expect_true(DBI::dbIsValid(con))

    custom_table <- coverage$tables[coverage$tables$table == "CUSTOM_TABLE", ]
    expect_equal(nrow(custom_table), 1L)
    expect_true(custom_table$in_database)
    expect_false(custom_table$in_catalog)
    expect_equal(custom_table$rows, 1L)
    expect_true(custom_table$is_non_empty)
    expect_false(custom_table$is_converted)

    missing_building_field <- coverage$fields[
        coverage$fields$table == "BUILDING" &
            coverage$fields$field == "CURRENT_STOREY",
    ]
    expect_equal(nrow(missing_building_field), 1L)
    expect_false(missing_building_field$in_database)
    expect_true(missing_building_field$in_catalog)

    new_custom_field <- coverage$fields[
        coverage$fields$table == "CUSTOM_TABLE" &
            coverage$fields$field == "VALUE",
    ]
    expect_equal(nrow(new_custom_field), 1L)
    expect_true(new_custom_field$in_database)
    expect_false(new_custom_field$in_catalog)

    DBI::dbDisconnect(con)
    path_coverage <- destep_schema_coverage(sqlite)
    path_custom_table <- path_coverage$tables[
        path_coverage$tables$table == "CUSTOM_TABLE",
    ]
    expect_equal(path_custom_table$rows, 1L)

    # Attached working-copy connections expose both TEMP and read-only src tables
    src <- db_open_source(sqlite)
    on.exit(
        if (DBI::dbIsValid(src$conn)) {
            DBI::dbDisconnect(src$conn)
        },
        add = TRUE
    )
    work <- db__prepare_working_copy(
        src,
        copy = TRUE,
        mutable_tables = "BUILDING"
    )
    on.exit(
        if (DBI::dbIsValid(work$conn)) {
            DBI::dbDisconnect(work$conn)
        },
        add = TRUE
    )
    work_coverage <- destep_schema_coverage(work$conn)
    expect_equal(
        work_coverage$tables[
            work_coverage$tables$table == "CUSTOM_TABLE",
            "rows"
        ],
        1L
    )
    expect_equal(
        work_coverage$tables[work_coverage$tables$table == "BUILDING", "rows"],
        1L
    )
})

test_that("destep_schema_coverage accepts Access .accdb models directly", {
    skip_on_cran()

    accdb <- ensure_dest_test_file()
    sqlite_con <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(sqlite_con), add = TRUE)

    cov_accdb <- destep_schema_coverage(accdb)
    cov_sqlite <- destep_schema_coverage(sqlite_con)

    uncataloged_accdb <- cov_accdb$tables[
        cov_accdb$tables$in_database &
            cov_accdb$tables$is_non_empty &
            !cov_accdb$tables$in_catalog,
    ]
    expect_equal(nrow(uncataloged_accdb), 0L)

    expect_named(cov_accdb, c("tables", "fields"))
    expect_equal(
        cov_accdb$tables[cov_accdb$tables$table == "WINDOW", "rows"],
        45L
    )
    expect_equal(
        cov_accdb$tables[
            cov_accdb$tables$in_catalog,
            c("table", "in_database", "rows")
        ],
        cov_sqlite$tables[
            cov_sqlite$tables$in_catalog,
            c("table", "in_database", "rows")
        ],
        ignore_attr = "row.names"
    )
})

test_that("destep_schema_coverage reports real fixture coverage", {
    skip_on_cran()

    dest <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    coverage <- destep_schema_coverage(dest)

    window <- coverage$tables[coverage$tables$table == "WINDOW", ]
    expect_equal(nrow(window), 1L)
    expect_equal(window$rows, 45L)
    expect_equal(window$status, "converted")
    expect_true(window$is_converted)

    room_type_data <- coverage$tables[
        coverage$tables$table == "ROOM_TYPE_DATA",
    ]
    expect_equal(nrow(room_type_data), 1L)
    expect_true(room_type_data$in_database)
    expect_true(room_type_data$in_catalog)
    expect_equal(room_type_data$rows, 44L)
    expect_equal(room_type_data$status, "converted")
    expect_true(room_type_data$is_non_empty)
    expect_true(room_type_data$is_converted)

    room_relation <- coverage$tables[coverage$tables$table == "ROOM_RELATION", ]
    expect_equal(nrow(room_relation), 1L)
    expect_true(room_relation$in_database)
    expect_true(room_relation$in_catalog)
    expect_equal(room_relation$rows, 28L)
    expect_equal(room_relation$status, "converted")
    expect_true(room_relation$is_non_empty)
    expect_true(room_relation$is_converted)

    room_group <- coverage$tables[coverage$tables$table == "ROOM_GROUP", ]
    expect_equal(nrow(room_group), 1L)
    expect_equal(room_group$rows, 36L)
    expect_equal(room_group$status, "converted")
    expect_true(room_group$is_converted)

    uncataloged_non_empty <- coverage$tables[
        coverage$tables$in_database &
            coverage$tables$is_non_empty &
            !coverage$tables$in_catalog,
    ]
    expect_equal(
        setdiff(uncataloged_non_empty$table, "CeilingWindowAreaCount"),
        character()
    )

    missing_catalog_fields <- coverage$fields[
        coverage$fields$in_catalog & !coverage$fields$in_database,
    ]
    expect_equal(nrow(missing_catalog_fields), 0L)
})

test_that("destep_schema_coverage() signals destep_* error classes on invalid input", {
    expect_error(
        destep_schema_coverage(123),
        class = "destep_invalid_source"
    )
    expect_error(
        destep_schema_coverage(tempfile(fileext = ".sqlite")),
        class = "destep_source_file_not_found"
    )
})
