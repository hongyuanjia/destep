# Create a minimal DeST environment fixture for ground-reflectance conversion.
site_test__reflectance_db <- function(value = 0.3, rows = 1L) {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    if (length(value) == 1L) {
        value <- rep(value, rows)
    }
    DBI::dbWriteTable(
        dest,
        "ENVIRONMENT",
        data.table::data.table(
            ENVIRONMENT_ID = seq_len(rows),
            GROUND_REFLECT_COEF = value
        )
    )
    dest
}

# Extract the twelve generated reflectance values in EnergyPlus IDD order.
site_test__reflectance_values <- function(out) {
    value <- out$objects$value
    as.numeric(value$value_num[
        value$class_name == "Site:GroundReflectance" &
            grepl("Ground Reflectance", value$field_name, fixed = TRUE)
    ])
}

# Build a compact GROUND_DATA fixture whose monthly means are obvious. The
# converter requires a full non-leap 8760-hour year, so tests vary the data
# content rather than shortening the table.
site_test__ground_temperature_rows <- function(id, monthly) {
    month_hours <- c(
        31L,
        28L,
        31L,
        30L,
        31L,
        30L,
        31L,
        31L,
        30L,
        31L,
        30L,
        31L
    ) *
        24L
    data.frame(
        ID = rep(id, sum(month_hours)),
        HOUR = 0:8759,
        T = rep(monthly, month_hours)
    )
}

# Create an in-memory database with one or more complete GROUND_DATA series.
site_test__ground_temperature_db <- function(ids = 2L, monthly = list(1:12)) {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    rows <- do.call(
        rbind,
        Map(
            site_test__ground_temperature_rows,
            ids,
            monthly
        )
    )
    DBI::dbWriteTable(dest, "GROUND_DATA", rows)
    dest
}

# Extract the generated monthly values from a converter output in IDD order.
site_test__ground_temperature_values <- function(out) {
    value <- out$objects$value
    as.numeric(value$value_num[
        value$class_name == "Site:GroundTemperature:BuildingSurface" &
            grepl("Ground Temperature", value$field_name, fixed = TRUE)
    ])
}

# ---- Site:Location ----

test_that("can convert 'Location'", {
    skip_on_cran()

    eplusr::use_idd(23.1, "auto")
    ep <- eplusr::empty_idf(23.1)

    dest <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    expect_true(conv__is_result(loc <- site__convert_location(dest, ep)))
    expect_named(loc$objects, c("object", "value"))
    expect_s3_class(loc$facts$table, "data.table")
    expect_equal(loc$objects$value$value_chr[[1L]], "DefaultEnvironment")
})

test_that("preserves site precision and decodes the DeST standard meridian", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "ENVIRONMENT",
        data.table::data.table(
            ENVIRONMENT_ID = 5L,
            NAME = "Denver Intl AP",
            LATITUDE = 39.833,
            LONGITUDE = -104.65,
            ELEVATION = 1650,
            PROPERTY = 25500L
        )
    )
    ep <- eplusr::empty_idf(23.1)

    location <- site__convert_location(dest, ep)$objects$value

    expect_equal(location[field_name == "Latitude", value_num], 39.833)
    expect_equal(location[field_name == "Longitude", value_num], -104.65)
    expect_equal(location[field_name == "Time Zone", value_num], -7)
    expect_equal(location[field_name == "Elevation", value_num], 1650)
})

test_that("emits keep_site_location_information and structured elevation facts", {
    skip_on_cran()
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "ENVIRONMENT",
        data.table::data.table(
            ENVIRONMENT_ID = 1L,
            NAME = "Chongqing",
            LATITUDE = 29.58,
            LONGITUDE = 106.47,
            ELEVATION = 259.1,
            PROPERTY = 12000L
        )
    )
    ep <- eplusr::empty_idf("26.2")

    retained <- site__convert_location(dest, ep, keep_site_location = TRUE)
    expect_equal(
        retained$objects$value[
            field_name == "Keep Site Location Information",
            value_chr
        ],
        "Yes"
    )
    facts <- retained$facts$location
    expect_identical(facts$name, "Chongqing")
    expect_equal(facts$elevation, 259.1)
    expect_equal(
        facts$standard_pressure,
        101325 * (1 - 2.25577e-5 * 259.1)^5.2559
    )
    expect_true(facts$keep_site_location)
})

test_that("site converters share cached ENVIRONMENT read and reject multiple environments consistently", {
    ep <- eplusr::empty_idf(23.1)

    # Empty or missing ENVIRONMENT returns NULL from site__read_environment().
    empty_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(empty_db), add = TRUE)
    expect_null(site__read_environment(empty_db))
    expect_null(site__convert_location(empty_db, ep))

    # Multi-row ENVIRONMENT raises destep_multiple_environments across location,
    # ground reflectance, and ground temperature.
    dest <- site_test__ground_temperature_db(
        ids = c(1L, 2L),
        monthly = list(1:12, 101:112)
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "ENVIRONMENT",
        data.table::data.table(
            ENVIRONMENT_ID = 1:2,
            NAME = c("Site A", "Site B"),
            LATITUDE = c(30, 31),
            LONGITUDE = c(106, 107),
            ELEVATION = c(200, 300),
            PROPERTY = c(12000L, 12000L),
            GROUND_REFLECT_COEF = c(0.2, 0.3),
            CITY_ID = c(10L, 11L)
        )
    )
    expect_error(
        site__convert_location(dest, ep),
        class = "destep_multiple_environments"
    )
    expect_error(
        site__convert_ground_reflectance(dest, ep),
        class = "destep_multiple_environments"
    )
    expect_error(
        site__convert_ground_temperature(dest, ep),
        class = "destep_multiple_environments"
    )

    # Single ENVIRONMENT is cached per active conversion pass.
    cached_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(cached_db), add = TRUE)
    DBI::dbWriteTable(
        cached_db,
        "ENVIRONMENT",
        data.table::data.table(
            ENVIRONMENT_ID = 1L,
            NAME = "Single Site",
            LATITUDE = 30,
            LONGITUDE = 106,
            ELEVATION = 200,
            PROPERTY = 12000L,
            GROUND_REFLECT_COEF = 0.25
        )
    )
    conv__cache_init(cached_db)
    on.exit(conv__cache_clear(cached_db), add = TRUE)
    first <- site__read_environment(cached_db)
    second <- site__read_environment(cached_db)
    expect_identical(first, second)
})

# ---- Site:GroundReflectance ----

test_that("converts DeST ground reflectance to all EnergyPlus months", {
    ep <- eplusr::empty_idf(23.1)
    dest <- site_test__reflectance_db(0.3)
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    ground <- site__convert_ground_reflectance(dest, ep)

    expect_equal(
        unique(ground$objects$object$class_name),
        "Site:GroundReflectance"
    )
    expect_equal(site_test__reflectance_values(ground), rep(0.3, 12L))
    expect_equal(ground$facts$table$GROUND_REFLECTANCE, 0.3)
})

test_that("supports EnergyPlus 9.0.1 ground reflectance fields", {
    skip_if_not("9.0.1" %in% eplusr::avail_eplus())
    dest <- site_test__reflectance_db(0.3)
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    ground <- site__convert_ground_reflectance(
        dest,
        eplusr::empty_idf("9.0.1")
    )

    expect_equal(site_test__reflectance_values(ground), rep(0.3, 12L))
})

test_that("skips unavailable DeST ground reflectance", {
    ep <- eplusr::empty_idf(23.1)

    missing_table <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(missing_table), add = TRUE)
    expect_null(site__convert_ground_reflectance(missing_table, ep))

    missing_field <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(missing_field), add = TRUE)
    DBI::dbWriteTable(
        missing_field,
        "ENVIRONMENT",
        data.table::data.table(ENVIRONMENT_ID = 1L)
    )
    expect_null(site__convert_ground_reflectance(missing_field, ep))

    missing_value <- site_test__reflectance_db(NA_real_)
    on.exit(DBI::dbDisconnect(missing_value), add = TRUE)
    expect_null(site__convert_ground_reflectance(missing_value, ep))
})

test_that("rejects ambiguous or invalid DeST ground reflectance", {
    ep <- eplusr::empty_idf(23.1)

    multiple <- site_test__reflectance_db(c(0.2, 0.3), rows = 2L)
    on.exit(DBI::dbDisconnect(multiple), add = TRUE)
    expect_error(
        site__convert_ground_reflectance(multiple, ep),
        class = "destep_multiple_environments"
    )

    for (value in c(-0.01, 1.01, Inf)) {
        invalid <- site_test__reflectance_db(value)
        expect_error(
            site__convert_ground_reflectance(invalid, ep),
            "must be within \\[0, 1\\]"
        )
        DBI::dbDisconnect(invalid)
    }
})

# ---- Site:GroundTemperature:BuildingSurface ----

test_that("skips missing or empty ground data", {
    ep <- eplusr::empty_idf(23.1)
    missing <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(missing), add = TRUE)

    expect_null(site__convert_ground_temperature(missing, ep))

    empty <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(empty), add = TRUE)
    DBI::dbWriteTable(
        empty,
        "GROUND_DATA",
        data.frame(
            ID = integer(),
            HOUR = integer(),
            T = numeric()
        )
    )

    expect_null(site__convert_ground_temperature(empty, ep))
})

test_that("can convert hourly ground data to monthly BuildingSurface temperatures", {
    ep <- eplusr::empty_idf(23.1)
    dest <- site_test__ground_temperature_db(monthly = list(1:12))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    ground <- site__convert_ground_temperature(dest, ep)

    expect_equal(
        unique(ground$objects$object$class_name),
        "Site:GroundTemperature:BuildingSurface"
    )
    expect_equal(
        site_test__ground_temperature_values(ground),
        as.numeric(1:12)
    )
    expect_equal(ground$facts$table$GROUND_TEMPERATURE, as.numeric(1:12))
})

test_that("uses SYS_CITY.GROUND_ID when multiple ground data IDs exist", {
    ep <- eplusr::empty_idf(23.1)
    dest <- site_test__ground_temperature_db(
        ids = c(1L, 2L),
        monthly = list(1:12, 101:112)
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(CITY_ID = 10L))
    DBI::dbWriteTable(
        dest,
        "SYS_CITY",
        data.frame(
            CITY_ID = 10L,
            GROUND_ID = 2L
        )
    )

    ground <- site__convert_ground_temperature(dest, ep)

    expect_equal(
        site_test__ground_temperature_values(ground),
        as.numeric(101:112)
    )
    expect_equal(unique(ground$facts$table$GROUND_DATA_ID), 2)
})

test_that("falls back to the unique GROUND_DATA ID", {
    ep <- eplusr::empty_idf(23.1)
    dest <- site_test__ground_temperature_db(ids = 8L, monthly = list(11:22))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    ground <- site__convert_ground_temperature(dest, ep)

    expect_equal(
        site_test__ground_temperature_values(ground),
        as.numeric(11:22)
    )
    expect_equal(unique(ground$facts$table$GROUND_DATA_ID), 8)
})

test_that("stops when multiple ground data IDs cannot be selected", {
    ep <- eplusr::empty_idf(23.1)
    dest <- site_test__ground_temperature_db(
        ids = c(1L, 2L),
        monthly = list(1:12, 101:112)
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    err <- tryCatch(
        site__convert_ground_temperature(dest, ep),
        destep_error = identity
    )
    expect_s3_class(err, "destep_ambiguous_ground_data_id")
    expect_s3_class(err, "destep_error")
    expect_match(conditionMessage(err), "Cannot choose GROUND_DATA ID")
})

test_that("stops on invalid hourly ground data", {
    ep <- eplusr::empty_idf(23.1)

    missing_hour <- site_test__ground_temperature_db()
    on.exit(DBI::dbDisconnect(missing_hour), add = TRUE)
    DBI::dbExecute(missing_hour, "DELETE FROM GROUND_DATA WHERE HOUR = 8759")
    expect_error(
        site__convert_ground_temperature(missing_hour, ep),
        "missing HOUR",
        class = "destep_invalid_ground_data"
    )

    duplicate_hour <- site_test__ground_temperature_db()
    on.exit(DBI::dbDisconnect(duplicate_hour), add = TRUE)
    DBI::dbExecute(
        duplicate_hour,
        "
        INSERT INTO GROUND_DATA (ID, HOUR, T)
        VALUES (2, 0, 99)
    "
    )
    expect_error(
        site__convert_ground_temperature(duplicate_hour, ep),
        "duplicate HOUR",
        class = "destep_invalid_ground_data"
    )

    missing_temperature <- site_test__ground_temperature_db()
    on.exit(DBI::dbDisconnect(missing_temperature), add = TRUE)
    DBI::dbExecute(
        missing_temperature,
        "
        UPDATE GROUND_DATA
        SET T = NULL
        WHERE HOUR = 0
    "
    )
    expect_error(
        site__convert_ground_temperature(missing_temperature, ep),
        "T contains missing values",
        class = "destep_invalid_ground_data"
    )
})

test_that("can convert ground temperatures from a real DeST model", {
    skip_on_cran()

    ep <- eplusr::empty_idf(23.1)
    src <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    ground <- site__convert_ground_temperature(src, ep)
    table <- ground$facts$table
    raw <- DBI::dbGetQuery(
        src,
        "
        SELECT HOUR, T
        FROM GROUND_DATA
        ORDER BY HOUR
    "
    )
    month_hours <- c(
        31L,
        28L,
        31L,
        30L,
        31L,
        30L,
        31L,
        31L,
        30L,
        31L,
        30L,
        31L
    ) *
        24L
    expected <- as.numeric(tapply(
        raw$T,
        rep(seq_along(month_hours), month_hours),
        mean
    ))

    expect_equal(
        sum(
            ground$objects$object$class_name ==
                "Site:GroundTemperature:BuildingSurface"
        ),
        1L
    )
    expect_equal(table$GROUND_TEMPERATURE, expected)
    expect_equal(site_test__ground_temperature_values(ground), expected)
})

test_that("to_idf() includes valid ground temperatures", {
    skip_on_cran()

    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    idf <- to_idf(src, 23.1)
    ground <- idf$to_table(
        class = "Site:GroundTemperature:BuildingSurface",
        all = TRUE
    )

    expect_equal(
        length(ground$value[grepl(
            "Ground Temperature",
            ground$field,
            fixed = TRUE
        )]),
        12L
    )
    expect_true(idf$is_valid())
})

test_that("non-finite ground temperature is not converted to a monthly boundary", {
    data <- data.table::data.table(ID = 1, HOUR = 0:8759, T = 10)
    data.table::set(data, 1L, "T", Inf)
    err <- tryCatch(
        site__validate_ground_temperature(data, 1),
        destep_error = identity
    )
    expect_s3_class(err, "destep_invalid_ground_data")
    expect_s3_class(err, "destep_error")
    expect_match(conditionMessage(err), "T contains non-finite")
})

test_that("site environment validation errors carry destep_invalid_environment_data and destep_error", {
    ep <- eplusr::empty_idf(23.1)

    missing_col_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(missing_col_db), add = TRUE)
    DBI::dbWriteTable(
        missing_col_db,
        "ENVIRONMENT",
        data.frame(ENVIRONMENT_ID = 1L, NAME = "Incomplete")
    )
    err_loc <- tryCatch(
        site__convert_location(missing_col_db, ep),
        destep_error = identity
    )
    expect_s3_class(err_loc, "destep_invalid_environment_data")
    expect_s3_class(err_loc, "destep_error")

    bad_refl_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(bad_refl_db), add = TRUE)
    DBI::dbWriteTable(
        bad_refl_db,
        "ENVIRONMENT",
        data.frame(ENVIRONMENT_ID = 1L, GROUND_REFLECT_COEF = 1.5)
    )
    err_refl <- tryCatch(
        site__convert_ground_reflectance(bad_refl_db, ep),
        destep_error = identity
    )
    expect_s3_class(err_refl, "destep_invalid_environment_data")
    expect_s3_class(err_refl, "destep_error")
})
