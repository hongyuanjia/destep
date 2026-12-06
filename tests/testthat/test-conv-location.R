test_that("can convert 'Location'", {
    skip_on_cran()

    eplusr::use_idd(23.1, "auto")
    ep <- eplusr::empty_idf(23.1)

    dest <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    expect_type(loc <- location__convert(dest, ep), "list")
    expect_named(loc, c("object", "value"))
    expect_s3_class(attr(loc, "table"), "data.table")
    expect_equal(loc$value$value_chr[[1L]], "DefaultEnvironment")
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

    location <- location__convert(dest, ep)$value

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
    ep <- eplusr::empty_idf("26.1")

    retained <- location__convert(dest, ep, keep_site_location = TRUE)
    expect_equal(
        retained$value[
            field_name == "Keep Site Location Information",
            value_chr
        ],
        "Yes"
    )
    facts <- attr(retained, "location")
    expect_identical(facts$name, "Chongqing")
    expect_equal(facts$elevation, 259.1)
    expect_equal(
        facts$standard_pressure,
        101325 * (1 - 2.25577e-5 * 259.1)^5.2559
    )
    expect_true(facts$keep_site_location)
})

test_that("location__convert rejects multiple ENVIRONMENT records", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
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
            PROPERTY = c(12000L, 12000L)
        )
    )
    expect_error(
        location__convert(dest, ep),
        class = "destep_multiple_environments"
    )
})
