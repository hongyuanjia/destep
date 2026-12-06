test_that("can convert 'Building'", {
    skip_on_cran()

    ep <- eplusr::empty_idf(23.1)
    eplusr::use_idd(23.1, "auto")

    dest <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    # can convert 'Building'
    expect_true(conv__is_result(bld <- building__convert(dest, ep)))
    expect_named(bld$objects, c("object", "value"))
    expect_s3_class(bld$facts$table, "data.table")
    # can specify which building to extract
    expect_error(building__convert(dest, ep, TRUE), "integer or character")
    expect_equal(
        building__convert(dest, ep, 1),
        building__convert(dest, ep, "国管局1#")
    )
})

test_that("DeST south direction maps to EnergyPlus north axis", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))

    expect_equal(building__north_axis(dest), 0)
    DBI::dbExecute(dest, "UPDATE ENVIRONMENT SET SOUTH_DIRECTION = 0")
    expect_equal(building__north_axis(dest), 90)
    expect_equal(
        unlist(geom__expected_surface_normal(0, 90, 0), use.names = FALSE),
        c(-1, 0, 0),
        tolerance = 1e-12
    )
})

test_that("building__convert formats multi-element invalid 'which' cleanly", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "Office")
    )
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))

    expect_error(
        building__convert(dest, ep, integer()),
        "non-empty integer or character"
    )
    expect_error(building__convert(dest, ep, c(0L, 5L)), "found: 0, 5\\.")
    expect_error(
        building__convert(dest, ep, c("Office", "MissingA", "MissingB")),
        "'MissingA', 'MissingB'.*Available names: Office"
    )
})

test_that("building__convert rejects multiple buildings and conv__version_comment handles missing VERSION_CONTROL", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(BUILDING_ID = 1:2, NAME = c("North Wing", "South Wing"))
    )
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 270))

    expect_error(
        building__convert(dest, ep),
        class = "destep_multiple_buildings"
    )
    expect_error(
        building__convert(dest, ep, c(1L, 2L)),
        class = "destep_multiple_buildings"
    )
    single <- building__convert(dest, ep, "South Wing")
    expect_identical(single$facts$table$NAME, "South Wing")
    expect_null(conv__version_comment(dest, ep))
})

test_that("building__south_direction caches per active conversion", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(dest, "ENVIRONMENT", data.frame(SOUTH_DIRECTION = 180))

    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)
    expect_equal(building__south_direction(dest), 180)

    DBI::dbExecute(dest, "UPDATE ENVIRONMENT SET SOUTH_DIRECTION = 90")
    expect_equal(building__south_direction(dest), 180)

    conv__cache_clear(dest)
    expect_equal(building__south_direction(dest), 90)
})
