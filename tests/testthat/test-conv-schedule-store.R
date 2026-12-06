test_that("schedule_store__index caches metadata and handles optional TYPE column", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    empty <- schedule_store__index(dest)
    expect_equal(nrow(empty), 0L)
    expect_identical(names(empty), c("SCHEDULE_ID", "NAME", "TYPE"))

    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(2L, 1L),
            NAME = c("Second", "First")
        )
    )
    no_type <- schedule_store__index(dest)
    expect_identical(no_type$SCHEDULE_ID, c(1L, 2L))
    expect_identical(no_type$NAME, c("First", "Second"))
    expect_true(all(is.na(no_type$TYPE)))

    DBI::dbExecute(dest, "ALTER TABLE SCHEDULE_YEAR ADD COLUMN TYPE INTEGER")
    DBI::dbExecute(dest, "UPDATE SCHEDULE_YEAR SET TYPE = 4")
    conv__cache_init(dest)
    on.exit(conv__cache_clear(dest), add = TRUE)

    cached <- schedule_store__index(dest)
    expect_identical(cached$TYPE, c(4L, 4L))
    data.table::set(cached, 1L, "NAME", "Mutated")
    DBI::dbExecute(
        dest,
        "UPDATE SCHEDULE_YEAR SET NAME = 'Changed' WHERE SCHEDULE_ID = 1"
    )
    cached_again <- schedule_store__index(dest)
    expect_identical(cached_again$NAME, c("First", "Second"))
})
