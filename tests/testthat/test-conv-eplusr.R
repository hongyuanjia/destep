test_that("conv__result wraps objects, facts, and audit with S3 class", {
    ep <- eplusr::empty_idf("23.1")
    objs <- conv__add(
        NULL,
        ep,
        "Schedule:Constant" := list(name = "S1", hourly_value = 1)
    )
    res <- conv__result(
        objects = objs,
        facts = list(table = data.table::data.table(ID = 1L)),
        audit = list(count = 1L)
    )
    expect_true(conv__is_result(res))
    expect_s3_class(res, "destep_conv_result")
    expect_false(conv__is_result(objs))
    expect_false(conv__is_result(NULL))
    expect_identical(res$objects, objs)
    expect_equal(res$facts$table$ID, 1L)
    expect_equal(res$audit$count, 1L)
})

test_that("conv__combine_outputs combines conv__result bundles and raw fragments cleanly", {
    ep <- eplusr::empty_idf("23.1")
    fragment <- conv__add(
        NULL,
        ep,
        "Schedule:Constant" := list(name = "Fragment", hourly_value = 1)
    )

    modern_objs <- conv__add(
        NULL,
        ep,
        "Schedule:Constant" := list(
            name = c("Modern A", "Modern B"),
            hourly_value = c(2, 3)
        )
    )
    modern <- conv__result(
        objects = modern_objs,
        facts = list(
            table = data.table::data.table(ID = c(2L, 3L)),
            tag = "keep_me"
        ),
        audit = list(note = "preserved")
    )
    empty_res <- conv__result(
        objects = NULL,
        facts = list(empty = TRUE),
        audit = list(note = "empty")
    )

    combined <- conv__combine_outputs(list(
        FRAGMENT = fragment,
        SKIP = NULL,
        EMPTY = empty_res,
        MODERN = modern
    ))

    expect_equal(nrow(combined$object), 3L)
    expect_identical(combined$object$rleid, 1:3)
    expect_identical(
        combined$value[field_name == "Name", value_chr],
        c("Fragment", "Modern A", "Modern B")
    )
    # Caller conv__result facts and audit remain intact and no hidden table
    # attribute is propagated onto the combined object list.
    expect_identical(modern$facts$tag, "keep_me")
    expect_identical(modern$audit$note, "preserved")
    expect_null(attr(combined, "table"))

    # conv__commit_outputs accepts both conv__result and combined lists.
    ep2 <- eplusr::empty_idf("23.1")
    conv__commit_outputs(ep2, modern)
    expect_identical(
        ep2$object_name("Schedule:Constant", simplify = TRUE),
        c("Modern A", "Modern B")
    )
})
