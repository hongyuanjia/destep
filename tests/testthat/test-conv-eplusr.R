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
    # Combining must not mutate caller-owned rleid values in place.
    expect_identical(modern$objects$object$rleid, 1:2)
})

test_that("conv__normalize_object_names returns structured rename mapping", {
    # Target > 9.0.1 skips normalization and returns empty typed mapping.
    ep_modern <- eplusr::empty_idf("9.0.1")
    ep_modern$add(
        Zone = list(name = "房间A"),
        `Schedule:Constant` = list(name = "计划1", hourly_value = 1)
    )
    map_modern <- conv__normalize_object_names(
        ep_modern,
        target_version = "23.1"
    )
    expect_s3_class(map_modern, "data.table")
    expect_identical(
        names(map_modern),
        c("class_name", "object_id", "old_name", "new_name")
    )
    expect_equal(nrow(map_modern), 0L)
    expect_type(map_modern$object_id, "integer")
    expect_identical(ep_modern$object_name("Zone", simplify = TRUE), "房间A")

    # Target <= 9.0.1 with all-ASCII names returns empty typed mapping.
    ep_ascii <- eplusr::empty_idf("9.0.1")
    ep_ascii$add(Zone = list(name = "ZoneA"))
    map_ascii <- conv__normalize_object_names(ep_ascii)
    expect_equal(nrow(map_ascii), 0L)
    expect_identical(
        names(map_ascii),
        c("class_name", "object_id", "old_name", "new_name")
    )

    # Target <= 9.0.1 renames non-ASCII objects across classes and returns
    # exact old -> new mapping while preserving ASCII objects untouched.
    ep_legacy <- eplusr::empty_idf("9.0.1")
    ep_legacy$add(
        Zone = list(name = "房间A"),
        Zone = list(name = "ZoneASCII"),
        `Schedule:Constant` = list(name = "全天开启", hourly_value = 1),
        `ThermostatSetpoint:SingleHeating` = list(
            name = "供暖设定点",
            setpoint_temperature_schedule_name = "全天开启"
        )
    )
    rename_map <- conv__normalize_object_names(ep_legacy)
    expect_equal(nrow(rename_map), 3L)
    expect_identical(
        rename_map$class_name,
        c(
            "Zone",
            "Schedule:Constant",
            "ThermostatSetpoint:SingleHeating"
        )
    )
    expect_identical(
        rename_map$old_name,
        c("房间A", "全天开启", "供暖设定点")
    )
    expect_identical(
        rename_map$new_name,
        sprintf("DeST Object %d", rename_map$object_id)
    )
    expect_identical(
        ep_legacy$object_name("Zone", simplify = TRUE),
        c(rename_map$new_name[[1L]], "ZoneASCII")
    )
    sp <- ep_legacy$to_table(
        class = "ThermostatSetpoint:SingleHeating",
        wide = TRUE,
        string_value = TRUE
    )
    expect_identical(
        sp[["Setpoint Temperature Schedule Name"]],
        rename_map$new_name[[2L]]
    )
})

test_that("conv__compile_records rebases multiple fragments and attaches comments", {
    ep <- eplusr::empty_idf("23.1")
    expect_null(conv__compile_records(ep, NULL))
    expect_null(conv__compile_records(ep, list(NULL, data.table::data.table())))

    rec1 <- data.table::data.table(
        id = c(1L, 1L, 2L, 2L),
        class = "Schedule:Constant",
        index = c(1L, 3L, 1L, 3L),
        value = c("S1", "1", "S2", "2")
    )
    rec1_snapshot <- data.table::copy(rec1)

    rec2 <- data.table::data.table(
        id = c(1L, 1L),
        class = "Schedule:Constant",
        index = c(1L, 3L),
        value = c("S3", "3")
    )
    bundle2 <- list(
        records = rec2,
        comments = data.table::data.table(
            id = 1L,
            comment = list(c("Line A", "Line B"))
        )
    )
    bundle1 <- list(
        records = rec1,
        comments = c("First comment", NA_character_)
    )

    compiled <- conv__compile_records(ep, list(bundle1, NULL, bundle2))
    expect_equal(nrow(compiled$object), 3L)
    expect_identical(compiled$object$rleid, 1:3)
    expect_identical(
        compiled$value[field_index == 1L, value_chr],
        c("S1", "S2", "S3")
    )
    expect_identical(compiled$object$comment[[1L]], "First comment")
    expect_null(compiled$object$comment[[2L]])
    expect_identical(compiled$object$comment[[3L]], c("Line A", "Line B"))
    # Caller-owned record tables must never be mutated by conv__load().
    expect_identical(rec1, rec1_snapshot)

    # Named list containing an element named "records" alongside another table
    # is treated as a multi-fragment list, not a single record bundle.
    multi_named <- conv__compile_records(
        ep,
        list(type_limits = rec1, records = rec2)
    )
    expect_equal(nrow(multi_named$object), 3L)

    # Comment validation errors on line breaks, mismatched length, unknown id.
    expect_error(
        conv__compile_records(
            ep,
            list(records = rec2, comments = "bad\nline")
        ),
        "line breaks"
    )
    expect_error(
        conv__compile_records(
            ep,
            list(records = rec1, comments = "only one")
        ),
        "did not match"
    )
    expect_error(
        conv__compile_records(
            ep,
            list(
                records = rec2,
                comments = data.table::data.table(id = 99L, comment = "x")
            )
        ),
        "not present"
    )
})

test_that("conv__combine_outputs mixes expanded objects and deferred records in order", {
    ep <- eplusr::empty_idf("23.1")
    rec_a <- data.table::data.table(
        id = c(1L, 1L),
        class = "Schedule:Constant",
        index = c(1L, 3L),
        value = c("RecA", "10")
    )
    obj_b <- conv__add(
        NULL,
        ep,
        "Schedule:Constant" := list(name = "ObjB", hourly_value = 20)
    )
    rec_c <- data.table::data.table(
        id = c(1L, 1L),
        class = "Schedule:Constant",
        index = c(1L, 3L),
        value = c("RecC", "30")
    )
    res_a <- conv__result(
        records = list(records = rec_a, comments = "Comment A"),
        facts = list(tag = "a")
    )
    res_both <- conv__result(
        objects = obj_b,
        records = rec_c,
        audit = list(tag = "bc")
    )

    # Missing ep errors clearly when unexpanded records are present.
    expect_error(
        conv__combine_outputs(list(res_a, res_both)),
        "'ep' must be provided"
    )

    # Pure records fast path.
    only_recs <- conv__combine_outputs(list(res_a, rec_c), ep = ep)
    expect_identical(
        only_recs$value[field_index == 1L, value_chr],
        c("RecA", "RecC")
    )
    expect_identical(only_recs$object$comment[[1L]], "Comment A")

    # Mixed path preserves exact input order: RecA -> ObjB -> RecC.
    mixed <- conv__combine_outputs(list(res_a, res_both), ep = ep)
    expect_identical(mixed$object$rleid, 1:3)
    expect_identical(
        mixed$value[field_index == 1L, value_chr],
        c("RecA", "ObjB", "RecC")
    )
    expect_identical(mixed$object$comment[[1L]], "Comment A")
    expect_null(mixed$object$comment[[2L]])

    # conv__commit_outputs directly commits a records-only conv__result().
    ep2 <- eplusr::empty_idf("23.1")
    conv__commit_outputs(ep2, res_a)
    expect_identical(
        ep2$object_name("Schedule:Constant", simplify = TRUE),
        "RecA"
    )
    expect_identical(ep2$object("RecA")$comment(), "Comment A")
})

test_that("conv__read_epw_lines builds a detached in-memory Epw and cleans up temp files", {
    expect_error(conv__read_epw_lines(character()), "non-empty character")
    expect_error(
        conv__read_epw_lines(c("a", NA_character_)),
        "non-empty character"
    )
    expect_error(conv__read_epw_lines(123L), "non-empty character")

    prefix <- sprintf("destep-epw-test-%d-", Sys.getpid())
    before <- list.files(tempdir(), pattern = paste0("^", prefix))

    lines <- epw__missing_template_lines()
    epw <- conv__read_epw_lines(lines, prefix = prefix)
    expect_s3_class(epw, "Epw")
    expect_null(epw$path())
    expect_equal(nrow(epw$data()), 24L)
    expect_equal(epw$location()$city, "DeST Template")

    # Temporary backing file is removed on success.
    expect_identical(
        list.files(tempdir(), pattern = paste0("^", prefix)),
        before
    )

    # Temporary backing file is also removed when eplusr parsing fails.
    expect_error(conv__read_epw_lines("NOT A VALID EPW", prefix = prefix))
    expect_identical(
        list.files(tempdir(), pattern = paste0("^", prefix)),
        before
    )
})
