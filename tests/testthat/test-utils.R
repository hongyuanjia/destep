test_that("abort() and warn() always attach package base condition classes", {
    err_unclassed <- tryCatch(
        abort("plain error"),
        destep_error = identity
    )
    expect_s3_class(err_unclassed, c("destep_error", "error", "condition"))
    expect_identical(conditionMessage(err_unclassed), "plain error")

    err_leaf <- tryCatch(
        abort("typed error", class = "destep_custom_leaf", code = 42L),
        destep_error = identity
    )
    expect_identical(
        class(err_leaf),
        c("destep_custom_leaf", "destep_error", "error", "condition")
    )
    expect_identical(err_leaf$code, 42L)
    expect_true(inherits(err_leaf, "destep_custom_leaf"))
    expect_true(inherits(err_leaf, "destep_error"))

    err_dedup <- tryCatch(
        abort(
            "dedup error",
            class = c("destep_custom_leaf", "destep_error")
        ),
        destep_error = identity
    )
    expect_identical(
        class(err_dedup),
        c("destep_custom_leaf", "destep_error", "error", "condition")
    )

    seen_warnings <- list()
    withCallingHandlers(
        {
            warn("plain warning")
            warn("typed warning", class = "destep_custom_warn", tag = "abc")
            warn(
                "dedup warning",
                class = c("destep_custom_warn", "destep_warning")
            )
        },
        destep_warning = function(w) {
            seen_warnings[[length(seen_warnings) + 1L]] <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_length(seen_warnings, 3L)
    expect_identical(
        class(seen_warnings[[1L]]),
        c("destep_warning", "warning", "condition")
    )
    expect_identical(
        class(seen_warnings[[2L]]),
        c("destep_custom_warn", "destep_warning", "warning", "condition")
    )
    expect_identical(seen_warnings[[2L]]$tag, "abc")
    expect_identical(
        class(seen_warnings[[3L]]),
        c("destep_custom_warn", "destep_warning", "warning", "condition")
    )
})

test_that("assert_option(), assert_arg(), and match_choice() emit structured destep_error conditions", {
    expect_true(assert_option(checkmate::check_flag(TRUE), "flag_opt"))
    expect_true(assert_arg(checkmate::check_string("ok"), "str_arg"))

    opt_err <- tryCatch(
        assert_option(checkmate::check_choice("bad", c("a", "b")), "my_opt"),
        destep_error = identity
    )
    expect_s3_class(opt_err, "destep_invalid_options")
    expect_s3_class(opt_err, "destep_error")
    expect_match(conditionMessage(opt_err), "my_opt")

    arg_err <- tryCatch(
        assert_arg(checkmate::check_flag("yes"), "verbose"),
        destep_error = identity
    )
    expect_s3_class(arg_err, "destep_invalid_argument")
    expect_s3_class(arg_err, "destep_error")
    expect_match(conditionMessage(arg_err), "verbose")

    choices <- c("centered", "hour_start", "auto")
    expect_identical(
        match_choice(choices, choices, "radiation_time"),
        "centered"
    )
    expect_identical(match_choice("auto", choices, "radiation_time"), "auto")

    choice_err <- tryCatch(
        match_choice("automatic", choices, "radiation_time"),
        destep_error = identity
    )
    expect_s3_class(choice_err, "destep_invalid_argument")
    expect_s3_class(choice_err, "destep_error")
    expect_match(conditionMessage(choice_err), "radiation_time")

    multi_err <- tryCatch(
        match_choice(c("centered", "auto"), choices, "radiation_time"),
        destep_error = identity
    )
    expect_s3_class(multi_err, "destep_invalid_argument")
    expect_s3_class(multi_err, "destep_error")
})
