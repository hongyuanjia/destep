test_that("download_dest_model() validates arguments before making network calls", {
    existing_file <- tempfile("destep-not-a-dir-")
    file.create(existing_file)
    on.exit(unlink(existing_file), add = TRUE)

    invalid_calls <- list(
        list(list(123, "Chongqin", 2015L), "building_type"),
        list(list(NULL, "Chongqin", 2015L), "building_type"),
        list(list(NA_character_, "Chongqin", 2015L), "building_type"),
        list(list("", "Chongqin", 2015L), "building_type"),
        list(list("   ", "Chongqin", 2015L), "building_type"),
        list(list(c("A", "B"), "Chongqin", 2015L), "building_type"),
        list(list("Commercial office A", 123, 2015L), "location"),
        list(list("Commercial office A", NULL, 2015L), "location"),
        list(list("Commercial office A", NA_character_, 2015L), "location"),
        list(list("Commercial office A", "", 2015L), "location"),
        list(list("Commercial office A", "  ", 2015L), "location"),
        list(list("Commercial office A", c("A", "B"), 2015L), "location"),
        list(list("Commercial office A", "Chongqin", "2015"), "year"),
        list(list("Commercial office A", "Chongqin", 2015.5), "year"),
        list(list("Commercial office A", "Chongqin", 0L), "year"),
        list(list("Commercial office A", "Chongqin", -2015L), "year"),
        list(list("Commercial office A", "Chongqin", NA_integer_), "year"),
        list(list("Commercial office A", "Chongqin", c(2015L, 2016L)), "year"),
        list(list("Commercial office A", "Chongqin", 2015L, dir = 123), "dir"),
        list(list("Commercial office A", "Chongqin", 2015L, dir = ""), "dir"),
        list(list("Commercial office A", "Chongqin", 2015L, dir = "  "), "dir"),
        list(
            list("Commercial office A", "Chongqin", 2015L, dir = NA_character_),
            "dir"
        ),
        list(
            list("Commercial office A", "Chongqin", 2015L, dir = c("a", "b")),
            "dir"
        ),
        list(
            list("Commercial office A", "Chongqin", 2015L, dir = existing_file),
            "dir"
        )
    )

    for (case in invalid_calls) {
        err <- expect_error(
            do.call(download_dest_model, case[[1L]]),
            case[[2L]],
            class = "destep_invalid_argument"
        )
        expect_s3_class(err, "destep_error")
    }
})

test_that("download__parse_filename() extracts valid filenames and rejects malformed headers", {
    expect_identical(
        download__parse_filename('attachment; filename="CoA_Chongqin_2015.7z"'),
        "CoA_Chongqin_2015.7z"
    )
    expect_identical(
        download__parse_filename(
            'attachment; filename="model.7z"; extra="ignored"'
        ),
        "model.7z"
    )
    expect_identical(
        download__parse_filename("attachment; filename=model.7z; size=42"),
        "model.7z"
    )
    expect_identical(
        download__parse_filename('ATTACHMENT; FILENAME="Model.7z"'),
        "Model.7z"
    )
    expect_identical(
        download__parse_filename(
            "attachment; filename=\"fallback.7z\"; filename*=UTF-8''CoA%202015.7z"
        ),
        "CoA 2015.7z"
    )

    bad_headers <- list(
        NULL,
        character(),
        NA_character_,
        123,
        "",
        "   ",
        "attachment",
        "inline; size=123",
        'attachment; filename=""',
        'attachment; filename="   "',
        'attachment; filename="unclosed.7z',
        'attachment; filename="../escape.7z"',
        'attachment; filename="sub/model.7z"',
        'attachment; filename="sub\\model.7z"',
        'attachment; filename="."',
        'attachment; filename=".."'
    )

    for (header in bad_headers) {
        err <- expect_error(
            download__parse_filename(header),
            class = "destep_download_failed"
        )
        expect_s3_class(err, "destep_error")
    }
})

test_that("download_dest_model() rejects missing or malformed Content-Disposition offline", {
    skip_if_not_installed("httr2")
    skip_if_not_installed("archive")

    target_dir <- tempfile("destep-dl-dir-")
    on.exit(unlink(target_dir, recursive = TRUE), add = TRUE)

    # Missing Content-Disposition fails with destep_download_failed and leaves
    # target_dir uncreated
    local_mocked_bindings(
        req_perform = function(req, ...) {
            httr2::response(
                status_code = 200L,
                headers = list(`Content-Type` = "application/octet-stream"),
                body = raw(0)
            )
        },
        .package = "httr2"
    )

    err_missing <- expect_error(
        download_dest_model(
            "Commercial office A",
            "Chongqin",
            2015,
            target_dir
        ),
        "Content-Disposition",
        class = "destep_download_failed"
    )
    expect_s3_class(err_missing, "destep_error")
    expect_false(dir.exists(target_dir))

    # Malformed Content-Disposition fails cleanly instead of crashing writeBin()
    local_mocked_bindings(
        req_perform = function(req, ...) {
            httr2::response(
                status_code = 200L,
                headers = list(`Content-Disposition` = "attachment"),
                body = as.raw(c(0x37, 0x7a))
            )
        },
        .package = "httr2"
    )

    err_malformed <- expect_error(
        download_dest_model(
            "Commercial office A",
            "Chongqin",
            2015,
            target_dir
        ),
        "malformed",
        class = "destep_download_failed"
    )
    expect_s3_class(err_malformed, "destep_error")
    expect_false(dir.exists(target_dir))
})
