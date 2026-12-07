# Shared CORS/fetch headers required by the DeST model download API for both
# the preflight OPTIONS request and the subsequent JSON POST request.
download__cors_headers <- function() {
    list(
        Connection = "keep-alive",
        DNT = "1",
        Host = "svr.dest.net.cn",
        Origin = "https://cal.dest.net.cn",
        Referer = "https://cal.dest.net.cn/",
        `Sec-Fetch-Dest` = "empty",
        `Sec-Fetch-Mode` = "cors",
        `Sec-Fetch-Site` = "same-site",
        `Sec-GPC` = "1"
    )
}

# Extract and sanitize the archive filename from an HTTP Content-Disposition
# header. Supports RFC 5987 `filename*`, quoted `filename="..."`, and unquoted
# token `filename=...` forms, failing with a typed `destep_download_failed`
# error when the header is absent, malformed, empty, or contains path segments.
download__parse_filename <- function(disposition) {
    if (!is_string(disposition) || !nzchar(trimws(disposition))) {
        abort(
            paste(
                "Failed to determine downloaded filename:",
                "missing or empty 'Content-Disposition' response header."
            ),
            class = "destep_download_failed"
        )
    }

    filename <- NULL
    # Prefer RFC 5987 extended parameter `filename*=charset'lang'percent-encoded`
    ext_match <- regexec(
        "(?:^|;)\\s*filename\\*\\s*=\\s*[^';\\s\"]*'[^']*'(?:\"([^\"]+)\"|([^;\\s\"]+))",
        disposition,
        ignore.case = TRUE,
        perl = TRUE
    )
    ext_parts <- regmatches(disposition, ext_match)[[1L]]
    if (length(ext_parts) >= 3L) {
        raw_name <- if (nzchar(ext_parts[[2L]])) {
            ext_parts[[2L]]
        } else {
            ext_parts[[3L]]
        }
        if (nzchar(raw_name)) {
            filename <- tryCatch(
                utils::URLdecode(raw_name),
                error = function(e) NULL,
                warning = function(w) NULL
            )
        }
    }

    # Fall back to standard `filename="..."` or unquoted `filename=...`
    if (is.null(filename)) {
        std_match <- regexec(
            "(?:^|;)\\s*filename\\s*=\\s*(?:\"([^\"]*)\"|([^;\\s\"]+))",
            disposition,
            ignore.case = TRUE,
            perl = TRUE
        )
        std_parts <- regmatches(disposition, std_match)[[1L]]
        if (length(std_parts) >= 3L) {
            filename <- if (nzchar(std_parts[[2L]])) {
                std_parts[[2L]]
            } else {
                std_parts[[3L]]
            }
        }
    }

    if (
        !is_string(filename) ||
            !nzchar(trimws(filename)) ||
            grepl("[/\\\\]", filename) ||
            filename %in% c(".", "..")
    ) {
        abort(
            sprintf(
                paste(
                    "Failed to determine downloaded filename from malformed",
                    "'Content-Disposition' response header: '%s'."
                ),
                disposition
            ),
            class = "destep_download_failed"
        )
    }

    filename
}

#' Download a typical building model from the DeST website
#'
#' @details
#' The downloaded `7z` file will be unarchived using the `{archive}` package.
#'
#' @param building_type \[character\] Building type to download.
#'
#' @param location \[character\] Location of the building.
#'
#' @param year \[integer\] Year of the building model.
#'
#' @param dir \[string\] Directory to save the file. Default is the current
#'        working directory.
#'
#' @note Information about all available models can be retrieved by sending a
#'       `GET` request to `https://svr.dest.net.cn/api/v1/all_model_names`.
#'
#' @return \[character\] Path to the downloaded file.
#'
#' @examples
#' \dontrun{
#' download_dest_model("Commercial office A", "Chongqin", 2015)
#' }
#'
#' @export
download_dest_model <- function(building_type, location, year, dir = ".") {
    assert_arg(
        checkmate::check_string(building_type, min.chars = 1L, pattern = "\\S"),
        "building_type"
    )
    assert_arg(
        checkmate::check_string(location, min.chars = 1L, pattern = "\\S"),
        "location"
    )
    assert_arg(
        checkmate::check_int(year, lower = 1L),
        "year"
    )
    year <- as.integer(year)
    assert_arg(
        checkmate::check_string(dir, min.chars = 1L, pattern = "\\S"),
        "dir"
    )
    if (file.exists(dir) && !dir.exists(dir)) {
        abort(
            sprintf(
                "Assertion on 'dir' failed: '%s' is an existing file, not a directory.",
                dir
            ),
            class = "destep_invalid_argument"
        )
    }

    if (!requireNamespace("httr2", quietly = TRUE)) {
        abort(
            paste(
                "'download_dest_model()' relies on the 'httr2' package to send HTTP",
                "requests to the DeST website. Please add it to your library with",
                "'install.packages(\"httr2\")' and try again."
            ),
            class = "destep_missing_dependency"
        )
    }

    if (!requireNamespace("archive", quietly = TRUE)) {
        abort(
            paste(
                "'download_dest_model()' relies on the 'archive' package to extract",
                "DeST model files from the downloaded 7z compression file. Please",
                "add it to your library with 'install.packages(\"archive\")' and",
                "try again."
            ),
            class = "destep_missing_dependency"
        )
    }

    cors_headers <- download__cors_headers()
    req <- httr2::request("https://svr.dest.net.cn/api/v1/load_model_file")
    # should send a OPTIONS request first
    req <- httr2::req_method(req, "OPTIONS")
    req <- do.call(
        httr2::req_headers,
        c(
            list(
                req,
                Accept = "*/*",
                `Access-Control-Request-Headers` = "content-type",
                `Access-Control-Request-Method` = "POST"
            ),
            cors_headers
        )
    )
    # perform the OPTIONS request
    httr2::req_perform(req)

    # now send the POST request
    req <- httr2::req_method(req, "POST")
    req <- httr2::req_body_json(
        req,
        list(
            data = list(
                building_type = building_type,
                location = location,
                year = year
            )
        )
    )
    req <- do.call(
        httr2::req_headers,
        c(
            list(
                req,
                Accept = "application/json, text/plain, */*",
                `Content-Type` = "application/json;charset=utf-8"
            ),
            cors_headers
        )
    )

    # perform the POST request
    resp <- httr2::req_perform(req)

    # extract and validate the filename before touching the filesystem
    zipname <- download__parse_filename(
        httr2::resp_header(resp, "Content-Disposition")
    )

    # create the directory if it does not exist
    if (!dir.exists(dir)) {
        dir.create(dir, recursive = TRUE)
    }
    zippath <- file.path(dir, zipname)

    # save the response body to a file
    writeBin(httr2::resp_body_raw(resp), zippath)

    # get the actual DeST model name
    filename <- grep("\\.accdb$", archive::archive(zippath)$path, value = TRUE)
    # just in case
    if (length(filename) == 0) {
        abort(
            paste(
                "No '.accdb' file found in the downloaded archive.",
                sprintf(
                    "Please manually check the file at '%s'.",
                    normalizePath(zippath)
                )
            ),
            class = "destep_accdb_file_not_found"
        )
    }

    # unarchive the file
    archive::archive_extract(zippath, dir, filename)

    # remove the downloaded archive
    unlink(zippath)

    # return the path to the extracted file
    normalizePath(file.path(dir, filename))
}
