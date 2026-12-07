# Pure leaf package utilities with zero outgoing dependencies on other package
# modules: scalar predicates, naming/formatting helpers, and structured
# error/warning constructors.

is_scalar <- function(x) {
    length(x) == 1L
}

is_integerish <- function(x) {
    (is.integer(x) || (is.double(x) && all(x %% 1 == 0))) && !anyNA(x)
}

is_character <- function(x) {
    is.character(x) && !anyNA(x)
}

is_string <- function(x) {
    is_scalar(x) && is_character(x)
}

is_flag <- function(x) {
    is_scalar(x) && is.logical(x) && !is.na(x)
}

# Normalize driver-dependent numeric column types in place for data.table
# conversion pipelines.
dt_force_numeric <- function(dt, cols) {
    for (col in cols) {
        data.table::set(dt, NULL, col, as.numeric(dt[[col]]))
    }
    invisible(dt)
}

# Show a bounded sample of integer identifiers so validation errors remain
# useful without becoming unreadably long.
fmt_integer_sample <- function(x, n = 10L) {
    x <- sort(unique(as.integer(x)))
    out <- paste(utils::head(x, n), collapse = ", ")
    if (length(x) > n) {
        out <- paste0(out, ", ...")
    }
    out
}

# Reject duplicate EnergyPlus object names before object assembly obscures the
# originating DeST records.
assert_unique_name <- function(names, type) {
    if (collapse::any_duplicated(names)) {
        stop(sprintf(
            "Duplicated %s names found: [%s]. This should already be handled when updating the names.",
            type,
            paste(
                collapse::funique(names[collapse::fduplicated(names)]),
                collapse = ", "
            )
        ))
    }
}

# Add stable ordinal suffixes to repeated names while preserving input order.
make_unique_name <- function(name) {
    spl_name <- collapse::gsplit(name, name)
    spl_name <- .mapply(
        function(name, len) {
            if (len == 1L) name else sprintf("%s (%d)", name, seq_len(len))
        },
        list(name = spl_name, len = collapse::vlengths(spl_name)),
        NULL
    )
    collapse::greorder(un_list(spl_name), name)
}

# Allocate deterministic unique names without renaming any existing object that
# already occupies a candidate or suffixed name.
reserve_unique_names <- function(names, existing = character()) {
    n <- length(names)
    if (n == 0L) {
        return(character())
    }
    existing_clean <- existing[!is.na(existing) & nzchar(existing)]
    # Fast path when candidates are distinct and disjoint from existing names.
    if (
        !anyNA(names) &&
            !collapse::any_duplicated(names) &&
            (length(existing_clean) == 0L ||
                collapse::allNA(collapse::fmatch(names, existing_clean)))
    ) {
        return(names)
    }

    # Track occupied names in a hash environment so collision checks stay O(1)
    # amortized even when suffixed names like "Name (2)" are already reserved.
    used <- new.env(
        hash = TRUE,
        parent = emptyenv(),
        size = length(existing_clean) + n
    )
    for (name in existing_clean) {
        assign(name, TRUE, envir = used)
    }
    used_empty <- FALSE
    used_na <- FALSE
    out <- character(n)
    for (i in seq_len(n)) {
        root <- names[[i]]
        value <- root
        suffix <- 2L
        repeat {
            taken <- if (is.na(value)) {
                used_na
            } else if (!nzchar(value)) {
                used_empty
            } else {
                exists(value, envir = used, inherits = FALSE)
            }
            if (!taken) {
                break
            }
            value <- sprintf("%s (%i)", root, suffix)
            suffix <- suffix + 1L
        }
        out[[i]] <- value
        if (is.na(value)) {
            used_na <- TRUE
        } else if (!nzchar(value)) {
            used_empty <- TRUE
        } else {
            assign(value, TRUE, envir = used)
        }
    }
    out
}

# Flatten list values with package-wide defaults that avoid accidental names.
un_list <- function(lst, recursive = FALSE, use.names = FALSE) {
    unlist(lst, recursive = recursive, use.names = use.names)
}

# Signal a structured package error that always inherits from "destep_error"
# while keeping any caller-specified leaf class(es) most specific.
abort <- function(message, class = NULL, call = NULL, ...) {
    ori <- getOption("warning.length")
    options(warning.length = 8170L)
    on.exit(options(warning.length = ori), add = TRUE)

    class <- unique(c(class, "destep_error"))
    stop(errorCondition(message, ..., class = class, call = call))
}

# Signal a structured package warning that always inherits from
# "destep_warning" while keeping any caller-specified leaf class(es) most
# specific.
warn <- function(message, class = NULL, call = NULL, ...) {
    ori <- getOption("warning.length")
    options(warning.length = 8170L)
    on.exit(options(warning.length = ori), add = TRUE)

    class <- unique(c(class, "destep_warning"))
    warning(warningCondition(message, ..., class = class, call = call))
}

# Convert a checkmate::check_* result into a structured destep_error condition
# so public option and argument validation seams never leak raw checkmate
# simpleError conditions.
assert_check <- function(
    res,
    name,
    class = "destep_invalid_argument",
    call = NULL
) {
    if (!isTRUE(res)) {
        abort(
            sprintf(
                "Assertion on '%s' failed: %s.",
                name,
                sub("\\.$", "", res)
            ),
            class = class,
            call = call
        )
    }
    invisible(TRUE)
}

# Validate a public option value via a checkmate::check_* predicate, raising
# destep_invalid_options (inheriting destep_error) on failure.
assert_option <- function(res, name, call = NULL) {
    assert_check(
        res,
        name = name,
        class = "destep_invalid_options",
        call = call
    )
}

# Validate a public function argument via a checkmate::check_* predicate,
# raising destep_invalid_argument (inheriting destep_error) on failure.
assert_arg <- function(res, name, call = NULL) {
    assert_check(
        res,
        name = name,
        class = "destep_invalid_argument",
        call = call
    )
}

# Match a scalar string choice (accepting the full choices vector as default,
# like match.arg()) and emit a structured destep_error on invalid input.
match_choice <- function(
    x,
    choices,
    name = deparse(substitute(x)),
    class = "destep_invalid_argument",
    call = NULL
) {
    if (length(choices) > 0L && identical(x, choices)) {
        return(choices[[1L]])
    }
    assert_check(
        checkmate::check_choice(x, choices),
        name = name,
        class = class,
        call = call
    )
    x
}

# Register minimal data.table and eplusr NSE symbols used across converter modules.
utils::globalVariables(c(".", ".BY", ".SD", ":="))
