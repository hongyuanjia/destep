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
    if (anyDuplicated(names)) {
        stop(sprintf(
            "Duplicated %s names found: [%s]. This should already be handled when updating the names.",
            type,
            paste(unique(names[duplicated(names)]), collapse = ", ")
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

# Flatten list values with package-wide defaults that avoid accidental names.
un_list <- function(lst, recursive = FALSE, use.names = FALSE) {
    unlist(lst, recursive = recursive, use.names = use.names)
}

abort <- function(message, class = NULL, call = NULL, ...) {
    ori <- getOption("warning.length")
    options(warning.length = 8170L)
    on.exit(options(warning.length = ori), add = TRUE)

    stop(errorCondition(message, ..., class = class, call = call))
}

warn <- function(message, class = NULL, call = NULL, ...) {
    ori <- getOption("warning.length")
    options(warning.length = 8170L)
    on.exit(options(warning.length = ori), add = TRUE)

    warning(warningCondition(message, ..., class = class, call = call))
}

# Register data.table and eplusr NSE symbols still referenced across converter modules.
utils::globalVariables(c(
    ".",
    ".BY",
    ".SD",
    ":=",
    "J",
    "ACTIVE",
    "ACTIVITY_LEVEL",
    "ACTIVITY_SCHEDULE_NAME",
    "LENGTH",
    "MATERIAL_NAME",
    "NAME",
    "ORIGINAL_NAME",
    "OUTPUT_ID",
    "PART",
    "PART_COUNT"
))
