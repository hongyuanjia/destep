# Conversion cache registry and eplusr private-environment bridge helpers used
# by to_idf() and converter modules to assemble EnergyPlus IDF objects.

# Package-private registry mapping active DBIConnection pointer identities to
# per-conversion cache environments. Keeping state keyed by external pointer
# avoids mutating S4 connection objects while isolating concurrent or repeated
# conversions.
.conv_cache_registry <- new.env(parent = emptyenv())

# Return a stable registry key for an S4 database connection with an external
# pointer slot, or NULL when caching cannot be keyed safely.
conv__cache_key <- function(dest) {
    if (isS4(dest)) {
        ptr <- attr(dest, "ptr", exact = TRUE)
        if (typeof(ptr) == "externalptr") {
            return(format(ptr))
        }
    }
    NULL
}

# Return the active per-conversion cache environment for a connection, or NULL
# when called outside a managed to_idf() run (e.g., standalone unit tests).
conv__cache_env <- function(dest) {
    key <- conv__cache_key(dest)
    if (is.null(key)) {
        return(NULL)
    }
    .conv_cache_registry[[key]]
}

# Initialize a fresh per-conversion cache environment for a read-only database
# snapshot. Must be called only after tmpdb mutations have completed.
conv__cache_init <- function(dest) {
    key <- conv__cache_key(dest)
    if (is.null(key)) {
        return(invisible(NULL))
    }
    cache <- new.env(parent = emptyenv())
    cache$db_tables <- DBI::dbListTables(dest)
    cache$db_fields <- new.env(parent = emptyenv())
    cache$db_has_rows <- new.env(parent = emptyenv())
    .conv_cache_registry[[key]] <- cache
    invisible(cache)
}

# Remove the per-conversion cache associated with a database connection.
conv__cache_clear <- function(dest) {
    key <- conv__cache_key(dest)
    if (
        !is.null(key) &&
            exists(key, envir = .conv_cache_registry, inherits = FALSE)
    ) {
        rm(list = key, envir = .conv_cache_registry)
    }
    invisible(NULL)
}

# Retrieve or compute a cached value for the active conversion. Falls back to
# calling compute() directly when no conversion cache is active so standalone
# unit tests work without signature changes.
conv__cache_get <- function(dest, key, compute) {
    cache <- conv__cache_env(dest)
    if (is.null(cache)) {
        return(compute())
    }
    if (exists(key, envir = cache, inherits = FALSE)) {
        return(get(key, envir = cache, inherits = FALSE))
    }
    value <- compute()
    assign(key, value, envir = cache)
    value
}

# Give non-ASCII objects stable names accepted by the EnergyPlus 9.0.1 parser.
conv__normalize_object_names <- function(ep) {
    if (
        as.numeric_version(ep$version()) >
            as.numeric_version(EP_VERSIONS$legacy_base)
    ) {
        return(invisible(ep))
    }

    # Read object identifiers and names directly from eplusr's object table
    # instead of expanding every field across the entire IDF via ep$to_table().
    objects <- eplusr::get_priv_env(ep)$idf_env()$object
    non_ascii <- which(
        !is.na(objects$object_name) &
            grepl("[^\\x01-\\x7f]", objects$object_name, perl = TRUE)
    )
    if (length(non_ascii) == 0L) {
        return(invisible(ep))
    }

    # Object ids are deterministic within one converted model, remain short,
    # and avoid collisions between distinct source names after normalization.
    ids <- objects$object_id[non_ascii]
    replacements <- sprintf("DeST Object %d", ids)
    arguments <- as.list(stats::setNames(ids, replacements))
    invisible(do.call(ep$rename, arguments))
    invisible(ep)
}

# Attach single-line comments to existing IDF objects selected by class or id.
conv__comment <- function(dest, ep, class = NULL, object = NULL, comment) {
    obj <- eplusr::get_idf_object(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        class,
        object
    )
    val <- eplusr::get_idf_value(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        class,
        object
    )

    if (length(comment) != nrow(obj)) {
        stop(sprintf(
            "The length of 'comment' (%i) did not match the number of objects (%i).",
            length(comment),
            nrow(obj)
        ))
    }

    # make sure there are no line breaks in the comment
    if (any(grepl("\n", comment, fixed = TRUE))) {
        stop("Comments should not contain line breaks.")
    }

    if (is.character(comment)) {
        comment <- as.list(comment)
    }

    if (length(comment) == 1L) {
        comment <- list(comment)
    }
    data.table::set(obj, NULL, "comment", comment)

    list(object = obj, value = val)
}

# Expand named EnergyPlus object specifications into eplusr object/value tables.
conv__add <- function(dest, ep, ..., .env = parent.frame()) {
    .env <- force(.env)
    eplusr::expand_idf_dots_value(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        ...,
        .type = "class",
        .complete = TRUE,
        .default = TRUE,
        .scalar = FALSE,
        .pair = TRUE,
        .ref_assign = TRUE,
        .unique = FALSE,
        .empty = TRUE,
        .env = .env
    )
}

# Expand a list of value records into objects of one EnergyPlus class. This is
# the shared boundary for converters that previously rebuilt the same NSE call.
conv__add_objects <- function(dest, ep, class, values) {
    if (!is_string(class)) {
        stop("'class' should be a single character string.", call. = FALSE)
    }
    if (!is.list(values)) {
        stop(
            "'values' should be a list of EnergyPlus value records.",
            call. = FALSE
        )
    }
    if (length(values) == 0L) {
        return(NULL)
    }

    # expand_idf_dots_value() accepts repeated class names as ordinary named
    # arguments, which avoids evaluating dynamically constructed `:=` calls.
    objects <- stats::setNames(values, rep(class, length(values)))
    do.call(conv__add, c(list(dest, ep), objects))
}

# Combine partial EnergyPlus expansion results and rebase their object ids so
# independently generated sections can be appended without collisions.
conv__combine_outputs <- function(outputs, table = NULL, attach_table = TRUE) {
    outputs <- Filter(Negate(is.null), outputs)
    if (length(outputs) == 0L) {
        return(NULL)
    }

    num_obj <- 0L
    for (i in seq_along(outputs)) {
        if (num_obj > 0L) {
            data.table::set(
                outputs[[i]]$object,
                NULL,
                "rleid",
                outputs[[i]]$object$rleid + num_obj
            )
            data.table::set(
                outputs[[i]]$value,
                NULL,
                "rleid",
                outputs[[i]]$value$rleid + num_obj
            )
        }
        num_obj <- max(outputs[[i]]$object$rleid)
    }

    out <- list(
        object = data.table::rbindlist(lapply(outputs, .subset2, "object")),
        value = data.table::rbindlist(lapply(outputs, .subset2, "value"))
    )

    if (isTRUE(attach_table)) {
        if (is.null(table)) {
            table <- data.table::rbindlist(
                lapply(names(outputs), function(name) {
                    tbl <- attr(outputs[[name]], "table")
                    if (is.null(tbl)) {
                        return(NULL)
                    }
                    data.table::set(
                        data.table::copy(tbl),
                        NULL,
                        "SOURCE_TABLE",
                        name
                    )
                }),
                fill = TRUE
            )
        }
        # Preserve the source snapshot for diagnostics and downstream converters.
        attr(out, "table") <- table
    }
    out
}

# Expand literal EnergyPlus IDF strings into eplusr object/value tables.
conv__load <- function(dest, ep, ..., .env = parent.frame()) {
    .env <- force(.env)
    eplusr::expand_idf_dots_literal(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        ...,
        .default = TRUE,
        .exact = FALSE
    )
}

# Resolve one positional IDD field name for an EnergyPlus class.
conv__idd_field_name <- function(ep, class, field) {
    fields <- utils::getFromNamespace("get_idd_field", "eplusr")(
        eplusr::get_priv_env(ep)$idd_env(),
        class = class,
        field = field,
        complete = FALSE
    )

    fields$field_name[[1L]]
}

# Resolve a vector of positional IDD field names for one class in a single
# lookup to avoid per-field IDD queries when assembling many objects.
conv__idd_field_names <- function(ep, class, fields) {
    utils::getFromNamespace("get_idd_field", "eplusr")(
        eplusr::get_priv_env(ep)$idd_env(),
        class = class,
        field = fields,
        complete = FALSE
    )$field_name
}

# Build the Version object comment recording the source DeST version.
conv__version_comment <- function(dest, ep) {
    ver <- DBI::dbGetQuery(dest, "SELECT MAJOR, MINOR FROM VERSION_CONTROL")
    conv__comment(
        dest,
        ep,
        "Version",
        comment = sprintf("Converted from DeST v%i.%i", ver$MAJOR, ver$MINOR)
    )
}
