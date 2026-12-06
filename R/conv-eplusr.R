# Pure eplusr IDF/IDD private-environment bridge helpers used by to_idf() and
# converter modules to assemble EnergyPlus IDF objects.

# Give non-ASCII objects stable names accepted by the EnergyPlus 9.0.1 parser.
# Normalize only when the target version requires ASCII (<= 9.0.1), so newer
# targets retain UTF-8/Chinese names consistently.
conv__normalize_object_names <- function(ep, target_version = ep$version()) {
    if (
        as.numeric_version(target_version) >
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

# Construct an explicit converter result bundling expanded EnergyPlus objects,
# downstream conversion facts, and audit metadata without relying on implicit
# object attributes.
conv__result <- function(objects = NULL, facts = list(), audit = list()) {
    structure(
        list(
            objects = objects,
            facts = facts,
            audit = audit
        ),
        class = "destep_conv_result"
    )
}

# Predicate identifying explicit conv__result() bundles during the
# expand-contract migration away from attribute-bearing object/value lists.
conv__is_result <- function(x) {
    inherits(x, "destep_conv_result")
}

# Combine partial EnergyPlus expansion results and rebase their object ids so
# independently generated sections can be appended without collisions. Accepts
# both explicit conv__result() bundles (reading $objects without discarding
# $facts/$audit) and legacy list(object, value) outputs.
conv__combine_outputs <- function(outputs, table = NULL, attach_table = TRUE) {
    raw_names <- names(outputs)
    n_in <- length(outputs)
    if (n_in == 0L) {
        return(NULL)
    }

    parts <- vector("list", n_in)
    part_names <- character(n_in)
    part_sources <- vector("list", n_in)
    n_parts <- 0L
    for (i in seq_len(n_in)) {
        item <- outputs[[i]]
        if (is.null(item)) {
            next
        }
        obj_part <- if (conv__is_result(item)) item$objects else item
        if (
            is.null(obj_part) ||
                is.null(obj_part$object) ||
                nrow(obj_part$object) == 0L
        ) {
            next
        }
        n_parts <- n_parts + 1L
        parts[[n_parts]] <- obj_part
        part_sources[[n_parts]] <- item
        if (!is.null(raw_names)) {
            part_names[[n_parts]] <- raw_names[[i]]
        }
    }
    if (n_parts == 0L) {
        return(NULL)
    }
    parts <- parts[seq_len(n_parts)]
    part_sources <- part_sources[seq_len(n_parts)]
    part_names <- if (is.null(raw_names)) NULL else part_names[seq_len(n_parts)]

    num_obj <- 0L
    for (i in seq_len(n_parts)) {
        if (num_obj > 0L) {
            data.table::set(
                parts[[i]]$object,
                NULL,
                "rleid",
                parts[[i]]$object$rleid + num_obj
            )
            data.table::set(
                parts[[i]]$value,
                NULL,
                "rleid",
                parts[[i]]$value$rleid + num_obj
            )
        }
        num_obj <- max(parts[[i]]$object$rleid)
    }

    out <- list(
        object = data.table::rbindlist(lapply(parts, .subset2, "object")),
        value = data.table::rbindlist(lapply(parts, .subset2, "value"))
    )

    if (isTRUE(attach_table)) {
        if (is.null(table)) {
            table <- if (is.null(part_names)) {
                data.table::data.table()
            } else {
                data.table::rbindlist(
                    lapply(seq_len(n_parts), function(i) {
                        name <- part_names[[i]]
                        src <- part_sources[[i]]
                        tbl <- if (conv__is_result(src)) {
                            if (!is.null(src$facts$table)) {
                                src$facts$table
                            } else {
                                attr(src$objects, "table")
                            }
                        } else {
                            attr(src, "table")
                        }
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

# Commit combined object/value tables into an in-memory Idf through the single
# eplusr private-environment seam, updating internal order, UUID, and unsaved
# state atomically.
conv__commit_outputs <- function(ep, combined) {
    if (conv__is_result(combined)) {
        combined <- combined$objects
    }
    if (is.null(combined) || nrow(combined$object) == 0L) {
        return(invisible(ep))
    }
    private <- eplusr::get_priv_env(ep)
    add <- eplusr::add_idf_object(
        private$idd_env(),
        private$idf_env(),
        combined$object,
        combined$value,
        default = TRUE,
        unique = FALSE,
        empty = TRUE,
        level = "draft"
    )
    if (length(add$changed)) {
        private$log_new_order(add$changed)
        private$log_unsaved()
        private$log_new_uuid()
        private$update_idf_env(add)
    }
    invisible(ep)
}

# eplusr exposes no public path-reset method for Idf or Epw objects. Clear only
# the backing path through this single adapter so IDD data, object identities,
# and external-file references stay intact without reparsing.
conv__detach_temporary_path <- function(object) {
    private <- eplusr::get_priv_env(object)
    private$m_path <- NULL
    object
}

# Read a single field value from an IdfObject as an unnamed scalar/vector.
conv__object_value <- function(object, field) {
    un_list(object$value(field), recursive = TRUE)
}

# Resolve one positional IDD field name for an EnergyPlus class.
conv__idd_field_name <- function(ep, class, field) {
    fields <- eplusr::get_idd_field(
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
    eplusr::get_idd_field(
        eplusr::get_priv_env(ep)$idd_env(),
        class = class,
        field = fields,
        complete = FALSE
    )$field_name
}

# Build the Version object comment recording the source DeST version.
conv__version_comment <- function(dest, ep) {
    if (!"VERSION_CONTROL" %in% db_list_tables(dest)) {
        return(NULL)
    }
    ver <- DBI::dbGetQuery(dest, "SELECT MAJOR, MINOR FROM VERSION_CONTROL")
    if (nrow(ver) == 0L) {
        return(NULL)
    }
    conv__comment(
        dest,
        ep,
        "Version",
        comment = sprintf(
            "Converted from DeST v%i.%i",
            ver$MAJOR[[1L]],
            ver$MINOR[[1L]]
        )
    )
}
