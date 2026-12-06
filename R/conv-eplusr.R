# Pure eplusr IDF/IDD private-environment bridge helpers used by to_idf() and
# converter modules to assemble EnergyPlus IDF objects.

# Give non-ASCII objects stable names accepted by the EnergyPlus 9.0.1 parser
# and return a structured old -> new rename mapping data.table(class_name,
# object_id, old_name, new_name). Normalize only when the target version
# requires ASCII (<= 9.0.1), returning an empty typed table with zero object
# snapshot overhead when no normalization is needed.
conv__normalize_object_names <- function(ep, target_version = ep$version()) {
    empty_map <- data.table::data.table(
        class_name = character(),
        object_id = integer(),
        old_name = character(),
        new_name = character()
    )
    if (
        as.numeric_version(target_version) >
            as.numeric_version(EP_VERSIONS$legacy_base)
    ) {
        return(empty_map)
    }

    # Read object identifiers, class ids, and names directly from eplusr's
    # internal tables instead of expanding every field via ep$to_table() or
    # capturing before/after model$object() snapshots.
    priv <- eplusr::get_priv_env(ep)
    objects <- priv$idf_env()$object
    named <- collapse::whichNA(objects$object_name, invert = TRUE)
    non_ascii <- if (length(named) > 0L) {
        named[grepl(
            "[^\\x01-\\x7f]",
            objects$object_name[named],
            perl = TRUE
        )]
    } else {
        integer()
    }
    if (length(non_ascii) == 0L) {
        return(empty_map)
    }

    # Capture original metadata before ep$rename() mutates idf_env()$object.
    # Object ids are deterministic within one converted model, remain short,
    # and avoid collisions between distinct source names after normalization.
    ids <- as.integer(objects$object_id[non_ascii])
    old_names <- as.character(objects$object_name[non_ascii])
    idd_cls <- priv$idd_env()$class
    class_names <- as.character(
        idd_cls$class_name[collapse::fmatch(
            objects$class_id[non_ascii],
            idd_cls$class_id
        )]
    )
    replacements <- sprintf("DeST Object %d", ids)
    arguments <- as.list(stats::setNames(ids, replacements))
    invisible(do.call(ep$rename, arguments))

    data.table::data.table(
        class_name = class_names,
        object_id = ids,
        old_name = old_names,
        new_name = replacements
    )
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

# Construct an explicit converter result bundling expanded EnergyPlus objects,
# optional unexpanded long-table records (for deferred batched compilation),
# downstream conversion facts, and audit metadata without implicit attributes.
conv__result <- function(
    objects = NULL,
    facts = list(),
    audit = list(),
    records = NULL
) {
    structure(
        list(
            objects = objects,
            records = records,
            facts = facts,
            audit = audit
        ),
        class = "destep_conv_result"
    )
}

# Predicate identifying explicit conv__result() bundles returned by converter
# modules.
conv__is_result <- function(x) {
    inherits(x, "destep_conv_result")
}

# Predicate identifying a structured long-table record bundle
# list(records = <data.frame>, comments = <optional>). Requiring all names to
# lie in c("records", "comments") prevents mistaking an ordinary named list of
# record tables (e.g. list(type_limits = dt1, records = dt2)) for one bundle.
conv__is_record_bundle <- function(x) {
    if (
        !is.list(x) ||
            is.data.frame(x) ||
            conv__is_result(x) ||
            length(x) == 0L
    ) {
        return(FALSE)
    }
    nms <- names(x)
    !is.null(nms) &&
        "records" %in% nms &&
        all(nms %in% c("records", "comments"))
}

# Normalize a single data.frame, a list(records, comments) bundle, a
# conv__result(), or a nested list of record fragments into a flat list of
# non-empty list(records = <data.frame>, comments = <optional>) entries.
conv__flatten_record_entries <- function(x) {
    if (is.null(x)) {
        return(list())
    }
    if (conv__is_result(x)) {
        return(conv__flatten_record_entries(x$records))
    }
    if (is.data.frame(x)) {
        if (nrow(x) == 0L) {
            return(list())
        }
        return(list(list(records = x, comments = NULL)))
    }
    if (conv__is_record_bundle(x)) {
        recs <- x$records
        if (is.null(recs)) {
            return(list())
        }
        if (!is.data.frame(recs)) {
            stop(
                "Record bundle '$records' must be a data.frame or NULL.",
                call. = FALSE
            )
        }
        if (nrow(recs) == 0L) {
            return(list())
        }
        return(list(list(records = recs, comments = x$comments)))
    }
    if (is.list(x)) {
        n_x <- length(x)
        if (n_x == 0L) {
            return(list())
        }
        sub <- vector("list", n_x)
        total <- 0L
        for (i in seq_len(n_x)) {
            item <- conv__flatten_record_entries(x[[i]])
            if (length(item) > 0L) {
                sub[[i]] <- item
                total <- total + length(item)
            }
        }
        if (total == 0L) {
            return(list())
        }
        out <- vector("list", total)
        pos <- 0L
        for (i in seq_len(n_x)) {
            item <- sub[[i]]
            n_item <- length(item)
            if (n_item > 0L) {
                out[pos + seq_len(n_item)] <- item
                pos <- pos + n_item
            }
        }
        return(out)
    }
    stop(
        "Expected a long-table records data.frame, record bundle, or list of records.",
        call. = FALSE
    )
}

# Coerce a long-table value column to character so multiple fragments can be
# concatenated into one fast character-mode conv__load() pass without list
# per-element checks inside eplusr::expand_idf_dots_literal().
conv__coerce_record_values <- function(val) {
    if (is.character(val)) {
        return(val)
    }
    if (is.atomic(val)) {
        return(as.character(val))
    }
    if (is.list(val)) {
        n <- length(val)
        out <- rep(NA_character_, n)
        for (i in seq_len(n)) {
            elem <- val[[i]]
            if (is.null(elem) || length(elem) == 0L) {
                next
            }
            if (length(elem) != 1L || !is.atomic(elem)) {
                stop(
                    "List-column 'value' in long-table records must contain scalar atomic values or NULL.",
                    call. = FALSE
                )
            }
            out[[i]] <- as.character(elem)
        }
        return(out)
    }
    stop(
        "Unsupported 'value' column type in long-table records.",
        call. = FALSE
    )
}

# Validate one comment payload (character vector or NULL) and normalize empty
# or all-NA entries to NULL matching eplusr's object$comment list-column schema.
conv__normalize_comment_entry <- function(elem) {
    if (is.null(elem) || length(elem) == 0L) {
        return(NULL)
    }
    chr <- as.character(elem)
    if (collapse::allNA(chr)) {
        return(NULL)
    }
    if (length(chr) == 1L && !nzchar(chr)) {
        return(NULL)
    }
    if (any(grepl("\n", chr, fixed = TRUE))) {
        stop("Comments should not contain line breaks.", call. = FALSE)
    }
    chr
}

# Resolve fragment-level comment metadata (data.frame keyed by local id/class,
# positional character vector, or positional list of character vectors) into a
# length-n_obj list aligned to the fragment's rebased object order.
conv__resolve_fragment_comments <- function(comments, grp, n_obj) {
    if (is.null(comments)) {
        return(NULL)
    }
    out <- vector("list", n_obj)
    has_any <- FALSE

    if (is.data.frame(comments)) {
        missing_cols <- setdiff(c("id", "comment"), names(comments))
        if (length(missing_cols) > 0L) {
            stop(
                sprintf(
                    "Record comments table is missing required column(s): %s.",
                    paste(missing_cols, collapse = ", ")
                ),
                call. = FALSE
            )
        }
        n_rows <- nrow(comments)
        if (n_rows == 0L) {
            return(NULL)
        }
        pos <- if ("class" %in% names(comments)) {
            collapse::fmatch(
                list(as.integer(comments$id), as.character(comments$class)),
                list(grp$groups[[1L]], grp$groups[[2L]])
            )
        } else {
            if (collapse::any_duplicated(grp$groups[[1L]])) {
                stop(
                    "Record comments must include 'class' when multiple classes share an 'id'.",
                    call. = FALSE
                )
            }
            collapse::fmatch(as.integer(comments$id), grp$groups[[1L]])
        }
        if (anyNA(pos)) {
            stop(
                "Record comments contain object id(s) not present in records.",
                call. = FALSE
            )
        }
        cmt_col <- comments$comment
        for (k in seq_len(n_rows)) {
            norm <- conv__normalize_comment_entry(cmt_col[[k]])
            if (!is.null(norm)) {
                out[[pos[[k]]]] <- norm
                has_any <- TRUE
            }
        }
        return(if (has_any) out else NULL)
    }

    if (is.character(comments) || is.list(comments)) {
        if (length(comments) != n_obj) {
            stop(
                sprintf(
                    "The length of 'comments' (%i) did not match the number of objects (%i).",
                    length(comments),
                    n_obj
                ),
                call. = FALSE
            )
        }
        for (k in seq_len(n_obj)) {
            norm <- conv__normalize_comment_entry(comments[[k]])
            if (!is.null(norm)) {
                out[[k]] <- norm
                has_any <- TRUE
            }
        }
        return(if (has_any) out else NULL)
    }

    stop(
        "Record 'comments' must be NULL, a data.frame(id, comment), or a length-matched character/list vector.",
        call. = FALSE
    )
}

# Rebase and compile flattened long-table record entries in a single batched
# conv__load() pass (one eplusr IDD binary-merge across all sources), returning
# both the expanded object/value list and per-entry object counts.
conv__compile_record_entries <- function(ep, entries) {
    n_entries <- length(entries)
    if (n_entries == 0L) {
        return(list(out = NULL, counts = integer()))
    }

    rebased_tables <- vector("list", n_entries)
    comment_chunks <- vector("list", n_entries)
    obj_counts <- integer(n_entries)
    offset <- 0L
    has_comments <- FALSE

    for (i in seq_len(n_entries)) {
        dt <- entries[[i]]$records
        missing_cols <- setdiff(c("class", "index", "value"), names(dt))
        if (length(missing_cols) > 0L) {
            stop(
                sprintf(
                    "Long-table records are missing required column(s): %s.",
                    paste(missing_cols, collapse = ", ")
                ),
                call. = FALSE
            )
        }
        raw_id <- if ("id" %in% names(dt)) {
            as.integer(dt$id)
        } else {
            rep.int(1L, nrow(dt))
        }
        raw_class <- as.character(dt$class)
        raw_index <- as.integer(dt$index)
        if (anyNA(raw_id) || anyNA(raw_class) || anyNA(raw_index)) {
            stop(
                "Long-table records columns 'id', 'class', and 'index' must not contain NA.",
                call. = FALSE
            )
        }

        comments <- entries[[i]]$comments
        need_groups <- !is.null(comments) && is.data.frame(comments)
        grp <- collapse::GRP(
            list(raw_id, raw_class),
            sort = FALSE,
            return.groups = need_groups
        )
        n_obj <- grp$N.groups
        obj_counts[[i]] <- n_obj
        # Construct a fresh data.table so eplusr::expand_idf_dots_literal()
        # never mutates caller-owned record tables in place.
        rebased_tables[[i]] <- data.table::data.table(
            id = grp$group.id + offset,
            class = raw_class,
            index = raw_index,
            value = conv__coerce_record_values(dt$value)
        )
        if (!is.null(comments)) {
            cmts <- conv__resolve_fragment_comments(comments, grp, n_obj)
            if (!is.null(cmts)) {
                comment_chunks[[i]] <- cmts
                has_comments <- TRUE
            }
        }
        offset <- offset + n_obj
    }

    all_records <- if (n_entries == 1L) {
        rebased_tables[[1L]]
    } else {
        data.table::rbindlist(rebased_tables, use.names = FALSE)
    }

    out <- conv__load(NULL, ep, all_records)
    if (has_comments) {
        all_comments <- vector("list", offset)
        pos <- 0L
        for (i in seq_len(n_entries)) {
            n_obj <- obj_counts[[i]]
            if (!is.null(comment_chunks[[i]])) {
                all_comments[pos + seq_len(n_obj)] <- comment_chunks[[i]]
            }
            pos <- pos + n_obj
        }
        data.table::set(out$object, NULL, "comment", all_comments)
    }

    list(out = out, counts = obj_counts)
}

# Rebase and compile one or more unexpanded long-table record fragments
# (data.table(id, class, index, value) with optional comment metadata) in a
# single batched conv__load() call, amortizing IDD lookups across converters.
conv__compile_records <- function(ep, record_list) {
    entries <- conv__flatten_record_entries(record_list)
    if (length(entries) == 0L) {
        return(NULL)
    }
    conv__compile_record_entries(ep, entries)$out
}

# Map local value$rleid values onto sequential rebased object ids starting at
# offset + 1 without mutating caller-owned input tables.
conv__rebase_value_rleid <- function(obj_rleid, val_rleid, offset) {
    n_obj <- length(obj_rleid)
    if (
        n_obj > 0L &&
            obj_rleid[[1L]] == 1L &&
            obj_rleid[[n_obj]] == n_obj &&
            !is.unsorted(obj_rleid, strictly = TRUE)
    ) {
        return(val_rleid + offset)
    }
    collapse::fmatch(val_rleid, obj_rleid) + offset
}

# Combine partial EnergyPlus expansion results and unexpanded long-table record
# fragments into one rebased object/value pair. Accepts conv__result() bundles
# (supporting $objects, $records, or both without discarding $facts/$audit),
# raw list(object, value) fragments from conv__add()/conv__load(), and raw
# long-table record tables/bundles. All unexpanded records are compiled in a
# single batched conv__load() pass while preserving exact input order.
conv__combine_outputs <- function(outputs, ep = NULL) {
    n_in <- length(outputs)
    if (n_in == 0L) {
        return(NULL)
    }

    extracted <- vector("list", n_in)
    n_obj_parts <- 0L
    n_rec_entries <- 0L
    n_slots <- 0L

    for (i in seq_len(n_in)) {
        item <- outputs[[i]]
        if (is.null(item)) {
            next
        }
        obj_part <- NULL
        rec_entries <- list()
        if (conv__is_result(item)) {
            if (
                !is.null(item$objects) &&
                    !is.null(item$objects$object) &&
                    nrow(item$objects$object) > 0L
            ) {
                obj_part <- item$objects
            }
            if (!is.null(item$records)) {
                rec_entries <- conv__flatten_record_entries(item$records)
            }
        } else if (is.data.frame(item) || conv__is_record_bundle(item)) {
            rec_entries <- conv__flatten_record_entries(item)
        } else if (
            is.list(item) &&
                !is.null(item$object) &&
                nrow(item$object) > 0L
        ) {
            obj_part <- item
        }
        if (is.null(obj_part) && length(rec_entries) == 0L) {
            next
        }
        extracted[[i]] <- list(obj = obj_part, rec = rec_entries)
        if (!is.null(obj_part)) {
            n_obj_parts <- n_obj_parts + 1L
            n_slots <- n_slots + 1L
        }
        n_rec_i <- length(rec_entries)
        if (n_rec_i > 0L) {
            n_rec_entries <- n_rec_entries + n_rec_i
            n_slots <- n_slots + n_rec_i
        }
    }
    if (n_slots == 0L) {
        return(NULL)
    }

    obj_parts <- vector("list", n_obj_parts)
    rec_entries <- vector("list", n_rec_entries)
    slot_is_rec <- logical(n_slots)
    slot_idx <- integer(n_slots)

    obj_pos <- 0L
    rec_pos <- 0L
    slot_pos <- 0L
    for (i in seq_len(n_in)) {
        ex <- extracted[[i]]
        if (is.null(ex)) {
            next
        }
        if (!is.null(ex$obj)) {
            obj_pos <- obj_pos + 1L
            slot_pos <- slot_pos + 1L
            obj_parts[[obj_pos]] <- ex$obj
            slot_is_rec[[slot_pos]] <- FALSE
            slot_idx[[slot_pos]] <- obj_pos
        }
        n_rec_i <- length(ex$rec)
        if (n_rec_i > 0L) {
            for (k in seq_len(n_rec_i)) {
                rec_pos <- rec_pos + 1L
                slot_pos <- slot_pos + 1L
                rec_entries[[rec_pos]] <- ex$rec[[k]]
                slot_is_rec[[slot_pos]] <- TRUE
                slot_idx[[slot_pos]] <- rec_pos
            }
        }
    }

    # Fast path 1: all fragments are unexpanded long-table records -> compile
    # in one conv__load() pass with zero extra binding or reordering overhead.
    if (n_obj_parts == 0L) {
        if (is.null(ep)) {
            stop(
                "'ep' must be provided to conv__combine_outputs() when combining unexpanded 'records'.",
                call. = FALSE
            )
        }
        return(conv__compile_record_entries(ep, rec_entries)$out)
    }

    # Fast path 2: all fragments are pre-expanded object/value tables.
    if (n_rec_entries == 0L) {
        if (n_obj_parts == 1L) {
            part <- obj_parts[[1L]]
            obj <- data.table::copy(part$object)
            val <- data.table::copy(part$value)
            data.table::set(obj, NULL, "rleid", seq_len(nrow(obj)))
            data.table::set(
                val,
                NULL,
                "rleid",
                conv__rebase_value_rleid(part$object$rleid, val$rleid, 0L)
            )
            return(list(object = obj, value = val))
        }
        val_rleids <- vector("list", n_obj_parts)
        offset <- 0L
        for (j in seq_len(n_obj_parts)) {
            part <- obj_parts[[j]]
            val_rleids[[j]] <- conv__rebase_value_rleid(
                part$object$rleid,
                part$value$rleid,
                offset
            )
            offset <- offset + nrow(part$object)
        }
        obj <- data.table::rbindlist(lapply(obj_parts, .subset2, "object"))
        val <- data.table::rbindlist(lapply(obj_parts, .subset2, "value"))
        data.table::set(obj, NULL, "rleid", seq_len(offset))
        data.table::set(
            val,
            NULL,
            "rleid",
            unlist(val_rleids, recursive = FALSE, use.names = FALSE)
        )
        return(list(object = obj, value = val))
    }

    # Mixed path: compile all record entries together in one conv__load() pass
    # and interleave rebased rleids so final object order matches outputs.
    if (is.null(ep)) {
        stop(
            "'ep' must be provided to conv__combine_outputs() when combining unexpanded 'records'.",
            call. = FALSE
        )
    }
    compiled <- conv__compile_record_entries(ep, rec_entries)
    rec_counts <- compiled$counts
    total_rec_objs <- sum(rec_counts)

    slot_offset <- integer(n_slots)
    offset <- 0L
    for (s in seq_len(n_slots)) {
        slot_offset[[s]] <- offset
        n_s <- if (slot_is_rec[[s]]) {
            rec_counts[[slot_idx[[s]]]]
        } else {
            nrow(obj_parts[[slot_idx[[s]]]]$object)
        }
        offset <- offset + n_s
    }

    rec_rleid_map <- integer(total_rec_objs)
    rec_cursor <- 0L
    for (s in seq_len(n_slots)) {
        if (slot_is_rec[[s]]) {
            cnt <- rec_counts[[slot_idx[[s]]]]
            rec_rleid_map[rec_cursor + seq_len(cnt)] <-
                slot_offset[[s]] + seq_len(cnt)
            rec_cursor <- rec_cursor + cnt
        }
    }

    obj_tables <- vector("list", n_obj_parts + 1L)
    val_tables <- vector("list", n_obj_parts + 1L)
    obj_rleids <- vector("list", n_obj_parts + 1L)
    val_rleids <- vector("list", n_obj_parts + 1L)

    last_obj_slot <- 0L
    for (s in seq_len(n_slots)) {
        if (!slot_is_rec[[s]]) {
            j <- slot_idx[[s]]
            part <- obj_parts[[j]]
            n_o <- nrow(part$object)
            obj_tables[[j]] <- part$object
            val_tables[[j]] <- part$value
            obj_rleids[[j]] <- slot_offset[[s]] + seq_len(n_o)
            val_rleids[[j]] <- conv__rebase_value_rleid(
                part$object$rleid,
                part$value$rleid,
                slot_offset[[s]]
            )
            last_obj_slot <- s
        }
    }
    obj_tables[[n_obj_parts + 1L]] <- compiled$out$object
    val_tables[[n_obj_parts + 1L]] <- compiled$out$value
    obj_rleids[[n_obj_parts + 1L]] <- rec_rleid_map[compiled$out$object$rleid]
    val_rleids[[n_obj_parts + 1L]] <- rec_rleid_map[compiled$out$value$rleid]

    obj <- data.table::rbindlist(obj_tables)
    val <- data.table::rbindlist(val_tables)
    data.table::set(
        obj,
        NULL,
        "rleid",
        unlist(obj_rleids, recursive = FALSE, use.names = FALSE)
    )
    data.table::set(
        val,
        NULL,
        "rleid",
        unlist(val_rleids, recursive = FALSE, use.names = FALSE)
    )

    # Reorder only when at least one record slot preceded an object slot.
    if (last_obj_slot > 0L && any(slot_is_rec[seq_len(last_obj_slot)])) {
        data.table::setorderv(obj, "rleid")
        data.table::setorderv(val, c("rleid", "field_index"))
    }

    list(object = obj, value = val)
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
# state atomically. Accepts expanded list(object, value) pairs as well as
# conv__result() bundles carrying $objects, $records, or both.
conv__commit_outputs <- function(ep, combined) {
    if (conv__is_result(combined)) {
        combined <- if (!is.null(combined$records)) {
            conv__combine_outputs(list(combined), ep = ep)
        } else {
            combined$objects
        }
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

# Construct an in-memory eplusr Epw object from serialized EPW lines through a
# scoped temporary file, then detach the deleted backing path so the returned
# object never holds a dangling file reference (callers persist via $save()).
conv__read_epw_lines <- function(lines, prefix = "destep-") {
    if (!is_character(lines) || length(lines) == 0L) {
        stop(
            "`lines` must be a non-empty character vector without missing values.",
            call. = FALSE
        )
    }
    path <- tempfile(prefix, fileext = ".epw")
    on.exit(unlink(path), add = TRUE)
    writeLines(lines, path, useBytes = TRUE)
    epw <- suppressWarnings(eplusr::read_epw(path))
    conv__detach_temporary_path(epw)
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
