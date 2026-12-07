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
conv__comment <- function(ep, class = NULL, object = NULL, comment) {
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
conv__add <- function(ep, ..., .env = parent.frame()) {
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
        if (collapse::any_duplicated(pos)) {
            stop(
                "Record comments contain duplicate object comment key(s).",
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

    out <- conv__load(ep, all_records)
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

# Predicate identifying an expanded list(object, value) fragment produced by
# conv__add(), conv__load(), or conv__compile_records().
conv__is_expanded_output <- function(x) {
    if (!is.list(x) || is.data.frame(x) || conv__is_result(x)) {
        return(FALSE)
    }
    nms <- names(x)
    !is.null(nms) &&
        "object" %in% nms &&
        "value" %in% nms &&
        is.data.frame(x$object) &&
        is.data.frame(x$value)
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
        } else if (conv__is_expanded_output(item)) {
            if (nrow(item$object) > 0L) {
                obj_part <- item
            }
        } else if (
            is.data.frame(item) || conv__is_record_bundle(item) || is.list(item)
        ) {
            rec_entries <- conv__flatten_record_entries(item)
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
conv__load <- function(ep, ..., .env = parent.frame()) {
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

# Read-only per-IDD-version cache of EnergyPlus class field schemas keyed by
# as.character(ep$version()) -> class name, shared by conv__idd_field_name(s)
# and the deferred fixed-schema spec-to-records seam so repeated lookups across
# a conversion avoid redundant eplusr::get_idd_field() / ep$definition() calls.
conv__idd_cache <- new.env(parent = emptyenv())

# Read one EnergyPlus class's field schema directly from eplusr's internal IDD
# tables without constructing an IddObject wrapper. Delegates invalid class
# names to eplusr::get_idd_class() to preserve standard error diagnostics.
conv__idd_read_class_schema <- function(ep, class) {
    idd_env <- eplusr::get_priv_env(ep)$idd_env()
    cls_dt <- idd_env$class
    cls_pos <- collapse::fmatch(class, cls_dt$class_name)
    if (is.na(cls_pos)) {
        cls_us <- tolower(gsub("[^[:alnum:]]+", "_", class))
        cls_pos <- collapse::fmatch(cls_us, cls_dt$class_name_us)
    }
    if (is.na(cls_pos)) {
        cls_info <- eplusr::get_idd_class(idd_env, class, underscore = TRUE)
        cls_pos <- collapse::fmatch(cls_info$class_id[[1L]], cls_dt$class_id)
    }
    cls_id <- cls_dt$class_id[[cls_pos]]
    cls_name <- cls_dt$class_name[[cls_pos]]

    fld_dt <- idd_env$field
    rows <- collapse::whichv(fld_dt$class_id, cls_id)
    f_idx <- fld_dt$field_index[rows]
    f_name <- fld_dt$field_name[rows]
    f_us <- fld_dt$field_name_us[rows]
    if (!identical(f_idx, seq_along(f_idx))) {
        ord <- order(f_idx)
        f_idx <- f_idx[ord]
        f_name <- f_name[ord]
        f_us <- f_us[ord]
    }

    list(
        class_id = cls_id,
        class_name = cls_name,
        num_extensible = cls_dt$num_extensible[[cls_pos]],
        field_index = f_idx,
        field_name = f_name,
        field_name_us = f_us,
        has_dup_us = collapse::any_duplicated(f_us)
    )
}

# Fetch (and cache) the read-only IDD field schema for one class under the
# target model's IDD version. Pass refresh = TRUE after eplusr expands
# extensible field groups on that class.
conv__idd_class_schema <- function(ep, class, refresh = FALSE) {
    if (
        !is.character(class) ||
            length(class) != 1L ||
            is.na(class) ||
            !nzchar(class)
    ) {
        stop(
            "`class` must be a non-empty character scalar.",
            call. = FALSE
        )
    }
    ver <- as.character(ep$version())
    ver_env <- conv__idd_cache[[ver]]
    if (is.null(ver_env)) {
        ver_env <- new.env(parent = emptyenv())
        conv__idd_cache[[ver]] <- ver_env
    }
    if (!refresh) {
        cached <- ver_env[[class]]
        if (!is.null(cached)) {
            return(cached)
        }
    }
    schema <- conv__idd_read_class_schema(ep, class)
    ver_env[[schema$class_name]] <- schema
    if (!identical(class, schema$class_name)) {
        ver_env[[class]] <- schema
    }
    schema
}

# Resolve a vector of positional IDD field names for one class using the
# per-version IDD schema cache, falling back to eplusr::get_idd_field() when
# extensible groups must be expanded or non-positional/invalid inputs require
# standard eplusr validation.
conv__idd_field_names <- function(ep, class, fields) {
    schema <- conv__idd_class_schema(ep, class)
    if (
        is.numeric(fields) &&
            length(fields) > 0L &&
            !anyNA(fields) &&
            all(is.finite(fields)) &&
            all(fields >= 1) &&
            all(fields == floor(fields))
    ) {
        idx <- as.integer(fields)
        n_known <- length(schema$field_name)
        if (max(idx) <= n_known) {
            return(schema$field_name[idx])
        }
    }
    res <- eplusr::get_idd_field(
        eplusr::get_priv_env(ep)$idd_env(),
        class = schema$class_name,
        field = fields,
        complete = FALSE
    )
    if (schema$num_extensible > 0L) {
        conv__idd_class_schema(ep, schema$class_name, refresh = TRUE)
    }
    res$field_name
}

# Resolve one positional IDD field name for an EnergyPlus class.
conv__idd_field_name <- function(ep, class, field) {
    conv__idd_field_names(ep, class, field)[[1L]]
}

# Resolve named (underscored, exact IDD, or ..N positional) and unnamed
# positional spec fields into validated 1-based integer IDD field indices for
# one EnergyPlus class, expanding extensible groups via eplusr only on miss.
conv__idd_resolve_field_indices <- function(ep, schema, field_names, n_fields) {
    if (n_fields == 0L) {
        return(integer())
    }
    if (is.null(field_names)) {
        idx <- seq_len(n_fields)
        if (n_fields > length(schema$field_index)) {
            eplusr::get_idd_field(
                eplusr::get_priv_env(ep)$idd_env(),
                class = schema$class_name,
                field = n_fields,
                complete = FALSE
            )
            conv__idd_class_schema(ep, schema$class_name, refresh = TRUE)
        }
        return(idx)
    }

    named_pos <- which(nzchar(field_names))
    unnamed_pos <- which(!nzchar(field_names))
    idx <- rep.int(NA_integer_, n_fields)

    if (length(named_pos) > 0L) {
        raw_named <- field_names[named_pos]
        # Fast path: match standard underscored lowercase field names directly
        # without regex normalization unless a class has duplicate field_name_us.
        matched <- if (isTRUE(schema$has_dup_us)) {
            collapse::fmatch(raw_named, schema$field_name)
        } else {
            collapse::fmatch(raw_named, schema$field_name_us)
        }
        miss <- collapse::whichNA(matched)

        if (length(miss) > 0L) {
            miss_raw <- raw_named[miss]
            is_dot_idx <- grepl("^\\.\\.[1-9][0-9]*$", miss_raw)
            if (any(is_dot_idx)) {
                dot_pos <- which(is_dot_idx)
                dot_idx <- as.integer(substring(miss_raw[dot_pos], 3L))
                if (max(dot_idx) > length(schema$field_index)) {
                    eplusr::get_idd_field(
                        eplusr::get_priv_env(ep)$idd_env(),
                        class = schema$class_name,
                        field = dot_idx,
                        complete = FALSE
                    )
                    schema <- conv__idd_class_schema(
                        ep,
                        schema$class_name,
                        refresh = TRUE
                    )
                }
                matched[miss[dot_pos]] <- dot_idx
                miss <- miss[!is_dot_idx]
            }
        }

        if (length(miss) > 0L) {
            miss_raw <- raw_named[miss]
            exact_hit <- if (isTRUE(schema$has_dup_us)) {
                collapse::fmatch(
                    tolower(gsub("[^[:alnum:]]+", "_", miss_raw)),
                    schema$field_name_us
                )
            } else {
                collapse::fmatch(miss_raw, schema$field_name)
            }
            found <- collapse::whichNA(exact_hit, invert = TRUE)
            if (length(found) > 0L) {
                matched[miss[found]] <- exact_hit[found]
                miss <- miss[-found]
            }
        }

        if (length(miss) > 0L && !isTRUE(schema$has_dup_us)) {
            miss_us <- tolower(gsub("[^[:alnum:]]+", "_", raw_named[miss]))
            us_hit <- collapse::fmatch(miss_us, schema$field_name_us)
            found <- collapse::whichNA(us_hit, invert = TRUE)
            if (length(found) > 0L) {
                matched[miss[found]] <- us_hit[found]
                miss <- miss[-found]
            }
        }

        if (length(miss) > 0L) {
            # Expand extensible fields or emit standard eplusr invalid-field
            # errors for names not yet present in the cached IDD field table.
            resolved <- eplusr::get_idd_field(
                eplusr::get_priv_env(ep)$idd_env(),
                class = schema$class_name,
                field = raw_named[miss],
                underscore = TRUE,
                complete = FALSE
            )
            matched[miss] <- resolved$field_index
            if (schema$num_extensible > 0L) {
                schema <- conv__idd_class_schema(
                    ep,
                    schema$class_name,
                    refresh = TRUE
                )
            }
        }

        idx[named_pos] <- matched
    }

    if (length(unnamed_pos) > 0L) {
        used <- idx[named_pos]
        max_pool <- max(c(n_fields, used, 0L)) + length(unnamed_pos)
        avail <- setdiff(seq_len(max_pool), used)
        pos_idx <- avail[seq_along(unnamed_pos)]
        if (max(pos_idx) > length(schema$field_index)) {
            eplusr::get_idd_field(
                eplusr::get_priv_env(ep)$idd_env(),
                class = schema$class_name,
                field = max(pos_idx),
                complete = FALSE
            )
            conv__idd_class_schema(ep, schema$class_name, refresh = TRUE)
        }
        idx[unnamed_pos] <- pos_idx
    }

    if (collapse::any_duplicated(idx)) {
        dup <- idx[collapse::fduplicated(idx)][[1L]]
        stop(
            sprintf(
                "Duplicate field index %i in spec for class '%s'.",
                dup,
                schema$class_name
            ),
            call. = FALSE
        )
    }

    idx
}

# Coerce one non-NULL columnar field value to character(n_obj), recycling
# length-1 scalars to match conv__add()'s paired (:=) vectorization semantics.
conv__normalize_spec_column <- function(val, n_obj, class_name, field_label) {
    if (!is.atomic(val)) {
        stop(
            sprintf(
                "Field '%s' in spec for class '%s' must be an atomic vector or NULL.",
                field_label,
                class_name
            ),
            call. = FALSE
        )
    }
    chr <- if (is.character(val)) {
        val
    } else if (is.logical(val) && collapse::allNA(val)) {
        rep.int(NA_character_, length(val))
    } else {
        as.character(val)
    }
    if (length(chr) == 1L && n_obj > 1L) {
        return(rep.int(chr, n_obj))
    }
    chr
}

# Resolve one spec's optional comment payload (NULL, length-n character/list,
# or data.frame(id, [class], comment)) into canonical (id, class, comment)
# vectors shifted by id_offset so comments never rely on global name matching.
conv__resolve_spec_comments <- function(
    comments,
    n_obj,
    class_name,
    ep,
    id_offset = 0L
) {
    if (is.null(comments)) {
        return(NULL)
    }
    if (n_obj == 0L) {
        if (
            (is.data.frame(comments) && nrow(comments) == 0L) ||
                ((is.character(comments) || is.list(comments)) &&
                    length(comments) == 0L)
        ) {
            return(NULL)
        }
        stop(
            sprintf(
                "Comments were supplied for empty spec of class '%s'.",
                class_name
            ),
            call. = FALSE
        )
    }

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
        raw_id <- as.integer(comments$id)
        if (anyNA(raw_id) || any(raw_id < 1L | raw_id > n_obj)) {
            stop(
                "Record comments contain object id(s) not present in records.",
                call. = FALSE
            )
        }
        if ("class" %in% names(comments)) {
            raw_cls <- as.character(comments$class)
            if (anyNA(raw_cls)) {
                stop(
                    "Record comments contain object id(s) not present in records.",
                    call. = FALSE
                )
            }
            uniq_cls <- collapse::funique(raw_cls)
            for (u in uniq_cls) {
                if (!identical(u, class_name)) {
                    canon <- tryCatch(
                        conv__idd_class_schema(ep, u)$class_name,
                        error = function(e) NA_character_
                    )
                    if (!identical(canon, class_name)) {
                        stop(
                            "Record comments contain object id(s) not present in records.",
                            call. = FALSE
                        )
                    }
                }
            }
        }
        if (collapse::any_duplicated(raw_id)) {
            stop(
                "Record comments contain duplicate object comment key(s).",
                call. = FALSE
            )
        }
        ids <- integer(n_rows)
        vals <- vector("list", n_rows)
        kept <- 0L
        cmt_col <- comments$comment
        for (k in seq_len(n_rows)) {
            norm <- conv__normalize_comment_entry(cmt_col[[k]])
            if (!is.null(norm)) {
                kept <- kept + 1L
                ids[[kept]] <- raw_id[[k]] + id_offset
                vals[[kept]] <- norm
            }
        }
        if (kept == 0L) {
            return(NULL)
        }
        return(list(
            id = ids[seq_len(kept)],
            class = rep.int(class_name, kept),
            comment = vals[seq_len(kept)]
        ))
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
        ids <- integer(n_obj)
        vals <- vector("list", n_obj)
        kept <- 0L
        for (k in seq_len(n_obj)) {
            norm <- conv__normalize_comment_entry(comments[[k]])
            if (!is.null(norm)) {
                kept <- kept + 1L
                ids[[kept]] <- k + id_offset
                vals[[kept]] <- norm
            }
        }
        if (kept == 0L) {
            return(NULL)
        }
        return(list(
            id = ids[seq_len(kept)],
            class = rep.int(class_name, kept),
            comment = vals[seq_len(kept)]
        ))
    }

    stop(
        "Record 'comments' must be NULL, a data.frame(id, comment), or a length-matched character/list vector.",
        call. = FALSE
    )
}

# Expand one fixed-schema columnar class spec into column-major long-table
# vectors (id, class, index, value) with zero per-object transpose overhead.
# Interior NULL fields below max(field_index) are elided because conv__load()
# fills fields 1..max(field_index) with IDD defaults automatically, while a
# trailing NULL at max(field_index) is retained to match conv__add() field span.
conv__spec_to_chunks <- function(ep, class, fields, id_offset = 0L) {
    if (is.null(fields)) {
        return(NULL)
    }
    if (!is.list(fields)) {
        stop(
            sprintf(
                "Spec fields for class '%s' must be a list, data.frame, or NULL.",
                class
            ),
            call. = FALSE
        )
    }
    schema <- conv__idd_class_schema(ep, class)
    cls_name <- schema$class_name

    if (is.data.frame(fields) && nrow(fields) == 0L) {
        return(list(n_obj = 0L, class_name = cls_name))
    }

    n_fields <- length(fields)
    if (n_fields == 0L) {
        return(list(
            id = id_offset + 1L,
            class = cls_name,
            index = 1L,
            value = NA_character_,
            n_obj = 1L,
            class_name = cls_name
        ))
    }

    field_names <- names(fields)
    field_idx <- conv__idd_resolve_field_indices(
        ep,
        schema,
        field_names,
        n_fields
    )

    is_null <- vapply(fields, is.null, logical(1L))
    non_null_pos <- which(!is_null)
    if (length(non_null_pos) == 0L) {
        n_obj <- 1L
        max_idx <- max(field_idx)
        return(list(
            id = id_offset + 1L,
            class = cls_name,
            index = max_idx,
            value = NA_character_,
            n_obj = 1L,
            class_name = cls_name
        ))
    }

    non_null_vals <- fields[non_null_pos]
    for (j in seq_along(non_null_pos)) {
        if (!is.atomic(non_null_vals[[j]])) {
            lbl <- if (
                !is.null(field_names) &&
                    nzchar(field_names[[non_null_pos[[j]]]])
            ) {
                field_names[[non_null_pos[[j]]]]
            } else {
                as.character(non_null_pos[[j]])
            }
            stop(
                sprintf(
                    "Field '%s' in spec for class '%s' must be an atomic vector or NULL.",
                    lbl,
                    cls_name
                ),
                call. = FALSE
            )
        }
    }

    lens <- lengths(non_null_vals)
    if (any(lens == 0L)) {
        if (any(lens > 1L)) {
            stop(
                sprintf(
                    "Incompatible field vector lengths (%s) in spec for class '%s'.",
                    paste(unique(lens), collapse = ", "),
                    cls_name
                ),
                call. = FALSE
            )
        }
        return(list(n_obj = 0L, class_name = cls_name))
    }

    n_obj <- max(lens)
    if (any(lens != 1L & lens != n_obj)) {
        stop(
            sprintf(
                "Incompatible field vector lengths (%s) in spec for class '%s'; expected length 1 or %i.",
                paste(unique(lens), collapse = ", "),
                cls_name,
                n_obj
            ),
            call. = FALSE
        )
    }

    # Retain all non-NULL fields plus the maximum-index NULL field (if any) so
    # expanded field span matches conv__add(..., class := list(...)) exactly.
    max_idx <- max(field_idx)
    keep_pos <- non_null_pos
    max_pos <- collapse::whichv(field_idx, max_idx)[[1L]]
    if (is_null[[max_pos]]) {
        keep_pos <- c(keep_pos, max_pos)
    }

    n_keep <- length(keep_pos)
    kept_idx <- field_idx[keep_pos]
    col_vals <- vector("list", n_keep)
    for (k in seq_len(n_keep)) {
        p <- keep_pos[[k]]
        if (is_null[[p]]) {
            col_vals[[k]] <- rep.int(NA_character_, n_obj)
        } else {
            lbl <- if (!is.null(field_names) && nzchar(field_names[[p]])) {
                field_names[[p]]
            } else {
                as.character(p)
            }
            col_vals[[k]] <- conv__normalize_spec_column(
                fields[[p]],
                n_obj,
                cls_name,
                lbl
            )
        }
    }

    # Column-major ordering preserves exact 1..n_obj first-appearance object
    # order in collapse::GRP(list(id, class), sort = FALSE) and conv__load()
    # without per-object R-level transposes.
    obj_seq <- seq.int(id_offset + 1L, length.out = n_obj)
    list(
        id = rep.int(obj_seq, n_keep),
        class = rep.int(cls_name, n_obj * n_keep),
        index = rep(kept_idx, each = n_obj),
        value = unlist(col_vals, recursive = FALSE, use.names = FALSE),
        n_obj = n_obj,
        class_name = cls_name
    )
}

# Build a deferred standard long-table record fragment (or (id, class)-keyed
# record bundle when comments are supplied) from one EnergyPlus class's
# fixed-schema columnar field list. Set compile = TRUE when standalone callers
# need an immediately expanded conv__add()-equivalent list(object, value).
conv__spec_records <- function(
    ep,
    class,
    fields = list(),
    comments = NULL,
    compile = FALSE
) {
    chunk <- conv__spec_to_chunks(ep, class, fields, id_offset = 0L)
    if (is.null(chunk) || chunk$n_obj == 0L) {
        if (!is.null(comments)) {
            conv__resolve_spec_comments(
                comments,
                n_obj = 0L,
                class_name = if (is.null(chunk)) class else chunk$class_name,
                ep = ep
            )
        }
        return(NULL)
    }

    records <- data.table::data.table(
        id = chunk$id,
        class = chunk$class,
        index = chunk$index,
        value = chunk$value
    )
    cmt_chunk <- conv__resolve_spec_comments(
        comments,
        n_obj = chunk$n_obj,
        class_name = chunk$class_name,
        ep = ep,
        id_offset = 0L
    )
    out <- if (is.null(cmt_chunk)) {
        records
    } else {
        list(
            records = records,
            comments = data.table::data.table(
                id = cmt_chunk$id,
                class = cmt_chunk$class,
                comment = cmt_chunk$comment
            )
        )
    }
    if (isTRUE(compile)) {
        return(conv__compile_records(ep, out))
    }
    out
}

# Build one consolidated deferred long-table record fragment (or (id, class)-
# keyed record bundle when comments are supplied) from a named list of
# EnergyPlus class -> fixed-schema columnar field lists. Skips NULL and 0-row
# entries, supports duplicate class names across distinct field schemas, and
# isolates per-object comments strictly by (id, class) without global name
# matching. Set compile = TRUE for eager standalone compilation.
conv__records_from_specs <- function(
    ep,
    specs,
    comments = NULL,
    compile = FALSE
) {
    if (is.null(specs) || length(specs) == 0L) {
        if (!is.null(comments)) {
            is_empty_cmt <- (is.data.frame(comments) && nrow(comments) == 0L) ||
                ((is.list(comments) || is.character(comments)) &&
                    length(comments) == 0L)
            if (!is_empty_cmt) {
                stop(
                    "Comments were supplied for an empty 'specs' list.",
                    call. = FALSE
                )
            }
        }
        return(NULL)
    }
    if (!is.list(specs) || is.data.frame(specs)) {
        stop(
            "'specs' must be a named list of class field specifications.",
            call. = FALSE
        )
    }

    n_specs <- length(specs)
    spec_classes <- names(specs)
    if (is.null(spec_classes)) {
        stop(
            "'specs' must be a named list keyed by EnergyPlus class name.",
            call. = FALSE
        )
    }

    cmt_is_df <- is.data.frame(comments)
    cmt_is_per_spec <- !is.null(comments) && !cmt_is_df
    if (cmt_is_per_spec) {
        if (!is.list(comments) || length(comments) != n_specs) {
            stop(
                sprintf(
                    "Per-spec 'comments' must be NULL, a data.frame(id, [class], comment), or a list of length %i matching 'specs'.",
                    n_specs
                ),
                call. = FALSE
            )
        }
    }

    ids <- vector("list", n_specs)
    classes <- vector("list", n_specs)
    indices <- vector("list", n_specs)
    values <- vector("list", n_specs)
    obj_class_chunks <- vector("list", n_specs)
    n_non_empty <- 0L
    id_offset <- 0L

    cmt_ids <- vector("list", n_specs)
    cmt_classes <- vector("list", n_specs)
    cmt_vals <- vector("list", n_specs)
    n_cmt_chunks <- 0L

    for (i in seq_len(n_specs)) {
        fields <- specs[[i]]
        cls_in <- spec_classes[[i]]
        if (is.null(fields)) {
            if (cmt_is_per_spec && !is.null(comments[[i]])) {
                conv__resolve_spec_comments(
                    comments[[i]],
                    n_obj = 0L,
                    class_name = cls_in,
                    ep = ep
                )
            }
            next
        }
        if (is.na(cls_in) || !nzchar(cls_in)) {
            stop(
                sprintf(
                    "Spec element #%i is missing an EnergyPlus class name.",
                    i
                ),
                call. = FALSE
            )
        }

        chunk <- conv__spec_to_chunks(
            ep,
            cls_in,
            fields,
            id_offset = id_offset
        )
        if (is.null(chunk) || chunk$n_obj == 0L) {
            if (cmt_is_per_spec && !is.null(comments[[i]])) {
                conv__resolve_spec_comments(
                    comments[[i]],
                    n_obj = 0L,
                    class_name = if (is.null(chunk)) {
                        cls_in
                    } else {
                        chunk$class_name
                    },
                    ep = ep
                )
            }
            next
        }

        n_non_empty <- n_non_empty + 1L
        ids[[n_non_empty]] <- chunk$id
        classes[[n_non_empty]] <- chunk$class
        indices[[n_non_empty]] <- chunk$index
        values[[n_non_empty]] <- chunk$value
        obj_class_chunks[[n_non_empty]] <- rep.int(
            chunk$class_name,
            chunk$n_obj
        )

        if (cmt_is_per_spec && !is.null(comments[[i]])) {
            cmt_chunk <- conv__resolve_spec_comments(
                comments[[i]],
                n_obj = chunk$n_obj,
                class_name = chunk$class_name,
                ep = ep,
                id_offset = id_offset
            )
            if (!is.null(cmt_chunk)) {
                n_cmt_chunks <- n_cmt_chunks + 1L
                cmt_ids[[n_cmt_chunks]] <- cmt_chunk$id
                cmt_classes[[n_cmt_chunks]] <- cmt_chunk$class
                cmt_vals[[n_cmt_chunks]] <- cmt_chunk$comment
            }
        }

        id_offset <- id_offset + chunk$n_obj
    }

    if (id_offset == 0L) {
        if (cmt_is_df && nrow(comments) > 0L) {
            stop(
                "Record comments contain object id(s) not present in records.",
                call. = FALSE
            )
        }
        return(NULL)
    }

    keep <- seq_len(n_non_empty)
    records <- data.table::data.table(
        id = unlist(ids[keep], recursive = FALSE, use.names = FALSE),
        class = unlist(classes[keep], recursive = FALSE, use.names = FALSE),
        index = unlist(indices[keep], recursive = FALSE, use.names = FALSE),
        value = unlist(values[keep], recursive = FALSE, use.names = FALSE)
    )

    comments_dt <- NULL
    if (cmt_is_df && nrow(comments) > 0L) {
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
        obj_ids <- seq_len(id_offset)
        obj_classes <- unlist(
            obj_class_chunks[keep],
            recursive = FALSE,
            use.names = FALSE
        )
        raw_id <- as.integer(comments$id)
        pos <- if ("class" %in% names(comments)) {
            raw_cls <- as.character(comments$class)
            if (anyNA(raw_cls)) {
                rep.int(NA_integer_, nrow(comments))
            } else {
                pos_direct <- collapse::fmatch(
                    list(raw_id, raw_cls),
                    list(obj_ids, obj_classes)
                )
                miss_c <- collapse::whichNA(pos_direct)
                if (length(miss_c) > 0L) {
                    uniq_cls <- collapse::funique(raw_cls[miss_c])
                    canon_map <- vapply(
                        uniq_cls,
                        function(u) {
                            tryCatch(
                                conv__idd_class_schema(ep, u)$class_name,
                                error = function(e) NA_character_
                            )
                        },
                        character(1L)
                    )
                    canon_cls <- unname(
                        canon_map[collapse::fmatch(raw_cls[miss_c], uniq_cls)]
                    )
                    pos_direct[miss_c] <- collapse::fmatch(
                        list(raw_id[miss_c], canon_cls),
                        list(obj_ids, obj_classes)
                    )
                }
                pos_direct
            }
        } else {
            collapse::fmatch(raw_id, obj_ids)
        }
        if (anyNA(pos)) {
            stop(
                "Record comments contain object id(s) not present in records.",
                call. = FALSE
            )
        }
        if (collapse::any_duplicated(pos)) {
            stop(
                "Record comments contain duplicate object comment key(s).",
                call. = FALSE
            )
        }
        n_rows <- nrow(comments)
        out_ids <- integer(n_rows)
        out_cls <- character(n_rows)
        out_vals <- vector("list", n_rows)
        kept_c <- 0L
        cmt_col <- comments$comment
        for (k in seq_len(n_rows)) {
            norm <- conv__normalize_comment_entry(cmt_col[[k]])
            if (!is.null(norm)) {
                kept_c <- kept_c + 1L
                out_ids[[kept_c]] <- obj_ids[[pos[[k]]]]
                out_cls[[kept_c]] <- obj_classes[[pos[[k]]]]
                out_vals[[kept_c]] <- norm
            }
        }
        if (kept_c > 0L) {
            comments_dt <- data.table::data.table(
                id = out_ids[seq_len(kept_c)],
                class = out_cls[seq_len(kept_c)],
                comment = out_vals[seq_len(kept_c)]
            )
        }
    } else if (n_cmt_chunks > 0L) {
        c_keep <- seq_len(n_cmt_chunks)
        comments_dt <- data.table::data.table(
            id = unlist(cmt_ids[c_keep], recursive = FALSE, use.names = FALSE),
            class = unlist(
                cmt_classes[c_keep],
                recursive = FALSE,
                use.names = FALSE
            ),
            comment = unlist(
                cmt_vals[c_keep],
                recursive = FALSE,
                use.names = FALSE
            )
        )
    }

    out <- if (is.null(comments_dt)) {
        records
    } else {
        list(records = records, comments = comments_dt)
    }
    if (isTRUE(compile)) {
        return(conv__compile_records(ep, out))
    }
    out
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
        ep,
        "Version",
        comment = sprintf(
            "Converted from DeST v%i.%i",
            ver$MAJOR[[1L]],
            ver$MINOR[[1L]]
        )
    )
}
