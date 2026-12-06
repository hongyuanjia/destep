# Shared EnergyPlus EMS object builder for pre-load assembly (conv-moisture.R)
# and post-load IDF mutation (conv-state-controls.R, conv-hvac-treatment.R).
# Centralizes version-aware extensible IDD field lookups (e.g. A4, A5, ... on
# EnergyManagementSystem:Program and GlobalVariable) so callers supply named
# fields or clean line/variable vectors without duplicating IDD queries.

# Build a named field list for one EnergyManagementSystem:Program object using
# the target IDD's extensible line field names.
ems__program_fields <- function(ep, name, lines, line_fields = NULL) {
    checkmate::assert_string(name, min.chars = 1L)
    checkmate::assert_character(lines, any.missing = FALSE)
    n <- length(lines)
    if (n == 0L) {
        return(list(name = name))
    }
    if (is.null(line_fields)) {
        line_fields <- conv__idd_field_names(
            ep,
            "EnergyManagementSystem:Program",
            seq_len(n) + 1L
        )
    } else {
        line_fields <- line_fields[seq_len(n)]
    }
    c(list(name = name), stats::setNames(as.list(lines), line_fields))
}

# Build a named field list for one EnergyManagementSystem:GlobalVariable object
# using the target IDD's extensible variable field names.
ems__global_variable_fields <- function(ep, variables, var_fields = NULL) {
    checkmate::assert_character(variables, min.len = 1L, any.missing = FALSE)
    n <- length(variables)
    if (is.null(var_fields)) {
        var_fields <- conv__idd_field_names(
            ep,
            "EnergyManagementSystem:GlobalVariable",
            seq_len(n)
        )
    } else {
        var_fields <- var_fields[seq_len(n)]
    }
    stats::setNames(as.list(variables), var_fields)
}

# Build a named field list for one EnergyManagementSystem:ProgramCallingManager
# object supporting one or more programs in order.
ems__calling_manager_fields <- function(
    ep,
    name,
    calling_point,
    programs,
    program_fields = NULL
) {
    checkmate::assert_string(name, min.chars = 1L)
    checkmate::assert_string(calling_point, min.chars = 1L)
    checkmate::assert_character(programs, min.len = 1L, any.missing = FALSE)
    n <- length(programs)
    if (is.null(program_fields)) {
        program_fields <- conv__idd_field_names(
            ep,
            "EnergyManagementSystem:ProgramCallingManager",
            seq_len(n) + 2L
        )
    } else {
        program_fields <- program_fields[seq_len(n)]
    }
    c(
        list(
            name = name,
            energyplus_model_calling_point = calling_point
        ),
        stats::setNames(as.list(programs), program_fields)
    )
}

# Replace the shared placeholder token in EMS identifiers and Erl lines with a
# concrete per-object prefix (e.g. "P_Flow" -> "DeST_Vent_Predict_1_Flow").
ems__substitute_prefix <- function(prefix, text, placeholder = "P_") {
    gsub(placeholder, paste0(prefix, "_"), text, fixed = TRUE)
}

# Resolve a named list of EMS/supporting object specifications into eplusr field
# lists, caching extensible IDD field names once per class across the batch.
ems__resolve_specs <- function(ep, specs) {
    specs <- Filter(Negate(is.null), specs)
    if (length(specs) == 0L) {
        return(list())
    }
    classes <- names(specs)
    if (is.null(classes) || any(!nzchar(classes))) {
        stop(
            "'specs' must be a named list keyed by EnergyPlus class name.",
            call. = FALSE
        )
    }

    # Resolve extensible IDD field names once up to the widest spec per class
    # instead of calling eplusr:::get_idd_field() per object, and touch only
    # the three extensible EMS classes rather than re-scanning every sensor.
    resolved <- specs

    prog_idx <- collapse::whichv(classes, "EnergyManagementSystem:Program")
    if (length(prog_idx) > 0L) {
        prog_idx <- prog_idx[vapply(
            specs[prog_idx],
            function(s) "lines" %in% names(s),
            logical(1L)
        )]
        if (length(prog_idx) > 0L) {
            max_lines <- max(vapply(
                specs[prog_idx],
                function(s) length(s$lines),
                integer(1L)
            ))
            line_fields <- if (max_lines > 0L) {
                conv__idd_field_names(
                    ep,
                    "EnergyManagementSystem:Program",
                    seq_len(max_lines) + 1L
                )
            }
            for (i in prog_idx) {
                spec <- specs[[i]]
                resolved[[i]] <- ems__program_fields(
                    ep,
                    spec$name,
                    spec$lines,
                    line_fields
                )
            }
        }
    }

    var_idx <- collapse::whichv(
        classes,
        "EnergyManagementSystem:GlobalVariable"
    )
    if (length(var_idx) > 0L) {
        var_idx <- var_idx[vapply(
            specs[var_idx],
            function(s) "variables" %in% names(s),
            logical(1L)
        )]
        if (length(var_idx) > 0L) {
            max_vars <- max(vapply(
                specs[var_idx],
                function(s) length(s$variables),
                integer(1L)
            ))
            var_fields <- if (max_vars > 0L) {
                conv__idd_field_names(
                    ep,
                    "EnergyManagementSystem:GlobalVariable",
                    seq_len(max_vars)
                )
            }
            for (i in var_idx) {
                spec <- specs[[i]]
                resolved[[i]] <- ems__global_variable_fields(
                    ep,
                    spec$variables,
                    var_fields
                )
            }
        }
    }

    mgr_idx <- collapse::whichv(
        classes,
        "EnergyManagementSystem:ProgramCallingManager"
    )
    if (length(mgr_idx) > 0L) {
        mgr_idx <- mgr_idx[vapply(
            specs[mgr_idx],
            function(s) "programs" %in% names(s),
            logical(1L)
        )]
        if (length(mgr_idx) > 0L) {
            max_progs <- max(vapply(
                specs[mgr_idx],
                function(s) length(s$programs),
                integer(1L)
            ))
            prog_fields <- if (max_progs > 0L) {
                conv__idd_field_names(
                    ep,
                    "EnergyManagementSystem:ProgramCallingManager",
                    seq_len(max_progs) + 2L
                )
            }
            for (i in mgr_idx) {
                spec <- specs[[i]]
                resolved[[i]] <- ems__calling_manager_fields(
                    ep,
                    spec$name,
                    spec$energyplus_model_calling_point,
                    spec$programs,
                    prog_fields
                )
            }
        }
    }

    resolved
}

# Add a batch of EMS (and companion) object specifications directly to an
# existing eplusr::Idf model in a single model$add() call.
ems__add_to_model <- function(model, specs, .default = TRUE) {
    resolved <- ems__resolve_specs(model, specs)
    if (length(resolved) == 0L) {
        return(invisible(NULL))
    }
    invisible(do.call(model$add, c(resolved, list(.default = .default))))
}

# Expand a batch of EMS (and companion) object specifications through the
# pre-load conv__add() pipeline in one call, preserving deterministic class and
# input order without per-class expansion overhead.
ems__build_objects <- function(dest, ep, specs, class_order = NULL) {
    resolved <- ems__resolve_specs(ep, specs)
    if (length(resolved) == 0L) {
        return(NULL)
    }
    classes <- names(resolved)
    ordered_classes <- if (is.null(class_order)) {
        unique(classes)
    } else {
        class_order
    }
    cls_rank <- collapse::fmatch(classes, ordered_classes)
    keep <- collapse::whichNA(cls_rank, invert = TRUE)
    if (length(keep) == 0L) {
        return(NULL)
    }
    # Radix ordering preserves original within-class order while grouping
    # specs by ordered_classes for a single expand_idf_dots_value() pass.
    ord <- keep[collapse::radixorder(cls_rank[keep])]
    do.call(conv__add, c(list(dest, ep), resolved[ord]))
}

# Return an empty typed EMS provenance table matching the canonical schema
# emitted by moisture, HVAC air-treatment, and target-state control modules.
ems__empty_provenance <- function() {
    data.table::data.table(
        program = character(),
        purpose = character(),
        requirement = character(),
        zone_name = character(),
        object_name = character()
    )
}

# Combine structured EMS provenance tables emitted by independent converter
# modules in deterministic order without scraping the assembled IDF.
ems__combine_provenance <- function(...) {
    inputs <- list(...)
    required <- c("program", "purpose", "requirement")
    parts <- vector("list", length(inputs))
    n_parts <- 0L
    for (item in inputs) {
        if (is.null(item) || !is.data.frame(item) || nrow(item) == 0L) {
            next
        }
        missing <- setdiff(required, names(item))
        if (length(missing) > 0L) {
            stop(
                sprintf(
                    "EMS provenance table is missing required column(s): %s.",
                    paste(missing, collapse = ", ")
                ),
                call. = FALSE
            )
        }
        n_rows <- nrow(item)
        n_parts <- n_parts + 1L
        parts[[n_parts]] <- data.table::data.table(
            program = as.character(item$program),
            purpose = as.character(item$purpose),
            requirement = as.character(item$requirement),
            zone_name = if ("zone_name" %in% names(item)) {
                as.character(item$zone_name)
            } else {
                rep(NA_character_, n_rows)
            },
            object_name = if ("object_name" %in% names(item)) {
                as.character(item$object_name)
            } else {
                rep(NA_character_, n_rows)
            }
        )
    }
    if (n_parts == 0L) {
        return(ems__empty_provenance())
    }
    data.table::rbindlist(parts[seq_len(n_parts)], use.names = TRUE)
}
