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
    # instead of calling eplusr:::get_idd_field() per object.
    max_lines <- 0L
    max_vars <- 0L
    max_progs <- 0L
    for (i in seq_along(specs)) {
        cls <- classes[[i]]
        spec <- specs[[i]]
        if (
            cls == "EnergyManagementSystem:Program" && "lines" %in% names(spec)
        ) {
            max_lines <- max(max_lines, length(spec$lines))
        } else if (
            cls == "EnergyManagementSystem:GlobalVariable" &&
                "variables" %in% names(spec)
        ) {
            max_vars <- max(max_vars, length(spec$variables))
        } else if (
            cls == "EnergyManagementSystem:ProgramCallingManager" &&
                "programs" %in% names(spec)
        ) {
            max_progs <- max(max_progs, length(spec$programs))
        }
    }

    line_fields <- if (max_lines > 0L) {
        conv__idd_field_names(
            ep,
            "EnergyManagementSystem:Program",
            seq_len(max_lines) + 1L
        )
    }
    var_fields <- if (max_vars > 0L) {
        conv__idd_field_names(
            ep,
            "EnergyManagementSystem:GlobalVariable",
            seq_len(max_vars)
        )
    }
    prog_fields <- if (max_progs > 0L) {
        conv__idd_field_names(
            ep,
            "EnergyManagementSystem:ProgramCallingManager",
            seq_len(max_progs) + 2L
        )
    }

    resolved <- vector("list", length(specs))
    for (i in seq_along(specs)) {
        cls <- classes[[i]]
        spec <- specs[[i]]
        resolved[[i]] <- if (
            cls == "EnergyManagementSystem:Program" && "lines" %in% names(spec)
        ) {
            ems__program_fields(ep, spec$name, spec$lines, line_fields)
        } else if (
            cls == "EnergyManagementSystem:GlobalVariable" &&
                "variables" %in% names(spec)
        ) {
            ems__global_variable_fields(ep, spec$variables, var_fields)
        } else if (
            cls == "EnergyManagementSystem:ProgramCallingManager" &&
                "programs" %in% names(spec)
        ) {
            ems__calling_manager_fields(
                ep,
                spec$name,
                spec$energyplus_model_calling_point,
                spec$programs,
                prog_fields
            )
        } else {
            spec
        }
    }
    names(resolved) <- classes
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
# pre-load conv__add_objects() pipeline, grouping objects by class order.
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
    parts <- lapply(ordered_classes, function(cls) {
        idx <- collapse::whichv(classes, cls)
        if (length(idx) == 0L) {
            return(NULL)
        }
        conv__add_objects(dest, ep, cls, unname(resolved[idx]))
    })
    conv__combine_outputs(parts)
}
