# Shared EnergyPlus EMS object compiler for pure object assembly across
# conv-moisture.R, conv-state-controls.R, and conv-hvac-direct.R.
# Compiles EMS and companion object specs directly into one flat long
# data.table(id, class, index, value) using EnergyPlus fixed field positions
# (verified invariant across IDD 9.0.1 through 26.2.0) and loads the entire
# batch in one conv__load() call, avoiding per-object dot-arg expansion and
# index -> field_name -> index IDD round-trips.

# Fixed 1-based IDD field positions for OtherEquipment (fields 3 and 7 changed
# display names in 23.1 and 26.2, while all 13 positions stayed invariant).
EMS__OTHER_EQUIPMENT_INDEX <- c(
    name = 1L,
    fuel_type = 2L,
    zone_name = 3L,
    zone_or_zonelist_name = 3L,
    zone_or_zonelist_or_space_or_spacelist_name = 3L,
    schedule_name = 4L,
    design_level_calculation_method = 5L,
    design_level = 6L,
    power_per_zone_floor_area = 7L,
    power_per_floor_area = 7L,
    power_per_person = 8L,
    fraction_latent = 9L,
    fraction_radiant = 10L,
    fraction_lost = 11L,
    carbon_dioxide_generation_rate = 12L,
    end_use_subcategory = 13L
)

# Replace the shared placeholder token in EMS identifiers and Erl lines with a
# concrete per-object prefix (e.g. "P_Flow" -> "DeST_Vent_Predict_1_Flow").
ems__substitute_prefix <- function(prefix, text, placeholder = "P_") {
    gsub(placeholder, paste0(prefix, "_"), text, fixed = TRUE)
}

# Return an empty typed long-table records frame matching conv__load() input.
ems__empty_records <- function() {
    data.table::data.table(
        id = integer(),
        class = character(),
        index = integer(),
        value = character()
    )
}

# Extract a scalar character representation from a spec field value, mapping
# NULL or zero-length values to NA_character_.
ems__scalar_chr <- function(x) {
    if (is.null(x) || length(x) == 0L) {
        return(NA_character_)
    }
    as.character(x[[1L]])
}

# Compile one OtherEquipment spec into positional (index, value) vectors using
# the version-invariant field index map, skipping NULL/NA optional fields.
ems__compile_other_equipment <- function(spec) {
    raw_names <- names(spec)
    if (is.null(raw_names) || any(!nzchar(raw_names))) {
        stop(
            "OtherEquipment spec must be a named list of fields.",
            call. = FALSE
        )
    }
    key_names <- names(EMS__OTHER_EQUIPMENT_INDEX)
    pos <- collapse::fmatch(raw_names, key_names)
    if (anyNA(pos)) {
        norm_names <- tolower(gsub("[^[:alnum:]]+", "_", raw_names))
        pos <- collapse::fmatch(norm_names, key_names)
    }
    if (anyNA(pos)) {
        stop(
            sprintf(
                "Unsupported OtherEquipment field(s): %s.",
                paste(raw_names[collapse::whichNA(pos)], collapse = ", ")
            ),
            call. = FALSE
        )
    }

    n_fields <- length(spec)
    idx <- integer(n_fields)
    val <- character(n_fields)
    n_keep <- 0L
    for (j in seq_len(n_fields)) {
        elem <- spec[[j]]
        if (is.null(elem) || length(elem) == 0L || is.na(elem[[1L]])) {
            next
        }
        n_keep <- n_keep + 1L
        idx[[n_keep]] <- EMS__OTHER_EQUIPMENT_INDEX[[pos[[j]]]]
        val[[n_keep]] <- as.character(elem[[1L]])
    }
    if (n_keep == 0L) {
        stop(
            "OtherEquipment spec must contain at least one field.",
            call. = FALSE
        )
    }
    idx <- idx[seq_len(n_keep)]
    val <- val[seq_len(n_keep)]
    if (collapse::any_duplicated(idx)) {
        stop(
            "OtherEquipment spec maps multiple fields to the same IDD index.",
            call. = FALSE
        )
    }
    ord <- collapse::radixorder(idx)
    list(index = idx[ord], value = val[ord])
}

# Compile a named list of EMS and companion object specifications directly into
# one flat long data.table(id, class, index, value) ordered deterministically
# by class_order (or first-appearance class order) and input position.
ems__compile_records <- function(specs, class_order = NULL) {
    if (length(specs) == 0L) {
        return(ems__empty_records())
    }
    non_null <- !vapply(specs, is.null, logical(1L))
    if (!any(non_null)) {
        return(ems__empty_records())
    }
    if (!all(non_null)) {
        specs <- specs[non_null]
    }

    classes <- names(specs)
    if (is.null(classes) || any(!nzchar(classes))) {
        stop(
            "'specs' must be a named list keyed by EnergyPlus class name.",
            call. = FALSE
        )
    }

    ordered_classes <- if (is.null(class_order)) {
        collapse::funique(classes)
    } else {
        class_order
    }
    cls_rank <- collapse::fmatch(classes, ordered_classes)
    keep <- collapse::whichNA(cls_rank, invert = TRUE)
    if (length(keep) == 0L) {
        return(ems__empty_records())
    }
    # Radix ordering preserves original within-class order while grouping
    # specs by ordered_classes for deterministic object emission.
    ord <- keep[collapse::radixorder(cls_rank[keep])]
    specs <- specs[ord]
    classes <- classes[ord]

    n_obj <- length(specs)
    idx_list <- vector("list", n_obj)
    val_list <- vector("list", n_obj)
    counts <- integer(n_obj)

    for (k in seq_len(n_obj)) {
        cls <- classes[[k]]
        s <- specs[[k]]
        if (cls == "EnergyManagementSystem:Sensor") {
            idx <- 1:3
            val <- c(
                # 1: Name
                ems__scalar_chr(s$name),
                # 2: Output:Variable or Output:Meter Index Key Name
                ems__scalar_chr(
                    s$output_variable_or_output_meter_index_key_name
                ),
                # 3: Output:Variable or Output:Meter Name
                ems__scalar_chr(s$output_variable_or_output_meter_name)
            )
        } else if (cls == "EnergyManagementSystem:InternalVariable") {
            idx <- 1:3
            val <- c(
                # 1: Name
                ems__scalar_chr(s$name),
                # 2: Internal Data Index Key Name
                ems__scalar_chr(s$internal_data_index_key_name),
                # 3: Internal Data Type
                ems__scalar_chr(s$internal_data_type)
            )
        } else if (cls == "EnergyManagementSystem:Actuator") {
            idx <- 1:4
            val <- c(
                # 1: Name
                ems__scalar_chr(s$name),
                # 2: Actuated Component Unique Name
                ems__scalar_chr(s$actuated_component_unique_name),
                # 3: Actuated Component Type
                ems__scalar_chr(s$actuated_component_type),
                # 4: Actuated Component Control Type
                ems__scalar_chr(s$actuated_component_control_type)
            )
        } else if (cls == "EnergyManagementSystem:GlobalVariable") {
            vars <- s$variables
            if (!is.character(vars) || length(vars) == 0L || anyNA(vars)) {
                stop(
                    "EnergyManagementSystem:GlobalVariable requires a non-empty character 'variables' vector without NA.",
                    call. = FALSE
                )
            }
            idx <- seq_along(vars)
            # 1+: Erl Variable 1..N Name
            val <- vars
        } else if (cls == "EnergyManagementSystem:Program") {
            nm <- s$name
            lines <- s$lines
            if (
                !is.character(nm) ||
                    length(nm) != 1L ||
                    is.na(nm) ||
                    !nzchar(nm)
            ) {
                stop(
                    "EnergyManagementSystem:Program requires a non-empty string 'name'.",
                    call. = FALSE
                )
            }
            if (is.null(lines)) {
                lines <- character()
            }
            if (!is.character(lines) || anyNA(lines)) {
                stop(
                    "EnergyManagementSystem:Program 'lines' must be a character vector without NA.",
                    call. = FALSE
                )
            }
            idx <- seq_len(length(lines) + 1L)
            val <- c(
                # 1: Name
                nm,
                # 2+: Program Line 1..N
                lines
            )
        } else if (cls == "EnergyManagementSystem:ProgramCallingManager") {
            nm <- s$name
            cp <- s$energyplus_model_calling_point
            progs <- s$programs
            if (
                !is.character(nm) ||
                    length(nm) != 1L ||
                    is.na(nm) ||
                    !nzchar(nm)
            ) {
                stop(
                    "EnergyManagementSystem:ProgramCallingManager requires a non-empty string 'name'.",
                    call. = FALSE
                )
            }
            if (
                !is.character(cp) ||
                    length(cp) != 1L ||
                    is.na(cp) ||
                    !nzchar(cp)
            ) {
                stop(
                    "EnergyManagementSystem:ProgramCallingManager requires a non-empty 'energyplus_model_calling_point'.",
                    call. = FALSE
                )
            }
            if (!is.character(progs) || length(progs) == 0L || anyNA(progs)) {
                stop(
                    "EnergyManagementSystem:ProgramCallingManager requires a non-empty character 'programs' vector without NA.",
                    call. = FALSE
                )
            }
            idx <- seq_len(length(progs) + 2L)
            val <- c(
                # 1: Name
                nm,
                # 2: EnergyPlus Model Calling Point
                cp,
                # 3+: Program Name 1..N
                progs
            )
        } else if (cls == "EnergyManagementSystem:OutputVariable") {
            idx <- integer(6L)
            val <- character(6L)
            idx[1:4] <- 1:4
            val[1:4] <- c(
                # 1: Name
                ems__scalar_chr(s$name),
                # 2: EMS Variable Name
                ems__scalar_chr(s$ems_variable_name),
                # 3: Type of Data in Variable
                ems__scalar_chr(s$type_of_data_in_variable),
                # 4: Update Frequency
                ems__scalar_chr(s$update_frequency)
            )
            n_keep <- 4L
            prog_sub <- s$ems_program_or_subroutine_name
            if (
                !is.null(prog_sub) &&
                    length(prog_sub) > 0L &&
                    !is.na(prog_sub[[1L]])
            ) {
                n_keep <- n_keep + 1L
                # 5: EMS Program or Subroutine Name
                idx[[n_keep]] <- 5L
                val[[n_keep]] <- as.character(prog_sub[[1L]])
            }
            units <- s$units
            if (!is.null(units) && length(units) > 0L && !is.na(units[[1L]])) {
                n_keep <- n_keep + 1L
                # 6: Units
                idx[[n_keep]] <- 6L
                val[[n_keep]] <- as.character(units[[1L]])
            }
            idx <- idx[seq_len(n_keep)]
            val <- val[seq_len(n_keep)]
        } else if (cls == "Schedule:Constant") {
            idx <- integer(3L)
            val <- character(3L)
            # 1: Name
            idx[[1L]] <- 1L
            val[[1L]] <- ems__scalar_chr(s$name)
            n_keep <- 1L
            limits <- s$schedule_type_limits_name
            if (
                !is.null(limits) &&
                    length(limits) > 0L &&
                    !is.na(limits[[1L]])
            ) {
                n_keep <- n_keep + 1L
                # 2: Schedule Type Limits Name
                idx[[n_keep]] <- 2L
                val[[n_keep]] <- as.character(limits[[1L]])
            }
            hv <- s$hourly_value
            if (!is.null(hv) && length(hv) > 0L && !is.na(hv[[1L]])) {
                n_keep <- n_keep + 1L
                # 3: Hourly Value
                idx[[n_keep]] <- 3L
                val[[n_keep]] <- as.character(hv[[1L]])
            }
            idx <- idx[seq_len(n_keep)]
            val <- val[seq_len(n_keep)]
        } else if (cls == "OtherEquipment") {
            oe <- ems__compile_other_equipment(s)
            idx <- oe$index
            val <- oe$value
        } else {
            stop(
                sprintf(
                    "Unsupported EMS object class '%s' in ems__compile_records().",
                    cls
                ),
                call. = FALSE
            )
        }
        idx_list[[k]] <- idx
        val_list[[k]] <- val
        counts[[k]] <- length(idx)
    }

    data.table::data.table(
        id = rep.int(seq_len(n_obj), counts),
        class = rep.int(classes, counts),
        index = unlist(idx_list, recursive = FALSE, use.names = FALSE),
        value = unlist(val_list, recursive = FALSE, use.names = FALSE)
    )
}

# Compile a batch of EMS (and companion) object specifications directly into
# one long field table and expand through a single conv__load() call,
# preserving deterministic class and input order with one IDD lookup.
ems__build_objects <- function(ep, specs, class_order = NULL) {
    records <- ems__compile_records(specs, class_order = class_order)
    if (nrow(records) == 0L) {
        return(NULL)
    }
    conv__load(ep, records)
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
