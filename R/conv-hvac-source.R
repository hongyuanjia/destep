# Convert a DeST volumetric flow from m3/h to the EnergyPlus SI unit m3/s.
hvac__flow_m3_h_to_m3_s <- function(value) {
    checkmate::assert_numeric(value, any.missing = FALSE, finite = TRUE)
    as.numeric(value) / 3600
}

# Convert a DeST equipment capacity from kW to the EnergyPlus SI unit W.
hvac__capacity_kw_to_w <- function(value) {
    checkmate::assert_numeric(value, any.missing = FALSE, finite = TRUE)
    as.numeric(value) * 1000
}

# Read one DeST HVAC source table once per active conversion, returning a
# read-only cached data.table snapshot. Callers that mutate must copy first.
hvac__read_table <- function(dest, table) {
    checkmate::assert_string(table, min.chars = 1L)
    conv__cache_get(dest, paste0("hvac_table:", table), function() {
        data.table::setDT(DBI::dbReadTable(dest, table, check.names = FALSE))
    })
}

# Identify non-zero source duct-network references in AHU.AHURES.
hvac__has_duct_network <- function(ahures) {
    !is.na(ahures) & ahures > 0L
}

# Reject central AHU reheat across both water-boundary and multizone paths;
# central reheat is independent of room terminals and is not yet mapped.
hvac__assert_no_central_reheat <- function(reheat_type, system_id = NULL) {
    if (!is.na(reheat_type) && reheat_type == 0L) {
        return(invisible(TRUE))
    }
    message <- if (is.null(system_id)) {
        "Central AHU reheat is not yet mapped separately from the main water coil."
    } else {
        sprintf(
            "AC_SYS %s has AHU.REHEAT_TYPE=%s; central AHU reheat is not yet mapped and cannot be substituted with room terminals.",
            system_id,
            reheat_type
        )
    }
    abort(message, class = "destep_unsupported_hvac_reheat_type")
}

# The independent heater field must not decide main water-coil technology.
# Zero and an unselected product (-1) add no independent heater; selected
# products need a separate mapping and cannot be silently replaced.
hvac__assert_heater_source <- function(heater_id, system_id) {
    checkmate::assert_number(system_id, finite = TRUE)
    if (!is.na(heater_id) && heater_id <= 0L) {
        return(invisible(TRUE))
    }
    abort(
        sprintf(
            "AC_SYS %s has an unresolved independent AHU.HEATER=%s product.",
            system_id,
            heater_id
        ),
        class = "destep_unsupported_hvac_heater_state"
    )
}

# Validate that a DeST AC_SYS.AC_SYS_TYPE code belongs to the allowed subset.
hvac__assert_ac_sys_type <- function(
    system_type,
    allowed = DEST_AC_SYS_TYPE$supported,
    system_id = NULL,
    context = "Physical HVAC conversion"
) {
    if (!is.na(system_type) && system_type %in% allowed) {
        return(invisible(TRUE))
    }
    suffix <- if (is.null(system_id)) "" else paste0(" for AC_SYS ", system_id)
    stop(
        paste0(
            context,
            " supports DeST AC_SYS_TYPE value(s) ",
            paste(allowed, collapse = ", "),
            "; found ",
            system_type,
            suffix,
            "."
        ),
        call. = FALSE
    )
}

# Validate that a DeST AC_SYS.FRESH_AIR_TYPE code is in the verified subset.
hvac__assert_fresh_air_type <- function(fresh_air_type, system_id = NULL) {
    if (
        !is.na(fresh_air_type) &&
            fresh_air_type %in% DEST_FRESH_AIR_TYPE$supported
    ) {
        return(invisible(TRUE))
    }
    suffix <- if (is.null(system_id)) "" else paste0(" for AC_SYS ", system_id)
    stop(
        paste0(
            "Physical HVAC conversion supports the verified DeST FRESH_AIR_TYPE values ",
            paste(DEST_FRESH_AIR_TYPE$supported, collapse = ", "),
            "; found ",
            fresh_air_type,
            suffix,
            "."
        ),
        call. = FALSE
    )
}

# Map verified DeST outdoor-air control codes to EnergyPlus economizers.
hvac__economizer_type <- function(outdoor_air_control_type) {
    control_types <- stats::setNames(
        c("NoEconomizer", "DifferentialDryBulb", "DifferentialEnthalpy"),
        as.character(c(
            DEST_FRESH_AIR_TYPE$fixed,
            DEST_FRESH_AIR_TYPE$econ_temp,
            DEST_FRESH_AIR_TYPE$econ_enthalpy
        ))
    )
    source_code <- as.character(outdoor_air_control_type)
    checkmate::assert_choice(
        source_code,
        names(control_types),
        .var.name = "DeST FRESH_AIR_TYPE"
    )
    unname(control_types[[source_code]])
}

# Read and validate the conditioned-room ownership records used by physical HVAC.
hvac__conditioned_controls <- function(dest) {
    controls <- control__room_table(dest)
    controls <- controls[
        !is.na(controls$IS_AC_ROOM) &
            controls$IS_AC_ROOM != 0L &
            !is.na(controls$OF_AC_SYS) &
            controls$OF_AC_SYS != 0L
    ]
    checkmate::assert_data_table(
        controls,
        min.rows = 1L,
        .var.name = "conditioned DeST room controls"
    )
    control__assert_schedules(controls)
    data.table::setorderv(controls, c("OF_AC_SYS", "ROOM_ID"))
    control__apply_heating_repair(
        controls,
        control__thermostat_repair_plan(dest)
    )
}

# Check only AHUs owned by the systems being converted. Library or unused
# system records must not block another system; selected networks still cannot
# be replaced by target fan defaults while their topology is unsupported.
hvac__assert_supported_fan_networks <- function(dest, system_ids) {
    if (!length(system_ids) || !db_has_fields(dest, "AHU", "AHURES")) {
        return(invisible(NULL))
    }
    handlers <- hvac__read_table(dest, "AHU")
    selected <- handlers[
        handlers$OF_AC_SYS %in%
            system_ids &
            hvac__has_duct_network(handlers$AHURES)
    ]
    if (!nrow(selected)) {
        return(invisible(NULL))
    }
    detail <- sprintf(
        "AC_SYS=%s, AHU=%s, DUCTNET=%s",
        selected$OF_AC_SYS,
        selected$AHU_ID,
        selected$AHURES
    )
    abort(
        paste0(
            "Selected source duct-network/fan inputs are not yet mapped: ",
            paste(detail, collapse = "; "),
            ". Target fan defaults cannot replace these source inputs."
        ),
        class = "destep_unsupported_hvac_fan_mapping"
    )
}

# Require source table schemas while permitting optional component tables to be
# empty; the relation checks below determine whether selected records exist.
hvac__assert_source_table <- function(
    dest,
    table,
    fields,
    source,
    allow_empty = FALSE
) {
    present <- table %in% db_list_tables(dest)
    if (
        !present ||
            !db_has_fields(dest, table, fields) ||
            (!allow_empty && !db_has_rows(dest, table))
    ) {
        abort(
            paste0(
                source,
                " must contain a ",
                if (allow_empty) "" else "non-empty ",
                table,
                " table with fields: ",
                paste(fields, collapse = ", "),
                "."
            ),
            class = "destep_invalid_hvac_source_schema"
        )
    }
    invisible(TRUE)
}

# Reject missing or duplicate source keys before they can create ambiguous joins.
hvac__assert_unique_key <- function(value, name) {
    if (anyNA(value) || collapse::any_duplicated(value)) {
        abort(
            paste0(name, " must contain unique non-missing values."),
            class = "destep_invalid_hvac_source_key"
        )
    }
    invisible(TRUE)
}

# Load and index EXT_PROPERTY once per conversion so every reachable linked-list
# walk runs in O(chain length) while verifying duplicate/missing keys.
hvac__ext_property_index <- function(dest, extra_fields = character()) {
    base_fields <- c("PROPERTY_ID", "NEXT_PROPERTY", "NAME", "DATA_LONG")
    required <- unique(c(base_fields, extra_fields))
    hvac__assert_source_table(dest, "EXT_PROPERTY", required, "The DeST model")
    ext_index <- conv__cache_get(dest, "hvac_ext_property_index", function() {
        # Include optional AHU fields when present so one cached index serves
        # both full AHU chains and minimal 4-column integer-property callers.
        optional <- intersect(
            c("TYPE", "DATA_DOUBLE"),
            db_list_fields(dest, "EXT_PROPERTY")
        )
        select_fields <- unique(c(base_fields, extra_fields, optional))
        properties <- DBI::dbGetQuery(
            dest,
            paste0(
                "SELECT ",
                paste(select_fields, collapse = ", "),
                " FROM EXT_PROPERTY"
            )
        )
        ids <- properties$PROPERTY_ID
        duplicates <- unique(ids[collapse::fduplicated(ids)])
        is_dup <- if (length(duplicates)) {
            !is.na(collapse::fmatch(ids, duplicates))
        } else {
            rep(FALSE, length(ids))
        }
        next_row <- collapse::fmatch(properties$NEXT_PROPERTY, ids)
        list(
            properties = properties,
            ids = ids,
            is_dup = is_dup,
            next_row = next_row
        )
    })
    if (!all(required %in% names(ext_index$properties))) {
        abort(
            paste0(
                "The DeST model must contain a non-empty EXT_PROPERTY table with fields: ",
                paste(required, collapse = ", "),
                "."
            ),
            class = "destep_invalid_hvac_source_schema"
        )
    }
    ext_index
}

# Walk one EXT_PROPERTY linked-list chain from root until terminator 0L,
# rejecting missing, duplicate, cyclic, or NA-terminated pointers.
hvac__traverse_ext_property_chain <- function(
    dest,
    root,
    extra_fields = character(),
    context = NULL,
    ext_index = NULL
) {
    if (is.null(ext_index)) {
        ext_index <- hvac__ext_property_index(dest, extra_fields = extra_fields)
    }
    properties <- ext_index$properties
    if (is.na(root) || root == 0L) {
        return(properties[0L, , drop = FALSE])
    }
    ids <- ext_index$ids
    is_dup <- ext_index$is_dup
    next_row <- ext_index$next_row
    pointer <- root
    index <- collapse::fmatch(pointer, ids)
    # Most DeST EXT_PROPERTY chains have fewer than 16 nodes while the table
    # can contain thousands of rows; grow compactly and upgrade to a hashed
    # visited set only for unusually long chains to avoid O(nrow) allocations.
    cap <- 16L
    indices <- integer(cap)
    visited_set <- NULL
    count <- 0L
    while (pointer != 0L) {
        invalid_node <- is.na(index) || is_dup[[index]]
        if (!invalid_node && count > 0L) {
            invalid_node <- if (is.null(visited_set)) {
                collapse::anyv(indices[seq_len(count)], index)
            } else {
                exists(
                    as.character(index),
                    envir = visited_set,
                    inherits = FALSE
                )
            }
        }
        if (invalid_node) {
            message <- if (is.null(context)) {
                sprintf("Invalid EXT_PROPERTY chain at property %s.", pointer)
            } else {
                paste0(
                    context,
                    " has a missing, duplicate or cyclic EXT_PROPERTY reference: ",
                    pointer,
                    "."
                )
            }
            abort(message, class = "destep_unresolved_hvac_property")
        }
        count <- count + 1L
        if (count > cap) {
            cap <- cap * 2L
            length(indices) <- cap
            if (is.null(visited_set) && count > 32L) {
                visited_set <- new.env(hash = TRUE, parent = emptyenv())
                for (k in seq_len(count - 1L)) {
                    assign(
                        as.character(indices[[k]]),
                        TRUE,
                        envir = visited_set
                    )
                }
            }
        }
        indices[[count]] <- index
        if (!is.null(visited_set)) {
            assign(as.character(index), TRUE, envir = visited_set)
        }
        pointer <- properties$NEXT_PROPERTY[[index]]
        if (is.na(pointer)) {
            abort(
                "EXT_PROPERTY.NEXT_PROPERTY must end with zero, not NA.",
                class = "destep_unresolved_hvac_property"
            )
        }
        if (pointer != 0L) {
            index <- next_row[[index]]
        }
    }
    collapse::ss(properties, indices[seq_len(count)], check = FALSE)
}

# Decode AC_SYS.SUPPLY_T_MIN and SUPPLY_T_MAX annual schedules once with shared
# foreign-key, uniqueness, and 8760-hour payload validation. Accepts either a
# 1-row AC_SYS data frame or a scalar AC_SYS_ID.
hvac__read_supply_temp_schedules <- function(dest, system) {
    checkmate::assert_class(dest, "DBIConnection")
    if (is.data.frame(system)) {
        checkmate::assert_data_frame(system, nrows = 1L)
        checkmate::assert_names(
            names(system),
            must.include = c("SUPPLY_T_MIN", "SUPPLY_T_MAX")
        )
    } else {
        checkmate::assert_number(system, finite = TRUE)
        ac_sys <- hvac__read_table(dest, "AC_SYS")
        checkmate::assert_names(
            names(ac_sys),
            must.include = c("AC_SYS_ID", "SUPPLY_T_MIN", "SUPPLY_T_MAX")
        )
        system <- ac_sys[ac_sys$AC_SYS_ID == system]
        checkmate::assert_data_frame(system, nrows = 1L)
    }
    if (
        !db_has_rows(dest, "SCHEDULE_YEAR") ||
            !db_has_fields(
                dest,
                "SCHEDULE_YEAR",
                c("SCHEDULE_ID", "NAME", "DATA")
            )
    ) {
        abort(
            paste0(
                "Physical HVAC conversion requires SCHEDULE_YEAR fields ",
                "SCHEDULE_ID, NAME, and DATA for AC_SYS supply temperature."
            ),
            class = "destep_missing_hvac_supply_temperature_schedule"
        )
    }
    # Validate raw foreign keys before integer coercion can truncate fractions.
    schedule_ids <- c(
        system$SUPPLY_T_MIN[[1L]],
        system$SUPPLY_T_MAX[[1L]]
    )
    checkmate::assert_integerish(
        schedule_ids,
        tol = 0,
        len = 2L,
        lower = 1L,
        upper = .Machine$integer.max,
        any.missing = FALSE,
        .var.name = "AC_SYS SUPPLY_T_MIN/MAX references"
    )
    schedule_ids <- as.integer(schedule_ids)
    unique_ids <- unique(schedule_ids)
    schedule_index <- schedule_store__index(dest)
    schedules <- schedule_index[schedule_index$SCHEDULE_ID %in% unique_ids]
    hvac__assert_unique_key(schedules$SCHEDULE_ID, "SCHEDULE_YEAR.SCHEDULE_ID")
    unresolved <- setdiff(unique_ids, schedules$SCHEDULE_ID)
    if (length(unresolved) > 0L) {
        abort(
            sprintf(
                "Cannot resolve AC_SYS supply-temperature schedule ID(s): [%s].",
                paste(unresolved, collapse = ", ")
            ),
            class = "destep_missing_hvac_supply_temperature_schedule"
        )
    }
    decoded <- schedule_store__read_values(
        dest,
        unique_ids,
        context = "AC_SYS supply-temperature"
    )
    schedule_rows <- collapse::fmatch(schedule_ids, schedules$SCHEDULE_ID)
    list(
        min_id = schedule_ids[[1L]],
        max_id = schedule_ids[[2L]],
        min_name = schedules$NAME[[schedule_rows[[1L]]]],
        max_name = schedules$NAME[[schedule_rows[[2L]]]],
        min_values = decoded[[as.character(schedule_ids[[1L]])]],
        max_values = decoded[[as.character(schedule_ids[[2L]])]]
    )
}

# Constant source supply-air bounds constrain native zone-feedback managers.
# Varying bounds need a separate verified control representation; replacing
# them with annual extrema would lose operational input semantics.
hvac__single_supply_bounds <- function(dest, system_id) {
    schedules <- hvac__read_supply_temp_schedules(dest, system_id)
    values <- vapply(
        list(schedules$min_values, schedules$max_values),
        function(hours) {
            if (!collapse::allv(hours, hours[[1L]])) {
                abort(
                    "Varying single-zone supply-air bounds are not yet mapped.",
                    class = "destep_unsupported_hvac_supply_temperature_schedule"
                )
            }
            hours[[1L]]
        },
        numeric(1L)
    )
    if (values[[1L]] > values[[2L]]) {
        abort(
            "Source minimum supply-air temperature exceeds its maximum.",
            class = "destep_invalid_hvac_supply_temperature_schedule"
        )
    }
    values
}

# Resolve the DeST minimum and maximum supply-temperature schedules used by a
# physical air system and reduce their common cooling trajectory to one sizing
# temperature. Distinct trajectories require a control model that is not yet
# represented by the current EnergyPlus HVAC path.
hvac__supply_temperature_source <- function(dest, system) {
    checkmate::assert_data_table(system, nrows = 1L)
    schedules <- hvac__read_supply_temp_schedules(dest, system)
    if (
        !isTRUE(all.equal(
            schedules$min_values,
            schedules$max_values,
            tolerance = 1e-8
        ))
    ) {
        abort(
            paste0(
                "The current multizone physical HVAC path requires AC_SYS ",
                "SUPPLY_T_MIN and SUPPLY_T_MAX to define the same hourly ",
                "temperature trajectory."
            ),
            class = "destep_unsupported_hvac_supply_temperature_range"
        )
    }

    data.table::data.table(
        supply_temperature_schedule_id = schedules$min_id,
        supply_temperature_schedule = schedules$min_name,
        cooling_design_supply_temperature_c = collapse::fmin(
            schedules$min_values,
            na.rm = FALSE
        )
    )
}

# Follow each selected AHU's linked extended properties without interpreting
# legacy TYPE codes or inferring equipment topology. In current source models,
# fan powers occupy DATA_DOUBLE even when TYPE is zero; retain both raw values.
hvac__read_ahu_properties <- function(dest, ahu_ids = NULL) {
    hvac__assert_source_table(dest, "AHU", "AHU_ID", "The DeST model", TRUE)
    empty <- data.table::data.table(
        ahu_id = integer(),
        property_id = integer(),
        property_order = integer(),
        name = character(),
        declared_type = integer(),
        data_long = numeric(),
        data_double = numeric(),
        fan_power_w = numeric(),
        schedule_id = integer()
    )
    if (!db_has_fields(dest, "AHU", "EXT_PROPERTY")) {
        return(empty)
    }
    handlers <- hvac__read_table(dest, "AHU")
    if (!is.null(ahu_ids)) {
        checkmate::assert_integerish(
            ahu_ids,
            any.missing = FALSE,
            unique = TRUE
        )
        missing <- setdiff(ahu_ids, handlers$AHU_ID)
        if (length(missing)) {
            abort(
                paste0("Missing AHU IDs: ", fmt_integer_sample(missing), "."),
                class = "destep_unresolved_hvac_property"
            )
        }
        handlers <- handlers[handlers$AHU_ID %in% ahu_ids]
    }
    hvac__assert_unique_key(handlers$AHU_ID, "AHU.AHU_ID")
    roots <- handlers$EXT_PROPERTY
    active <- !is.na(roots) & roots != 0L
    if (!any(active)) {
        return(empty)
    }
    ext_index <- hvac__ext_property_index(
        dest,
        extra_fields = c("TYPE", "DATA_DOUBLE")
    )
    active_rows <- which(active)
    pieces <- vector("list", length(active_rows))
    # Cache each validated AHU property chain individually so multi-AHU and
    # per-AHU callers reuse work without ever touching unreferenced AHUs.
    for (i in seq_along(pieces)) {
        row <- active_rows[[i]]
        ahu_id <- as.integer(handlers$AHU_ID[[row]])
        pieces[[i]] <- conv__cache_get(
            dest,
            paste0("hvac_ahu_property:", ahu_id),
            function() {
                selected <- hvac__traverse_ext_property_chain(
                    dest,
                    roots[[row]],
                    context = paste("AHU", handlers$AHU_ID[[row]]),
                    ext_index = ext_index
                )
                count <- nrow(selected)
                if (
                    anyNA(selected$NAME) ||
                        collapse::any_duplicated(selected$NAME)
                ) {
                    abort(
                        "An AHU property chain must contain unique non-missing names.",
                        class = "destep_unresolved_hvac_property"
                    )
                }
                piece <- data.table::data.table(
                    ahu_id = ahu_id,
                    property_id = as.integer(selected$PROPERTY_ID),
                    property_order = seq_len(count),
                    name = as.character(selected$NAME),
                    declared_type = as.integer(selected$TYPE),
                    data_long = as.numeric(selected$DATA_LONG),
                    data_double = as.numeric(selected$DATA_DOUBLE),
                    fan_power_w = rep(NA_real_, count),
                    schedule_id = rep(NA_integer_, count)
                )
                power <- which(
                    piece$name %in%
                        c(
                            "AHU_POWER_OF_SUPPLY_FAN",
                            "AHU_POWER_OF_RETURN_FAN"
                        )
                )
                checkmate::assert_numeric(
                    piece$data_double[power],
                    any.missing = FALSE,
                    finite = TRUE,
                    lower = 0
                )
                # GUI fan inputs use kW. Normalize the raw power only; its
                # electrical, shaft-work and airstream-heat roles are not
                # universally established.
                if (length(power)) {
                    data.table::set(
                        piece,
                        power,
                        "fan_power_w",
                        hvac__capacity_kw_to_w(piece$data_double[power])
                    )
                }
                schedule <- which(
                    piece$name %in%
                        c(
                            "AHU_TWO_PIPE_WATER_SCH",
                            "AHU_FOUR_PIPE_COLD_WATER_SCH",
                            "AHU_FOUR_PIPE_HOT_WATER_SCH"
                        )
                )
                checkmate::assert_integerish(
                    piece$data_long[schedule],
                    tol = 0,
                    any.missing = FALSE,
                    lower = 0,
                    upper = .Machine$integer.max,
                    .var.name = "AHU water schedule references"
                )
                if (length(schedule)) {
                    data.table::set(
                        piece,
                        schedule,
                        "schedule_id",
                        as.integer(piece$data_long[schedule])
                    )
                }
                piece
            }
        )
    }
    data.table::rbindlist(pieces)
}

# Count model-local component records separately from embedded catalogue rows.
# Neither a non-empty LIB_* table nor a component row alone establishes plant
# ownership by the converted air system; later stages must resolve references.
# Batches all present tables into one UNION ALL query (cached per active
# conversion) instead of issuing up to ten separate SELECT COUNT(*) roundtrips.
hvac__source_component_counts <- function(
    dest,
    tables = db_list_tables(dest)
) {
    names <- c(
        "CHILLER",
        "BOILER",
        "COOLINGTOWER",
        "CPS",
        "WATER_SYSTEM",
        "FAN",
        "DUCTNET",
        "LIB_CHILLER",
        "LIB_BOILER",
        "LIB_COOLINGTOWER"
    )
    present <- names %in% tables
    idx <- which(present)
    cache_key <- paste0(
        "hvac_source_component_counts:",
        paste(idx, collapse = ",")
    )
    data.table::copy(conv__cache_get(dest, cache_key, function() {
        counts <- rep(NA_integer_, length(names))
        if (length(idx) > 0L) {
            sql <- paste(
                sprintf(
                    'SELECT %i AS IDX, COUNT(*) AS N FROM "%s"',
                    idx,
                    names[idx]
                ),
                collapse = " UNION ALL "
            )
            res <- DBI::dbGetQuery(dest, sql)
            counts[res$IDX] <- as.integer(res$N)
        }
        data.table::data.table(
            TABLE = names,
            SOURCE_ROLE = c(
                rep("model_component", 7L),
                rep("catalogue", 3L)
            ),
            PRESENT = present,
            ROW_COUNT = counts
        )
    }))
}

# Summarize plant records without treating catalogue rows as selected equipment.
# The result is used in early diagnostics and saved IDF provenance comments.
hvac__plant_record_summary <- function(inventory) {
    components <- inventory$components
    plant <- components[
        components$TABLE %in% c("CHILLER", "BOILER", "COOLINGTOWER", "CPS")
    ]
    paste(
        plant$TABLE,
        data.table::fifelse(
            plant$PRESENT,
            as.character(plant$ROW_COUNT),
            "table missing"
        ),
        sep = "=",
        collapse = "; "
    )
}

# Resolve one model-local plant component to its embedded library row without
# assigning the component to an air system or projecting its performance to
# EnergyPlus. Nonpositive library IDs are retained as unselected source records.
hvac__plant_product_table <- function(
    dest,
    model_table,
    model_id,
    library_ref,
    library_table,
    library_id,
    fields
) {
    tables <- db_list_tables(dest)
    if (!model_table %in% tables) {
        return(data.table::data.table())
    }
    model_fields <- c(model_id, library_ref)
    if (!db_has_fields(dest, model_table, model_fields)) {
        abort(
            paste0(
                model_table,
                " requires fields: ",
                paste(model_fields, collapse = ", ")
            ),
            class = "destep_invalid_hvac_source_schema"
        )
    }
    records <- data.table::setDT(DBI::dbGetQuery(
        dest,
        paste0(
            'SELECT "',
            model_id,
            '", "',
            library_ref,
            '" FROM "',
            model_table,
            '"'
        )
    ))
    if (!nrow(records)) {
        return(records)
    }
    hvac__assert_unique_key(
        records[[model_id]],
        paste0(model_table, ".", model_id)
    )
    selected <- !is.na(records[[library_ref]]) & records[[library_ref]] > 0L
    data.table::set(
        records,
        NULL,
        "SELECTION_STATE",
        data.table::fifelse(selected, "selected", "unselected")
    )
    if (!any(selected)) {
        for (field in names(fields)) {
            data.table::set(records, NULL, field, rep(NA_real_, nrow(records)))
        }
        return(records)
    }
    required <- c(library_id, unname(fields))
    if (
        !library_table %in% tables ||
            !db_has_fields(dest, library_table, required)
    ) {
        abort(
            paste0(
                model_table,
                " references ",
                library_table,
                " but its product fields are unavailable: ",
                paste(required, collapse = ", ")
            ),
            class = "destep_invalid_hvac_source_schema"
        )
    }
    products <- data.table::setDT(DBI::dbGetQuery(
        dest,
        paste0(
            "SELECT ",
            paste0('"', unique(required), '"', collapse = ", "),
            ' FROM "',
            library_table,
            '"'
        )
    ))
    products <- products[
        products[[library_id]] %in% records[[library_ref]][selected]
    ]
    hvac__assert_unique_key(
        products[[library_id]],
        paste0(library_table, ".", library_id)
    )
    product_rows <- collapse::fmatch(
        records[[library_ref]],
        products[[library_id]]
    )
    unresolved <- selected & is.na(product_rows)
    if (any(unresolved)) {
        abort(
            paste0(
                model_table,
                ".",
                library_ref,
                " references missing ",
                library_table,
                " IDs: ",
                fmt_integer_sample(unique(records[[library_ref]][unresolved])),
                "."
            ),
            class = "destep_unresolved_hvac_plant_product"
        )
    }
    for (field in names(fields)) {
        data.table::set(
            records,
            NULL,
            field,
            products[[fields[[field]]]][product_rows]
        )
    }
    records
}

# Inventory chiller, boiler, and cooling-tower product selections using the
# model's own LIB_* tables. This records available source parameters only; the
# plant's ownership and EnergyPlus component mapping remain separate work.
hvac__read_model_plant <- function(dest) {
    list(
        chillers = hvac__plant_product_table(
            dest,
            "CHILLER",
            "CHILLER_ID",
            "LIB_CHILLER_ID",
            "LIB_CHILLER",
            "LIB_CHILLER_ID",
            c(
                TYPE_CODE = "TYPE",
                CAPACITY_KW = "CAPACITY",
                RATED_COP = "COP",
                COP_CURVE_ID = "COP_CURVE",
                COLD_WATER_FLOW_M3_H = "FLOWRATE_COLD",
                COOLING_WATER_FLOW_M3_H = "FLOWRATE_COOL"
            )
        ),
        boilers = hvac__plant_product_table(
            dest,
            "BOILER",
            "BOILER_ID",
            "LIB_BOILER_ID",
            "LIB_BOILER",
            "LIB_BOILER_ID",
            c(
                TYPE_CODE = "TYPE",
                CAPACITY_KW = "CAPACITY",
                RATED_EFFICIENCY = "EFFICIENCY",
                FUEL_TYPE_CODE = "FUEL_TYPE",
                SUPPLY_TEMPERATURE_C = "SUPPLY_TEMPERATURE",
                RETURN_TEMPERATURE_C = "RETURN_TEMPERATURE"
            )
        ),
        cooling_towers = hvac__plant_product_table(
            dest,
            "COOLINGTOWER",
            "COOLINGTOWER_ID",
            "LIB_COOLINGTOWER_ID",
            "LIB_COOLINGTOWER",
            "LIB_COOLINGTOWER_ID",
            c(
                TYPE_CODE = "TYPE",
                CAPACITY_KW = "CAPACITY",
                WATER_FLOW_M3_H = "FLOWRATE",
                FAN_POWER_KW = "FAN_POWER",
                SUPPLY_TEMPERATURE_C = "SUPPLY_TEMPERATURE",
                RETURN_TEMPERATURE_C = "RETURN_TEMPERATURE"
            )
        )
    )
}

# Classify effective room controls and referenced air systems before choosing
# an EnergyPlus HVAC representation. Unreferenced AC_SYS records are retained in
# the source database but do not define equipment for a converted room.
hvac__source_inventory <- function(dest) {
    required <- list(
        ROOM = c("ID", "NAME", "TYPE", "OF_ROOM_GROUP"),
        ROOM_GROUP = c("ROOM_GROUP_ID", "IS_AC_ROOM", "OF_AC_SYS"),
        ROOM_TYPE_DATA = c("ID", "AC_SCHEDULE_ID")
    )
    tables <- db_list_tables(dest)
    for (table in names(required)) {
        if (
            !table %in% tables || !db_has_fields(dest, table, required[[table]])
        ) {
            abort(
                paste0(
                    "HVAC inventory requires DeST table ",
                    table,
                    " with fields: ",
                    paste(required[[table]], collapse = ", "),
                    "."
                ),
                class = "destep_invalid_hvac_source_schema"
            )
        }
    }

    # Reuse the shared cached ROOM + ROOM_GROUP + ROOM_TYPE_DATA query so
    # HVAC inventory and downstream room consumers avoid repeating the join.
    ctrl <- control__room_table(dest)
    rooms <- data.table::data.table(
        ROOM_ID = ctrl$ROOM_ID,
        ROOM_NAME = ctrl$ROOM_NAME,
        ROOM_GROUP_REFERENCE = ctrl$OF_ROOM_GROUP,
        ROOM_GROUP_ID = ctrl$ROOM_GROUP_ID,
        IS_AC_ROOM = ctrl$IS_AC_ROOM,
        OF_AC_SYS = ctrl$OF_AC_SYS,
        AC_SCHEDULE_ID = ctrl$AC_SCHEDULE_ID
    )
    hvac__assert_unique_key(rooms$ROOM_ID, "ROOM.ID after HVAC joins")
    data.table::set(
        rooms,
        NULL,
        "HAS_AC_SCHEDULE",
        !is.na(rooms$AC_SCHEDULE_ID) & rooms$AC_SCHEDULE_ID > 0L
    )
    # A conditioned room without a system is a load-analysis input only when
    # it also has an active room-type availability schedule.
    data.table::set(
        rooms,
        NULL,
        "SOURCE_HVAC_STATE",
        data.table::fcase(
            is.na(rooms$ROOM_GROUP_ID)                                               , "unresolved_room_group" ,
            is.na(rooms$IS_AC_ROOM)                                                  , "unknown_conditioning"  ,
            rooms$IS_AC_ROOM == 0L                                                   , "unconditioned"         ,
            !is.na(rooms$OF_AC_SYS) & rooms$OF_AC_SYS < 0L                           ,
            "invalid_system_reference"                                               ,
            (is.na(rooms$OF_AC_SYS) | rooms$OF_AC_SYS == 0L) & rooms$HAS_AC_SCHEDULE ,
            "load_only"                                                              ,
            is.na(rooms$OF_AC_SYS) | rooms$OF_AC_SYS == 0L                           ,
            "conditioned_without_schedule"                                           ,
            default = "system_reference"
        )
    )

    system_ids <- sort(unique(rooms$OF_AC_SYS[
        rooms$SOURCE_HVAC_STATE == "system_reference"
    ]))
    systems <- data.table::data.table(AC_SYS_ID = as.integer(system_ids))
    if (length(system_ids)) {
        system_fields <- c("AC_SYS_ID", "NAME", "AC_SYS_TYPE", "FRESH_AIR_TYPE")
        if (
            !"AC_SYS" %in% tables ||
                !db_has_fields(dest, "AC_SYS", system_fields)
        ) {
            abort(
                "Referenced DeST air systems require AC_SYS with ID, name, type, and fresh-air type.",
                class = "destep_invalid_hvac_source_schema"
            )
        }
        source_systems <- hvac__read_table(dest, "AC_SYS")
        # Duplicate or incomplete library rows outside the room-owned subset
        # must not decide whether the converted building has a valid system.
        source_systems <- source_systems[
            source_systems$AC_SYS_ID %in% system_ids
        ]
        hvac__assert_unique_key(source_systems$AC_SYS_ID, "AC_SYS.AC_SYS_ID")
        system_rows <- collapse::fmatch(system_ids, source_systems$AC_SYS_ID)
        data.table::set(systems, NULL, "NAME", source_systems$NAME[system_rows])
        data.table::set(
            systems,
            NULL,
            "AC_SYS_TYPE",
            source_systems$AC_SYS_TYPE[system_rows]
        )
        data.table::set(
            systems,
            NULL,
            "FRESH_AIR_TYPE",
            source_systems$FRESH_AIR_TYPE[system_rows]
        )

        ahu_fields <- c("AHU_ID", "OF_AC_SYS", "COOLING_COIL", "FAN", "AHURES")
        if (!"AHU" %in% tables || !db_has_fields(dest, "AHU", ahu_fields)) {
            abort(
                "Referenced DeST air systems require AHU fields: AHU_ID, OF_AC_SYS, COOLING_COIL, FAN, AHURES.",
                class = "destep_invalid_hvac_source_schema"
            )
        }
        handlers <- hvac__read_table(dest, "AHU")
        handlers <- handlers[handlers$OF_AC_SYS %in% system_ids]
        hvac__assert_unique_key(handlers$AHU_ID, "AHU.AHU_ID")
        ahu_counts <- tabulate(
            collapse::fmatch(handlers$OF_AC_SYS, system_ids),
            nbins = length(system_ids)
        )
        ahu_rows <- collapse::fmatch(system_ids, handlers$OF_AC_SYS)
        ahu_rows[ahu_counts != 1L] <- NA_integer_
        data.table::set(systems, NULL, "AHU_COUNT", ahu_counts)
        for (field in c("AHU_ID", "COOLING_COIL", "FAN", "AHURES")) {
            data.table::set(systems, NULL, field, handlers[[field]][ahu_rows])
        }
        data.table::set(
            systems,
            NULL,
            "ROOM_COUNT",
            tabulate(
                collapse::fmatch(
                    rooms$OF_AC_SYS[
                        rooms$SOURCE_HVAC_STATE == "system_reference"
                    ],
                    system_ids
                ),
                nbins = length(system_ids)
            )
        )
        data.table::set(
            systems,
            NULL,
            "SYSTEM_STATE",
            data.table::fcase(
                is.na(system_rows)                                   , "missing_system"   ,
                !systems$AC_SYS_TYPE %in% DEST_AC_SYS_TYPE$supported , "unsupported_type" ,
                systems$AHU_COUNT == 0L                              , "missing_ahu"      ,
                systems$AHU_COUNT > 1L                               , "multiple_ahu"     ,
                default = "airside_defined"
            )
        )
        data.table::set(
            systems,
            NULL,
            "COOLING_COIL_STATE",
            data.table::fcase(
                systems$SYSTEM_STATE != "airside_defined"                , "not_evaluated" ,
                is.na(systems$COOLING_COIL) | systems$COOLING_COIL <= 0L ,
                "unselected"                                             ,
                default = "selected_unverified"
            )
        )
    }

    room_states <- rooms$SOURCE_HVAC_STATE
    incomplete <- room_states %in%
        c(
            "unresolved_room_group",
            "unknown_conditioning",
            "invalid_system_reference",
            "conditioned_without_schedule"
        ) |
        (room_states == "system_reference" & !rooms$HAS_AC_SCHEDULE)
    if (
        any(incomplete) ||
            (nrow(systems) && any(systems$SYSTEM_STATE != "airside_defined"))
    ) {
        overall <- "incomplete"
    } else if (nrow(systems)) {
        overall <- if (any(room_states == "load_only")) {
            "mixed_load_and_system"
        } else {
            "system_defined"
        }
    } else if (any(room_states == "load_only")) {
        overall <- "load_only"
    } else {
        overall <- "unconditioned"
    }
    list(
        rooms = rooms,
        systems = systems,
        components = hvac__source_component_counts(dest, tables),
        state = overall
    )
}

# Stop conversion before unsupported DeST HVAC families can be silently
# represented by an unrelated EnergyPlus system.
hvac__assert_supported_system_types <- function(dest, inventory = NULL) {
    if (is.null(inventory)) {
        inventory <- hvac__source_inventory(dest)
    }
    unsupported <- inventory$systems[
        inventory$systems$SYSTEM_STATE == "unsupported_type"
    ]
    if (!nrow(unsupported)) {
        return(invisible(TRUE))
    }

    # Include source identifiers and names so users can locate every rejected
    # system directly in DeST instead of receiving only an opaque type code.
    details <- sprintf(
        "%s (NAME=%s, AC_SYS_TYPE=%s)",
        data.table::fifelse(
            is.na(unsupported$AC_SYS_ID),
            "NA",
            as.character(unsupported$AC_SYS_ID)
        ),
        data.table::fifelse(
            is.na(unsupported$NAME),
            "NA",
            as.character(unsupported$NAME)
        ),
        data.table::fifelse(
            is.na(unsupported$AC_SYS_TYPE),
            "NA",
            as.character(unsupported$AC_SYS_TYPE)
        )
    )
    abort(
        paste0(
            "Unsupported DeST air-conditioning system type detected. ",
            "destep currently supports AC_SYS_TYPE values 0 and 1 only: ",
            paste(details, collapse = "; "),
            "."
        ),
        class = "destep_unsupported_hvac_system_type"
    )
}

# Choose the HVAC representation from effective source ownership. An explicit
# ideal-load request remains available for a load-analysis copy of a model with
# a real air system, but the default must not silently replace that system.
hvac__resolve_representation <- function(requested, inventory) {
    checkmate::assert_choice(requested, c("auto", "ideal_loads", "physical"))
    if (requested == "ideal_loads") {
        return("ideal_loads")
    }

    state <- inventory$state
    if (requested == "physical") {
        if (state != "system_defined") {
            abort(
                paste0(
                    "Physical HVAC requires every conditioned room to reference ",
                    "one supported air system; source state is '",
                    state,
                    "'."
                ),
                class = "destep_incomplete_hvac_source"
            )
        }
        return("physical")
    }
    if (state == "unconditioned") {
        return("none")
    }
    if (state == "load_only") {
        return("ideal_loads")
    }
    if (state == "system_defined") {
        return("physical")
    }
    abort(
        paste0(
            "Automatic HVAC conversion cannot represent source state '",
            state,
            "' without dropping or inventing room equipment. ",
            "Inspect the source HVAC inventory or explicitly request ",
            "hvac = 'ideal_loads' for a load-only analysis copy."
        ),
        class = "destep_incomplete_hvac_source"
    )
}

# Read a named integer property from linked source records using the shared
# EXT_PROPERTY traversal helper so cycles, duplicates, and broken keys fail
# consistently across AHU, AC_SYS, and ROOM readers.
hvac__linked_integer_property <- function(dest, roots, name) {
    output <- rep(NA_integer_, length(roots))
    active <- which(!is.na(roots) & roots != 0L)
    if (!length(active)) {
        return(output)
    }
    ext_index <- hvac__ext_property_index(dest)
    # Shared roots are visited once; results remain aligned with the caller.
    distinct_roots <- unique(roots[active])
    values <- rep(NA_integer_, length(distinct_roots))
    for (i in seq_along(distinct_roots)) {
        selected <- hvac__traverse_ext_property_chain(
            dest,
            distinct_roots[[i]],
            ext_index = ext_index
        )
        if (anyNA(selected$NAME)) {
            abort(
                "EXT_PROPERTY.NAME must not be missing in a referenced chain.",
                class = "destep_unresolved_hvac_property"
            )
        }
        hits <- collapse::whichv(selected$NAME, name)
        if (length(hits) == 0L) {
            next
        }
        if (length(hits) > 1L) {
            abort(
                sprintf(
                    "Property %s must occur once with a finite integer value.",
                    name
                ),
                class = "destep_unresolved_hvac_property"
            )
        }
        value <- selected$DATA_LONG[[hits]]
        if (
            is.na(value) ||
                !is.finite(value) ||
                value != trunc(value) ||
                abs(value) > .Machine$integer.max
        ) {
            abort(
                sprintf(
                    "Property %s must occur once with a finite integer value.",
                    name
                ),
                class = "destep_unresolved_hvac_property"
            )
        }
        values[[i]] <- as.integer(value)
    }
    output[active] <- values[collapse::fmatch(roots[active], distinct_roots)]
    output
}

# Resolve a named AC_SYS extension through its reachable linked list. Catalogue
# rows and properties owned by other systems cannot provide control values.
hvac__system_property <- function(dest, system_id, name) {
    ac_sys <- hvac__read_table(dest, "AC_SYS")
    checkmate::assert_names(
        names(ac_sys),
        must.include = c("AC_SYS_ID", "EXT_PROPERTY")
    )
    root <- ac_sys[ac_sys$AC_SYS_ID == system_id]
    checkmate::assert_data_frame(root, nrows = 1L)
    if (is.na(root$EXT_PROPERTY[[1L]])) {
        abort(
            "Missing AC_SYS extended-property terminator.",
            class = "destep_unresolved_hvac_property"
        )
    }
    # Share strict pointer and integer validation with the room source reader;
    # a fractional DATA_LONG must never be truncated into another schedule ID.
    value <- hvac__linked_integer_property(dest, root$EXT_PROPERTY, name)
    if (is.na(value)) {
        abort(
            paste("Cannot resolve AC_SYS", system_id, name),
            class = "destep_unresolved_hvac_property"
        )
    }
    value
}

# Read validated ROOM terminal capacities and linked ROOM_REHEATER_TYPE
# properties while keeping EXT_PROPERTY traversal and ROOM/ROOM_GROUP schema
# checks private to the HVAC source module.
hvac__read_room_terminal_inputs <- function(dest, room_ids) {
    checkmate::assert_integerish(room_ids, any.missing = FALSE, unique = TRUE)
    hvac__assert_source_table(
        dest,
        "ROOM",
        c("ID", "SET_TERMINAL_MAX"),
        "The DeST model",
        TRUE
    )
    rooms <- hvac__read_table(dest, "ROOM")
    hvac__assert_unique_key(rooms$ID, "ROOM.ID")
    rows <- collapse::fmatch(room_ids, rooms$ID)
    if (anyNA(rows)) {
        abort(
            "Unresolved ROOM terminal references.",
            class = "destep_unresolved_hvac_terminal"
        )
    }
    rooms <- collapse::ss(rooms, rows)
    roots <- if ("EXT_PROPERTY" %in% names(rooms)) {
        rooms$EXT_PROPERTY
    } else {
        rep(0L, nrow(rooms))
    }
    property_type <- hvac__linked_integer_property(
        dest,
        roots,
        "ROOM_REHEATER_TYPE"
    )
    group_property_type <- rep(NA_integer_, nrow(rooms))
    if (
        "OF_ROOM_GROUP" %in%
            names(rooms) &&
            db_has_fields(
                dest,
                "ROOM_GROUP",
                c("ROOM_GROUP_ID", "EXT_PROPERTY")
            )
    ) {
        groups <- hvac__read_table(dest, "ROOM_GROUP")
        hvac__assert_unique_key(
            groups$ROOM_GROUP_ID,
            "ROOM_GROUP.ROOM_GROUP_ID"
        )
        group_roots <- groups$EXT_PROPERTY[collapse::fmatch(
            rooms$OF_ROOM_GROUP,
            groups$ROOM_GROUP_ID
        )]
        group_property_type <- hvac__linked_integer_property(
            dest,
            group_roots,
            "ROOM_REHEATER_TYPE"
        )
    }
    list(
        room_ids = as.integer(room_ids),
        capacity = as.numeric(rooms$SET_TERMINAL_MAX),
        property_type = property_type,
        group_property_type = group_property_type
    )
}

# Read AHU duct-network state and optional source supply/return fan powers
# (in W) for one referenced AHU. When AHURES > 0, fan powers remain NA_real_
# because selected duct networks stay outside the source AHU fan-power mapping
# boundary.
hvac__ahu_fan_power_source <- function(dest, air_handlers) {
    has_duct_network <- if ("AHURES" %in% names(air_handlers)) {
        isTRUE(hvac__has_duct_network(air_handlers$AHURES[[1L]]))
    } else {
        FALSE
    }
    supply_power_w <- NA_real_
    return_power_w <- NA_real_
    if (!has_duct_network) {
        props <- hvac__read_ahu_properties(
            dest,
            as.integer(air_handlers$AHU_ID[[1L]])
        )
        if (nrow(props) > 0L) {
            sup_idx <- collapse::whichv(
                props$name,
                "AHU_POWER_OF_SUPPLY_FAN"
            )
            if (length(sup_idx) == 1L) {
                supply_power_w <- as.numeric(props$fan_power_w[[sup_idx]])
            }
            ret_idx <- collapse::whichv(
                props$name,
                "AHU_POWER_OF_RETURN_FAN"
            )
            if (length(ret_idx) == 1L) {
                return_power_w <- as.numeric(props$fan_power_w[[ret_idx]])
            }
        }
    }
    list(
        has_duct_network = has_duct_network,
        supply_fan_power_w = supply_power_w,
        return_fan_power_w = return_power_w
    )
}

# Construct the strictly symmetric 1-row airside system descriptor shared by
# single-zone CAV, multizone CAV, and multizone VAV so downstream graph
# builders consume identical column names and types without path branching.
hvac__airside_system_record <- function(
    systems,
    air_handlers,
    availability_schedule,
    minimum_supply_flow_m3_s,
    maximum_supply_flow_m3_s,
    outdoor_air_flow_m3_s,
    outdoor_air_capacity_m3_s,
    source_ahu_has_duct_network = FALSE,
    source_supply_fan_power_w = NA_real_,
    source_return_fan_power_w = NA_real_,
    supply_temperature_schedule_id = NA_integer_,
    supply_temperature_schedule = NA_character_,
    cooling_design_supply_temperature_c = NA_real_,
    heating_design_supply_temperature_c = NA_real_
) {
    economizer_type <- hvac__economizer_type(systems$FRESH_AIR_TYPE[[1L]])
    maximum_outdoor_air_flow <- if (economizer_type == "NoEconomizer") {
        outdoor_air_flow_m3_s
    } else {
        outdoor_air_capacity_m3_s
    }
    data.table::data.table(
        ac_system_id = as.integer(systems$AC_SYS_ID[[1L]]),
        ac_system_name = as.character(systems$NAME[[1L]]),
        ac_system_type = as.integer(systems$AC_SYS_TYPE[[1L]]),
        source_water_type = as.integer(systems$WATER_TYPE[[1L]]),
        outdoor_air_control_type = as.integer(systems$FRESH_AIR_TYPE[[1L]]),
        economizer_type = economizer_type,
        ahu_id = as.integer(air_handlers$AHU_ID[[1L]]),
        source_ahu_has_duct_network = isTRUE(source_ahu_has_duct_network),
        source_supply_fan_power_w = as.numeric(source_supply_fan_power_w),
        source_return_fan_power_w = as.numeric(source_return_fan_power_w),
        source_heater_id = as.integer(air_handlers$HEATER[[1L]]),
        source_reheat_type = as.integer(air_handlers$REHEAT_TYPE[[1L]]),
        availability_schedule = as.character(availability_schedule),
        minimum_supply_flow_m3_s = as.numeric(minimum_supply_flow_m3_s),
        maximum_supply_flow_m3_s = as.numeric(maximum_supply_flow_m3_s),
        outdoor_air_flow_m3_s = as.numeric(outdoor_air_flow_m3_s),
        outdoor_air_capacity_m3_s = as.numeric(outdoor_air_capacity_m3_s),
        maximum_outdoor_air_flow_m3_s = as.numeric(maximum_outdoor_air_flow),
        return_air_capacity_m3_s = as.numeric(
            maximum_supply_flow_m3_s - outdoor_air_flow_m3_s
        ),
        supply_temperature_schedule_id = as.integer(
            supply_temperature_schedule_id
        ),
        supply_temperature_schedule = as.character(
            supply_temperature_schedule
        ),
        cooling_design_supply_temperature_c = as.numeric(
            cooling_design_supply_temperature_c
        ),
        heating_design_supply_temperature_c = as.numeric(
            heating_design_supply_temperature_c
        )
    )
}

# Load and validate the shared AC_SYS, AHU, ROOM, fresh-air, and terminal
# records common to single-zone CAV and multizone CAV/VAV airside sources.
hvac__read_airside_base <- function(
    dest,
    system_id,
    extra_fields = list(),
    allowed_types = DEST_AC_SYS_TYPE$supported,
    schema_context = "Physical HVAC conversion",
    type_context = "Physical HVAC conversion",
    single_room = FALSE
) {
    checkmate::assert_number(
        system_id,
        finite = TRUE,
        .var.name = "DeST AC_SYS_ID"
    )
    required <- list(
        AC_SYS = unique(c(
            "AC_SYS_ID",
            "NAME",
            "AC_SYS_TYPE",
            "WATER_TYPE",
            "FRESH_AIR_TYPE",
            "MIN_FRESH_AIR_VOLUME",
            "MAX_FRESH_AIR_VOLUME",
            "SUPPLY_T_MIN",
            "SUPPLY_T_MAX",
            extra_fields$AC_SYS
        )),
        AHU = unique(c(
            "AHU_ID",
            "OF_AC_SYS",
            "HEATER",
            "REHEAT_TYPE",
            extra_fields$AHU
        )),
        ROOM = unique(c(
            "ID",
            "VOLUME",
            "SET_AIR_FLOWNUM_MAX",
            "SET_TERMINAL_MAX",
            "OF_ROOM_GROUP",
            extra_fields$ROOM
        ))
    )
    for (table in names(required)) {
        if (
            !db_has_rows(dest, table) ||
                !db_has_fields(dest, table, required[[table]])
        ) {
            abort(
                sprintf(
                    "%s requires DeST table %s with fields: %s.",
                    schema_context,
                    table,
                    paste(required[[table]], collapse = ", ")
                ),
                class = "destep_invalid_hvac_source_schema"
            )
        }
    }

    controls <- hvac__conditioned_controls(dest)
    controls <- controls[controls$OF_AC_SYS == system_id]
    if (single_room) {
        checkmate::assert_data_table(
            controls,
            nrows = 1L,
            .var.name = paste("one conditioned room for AC_SYS", system_id)
        )
    } else {
        checkmate::assert_data_table(
            controls,
            min.rows = 1L,
            .var.name = paste("conditioned rooms for AC_SYS", system_id)
        )
    }

    systems <- hvac__read_table(dest, "AC_SYS")
    systems <- systems[systems$AC_SYS_ID == system_id]
    checkmate::assert_data_table(
        systems,
        nrows = 1L,
        .var.name = paste("one physical-HVAC AC_SYS", system_id)
    )
    hvac__assert_ac_sys_type(
        systems$AC_SYS_TYPE[[1L]],
        allowed = allowed_types,
        system_id = system_id,
        context = type_context
    )
    hvac__assert_fresh_air_type(
        systems$FRESH_AIR_TYPE[[1L]],
        system_id = system_id
    )

    air_handlers <- hvac__read_table(dest, "AHU")
    air_handlers <- air_handlers[air_handlers$OF_AC_SYS == system_id]
    checkmate::assert_data_table(
        air_handlers,
        nrows = 1L,
        .var.name = paste("one physical-HVAC AHU for AC_SYS", system_id)
    )

    rooms <- hvac__read_table(dest, "ROOM")
    room_index <- collapse::fmatch(controls$ROOM_ID, rooms$ID)
    checkmate::assert_integerish(
        room_index,
        len = nrow(controls),
        lower = 1L,
        any.missing = FALSE,
        .var.name = "conditioned ROOM references"
    )
    selected_rooms <- collapse::ss(rooms, room_index)

    outdoor_minimum <- hvac__flow_m3_h_to_m3_s(
        systems$MIN_FRESH_AIR_VOLUME[[1L]]
    )
    outdoor_maximum <- hvac__flow_m3_h_to_m3_s(
        systems$MAX_FRESH_AIR_VOLUME[[1L]]
    )
    checkmate::assert_number(
        outdoor_minimum,
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "AC_SYS minimum outdoor-air flow"
    )
    checkmate::assert_number(
        outdoor_maximum,
        lower = outdoor_minimum,
        finite = TRUE,
        .var.name = "AC_SYS maximum outdoor-air flow"
    )

    terminals <- hvac__room_terminal_source(dest, controls$ROOM_ID)
    zones <- data.table::data.table(
        room_id = controls$ROOM_ID,
        zone_name = controls$ROOM_NAME,
        availability_schedule = controls$AC_SCHEDULE_NAME,
        heating_schedule = controls$HEATING_SCHEDULE_NAME,
        cooling_schedule = controls$COOLING_SCHEDULE_NAME,
        volume_m3 = as.numeric(selected_rooms$VOLUME)
    )
    for (field in setdiff(names(terminals), "room_id")) {
        data.table::set(zones, NULL, field, terminals[[field]])
    }

    fan_power <- hvac__ahu_fan_power_source(dest, air_handlers)

    list(
        controls = controls,
        system = systems,
        ahu = air_handlers,
        fan_power = fan_power,
        rooms = selected_rooms,
        terminals = terminals,
        zones = zones,
        outdoor_minimum = outdoor_minimum,
        outdoor_maximum = outdoor_maximum
    )
}

# Read source-backed fields for one single-zone type-0 air system onto the
# strictly symmetric list(system = <1-row dt>, zones = <1-row dt>) plan shape
# shared with multizone systems.
hvac__single_zone_cav_source <- function(dest, system_id) {
    base <- hvac__read_airside_base(
        dest,
        system_id,
        allowed_types = DEST_AC_SYS_TYPE$cav,
        schema_context = "Physical HVAC conversion",
        type_context = "Single-zone physical HVAC conversion",
        single_room = TRUE
    )
    systems <- base$system
    air_handlers <- base$ahu
    rooms <- base$rooms
    zones <- base$zones
    outdoor_minimum <- base$outdoor_minimum
    outdoor_maximum <- base$outdoor_maximum
    bounds <- hvac__single_supply_bounds(dest, systems)

    supply_flow <- hvac__flow_m3_h_to_m3_s(
        rooms$SET_AIR_FLOWNUM_MAX[[1L]] * rooms$VOLUME[[1L]]
    )
    checkmate::assert_number(
        supply_flow,
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "ROOM maximum supply-air flow"
    )
    checkmate::assert_true(
        supply_flow >= outdoor_minimum,
        .var.name = "supply flow not lower than outdoor-air flow"
    )

    if (
        zones$terminal_has_reheat[[1L]] &&
            zones$terminal_type[[1L]] != DEST_ROOM_REHEATER_TYPE$electric
    ) {
        abort(
            "Single-zone CAV hot-water terminal reheat requires a verified terminal water-loop mapping.",
            class = "destep_unsupported_hvac_terminal_type"
        )
    }

    min_ach <- if ("SET_AIR_FLOWNUM_MIN" %in% names(rooms)) {
        as.numeric(rooms$SET_AIR_FLOWNUM_MIN)
    } else {
        NA_real_
    }
    source_min_oa <- if (
        "MIN_FRESH_FLOW_NUM" %in%
            names(rooms) &&
            !anyNA(rooms$MIN_FRESH_FLOW_NUM)
    ) {
        hvac__flow_m3_h_to_m3_s(rooms$MIN_FRESH_FLOW_NUM)
    } else {
        NA_real_
    }
    source_min_supply <- if (!is.na(min_ach[[1L]])) {
        hvac__flow_m3_h_to_m3_s(min_ach * zones$volume_m3)
    } else {
        NA_real_
    }

    data.table::set(zones, NULL, "minimum_air_changes_per_hour", min_ach)
    data.table::set(
        zones,
        NULL,
        "maximum_air_changes_per_hour",
        as.numeric(rooms$SET_AIR_FLOWNUM_MAX)
    )
    data.table::set(
        zones,
        NULL,
        "source_minimum_outdoor_air_flow_m3_s",
        source_min_oa
    )
    data.table::set(
        zones,
        NULL,
        "source_minimum_supply_flow_m3_s",
        source_min_supply
    )
    data.table::set(zones, NULL, "maximum_supply_flow_m3_s", supply_flow)
    data.table::set(zones, NULL, "minimum_supply_flow_m3_s", supply_flow)

    list(
        system = hvac__airside_system_record(
            systems = systems,
            air_handlers = air_handlers,
            availability_schedule = zones$availability_schedule[[1L]],
            minimum_supply_flow_m3_s = supply_flow,
            maximum_supply_flow_m3_s = supply_flow,
            outdoor_air_flow_m3_s = outdoor_minimum,
            outdoor_air_capacity_m3_s = outdoor_maximum,
            source_ahu_has_duct_network = base$fan_power$has_duct_network,
            source_supply_fan_power_w = base$fan_power$supply_fan_power_w,
            source_return_fan_power_w = base$fan_power$return_fan_power_w,
            cooling_design_supply_temperature_c = bounds[[1L]],
            heating_design_supply_temperature_c = bounds[[2L]]
        ),
        zones = zones
    )
}

# Reconcile a small terminal-flow closure gap against minimum outdoor air.
hvac__reconcile_minimum_supply_flows <- function(
    minimum_supply_flows,
    minimum_outdoor_air_flow,
    relative_tolerance = 1e-4
) {
    checkmate::assert_numeric(
        minimum_supply_flows,
        min.len = 1L,
        lower = .Machine$double.eps,
        finite = TRUE
    )
    checkmate::assert_number(
        minimum_outdoor_air_flow,
        lower = .Machine$double.eps,
        finite = TRUE
    )
    checkmate::assert_number(
        relative_tolerance,
        lower = .Machine$double.eps,
        upper = 1,
        finite = TRUE
    )

    supply_total <- sum(minimum_supply_flows)
    deficit <- minimum_outdoor_air_flow - supply_total
    if (deficit <= 0) {
        return(minimum_supply_flows)
    }

    tolerance <- max(
        1e-8,
        minimum_outdoor_air_flow * relative_tolerance
    )
    if (deficit > tolerance) {
        abort(
            sprintf(
                paste0(
                    "ROOM minimum supply-air flows sum to %.9f m3/s, ",
                    "below the AC_SYS minimum outdoor-air flow %.9f m3/s ",
                    "by more than the %.4f%% reconciliation tolerance."
                ),
                supply_total,
                minimum_outdoor_air_flow,
                relative_tolerance * 100
            ),
            class = "destep_invalid_hvac_air_balance"
        )
    }

    # Preserve each zone's source share while closing the system air balance.
    reconciled <- minimum_supply_flows *
        minimum_outdoor_air_flow /
        supply_total
    reconciled[[length(reconciled)]] <- reconciled[[length(reconciled)]] +
        minimum_outdoor_air_flow -
        sum(reconciled)
    if (deficit > 1e-8) {
        warn(
            sprintf(
                paste0(
                    "ROOM minimum supply-air flows sum to %.9f m3/s, ",
                    "slightly below the AC_SYS minimum outdoor-air flow ",
                    "%.9f m3/s. Terminal minimum flows were scaled ",
                    "proportionally to close the air balance."
                ),
                supply_total,
                minimum_outdoor_air_flow
            ),
            class = "destep_normalized_hvac_minimum_flow"
        )
    }
    reconciled
}

# Read one supported multizone airside ownership and flow graph onto the
# strictly symmetric list(system, zones) schema shared with single-zone CAV.
hvac__multizone_airside_source <- function(dest, system_id) {
    base <- hvac__read_airside_base(
        dest,
        system_id,
        extra_fields = list(
            ROOM = c("SET_AIR_FLOWNUM_MIN", "MIN_FRESH_FLOW_NUM")
        ),
        allowed_types = DEST_AC_SYS_TYPE$supported,
        schema_context = "Multizone physical HVAC conversion",
        type_context = "The current multizone physical HVAC path",
        single_room = FALSE
    )
    systems <- base$system
    air_handlers <- base$ahu
    rooms <- base$rooms
    zones <- base$zones
    outdoor_minimum <- base$outdoor_minimum
    outdoor_maximum <- base$outdoor_maximum

    supply_temperature <- hvac__supply_temperature_source(dest, systems)

    data.table::set(
        zones,
        NULL,
        "minimum_air_changes_per_hour",
        as.numeric(rooms$SET_AIR_FLOWNUM_MIN)
    )
    data.table::set(
        zones,
        NULL,
        "maximum_air_changes_per_hour",
        as.numeric(rooms$SET_AIR_FLOWNUM_MAX)
    )
    data.table::set(
        zones,
        NULL,
        "source_minimum_outdoor_air_flow_m3_s",
        hvac__flow_m3_h_to_m3_s(rooms$MIN_FRESH_FLOW_NUM)
    )
    data.table::setorderv(zones, "room_id")
    data.table::set(
        zones,
        NULL,
        "source_minimum_supply_flow_m3_s",
        hvac__flow_m3_h_to_m3_s(
            zones$minimum_air_changes_per_hour * zones$volume_m3
        )
    )
    data.table::set(
        zones,
        NULL,
        "maximum_supply_flow_m3_s",
        hvac__flow_m3_h_to_m3_s(
            zones$maximum_air_changes_per_hour * zones$volume_m3
        )
    )
    checkmate::assert_numeric(
        zones$source_minimum_supply_flow_m3_s,
        len = nrow(zones),
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "ROOM declared minimum supply-air flows"
    )
    checkmate::assert_numeric(
        zones$maximum_supply_flow_m3_s,
        len = nrow(zones),
        lower = .Machine$double.eps,
        finite = TRUE,
        .var.name = "ROOM maximum supply-air flows"
    )
    checkmate::assert_true(
        all(
            zones$maximum_supply_flow_m3_s >=
                zones$source_minimum_supply_flow_m3_s
        ),
        .var.name = "ROOM maximum flows not lower than minimum flows"
    )

    # Type 0 operates each terminal at its design flow; the stored ROOM minimum
    # does not describe the constant-flow operating limit observed in AE300.
    if (systems$AC_SYS_TYPE[[1L]] == DEST_AC_SYS_TYPE$cav) {
        data.table::set(
            zones,
            NULL,
            "minimum_supply_flow_m3_s",
            zones$maximum_supply_flow_m3_s
        )
    } else {
        data.table::set(
            zones,
            NULL,
            "minimum_supply_flow_m3_s",
            zones$source_minimum_supply_flow_m3_s
        )
    }
    availability <- unique(zones$availability_schedule)
    checkmate::assert_character(
        availability,
        len = 1L,
        min.chars = 1L,
        .var.name = "one shared multizone availability schedule"
    )

    supply_maximum <- sum(zones$maximum_supply_flow_m3_s)
    if (systems$AC_SYS_TYPE[[1L]] == DEST_AC_SYS_TYPE$vav) {
        data.table::set(
            zones,
            NULL,
            "minimum_supply_flow_m3_s",
            hvac__reconcile_minimum_supply_flows(
                zones$minimum_supply_flow_m3_s,
                outdoor_minimum
            )
        )
    }
    checkmate::assert_true(
        all(
            zones$maximum_supply_flow_m3_s >= zones$minimum_supply_flow_m3_s
        ),
        .var.name = "normalized minimum flows not above maximum flows"
    )
    supply_minimum <- sum(zones$minimum_supply_flow_m3_s)
    checkmate::assert_true(
        supply_minimum >= outdoor_minimum,
        .var.name = "minimum supply flow not lower than outdoor-air flow"
    )
    checkmate::assert_true(
        supply_maximum + 1e-8 >= outdoor_maximum,
        .var.name = "maximum supply flow not lower than outdoor-air capacity"
    )

    list(
        system = hvac__airside_system_record(
            systems = systems,
            air_handlers = air_handlers,
            availability_schedule = availability[[1L]],
            minimum_supply_flow_m3_s = supply_minimum,
            maximum_supply_flow_m3_s = supply_maximum,
            outdoor_air_flow_m3_s = outdoor_minimum,
            outdoor_air_capacity_m3_s = outdoor_maximum,
            source_ahu_has_duct_network = base$fan_power$has_duct_network,
            source_supply_fan_power_w = base$fan_power$supply_fan_power_w,
            source_return_fan_power_w = base$fan_power$return_fan_power_w,
            supply_temperature_schedule_id = supply_temperature$supply_temperature_schedule_id,
            supply_temperature_schedule = supply_temperature$supply_temperature_schedule,
            cooling_design_supply_temperature_c = supply_temperature$cooling_design_supply_temperature_c
        ),
        zones = zones
    )
}

# Deep airside source-planning seam: enumerate every conditioned DeST AC_SYS,
# enforce fan-network and system-type boundaries, and return strictly symmetric
# list(system_id, path, system, zones) airside plans without exposing table
# reading, EXT_PROPERTY traversal, or unit conversions to downstream planners.
hvac__plan_airside_systems <- function(dest) {
    controls <- hvac__conditioned_controls(dest)
    systems <- hvac__read_table(dest, "AC_SYS")
    system_ids <- sort(unique(controls$OF_AC_SYS))
    hvac__assert_supported_fan_networks(dest, system_ids)
    lapply(system_ids, function(system_id) {
        system <- systems[systems$AC_SYS_ID == system_id]
        checkmate::assert_data_table(
            system,
            nrows = 1L,
            .var.name = paste("one referenced AC_SYS", system_id)
        )
        room_count <- length(collapse::whichv(controls$OF_AC_SYS, system_id))
        system_type <- system$AC_SYS_TYPE[[1L]]
        hvac__assert_ac_sys_type(
            system_type,
            allowed = DEST_AC_SYS_TYPE$supported,
            system_id = system_id
        )

        # A one-room type-0 system uses the dedicated single-zone CAV path,
        # normalized onto the exact symmetric list(system, zones) schema shared
        # with multizone CAV and VAV paths.
        if (system_type == DEST_AC_SYS_TYPE$cav && room_count == 1L) {
            path <- "single_zone_cav"
            source <- hvac__single_zone_cav_source(dest, system_id)
        } else {
            path <- if (system_type == DEST_AC_SYS_TYPE$cav) {
                "multizone_cav"
            } else {
                "multizone_vav"
            }
            source <- hvac__multizone_airside_source(dest, system_id)
        }
        list(
            system_id = system_id,
            path = path,
            system = source$system,
            zones = source$zones
        )
    })
}
