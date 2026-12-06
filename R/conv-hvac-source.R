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

# Convert a DeST duct dimension from mm to the EnergyPlus SI unit m.
hvac__length_mm_to_m <- function(value) {
    checkmate::assert_numeric(value, any.missing = FALSE, finite = TRUE)
    as.numeric(value) / 1000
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

# Select the active controller maximum while retaining source capacity.
hvac__maximum_outdoor_air_flow <- function(source) {
    checkmate::assert_data_table(source, nrows = 1L)
    if (source$economizer_type[[1L]] == "NoEconomizer") {
        return(source$outdoor_air_flow_m3_s[[1L]])
    }
    source$outdoor_air_capacity_m3_s[[1L]]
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
    controls
}

# Check only AHUs owned by the systems being converted. Library or unused
# system records must not block another system; selected networks still cannot
# be replaced by target fan defaults while their topology is unsupported.
hvac__assert_supported_fan_networks <- function(dest, system_ids) {
    if (!length(system_ids) || !db_has_fields(dest, "AHU", "AHURES")) {
        return(invisible(NULL))
    }
    handlers <- DBI::dbGetQuery(
        dest,
        "SELECT AHU_ID, OF_AC_SYS, AHURES FROM AHU"
    )
    selected <- handlers[
        handlers$OF_AC_SYS %in%
            system_ids &
            hvac__has_duct_network(handlers$AHURES),
        ,
        drop = FALSE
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
    if (anyNA(value) || anyDuplicated(value)) {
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
    indices <- integer(nrow(properties))
    visited <- rep(FALSE, nrow(properties))
    count <- 0L
    while (pointer != 0L) {
        if (is.na(index) || is_dup[[index]] || visited[[index]]) {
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
        visited[[index]] <- TRUE
        count <- count + 1L
        indices[[count]] <- index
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
    properties[indices[seq_len(count)], , drop = FALSE]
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
        system <- DBI::dbGetQuery(
            dest,
            "SELECT SUPPLY_T_MIN, SUPPLY_T_MAX FROM AC_SYS WHERE AC_SYS_ID=?",
            params = list(system)
        )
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
    schedules <- data.table::setDT(DBI::dbGetQuery(
        dest,
        sprintf(
            paste(
                "SELECT SCHEDULE_ID, NAME FROM SCHEDULE_YEAR",
                "WHERE SCHEDULE_ID IN (%s) ORDER BY SCHEDULE_ID"
            ),
            paste(unique_ids, collapse = ", ")
        )
    ))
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
    handlers <- conv__cache_get(dest, "hvac_ahu_handlers", function() {
        DBI::dbGetQuery(dest, "SELECT AHU_ID, EXT_PROPERTY FROM AHU")
    })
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
        handlers <- handlers[handlers$AHU_ID %in% ahu_ids, , drop = FALSE]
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
                if (anyNA(selected$NAME) || anyDuplicated(selected$NAME)) {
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
    counts <- rep(NA_integer_, length(names))
    present <- names %in% tables
    for (i in which(present)) {
        counts[[i]] <- DBI::dbGetQuery(
            dest,
            paste0('SELECT COUNT(*) AS N FROM "', names[[i]], '"')
        )$N[[1L]]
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

    rooms <- data.table::setDT(DBI::dbGetQuery(
        dest,
        "
        SELECT R.ID AS ROOM_ID, R.NAME AS ROOM_NAME,
            R.OF_ROOM_GROUP AS ROOM_GROUP_REFERENCE,
            G.ROOM_GROUP_ID, G.IS_AC_ROOM, G.OF_AC_SYS,
            T.AC_SCHEDULE_ID
        FROM ROOM R
        LEFT JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID
        LEFT JOIN ROOM_TYPE_DATA T ON R.TYPE = T.ID
        ORDER BY R.ID
        "
    ))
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
        source_systems <- data.table::setDT(DBI::dbGetQuery(
            dest,
            "SELECT AC_SYS_ID, NAME, AC_SYS_TYPE, FRESH_AIR_TYPE FROM AC_SYS"
        ))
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
        handlers <- data.table::setDT(DBI::dbGetQuery(
            dest,
            "SELECT AHU_ID, OF_AC_SYS, COOLING_COIL, FAN, AHURES FROM AHU"
        ))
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

# Read source-backed air-system equipment relations from a DeST model and its
# matching external DeST equipment database. A supplied ID set limits relation
# validation to air systems owned by converted rooms.
hvac__read_source_equipment <- function(dest, equipment, system_ids = NULL) {
    if (!inherits(dest, "DBIConnection")) {
        abort(
            "'dest' must be a DBI connection to a DeST model.",
            class = "destep_invalid_hvac_source_connection"
        )
    }
    if (!inherits(equipment, "DBIConnection")) {
        abort(
            "'equipment' must be a DBI connection to a DeST equipment database.",
            class = "destep_invalid_hvac_equipment_connection"
        )
    }
    if (!is.null(system_ids)) {
        checkmate::assert_integerish(
            system_ids,
            min.len = 1L,
            lower = 1L,
            any.missing = FALSE,
            unique = TRUE,
            .var.name = "room-referenced DeST AC_SYS IDs"
        )
        system_ids <- as.integer(system_ids)
    }

    model_tables <- list(
        AC_SYS = c(
            "AC_SYS_ID",
            "NAME",
            "AC_SYS_TYPE",
            "FRESH_AIR_TYPE"
        ),
        AHU = c(
            "AHU_ID",
            "NAME",
            "OF_AC_SYS",
            "COOLING_COIL",
            "COIL_NUM",
            "FAN",
            "AHURES"
        ),
        DUCTNET = c(
            "ID",
            "AHUType",
            "RunMode",
            "Constant_P_Point_value",
            "Filter_P",
            "Filter_G",
            "Coil_P",
            "Coil_G",
            "Reheater_P",
            "Reheater_G",
            "SprayRoom_P",
            "SprayRoom_G",
            "RecoverHeat_P",
            "RecoverHeat_G",
            "S_Muffler_Ksai",
            "S_Muffler_Number",
            "S_Elbow_Ksai",
            "S_Elbow_Number",
            "R_Muffler_Ksai",
            "R_Muffler_Number",
            "R_Elbow_Ksai",
            "R_Elbow_Number",
            "F_Muffler_Ksai",
            "F_Muffler_Number",
            "F_Elbow_Ksai",
            "F_Elbow_Number",
            "E_Muffler_Ksai",
            "E_Muffler_Number",
            "E_Elbow_Ksai",
            "E_Elbow_Number",
            "S_FAN",
            "R_FAN",
            "F_FAN",
            "E_FAN",
            "Fresh_Duct_H",
            "Fresh_Duct_W",
            "Fresh_Duct_L",
            "Exhaust_Duct_H",
            "Exhaust_Duct_W",
            "Exhaust_Duct_L"
        ),
        FAN = c(
            "ID",
            "FLOWRATE",
            "PRESSURE",
            "EFFICIENCY",
            "CURVE_PF",
            "CURVE_EF"
        ),
        LIB_CURVE = c(
            "LIB_CURVE_ID",
            "TYPE",
            "NAME",
            "COUNT",
            LETTERS[1:12]
        )
    )
    for (table in names(model_tables)) {
        hvac__assert_source_table(
            dest,
            table,
            model_tables[[table]],
            "The DeST model",
            allow_empty = table %in% c("DUCTNET", "FAN", "LIB_CURVE")
        )
    }

    equipment_tables <- list(
        `_Coil_Cooling` = c(
            "DevID",
            "ProductID",
            "ProductName",
            "RowNum",
            "Load",
            "Air_volume",
            "Fd",
            "Fy",
            "Fw",
            "Ep2_a",
            "Ep2_b",
            "Ep2_c",
            "Ks_a",
            "Ks_b",
            "Ks_c",
            "Ks_d",
            "Ks_e"
        ),
        Esp1CCoil = c(
            "DevID",
            "Facing area (m^2)",
            "Transfer area per row (m^2)",
            "Pipe section area (m^2)",
            "Number of rows",
            "Coef A",
            "Coef B",
            "Coef m",
            "Coef n",
            "Coef p"
        )
    )
    for (table in names(equipment_tables)) {
        hvac__assert_source_table(
            equipment,
            table,
            equipment_tables[[table]],
            "The DeST equipment database"
        )
    }

    # Keep punctuation in equipment-library field names after materialization.
    ac_systems <- data.table::setDT(DBI::dbReadTable(
        dest,
        "AC_SYS",
        check.names = FALSE
    ))
    air_handlers <- data.table::setDT(DBI::dbReadTable(
        dest,
        "AHU",
        check.names = FALSE
    ))
    duct_networks <- data.table::setDT(DBI::dbReadTable(
        dest,
        "DUCTNET",
        check.names = FALSE
    ))
    model_fans <- data.table::setDT(DBI::dbReadTable(
        dest,
        "FAN",
        check.names = FALSE
    ))
    model_curves <- data.table::setDT(DBI::dbReadTable(
        dest,
        "LIB_CURVE",
        check.names = FALSE
    ))
    coil_products <- data.table::setDT(
        DBI::dbReadTable(equipment, "_Coil_Cooling", check.names = FALSE)
    )
    coil_specific <- data.table::setDT(
        DBI::dbReadTable(equipment, "Esp1CCoil", check.names = FALSE)
    )

    if (!is.null(system_ids)) {
        missing_systems <- setdiff(system_ids, ac_systems$AC_SYS_ID)
        if (length(missing_systems)) {
            abort(
                paste0(
                    "Room-referenced AC_SYS IDs are missing from the model: ",
                    fmt_integer_sample(missing_systems),
                    "."
                ),
                class = "destep_unresolved_hvac_system_relation"
            )
        }
        # The database can include templates and other unowned air systems.
        # Filter both sides of the ownership join before validating equipment.
        ac_systems <- ac_systems[ac_systems$AC_SYS_ID %in% system_ids]
        air_handlers <- air_handlers[air_handlers$OF_AC_SYS %in% system_ids]
    }

    hvac__assert_unique_key(ac_systems$AC_SYS_ID, "AC_SYS.AC_SYS_ID")
    hvac__assert_unique_key(air_handlers$AHU_ID, "AHU.AHU_ID")
    hvac__assert_unique_key(duct_networks$ID, "DUCTNET.ID")
    hvac__assert_unique_key(model_fans$ID, "FAN.ID")
    hvac__assert_unique_key(model_curves$LIB_CURVE_ID, "LIB_CURVE.LIB_CURVE_ID")
    hvac__assert_unique_key(coil_products$ProductID, "_Coil_Cooling.ProductID")
    hvac__assert_unique_key(coil_specific$DevID, "Esp1CCoil.DevID")

    ac_systems <- data.table::data.table(
        ac_system_id = as.integer(ac_systems[["AC_SYS_ID"]]),
        ac_system_name = as.character(ac_systems[["NAME"]]),
        ac_system_type = as.integer(ac_systems[["AC_SYS_TYPE"]]),
        fresh_air_type = as.integer(ac_systems[["FRESH_AIR_TYPE"]])
    )
    air_handlers <- data.table::data.table(
        ahu_id = as.integer(air_handlers[["AHU_ID"]]),
        ahu_name = as.character(air_handlers[["NAME"]]),
        ac_system_id = as.integer(air_handlers[["OF_AC_SYS"]]),
        cooling_coil_id = as.integer(air_handlers[["COOLING_COIL"]]),
        cooling_coil_count = as.integer(air_handlers[["COIL_NUM"]]),
        ahu_rated_air_flow_m3_h = as.numeric(air_handlers[["FAN"]]),
        duct_network_id = as.integer(air_handlers[["AHURES"]])
    )
    # Use multiple = TRUE to retain all AHU rows owned by a system, matching
    # full-join cardinality when verifying ownership completeness.
    systems <- collapse::join(
        ac_systems,
        air_handlers,
        on = "ac_system_id",
        how = "full",
        multiple = TRUE,
        verbose = 0L
    )
    if (anyNA(systems$ac_system_type) || anyNA(systems$ahu_id)) {
        abort(
            "AC_SYS and AHU contain an unresolved ownership relation.",
            class = "destep_unresolved_hvac_system_relation"
        )
    }

    networks <- data.table::data.table(
        duct_network_id = as.integer(duct_networks[["ID"]]),
        topology_code = as.integer(duct_networks[["AHUType"]]),
        run_mode_code = as.integer(duct_networks[["RunMode"]]),
        constant_pressure_setpoint_pa = as.numeric(duct_networks[[
            "Constant_P_Point_value"
        ]]),
        filter_pressure_pa = as.numeric(duct_networks[["Filter_P"]]),
        filter_rated_flow_m3_s = hvac__flow_m3_h_to_m3_s(duct_networks[[
            "Filter_G"
        ]]),
        cooling_coil_pressure_pa = as.numeric(duct_networks[["Coil_P"]]),
        cooling_coil_rated_flow_m3_s = hvac__flow_m3_h_to_m3_s(duct_networks[[
            "Coil_G"
        ]]),
        reheater_pressure_pa = as.numeric(duct_networks[["Reheater_P"]]),
        reheater_rated_flow_m3_s = hvac__flow_m3_h_to_m3_s(duct_networks[[
            "Reheater_G"
        ]]),
        spray_room_pressure_pa = as.numeric(duct_networks[["SprayRoom_P"]]),
        spray_room_rated_flow_m3_s = hvac__flow_m3_h_to_m3_s(duct_networks[[
            "SprayRoom_G"
        ]]),
        heat_recovery_pressure_pa = as.numeric(duct_networks[[
            "RecoverHeat_P"
        ]]),
        heat_recovery_rated_flow_m3_s = hvac__flow_m3_h_to_m3_s(duct_networks[[
            "RecoverHeat_G"
        ]]),
        supply_muffler_loss_coefficient = as.numeric(duct_networks[[
            "S_Muffler_Ksai"
        ]]),
        supply_muffler_count = as.integer(duct_networks[["S_Muffler_Number"]]),
        supply_elbow_loss_coefficient = as.numeric(duct_networks[[
            "S_Elbow_Ksai"
        ]]),
        supply_elbow_count = as.integer(duct_networks[["S_Elbow_Number"]]),
        return_muffler_loss_coefficient = as.numeric(duct_networks[[
            "R_Muffler_Ksai"
        ]]),
        return_muffler_count = as.integer(duct_networks[["R_Muffler_Number"]]),
        return_elbow_loss_coefficient = as.numeric(duct_networks[[
            "R_Elbow_Ksai"
        ]]),
        return_elbow_count = as.integer(duct_networks[["R_Elbow_Number"]]),
        fresh_muffler_loss_coefficient = as.numeric(duct_networks[[
            "F_Muffler_Ksai"
        ]]),
        fresh_muffler_count = as.integer(duct_networks[["F_Muffler_Number"]]),
        fresh_elbow_loss_coefficient = as.numeric(duct_networks[[
            "F_Elbow_Ksai"
        ]]),
        fresh_elbow_count = as.integer(duct_networks[["F_Elbow_Number"]]),
        exhaust_muffler_loss_coefficient = as.numeric(duct_networks[[
            "E_Muffler_Ksai"
        ]]),
        exhaust_muffler_count = as.integer(duct_networks[["E_Muffler_Number"]]),
        exhaust_elbow_loss_coefficient = as.numeric(duct_networks[[
            "E_Elbow_Ksai"
        ]]),
        exhaust_elbow_count = as.integer(duct_networks[["E_Elbow_Number"]]),
        supply_fan_id = as.integer(duct_networks[["S_FAN"]]),
        return_fan_id = as.integer(duct_networks[["R_FAN"]]),
        fresh_fan_id = as.integer(duct_networks[["F_FAN"]]),
        exhaust_fan_id = as.integer(duct_networks[["E_FAN"]]),
        fresh_duct_height_m = hvac__length_mm_to_m(duct_networks[[
            "Fresh_Duct_H"
        ]]),
        fresh_duct_width_m = hvac__length_mm_to_m(duct_networks[[
            "Fresh_Duct_W"
        ]]),
        fresh_duct_length_m = hvac__length_mm_to_m(duct_networks[[
            "Fresh_Duct_L"
        ]]),
        exhaust_duct_height_m = hvac__length_mm_to_m(duct_networks[[
            "Exhaust_Duct_H"
        ]]),
        exhaust_duct_width_m = hvac__length_mm_to_m(duct_networks[[
            "Exhaust_Duct_W"
        ]]),
        exhaust_duct_length_m = hvac__length_mm_to_m(duct_networks[[
            "Exhaust_Duct_L"
        ]])
    )
    referenced_networks <- unique(systems$duct_network_id[
        !is.na(systems$duct_network_id) & systems$duct_network_id > 0L
    ])
    missing_networks <- setdiff(referenced_networks, networks$duct_network_id)
    if (length(missing_networks)) {
        abort(
            paste0(
                "AHU.AHURES references missing DUCTNET IDs: ",
                fmt_integer_sample(missing_networks),
                "."
            ),
            class = "destep_unresolved_hvac_duct_network"
        )
    }
    networks <- networks[networks$duct_network_id %in% referenced_networks]
    data.table::setorderv(networks, "duct_network_id")

    fan_links <- data.table::melt(
        data.table::data.table(
            duct_network_id = networks$duct_network_id,
            supply = networks$supply_fan_id,
            return = networks$return_fan_id,
            fresh = networks$fresh_fan_id,
            exhaust = networks$exhaust_fan_id
        ),
        id.vars = "duct_network_id",
        variable.name = "fan_role",
        value.name = "fan_id",
        variable.factor = FALSE
    )
    fan_ids <- as.integer(fan_links$fan_id)
    data.table::set(fan_links, NULL, "fan_id", fan_ids)
    data.table::set(
        fan_links,
        NULL,
        "resolution_status",
        data.table::fcase(
            fan_ids == 0L              ,
            "automatic"                ,
            fan_ids == 1L              ,
            "custom_unresolved"        ,
            fan_ids %in% model_fans$ID ,
            "model_record"             ,
            default = "external_unresolved"
        )
    )
    data.table::setorderv(fan_links, c("duct_network_id", "fan_role"))

    resolved_fan_ids <- unique(fan_links$fan_id[
        fan_links$resolution_status == "model_record"
    ])
    selected_fans <- model_fans[model_fans$ID %in% resolved_fan_ids]
    fans <- data.table::data.table(
        fan_id = as.integer(selected_fans[["ID"]]),
        rated_flow_m3_s = hvac__flow_m3_h_to_m3_s(selected_fans[["FLOWRATE"]]),
        pressure_rise_pa = as.numeric(selected_fans[["PRESSURE"]]),
        rated_efficiency = as.numeric(selected_fans[["EFFICIENCY"]]),
        pressure_curve_id = as.integer(selected_fans[["CURVE_PF"]]),
        efficiency_curve_id = as.integer(selected_fans[["CURVE_EF"]])
    )
    if (any(fans$rated_efficiency <= 0 | fans$rated_efficiency > 1)) {
        abort(
            "FAN.EFFICIENCY must be greater than zero and no greater than one.",
            class = "destep_invalid_hvac_fan_efficiency"
        )
    }
    data.table::setorderv(fans, "fan_id")

    referenced_curve_ids <- unique(c(
        fans$pressure_curve_id,
        fans$efficiency_curve_id
    ))
    referenced_curve_ids <- referenced_curve_ids[
        !is.na(referenced_curve_ids) & referenced_curve_ids > 0L
    ]
    missing_curves <- setdiff(referenced_curve_ids, model_curves$LIB_CURVE_ID)
    if (length(missing_curves)) {
        abort(
            paste0(
                "FAN references missing LIB_CURVE IDs: ",
                fmt_integer_sample(missing_curves),
                "."
            ),
            class = "destep_unresolved_hvac_fan_curve"
        )
    }
    selected_curves <- model_curves[
        model_curves$LIB_CURVE_ID %in% referenced_curve_ids
    ]
    curves <- data.table::data.table(
        curve_id = as.integer(selected_curves[["LIB_CURVE_ID"]]),
        curve_type = as.integer(selected_curves[["TYPE"]]),
        curve_name = as.character(selected_curves[["NAME"]]),
        coefficient_count = as.integer(selected_curves[["COUNT"]]),
        coefficient_a = as.numeric(selected_curves[["A"]]),
        coefficient_b = as.numeric(selected_curves[["B"]]),
        coefficient_c = as.numeric(selected_curves[["C"]]),
        coefficient_d = as.numeric(selected_curves[["D"]]),
        coefficient_e = as.numeric(selected_curves[["E"]]),
        coefficient_f = as.numeric(selected_curves[["F"]]),
        coefficient_g = as.numeric(selected_curves[["G"]]),
        coefficient_h = as.numeric(selected_curves[["H"]]),
        coefficient_i = as.numeric(selected_curves[["I"]]),
        coefficient_j = as.numeric(selected_curves[["J"]]),
        coefficient_k = as.numeric(selected_curves[["K"]]),
        coefficient_l = as.numeric(selected_curves[["L"]])
    )
    if (any(curves$coefficient_count < 0L | curves$coefficient_count > 12L)) {
        abort(
            "LIB_CURVE.COUNT must be between zero and twelve.",
            class = "destep_invalid_hvac_fan_curve"
        )
    }
    data.table::setorderv(curves, "curve_id")

    selected_coil_ids <- unique(systems$cooling_coil_id[
        !is.na(systems$cooling_coil_id) & systems$cooling_coil_id > 0L
    ])
    missing_coils <- setdiff(selected_coil_ids, coil_products$ProductID)
    if (length(missing_coils)) {
        abort(
            paste0(
                "AHU.COOLING_COIL references missing equipment products: ",
                fmt_integer_sample(missing_coils),
                "."
            ),
            class = "destep_unresolved_hvac_cooling_coil"
        )
    }
    selected_coils <- coil_products[
        coil_products$ProductID %in% selected_coil_ids
    ]
    cooling_coils <- data.table::data.table(
        cooling_coil_id = as.integer(selected_coils[["ProductID"]]),
        device_id = as.integer(selected_coils[["DevID"]]),
        product_name = as.character(selected_coils[["ProductName"]]),
        row_count = as.integer(selected_coils[["RowNum"]]),
        rated_capacity_w = hvac__capacity_kw_to_w(selected_coils[["Load"]]),
        rated_air_flow_m3_s = hvac__flow_m3_h_to_m3_s(selected_coils[[
            "Air_volume"
        ]]),
        heat_transfer_area_per_row_m2 = as.numeric(selected_coils[["Fd"]]),
        face_area_m2 = as.numeric(selected_coils[["Fy"]]),
        water_flow_area_m2 = as.numeric(selected_coils[["Fw"]]),
        ep2_a = as.numeric(selected_coils[["Ep2_a"]]),
        ep2_b = as.numeric(selected_coils[["Ep2_b"]]),
        ep2_c = as.numeric(selected_coils[["Ep2_c"]]),
        ks_a = as.numeric(selected_coils[["Ks_a"]]),
        ks_b = as.numeric(selected_coils[["Ks_b"]]),
        ks_c = as.numeric(selected_coils[["Ks_c"]]),
        ks_d = as.numeric(selected_coils[["Ks_d"]]),
        ks_e = as.numeric(selected_coils[["Ks_e"]])
    )

    selected_specific <- coil_specific[
        coil_specific$DevID %in% selected_coil_ids
    ]
    specific <- data.table::data.table(
        cooling_coil_id = as.integer(selected_specific[["DevID"]]),
        specific_face_area_m2 = as.numeric(selected_specific[[
            "Facing area (m^2)"
        ]]),
        specific_transfer_area_per_row_m2 = as.numeric(selected_specific[[
            "Transfer area per row (m^2)"
        ]]),
        specific_water_flow_area_m2 = as.numeric(selected_specific[[
            "Pipe section area (m^2)"
        ]]),
        specific_row_count = as.integer(selected_specific[["Number of rows"]]),
        specific_ks_a = as.numeric(selected_specific[["Coef A"]]),
        specific_ks_d = as.numeric(selected_specific[["Coef B"]]),
        specific_ks_b = as.numeric(selected_specific[["Coef m"]]),
        specific_ks_e = as.numeric(selected_specific[["Coef n"]]),
        specific_ks_c = as.numeric(selected_specific[["Coef p"]])
    )
    missing_specific <- setdiff(selected_coil_ids, specific$cooling_coil_id)
    if (length(missing_specific)) {
        abort(
            paste0(
                "Esp1CCoil is missing products: ",
                fmt_integer_sample(missing_specific),
                "."
            ),
            class = "destep_unresolved_hvac_cooling_coil"
        )
    }
    specific_rows <- collapse::fmatch(
        cooling_coils$cooling_coil_id,
        specific$cooling_coil_id
    )
    tolerance <- 1e-5
    checks <- cbind(
        cooling_coils$row_count == specific$specific_row_count[specific_rows],
        abs(
            cooling_coils$face_area_m2 -
                specific$specific_face_area_m2[specific_rows]
        ) <=
            tolerance,
        abs(
            cooling_coils$heat_transfer_area_per_row_m2 -
                specific$specific_transfer_area_per_row_m2[specific_rows]
        ) <=
            tolerance,
        abs(
            cooling_coils$water_flow_area_m2 -
                specific$specific_water_flow_area_m2[specific_rows]
        ) <=
            tolerance,
        abs(cooling_coils$ks_a - specific$specific_ks_a[specific_rows]) <=
            tolerance,
        abs(cooling_coils$ks_b - specific$specific_ks_b[specific_rows]) <=
            tolerance,
        abs(cooling_coils$ks_c - specific$specific_ks_c[specific_rows]) <=
            tolerance,
        abs(cooling_coils$ks_d - specific$specific_ks_d[specific_rows]) <=
            tolerance,
        abs(cooling_coils$ks_e - specific$specific_ks_e[specific_rows]) <=
            tolerance
    )
    if (anyNA(checks) || !all(checks)) {
        abort(
            "_Coil_Cooling and Esp1CCoil contain inconsistent product parameters.",
            class = "destep_inconsistent_hvac_cooling_coil"
        )
    }
    data.table::set(
        cooling_coils,
        NULL,
        "specific_parameters_match",
        rep(TRUE, nrow(cooling_coils))
    )
    data.table::setorderv(cooling_coils, "cooling_coil_id")

    ahu_flow_m3_s <- hvac__flow_m3_h_to_m3_s(systems$ahu_rated_air_flow_m3_h)
    data.table::set(systems, NULL, "ahu_rated_air_flow_m3_s", ahu_flow_m3_s)
    coil_rows <- collapse::fmatch(
        systems$cooling_coil_id,
        cooling_coils$cooling_coil_id
    )
    coil_flow_m3_s <- cooling_coils$rated_air_flow_m3_s[coil_rows]
    data.table::set(
        systems,
        NULL,
        "selected_coil_rated_air_flow_m3_s",
        coil_flow_m3_s
    )
    data.table::set(
        systems,
        NULL,
        "cooling_coil_air_flow_matches",
        !is.na(coil_flow_m3_s) &
            abs(ahu_flow_m3_s - coil_flow_m3_s) <= tolerance
    )
    if (any(!systems$cooling_coil_air_flow_matches)) {
        warn(
            paste0(
                "AHU.FAN does not match the selected cooling-coil rated air ",
                "flow for AHU IDs: ",
                fmt_integer_sample(
                    systems$ahu_id[!systems$cooling_coil_air_flow_matches]
                ),
                "."
            ),
            class = "destep_inconsistent_hvac_coil_airflow"
        )
    }
    data.table::setorderv(systems, c("ac_system_id", "ahu_id"))

    list(
        systems = systems,
        networks = networks,
        fan_links = fan_links,
        fans = fans,
        curves = curves,
        cooling_coils = cooling_coils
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
    root <- DBI::dbGetQuery(
        dest,
        "SELECT EXT_PROPERTY FROM AC_SYS WHERE AC_SYS_ID=?",
        params = list(system_id)
    )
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

# Extended properties store schedule IDs in DATA_LONG, outside the generic
# schedule-column scan. Resolve only the selected systems' reachable bounds.
hvac__supply_rh_schedule_ids <- function(dest, system_ids) {
    unique(as.integer(unlist(
        lapply(system_ids, function(id) {
            vapply(
                c("AC_SYS_MINF_SCH", "AC_SYS_MAXF_SCH"),
                function(name) {
                    hvac__system_property(dest, id, name)
                },
                integer(1L)
            )
        }),
        use.names = FALSE
    )))
}

# Collect all SCHEDULE_YEAR IDs stored inside AHU and AC_SYS EXT_PROPERTY
# chains (water temperatures and supply-RH bounds) that the generic
# schedule-column scan cannot observe directly.
hvac__required_schedule_ids <- function(dest, system_ids = NULL) {
    checkmate::assert_class(dest, "DBIConnection")
    if (is.null(system_ids)) {
        inventory <- hvac__source_inventory(dest)
        system_ids <- inventory$systems$AC_SYS_ID
    }
    if (!length(system_ids)) {
        return(integer())
    }
    checkmate::assert_integerish(
        system_ids,
        any.missing = FALSE,
        unique = TRUE
    )
    system_ids <- as.integer(system_ids)
    hvac__assert_source_table(
        dest,
        "AHU",
        c("AHU_ID", "OF_AC_SYS"),
        "The DeST model",
        allow_empty = TRUE
    )
    handlers <- DBI::dbGetQuery(dest, "SELECT AHU_ID, OF_AC_SYS FROM AHU")
    ahu_ids <- as.integer(handlers$AHU_ID[handlers$OF_AC_SYS %in% system_ids])
    properties <- hvac__read_ahu_properties(dest, ahu_ids)
    water_ids <- collapse::na_rm(properties$schedule_id)
    water_ids <- water_ids[water_ids > 0L]
    supply_rh_ids <- hvac__supply_rh_schedule_ids(dest, system_ids)
    supply_rh_ids <- supply_rh_ids[!is.na(supply_rh_ids) & supply_rh_ids > 0L]
    unique(as.integer(c(water_ids, supply_rh_ids)))
}
