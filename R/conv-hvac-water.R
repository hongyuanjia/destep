# Resolve operational water temperatures from linked AHU properties, not from
# catalogue design temperatures or the legacy AC_SYS.WATER_TYPE column.
hvac__water_boundary_source <- function(dest, ahu_id) {
    handlers <- hvac__read_table(dest, "AHU")
    checkmate::assert_names(
        names(handlers),
        must.include = c("AHU_ID", "COOLING_COIL", "REHEAT_TYPE")
    )
    handler_rows <- if (length(ahu_id) == 1L && !is.na(ahu_id)) {
        collapse::whichv(handlers$AHU_ID, ahu_id)
    } else {
        integer()
    }
    if (
        length(handler_rows) != 1L ||
            is.na(handlers$COOLING_COIL[[handler_rows]]) ||
            handlers$COOLING_COIL[[handler_rows]] <= 0L
    ) {
        abort(
            "A selected source water coil is required; an absent coil cannot be synthesized.",
            class = "destep_unsupported_hvac_water_coil"
        )
    }
    hvac__assert_no_central_reheat(handlers$REHEAT_TYPE[[handler_rows]])
    properties <- hvac__read_ahu_properties(dest, ahu_id)
    water_type <- properties$data_long[properties$name == "AHU_WATER_TYPE"]
    valid_water_types <- unlist(DEST_AHU_WATER_TYPE, use.names = FALSE)
    if (length(water_type) != 1L || !water_type %in% valid_water_types) {
        abort(
            "AHU water type must resolve to two-pipe (1) or four-pipe (2).",
            class = "destep_unresolved_hvac_water_boundary"
        )
    }
    keys <- if (water_type == DEST_AHU_WATER_TYPE$two_pipe) {
        rep("AHU_TWO_PIPE_WATER_SCH", 2L)
    } else {
        c("AHU_FOUR_PIPE_COLD_WATER_SCH", "AHU_FOUR_PIPE_HOT_WATER_SCH")
    }
    schedule_ids <- vapply(
        keys,
        function(key) {
            ids <- properties$schedule_id[properties$name == key]
            if (length(ids) != 1L || is.na(ids) || ids < 1L) {
                abort(
                    paste("Cannot resolve source water schedule", key),
                    class = "destep_unresolved_hvac_water_boundary"
                )
            }
            as.integer(ids)
        },
        integer(1L),
        USE.NAMES = FALSE
    )
    unique_ids <- unique(schedule_ids)
    schedule_index <- schedule_store__index(dest)
    schedules <- schedule_index[schedule_index$SCHEDULE_ID %in% unique_ids]
    if (
        collapse::any_duplicated(schedules$SCHEDULE_ID) ||
            length(setdiff(unique_ids, schedules$SCHEDULE_ID)) > 0L
    ) {
        abort(
            paste(
                "Invalid annual source water schedule",
                paste(
                    setdiff(unique_ids, schedules$SCHEDULE_ID),
                    collapse = ", "
                )
            ),
            class = "destep_unresolved_hvac_water_boundary"
        )
    }
    decoded <- tryCatch(
        schedule_store__read_values(
            dest,
            unique_ids,
            context = "water temperature"
        ),
        error = function(err) {
            msg <- conditionMessage(err)
            if (grepl("finite hourly values", msg, fixed = TRUE)) {
                abort(
                    paste0(
                        "Invalid annual source water schedule (missing or non-finite values): ",
                        msg
                    ),
                    class = "destep_unresolved_hvac_water_boundary"
                )
            }
            abort(
                paste0("Invalid annual source water schedule: ", msg),
                class = "destep_unresolved_hvac_water_boundary"
            )
        }
    )
    name_rows <- collapse::fmatch(schedule_ids, schedules$SCHEDULE_ID)
    selected <- lapply(seq_along(schedule_ids), function(i) {
        id <- schedule_ids[[i]]
        values <- decoded[[as.character(id)]]
        checkmate::assert_numeric(
            values,
            len = DEST_HOURS_PER_YEAR,
            finite = TRUE,
            any.missing = FALSE,
            lower = 0.1,
            upper = 99.9,
            .var.name = paste("water temperature", id)
        )
        bounds <- collapse::frange(values, na.rm = FALSE)
        list(
            schedule_id = id,
            schedule_name = schedules$NAME[[name_rows[[i]]]],
            minimum_c = bounds[[1L]],
            maximum_c = bounds[[2L]]
        )
    })
    data.table::data.table(
        ahu_id = ahu_id,
        water_type = as.integer(water_type),
        role = c("cooling", "heating"),
        schedule_id = vapply(selected, `[[`, integer(1L), "schedule_id"),
        schedule_name = vapply(selected, `[[`, character(1L), "schedule_name"),
        minimum_c = vapply(selected, `[[`, numeric(1L), "minimum_c"),
        maximum_c = vapply(selected, `[[`, numeric(1L), "maximum_c")
    )
}

# Preserve boundary provenance and target assumptions when a saved IDF loses
# its R audit attributes. Water-source heat is thermal boundary exchange, not
# purchased heat or equipment electricity.
hvac__water_comments <- function(water, effective) {
    if (is.null(water) || !nrow(water)) {
        return(character())
    }
    c(
        "destep water coil: equivalent native cooling/heating stages; target autosizing is approximate, not DeST coil performance",
        "destep water plant: scheduled temperature boundary; no inferred chiller/boiler/tower or associated electricity/fuel",
        if (any(water$water_type == DEST_AHU_WATER_TYPE$two_pipe)) {
            "destep two-pipe stages: native coil and loop availability derived from water strictly outside source supply-air bounds; no inferred calendar season"
        },
        sprintf(
            "destep AHU %s %s water: source SCHEDULE_YEAR ID=%s; range=%g..%g C",
            water$ahu_id,
            water$role,
            water$schedule_id,
            water$minimum_c,
            water$maximum_c
        ),
        unlist(
            lapply(effective, function(item) {
                fields <- names(item$options)
                selected <- which(vapply(
                    item$options,
                    function(value) is.atomic(value) && length(value) == 1L,
                    logical(1L)
                ))
                sprintf(
                    "destep AC_SYS %s %s=%s; origin=%s",
                    item$system_id,
                    fields[selected],
                    vapply(item$options[selected], as.character, character(1L)),
                    item$origins[selected]
                )
            }),
            use.names = FALSE
        )
    )
}

# Classify two-pipe operating water only when its temperature is outside the
# source supply-air interval. In that subset, the cooling/heating role is
# unambiguous without a season threshold or a DeST control algorithm. Water
# inside the interval needs a different verified equivalent representation.
hvac__two_pipe_phase <- function(dest, system_id, water) {
    if (water$water_type[[1L]] != DEST_AHU_WATER_TYPE$two_pipe) {
        return(NULL)
    }
    supply <- hvac__read_supply_temp_schedules(dest, system_id)
    water_id <- water$schedule_id[[1L]]
    water_values <- schedule_store__read_values(
        dest,
        water_id,
        context = "two-pipe water"
    )[[as.character(water_id)]]
    checkmate::assert_numeric(
        water_values,
        len = DEST_HOURS_PER_YEAR,
        finite = TRUE,
        any.missing = FALSE
    )
    cold <- water_values < supply$min_values
    hot <- water_values > supply$max_values
    if (any(supply$min_values > supply$max_values) || any(cold == hot)) {
        abort(
            sprintf(
                paste(
                    "AC_SYS %s two-pipe water must be strictly below the source minimum",
                    "or above the source maximum supply-air temperature at every hour.",
                    "Intermediate/equal water temperatures need a verified coil-control mapping."
                ),
                system_id
            ),
            class = "destep_unsupported_hvac_water_changeover"
        )
    }
    list(cooling = as.integer(cold), heating = as.integer(hot))
}

# Pre-compute shared two-pipe availability schedules and managers as deferred
# long-table record fragments (or one batched conv__compile_records() pass when
# compile = TRUE) before assembling air loops and plant loops, so coils and
# PlantLoops bind their final availability references at birth without post-hoc
# model$object()$set() patching.
hvac__two_pipe_availability <- function(model, sources, compile = TRUE) {
    checkmate::assert_flag(compile)
    phases <- lapply(sources, `[[`, "water_phase")
    if (all(vapply(phases, is.null, logical(1L)))) {
        return(list(
            active = FALSE,
            coil_schedule = list(cooling = NULL, heating = NULL),
            loop_manager_list = list(cooling = NULL, heating = NULL),
            objects = NULL,
            records = NULL
        ))
    }
    if (!all(vapply(phases, identical, logical(1L), phases[[1L]]))) {
        abort(
            "Shared water loops require identical two-pipe stage availability across AHUs.",
            class = "destep_unsupported_hvac_water_loop_mapping"
        )
    }

    sched_names <- c(
        "DeST Two Pipe Cooling Availability",
        "DeST Two Pipe Heating Availability"
    )
    mgr_names <- paste(sched_names, "Manager")
    list_names <- paste(mgr_names, "List")

    # Emit both Schedule:Compact objects with (id, class)-keyed comments and
    # both availability-manager classes as unified deferred record fragments so
    # callers can join one single batched conv__load() pass.
    fields <- list(
        schedule__compact_values(
            phases[[1L]]$cooling,
            sched_names[[1L]],
            ""
        ),
        schedule__compact_values(
            phases[[1L]]$heating,
            sched_names[[2L]],
            ""
        )
    )
    phase_comment <- paste(
        "Derived from source two-pipe water and supply-air temperature bounds;",
        "native equivalent-stage availability, not inferred seasonal control."
    )
    sched_bundle <- list(
        records = data.table::data.table(
            id = rep(seq_along(fields), lengths(fields)),
            class = "Schedule:Compact",
            index = sequence(lengths(fields)),
            value = unlist(fields, use.names = FALSE)
        ),
        comments = data.table::data.table(
            id = seq_along(fields),
            class = "Schedule:Compact",
            comment = rep(list(phase_comment), length(fields))
        )
    )

    mgr_records <- conv__records_from_specs(
        model,
        list(
            "AvailabilityManager:Scheduled" = list(
                name = mgr_names,
                schedule_name = sched_names
            ),
            "AvailabilityManagerAssignmentList" = list(
                name = list_names,
                availability_manager_1_object_type = "AvailabilityManager:Scheduled",
                availability_manager_1_name = mgr_names
            )
        )
    )

    record_entries <- list(sched_bundle, mgr_records)
    objects <- if (isTRUE(compile)) {
        conv__compile_records(model, record_entries)
    } else {
        NULL
    }

    list(
        active = TRUE,
        coil_schedule = list(
            cooling = sched_names[[1L]],
            heating = sched_names[[2L]]
        ),
        loop_manager_list = list(
            cooling = list_names[[1L]],
            heating = list_names[[2L]]
        ),
        objects = objects,
        records = if (isTRUE(compile)) NULL else record_entries
    )
}
