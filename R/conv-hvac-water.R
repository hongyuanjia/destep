# Resolve operational water temperatures from linked AHU properties, not from
# catalogue design temperatures or the legacy AC_SYS.WATER_TYPE column.
hvac__water_boundary_source <- function(dest, ahu_id) {
    handler <- DBI::dbGetQuery(
        dest,
        "SELECT COOLING_COIL, REHEAT_TYPE FROM AHU WHERE AHU_ID=?",
        params = list(ahu_id)
    )
    if (
        nrow(handler) != 1L ||
            is.na(handler$COOLING_COIL) ||
            handler$COOLING_COIL <= 0L
    ) {
        abort(
            "A selected source water coil is required; an absent coil cannot be synthesized.",
            class = "destep_unsupported_hvac_water_coil"
        )
    }
    hvac__assert_no_central_reheat(handler$REHEAT_TYPE[[1L]])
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
    if (
        anyDuplicated(schedules$SCHEDULE_ID) ||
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

# Generate only water-loop scaffolding, with temporary district objects that
# ExpandObjects can wire without fabricating a chiller, boiler or tower.
hvac__add_boundary_plants <- function(model, options) {
    model$add(
        `HVACTemplate:Plant:ChilledWaterLoop` = list(
            name = hvac__plant_loop_name("cooling", expanded = FALSE),
            pump_control_type = "Intermittent",
            chilled_water_design_setpoint = options$chilled_water_design_setpoint_c,
            chilled_water_pump_configuration = "ConstantPrimaryNoSecondary",
            primary_chilled_water_pump_rated_head = 0,
            chilled_water_setpoint_reset_type = "None"
        ),
        `HVACTemplate:Plant:Chiller` = list(
            name = "DeST Water Cooling Boundary",
            chiller_type = "DistrictChilledWater",
            capacity = "autosize",
            # Required by the template IDD but explicitly ignored for district
            # cooling. This temporary field never enters the emitted model.
            nominal_cop = 1
        ),
        `HVACTemplate:Plant:HotWaterLoop` = list(
            name = hvac__plant_loop_name("heating", expanded = FALSE),
            pump_control_type = "Intermittent",
            hot_water_design_setpoint = options$hot_water_design_setpoint_c,
            hot_water_pump_configuration = "ConstantFlow",
            hot_water_pump_rated_head = 0,
            hot_water_setpoint_reset_type = "None"
        ),
        `HVACTemplate:Plant:Boiler` = list(
            name = "DeST Water Heating Boundary",
            boiler_type = "DistrictHotWater",
            capacity = "autosize"
        )
    )
    invisible(model)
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

# Replace temporary district objects while retaining their branch nodes and
# equipment-list ownership. Native scheduled source temperature is independent
# of loop demand; no district-energy meters or fictitious COP remain.
hvac__replace_boundary_plants <- function(model, water) {
    for (index in seq_len(nrow(water))) {
        cold <- water$role[[index]] == "cooling"
        class <- if (cold) "DistrictCooling" else "DistrictHeating"
        objects <- model$to_table(
            class = class,
            wide = TRUE
        )
        checkmate::assert_data_table(objects, nrows = 1L)
        name <- objects$Name[[1L]]
        inlet <- objects$`Chilled Water Inlet Node Name`[[1L]]
        outlet <- objects$`Chilled Water Outlet Node Name`[[1L]]
        if (!cold) {
            inlet <- objects$`Hot Water Inlet Node Name`[[1L]]
            outlet <- objects$`Hot Water Outlet Node Name`[[1L]]
        }
        suppressMessages(model$del(objects$id, .force = TRUE))
        model$add(
            `PlantComponent:TemperatureSource` = list(
                name = name,
                inlet_node = inlet,
                outlet_node = outlet,
                design_volume_flow_rate = "autosize",
                temperature_specification_type = "Scheduled",
                source_temperature_schedule_name = water$schedule_name[[index]]
            )
        )
        # Update every typed equipment reference, not just the visible branch.
        references <- model$to_table(class = c("Branch", "PlantEquipmentList"))
        # Evaluate outside data.table's column scope: its `class` column must
        # not shadow the local equipment class being replaced.
        positions <- which(!is.na(references$value) & references$value == class)
        refs <- references[positions]
        for (row in seq_len(nrow(refs))) {
            do.call(
                model$object(refs$id[[row]])$set,
                stats::setNames(
                    list("PlantComponent:TemperatureSource"),
                    refs$field[[row]]
                )
            )
        }
        loop_name <- hvac__plant_loop_name(water$role[[index]], expanded = TRUE)
        loop <- model$object(loop_name)
        # Two-pipe schedules can deliver cold water to either equivalent
        # stage. The template's 10 C heating-loop floor must not clip them.
        loop$set(
            minimum_loop_temperature = 0.1,
            maximum_loop_temperature = 99.9
        )
        manager_name <- hvac__plant_temp_manager_name(water$role[[index]])
        model$object(manager_name)$set(
            schedule_name = water$schedule_name[[index]]
        )
    }
    invisible(model)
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

# Native coil and plant availability must agree: a cooling controller cannot
# operate a water coil carrying hot water. Shared loops also require identical
# phase schedules across their AHUs. Apply this after template refinement so
# generated schedules and component references cannot be overwritten.
hvac__apply_water_phase <- function(model, sources) {
    phases <- lapply(sources, `[[`, "water_phase")
    if (all(vapply(phases, is.null, logical(1L)))) {
        return(invisible(model))
    }
    if (!all(vapply(phases, identical, logical(1L), phases[[1L]]))) {
        abort(
            "Shared water loops require identical two-pipe stage availability across AHUs.",
            class = "destep_unsupported_hvac_water_loop_mapping"
        )
    }
    # Two fixed roles and a small number of systems are component I/O, not
    # elementwise schedule processing; hourly classification was vectorized.
    for (role in c("cooling", "heating")) {
        label <- if (role == "cooling") "Cooling" else "Heating"
        name <- paste("DeST Two Pipe", label, "Availability")
        values <- schedule__compact_values(phases[[1L]][[role]], name, "")
        # Load extensible fields in one batch. Per-field IDD queries grow with
        # every hourly change and dominate conversion for irregular schedules.
        model$load(data.table::data.table(
            id = 1L,
            class = "Schedule:Compact",
            index = seq_along(values),
            value = values
        ))
        manager <- paste(name, "Manager")
        model$add(
            `AvailabilityManager:Scheduled` = list(
                name = manager,
                schedule_name = name
            ),
            `AvailabilityManagerAssignmentList` = list(
                name = paste(manager, "List"),
                availability_manager_1_object_type = "AvailabilityManager:Scheduled",
                availability_manager_1_name = manager
            )
        )
        loop <- hvac__plant_loop_name(role, expanded = TRUE)
        model$object(loop)$set(
            availability_manager_list_name = paste(manager, "List")
        )
        for (source in sources) {
            coil <- hvac__component_name(
                hvac__system_name(source$system_id),
                paste(label, "Coil")
            )
            model$object(coil)$set(availability_schedule_name = name)
        }
        model$object(name)$comment(
            paste(
                "Derived from source two-pipe water and supply-air temperature bounds;",
                "native equivalent-stage availability, not inferred seasonal control."
            ),
            append = TRUE
        )
    }
    invisible(model)
}
