# Format the stable ASCII EnergyPlus air-loop name for a DeST AC_SYS ID.
hvac__system_name <- function(system_id) {
    paste0("DeST AC_SYS ", system_id)
}

# Format an air-loop component or node name belonging to one EnergyPlus system.
hvac__component_name <- function(system_name, role) {
    paste(system_name, role)
}

# Format template or ExpandObjects-expanded plant loop names for the shared
# cooling/heating water boundary loops.
hvac__plant_loop_name <- function(
    role = c("cooling", "heating"),
    expanded = TRUE
) {
    role <- match.arg(role)
    base <- if (role == "cooling") {
        "DeST Chilled Water Loop"
    } else {
        "DeST Hot Water Loop"
    }
    if (!expanded) {
        return(base)
    }
    suffix <- if (role == "cooling") {
        "Chilled Water Loop"
    } else {
        "Hot Water Loop"
    }
    paste(base, suffix)
}

# Format the ExpandObjects setpoint manager name for a boundary water loop.
hvac__plant_temp_manager_name <- function(role = c("cooling", "heating")) {
    role <- match.arg(role)
    paste(
        hvac__plant_loop_name(role, expanded = FALSE),
        if (role == "cooling") "ChW Temp Manager" else "HW Temp Manager"
    )
}

# Extract the 1-row system-level source table from a canonical HVAC descriptor
# (shared uniformly across single-zone CAV and multizone CAV/VAV).
hvac__descriptor_system <- function(descriptor) {
    checkmate::assert_list(descriptor, names = "unique")
    checkmate::assert_data_table(descriptor$system, nrows = 1L)
    descriptor$system
}

# Extract the zone-level source table (1 row for single-zone CAV, n rows for
# multizone CAV/VAV) from a canonical HVAC descriptor.
hvac__descriptor_zones <- function(descriptor) {
    checkmate::assert_list(descriptor, names = "unique")
    checkmate::assert_data_table(descriptor$zones, min.rows = 1L)
    descriptor$zones
}

# Extract the character vector of EnergyPlus zone names owned by a descriptor.
hvac__descriptor_zone_names <- function(descriptor) {
    hvac__descriptor_zones(descriptor)$zone_name
}

# Read Zone object ids and names directly without expanding all Zone fields
# into a wide table on every HVAC system pass.
hvac__zone_lookup <- function(model) {
    ids <- model$object_id(class = "Zone", simplify = TRUE)
    list(
        id = as.integer(unname(ids)),
        name = as.character(unname(model$object_name(
            class = "Zone",
            simplify = TRUE
        )))
    )
}

# Resolve stable Zone object identifiers before 9.0.1 name normalization.
hvac__zone_object_ids <- function(model, zone_names, zones = NULL) {
    checkmate::assert_class(model, "Idf")
    checkmate::assert_character(
        zone_names,
        min.len = 1L,
        min.chars = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    if (is.null(zones)) {
        zones <- hvac__zone_lookup(model)
    }
    zone_ids <- zones$id[collapse::fmatch(zone_names, zones$name)]
    checkmate::assert_integerish(
        zone_ids,
        len = length(zone_names),
        lower = 1L,
        any.missing = FALSE,
        unique = TRUE,
        .var.name = "physical-HVAC Zone object identifiers"
    )
    as.integer(zone_ids)
}

# Refresh zone names on a canonical HVAC system descriptor after the
# model-wide ASCII normalization pass.
hvac__refresh_system_zone_names <- function(
    model,
    descriptor,
    zone_ids,
    zones = NULL
) {
    checkmate::assert_class(model, "Idf")
    zone_table <- hvac__descriptor_zones(descriptor)
    checkmate::assert_integerish(
        zone_ids,
        len = nrow(zone_table),
        lower = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    if (is.null(zones)) {
        zones <- hvac__zone_lookup(model)
    }
    normalized_names <- zones$name[collapse::fmatch(zone_ids, zones$id)]
    checkmate::assert_character(
        normalized_names,
        len = length(zone_ids),
        min.chars = 1L,
        any.missing = FALSE,
        unique = TRUE,
        .var.name = "normalized physical-HVAC zone names"
    )
    data.table::set(zone_table, NULL, "zone_name", normalized_names)
    descriptor
}

# Look up ZoneHVAC:EquipmentConnections (and optionally EquipmentList and
# AirDistributionUnit terminal unwrapping) aligned 1-to-1 with zone_names.
hvac__zone_equipment_lookup <- function(
    model,
    zone_names,
    include_equipment_list = FALSE,
    unwrap_adu = FALSE
) {
    checkmate::assert_class(model, "Idf")
    checkmate::assert_character(
        zone_names,
        min.len = 1L,
        min.chars = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    n_zones <- length(zone_names)
    connections <- model$to_table(
        class = "ZoneHVAC:EquipmentConnections",
        wide = TRUE
    )
    selected <- connections[connections[["Zone Name"]] %in% zone_names]
    checkmate::assert_data_table(
        selected,
        nrows = n_zones,
        .var.name = "zone equipment connections"
    )
    conn_rows <- collapse::fmatch(zone_names, selected[["Zone Name"]])
    checkmate::assert_integerish(
        conn_rows,
        len = n_zones,
        lower = 1L,
        any.missing = FALSE,
        unique = TRUE,
        .var.name = "zone equipment connections"
    )
    lookup <- data.table::data.table(
        zone_name = zone_names,
        connection_id = selected$id[conn_rows],
        zone_air_node_name = selected[["Zone Air Node Name"]][conn_rows],
        equipment_list_name = selected[[
            "Zone Conditioning Equipment List Name"
        ]][conn_rows]
    )
    if (include_equipment_list || unwrap_adu) {
        equipment_lists <- model$to_table(
            class = "ZoneHVAC:EquipmentList",
            wide = TRUE
        )
        selected_lists <- equipment_lists[
            equipment_lists[["Name"]] %in% lookup$equipment_list_name
        ]
        checkmate::assert_data_table(
            selected_lists,
            nrows = n_zones,
            .var.name = "zone equipment lists"
        )
        list_rows <- collapse::fmatch(
            lookup$equipment_list_name,
            selected_lists[["Name"]]
        )
        checkmate::assert_integerish(
            list_rows,
            len = n_zones,
            lower = 1L,
            any.missing = FALSE,
            unique = TRUE,
            .var.name = "zone equipment lists"
        )
        data.table::set(
            lookup,
            NULL,
            "equipment_list_id",
            selected_lists$id[list_rows]
        )
        data.table::set(
            lookup,
            NULL,
            "equipment_1_type",
            selected_lists[["Zone Equipment 1 Object Type"]][list_rows]
        )
        data.table::set(
            lookup,
            NULL,
            "equipment_1_name",
            selected_lists[["Zone Equipment 1 Name"]][list_rows]
        )
    }
    if (unwrap_adu) {
        is_adu <- lookup$equipment_1_type == "ZoneHVAC:AirDistributionUnit"
        adu_name <- data.table::fifelse(
            is_adu,
            lookup$equipment_1_name,
            NA_character_
        )
        terminal_type <- lookup$equipment_1_type
        terminal_name <- lookup$equipment_1_name
        if (any(is_adu)) {
            adus <- model$to_table(
                class = "ZoneHVAC:AirDistributionUnit",
                wide = TRUE
            )
            adu_rows <- collapse::fmatch(adu_name[is_adu], adus[["Name"]])
            checkmate::assert_integerish(
                adu_rows,
                len = sum(is_adu),
                lower = 1L,
                any.missing = FALSE,
                .var.name = "zone air distribution units"
            )
            terminal_type[is_adu] <- adus[[
                "Air Terminal Object Type"
            ]][adu_rows]
            terminal_name[is_adu] <- adus[["Air Terminal Name"]][adu_rows]
        }
        data.table::set(lookup, NULL, "is_adu", is_adu)
        data.table::set(lookup, NULL, "adu_name", adu_name)
        data.table::set(lookup, NULL, "terminal_type", terminal_type)
        data.table::set(lookup, NULL, "terminal_name", terminal_name)
    }
    lookup
}

# Add shared sizing and simulation-control template objects once across all
# air systems. Water-boundary plant loops are added separately by the caller
# so this graph-primitives module remains independent of water-loop logic.
hvac__add_common_template_objects <- function(model) {
    model$add(
        SimulationControl = list(
            do_zone_sizing_calculation = "Yes",
            do_system_sizing_calculation = "Yes",
            do_plant_sizing_calculation = "Yes",
            run_simulation_for_sizing_periods = "Yes",
            run_simulation_for_weather_file_run_periods = "Yes"
        ),
        `Sizing:Parameters` = list(
            heating_sizing_factor = 1,
            cooling_sizing_factor = 1,
            timesteps_in_averaging_window = 12L
        ),
        `SizingPeriod:WeatherFileDays` = list(
            name = "DeST Annual Sizing",
            begin_month = 1L,
            begin_day_of_month = 1L,
            end_month = 12L,
            end_day_of_month = 31L,
            day_of_week_for_start_day = "Monday",
            use_weather_file_daylight_saving_period = "No",
            use_weather_file_rain_and_snow_indicators = "No"
        )
    )
    invisible(model)
}

# Default production adapter for the template-expansion seam in hvac__convert().
# Runs the target-version EnergyPlus ExpandObjects binary via eplusr::ExpandObjects()
# (which handles platform executable suffixes and Energy+.ini cross-platform)
# and returns the expanded direct Idf detached from disk.
hvac__expand_templates <- function(model) {
    checkmate::assert_class(model, "Idf")
    version <- as.character(model$version())
    suppressMessages(eplusr::use_eplus(version))
    installation <- eplusr::eplus_config(version)

    working_directory <- tempfile("destep-hvac-expand-")
    dir.create(working_directory, recursive = TRUE, showWarnings = FALSE)
    on.exit(
        unlink(working_directory, recursive = TRUE, force = TRUE),
        add = TRUE
    )
    input_path <- file.path(working_directory, "in.idf")
    # Keep absolute Schedule:File dependencies in their user-owned directory;
    # copying them into this disposable expansion directory would lose them.
    model$save(input_path, overwrite = TRUE, copy_external = FALSE)
    expanded <- eplusr::ExpandObjects(
        model = input_path,
        output_dir = working_directory,
        output_prefix = "expanded",
        wait = TRUE,
        echo = FALSE,
        eplus = installation$dir
    )
    if (!identical(expanded$run$exit_status, 0L)) {
        stop(
            paste(
                "EnergyPlus ExpandObjects failed.",
                paste(expanded$run$stdout, collapse = "\n"),
                paste(expanded$run$stderr, collapse = "\n")
            ),
            call. = FALSE
        )
    }
    expanded_path <- expanded$file$expidf
    checkmate::assert_file_exists(expanded_path, access = "r")
    # Detach the returned model from the directory removed on function exit.
    # This also lets a later save/transition resolve external files correctly.
    conv__detach_temporary_path(eplusr::read_idf(expanded_path, idd = version))
}

# Read all populated (object_type, name, inlet_node, outlet_node) component
# slots on an EnergyPlus Branch object in slot order.
hvac__branch_slots <- function(branch) {
    tbl <- branch$to_table()
    # Branch fields: 1 = Name, 2 = Pressure Drop Curve Name; components start at
    # field 3 in 4-field extensible groups (Type, Name, Inlet, Outlet).
    comp <- tbl[tbl$index >= 3L, ]
    if (nrow(comp) == 0L) {
        return(data.table::data.table(
            slot = integer(),
            object_type = character(),
            name = character(),
            inlet_node = character(),
            outlet_node = character()
        ))
    }
    n_slots <- max(comp$index - 2L) %/% 4L
    if (n_slots == 0L) {
        return(data.table::data.table(
            slot = integer(),
            object_type = character(),
            name = character(),
            inlet_node = character(),
            outlet_node = character()
        ))
    }
    val_at <- function(idx) {
        pos <- match(idx, comp$index)
        out <- comp$value[pos]
        out[is.na(out)] <- ""
        out
    }
    slots <- seq_len(n_slots)
    base <- 3L + 4L * (slots - 1L)
    out <- data.table::data.table(
        slot = slots,
        object_type = val_at(base),
        name = val_at(base + 1L),
        inlet_node = val_at(base + 2L),
        outlet_node = val_at(base + 3L)
    )
    out[nzchar(out$object_type) | nzchar(out$name)]
}

# Locate the 1-based Branch component slot matching a component name.
hvac__branch_find_slot <- function(branch, component_name) {
    slots <- hvac__branch_slots(branch)
    hit <- which(slots$name == component_name)
    if (length(hit) != 1L) {
        abort(sprintf(
            "Expected exactly one Branch '%s' slot named '%s', found %i.",
            branch$name(),
            component_name,
            length(hit)
        ))
    }
    slots$slot[[hit]]
}

# Write a complete sequence of component slots back onto a Branch object in one
# atomic $set() call.
hvac__branch_write_slots <- function(branch, slots) {
    args <- list()
    for (i in seq_len(nrow(slots))) {
        args[[sprintf("component_%d_object_type", i)]] <- slots$object_type[[i]]
        args[[sprintf("component_%d_name", i)]] <- slots$name[[i]]
        args[[sprintf("component_%d_inlet_node_name", i)]] <- slots$inlet_node[[
            i
        ]]
        args[[sprintf(
            "component_%d_outlet_node_name",
            i
        )]] <- slots$outlet_node[[i]]
    }
    invisible(do.call(branch$set, args))
}

# Insert one component immediately before target_name on a Branch object,
# updating target_name's inlet node and shifting downstream slots dynamically.
hvac__branch_insert_before <- function(
    branch,
    target_name,
    object_type,
    name,
    inlet_node,
    outlet_node,
    target_inlet_node = outlet_node
) {
    slots <- hvac__branch_slots(branch)
    pos <- which(slots$name == target_name)
    if (length(pos) != 1L) {
        abort(sprintf(
            "Expected exactly one Branch '%s' slot named '%s', found %i.",
            branch$name(),
            target_name,
            length(pos)
        ))
    }
    data.table::set(slots, i = pos, j = "inlet_node", value = target_inlet_node)
    new_row <- data.table::data.table(
        slot = pos,
        object_type = object_type,
        name = name,
        inlet_node = inlet_node,
        outlet_node = outlet_node
    )
    before <- if (pos > 1L) slots[seq_len(pos - 1L)] else slots[0L]
    after <- slots[seq.int(pos, nrow(slots))]
    updated <- data.table::rbindlist(list(before, new_row, after))
    data.table::set(updated, NULL, "slot", seq_len(nrow(updated)))
    hvac__branch_write_slots(branch, updated)
}

# Replace invalid loop volume tokens emitted by the 9.0.1 template expander.
hvac__normalize_loop_volumes <- function(model) {
    specifications <- list(
        c("PlantLoop", "plant_loop_volume"),
        c("CondenserLoop", "condenser_loop_volume")
    )
    for (specification in specifications) {
        class_name <- specification[[1L]]
        field_name <- specification[[2L]]
        if (!class_name %in% model$class_name()) {
            next
        }

        object_ids <- unlist(
            model$object_id(class = class_name),
            use.names = FALSE
        )
        for (object_id in object_ids) {
            arguments <- stats::setNames(list("autocalculate"), field_name)
            invisible(do.call(model$object(object_id)$set, arguments))
        }
    }
    invisible(model)
}

# Configure the outdoor-air controller and add/wire balanced zone exhaust fans
# for one air system (shared across single-zone CAV and multizone CAV/VAV).
hvac__refine_oa_and_exhaust <- function(
    model,
    system_name,
    system_source,
    zone_names,
    exhaust_flows,
    availability,
    options,
    equipment_lookup,
    extra_updates = list()
) {
    # Set every source-backed economizer field explicitly after expansion.
    model$object(hvac__component_name(system_name, "OA Controller"))$set(
        minimum_outdoor_air_flow_rate = system_source$outdoor_air_flow_m3_s[[
            1L
        ]],
        maximum_outdoor_air_flow_rate = hvac__maximum_outdoor_air_flow(
            system_source
        ),
        economizer_control_type = system_source$economizer_type[[1L]],
        economizer_control_action_type = "ModulateFlow",
        lockout_type = "NoLockout",
        minimum_limit_type = "FixedMinimum"
    )
    n_zones <- length(zone_names)
    if (n_zones == 0L) {
        return(invisible(model))
    }
    exhaust_fan_names <- paste(zone_names, "Exhaust Fan")
    exhaust_node_names <- paste(zone_names, "Exhaust Node")
    exhaust_outlet_names <- paste(zone_names, "Exhaust Fan Outlet")
    exhaust_fans <- lapply(seq_len(n_zones), function(index) {
        list(
            name = exhaust_fan_names[[index]],
            availability_schedule_name = availability,
            fan_total_efficiency = options$zone_exhaust_fan_total_efficiency,
            pressure_rise = options$zone_exhaust_fan_pressure_rise_pa,
            maximum_flow_rate = exhaust_flows[[index]],
            air_inlet_node_name = exhaust_node_names[[index]],
            air_outlet_node_name = exhaust_outlet_names[[index]],
            end_use_subcategory = "General"
        )
    })
    do.call(
        model$add,
        stats::setNames(exhaust_fans, rep("Fan:ZoneExhaust", n_zones))
    )
    equipment_list_updates <- stats::setNames(
        lapply(seq_len(n_zones), function(index) {
            list(
                zone_equipment_2_object_type = "Fan:ZoneExhaust",
                zone_equipment_2_name = exhaust_fan_names[[index]],
                zone_equipment_2_cooling_sequence = 2,
                zone_equipment_2_heating_or_no_load_sequence = 2
            )
        }),
        paste0("..", equipment_lookup$equipment_list_id)
    )
    connection_updates <- stats::setNames(
        lapply(seq_len(n_zones), function(index) {
            list(
                zone_air_exhaust_node_or_nodelist_name = exhaust_node_names[[
                    index
                ]]
            )
        }),
        paste0("..", equipment_lookup$connection_id)
    )
    invisible(do.call(
        model$set,
        c(extra_updates, equipment_list_updates, connection_updates)
    ))
    invisible(model)
}
