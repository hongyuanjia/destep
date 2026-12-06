# Pure-R native direct HVAC graph generator. Builds the final EnergyPlus air,
# zone, terminal, air-treatment, and water-boundary plant objects directly from
# canonical source descriptors in a single pass and commits them in one batch
# through conv__commit_outputs() without HVACTemplate:* objects, post-hoc IDF
# scraping, or per-object model$add()/$set() mutations.

# Format the stable ASCII EnergyPlus air-loop name for a DeST AC_SYS ID.
hvac__system_name <- function(system_id) {
    paste0("DeST AC_SYS ", system_id)
}

# Format an air-loop component or node name belonging to one EnergyPlus system.
hvac__component_name <- function(system_name, role) {
    paste(system_name, role)
}

# Format base or full plant loop names for the shared cooling/heating water
# boundary loops.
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

# Format the setpoint manager name for a shared boundary water loop.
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

# Constant schedule names shared by native direct HVAC objects.
hvac_direct__schedule_names <- function() {
    list(
        type_limits = "DeST HVAC Any Number",
        always_on = "DeST HVAC Always On",
        dual_setpoint_control = "DeST HVAC Dual Setpoint Control Type"
    )
}

# Verify that the target EnergyPlus IDD provides every direct class required by
# the selected source paths and air-treatment features. Returns the available
# IDD class-name vector invisibly so downstream builders reuse it without
# re-querying model$class_name(all = TRUE).
hvac_direct__assert_capabilities <- function(model, sources) {
    paths <- vapply(sources, `[[`, character(1L), "path")
    has_single_cav <- "single_zone_cav" %in% paths
    has_single_no_reheat <- any(vapply(
        sources,
        function(d) {
            d$path == "single_zone_cav" &&
                !hvac__descriptor_zones(d)$terminal_has_reheat[[1L]]
        },
        logical(1L)
    ))
    has_single_reheat <- any(vapply(
        sources,
        function(d) {
            d$path == "single_zone_cav" &&
                hvac__descriptor_zones(d)$terminal_has_reheat[[1L]]
        },
        logical(1L)
    ))
    has_multi_no_reheat <- any(vapply(
        sources,
        function(d) {
            d$path != "single_zone_cav" &&
                any(!hvac__descriptor_zones(d)$terminal_has_reheat)
        },
        logical(1L)
    ))
    has_multi_reheat <- any(vapply(
        sources,
        function(d) {
            d$path != "single_zone_cav" &&
                any(hvac__descriptor_zones(d)$terminal_has_reheat)
        },
        logical(1L)
    ))
    has_recovery <- any(vapply(
        sources,
        function(d) identical(d$recovery$type, "Sensible"),
        logical(1L)
    ))
    has_humidifier <- any(vapply(
        sources,
        function(d) !identical(d$air_treatment$target_type, "None"),
        logical(1L)
    ))
    has_humidity_control <- any(vapply(
        sources,
        function(d) {
            !identical(d$air_treatment$target_type, "None") ||
                identical(
                    d$air_treatment$dehumidification,
                    "native_cooling_coil"
                )
        },
        logical(1L)
    ))

    has_single_humidity <- any(vapply(
        sources,
        function(d) {
            length(hvac__descriptor_zone_names(d)) == 1L &&
                (!identical(d$air_treatment$target_type, "None") ||
                    identical(
                        d$air_treatment$dehumidification,
                        "native_cooling_coil"
                    ))
        },
        logical(1L)
    ))
    has_multi_humidity <- any(vapply(
        sources,
        function(d) {
            length(hvac__descriptor_zone_names(d)) > 1L &&
                (!identical(d$air_treatment$target_type, "None") ||
                    identical(
                        d$air_treatment$dehumidification,
                        "native_cooling_coil"
                    ))
        },
        logical(1L)
    ))
    has_supply_rh_ems <- any(vapply(
        sources,
        function(d) {
            identical(
                d$air_treatment$supply_humidity_control,
                "ems_minimum_rh"
            )
        },
        logical(1L)
    ))

    available <- model$class_name(all = TRUE)
    single_no_reheat_cls <- if (
        "AirTerminal:SingleDuct:Uncontrolled" %in% available
    ) {
        "AirTerminal:SingleDuct:Uncontrolled"
    } else {
        c(
            "AirTerminal:SingleDuct:ConstantVolume:NoReheat",
            "ZoneHVAC:AirDistributionUnit"
        )
    }

    required <- unique(c(
        "SimulationControl",
        "Sizing:Parameters",
        "SizingPeriod:WeatherFileDays",
        "Sizing:Zone",
        "Sizing:System",
        "Sizing:Plant",
        "DesignSpecification:OutdoorAir",
        "DesignSpecification:ZoneAirDistribution",
        "AirLoopHVAC",
        "AirLoopHVAC:ControllerList",
        "AirLoopHVAC:OutdoorAirSystem",
        "AirLoopHVAC:OutdoorAirSystem:EquipmentList",
        "AirLoopHVAC:SupplyPath",
        "AirLoopHVAC:ReturnPath",
        "AirLoopHVAC:ZoneSplitter",
        "AirLoopHVAC:ZoneMixer",
        "OutdoorAir:Mixer",
        "OutdoorAir:NodeList",
        "Controller:OutdoorAir",
        "Controller:WaterCoil",
        "Branch",
        "BranchList",
        "Connector:Splitter",
        "Connector:Mixer",
        "ConnectorList",
        "Fan:ConstantVolume",
        "Fan:VariableVolume",
        "Fan:ZoneExhaust",
        "Coil:Cooling:Water",
        "Coil:Heating:Water",
        "ZoneHVAC:EquipmentList",
        "ZoneHVAC:EquipmentConnections",
        "ThermostatSetpoint:DualSetpoint",
        "ZoneControl:Thermostat",
        "AvailabilityManager:NightCycle",
        "AvailabilityManagerAssignmentList",
        "PlantLoop",
        "PlantComponent:TemperatureSource",
        "Pump:VariableSpeed",
        "Pipe:Adiabatic",
        "PlantEquipmentList",
        "PlantEquipmentOperation:CoolingLoad",
        "PlantEquipmentOperation:HeatingLoad",
        "PlantEquipmentOperationSchemes",
        "SetpointManager:MixedAir",
        "SetpointManager:Scheduled",
        "NodeList",
        if (has_single_cav) {
            c(
                "SetpointManager:SingleZone:Cooling",
                "SetpointManager:SingleZone:Heating"
            )
        },
        if (has_single_no_reheat) single_no_reheat_cls,
        if (has_single_reheat) {
            c(
                "AirTerminal:SingleDuct:ConstantVolume:Reheat",
                "Coil:Heating:Electric",
                "ZoneHVAC:AirDistributionUnit"
            )
        },
        if (has_multi_no_reheat) {
            c(
                "AirTerminal:SingleDuct:VAV:NoReheat",
                "ZoneHVAC:AirDistributionUnit"
            )
        },
        if (has_multi_reheat) {
            c(
                "AirTerminal:SingleDuct:VAV:Reheat",
                "Coil:Heating:Electric",
                "ZoneHVAC:AirDistributionUnit"
            )
        },
        if (has_recovery) "HeatExchanger:AirToAir:SensibleAndLatent",
        if (has_humidifier) "Humidifier:Steam:Electric",
        if (has_humidity_control) "ZoneControl:Humidistat",
        if (has_single_humidity) {
            c(
                "SetpointManager:SingleZone:Humidity:Minimum",
                "SetpointManager:SingleZone:Humidity:Maximum"
            )
        },
        if (has_multi_humidity) {
            c(
                "SetpointManager:MultiZone:Humidity:Minimum",
                "SetpointManager:MultiZone:Humidity:Maximum"
            )
        },
        if (has_supply_rh_ems) {
            c(
                "EnergyManagementSystem:Sensor",
                "EnergyManagementSystem:Actuator",
                "EnergyManagementSystem:GlobalVariable",
                "EnergyManagementSystem:Program",
                "EnergyManagementSystem:ProgramCallingManager"
            )
        }
    ))

    missing <- setdiff(required, available)
    if (length(missing)) {
        abort(
            paste0(
                "Physical HVAC requires target IDD classes missing from EnergyPlus ",
                model$version(),
                ": ",
                paste(missing, collapse = ", "),
                "."
            ),
            class = "destep_unsupported_hvac_target_capability"
        )
    }
    invisible(available)
}

# Pre-resolve version-dependent IDD field metadata once per direct HVAC build
# so per-zone and per-system assembly never repeats model$definition() queries.
hvac_direct__idd_meta <- function(model, sources, available = NULL) {
    if (is.null(available)) {
        available <- model$class_name(all = TRUE)
    }
    has_recovery <- any(vapply(
        sources,
        function(d) identical(d$recovery$type, "Sensible"),
        logical(1L)
    ))
    has_humidity <- any(vapply(
        sources,
        function(d) {
            !identical(d$air_treatment$target_type, "None") ||
                identical(
                    d$air_treatment$dehumidification,
                    "native_cooling_coil"
                )
        },
        logical(1L)
    ))
    eq_fields <- model$definition("ZoneHVAC:EquipmentList")$field_name()
    hx_has_75 <- if (has_recovery) {
        hx_fields <- model$definition(
            "HeatExchanger:AirToAir:SensibleAndLatent"
        )$field_name()
        "Sensible Effectiveness at 75% Heating Air Flow" %in% hx_fields
    } else {
        FALSE
    }
    humidistat_rh_fields <- if (has_humidity) {
        conv__idd_field_names(model, "ZoneControl:Humidistat", c(3L, 4L))
    } else {
        NULL
    }
    list(
        use_uncontrolled = "AirTerminal:SingleDuct:Uncontrolled" %in% available,
        eq_has_seq_fraction = "Zone Equipment 1 Sequential Cooling Fraction" %in%
            eq_fields,
        hx_has_75_fields = hx_has_75,
        humidistat_rh_fields = humidistat_rh_fields
    )
}

# Attach per-object comment vectors directly onto an expanded conv__add() output
# table before commit, avoiding post-commit model$object()$comment() calls.
hvac_direct__set_comments <- function(output, comments) {
    if (
        is.null(output) ||
            length(comments) == 0L ||
            all(vapply(comments, is.null, logical(1L)))
    ) {
        return(output)
    }
    data.table::set(output$object, NULL, "comment", comments)
    output
}

# Expand a flat named list of EnergyPlus class -> field-list specs in a single
# conv__add() pass (avoiding per-class expand_idf_dots_value() IDD overhead)
# and attach any per-object comments keyed by object_name before commit.
hvac_direct__add_specs <- function(model, specs, comments_by_name = NULL) {
    if (length(specs) == 0L) {
        return(NULL)
    }
    out <- do.call(conv__add, c(list(NULL, model), specs))
    if (length(comments_by_name) > 0L) {
        # expand_idf_dots_value() leaves object$object_name as NA until
        # add_idf_object() commits; match field 1 names via rleid instead.
        first_fields <- out$value[collapse::whichv(out$value$field_index, 1L)]
        hit <- collapse::fmatch(first_fields$value_chr, names(comments_by_name))
        found <- collapse::whichNA(hit, invert = TRUE)
        if (length(found) > 0L) {
            obj_rows <- collapse::fmatch(
                first_fields$rleid[found],
                out$object$rleid
            )
            col <- vector("list", nrow(out$object))
            col[obj_rows] <- unname(comments_by_name[hit[found]])
            data.table::set(out$object, NULL, "comment", col)
        }
    }
    out
}

# Return missing shared simulation-control, sizing, and constant HVAC schedule
# specs once across all air systems. Updates an existing SimulationControl in
# place when one is already present on `model`.
hvac_direct__common_specs <- function(model) {
    sched <- hvac_direct__schedule_names()
    existing_classes <- model$class_name()
    specs <- list()

    if ("SimulationControl" %in% existing_classes) {
        model$objects_in_class("SimulationControl")[[1L]]$set(
            do_zone_sizing_calculation = "Yes",
            do_system_sizing_calculation = "Yes",
            do_plant_sizing_calculation = "Yes",
            run_simulation_for_sizing_periods = "Yes",
            run_simulation_for_weather_file_run_periods = "Yes"
        )
    } else {
        specs <- c(
            specs,
            list(
                SimulationControl = list(
                    do_zone_sizing_calculation = "Yes",
                    do_system_sizing_calculation = "Yes",
                    do_plant_sizing_calculation = "Yes",
                    run_simulation_for_sizing_periods = "Yes",
                    run_simulation_for_weather_file_run_periods = "Yes"
                )
            )
        )
    }

    if (!"Sizing:Parameters" %in% existing_classes) {
        specs <- c(
            specs,
            list(
                `Sizing:Parameters` = list(
                    heating_sizing_factor = 1,
                    cooling_sizing_factor = 1,
                    timesteps_in_averaging_window = 12L
                )
            )
        )
    }

    existing_sizing_names <- if (
        "SizingPeriod:WeatherFileDays" %in% existing_classes
    ) {
        unname(model$object_name(
            class = "SizingPeriod:WeatherFileDays",
            simplify = TRUE
        ))
    } else {
        character()
    }
    if (!"DeST Annual Sizing" %in% existing_sizing_names) {
        specs <- c(
            specs,
            list(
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
        )
    }

    existing_limits <- if ("ScheduleTypeLimits" %in% existing_classes) {
        unname(model$object_name(class = "ScheduleTypeLimits", simplify = TRUE))
    } else {
        character()
    }
    if (!sched$type_limits %in% existing_limits) {
        specs <- c(
            specs,
            list(ScheduleTypeLimits = list(name = sched$type_limits))
        )
    }

    existing_const <- if ("Schedule:Constant" %in% existing_classes) {
        unname(model$object_name(class = "Schedule:Constant", simplify = TRUE))
    } else {
        character()
    }
    if (!sched$always_on %in% existing_const) {
        specs <- c(
            specs,
            list(
                `Schedule:Constant` = list(
                    name = sched$always_on,
                    schedule_type_limits_name = sched$type_limits,
                    hourly_value = 1
                )
            )
        )
    }
    if (!sched$dual_setpoint_control %in% existing_const) {
        specs <- c(
            specs,
            list(
                `Schedule:Constant` = list(
                    name = sched$dual_setpoint_control,
                    schedule_type_limits_name = sched$type_limits,
                    hourly_value = 4
                )
            )
        )
    }

    specs
}

# Build all zone-level terminal, air-distribution, exhaust-fan, equipment-list,
# thermostat, and Sizing:Zone objects across all air systems in vectorized
# conv__add() passes. Returns the expanded output list plus per-system node
# vectors needed to wire AirLoopHVAC splitters, mixers, and setpoint managers.
hvac_direct__zone_objects <- function(model, sources, idd_meta) {
    sched <- hvac_direct__schedule_names()
    n_systems <- length(sources)
    zone_counts <- vapply(
        sources,
        function(d) nrow(hvac__descriptor_zones(d)),
        integer(1L)
    )
    total_zones <- sum(zone_counts)

    sys_idx <- rep(seq_len(n_systems), zone_counts)
    is_single_cav <- rep(
        vapply(
            sources,
            function(d) d$path == "single_zone_cav",
            logical(1L)
        ),
        zone_counts
    )
    availability <- rep(
        vapply(
            sources,
            function(d) hvac__descriptor_system(d)$availability_schedule[[1L]],
            character(1L)
        ),
        zone_counts
    )
    cooling_design_t <- rep(
        vapply(
            sources,
            function(d) {
                if (d$path == "single_zone_cav") {
                    d$options$cooling_coil_design_setpoint_c
                } else {
                    hvac__descriptor_system(
                        d
                    )$cooling_design_supply_temperature_c[[1L]]
                }
            },
            numeric(1L)
        ),
        zone_counts
    )
    exh_eff <- rep(
        vapply(
            sources,
            function(d) d$options$zone_exhaust_fan_total_efficiency,
            numeric(1L)
        ),
        zone_counts
    )
    exh_dp <- rep(
        vapply(
            sources,
            function(d) d$options$zone_exhaust_fan_pressure_rise_pa,
            numeric(1L)
        ),
        zone_counts
    )

    all_zones <- data.table::rbindlist(
        lapply(sources, hvac__descriptor_zones),
        fill = TRUE
    )
    zone_name <- all_zones$zone_name
    room_id <- all_zones$room_id
    max_flow <- all_zones$maximum_supply_flow_m3_s
    min_flow <- all_zones$minimum_supply_flow_m3_s
    oa_flow <- all_zones$outdoor_air_flow_m3_s
    has_reheat <- !is.na(all_zones$terminal_has_reheat) &
        as.logical(all_zones$terminal_has_reheat)
    term_cap <- all_zones$terminal_capacity_w
    term_origin <- all_zones$terminal_type_origin

    zone_air_node <- paste(zone_name, "Zone Air Node")
    zone_return <- paste(zone_name, "Return Outlet")
    exhaust_node <- paste(zone_name, "Exhaust Node")
    exhaust_outlet <- paste(zone_name, "Exhaust Fan Outlet")
    exhaust_fan_name <- paste(zone_name, "Exhaust Fan")

    # Classify each zone into its exact terminal family to emit one vectorized
    # conv__add() batch per active terminal class.
    is_sz_unctrl <- is_single_cav & !has_reheat & idd_meta$use_uncontrolled
    is_sz_cv_nr <- is_single_cav & !has_reheat & !idd_meta$use_uncontrolled
    is_sz_cv_rh <- is_single_cav & has_reheat
    is_mz_vav_nr <- !is_single_cav & !has_reheat
    is_mz_vav_rh <- !is_single_cav & has_reheat

    splitter_out <- data.table::fifelse(
        is_sz_cv_rh,
        paste(zone_name, "Terminal Reheat Inlet"),
        paste(zone_name, "Zone Equip Inlet")
    )
    zone_inlet <- data.table::fifelse(
        is_sz_unctrl | is_sz_cv_rh,
        paste(zone_name, "Zone Equip Inlet"),
        paste(zone_name, "Supply Inlet")
    )
    eq1_type <- data.table::fifelse(
        is_sz_unctrl,
        "AirTerminal:SingleDuct:Uncontrolled",
        "ZoneHVAC:AirDistributionUnit"
    )
    eq1_name <- data.table::fcase(
        is_sz_unctrl                                       ,
        paste(zone_name, "Air Terminal")                   ,
        is_sz_cv_rh                                        ,
        paste(zone_name, "Terminal Air Distribution Unit") ,
        default = paste(zone_name, "ATU")
    )

    outputs <- list()

    idx <- which(is_sz_unctrl)
    if (length(idx) > 0L) {
        outputs[[length(outputs) + 1L]] <- conv__add(
            NULL,
            model,
            "AirTerminal:SingleDuct:Uncontrolled" := list(
                name = paste(zone_name[idx], "Air Terminal"),
                availability_schedule_name = NULL,
                zone_supply_air_node_name = zone_inlet[idx],
                maximum_air_flow_rate = max_flow[idx]
            )
        )
    }

    idx <- which(is_sz_cv_nr)
    if (length(idx) > 0L) {
        term_names <- paste(zone_name[idx], "CV")
        outputs[[length(outputs) + 1L]] <- conv__add(
            NULL,
            model,
            "AirTerminal:SingleDuct:ConstantVolume:NoReheat" := list(
                name = term_names,
                availability_schedule_name = NULL,
                air_inlet_node_name = splitter_out[idx],
                air_outlet_node_name = zone_inlet[idx],
                maximum_air_flow_rate = max_flow[idx]
            ),
            "ZoneHVAC:AirDistributionUnit" := list(
                name = paste(zone_name[idx], "ATU"),
                air_distribution_unit_outlet_node_name = zone_inlet[idx],
                air_terminal_object_type = "AirTerminal:SingleDuct:ConstantVolume:NoReheat",
                air_terminal_name = term_names
            )
        )
    }

    idx <- which(is_sz_cv_rh)
    if (length(idx) > 0L) {
        coil_names <- paste(zone_name[idx], "Terminal Electric Reheat")
        term_names <- paste(zone_name[idx], "Air Terminal")
        coil_comments <- lapply(idx, function(k) {
            c(
                sprintf(
                    "DeST ROOM %s SET_TERMINAL_MAX=%g W; terminal type origin=%s.",
                    room_id[[k]],
                    term_cap[[k]],
                    term_origin[[k]]
                ),
                "Target electric-to-heat efficiency=1; native zone-demand control; no inferred AHU reheat."
            )
        })
        coil_out <- hvac_direct__set_comments(
            conv__add(
                NULL,
                model,
                "Coil:Heating:Electric" := list(
                    name = coil_names,
                    availability_schedule_name = NULL,
                    efficiency = 1,
                    nominal_capacity = term_cap[idx],
                    air_inlet_node_name = splitter_out[idx],
                    air_outlet_node_name = zone_inlet[idx]
                )
            ),
            coil_comments
        )
        term_out <- conv__add(
            NULL,
            model,
            "AirTerminal:SingleDuct:ConstantVolume:Reheat" := list(
                name = term_names,
                availability_schedule_name = NULL,
                air_outlet_node_name = zone_inlet[idx],
                air_inlet_node_name = splitter_out[idx],
                maximum_air_flow_rate = max_flow[idx],
                reheat_coil_object_type = "Coil:Heating:Electric",
                reheat_coil_name = coil_names
            ),
            "ZoneHVAC:AirDistributionUnit" := list(
                name = paste(zone_name[idx], "Terminal Air Distribution Unit"),
                air_distribution_unit_outlet_node_name = zone_inlet[idx],
                air_terminal_object_type = "AirTerminal:SingleDuct:ConstantVolume:Reheat",
                air_terminal_name = term_names
            )
        )
        outputs[[length(outputs) + 1L]] <- coil_out
        outputs[[length(outputs) + 1L]] <- term_out
    }

    idx <- which(is_mz_vav_nr)
    if (length(idx) > 0L) {
        term_names <- paste(zone_name[idx], "VAV")
        outputs[[length(outputs) + 1L]] <- conv__add(
            NULL,
            model,
            "AirTerminal:SingleDuct:VAV:NoReheat" := list(
                name = term_names,
                availability_schedule_name = NULL,
                air_outlet_node_name = zone_inlet[idx],
                air_inlet_node_name = splitter_out[idx],
                maximum_air_flow_rate = max_flow[idx],
                zone_minimum_air_flow_input_method = "FixedFlowRate",
                constant_minimum_air_flow_fraction = 0.2,
                fixed_minimum_air_flow_rate = min_flow[idx]
            ),
            "ZoneHVAC:AirDistributionUnit" := list(
                name = paste(zone_name[idx], "ATU"),
                air_distribution_unit_outlet_node_name = zone_inlet[idx],
                air_terminal_object_type = "AirTerminal:SingleDuct:VAV:NoReheat",
                air_terminal_name = term_names
            )
        )
    }

    idx <- which(is_mz_vav_rh)
    if (length(idx) > 0L) {
        damper_out <- paste(zone_name[idx], "Damper Outlet")
        coil_names <- paste(zone_name[idx], "Reheat Coil")
        term_names <- paste(zone_name[idx], "VAV Reheat")
        outputs[[length(outputs) + 1L]] <- conv__add(
            NULL,
            model,
            "Coil:Heating:Electric" := list(
                name = coil_names,
                availability_schedule_name = availability[idx],
                efficiency = 1,
                nominal_capacity = term_cap[idx],
                air_inlet_node_name = damper_out,
                air_outlet_node_name = zone_inlet[idx]
            ),
            "AirTerminal:SingleDuct:VAV:Reheat" := list(
                name = term_names,
                availability_schedule_name = NULL,
                damper_air_outlet_node_name = damper_out,
                air_inlet_node_name = splitter_out[idx],
                maximum_air_flow_rate = max_flow[idx],
                zone_minimum_air_flow_input_method = "FixedFlowRate",
                constant_minimum_air_flow_fraction = 0.2,
                fixed_minimum_air_flow_rate = min_flow[idx],
                reheat_coil_object_type = "Coil:Heating:Electric",
                reheat_coil_name = coil_names,
                air_outlet_node_name = zone_inlet[idx],
                convergence_tolerance = 0.001,
                damper_heating_action = "Reverse"
            ),
            "ZoneHVAC:AirDistributionUnit" := list(
                name = paste(zone_name[idx], "ATU"),
                air_distribution_unit_outlet_node_name = zone_inlet[idx],
                air_terminal_object_type = "AirTerminal:SingleDuct:VAV:Reheat",
                air_terminal_name = term_names
            )
        )
    }

    # Build version-aware ZoneHVAC:EquipmentList columns once using pre-resolved
    # IDD metadata so 9.0.1 (no fraction fields), 9.1.0 (numeric fraction
    # fields), and >= 9.2.0 (schedule-name fraction fields) all validate cleanly.
    eq_list_name <- paste(zone_name, "Equipment")
    eq_list_fields <- list(
        name = eq_list_name,
        load_distribution_scheme = "SequentialLoad",
        zone_equipment_1_object_type = eq1_type,
        zone_equipment_1_name = eq1_name,
        zone_equipment_1_cooling_sequence = 1L,
        zone_equipment_1_heating_or_no_load_sequence = 1L
    )
    if (idd_meta$eq_has_seq_fraction) {
        eq_list_fields$zone_equipment_1_sequential_cooling_fraction <- 1
        eq_list_fields$zone_equipment_1_sequential_heating_fraction <- 1
    }
    eq_list_fields$zone_equipment_2_object_type <- "Fan:ZoneExhaust"
    eq_list_fields$zone_equipment_2_name <- exhaust_fan_name
    eq_list_fields$zone_equipment_2_cooling_sequence <- 2L
    eq_list_fields$zone_equipment_2_heating_or_no_load_sequence <- 2L

    dsoa_name <- paste("SZ DSOA", zone_name)
    dszad_name <- paste("SZ DSZAD", zone_name)
    dual_sp_name <- data.table::fifelse(
        is_single_cav,
        paste(zone_name, "DeST HVAC Thermostat Dual SP Control"),
        paste0("DeST ROOM ", room_id, " HVAC Thermostat Dual SP Control")
    )

    # Expand all 8 shared per-zone classes across all Z zones in one pass.
    outputs[[length(outputs) + 1L]] <- conv__add(
        NULL,
        model,
        "Fan:ZoneExhaust" := list(
            name = exhaust_fan_name,
            availability_schedule_name = availability,
            fan_total_efficiency = exh_eff,
            pressure_rise = exh_dp,
            maximum_flow_rate = oa_flow,
            air_inlet_node_name = exhaust_node,
            air_outlet_node_name = exhaust_outlet,
            end_use_subcategory = "General"
        ),
        "ZoneHVAC:EquipmentList" := eq_list_fields,
        "ZoneHVAC:EquipmentConnections" := list(
            zone_name = zone_name,
            zone_conditioning_equipment_list_name = eq_list_name,
            zone_air_inlet_node_or_nodelist_name = zone_inlet,
            zone_air_exhaust_node_or_nodelist_name = exhaust_node,
            zone_air_node_name = zone_air_node,
            zone_return_air_node_or_nodelist_name = zone_return
        ),
        "ThermostatSetpoint:DualSetpoint" := list(
            name = dual_sp_name,
            heating_setpoint_temperature_schedule_name = all_zones$heating_schedule,
            cooling_setpoint_temperature_schedule_name = all_zones$cooling_schedule
        ),
        "ZoneControl:Thermostat" := list(
            name = paste(zone_name, "Thermostat"),
            zone_or_zonelist_name = zone_name,
            control_type_schedule_name = sched$dual_setpoint_control,
            control_1_object_type = "ThermostatSetpoint:DualSetpoint",
            control_1_name = dual_sp_name
        ),
        "DesignSpecification:OutdoorAir" := list(
            name = dsoa_name,
            outdoor_air_method = "Flow/Zone",
            outdoor_air_flow_per_person = 0,
            outdoor_air_flow_per_zone_floor_area = 0,
            outdoor_air_flow_per_zone = oa_flow
        ),
        "DesignSpecification:ZoneAirDistribution" := list(
            name = dszad_name,
            zone_air_distribution_effectiveness_in_cooling_mode = 1,
            zone_air_distribution_effectiveness_in_heating_mode = 1
        ),
        "Sizing:Zone" := list(
            zone_or_zonelist_name = zone_name,
            zone_cooling_design_supply_air_temperature_input_method = "SupplyAirTemperature",
            zone_cooling_design_supply_air_temperature = cooling_design_t,
            zone_cooling_design_supply_air_temperature_difference = 11.11,
            zone_heating_design_supply_air_temperature_input_method = "SupplyAirTemperature",
            zone_heating_design_supply_air_temperature = 50,
            zone_heating_design_supply_air_temperature_difference = 30,
            zone_cooling_design_supply_air_humidity_ratio = 0.008,
            zone_heating_design_supply_air_humidity_ratio = 0.008,
            design_specification_outdoor_air_object_name = dsoa_name,
            cooling_design_air_flow_method = "Flow/Zone",
            cooling_design_air_flow_rate = max_flow,
            cooling_minimum_air_flow_fraction = 0,
            heating_design_air_flow_method = "Flow/Zone",
            heating_design_air_flow_rate = max_flow,
            heating_maximum_air_flow_fraction = 0,
            design_specification_zone_air_distribution_object_name = dszad_name
        )
    )

    zone_nodes <- lapply(seq_len(n_systems), function(s) {
        rows <- collapse::whichv(sys_idx, s)
        list(
            splitter_outlets = splitter_out[rows],
            zone_inlets = zone_inlet[rows],
            zone_returns = zone_return[rows],
            exhaust_outlets = exhaust_outlet[rows]
        )
    })

    list(outputs = outputs, zone_nodes = zone_nodes)
}

# Build a version-aware HeatExchanger:AirToAir:SensibleAndLatent record using
# pre-resolved IDD metadata (EnergyPlus >= 24.1 removed 75%-flow fields).
hvac_direct__heat_recovery_record <- function(
    system_name,
    recovery,
    oa_inlet,
    hr_supply_outlet,
    exhaust_inlet,
    hr_exhaust_outlet,
    has_75_fields
) {
    eff <- recovery$sensible_effectiveness
    record <- list(
        name = hvac__component_name(system_name, "Heat Recovery"),
        availability_schedule_name = NULL,
        nominal_supply_air_flow_rate = "Autosize",
        sensible_effectiveness_at_100_heating_air_flow = eff,
        latent_effectiveness_at_100_heating_air_flow = 0,
        sensible_effectiveness_at_100_cooling_air_flow = eff,
        latent_effectiveness_at_100_cooling_air_flow = 0,
        supply_air_inlet_node_name = oa_inlet,
        supply_air_outlet_node_name = hr_supply_outlet,
        exhaust_air_inlet_node_name = exhaust_inlet,
        exhaust_air_outlet_node_name = hr_exhaust_outlet,
        nominal_electric_power = 0,
        supply_air_outlet_temperature_control = "No",
        heat_exchanger_type = "Plate",
        frost_control_type = "None",
        economizer_lockout = "Yes"
    )
    if (isTRUE(has_75_fields)) {
        record$sensible_effectiveness_at_75_heating_air_flow <- eff
        record$latent_effectiveness_at_75_heating_air_flow <- 0
        record$sensible_effectiveness_at_75_cooling_air_flow <- eff
        record$latent_effectiveness_at_75_cooling_air_flow <- 0
    }
    record
}

# Flatten a named list of per-class record lists into one named object-spec list
# suitable for do.call(conv__add, ...).
hvac_direct__flatten_class_batches <- function(class_batches) {
    unlist(
        lapply(names(class_batches), function(cls) {
            recs <- class_batches[[cls]]
            if (length(recs) == 0L) {
                return(list())
            }
            stats::setNames(recs, rep(cls, length(recs)))
        }),
        recursive = FALSE
    )
}

# Build all air-loop systems (fans, OA systems, optional heat recovery, water
# coils with final two-pipe/four-pipe availability, water-coil controllers with
# final dehumidification control variable and comments, optional electric steam
# humidifiers, humidistats, humidity and temperature setpoint managers, sizing,
# branches, splitters/mixers, and supply-RH EMS) in a single pass with zero
# post-hoc IDF reads or mutations.
hvac_direct__air_system_objects <- function(
    model,
    sources,
    zone_nodes_by_sys,
    humidity_names,
    supply_rh_names,
    two_pipe,
    idd_meta
) {
    sched <- hvac_direct__schedule_names()
    n_systems <- length(sources)

    coil_links <- vector("list", n_systems)
    ems_specs_by_sys <- vector("list", n_systems)
    ems_pieces <- vector("list", n_systems)

    fan_cv_recs <- vector("list", 2L * n_systems)
    n_fan_cv <- 0L
    fan_vv_recs <- vector("list", 2L * n_systems)
    n_fan_vv <- 0L
    hx_recs <- vector("list", n_systems)
    hx_comments <- vector("list", n_systems)
    n_hx <- 0L
    hum_recs <- vector("list", n_systems)
    hum_comments <- vector("list", n_systems)
    n_hum <- 0L
    oa_nodelist_recs <- vector("list", n_systems)
    oa_mixer_recs <- vector("list", n_systems)
    oa_ctrl_recs <- vector("list", n_systems)
    ctrl_list_recs <- vector("list", 2L * n_systems)
    oa_equip_recs <- vector("list", n_systems)
    oa_sys_recs <- vector("list", n_systems)
    cool_coil_recs <- vector("list", n_systems)
    heat_coil_recs <- vector("list", n_systems)
    water_ctrl_recs <- vector("list", 2L * n_systems)
    water_ctrl_comments <- vector("list", 2L * n_systems)
    avail_mgr_recs <- vector("list", n_systems)
    avail_list_recs <- vector("list", n_systems)
    branch_recs <- vector("list", n_systems)
    branch_list_recs <- vector("list", n_systems)
    splitter_recs <- vector("list", n_systems)
    mixer_recs <- vector("list", n_systems)
    supply_path_recs <- vector("list", n_systems)
    return_path_recs <- vector("list", n_systems)
    airloop_recs <- vector("list", n_systems)
    sizing_sys_recs <- vector("list", n_systems)
    nodelist_recs <- vector("list", n_systems)
    sp_mixed_recs <- vector("list", 2L * n_systems)
    sp_sz_cool_recs <- vector("list", n_systems)
    sp_sz_heat_recs <- vector("list", n_systems)
    n_sp_sz <- 0L
    sp_sched_recs <- vector("list", 2L * n_systems)
    n_sp_sched <- 0L
    humidistat_name_by_sys <- vector("list", n_systems)
    humidistat_zone_by_sys <- vector("list", n_systems)
    humidistat_min_by_sys <- vector("list", n_systems)
    humidistat_max_by_sys <- vector("list", n_systems)
    sp_sz_hum_min_recs <- vector("list", n_systems)
    n_sp_sz_hum_min <- 0L
    sp_mz_hum_min_recs <- vector("list", n_systems)
    n_sp_mz_hum_min <- 0L
    sp_sz_hum_max_recs <- vector("list", n_systems)
    n_sp_sz_hum_max <- 0L
    sp_mz_hum_max_recs <- vector("list", n_systems)
    n_sp_mz_hum_max <- 0L

    dehum_comment <- c(
        "Room RH maximum: native EnergyPlus humidity override on the existing cooling coil.",
        "Source temperature targets remain, but may be superseded by humidity control.",
        "Unmet targets are possible; DeST AHU optimization is not reproduced."
    )
    hum_comment <- c(
        "DeST AHU.HUMIDIFIER=2 (electric).",
        "Capacity/power: EnergyPlus autosizing; source has no equipment rating.",
        "No separately specified blower or standby power: assumed zero.",
        "Room RH schedules come from effective ROOM_TYPE_DATA."
    )

    for (s in seq_len(n_systems)) {
        descriptor <- sources[[s]]
        zone_nodes <- zone_nodes_by_sys[[s]]
        system <- hvac__descriptor_system(descriptor)
        zones <- hvac__descriptor_zones(descriptor)
        options <- descriptor$options
        path <- descriptor$path
        recovery <- descriptor$recovery
        treatment <- descriptor$air_treatment

        is_single_cav <- path == "single_zone_cav"
        is_multi_cav <- path == "multizone_cav"
        is_vav <- path == "multizone_vav"
        has_recovery <- identical(recovery$type, "Sensible")
        has_humidifier <- !identical(treatment$target_type, "None")
        has_dehum <- identical(
            treatment$dehumidification,
            "native_cooling_coil"
        )

        system_name <- hvac__system_name(system$ac_system_id[[1L]])
        availability <- system$availability_schedule[[1L]]
        max_supply_flow <- system$maximum_supply_flow_m3_s[[1L]]
        min_supply_flow <- system$minimum_supply_flow_m3_s[[1L]]
        return_flow <- if (is_single_cav) {
            system$return_air_flow_m3_s[[1L]]
        } else {
            system$return_air_capacity_m3_s[[1L]]
        }

        air_loop_inlet <- hvac__component_name(system_name, "Air Loop Inlet")
        ret_fan_out <- hvac__component_name(system_name, "Return Fan Outlet")
        oa_inlet <- hvac__component_name(system_name, "Outdoor Air Inlet")
        relief_out <- hvac__component_name(system_name, "Relief Air Outlet")
        mixed_out <- hvac__component_name(system_name, "Mixed Air Outlet")
        cool_out <- hvac__component_name(system_name, "Cooling Coil Outlet")
        heat_out <- hvac__component_name(system_name, "Heating Coil Outlet")
        hum_out <- hvac__component_name(system_name, "Humidifier Outlet")
        sup_fan_out <- hvac__component_name(system_name, "Supply Fan Outlet")
        supply_path_in <- hvac__component_name(system_name, "Supply Path Inlet")
        return_air_out <- hvac__component_name(system_name, "Return Air Outlet")
        chw_in <- hvac__component_name(system_name, "Cooling Coil ChW Inlet")
        chw_out <- hvac__component_name(system_name, "Cooling Coil ChW Outlet")
        hw_in <- hvac__component_name(system_name, "Heating Coil HW Inlet")
        hw_out <- hvac__component_name(system_name, "Heating Coil HW Outlet")

        # Single-zone CAV orders Heating Coil before Cooling Coil; multizone
        # orders Cooling Coil before Heating Coil.
        if (is_single_cav) {
            heat_air_in <- mixed_out
            cool_air_in <- heat_out
            coils_out <- cool_out
        } else {
            cool_air_in <- mixed_out
            heat_air_in <- cool_out
            coils_out <- heat_out
        }
        sup_fan_in <- if (has_humidifier) hum_out else coils_out

        # Central return and draw-through supply fans.
        ret_fan_name <- hvac__component_name(system_name, "Return Fan")
        sup_fan_name <- hvac__component_name(system_name, "Supply Fan")
        ret_fan_type <- if (is_multi_cav) {
            "Fan:ConstantVolume"
        } else {
            "Fan:VariableVolume"
        }
        sup_fan_type <- if (is_vav) {
            "Fan:VariableVolume"
        } else {
            "Fan:ConstantVolume"
        }

        ret_fan_fields <- list(
            name = ret_fan_name,
            availability_schedule_name = availability,
            fan_total_efficiency = options$return_fan_total_efficiency,
            pressure_rise = options$return_fan_delta_pressure_pa,
            maximum_flow_rate = return_flow,
            motor_efficiency = options$return_fan_motor_efficiency,
            motor_in_airstream_fraction = options$return_fan_motor_in_air_fraction,
            air_inlet_node_name = air_loop_inlet,
            air_outlet_node_name = ret_fan_out
        )
        if (ret_fan_type == "Fan:VariableVolume") {
            ret_fan_fields$fan_power_minimum_flow_rate_input_method <- "Fraction"
            ret_fan_fields$fan_power_minimum_flow_fraction <- 0
            ret_fan_fields$fan_power_coefficient_1 <- options$return_fan_power_coefficient_1
            ret_fan_fields$fan_power_coefficient_2 <- options$return_fan_power_coefficient_2
            ret_fan_fields$fan_power_coefficient_3 <- options$return_fan_power_coefficient_3
            ret_fan_fields$fan_power_coefficient_4 <- options$return_fan_power_coefficient_4
            ret_fan_fields$fan_power_coefficient_5 <- options$return_fan_power_coefficient_5
            n_fan_vv <- n_fan_vv + 1L
            fan_vv_recs[[n_fan_vv]] <- ret_fan_fields
        } else {
            n_fan_cv <- n_fan_cv + 1L
            fan_cv_recs[[n_fan_cv]] <- ret_fan_fields
        }

        sup_fan_fields <- list(
            name = sup_fan_name,
            availability_schedule_name = availability,
            fan_total_efficiency = options$supply_fan_total_efficiency,
            pressure_rise = options$supply_fan_delta_pressure_pa,
            maximum_flow_rate = max_supply_flow,
            motor_efficiency = options$supply_fan_motor_efficiency,
            motor_in_airstream_fraction = options$supply_fan_motor_in_air_fraction,
            air_inlet_node_name = sup_fan_in,
            air_outlet_node_name = sup_fan_out
        )
        if (sup_fan_type == "Fan:VariableVolume") {
            # Preserve native InletVaneDampers part-load curve independently of
            # return-fan curve overrides.
            sup_fan_fields$fan_power_minimum_flow_rate_input_method <- "FixedFlowRate"
            sup_fan_fields$fan_power_minimum_air_flow_rate <- min_supply_flow
            sup_fan_fields$fan_power_coefficient_1 <- 0.35071223
            sup_fan_fields$fan_power_coefficient_2 <- 0.30850535
            sup_fan_fields$fan_power_coefficient_3 <- -0.54137364
            sup_fan_fields$fan_power_coefficient_4 <- 0.87198823
            sup_fan_fields$fan_power_coefficient_5 <- 0
            n_fan_vv <- n_fan_vv + 1L
            fan_vv_recs[[n_fan_vv]] <- sup_fan_fields
        } else {
            n_fan_cv <- n_fan_cv + 1L
            fan_cv_recs[[n_fan_cv]] <- sup_fan_fields
        }

        # Outdoor-air system and optional constant sensible heat recovery.
        oa_mixer_in <- oa_inlet
        oa_equip_name <- hvac__component_name(
            system_name,
            "OA System Equipment"
        )
        oa_mixer_name <- hvac__component_name(system_name, "OA Mixing Box")
        if (has_recovery) {
            hr_sup_out <- hvac__component_name(
                system_name,
                "Heat Recovery Supply Outlet"
            )
            hr_exh_out <- hvac__component_name(
                system_name,
                "Heat Recovery Relief Outlet"
            )
            checkmate::assert_character(
                zone_nodes$exhaust_outlets,
                len = 1L,
                any.missing = FALSE,
                .var.name = "single-zone heat-recovery exhaust outlet"
            )
            hr_record <- hvac_direct__heat_recovery_record(
                system_name = system_name,
                recovery = recovery,
                oa_inlet = oa_inlet,
                hr_supply_outlet = hr_sup_out,
                exhaust_inlet = zone_nodes$exhaust_outlets[[1L]],
                hr_exhaust_outlet = hr_exh_out,
                has_75_fields = idd_meta$hx_has_75_fields
            )
            n_hx <- n_hx + 1L
            hx_recs[[n_hx]] <- hr_record
            hx_comments[[n_hx]] <- c(
                "DeST HEAT_RECOVER=2; equal seasonal sensible maxima retained.",
                recovery$target_assumptions
            )
            oa_mixer_in <- hr_sup_out
            oa_equip <- list(
                name = oa_equip_name,
                component_1_object_type = "HeatExchanger:AirToAir:SensibleAndLatent",
                component_1_name = hr_record$name,
                component_2_object_type = "OutdoorAir:Mixer",
                component_2_name = oa_mixer_name
            )
        } else {
            oa_equip <- list(
                name = oa_equip_name,
                component_1_object_type = "OutdoorAir:Mixer",
                component_1_name = oa_mixer_name
            )
        }

        oa_ctrl_name <- hvac__component_name(system_name, "OA Controller")
        oa_ctrl_list <- hvac__component_name(
            system_name,
            "OA System Controllers"
        )
        oa_sys_name <- hvac__component_name(system_name, "OA System")
        cool_coil_name <- hvac__component_name(system_name, "Cooling Coil")
        heat_coil_name <- hvac__component_name(system_name, "Heating Coil")
        cool_ctrl_name <- hvac__component_name(
            system_name,
            "Cooling Coil Controller"
        )
        heat_ctrl_name <- hvac__component_name(
            system_name,
            "Heating Coil Controller"
        )
        ctrl_list_name <- hvac__component_name(system_name, "Controllers")

        # Assemble Main Branch slots in exact physical air-flow sequence.
        branch_slots <- vector("list", if (has_humidifier) 6L else 5L)
        branch_slots[[1L]] <- list(
            type = ret_fan_type,
            name = ret_fan_name,
            inlet = air_loop_inlet,
            outlet = ret_fan_out
        )
        branch_slots[[2L]] <- list(
            type = "AirLoopHVAC:OutdoorAirSystem",
            name = oa_sys_name,
            inlet = ret_fan_out,
            outlet = mixed_out
        )
        if (is_single_cav) {
            branch_slots[[3L]] <- list(
                type = "Coil:Heating:Water",
                name = heat_coil_name,
                inlet = heat_air_in,
                outlet = heat_out
            )
            branch_slots[[4L]] <- list(
                type = "Coil:Cooling:Water",
                name = cool_coil_name,
                inlet = cool_air_in,
                outlet = cool_out
            )
        } else {
            branch_slots[[3L]] <- list(
                type = "Coil:Cooling:Water",
                name = cool_coil_name,
                inlet = cool_air_in,
                outlet = cool_out
            )
            branch_slots[[4L]] <- list(
                type = "Coil:Heating:Water",
                name = heat_coil_name,
                inlet = heat_air_in,
                outlet = heat_out
            )
        }
        next_slot <- 5L
        if (has_humidifier) {
            hum_name <- hvac__component_name(system_name, "Humidifier")
            branch_slots[[next_slot]] <- list(
                type = "Humidifier:Steam:Electric",
                name = hum_name,
                inlet = coils_out,
                outlet = hum_out
            )
            next_slot <- next_slot + 1L
            n_hum <- n_hum + 1L
            hum_recs[[n_hum]] <- list(
                name = hum_name,
                availability_schedule_name = availability,
                rated_capacity = "Autosize",
                rated_power = "Autosize",
                rated_fan_power = 0,
                standby_power = 0,
                air_inlet_node_name = coils_out,
                air_outlet_node_name = hum_out
            )
            hum_comments[[n_hum]] <- hum_comment
        }
        branch_slots[[next_slot]] <- list(
            type = sup_fan_type,
            name = sup_fan_name,
            inlet = sup_fan_in,
            outlet = sup_fan_out
        )

        main_branch_name <- hvac__component_name(system_name, "Main Branch")
        main_branch_fields <- list(name = main_branch_name)
        for (idx in seq_along(branch_slots)) {
            slot <- branch_slots[[idx]]
            main_branch_fields[[sprintf(
                "component_%d_object_type",
                idx
            )]] <- slot$type
            main_branch_fields[[sprintf("component_%d_name", idx)]] <- slot$name
            main_branch_fields[[sprintf(
                "component_%d_inlet_node_name",
                idx
            )]] <- slot$inlet
            main_branch_fields[[sprintf(
                "component_%d_outlet_node_name",
                idx
            )]] <- slot$outlet
        }

        avail_mgr_name <- hvac__component_name(system_name, "Availability")
        avail_list_name <- hvac__component_name(
            system_name,
            "Availability Managers"
        )
        branch_list_name <- hvac__component_name(system_name, "Branches")
        splitter_name <- hvac__component_name(system_name, "Zone Splitter")
        mixer_name <- hvac__component_name(system_name, "Zone Mixer")
        supply_path_name <- hvac__component_name(system_name, "Supply Path")
        return_path_name <- hvac__component_name(system_name, "Return Path")

        splitter_fields <- list(
            name = splitter_name,
            inlet_node_name = supply_path_in
        )
        mixer_fields <- list(
            name = mixer_name,
            outlet_node_name = return_air_out
        )
        for (zi in seq_along(zone_nodes$splitter_outlets)) {
            splitter_fields[[sprintf(
                "outlet_%d_node_name",
                zi
            )]] <- zone_nodes$splitter_outlets[[zi]]
            mixer_fields[[sprintf(
                "inlet_%d_node_name",
                zi
            )]] <- zone_nodes$zone_returns[[zi]]
        }

        oa_nodelist_recs[[s]] <- list(
            node_or_nodelist_name_1 = oa_inlet
        )
        oa_mixer_recs[[s]] <- list(
            name = oa_mixer_name,
            mixed_air_node_name = mixed_out,
            outdoor_air_stream_node_name = oa_mixer_in,
            relief_air_stream_node_name = relief_out,
            return_air_stream_node_name = ret_fan_out
        )
        oa_ctrl_recs[[s]] <- list(
            name = oa_ctrl_name,
            relief_air_outlet_node_name = relief_out,
            return_air_node_name = ret_fan_out,
            mixed_air_node_name = mixed_out,
            actuator_node_name = oa_inlet,
            minimum_outdoor_air_flow_rate = system$outdoor_air_flow_m3_s[[1L]],
            maximum_outdoor_air_flow_rate = hvac__maximum_outdoor_air_flow(
                system
            ),
            economizer_control_type = system$economizer_type[[1L]],
            economizer_control_action_type = "ModulateFlow",
            lockout_type = "NoLockout",
            minimum_limit_type = "FixedMinimum"
        )
        ctrl_list_recs[[2L * s - 1L]] <- list(
            name = oa_ctrl_list,
            controller_1_object_type = "Controller:OutdoorAir",
            controller_1_name = oa_ctrl_name
        )
        ctrl_list_recs[[2L * s]] <- list(
            name = ctrl_list_name,
            controller_1_object_type = "Controller:WaterCoil",
            controller_1_name = if (is_single_cav) {
                heat_ctrl_name
            } else {
                cool_ctrl_name
            },
            controller_2_object_type = "Controller:WaterCoil",
            controller_2_name = if (is_single_cav) {
                cool_ctrl_name
            } else {
                heat_ctrl_name
            }
        )
        oa_equip_recs[[s]] <- oa_equip
        oa_sys_recs[[s]] <- list(
            name = oa_sys_name,
            controller_list_name = oa_ctrl_list,
            outdoor_air_equipment_list_name = oa_equip_name
        )

        # Bind final coil availability at birth: shared two-pipe schedules when
        # active, otherwise blank (cooling) / system availability (heating).
        cool_coil_recs[[s]] <- list(
            name = cool_coil_name,
            availability_schedule_name = if (isTRUE(two_pipe$active)) {
                two_pipe$coil_schedule$cooling
            } else {
                NULL
            },
            design_water_flow_rate = "Autosize",
            design_air_flow_rate = max_supply_flow,
            design_inlet_water_temperature = "Autosize",
            design_inlet_air_temperature = "Autosize",
            design_outlet_air_temperature = "Autosize",
            design_inlet_air_humidity_ratio = "Autosize",
            design_outlet_air_humidity_ratio = "Autosize",
            water_inlet_node_name = chw_in,
            water_outlet_node_name = chw_out,
            air_inlet_node_name = cool_air_in,
            air_outlet_node_name = cool_out,
            type_of_analysis = "DetailedAnalysis",
            heat_exchanger_configuration = "CrossFlow"
        )
        heat_coil_recs[[s]] <- list(
            name = heat_coil_name,
            availability_schedule_name = if (isTRUE(two_pipe$active)) {
                two_pipe$coil_schedule$heating
            } else {
                availability
            },
            u_factor_times_area_value = "Autosize",
            maximum_water_flow_rate = "Autosize",
            water_inlet_node_name = hw_in,
            water_outlet_node_name = hw_out,
            air_inlet_node_name = heat_air_in,
            air_outlet_node_name = heat_out,
            performance_input_method = "UFactorTimesAreaAndDesignWaterFlowRate",
            rated_inlet_water_temperature = 82.2,
            rated_inlet_air_temperature = 16.6,
            rated_outlet_water_temperature = 71.1,
            rated_outlet_air_temperature = 32.2,
            rated_ratio_for_air_and_water_convection = options$heating_coil_rated_air_water_convection_ratio
        )

        # Emit final Controller:WaterCoil control variable and dehumidification
        # comment at birth instead of patching post-commit.
        water_ctrl_recs[[2L * s - 1L]] <- list(
            name = cool_ctrl_name,
            control_variable = if (has_dehum) {
                "TemperatureAndHumidityRatio"
            } else {
                "Temperature"
            },
            action = "Reverse",
            actuator_variable = "Flow",
            sensor_node_name = cool_out,
            actuator_node_name = chw_in,
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        )
        if (has_dehum) {
            water_ctrl_comments[[2L * s - 1L]] <- dehum_comment
        }
        water_ctrl_recs[[2L * s]] <- list(
            name = heat_ctrl_name,
            control_variable = "Temperature",
            action = "Normal",
            actuator_variable = "Flow",
            sensor_node_name = heat_out,
            actuator_node_name = hw_in,
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        )

        avail_mgr_recs[[s]] <- list(
            name = avail_mgr_name,
            applicability_schedule_name = sched$always_on,
            fan_schedule_name = availability,
            control_type = "StayOff",
            thermostat_tolerance = 0.2,
            cycling_run_time_control_type = "FixedRunTime",
            cycling_run_time = 3600
        )
        avail_list_recs[[s]] <- list(
            name = avail_list_name,
            availability_manager_1_object_type = "AvailabilityManager:NightCycle",
            availability_manager_1_name = avail_mgr_name
        )
        branch_recs[[s]] <- main_branch_fields
        branch_list_recs[[s]] <- list(
            name = branch_list_name,
            branch_1_name = main_branch_name
        )
        splitter_recs[[s]] <- splitter_fields
        mixer_recs[[s]] <- mixer_fields
        supply_path_recs[[s]] <- list(
            name = supply_path_name,
            supply_air_path_inlet_node_name = supply_path_in,
            component_1_object_type = "AirLoopHVAC:ZoneSplitter",
            component_1_name = splitter_name
        )
        return_path_recs[[s]] <- list(
            name = return_path_name,
            return_air_path_outlet_node_name = return_air_out,
            component_1_object_type = "AirLoopHVAC:ZoneMixer",
            component_1_name = mixer_name
        )
        airloop_recs[[s]] <- list(
            name = system_name,
            controller_list_name = ctrl_list_name,
            availability_manager_list_name = avail_list_name,
            design_supply_air_flow_rate = max_supply_flow,
            branch_list_name = branch_list_name,
            supply_side_inlet_node_name = air_loop_inlet,
            demand_side_outlet_node_name = return_air_out,
            demand_side_inlet_node_names = supply_path_in,
            supply_side_outlet_node_names = sup_fan_out
        )

        # Air-loop sizing and supply/mixed-air temperature setpoint managers.
        mixed_nodes_name <- hvac__component_name(system_name, "Mixed Air Nodes")
        heating_flow_ratio <- if (is_vav) {
            min_supply_flow / max_supply_flow
        } else {
            1
        }
        cool_design_t <- if (is_single_cav) {
            options$cooling_coil_design_setpoint_c
        } else {
            system$cooling_design_supply_temperature_c[[1L]]
        }
        heat_design_t <- if (is_single_cav) {
            options$heating_coil_design_setpoint_c
        } else {
            10
        }

        sizing_sys_recs[[s]] <- list(
            airloop_name = system_name,
            type_of_load_to_size_on = "Sensible",
            design_outdoor_air_flow_rate = system$outdoor_air_flow_m3_s[[1L]],
            central_heating_maximum_system_air_flow_ratio = heating_flow_ratio,
            preheat_design_temperature = 7.2,
            preheat_design_humidity_ratio = 0.008,
            precool_design_temperature = 11,
            precool_design_humidity_ratio = 0.008,
            central_cooling_design_supply_air_temperature = cool_design_t,
            central_heating_design_supply_air_temperature = heat_design_t,
            type_of_zone_sum_to_use = "NonCoincident",
            `100_outdoor_air_in_cooling` = "No",
            `100_outdoor_air_in_heating` = "No",
            central_cooling_design_supply_air_humidity_ratio = 0.008,
            central_heating_design_supply_air_humidity_ratio = 0.008,
            cooling_supply_air_flow_rate_method = "Flow/System",
            cooling_supply_air_flow_rate = max_supply_flow,
            heating_supply_air_flow_rate_method = "DesignDay",
            heating_supply_air_flow_rate = 0,
            system_outdoor_air_method = "ZoneSum",
            zone_maximum_outdoor_air_fraction = 1,
            cooling_design_capacity_method = "CoolingDesignCapacity",
            cooling_design_capacity = "Autosize",
            heating_design_capacity_method = "HeatingDesignCapacity",
            heating_design_capacity = "Autosize",
            central_cooling_capacity_control_method = "OnOff"
        )
        nodelist_recs[[s]] <- list(
            name = mixed_nodes_name,
            node_1_name = cool_out,
            node_2_name = mixed_out
        )
        sp_mixed_recs[[2L * s - 1L]] <- list(
            name = hvac__component_name(
                system_name,
                "Cooling Coil Air Temp Manager"
            ),
            control_variable = "Temperature",
            reference_setpoint_node_name = sup_fan_out,
            fan_inlet_node_name = sup_fan_in,
            fan_outlet_node_name = sup_fan_out,
            setpoint_node_or_nodelist_name = mixed_nodes_name
        )
        sp_mixed_recs[[2L * s]] <- list(
            name = hvac__component_name(
                system_name,
                "Heating Coil Air Temp Manager"
            ),
            control_variable = "Temperature",
            reference_setpoint_node_name = supply_path_in,
            fan_inlet_node_name = sup_fan_in,
            fan_outlet_node_name = sup_fan_out,
            setpoint_node_or_nodelist_name = heat_out
        )

        if (is_single_cav) {
            ctrl_zone <- zones$zone_name[[1L]]
            zone_air_node <- paste(ctrl_zone, "Zone Air Node")
            zone_inlet <- zone_nodes$zone_inlets[[1L]]
            n_sp_sz <- n_sp_sz + 1L
            sp_sz_cool_recs[[n_sp_sz]] <- list(
                name = hvac__component_name(
                    system_name,
                    "Cooling Supply Air Temp Manager"
                ),
                control_variable = "Temperature",
                minimum_supply_air_temperature = options$cooling_coil_design_setpoint_c,
                maximum_supply_air_temperature = options$heating_coil_design_setpoint_c,
                control_zone_name = ctrl_zone,
                zone_node_name = zone_air_node,
                zone_inlet_node_name = zone_inlet,
                setpoint_node_or_nodelist_name = sup_fan_out
            )
            sp_sz_heat_recs[[n_sp_sz]] <- list(
                name = hvac__component_name(
                    system_name,
                    "Heating Supply Air Temp Manager"
                ),
                control_variable = "Temperature",
                minimum_supply_air_temperature = options$cooling_coil_design_setpoint_c,
                maximum_supply_air_temperature = options$heating_coil_design_setpoint_c,
                control_zone_name = ctrl_zone,
                zone_node_name = zone_air_node,
                zone_inlet_node_name = zone_inlet,
                setpoint_node_or_nodelist_name = supply_path_in
            )
        } else {
            sp_sched <- system$supply_temperature_schedule[[1L]]
            n_sp_sched <- n_sp_sched + 1L
            sp_sched_recs[[n_sp_sched]] <- list(
                name = hvac__component_name(
                    system_name,
                    "Cooling Supply Air Temp Manager"
                ),
                control_variable = "Temperature",
                schedule_name = sp_sched,
                setpoint_node_or_nodelist_name = sup_fan_out
            )
            n_sp_sched <- n_sp_sched + 1L
            sp_sched_recs[[n_sp_sched]] <- list(
                name = hvac__component_name(
                    system_name,
                    "Heating Supply Air Temp Manager"
                ),
                control_variable = "Temperature",
                schedule_name = sp_sched,
                setpoint_node_or_nodelist_name = supply_path_in
            )
        }

        # Room humidistats, cooling-coil dehumidification setpoint manager,
        # humidifier setpoint manager, and supply-RH EMS coordinate conversion.
        humidity_zones <- zones$zone_name[collapse::fmatch(
            treatment$controls$ROOM_ID,
            zones$room_id
        )]
        if (has_humidifier || has_dehum) {
            count <- length(humidity_zones)
            schedules <- humidity_names[[s]]
            checkmate::assert_character(
                humidity_zones,
                any.missing = FALSE,
                unique = TRUE
            )
            checkmate::assert_character(schedules, len = 2L * count)
            hm_names <- if (count == 1L) {
                hvac__component_name(system_name, "Humidistat")
            } else {
                hvac__component_name(
                    system_name,
                    paste(humidity_zones, "Humidistat")
                )
            }
            humidistat_name_by_sys[[s]] <- hm_names
            humidistat_zone_by_sys[[s]] <- humidity_zones
            humidistat_min_by_sys[[s]] <- schedules[seq_len(count)]
            humidistat_max_by_sys[[s]] <- schedules[count + seq_len(count)]

            if (has_dehum) {
                if (count == 1L) {
                    n_sp_sz_hum_max <- n_sp_sz_hum_max + 1L
                    sp_sz_hum_max_recs[[n_sp_sz_hum_max]] <- list(
                        name = hvac__component_name(
                            system_name,
                            "Dehumidification Setpoint Manager"
                        ),
                        setpoint_node_or_nodelist_name = cool_out,
                        control_zone_air_node_name = paste(
                            humidity_zones[[1L]],
                            "Zone Air Node"
                        )
                    )
                } else {
                    n_sp_mz_hum_max <- n_sp_mz_hum_max + 1L
                    sp_mz_hum_max_recs[[n_sp_mz_hum_max]] <- list(
                        name = hvac__component_name(
                            system_name,
                            "Dehumidification Setpoint Manager"
                        ),
                        hvac_air_loop_name = system_name,
                        minimum_setpoint_humidity_ratio = treatment$target_humidity_ratio_bounds[[
                            "minimum"
                        ]],
                        maximum_setpoint_humidity_ratio = treatment$target_humidity_ratio_bounds[[
                            "maximum"
                        ]],
                        setpoint_node_or_nodelist_name = cool_out
                    )
                }
            }
        }

        if (has_humidifier) {
            if (length(humidity_zones) == 1L) {
                n_sp_sz_hum_min <- n_sp_sz_hum_min + 1L
                sp_sz_hum_min_recs[[n_sp_sz_hum_min]] <- list(
                    name = hvac__component_name(
                        system_name,
                        "Humidification Setpoint Manager"
                    ),
                    setpoint_node_or_nodelist_name = hum_out,
                    control_zone_air_node_name = paste(
                        humidity_zones[[1L]],
                        "Zone Air Node"
                    )
                )
            } else {
                n_sp_mz_hum_min <- n_sp_mz_hum_min + 1L
                sp_mz_hum_min_recs[[n_sp_mz_hum_min]] <- list(
                    name = hvac__component_name(
                        system_name,
                        "Humidification Setpoint Manager"
                    ),
                    hvac_air_loop_name = system_name,
                    minimum_setpoint_humidity_ratio = treatment$target_humidity_ratio_bounds[[
                        "minimum"
                    ]],
                    maximum_setpoint_humidity_ratio = treatment$target_humidity_ratio_bounds[[
                        "maximum"
                    ]],
                    setpoint_node_or_nodelist_name = hum_out
                )
            }
            supply_ems <- hvac__supply_rh_ems_spec(
                treatment = treatment,
                system_name = system_name,
                schedule_name = supply_rh_names[[s]],
                humidifier_outlet_node = hum_out,
                supply_fan_outlet_node = sup_fan_out
            )
            if (length(supply_ems$specs) > 0L) {
                ems_specs_by_sys[[s]] <- supply_ems$specs
                ems_pieces[[s]] <- supply_ems$ems_provenance
            }
        }

        coil_links[[s]] <- list(
            cooling_coil = list(
                name = cool_coil_name,
                inlet = chw_in,
                outlet = chw_out,
                branch = hvac__component_name(
                    system_name,
                    "Cooling Coil ChW Branch"
                )
            ),
            heating_coil = list(
                name = heat_coil_name,
                inlet = hw_in,
                outlet = hw_out,
                branch = hvac__component_name(
                    system_name,
                    "Heating Coil HW Branch"
                )
            )
        )
    }

    fan_cv_recs <- fan_cv_recs[seq_len(n_fan_cv)]
    fan_vv_recs <- fan_vv_recs[seq_len(n_fan_vv)]
    hx_recs <- hx_recs[seq_len(n_hx)]
    hx_comments <- hx_comments[seq_len(n_hx)]
    hum_recs <- hum_recs[seq_len(n_hum)]
    hum_comments <- hum_comments[seq_len(n_hum)]
    sp_sz_cool_recs <- sp_sz_cool_recs[seq_len(n_sp_sz)]
    sp_sz_heat_recs <- sp_sz_heat_recs[seq_len(n_sp_sz)]
    sp_sched_recs <- sp_sched_recs[seq_len(n_sp_sched)]
    sp_sz_hum_max_recs <- sp_sz_hum_max_recs[seq_len(n_sp_sz_hum_max)]
    sp_mz_hum_max_recs <- sp_mz_hum_max_recs[seq_len(n_sp_mz_hum_max)]
    sp_sz_hum_min_recs <- sp_sz_hum_min_recs[seq_len(n_sp_sz_hum_min)]
    sp_mz_hum_min_recs <- sp_mz_hum_min_recs[seq_len(n_sp_mz_hum_min)]

    humidistat_name <- unlist(humidistat_name_by_sys, use.names = FALSE)
    humidistat_out <- if (length(humidistat_name) > 0L) {
        hm_values <- stats::setNames(
            list(
                humidistat_name,
                unlist(humidistat_zone_by_sys, use.names = FALSE),
                unlist(humidistat_min_by_sys, use.names = FALSE),
                unlist(humidistat_max_by_sys, use.names = FALSE)
            ),
            c("name", "zone_name", idd_meta$humidistat_rh_fields)
        )
        conv__add(NULL, model, "ZoneControl:Humidistat" := hm_values)
    } else {
        NULL
    }

    class_batches <- list(
        "Fan:ConstantVolume" = fan_cv_recs,
        "Fan:VariableVolume" = fan_vv_recs,
        "HeatExchanger:AirToAir:SensibleAndLatent" = hx_recs,
        "Humidifier:Steam:Electric" = hum_recs,
        "OutdoorAir:NodeList" = oa_nodelist_recs,
        "OutdoorAir:Mixer" = oa_mixer_recs,
        "Controller:OutdoorAir" = oa_ctrl_recs,
        "AirLoopHVAC:ControllerList" = ctrl_list_recs,
        "AirLoopHVAC:OutdoorAirSystem:EquipmentList" = oa_equip_recs,
        "AirLoopHVAC:OutdoorAirSystem" = oa_sys_recs,
        "Coil:Cooling:Water" = cool_coil_recs,
        "Coil:Heating:Water" = heat_coil_recs,
        "Controller:WaterCoil" = water_ctrl_recs,
        "AvailabilityManager:NightCycle" = avail_mgr_recs,
        "AvailabilityManagerAssignmentList" = avail_list_recs,
        "Branch" = branch_recs,
        "BranchList" = branch_list_recs,
        "AirLoopHVAC:ZoneSplitter" = splitter_recs,
        "AirLoopHVAC:ZoneMixer" = mixer_recs,
        "AirLoopHVAC:SupplyPath" = supply_path_recs,
        "AirLoopHVAC:ReturnPath" = return_path_recs,
        "AirLoopHVAC" = airloop_recs,
        "Sizing:System" = sizing_sys_recs,
        "NodeList" = nodelist_recs,
        "SetpointManager:MixedAir" = sp_mixed_recs,
        "SetpointManager:SingleZone:Cooling" = sp_sz_cool_recs,
        "SetpointManager:SingleZone:Heating" = sp_sz_heat_recs,
        "SetpointManager:Scheduled" = sp_sched_recs,
        "SetpointManager:SingleZone:Humidity:Maximum" = sp_sz_hum_max_recs,
        "SetpointManager:MultiZone:Humidity:Maximum" = sp_mz_hum_max_recs,
        "SetpointManager:SingleZone:Humidity:Minimum" = sp_sz_hum_min_recs,
        "SetpointManager:MultiZone:Humidity:Minimum" = sp_mz_hum_min_recs
    )
    specs <- hvac_direct__flatten_class_batches(class_batches)

    has_wc_comment <- which(
        !vapply(water_ctrl_comments, is.null, logical(1L))
    )
    comments_by_name <- c(
        stats::setNames(
            hx_comments,
            vapply(hx_recs, `[[`, character(1L), "name")
        ),
        stats::setNames(
            hum_comments,
            vapply(hum_recs, `[[`, character(1L), "name")
        ),
        stats::setNames(
            water_ctrl_comments[has_wc_comment],
            vapply(
                water_ctrl_recs[has_wc_comment],
                `[[`,
                character(1L),
                "name"
            )
        )
    )

    ems_specs <- unlist(ems_specs_by_sys, recursive = FALSE)
    ems_out <- if (length(ems_specs) > 0L) {
        ems__build_objects(NULL, model, ems_specs)
    } else {
        NULL
    }

    ems_pieces <- Filter(function(x) !is.null(x) && nrow(x) > 0L, ems_pieces)
    ems_provenance <- if (length(ems_pieces) > 0L) {
        data.table::rbindlist(ems_pieces)
    } else {
        ems__empty_provenance()
    }

    list(
        specs = specs,
        comments_by_name = comments_by_name,
        extra_outputs = list(humidistat_out, ems_out),
        coil_links = coil_links,
        ems_provenance = ems_provenance
    )
}

# Build shared chilled-water and hot-water boundary PlantLoops using
# PlantComponent:TemperatureSource and zero-head Pump:VariableSpeed, binding
# final two-pipe availability manager lists at birth and connecting every air
# system's cooling/heating coil on the demand side.
hvac_direct__plant_loop_objects <- function(
    model,
    sources,
    water,
    coil_links,
    two_pipe
) {
    sched <- hvac_direct__schedule_names()
    design_options <- sources[[1L]]$options
    n_water <- nrow(water)

    pump_recs <- vector("list", n_water)
    source_recs <- vector("list", n_water)
    pipe_batches <- vector("list", n_water)
    branch_batches <- vector("list", n_water)
    branch_list_batches <- vector("list", n_water)
    splitter_batches <- vector("list", n_water)
    mixer_batches <- vector("list", n_water)
    conn_list_batches <- vector("list", n_water)
    eq_list_recs <- vector("list", n_water)
    op_cool_recs <- vector("list", n_water)
    n_op_cool <- 0L
    op_heat_recs <- vector("list", n_water)
    n_op_heat <- 0L
    op_scheme_recs <- vector("list", n_water)
    nodelist_recs <- vector("list", n_water)
    sp_sched_recs <- vector("list", n_water)
    plant_loop_recs <- vector("list", n_water)
    sizing_plant_recs <- vector("list", n_water)

    for (index in seq_len(n_water)) {
        role <- water$role[[index]]
        cold <- role == "cooling"
        base <- hvac__plant_loop_name(role, expanded = FALSE)
        loop_name <- hvac__plant_loop_name(role, expanded = TRUE)
        mgr_name <- hvac__plant_temp_manager_name(role)
        prefix <- if (cold) "ChW" else "HW"
        source_name <- if (cold) {
            "DeST Water Cooling Boundary"
        } else {
            "DeST Water Heating Boundary"
        }
        coil_class <- if (cold) "Coil:Cooling:Water" else "Coil:Heating:Water"
        coils <- lapply(
            coil_links,
            `[[`,
            if (cold) "cooling_coil" else "heating_coil"
        )

        # Supply-side node and branch names.
        sup_in <- paste(base, prefix, "Supply Inlet")
        pump_out <- paste(base, prefix, "Pump Outlet")
        src_in <- paste(source_name, prefix, "Inlet")
        src_out <- paste(source_name, prefix, "Outlet")
        sup_byp_in <- paste(base, prefix, "Supply Bypass Inlet")
        sup_byp_out <- paste(base, prefix, "Supply Bypass Outlet")
        sup_out_pipe_in <- paste(base, prefix, "Supply Outlet Pipe Inlet")
        sup_out <- paste(base, prefix, "Supply Outlet")

        sup_in_br <- paste(base, prefix, "Supply Inlet Branch")
        src_br <- paste(source_name, prefix, "Branch")
        sup_byp_br <- paste(base, prefix, "Supply Bypass Branch")
        sup_out_br <- paste(base, prefix, "Supply Outlet Branch")
        sup_br_list <- paste(base, prefix, "Supply Side Branches")
        sup_splitter <- paste(base, prefix, "Supply Splitter")
        sup_mixer <- paste(base, prefix, "Supply Mixer")
        sup_conn_list <- paste(base, prefix, "Supply Side Connectors")

        # Demand-side node and branch names.
        dem_in <- paste(base, prefix, "Demand Inlet")
        dem_in_pipe_out <- paste(base, prefix, "Demand Inlet Pipe Outlet")
        dem_byp_in <- paste(base, prefix, "Demand Bypass Inlet")
        dem_byp_out <- paste(base, prefix, "Demand Bypass Outlet")
        dem_out_pipe_in <- paste(base, prefix, "Demand Outlet Pipe Inlet")
        dem_out <- paste(base, prefix, "Demand Outlet")

        dem_in_br <- paste(base, prefix, "Demand Inlet Branch")
        dem_byp_br <- paste(base, prefix, "Demand Bypass Branch")
        dem_out_br <- paste(base, prefix, "Demand Outlet Branch")
        dem_br_list <- paste(base, prefix, "Demand Side Branches")
        dem_splitter <- paste(base, prefix, "Demand Splitter")
        dem_mixer <- paste(base, prefix, "Demand Mixer")
        dem_conn_list <- paste(base, prefix, "Demand Side Connectors")

        pump_name <- paste(base, prefix, "Supply Pump")
        sup_byp_pipe <- paste(base, prefix, "Supply Side Bypass Pipe")
        sup_out_pipe <- paste(base, prefix, "Supply Outlet Pipe")
        dem_in_pipe <- paste(base, prefix, "Demand Inlet Pipe")
        dem_byp_pipe <- paste(base, prefix, "Demand Side Bypass Pipe")
        dem_out_pipe <- paste(base, prefix, "Demand Outlet Pipe")

        eq_list_name <- paste(
            base,
            if (cold) "All Chillers" else "All Equipment"
        )
        op_name <- paste(
            base,
            if (cold) "Chiller Operation All Hours" else "Operation All Hours"
        )
        op_class <- if (cold) {
            "PlantEquipmentOperation:CoolingLoad"
        } else {
            "PlantEquipmentOperation:HeatingLoad"
        }
        op_scheme_name <- paste(
            base,
            if (cold) "Chiller Operation" else "Operation"
        )
        sp_nodes_name <- paste(base, prefix, "Supply Setpoint Nodes")

        # Demand coil branches (one per air system) and dynamic BranchList /
        # Connector:Splitter / Connector:Mixer entries.
        coil_branch_names <- vapply(coils, `[[`, character(1L), "branch")
        coil_branch_recs <- lapply(coils, function(cinfo) {
            list(
                name = cinfo$branch,
                component_1_object_type = coil_class,
                component_1_name = cinfo$name,
                component_1_inlet_node_name = cinfo$inlet,
                component_1_outlet_node_name = cinfo$outlet
            )
        })

        all_dem_branches <- c(
            dem_in_br,
            coil_branch_names,
            dem_byp_br,
            dem_out_br
        )
        dem_branch_list_fields <- list(name = dem_br_list)
        for (bi in seq_along(all_dem_branches)) {
            dem_branch_list_fields[[sprintf(
                "branch_%d_name",
                bi
            )]] <- all_dem_branches[[bi]]
        }

        dem_parallel <- c(dem_byp_br, coil_branch_names)
        dem_splitter_fields <- list(
            name = dem_splitter,
            inlet_branch_name = dem_in_br
        )
        dem_mixer_fields <- list(
            name = dem_mixer,
            outlet_branch_name = dem_out_br
        )
        for (pi in seq_along(dem_parallel)) {
            dem_splitter_fields[[sprintf(
                "outlet_branch_%d_name",
                pi
            )]] <- dem_parallel[[pi]]
            dem_mixer_fields[[sprintf(
                "inlet_branch_%d_name",
                pi
            )]] <- dem_parallel[[pi]]
        }

        # Zero-head variable-speed pump introduces no invented pump electricity
        # while matching coil flow demand cleanly on prescribed water loops.
        pump_recs[[index]] <- list(
            name = pump_name,
            inlet_node_name = sup_in,
            outlet_node_name = pump_out,
            design_maximum_flow_rate = "Autosize",
            design_pump_head = 0,
            design_power_consumption = "Autosize",
            motor_efficiency = 0.9,
            fraction_of_motor_inefficiencies_to_fluid_stream = 0,
            coefficient_1_of_the_part_load_performance_curve = 0,
            coefficient_2_of_the_part_load_performance_curve = 1,
            coefficient_3_of_the_part_load_performance_curve = 0,
            coefficient_4_of_the_part_load_performance_curve = 0,
            design_minimum_flow_rate = 0,
            pump_control_type = "Intermittent"
        )
        source_recs[[index]] <- list(
            name = source_name,
            inlet_node = src_in,
            outlet_node = src_out,
            design_volume_flow_rate = "Autosize",
            temperature_specification_type = "Scheduled",
            source_temperature_schedule_name = water$schedule_name[[index]]
        )
        pipe_batches[[index]] <- list(
            list(
                name = sup_byp_pipe,
                inlet_node_name = sup_byp_in,
                outlet_node_name = sup_byp_out
            ),
            list(
                name = sup_out_pipe,
                inlet_node_name = sup_out_pipe_in,
                outlet_node_name = sup_out
            ),
            list(
                name = dem_in_pipe,
                inlet_node_name = dem_in,
                outlet_node_name = dem_in_pipe_out
            ),
            list(
                name = dem_byp_pipe,
                inlet_node_name = dem_byp_in,
                outlet_node_name = dem_byp_out
            ),
            list(
                name = dem_out_pipe,
                inlet_node_name = dem_out_pipe_in,
                outlet_node_name = dem_out
            )
        )
        branch_batches[[index]] <- c(
            coil_branch_recs,
            list(
                list(
                    name = sup_in_br,
                    component_1_object_type = "Pump:VariableSpeed",
                    component_1_name = pump_name,
                    component_1_inlet_node_name = sup_in,
                    component_1_outlet_node_name = pump_out
                ),
                list(
                    name = src_br,
                    component_1_object_type = "PlantComponent:TemperatureSource",
                    component_1_name = source_name,
                    component_1_inlet_node_name = src_in,
                    component_1_outlet_node_name = src_out
                ),
                list(
                    name = sup_byp_br,
                    component_1_object_type = "Pipe:Adiabatic",
                    component_1_name = sup_byp_pipe,
                    component_1_inlet_node_name = sup_byp_in,
                    component_1_outlet_node_name = sup_byp_out
                ),
                list(
                    name = sup_out_br,
                    component_1_object_type = "Pipe:Adiabatic",
                    component_1_name = sup_out_pipe,
                    component_1_inlet_node_name = sup_out_pipe_in,
                    component_1_outlet_node_name = sup_out
                ),
                list(
                    name = dem_in_br,
                    component_1_object_type = "Pipe:Adiabatic",
                    component_1_name = dem_in_pipe,
                    component_1_inlet_node_name = dem_in,
                    component_1_outlet_node_name = dem_in_pipe_out
                ),
                list(
                    name = dem_byp_br,
                    component_1_object_type = "Pipe:Adiabatic",
                    component_1_name = dem_byp_pipe,
                    component_1_inlet_node_name = dem_byp_in,
                    component_1_outlet_node_name = dem_byp_out
                ),
                list(
                    name = dem_out_br,
                    component_1_object_type = "Pipe:Adiabatic",
                    component_1_name = dem_out_pipe,
                    component_1_inlet_node_name = dem_out_pipe_in,
                    component_1_outlet_node_name = dem_out
                )
            )
        )
        branch_list_batches[[index]] <- list(
            list(
                name = sup_br_list,
                branch_1_name = sup_in_br,
                branch_2_name = src_br,
                branch_3_name = sup_byp_br,
                branch_4_name = sup_out_br
            ),
            dem_branch_list_fields
        )
        splitter_batches[[index]] <- list(
            list(
                name = sup_splitter,
                inlet_branch_name = sup_in_br,
                outlet_branch_1_name = src_br,
                outlet_branch_2_name = sup_byp_br
            ),
            dem_splitter_fields
        )
        mixer_batches[[index]] <- list(
            list(
                name = sup_mixer,
                outlet_branch_name = sup_out_br,
                inlet_branch_1_name = src_br,
                inlet_branch_2_name = sup_byp_br
            ),
            dem_mixer_fields
        )
        conn_list_batches[[index]] <- list(
            list(
                name = sup_conn_list,
                connector_1_object_type = "Connector:Splitter",
                connector_1_name = sup_splitter,
                connector_2_object_type = "Connector:Mixer",
                connector_2_name = sup_mixer
            ),
            list(
                name = dem_conn_list,
                connector_1_object_type = "Connector:Splitter",
                connector_1_name = dem_splitter,
                connector_2_object_type = "Connector:Mixer",
                connector_2_name = dem_mixer
            )
        )
        eq_list_recs[[index]] <- list(
            name = eq_list_name,
            equipment_1_object_type = "PlantComponent:TemperatureSource",
            equipment_1_name = source_name
        )

        op_fields <- list(
            name = op_name,
            load_range_1_lower_limit = 0,
            load_range_1_upper_limit = 1e15,
            range_1_equipment_list_name = eq_list_name
        )
        if (cold) {
            n_op_cool <- n_op_cool + 1L
            op_cool_recs[[n_op_cool]] <- op_fields
        } else {
            n_op_heat <- n_op_heat + 1L
            op_heat_recs[[n_op_heat]] <- op_fields
        }

        op_scheme_recs[[index]] <- list(
            name = op_scheme_name,
            control_scheme_1_object_type = op_class,
            control_scheme_1_name = op_name,
            control_scheme_1_schedule_name = sched$always_on
        )
        nodelist_recs[[index]] <- list(
            name = sp_nodes_name,
            node_1_name = src_out,
            node_2_name = sup_out
        )
        sp_sched_recs[[index]] <- list(
            name = mgr_name,
            control_variable = "Temperature",
            schedule_name = water$schedule_name[[index]],
            setpoint_node_or_nodelist_name = sp_nodes_name
        )

        plant_loop_fields <- list(
            name = loop_name,
            fluid_type = "Water",
            plant_equipment_operation_scheme_name = op_scheme_name,
            loop_temperature_setpoint_node_name = sup_out,
            maximum_loop_temperature = 99.9,
            minimum_loop_temperature = 0.1,
            maximum_loop_flow_rate = "Autosize",
            minimum_loop_flow_rate = 0,
            plant_loop_volume = "Autocalculate",
            plant_side_inlet_node_name = sup_in,
            plant_side_outlet_node_name = sup_out,
            plant_side_branch_list_name = sup_br_list,
            plant_side_connector_list_name = sup_conn_list,
            demand_side_inlet_node_name = dem_in,
            demand_side_outlet_node_name = dem_out,
            demand_side_branch_list_name = dem_br_list,
            demand_side_connector_list_name = dem_conn_list,
            load_distribution_scheme = "SequentialLoad",
            plant_loop_demand_calculation_scheme = "SingleSetpoint",
            common_pipe_simulation = "None"
        )
        if (isTRUE(two_pipe$active)) {
            plant_loop_fields$availability_manager_list_name <- two_pipe$loop_manager_list[[
                role
            ]]
        }
        plant_loop_recs[[index]] <- plant_loop_fields

        sizing_plant_recs[[index]] <- list(
            plant_or_condenser_loop_name = loop_name,
            loop_type = if (cold) "Cooling" else "Heating",
            design_loop_exit_temperature = if (cold) {
                design_options$chilled_water_design_setpoint_c
            } else {
                design_options$hot_water_design_setpoint_c
            },
            loop_design_temperature_difference = if (cold) 6.67 else 11
        )
    }

    class_batches <- list(
        "Pump:VariableSpeed" = pump_recs,
        "PlantComponent:TemperatureSource" = source_recs,
        "Pipe:Adiabatic" = unlist(pipe_batches, recursive = FALSE),
        "Branch" = unlist(branch_batches, recursive = FALSE),
        "BranchList" = unlist(branch_list_batches, recursive = FALSE),
        "Connector:Splitter" = unlist(splitter_batches, recursive = FALSE),
        "Connector:Mixer" = unlist(mixer_batches, recursive = FALSE),
        "ConnectorList" = unlist(conn_list_batches, recursive = FALSE),
        "PlantEquipmentList" = eq_list_recs,
        "PlantEquipmentOperation:CoolingLoad" = op_cool_recs[seq_len(
            n_op_cool
        )],
        "PlantEquipmentOperation:HeatingLoad" = op_heat_recs[seq_len(
            n_op_heat
        )],
        "PlantEquipmentOperationSchemes" = op_scheme_recs,
        "NodeList" = nodelist_recs,
        "SetpointManager:Scheduled" = sp_sched_recs,
        "PlantLoop" = plant_loop_recs,
        "Sizing:Plant" = sizing_plant_recs
    )
    hvac_direct__flatten_class_batches(class_batches)
}

# Build the complete direct EnergyPlus HVAC graph on `model` from canonical
# `sources` and `water` descriptors in a single pass and commit all objects in
# one conv__commit_outputs() call. Returns a typed EMS provenance data.table
# matching `ems__empty_provenance()`.
hvac_direct__build <- function(
    model,
    sources,
    water,
    humidity_names,
    supply_rh_names,
    available_classes = NULL
) {
    checkmate::assert_class(model, "Idf")
    if (is.null(available_classes)) {
        available_classes <- hvac_direct__assert_capabilities(model, sources)
    }
    idd_meta <- hvac_direct__idd_meta(model, sources, available_classes)
    two_pipe <- hvac__two_pipe_availability(model, sources)
    common_specs <- hvac_direct__common_specs(model)
    zone_built <- hvac_direct__zone_objects(model, sources, idd_meta)
    air_built <- hvac_direct__air_system_objects(
        model = model,
        sources = sources,
        zone_nodes_by_sys = zone_built$zone_nodes,
        humidity_names = humidity_names,
        supply_rh_names = supply_rh_names,
        two_pipe = two_pipe,
        idd_meta = idd_meta
    )
    plant_specs <- hvac_direct__plant_loop_objects(
        model = model,
        sources = sources,
        water = water,
        coil_links = air_built$coil_links,
        two_pipe = two_pipe
    )
    # Expand common, air-system, and plant-loop specs in one conv__add() pass
    # instead of ~50 per-class IDD expansions.
    loop_out <- hvac_direct__add_specs(
        model = model,
        specs = c(common_specs, air_built$specs, plant_specs),
        comments_by_name = air_built$comments_by_name
    )

    combined <- conv__combine_outputs(
        c(
            list(two_pipe$objects, loop_out),
            zone_built$outputs,
            air_built$extra_outputs
        )
    )
    conv__commit_outputs(model, combined)

    air_built$ems_provenance
}
