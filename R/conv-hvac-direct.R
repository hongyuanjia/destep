# Pure-R native direct HVAC graph generator. Builds the final EnergyPlus air,
# zone, terminal, air-treatment, and water-boundary plant objects directly from
# canonical source descriptors in a single pass through conv-eplusr's unified
# deferred spec-to-records seam, returning a conv__result() bundle with strict
# (id, class)-keyed comments and zero in-place mutations on `model`.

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

# Shared hot-water plant loop design temperature difference [K], consumed by
# both Sizing:Plant and Coil:Heating:Water so coil UA autosizing matches the
# prescribed 60 / 49 C hot-water boundary loop.
HVAC_DIRECT_HOT_WATER_DESIGN_DELTA_T <- 11

# Constant schedule names shared by native direct HVAC objects.
hvac_direct__schedule_names <- function() {
    list(
        type_limits = "DeST HVAC Any Number",
        always_on = "DeST HVAC Always On",
        dual_setpoint_control = "DeST HVAC Dual Setpoint Control Type"
    )
}

# Scan all canonical system descriptors in a single pass, verify target
# EnergyPlus IDD class capabilities, and pre-resolve version-dependent IDD
# field metadata once per build with zero duplicated feature scanning or
# repeated model$definition() queries.
hvac_direct__target_profile <- function(model, sources) {
    has_single_cav <- FALSE
    has_single_no_reheat <- FALSE
    has_single_reheat <- FALSE
    has_multi_no_reheat <- FALSE
    has_multi_reheat <- FALSE
    has_recovery <- FALSE
    has_humidifier <- FALSE
    has_humidity_control <- FALSE
    has_single_humidity <- FALSE
    has_multi_humidity <- FALSE
    has_supply_rh_ems <- FALSE

    for (d in sources) {
        zones <- hvac__descriptor_zones(d)
        reheat <- zones$terminal_has_reheat
        if (d$path == "single_zone_cav") {
            has_single_cav <- TRUE
            if (isTRUE(reheat[[1L]])) {
                has_single_reheat <- TRUE
            } else {
                has_single_no_reheat <- TRUE
            }
        } else {
            if (any(!reheat)) {
                has_multi_no_reheat <- TRUE
            }
            if (any(reheat)) {
                has_multi_reheat <- TRUE
            }
        }
        if (identical(d$recovery$type, "Sensible")) {
            has_recovery <- TRUE
        }
        sys_humidifier <- !identical(d$air_treatment$target_type, "None")
        sys_humidity <- sys_humidifier ||
            identical(d$air_treatment$dehumidification, "native_cooling_coil")
        if (sys_humidifier) {
            has_humidifier <- TRUE
        }
        if (sys_humidity) {
            has_humidity_control <- TRUE
            if (nrow(zones) == 1L) {
                has_single_humidity <- TRUE
            } else {
                has_multi_humidity <- TRUE
            }
        }
        if (
            identical(
                d$air_treatment$supply_humidity_control,
                "ems_minimum_rh"
            )
        ) {
            has_supply_rh_ems <- TRUE
        }
    }

    available <- model$class_name(all = TRUE)
    use_uncontrolled <- "AirTerminal:SingleDuct:Uncontrolled" %in% available
    single_no_reheat_cls <- if (use_uncontrolled) {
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

    eq_fields <- conv__idd_class_schema(
        model,
        "ZoneHVAC:EquipmentList"
    )$field_name
    hx_has_75 <- if (has_recovery) {
        hx_fields <- conv__idd_class_schema(
            model,
            "HeatExchanger:AirToAir:SensibleAndLatent"
        )$field_name
        "Sensible Effectiveness at 75% Heating Air Flow" %in% hx_fields
    } else {
        FALSE
    }
    humidistat_rh_fields <- if (has_humidity_control) {
        conv__idd_field_names(model, "ZoneControl:Humidistat", c(3L, 4L))
    } else {
        NULL
    }

    list(
        available_classes = available,
        use_uncontrolled = use_uncontrolled,
        eq_has_seq_fraction = "Zone Equipment 1 Sequential Cooling Fraction" %in%
            eq_fields,
        hx_has_75_fields = hx_has_75,
        humidistat_rh_fields = humidistat_rh_fields,
        features = list(
            has_single_cav = has_single_cav,
            has_single_no_reheat = has_single_no_reheat,
            has_single_reheat = has_single_reheat,
            has_multi_no_reheat = has_multi_no_reheat,
            has_multi_reheat = has_multi_reheat,
            has_recovery = has_recovery,
            has_humidifier = has_humidifier,
            has_humidity_control = has_humidity_control,
            has_single_humidity = has_single_humidity,
            has_multi_humidity = has_multi_humidity,
            has_supply_rh_ems = has_supply_rh_ems
        )
    )
}

# Flatten preallocated per-subsystem spec and comment chunks into one paired
# (specs, comments) input for conv__records_from_specs(), returning comments =
# NULL when no subsystem emitted any object comment.
hvac_direct__flatten_spec_chunks <- function(
    spec_chunks,
    comment_chunks = NULL
) {
    n_chunks <- length(spec_chunks)
    if (n_chunks == 0L) {
        return(list(specs = list(), comments = NULL))
    }
    lens <- lengths(spec_chunks)
    total <- sum(lens)
    if (total == 0L) {
        return(list(specs = list(), comments = NULL))
    }

    specs <- vector("list", total)
    spec_names <- character(total)
    has_comments <- !is.null(comment_chunks) &&
        any(!vapply(comment_chunks, is.null, logical(1L)))
    comments <- if (has_comments) vector("list", total) else NULL

    pos <- 0L
    for (i in seq_len(n_chunks)) {
        len_i <- lens[[i]]
        if (len_i == 0L) {
            next
        }
        idx <- pos + seq_len(len_i)
        chunk <- spec_chunks[[i]]
        specs[idx] <- chunk
        spec_names[idx] <- names(chunk)
        if (has_comments && !is.null(comment_chunks[[i]])) {
            comments[idx] <- comment_chunks[[i]]
        }
        pos <- pos + len_i
    }
    names(specs) <- spec_names
    list(specs = specs, comments = comments)
}

# Build missing shared simulation-control, sizing, and constant HVAC schedule
# records once across all air systems through conv__records_from_specs(). Never
# mutates an existing SimulationControl on `model`; to_idf() lifts physical
# HVAC SimulationControl emission upward and passes include_simulation_control =
# FALSE, while standalone callers emit it only when absent on `model`.
hvac_direct__common_records <- function(
    model,
    include_simulation_control = TRUE
) {
    sched <- hvac_direct__schedule_names()
    existing_classes <- model$class_name()

    specs <- vector("list", 5L)
    spec_names <- character(5L)
    n_specs <- 0L
    push_spec <- function(cls, fields) {
        n_specs <<- n_specs + 1L
        specs[[n_specs]] <<- fields
        spec_names[[n_specs]] <<- cls
    }

    if (
        isTRUE(include_simulation_control) &&
            !"SimulationControl" %in% existing_classes
    ) {
        push_spec(
            "SimulationControl",
            list(
                do_zone_sizing_calculation = "Yes",
                do_system_sizing_calculation = "Yes",
                do_plant_sizing_calculation = "Yes",
                run_simulation_for_sizing_periods = "Yes",
                run_simulation_for_weather_file_run_periods = "Yes"
            )
        )
    }

    if (!"Sizing:Parameters" %in% existing_classes) {
        # Apply a 1.25 heating sizing factor (standard EnergyPlus safety margin
        # against cold-weather and morning pick-up coil under-sizing) while
        # keeping cooling_sizing_factor = 1 so source design airflows and
        # cooling capacities are preserved without artificial oversizing.
        push_spec(
            "Sizing:Parameters",
            list(
                heating_sizing_factor = 1.25,
                cooling_sizing_factor = 1,
                timesteps_in_averaging_window = 12L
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
        push_spec(
            "SizingPeriod:WeatherFileDays",
            list(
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
    }

    existing_limits <- if ("ScheduleTypeLimits" %in% existing_classes) {
        unname(model$object_name(class = "ScheduleTypeLimits", simplify = TRUE))
    } else {
        character()
    }
    if (!sched$type_limits %in% existing_limits) {
        push_spec("ScheduleTypeLimits", list(name = sched$type_limits))
    }

    existing_const <- if ("Schedule:Constant" %in% existing_classes) {
        unname(model$object_name(class = "Schedule:Constant", simplify = TRUE))
    } else {
        character()
    }
    const_names <- character()
    const_vals <- numeric()
    if (!sched$always_on %in% existing_const) {
        const_names <- c(const_names, sched$always_on)
        const_vals <- c(const_vals, 1)
    }
    if (!sched$dual_setpoint_control %in% existing_const) {
        const_names <- c(const_names, sched$dual_setpoint_control)
        const_vals <- c(const_vals, 4)
    }
    if (length(const_names) > 0L) {
        push_spec(
            "Schedule:Constant",
            list(
                name = const_names,
                schedule_type_limits_name = sched$type_limits,
                hourly_value = const_vals
            )
        )
    }

    if (n_specs == 0L) {
        return(NULL)
    }
    specs <- specs[seq_len(n_specs)]
    names(specs) <- spec_names[seq_len(n_specs)]
    conv__records_from_specs(model, specs)
}

# Build all zone-level terminal, air-distribution, exhaust-fan, equipment-list,
# thermostat, and Sizing:Zone deferred records across all air systems in one
# conv__records_from_specs() pass with strict (id, class)-keyed comments.
# Returns the deferred record bundle plus per-system node vectors needed to
# wire AirLoopHVAC splitters, mixers, and setpoint managers.
hvac_direct__zone_records <- function(model, sources, target_profile) {
    sched <- hvac_direct__schedule_names()
    n_systems <- length(sources)
    zone_counts <- vapply(
        sources,
        function(d) nrow(hvac__descriptor_zones(d)),
        integer(1L)
    )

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
                hvac__descriptor_system(d)$cooling_design_supply_temperature_c[[
                    1L
                ]]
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

    all_zones <- data.table::rbindlist(lapply(sources, hvac__descriptor_zones))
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
    # spec per active terminal class.
    is_sz_unctrl <- is_single_cav &
        !has_reheat &
        target_profile$use_uncontrolled
    is_sz_cv_nr <- is_single_cav &
        !has_reheat &
        !target_profile$use_uncontrolled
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

    # At most 11 terminal/coil/ADU specs plus 8 shared per-zone classes.
    specs <- vector("list", 19L)
    spec_names <- character(19L)
    spec_comments <- vector("list", 19L)
    n_specs <- 0L
    has_comments <- FALSE
    push_spec <- function(cls, fields, comment = NULL) {
        n_specs <<- n_specs + 1L
        specs[[n_specs]] <<- fields
        spec_names[[n_specs]] <<- cls
        if (!is.null(comment)) {
            spec_comments[[n_specs]] <<- comment
            has_comments <<- TRUE
        }
    }

    idx <- which(is_sz_unctrl)
    if (length(idx) > 0L) {
        push_spec(
            "AirTerminal:SingleDuct:Uncontrolled",
            list(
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
        push_spec(
            "AirTerminal:SingleDuct:ConstantVolume:NoReheat",
            list(
                name = term_names,
                availability_schedule_name = NULL,
                air_inlet_node_name = splitter_out[idx],
                air_outlet_node_name = zone_inlet[idx],
                maximum_air_flow_rate = max_flow[idx]
            )
        )
        push_spec(
            "ZoneHVAC:AirDistributionUnit",
            list(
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
        push_spec(
            "Coil:Heating:Electric",
            list(
                name = coil_names,
                availability_schedule_name = NULL,
                efficiency = 1,
                nominal_capacity = term_cap[idx],
                air_inlet_node_name = splitter_out[idx],
                air_outlet_node_name = zone_inlet[idx]
            ),
            comment = coil_comments
        )
        push_spec(
            "AirTerminal:SingleDuct:ConstantVolume:Reheat",
            list(
                name = term_names,
                availability_schedule_name = NULL,
                air_outlet_node_name = zone_inlet[idx],
                air_inlet_node_name = splitter_out[idx],
                maximum_air_flow_rate = max_flow[idx],
                reheat_coil_object_type = "Coil:Heating:Electric",
                reheat_coil_name = coil_names
            )
        )
        push_spec(
            "ZoneHVAC:AirDistributionUnit",
            list(
                name = paste(zone_name[idx], "Terminal Air Distribution Unit"),
                air_distribution_unit_outlet_node_name = zone_inlet[idx],
                air_terminal_object_type = "AirTerminal:SingleDuct:ConstantVolume:Reheat",
                air_terminal_name = term_names
            )
        )
    }

    idx <- which(is_mz_vav_nr)
    if (length(idx) > 0L) {
        term_names <- paste(zone_name[idx], "VAV")
        push_spec(
            "AirTerminal:SingleDuct:VAV:NoReheat",
            list(
                name = term_names,
                availability_schedule_name = NULL,
                air_outlet_node_name = zone_inlet[idx],
                air_inlet_node_name = splitter_out[idx],
                maximum_air_flow_rate = max_flow[idx],
                zone_minimum_air_flow_input_method = "FixedFlowRate",
                constant_minimum_air_flow_fraction = 0.2,
                fixed_minimum_air_flow_rate = min_flow[idx]
            )
        )
        push_spec(
            "ZoneHVAC:AirDistributionUnit",
            list(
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
        push_spec(
            "Coil:Heating:Electric",
            list(
                name = coil_names,
                availability_schedule_name = availability[idx],
                efficiency = 1,
                nominal_capacity = term_cap[idx],
                air_inlet_node_name = damper_out,
                air_outlet_node_name = zone_inlet[idx]
            )
        )
        push_spec(
            "AirTerminal:SingleDuct:VAV:Reheat",
            list(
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
            )
        )
        push_spec(
            "ZoneHVAC:AirDistributionUnit",
            list(
                name = paste(zone_name[idx], "ATU"),
                air_distribution_unit_outlet_node_name = zone_inlet[idx],
                air_terminal_object_type = "AirTerminal:SingleDuct:VAV:Reheat",
                air_terminal_name = term_names
            )
        )
    }

    # Build version-aware ZoneHVAC:EquipmentList columns once using pre-resolved
    # target-profile metadata so 9.0.1 (no fraction fields), 9.1.0 (numeric
    # fraction fields), and >= 9.2.0 (schedule-name fraction fields) all
    # validate cleanly.
    eq_list_name <- paste(zone_name, "Equipment")
    eq_list_fields <- list(
        name = eq_list_name,
        load_distribution_scheme = "SequentialLoad",
        zone_equipment_1_object_type = eq1_type,
        zone_equipment_1_name = eq1_name,
        zone_equipment_1_cooling_sequence = 1L,
        zone_equipment_1_heating_or_no_load_sequence = 1L
    )
    if (target_profile$eq_has_seq_fraction) {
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

    push_spec(
        "Fan:ZoneExhaust",
        list(
            name = exhaust_fan_name,
            availability_schedule_name = availability,
            fan_total_efficiency = exh_eff,
            pressure_rise = exh_dp,
            maximum_flow_rate = oa_flow,
            air_inlet_node_name = exhaust_node,
            air_outlet_node_name = exhaust_outlet,
            end_use_subcategory = "General"
        )
    )
    push_spec("ZoneHVAC:EquipmentList", eq_list_fields)
    push_spec(
        "ZoneHVAC:EquipmentConnections",
        list(
            zone_name = zone_name,
            zone_conditioning_equipment_list_name = eq_list_name,
            zone_air_inlet_node_or_nodelist_name = zone_inlet,
            zone_air_exhaust_node_or_nodelist_name = exhaust_node,
            zone_air_node_name = zone_air_node,
            zone_return_air_node_or_nodelist_name = zone_return
        )
    )
    push_spec(
        "ThermostatSetpoint:DualSetpoint",
        list(
            name = dual_sp_name,
            heating_setpoint_temperature_schedule_name = all_zones$heating_schedule,
            cooling_setpoint_temperature_schedule_name = all_zones$cooling_schedule
        )
    )
    push_spec(
        "ZoneControl:Thermostat",
        list(
            name = paste(zone_name, "Thermostat"),
            zone_or_zonelist_name = zone_name,
            control_type_schedule_name = sched$dual_setpoint_control,
            control_1_object_type = "ThermostatSetpoint:DualSetpoint",
            control_1_name = dual_sp_name
        )
    )
    push_spec(
        "DesignSpecification:OutdoorAir",
        list(
            name = dsoa_name,
            outdoor_air_method = "Flow/Zone",
            outdoor_air_flow_per_person = 0,
            outdoor_air_flow_per_zone_floor_area = 0,
            outdoor_air_flow_per_zone = oa_flow
        )
    )
    push_spec(
        "DesignSpecification:ZoneAirDistribution",
        list(
            name = dszad_name,
            zone_air_distribution_effectiveness_in_cooling_mode = 1,
            zone_air_distribution_effectiveness_in_heating_mode = 1
        )
    )
    push_spec(
        "Sizing:Zone",
        list(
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

    specs <- specs[seq_len(n_specs)]
    names(specs) <- spec_names[seq_len(n_specs)]
    records <- conv__records_from_specs(
        model,
        specs,
        comments = if (has_comments) spec_comments[seq_len(n_specs)] else NULL
    )

    zone_nodes <- vector("list", n_systems)
    for (s in seq_len(n_systems)) {
        rows <- collapse::whichv(sys_idx, s)
        zone_nodes[[s]] <- list(
            splitter_outlets = splitter_out[rows],
            zone_inlets = zone_inlet[rows],
            zone_returns = zone_return[rows],
            exhaust_outlets = exhaust_outlet[rows]
        )
    }

    list(records = records, zone_nodes = zone_nodes)
}

# Build a version-aware HeatExchanger:AirToAir:SensibleAndLatent record using
# pre-resolved target-profile metadata (EnergyPlus >= 24.1 removed 75%-flow
# fields).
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

# Construct the immutable per-system airside topology context (feature flags,
# flow rates, component types, and node names) shared across all airside
# subsystem emitters so node wiring stays defined in one single place.
hvac_direct__air_system_context <- function(descriptor, zone_nodes) {
    system <- hvac__descriptor_system(descriptor)
    zones <- hvac__descriptor_zones(descriptor)
    path <- descriptor$path
    recovery <- descriptor$recovery
    treatment <- descriptor$air_treatment

    is_single_cav <- path == "single_zone_cav"
    is_multi_cav <- path == "multizone_cav"
    is_vav <- path == "multizone_vav"
    has_recovery <- identical(recovery$type, "Sensible")
    has_humidifier <- !identical(treatment$target_type, "None")
    has_dehum <- identical(treatment$dehumidification, "native_cooling_coil")

    system_name <- hvac__system_name(system$ac_system_id[[1L]])
    mixed_out <- hvac__component_name(system_name, "Mixed Air Outlet")
    cool_out <- hvac__component_name(system_name, "Cooling Coil Outlet")
    heat_out <- hvac__component_name(system_name, "Heating Coil Outlet")
    hum_out <- hvac__component_name(system_name, "Humidifier Outlet")

    # Single-zone CAV orders Heating Coil before Cooling Coil; multizone orders
    # Cooling Coil before Heating Coil.
    if (is_single_cav) {
        heat_air_in <- mixed_out
        cool_air_in <- heat_out
        coils_out <- cool_out
    } else {
        cool_air_in <- mixed_out
        heat_air_in <- cool_out
        coils_out <- heat_out
    }

    list(
        descriptor = descriptor,
        system = system,
        zones = zones,
        options = descriptor$options,
        path = path,
        recovery = recovery,
        treatment = treatment,
        zone_nodes = zone_nodes,
        is_single_cav = is_single_cav,
        is_multi_cav = is_multi_cav,
        is_vav = is_vav,
        has_recovery = has_recovery,
        has_humidifier = has_humidifier,
        has_dehum = has_dehum,
        system_name = system_name,
        availability = system$availability_schedule[[1L]],
        max_supply_flow = system$maximum_supply_flow_m3_s[[1L]],
        min_supply_flow = system$minimum_supply_flow_m3_s[[1L]],
        return_flow = system$return_air_capacity_m3_s[[1L]],
        nodes = list(
            air_loop_inlet = hvac__component_name(
                system_name,
                "Air Loop Inlet"
            ),
            ret_fan_out = hvac__component_name(
                system_name,
                "Return Fan Outlet"
            ),
            oa_inlet = hvac__component_name(system_name, "Outdoor Air Inlet"),
            relief_out = hvac__component_name(
                system_name,
                "Relief Air Outlet"
            ),
            mixed_out = mixed_out,
            cool_out = cool_out,
            heat_out = heat_out,
            hum_out = hum_out,
            sup_fan_out = hvac__component_name(
                system_name,
                "Supply Fan Outlet"
            ),
            supply_path_in = hvac__component_name(
                system_name,
                "Supply Path Inlet"
            ),
            return_air_out = hvac__component_name(
                system_name,
                "Return Air Outlet"
            ),
            chw_in = hvac__component_name(
                system_name,
                "Cooling Coil ChW Inlet"
            ),
            chw_out = hvac__component_name(
                system_name,
                "Cooling Coil ChW Outlet"
            ),
            hw_in = hvac__component_name(system_name, "Heating Coil HW Inlet"),
            hw_out = hvac__component_name(
                system_name,
                "Heating Coil HW Outlet"
            ),
            heat_air_in = heat_air_in,
            cool_air_in = cool_air_in,
            coils_out = coils_out,
            sup_fan_in = if (has_humidifier) hum_out else coils_out
        ),
        components = list(
            ret_fan_name = hvac__component_name(system_name, "Return Fan"),
            sup_fan_name = hvac__component_name(system_name, "Supply Fan"),
            ret_fan_type = if (is_vav) {
                "Fan:VariableVolume"
            } else {
                "Fan:ConstantVolume"
            },
            sup_fan_type = if (is_vav) {
                "Fan:VariableVolume"
            } else {
                "Fan:ConstantVolume"
            },
            oa_sys_name = hvac__component_name(system_name, "OA System"),
            cool_coil_name = hvac__component_name(system_name, "Cooling Coil"),
            heat_coil_name = hvac__component_name(system_name, "Heating Coil"),
            cool_ctrl_name = hvac__component_name(
                system_name,
                "Cooling Coil Controller"
            ),
            heat_ctrl_name = hvac__component_name(
                system_name,
                "Heating Coil Controller"
            ),
            hum_name = hvac__component_name(system_name, "Humidifier")
        )
    )
}

# Build central return and draw-through supply fan specs for one air system.
hvac_direct__air_fan_specs <- function(ctx) {
    options <- ctx$options
    nodes <- ctx$nodes
    comp <- ctx$components

    ret_fan_fields <- list(
        name = comp$ret_fan_name,
        availability_schedule_name = ctx$availability,
        fan_total_efficiency = options$return_fan_total_efficiency,
        pressure_rise = options$return_fan_delta_pressure_pa,
        maximum_flow_rate = ctx$return_flow,
        motor_efficiency = options$return_fan_motor_efficiency,
        motor_in_airstream_fraction = options$return_fan_motor_in_air_fraction,
        air_inlet_node_name = nodes$air_loop_inlet,
        air_outlet_node_name = nodes$ret_fan_out
    )
    if (comp$ret_fan_type == "Fan:VariableVolume") {
        ret_fan_fields$fan_power_minimum_flow_rate_input_method <- "Fraction"
        ret_fan_fields$fan_power_minimum_flow_fraction <- 0
        ret_fan_fields$fan_power_coefficient_1 <- options$return_fan_power_coefficient_1
        ret_fan_fields$fan_power_coefficient_2 <- options$return_fan_power_coefficient_2
        ret_fan_fields$fan_power_coefficient_3 <- options$return_fan_power_coefficient_3
        ret_fan_fields$fan_power_coefficient_4 <- options$return_fan_power_coefficient_4
        ret_fan_fields$fan_power_coefficient_5 <- options$return_fan_power_coefficient_5
    }

    sup_fan_fields <- list(
        name = comp$sup_fan_name,
        availability_schedule_name = ctx$availability,
        fan_total_efficiency = options$supply_fan_total_efficiency,
        pressure_rise = options$supply_fan_delta_pressure_pa,
        maximum_flow_rate = ctx$max_supply_flow,
        motor_efficiency = options$supply_fan_motor_efficiency,
        motor_in_airstream_fraction = options$supply_fan_motor_in_air_fraction,
        air_inlet_node_name = nodes$sup_fan_in,
        air_outlet_node_name = nodes$sup_fan_out
    )
    if (comp$sup_fan_type == "Fan:VariableVolume") {
        sup_fan_fields$fan_power_minimum_flow_rate_input_method <- "FixedFlowRate"
        sup_fan_fields$fan_power_minimum_air_flow_rate <- ctx$min_supply_flow
        sup_fan_fields$fan_power_coefficient_1 <- options$supply_fan_power_coefficient_1
        sup_fan_fields$fan_power_coefficient_2 <- options$supply_fan_power_coefficient_2
        sup_fan_fields$fan_power_coefficient_3 <- options$supply_fan_power_coefficient_3
        sup_fan_fields$fan_power_coefficient_4 <- options$supply_fan_power_coefficient_4
        sup_fan_fields$fan_power_coefficient_5 <- options$supply_fan_power_coefficient_5
    }

    list(
        specs = stats::setNames(
            list(ret_fan_fields, sup_fan_fields),
            c(comp$ret_fan_type, comp$sup_fan_type)
        ),
        comments = NULL
    )
}

# Build the outdoor-air mixer, controller, optional sensible heat recovery (with
# (id, class)-aligned comment), and OA equipment/system wrapper specs for one
# air system.
hvac_direct__oa_recovery_specs <- function(ctx, target_profile) {
    system_name <- ctx$system_name
    nodes <- ctx$nodes
    system <- ctx$system

    oa_mixer_in <- nodes$oa_inlet
    oa_equip_name <- hvac__component_name(system_name, "OA System Equipment")
    oa_mixer_name <- hvac__component_name(system_name, "OA Mixing Box")
    oa_ctrl_name <- hvac__component_name(system_name, "OA Controller")
    oa_ctrl_list <- hvac__component_name(system_name, "OA System Controllers")

    n_cap <- if (ctx$has_recovery) 7L else 6L
    specs <- vector("list", n_cap)
    spec_names <- character(n_cap)
    comments <- if (ctx$has_recovery) vector("list", n_cap) else NULL
    pos <- 0L
    push_spec <- function(cls, fields, comment = NULL) {
        pos <<- pos + 1L
        specs[[pos]] <<- fields
        spec_names[[pos]] <<- cls
        if (!is.null(comment)) {
            comments[[pos]] <<- comment
        }
    }

    if (ctx$has_recovery) {
        hr_sup_out <- hvac__component_name(
            system_name,
            "Heat Recovery Supply Outlet"
        )
        hr_exh_out <- hvac__component_name(
            system_name,
            "Heat Recovery Relief Outlet"
        )
        checkmate::assert_character(
            ctx$zone_nodes$exhaust_outlets,
            len = 1L,
            any.missing = FALSE,
            .var.name = "single-zone heat-recovery exhaust outlet"
        )
        hr_record <- hvac_direct__heat_recovery_record(
            system_name = system_name,
            recovery = ctx$recovery,
            oa_inlet = nodes$oa_inlet,
            hr_supply_outlet = hr_sup_out,
            exhaust_inlet = ctx$zone_nodes$exhaust_outlets[[1L]],
            hr_exhaust_outlet = hr_exh_out,
            has_75_fields = target_profile$hx_has_75_fields
        )
        push_spec(
            "HeatExchanger:AirToAir:SensibleAndLatent",
            hr_record,
            comment = list(c(
                "DeST HEAT_RECOVER=2; equal seasonal sensible maxima retained.",
                ctx$recovery$target_assumptions
            ))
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

    push_spec(
        "OutdoorAir:NodeList",
        list(node_or_nodelist_name_1 = nodes$oa_inlet)
    )
    push_spec(
        "OutdoorAir:Mixer",
        list(
            name = oa_mixer_name,
            mixed_air_node_name = nodes$mixed_out,
            outdoor_air_stream_node_name = oa_mixer_in,
            relief_air_stream_node_name = nodes$relief_out,
            return_air_stream_node_name = nodes$ret_fan_out
        )
    )
    push_spec(
        "Controller:OutdoorAir",
        list(
            name = oa_ctrl_name,
            relief_air_outlet_node_name = nodes$relief_out,
            return_air_node_name = nodes$ret_fan_out,
            mixed_air_node_name = nodes$mixed_out,
            actuator_node_name = nodes$oa_inlet,
            minimum_outdoor_air_flow_rate = system$outdoor_air_flow_m3_s[[1L]],
            maximum_outdoor_air_flow_rate = system$maximum_outdoor_air_flow_m3_s[[
                1L
            ]],
            economizer_control_type = system$economizer_type[[1L]],
            economizer_control_action_type = "ModulateFlow",
            lockout_type = "NoLockout",
            minimum_limit_type = "FixedMinimum"
        )
    )
    push_spec(
        "AirLoopHVAC:ControllerList",
        list(
            name = oa_ctrl_list,
            controller_1_object_type = "Controller:OutdoorAir",
            controller_1_name = oa_ctrl_name
        )
    )
    push_spec("AirLoopHVAC:OutdoorAirSystem:EquipmentList", oa_equip)
    push_spec(
        "AirLoopHVAC:OutdoorAirSystem",
        list(
            name = ctx$components$oa_sys_name,
            controller_list_name = oa_ctrl_list,
            outdoor_air_equipment_list_name = oa_equip_name
        )
    )

    names(specs) <- spec_names
    list(specs = specs, comments = comments)
}

# Build the cooling/heating water coils, coil controllers, optional electric
# steam humidifier, main air-loop branch, availability manager, zone
# splitter/mixer, supply/return paths, and AirLoopHVAC specs with strict
# per-spec comments. Returns specs, comments, and the coil_link descriptor
# needed to wire shared plant loops.
hvac_direct__main_branch_and_coil_specs <- function(ctx, two_pipe, sched) {
    system_name <- ctx$system_name
    nodes <- ctx$nodes
    comp <- ctx$components
    options <- ctx$options
    zone_nodes <- ctx$zone_nodes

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

    n_cap <- if (ctx$has_humidifier) 15L else 14L
    specs <- vector("list", n_cap)
    spec_names <- character(n_cap)
    has_any_comment <- ctx$has_humidifier || ctx$has_dehum
    comments <- if (has_any_comment) vector("list", n_cap) else NULL
    pos <- 0L
    push_spec <- function(cls, fields, comment = NULL) {
        pos <<- pos + 1L
        specs[[pos]] <<- fields
        spec_names[[pos]] <<- cls
        if (!is.null(comment)) {
            comments[[pos]] <<- comment
        }
    }

    # Assemble Main Branch slots in exact physical air-flow sequence.
    branch_slots <- vector("list", if (ctx$has_humidifier) 6L else 5L)
    branch_slots[[1L]] <- list(
        type = comp$ret_fan_type,
        name = comp$ret_fan_name,
        inlet = nodes$air_loop_inlet,
        outlet = nodes$ret_fan_out
    )
    branch_slots[[2L]] <- list(
        type = "AirLoopHVAC:OutdoorAirSystem",
        name = comp$oa_sys_name,
        inlet = nodes$ret_fan_out,
        outlet = nodes$mixed_out
    )
    if (ctx$is_single_cav) {
        branch_slots[[3L]] <- list(
            type = "Coil:Heating:Water",
            name = comp$heat_coil_name,
            inlet = nodes$heat_air_in,
            outlet = nodes$heat_out
        )
        branch_slots[[4L]] <- list(
            type = "Coil:Cooling:Water",
            name = comp$cool_coil_name,
            inlet = nodes$cool_air_in,
            outlet = nodes$cool_out
        )
    } else {
        branch_slots[[3L]] <- list(
            type = "Coil:Cooling:Water",
            name = comp$cool_coil_name,
            inlet = nodes$cool_air_in,
            outlet = nodes$cool_out
        )
        branch_slots[[4L]] <- list(
            type = "Coil:Heating:Water",
            name = comp$heat_coil_name,
            inlet = nodes$heat_air_in,
            outlet = nodes$heat_out
        )
    }
    next_slot <- 5L
    if (ctx$has_humidifier) {
        branch_slots[[next_slot]] <- list(
            type = "Humidifier:Steam:Electric",
            name = comp$hum_name,
            inlet = nodes$coils_out,
            outlet = nodes$hum_out
        )
        next_slot <- next_slot + 1L
        push_spec(
            "Humidifier:Steam:Electric",
            list(
                name = comp$hum_name,
                availability_schedule_name = ctx$availability,
                rated_capacity = "Autosize",
                rated_power = "Autosize",
                rated_fan_power = 0,
                standby_power = 0,
                air_inlet_node_name = nodes$coils_out,
                air_outlet_node_name = nodes$hum_out
            ),
            comment = list(hum_comment)
        )
    }
    branch_slots[[next_slot]] <- list(
        type = comp$sup_fan_type,
        name = comp$sup_fan_name,
        inlet = nodes$sup_fan_in,
        outlet = nodes$sup_fan_out
    )

    main_branch_name <- hvac__component_name(system_name, "Main Branch")
    n_slots <- length(branch_slots)
    main_branch_fields <- vector("list", 1L + 4L * n_slots)
    main_branch_names <- character(1L + 4L * n_slots)
    main_branch_fields[[1L]] <- main_branch_name
    main_branch_names[[1L]] <- "name"
    for (idx in seq_len(n_slots)) {
        slot <- branch_slots[[idx]]
        base_pos <- 1L + 4L * (idx - 1L)
        main_branch_fields[[base_pos + 1L]] <- slot$type
        main_branch_names[[base_pos + 1L]] <- sprintf(
            "component_%d_object_type",
            idx
        )
        main_branch_fields[[base_pos + 2L]] <- slot$name
        main_branch_names[[base_pos + 2L]] <- sprintf("component_%d_name", idx)
        main_branch_fields[[base_pos + 3L]] <- slot$inlet
        main_branch_names[[base_pos + 3L]] <- sprintf(
            "component_%d_inlet_node_name",
            idx
        )
        main_branch_fields[[base_pos + 4L]] <- slot$outlet
        main_branch_names[[base_pos + 4L]] <- sprintf(
            "component_%d_outlet_node_name",
            idx
        )
    }
    names(main_branch_fields) <- main_branch_names

    ctrl_list_name <- hvac__component_name(system_name, "Controllers")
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

    n_zones <- length(zone_nodes$splitter_outlets)
    splitter_fields <- vector("list", 2L + n_zones)
    splitter_names <- character(2L + n_zones)
    splitter_fields[[1L]] <- splitter_name
    splitter_names[[1L]] <- "name"
    splitter_fields[[2L]] <- nodes$supply_path_in
    splitter_names[[2L]] <- "inlet_node_name"
    mixer_fields <- vector("list", 2L + n_zones)
    mixer_names <- character(2L + n_zones)
    mixer_fields[[1L]] <- mixer_name
    mixer_names[[1L]] <- "name"
    mixer_fields[[2L]] <- nodes$return_air_out
    mixer_names[[2L]] <- "outlet_node_name"
    for (zi in seq_len(n_zones)) {
        splitter_fields[[2L + zi]] <- zone_nodes$splitter_outlets[[zi]]
        splitter_names[[2L + zi]] <- sprintf("outlet_%d_node_name", zi)
        mixer_fields[[2L + zi]] <- zone_nodes$zone_returns[[zi]]
        mixer_names[[2L + zi]] <- sprintf("inlet_%d_node_name", zi)
    }
    names(splitter_fields) <- splitter_names
    names(mixer_fields) <- mixer_names

    push_spec(
        "AirLoopHVAC:ControllerList",
        list(
            name = ctrl_list_name,
            controller_1_object_type = "Controller:WaterCoil",
            controller_1_name = if (ctx$is_single_cav) {
                comp$heat_ctrl_name
            } else {
                comp$cool_ctrl_name
            },
            controller_2_object_type = "Controller:WaterCoil",
            controller_2_name = if (ctx$is_single_cav) {
                comp$cool_ctrl_name
            } else {
                comp$heat_ctrl_name
            }
        )
    )

    # Bind final coil availability at birth: shared two-pipe schedules when
    # active, otherwise blank (cooling) / system availability (heating).
    push_spec(
        "Coil:Cooling:Water",
        list(
            name = comp$cool_coil_name,
            availability_schedule_name = if (isTRUE(two_pipe$active)) {
                two_pipe$coil_schedule$cooling
            } else {
                NULL
            },
            design_water_flow_rate = "Autosize",
            design_air_flow_rate = ctx$max_supply_flow,
            design_inlet_water_temperature = "Autosize",
            design_inlet_air_temperature = "Autosize",
            design_outlet_air_temperature = "Autosize",
            design_inlet_air_humidity_ratio = "Autosize",
            design_outlet_air_humidity_ratio = "Autosize",
            water_inlet_node_name = nodes$chw_in,
            water_outlet_node_name = nodes$chw_out,
            air_inlet_node_name = nodes$cool_air_in,
            air_outlet_node_name = nodes$cool_out,
            type_of_analysis = "DetailedAnalysis",
            heat_exchanger_configuration = "CrossFlow"
        )
    )
    push_spec(
        "Coil:Heating:Water",
        list(
            name = comp$heat_coil_name,
            availability_schedule_name = if (isTRUE(two_pipe$active)) {
                two_pipe$coil_schedule$heating
            } else {
                ctx$availability
            },
            u_factor_times_area_value = "Autosize",
            maximum_water_flow_rate = "Autosize",
            water_inlet_node_name = nodes$hw_in,
            water_outlet_node_name = nodes$hw_out,
            air_inlet_node_name = nodes$heat_air_in,
            air_outlet_node_name = nodes$heat_out,
            performance_input_method = "UFactorTimesAreaAndDesignWaterFlowRate",
            rated_inlet_water_temperature = options$hot_water_design_setpoint_c,
            rated_inlet_air_temperature = 16.6,
            rated_outlet_water_temperature = options$hot_water_design_setpoint_c -
                HVAC_DIRECT_HOT_WATER_DESIGN_DELTA_T,
            rated_outlet_air_temperature = 32.2,
            rated_ratio_for_air_and_water_convection = options$heating_coil_rated_air_water_convection_ratio
        )
    )

    # Emit final Controller:WaterCoil control variable and dehumidification
    # comment at birth instead of patching post-commit.
    push_spec(
        "Controller:WaterCoil",
        list(
            name = comp$cool_ctrl_name,
            control_variable = if (ctx$has_dehum) {
                "TemperatureAndHumidityRatio"
            } else {
                "Temperature"
            },
            action = "Reverse",
            actuator_variable = "Flow",
            sensor_node_name = nodes$cool_out,
            actuator_node_name = nodes$chw_in,
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        ),
        comment = if (ctx$has_dehum) list(dehum_comment) else NULL
    )
    push_spec(
        "Controller:WaterCoil",
        list(
            name = comp$heat_ctrl_name,
            control_variable = "Temperature",
            action = "Normal",
            actuator_variable = "Flow",
            sensor_node_name = nodes$heat_out,
            actuator_node_name = nodes$hw_in,
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        )
    )

    push_spec(
        "AvailabilityManager:NightCycle",
        list(
            name = avail_mgr_name,
            applicability_schedule_name = sched$always_on,
            fan_schedule_name = ctx$availability,
            control_type = "StayOff",
            thermostat_tolerance = 0.2,
            cycling_run_time_control_type = "FixedRunTime",
            cycling_run_time = 3600
        )
    )
    push_spec(
        "AvailabilityManagerAssignmentList",
        list(
            name = avail_list_name,
            availability_manager_1_object_type = "AvailabilityManager:NightCycle",
            availability_manager_1_name = avail_mgr_name
        )
    )
    push_spec("Branch", main_branch_fields)
    push_spec(
        "BranchList",
        list(name = branch_list_name, branch_1_name = main_branch_name)
    )
    push_spec("AirLoopHVAC:ZoneSplitter", splitter_fields)
    push_spec("AirLoopHVAC:ZoneMixer", mixer_fields)
    push_spec(
        "AirLoopHVAC:SupplyPath",
        list(
            name = supply_path_name,
            supply_air_path_inlet_node_name = nodes$supply_path_in,
            component_1_object_type = "AirLoopHVAC:ZoneSplitter",
            component_1_name = splitter_name
        )
    )
    push_spec(
        "AirLoopHVAC:ReturnPath",
        list(
            name = return_path_name,
            return_air_path_outlet_node_name = nodes$return_air_out,
            component_1_object_type = "AirLoopHVAC:ZoneMixer",
            component_1_name = mixer_name
        )
    )
    push_spec(
        "AirLoopHVAC",
        list(
            name = system_name,
            controller_list_name = ctrl_list_name,
            availability_manager_list_name = avail_list_name,
            design_supply_air_flow_rate = ctx$max_supply_flow,
            branch_list_name = branch_list_name,
            supply_side_inlet_node_name = nodes$air_loop_inlet,
            demand_side_outlet_node_name = nodes$return_air_out,
            demand_side_inlet_node_names = nodes$supply_path_in,
            supply_side_outlet_node_names = nodes$sup_fan_out
        )
    )

    names(specs) <- spec_names
    list(
        specs = specs,
        comments = comments,
        coil_link = list(
            cooling_coil = list(
                name = comp$cool_coil_name,
                inlet = nodes$chw_in,
                outlet = nodes$chw_out,
                branch = hvac__component_name(
                    system_name,
                    "Cooling Coil ChW Branch"
                )
            ),
            heating_coil = list(
                name = comp$heat_coil_name,
                inlet = nodes$hw_in,
                outlet = nodes$hw_out,
                branch = hvac__component_name(
                    system_name,
                    "Heating Coil HW Branch"
                )
            )
        )
    )
}

# Compute saturation humidity ratio [kg_w/kg_da] at dry-bulb temperature
# `temp_c` [C] and standard barometric pressure `pressure_pa` [Pa].
hvac_direct__sat_humidity_ratio <- function(temp_c, pressure_pa = 101325) {
    p_ws <- 611.2 * exp(17.67 * temp_c / (temp_c + 243.5))
    0.621945 * p_ws / max(pressure_pa - p_ws, 1e-6)
}

# Derive Sizing:System cooling leaving-coil design air temperature [C] and
# sub-saturated humidity ratio [kg_w/kg_da] by subtracting analytical
# draw-through fan heat gain from `cool_design_t`, bounded safely above the
# chilled-water design temperature (+1 K) without exceeding `cool_design_t`.
hvac_direct__cooling_sizing_air_state <- function(cool_design_t, options) {
    f_heat_sup <- options$supply_fan_motor_efficiency +
        (1 - options$supply_fan_motor_efficiency) *
            options$supply_fan_motor_in_air_fraction
    f_heat_ret <- options$return_fan_motor_efficiency +
        (1 - options$return_fan_motor_efficiency) *
            options$return_fan_motor_in_air_fraction
    # Divide total airstream fan work per unit airflow [Pa = J/m3] by standard
    # dry-air volumetric heat capacity rho * c_p = 1.204 kg/m3 * 1006 J/(kg*K)
    # at 20 C / 101325 Pa to obtain the draw-through temperature rise [K].
    delta_t_fan <- ((options$supply_fan_delta_pressure_pa *
        f_heat_sup /
        options$supply_fan_total_efficiency) +
        (options$return_fan_delta_pressure_pa *
            f_heat_ret /
            options$return_fan_total_efficiency)) /
        (1.204 * 1006)
    cool_sizing_t <- min(
        cool_design_t,
        max(
            cool_design_t - delta_t_fan,
            options$chilled_water_design_setpoint_c + 1.0
        )
    )
    # Cap cooling design supply humidity at the 0.008 kg_w/kg_da EnergyPlus
    # reference and at 0.9 * W_sat(cool_sizing_t) to guarantee a sub-saturated
    # coil leaving state when fan-heat adjustment lowers cool_sizing_t.
    cool_sizing_w <- min(
        0.008,
        0.9 * hvac_direct__sat_humidity_ratio(cool_sizing_t)
    )
    list(temperature_c = cool_sizing_t, humidity_ratio = cool_sizing_w)
}

# Build Sizing:System, Mixed Air NodeList, SetpointManager:MixedAir, and
# path-specific supply temperature setpoint manager specs for one air system.
hvac_direct__temp_setpoint_specs <- function(ctx) {
    system_name <- ctx$system_name
    system <- ctx$system
    options <- ctx$options
    nodes <- ctx$nodes

    mixed_nodes_name <- hvac__component_name(system_name, "Mixed Air Nodes")
    heating_flow_ratio <- if (ctx$is_vav) {
        ctx$min_supply_flow / ctx$max_supply_flow
    } else {
        1
    }
    oa_flow <- system$outdoor_air_flow_m3_s[[1L]]
    cool_design_t <- system$cooling_design_supply_temperature_c[[1L]]
    cool_sizing <- hvac_direct__cooling_sizing_air_state(cool_design_t, options)
    # Size cooling coils for 100% outdoor air whenever an economizer can admit
    # full outdoor air or fixed design OA reaches >= 99.9% of maximum supply
    # flow (0.1% tolerance for unit-converted 100% OA systems).
    full_oa_cooling <- system$economizer_type[[1L]] != "NoEconomizer" ||
        oa_flow >= ctx$max_supply_flow * 0.999
    # Size heating coils for 100% outdoor air when minimum supply flow is at or
    # below minimum OA flow within a 0.1% floating-point boundary tolerance.
    full_oa_heating <- ctx$min_supply_flow <= oa_flow * 1.001
    heat_design_t <- if (ctx$is_single_cav) {
        options$heating_coil_design_setpoint_c
    } else {
        10
    }

    supply_sp <- if (ctx$is_single_cav) {
        ctrl_zone <- ctx$zones$zone_name[[1L]]
        zone_air_node <- paste(ctrl_zone, "Zone Air Node")
        zone_inlet <- ctx$zone_nodes$zone_inlets[[1L]]
        list(
            "SetpointManager:SingleZone:Cooling" = list(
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
                setpoint_node_or_nodelist_name = nodes$sup_fan_out
            ),
            "SetpointManager:SingleZone:Heating" = list(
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
                setpoint_node_or_nodelist_name = nodes$supply_path_in
            )
        )
    } else {
        sp_sched <- system$supply_temperature_schedule[[1L]]
        list(
            "SetpointManager:Scheduled" = list(
                name = c(
                    hvac__component_name(
                        system_name,
                        "Cooling Supply Air Temp Manager"
                    ),
                    hvac__component_name(
                        system_name,
                        "Heating Supply Air Temp Manager"
                    )
                ),
                control_variable = "Temperature",
                schedule_name = sp_sched,
                setpoint_node_or_nodelist_name = c(
                    nodes$sup_fan_out,
                    nodes$supply_path_in
                )
            )
        )
    }

    base_specs <- list(
        "Sizing:System" = list(
            airloop_name = system_name,
            type_of_load_to_size_on = "Sensible",
            design_outdoor_air_flow_rate = system$outdoor_air_flow_m3_s[[1L]],
            central_heating_maximum_system_air_flow_ratio = heating_flow_ratio,
            preheat_design_temperature = 7.2,
            preheat_design_humidity_ratio = 0.008,
            precool_design_temperature = 11,
            precool_design_humidity_ratio = 0.008,
            central_cooling_design_supply_air_temperature = cool_sizing$temperature_c,
            central_heating_design_supply_air_temperature = heat_design_t,
            type_of_zone_sum_to_use = "NonCoincident",
            `100_outdoor_air_in_cooling` = if (full_oa_cooling) "Yes" else "No",
            `100_outdoor_air_in_heating` = if (full_oa_heating) "Yes" else "No",
            central_cooling_design_supply_air_humidity_ratio = cool_sizing$humidity_ratio,
            central_heating_design_supply_air_humidity_ratio = 0.008,
            cooling_supply_air_flow_rate_method = "Flow/System",
            cooling_supply_air_flow_rate = ctx$max_supply_flow,
            heating_supply_air_flow_rate_method = "DesignDay",
            heating_supply_air_flow_rate = 0,
            system_outdoor_air_method = "ZoneSum",
            zone_maximum_outdoor_air_fraction = 1,
            cooling_design_capacity_method = "CoolingDesignCapacity",
            cooling_design_capacity = "Autosize",
            heating_design_capacity_method = "HeatingDesignCapacity",
            heating_design_capacity = "Autosize",
            central_cooling_capacity_control_method = "OnOff"
        ),
        "NodeList" = list(
            name = mixed_nodes_name,
            node_1_name = nodes$cool_out,
            node_2_name = nodes$mixed_out
        ),
        "SetpointManager:MixedAir" = list(
            name = c(
                hvac__component_name(
                    system_name,
                    "Cooling Coil Air Temp Manager"
                ),
                hvac__component_name(
                    system_name,
                    "Heating Coil Air Temp Manager"
                )
            ),
            control_variable = "Temperature",
            reference_setpoint_node_name = c(
                nodes$sup_fan_out,
                nodes$supply_path_in
            ),
            fan_inlet_node_name = nodes$sup_fan_in,
            fan_outlet_node_name = nodes$sup_fan_out,
            setpoint_node_or_nodelist_name = c(
                mixed_nodes_name,
                nodes$heat_out
            )
        )
    )

    list(specs = c(base_specs, supply_sp), comments = NULL)
}

# Build humidity setpoint manager specs and collect humidistat column vectors
# and supply-RH EMS specs/provenance directly from the canonical system
# descriptor (`humidity_schedule_names` and `supply_rh_schedule_name`).
hvac_direct__humidity_and_ems_specs <- function(ctx) {
    system_name <- ctx$system_name
    treatment <- ctx$treatment
    zones <- ctx$zones
    nodes <- ctx$nodes

    specs <- vector("list", 2L)
    spec_names <- character(2L)
    n_specs <- 0L
    push_spec <- function(cls, fields) {
        n_specs <<- n_specs + 1L
        specs[[n_specs]] <<- fields
        spec_names[[n_specs]] <<- cls
    }

    humidistat <- NULL
    ems_specs <- NULL
    ems_provenance <- NULL

    humidity_zones <- zones$zone_name[collapse::fmatch(
        treatment$controls$ROOM_ID,
        zones$room_id
    )]
    if (ctx$has_humidifier || ctx$has_dehum) {
        count <- length(humidity_zones)
        schedules <- ctx$descriptor$humidity_schedule_names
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
        humidistat <- list(
            name = hm_names,
            zone = humidity_zones,
            min_sched = schedules[seq_len(count)],
            max_sched = schedules[count + seq_len(count)]
        )

        if (ctx$has_dehum) {
            if (count == 1L) {
                push_spec(
                    "SetpointManager:SingleZone:Humidity:Maximum",
                    list(
                        name = hvac__component_name(
                            system_name,
                            "Dehumidification Setpoint Manager"
                        ),
                        setpoint_node_or_nodelist_name = nodes$cool_out,
                        control_zone_air_node_name = paste(
                            humidity_zones[[1L]],
                            "Zone Air Node"
                        )
                    )
                )
            } else {
                push_spec(
                    "SetpointManager:MultiZone:Humidity:Maximum",
                    list(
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
                        setpoint_node_or_nodelist_name = nodes$cool_out
                    )
                )
            }
        }
    }

    if (ctx$has_humidifier) {
        if (length(humidity_zones) == 1L) {
            push_spec(
                "SetpointManager:SingleZone:Humidity:Minimum",
                list(
                    name = hvac__component_name(
                        system_name,
                        "Humidification Setpoint Manager"
                    ),
                    setpoint_node_or_nodelist_name = nodes$hum_out,
                    control_zone_air_node_name = paste(
                        humidity_zones[[1L]],
                        "Zone Air Node"
                    )
                )
            )
        } else {
            push_spec(
                "SetpointManager:MultiZone:Humidity:Minimum",
                list(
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
                    setpoint_node_or_nodelist_name = nodes$hum_out
                )
            )
        }
        supply_ems <- hvac__supply_rh_ems_spec(
            treatment = treatment,
            system_name = system_name,
            schedule_name = ctx$descriptor$supply_rh_schedule_name,
            humidifier_outlet_node = nodes$hum_out,
            supply_fan_outlet_node = nodes$sup_fan_out
        )
        if (length(supply_ems$specs) > 0L) {
            ems_specs <- supply_ems$specs
            ems_provenance <- supply_ems$ems_provenance
        }
    }

    out_specs <- if (n_specs > 0L) {
        stats::setNames(specs[seq_len(n_specs)], spec_names[seq_len(n_specs)])
    } else {
        list()
    }

    list(
        specs = out_specs,
        humidistat = humidistat,
        ems_specs = ems_specs,
        ems_provenance = ems_provenance
    )
}

# Build all air-loop systems and ZoneControl:Humidistat objects as unified
# deferred long-table records by dispatching each canonical system descriptor
# through the five pure per-subsystem spec builders, flattening into one
# conv__records_from_specs() call with strict (id, class)-keyed comments, and
# compiling supply-RH EMS directly into flat long-table records.
hvac_direct__air_system_records <- function(
    model,
    sources,
    zone_nodes_by_sys,
    two_pipe,
    target_profile
) {
    sched <- hvac_direct__schedule_names()
    n_systems <- length(sources)

    # 5 subsystem spec chunks per air system plus 1 optional ZoneControl:Humidistat chunk.
    spec_chunks <- vector("list", 5L * n_systems + 1L)
    comment_chunks <- vector("list", 5L * n_systems + 1L)
    coil_links <- vector("list", n_systems)
    humidistat_parts <- vector("list", n_systems)
    ems_specs_by_sys <- vector("list", n_systems)
    ems_pieces <- vector("list", n_systems)

    for (s in seq_len(n_systems)) {
        ctx <- hvac_direct__air_system_context(
            sources[[s]],
            zone_nodes_by_sys[[s]]
        )
        base <- 5L * (s - 1L)
        fans <- hvac_direct__air_fan_specs(ctx)
        oa <- hvac_direct__oa_recovery_specs(ctx, target_profile)
        main <- hvac_direct__main_branch_and_coil_specs(ctx, two_pipe, sched)
        temp <- hvac_direct__temp_setpoint_specs(ctx)
        hum <- hvac_direct__humidity_and_ems_specs(ctx)

        spec_chunks[[base + 1L]] <- fans$specs
        spec_chunks[[base + 2L]] <- oa$specs
        if (!is.null(oa$comments)) {
            comment_chunks[[base + 2L]] <- oa$comments
        }
        spec_chunks[[base + 3L]] <- main$specs
        if (!is.null(main$comments)) {
            comment_chunks[[base + 3L]] <- main$comments
        }
        spec_chunks[[base + 4L]] <- temp$specs
        spec_chunks[[base + 5L]] <- hum$specs

        coil_links[[s]] <- main$coil_link
        if (!is.null(hum$humidistat)) {
            humidistat_parts[[s]] <- hum$humidistat
        }
        if (!is.null(hum$ems_specs)) {
            ems_specs_by_sys[[s]] <- hum$ems_specs
        }
        if (!is.null(hum$ems_provenance)) {
            ems_pieces[[s]] <- hum$ems_provenance
        }
    }

    active_hm <- Filter(Negate(is.null), humidistat_parts)
    if (length(active_hm) > 0L) {
        hm_values <- stats::setNames(
            list(
                unlist(lapply(active_hm, `[[`, "name"), use.names = FALSE),
                unlist(lapply(active_hm, `[[`, "zone"), use.names = FALSE),
                unlist(lapply(active_hm, `[[`, "min_sched"), use.names = FALSE),
                unlist(lapply(active_hm, `[[`, "max_sched"), use.names = FALSE)
            ),
            c("name", "zone_name", target_profile$humidistat_rh_fields)
        )
        spec_chunks[[5L * n_systems + 1L]] <- list(
            "ZoneControl:Humidistat" = hm_values
        )
    }

    flat <- hvac_direct__flatten_spec_chunks(spec_chunks, comment_chunks)
    records <- conv__records_from_specs(
        model,
        flat$specs,
        comments = flat$comments
    )

    ems_specs <- unlist(ems_specs_by_sys, recursive = FALSE)
    ems_records <- if (length(ems_specs) > 0L) {
        ems__compile_records(ems_specs)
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
        records = records,
        ems_records = ems_records,
        coil_links = coil_links,
        ems_provenance = ems_provenance
    )
}

# Build shared chilled-water and hot-water boundary PlantLoops as deferred
# long-table records using PlantComponent:TemperatureSource and zero-head
# Pump:VariableSpeed, binding final two-pipe availability manager lists at
# birth and connecting every air system's cooling/heating coil on the demand
# side through conv__records_from_specs().
hvac_direct__plant_loop_records <- function(
    model,
    sources,
    water,
    coil_links,
    two_pipe
) {
    sched <- hvac_direct__schedule_names()
    design_options <- sources[[1L]]$options
    n_water <- nrow(water)

    loop_chunks <- vector("list", n_water)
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
        coil_names <- vapply(coils, `[[`, character(1L), "name")
        coil_inlets <- vapply(coils, `[[`, character(1L), "inlet")
        coil_outlets <- vapply(coils, `[[`, character(1L), "outlet")

        all_dem_branches <- c(
            dem_in_br,
            coil_branch_names,
            dem_byp_br,
            dem_out_br
        )
        n_dem_br <- length(all_dem_branches)
        dem_branch_list_fields <- vector("list", 1L + n_dem_br)
        dem_branch_list_names <- character(1L + n_dem_br)
        dem_branch_list_fields[[1L]] <- dem_br_list
        dem_branch_list_names[[1L]] <- "name"
        for (bi in seq_len(n_dem_br)) {
            dem_branch_list_fields[[1L + bi]] <- all_dem_branches[[bi]]
            dem_branch_list_names[[1L + bi]] <- sprintf("branch_%d_name", bi)
        }
        names(dem_branch_list_fields) <- dem_branch_list_names

        dem_parallel <- c(dem_byp_br, coil_branch_names)
        n_dem_par <- length(dem_parallel)
        dem_splitter_fields <- vector("list", 2L + n_dem_par)
        dem_splitter_names <- character(2L + n_dem_par)
        dem_splitter_fields[[1L]] <- dem_splitter
        dem_splitter_names[[1L]] <- "name"
        dem_splitter_fields[[2L]] <- dem_in_br
        dem_splitter_names[[2L]] <- "inlet_branch_name"
        dem_mixer_fields <- vector("list", 2L + n_dem_par)
        dem_mixer_names <- character(2L + n_dem_par)
        dem_mixer_fields[[1L]] <- dem_mixer
        dem_mixer_names[[1L]] <- "name"
        dem_mixer_fields[[2L]] <- dem_out_br
        dem_mixer_names[[2L]] <- "outlet_branch_name"
        for (pi in seq_len(n_dem_par)) {
            dem_splitter_fields[[2L + pi]] <- dem_parallel[[pi]]
            dem_splitter_names[[2L + pi]] <- sprintf(
                "outlet_branch_%d_name",
                pi
            )
            dem_mixer_fields[[2L + pi]] <- dem_parallel[[pi]]
            dem_mixer_names[[2L + pi]] <- sprintf("inlet_branch_%d_name", pi)
        }
        names(dem_splitter_fields) <- dem_splitter_names
        names(dem_mixer_fields) <- dem_mixer_names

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

        loop_chunks[[index]] <- stats::setNames(
            list(
                # Zero-head variable-speed pump introduces no invented pump
                # electricity while matching coil flow demand cleanly.
                list(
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
                ),
                list(
                    name = source_name,
                    inlet_node = src_in,
                    outlet_node = src_out,
                    design_volume_flow_rate = "Autosize",
                    temperature_specification_type = "Scheduled",
                    source_temperature_schedule_name = water$schedule_name[[
                        index
                    ]]
                ),
                list(
                    name = c(
                        sup_byp_pipe,
                        sup_out_pipe,
                        dem_in_pipe,
                        dem_byp_pipe,
                        dem_out_pipe
                    ),
                    inlet_node_name = c(
                        sup_byp_in,
                        sup_out_pipe_in,
                        dem_in,
                        dem_byp_in,
                        dem_out_pipe_in
                    ),
                    outlet_node_name = c(
                        sup_byp_out,
                        sup_out,
                        dem_in_pipe_out,
                        dem_byp_out,
                        dem_out
                    )
                ),
                list(
                    name = c(
                        coil_branch_names,
                        sup_in_br,
                        src_br,
                        sup_byp_br,
                        sup_out_br,
                        dem_in_br,
                        dem_byp_br,
                        dem_out_br
                    ),
                    component_1_object_type = c(
                        rep.int(coil_class, length(coil_branch_names)),
                        "Pump:VariableSpeed",
                        "PlantComponent:TemperatureSource",
                        rep.int("Pipe:Adiabatic", 5L)
                    ),
                    component_1_name = c(
                        coil_names,
                        pump_name,
                        source_name,
                        sup_byp_pipe,
                        sup_out_pipe,
                        dem_in_pipe,
                        dem_byp_pipe,
                        dem_out_pipe
                    ),
                    component_1_inlet_node_name = c(
                        coil_inlets,
                        sup_in,
                        src_in,
                        sup_byp_in,
                        sup_out_pipe_in,
                        dem_in,
                        dem_byp_in,
                        dem_out_pipe_in
                    ),
                    component_1_outlet_node_name = c(
                        coil_outlets,
                        pump_out,
                        src_out,
                        sup_byp_out,
                        sup_out,
                        dem_in_pipe_out,
                        dem_byp_out,
                        dem_out
                    )
                ),
                list(
                    name = sup_br_list,
                    branch_1_name = sup_in_br,
                    branch_2_name = src_br,
                    branch_3_name = sup_byp_br,
                    branch_4_name = sup_out_br
                ),
                dem_branch_list_fields,
                list(
                    name = sup_splitter,
                    inlet_branch_name = sup_in_br,
                    outlet_branch_1_name = src_br,
                    outlet_branch_2_name = sup_byp_br
                ),
                dem_splitter_fields,
                list(
                    name = sup_mixer,
                    outlet_branch_name = sup_out_br,
                    inlet_branch_1_name = src_br,
                    inlet_branch_2_name = sup_byp_br
                ),
                dem_mixer_fields,
                list(
                    name = c(sup_conn_list, dem_conn_list),
                    connector_1_object_type = "Connector:Splitter",
                    connector_1_name = c(sup_splitter, dem_splitter),
                    connector_2_object_type = "Connector:Mixer",
                    connector_2_name = c(sup_mixer, dem_mixer)
                ),
                list(
                    name = eq_list_name,
                    equipment_1_object_type = "PlantComponent:TemperatureSource",
                    equipment_1_name = source_name
                ),
                list(
                    name = op_name,
                    load_range_1_lower_limit = 0,
                    load_range_1_upper_limit = 1e15,
                    range_1_equipment_list_name = eq_list_name
                ),
                list(
                    name = op_scheme_name,
                    control_scheme_1_object_type = op_class,
                    control_scheme_1_name = op_name,
                    control_scheme_1_schedule_name = sched$always_on
                ),
                list(
                    name = sp_nodes_name,
                    node_1_name = src_out,
                    node_2_name = sup_out
                ),
                list(
                    name = mgr_name,
                    control_variable = "Temperature",
                    schedule_name = water$schedule_name[[index]],
                    setpoint_node_or_nodelist_name = sp_nodes_name
                ),
                plant_loop_fields,
                list(
                    plant_or_condenser_loop_name = loop_name,
                    loop_type = if (cold) "Cooling" else "Heating",
                    design_loop_exit_temperature = if (cold) {
                        design_options$chilled_water_design_setpoint_c
                    } else {
                        design_options$hot_water_design_setpoint_c
                    },
                    loop_design_temperature_difference = if (cold) {
                        6.67
                    } else {
                        HVAC_DIRECT_HOT_WATER_DESIGN_DELTA_T
                    }
                )
            ),
            c(
                "Pump:VariableSpeed",
                "PlantComponent:TemperatureSource",
                "Pipe:Adiabatic",
                "Branch",
                "BranchList",
                "BranchList",
                "Connector:Splitter",
                "Connector:Splitter",
                "Connector:Mixer",
                "Connector:Mixer",
                "ConnectorList",
                "PlantEquipmentList",
                op_class,
                "PlantEquipmentOperationSchemes",
                "NodeList",
                "SetpointManager:Scheduled",
                "PlantLoop",
                "Sizing:Plant"
            )
        )
    }

    flat <- hvac_direct__flatten_spec_chunks(loop_chunks)
    conv__records_from_specs(model, flat$specs)
}

# Build the complete direct EnergyPlus HVAC graph from canonical `sources` and
# `water` descriptors in a single pass through conv-eplusr's unified deferred
# record seam with zero in-place mutations on `model`. When compile = TRUE
# (default), compiles all records in one batched conv__compile_records() pass
# into $objects; when compile = FALSE, returns unexpanded $records for
# inclusion in to_idf()'s single unified conv__load().
hvac_direct__build <- function(
    model,
    sources,
    water,
    target_profile = NULL,
    include_simulation_control = TRUE,
    compile = TRUE
) {
    checkmate::assert_class(model, "Idf")
    checkmate::assert_flag(include_simulation_control)
    checkmate::assert_flag(compile)
    if (is.null(target_profile)) {
        target_profile <- hvac_direct__target_profile(model, sources)
    }
    two_pipe <- hvac__two_pipe_availability(model, sources, compile = FALSE)
    common_records <- hvac_direct__common_records(
        model,
        include_simulation_control = include_simulation_control
    )
    zone_built <- hvac_direct__zone_records(model, sources, target_profile)
    air_built <- hvac_direct__air_system_records(
        model = model,
        sources = sources,
        zone_nodes_by_sys = zone_built$zone_nodes,
        two_pipe = two_pipe,
        target_profile = target_profile
    )
    plant_records <- hvac_direct__plant_loop_records(
        model = model,
        sources = sources,
        water = water,
        coil_links = air_built$coil_links,
        two_pipe = two_pipe
    )

    ems_records <- if (
        !is.null(air_built$ems_records) && nrow(air_built$ems_records) > 0L
    ) {
        air_built$ems_records
    } else {
        NULL
    }
    all_records <- Filter(
        Negate(is.null),
        list(
            two_pipe$records,
            common_records,
            air_built$records,
            plant_records,
            zone_built$records,
            ems_records
        )
    )
    if (length(all_records) == 0L) {
        all_records <- NULL
    }

    if (isTRUE(compile)) {
        objects <- if (!is.null(all_records)) {
            conv__compile_records(model, all_records)
        } else {
            NULL
        }
        return(conv__result(
            objects = objects,
            records = NULL,
            facts = list(ems_provenance = air_built$ems_provenance),
            audit = list(ems_provenance = air_built$ems_provenance)
        ))
    }

    conv__result(
        objects = NULL,
        records = all_records,
        facts = list(ems_provenance = air_built$ems_provenance),
        audit = list(ems_provenance = air_built$ems_provenance)
    )
}
