# Pure-R native direct HVAC graph generator. Builds the final EnergyPlus air,
# zone, terminal, air-treatment, and water-boundary plant objects directly from
# canonical source descriptors without HVACTemplate:* objects, temporary
# DistrictCooling/DistrictHeating placeholders, or external ExpandObjects.

# Constant schedule names shared by native direct HVAC objects.
hvac_direct__schedule_names <- function() {
    list(
        type_limits = "DeST HVAC Any Number",
        always_on = "DeST HVAC Always On",
        dual_setpoint_control = "DeST HVAC Dual Setpoint Control Type"
    )
}

# Verify that the target EnergyPlus IDD provides every direct class required by
# the selected source paths and air-treatment features.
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
    invisible(model)
}

# Add shared simulation-control, sizing, and constant HVAC schedules once
# across all air systems.
hvac_direct__add_common <- function(model) {
    sched <- hvac_direct__schedule_names()
    existing_classes <- model$class_name()

    if ("SimulationControl" %in% existing_classes) {
        model$objects_in_class("SimulationControl")[[1L]]$set(
            do_zone_sizing_calculation = "Yes",
            do_system_sizing_calculation = "Yes",
            do_plant_sizing_calculation = "Yes",
            run_simulation_for_sizing_periods = "Yes",
            run_simulation_for_weather_file_run_periods = "Yes"
        )
    } else {
        model$add(
            SimulationControl = list(
                do_zone_sizing_calculation = "Yes",
                do_system_sizing_calculation = "Yes",
                do_plant_sizing_calculation = "Yes",
                run_simulation_for_sizing_periods = "Yes",
                run_simulation_for_weather_file_run_periods = "Yes"
            )
        )
    }

    if (!"Sizing:Parameters" %in% existing_classes) {
        model$add(
            `Sizing:Parameters` = list(
                heating_sizing_factor = 1,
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
        model$add(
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
    }

    existing_limits <- if ("ScheduleTypeLimits" %in% existing_classes) {
        unname(model$object_name(class = "ScheduleTypeLimits", simplify = TRUE))
    } else {
        character()
    }
    if (!sched$type_limits %in% existing_limits) {
        model$add(ScheduleTypeLimits = list(name = sched$type_limits))
    }

    existing_const <- if ("Schedule:Constant" %in% existing_classes) {
        unname(model$object_name(class = "Schedule:Constant", simplify = TRUE))
    } else {
        character()
    }
    if (!sched$always_on %in% existing_const) {
        model$add(
            `Schedule:Constant` = list(
                name = sched$always_on,
                schedule_type_limits_name = sched$type_limits,
                hourly_value = 1
            )
        )
    }
    if (!sched$dual_setpoint_control %in% existing_const) {
        model$add(
            `Schedule:Constant` = list(
                name = sched$dual_setpoint_control,
                schedule_type_limits_name = sched$type_limits,
                hourly_value = 4
            )
        )
    }
    invisible(model)
}

# Build version-aware ZoneHVAC:EquipmentList fields so 9.0.1 (no fraction
# fields), 9.1.0 (numeric fraction fields), and >= 9.2.0 (schedule-name
# fraction fields) all validate cleanly at level = "final".
hvac_direct__equipment_list_record <- function(
    model,
    zone_name,
    eq1_type,
    eq1_name,
    exhaust_fan_name
) {
    eq_fields <- model$definition("ZoneHVAC:EquipmentList")$field_name()
    record <- list(
        name = paste(zone_name, "Equipment"),
        load_distribution_scheme = "SequentialLoad",
        zone_equipment_1_object_type = eq1_type,
        zone_equipment_1_name = eq1_name,
        zone_equipment_1_cooling_sequence = 1L,
        zone_equipment_1_heating_or_no_load_sequence = 1L
    )
    if ("Zone Equipment 1 Sequential Cooling Fraction" %in% eq_fields) {
        record$zone_equipment_1_sequential_cooling_fraction <- 1
        record$zone_equipment_1_sequential_heating_fraction <- 1
    }
    record$zone_equipment_2_object_type <- "Fan:ZoneExhaust"
    record$zone_equipment_2_name <- exhaust_fan_name
    record$zone_equipment_2_cooling_sequence <- 2L
    record$zone_equipment_2_heating_or_no_load_sequence <- 2L
    record
}

# Build a version-aware HeatExchanger:AirToAir:SensibleAndLatent record.
# EnergyPlus >= 24.1 removed the 75%-flow effectiveness fields.
hvac_direct__heat_recovery_record <- function(
    model,
    system_name,
    recovery,
    oa_inlet,
    hr_supply_outlet,
    exhaust_inlet,
    hr_exhaust_outlet
) {
    hx_fields <- model$definition(
        "HeatExchanger:AirToAir:SensibleAndLatent"
    )$field_name()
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
    if ("Sensible Effectiveness at 75% Heating Air Flow" %in% hx_fields) {
        record$sensible_effectiveness_at_75_heating_air_flow <- eff
        record$latent_effectiveness_at_75_heating_air_flow <- 0
        record$sensible_effectiveness_at_75_cooling_air_flow <- eff
        record$latent_effectiveness_at_75_cooling_air_flow <- 0
    }
    record
}

# Build zone-level terminal, distribution, exhaust, thermostat, and sizing
# objects for one air system. Returns node vectors needed to wire the
# AirLoopHVAC ZoneSplitter, ZoneMixer, and single-zone setpoint managers.
hvac_direct__add_system_zones <- function(model, descriptor) {
    system <- hvac__descriptor_system(descriptor)
    zones <- hvac__descriptor_zones(descriptor)
    options <- descriptor$options
    path <- descriptor$path
    is_single_cav <- path == "single_zone_cav"
    availability <- system$availability_schedule[[1L]]
    sched <- hvac_direct__schedule_names()
    use_uncontrolled <- "AirTerminal:SingleDuct:Uncontrolled" %in%
        model$class_name(all = TRUE)

    cooling_design_t <- if (is_single_cav) {
        options$cooling_coil_design_setpoint_c
    } else {
        system$cooling_design_supply_temperature_c[[1L]]
    }

    n_zones <- nrow(zones)
    splitter_outlets <- character(n_zones)
    zone_inlets <- character(n_zones)
    zone_returns <- character(n_zones)
    exhaust_outlets <- character(n_zones)

    for (i in seq_len(n_zones)) {
        zone_name <- zones$zone_name[[i]]
        max_flow <- zones$maximum_supply_flow_m3_s[[i]]
        min_flow <- zones$minimum_supply_flow_m3_s[[i]]
        oa_flow <- zones$outdoor_air_flow_m3_s[[i]]
        has_reheat <- isTRUE(zones$terminal_has_reheat[[i]])

        zone_air_node <- paste(zone_name, "Zone Air Node")
        zone_return <- paste(zone_name, "Return Outlet")
        exhaust_node <- paste(zone_name, "Exhaust Node")
        exhaust_outlet <- paste(zone_name, "Exhaust Fan Outlet")
        exhaust_fan_name <- paste(zone_name, "Exhaust Fan")

        if (is_single_cav && !has_reheat) {
            if (use_uncontrolled) {
                zone_inlet <- paste(zone_name, "Zone Equip Inlet")
                splitter_out <- zone_inlet
                term_name <- paste(zone_name, "Air Terminal")
                model$add(
                    `AirTerminal:SingleDuct:Uncontrolled` = list(
                        name = term_name,
                        availability_schedule_name = NULL,
                        zone_supply_air_node_name = zone_inlet,
                        maximum_air_flow_rate = max_flow
                    )
                )
                eq1_type <- "AirTerminal:SingleDuct:Uncontrolled"
                eq1_name <- term_name
            } else {
                splitter_out <- paste(zone_name, "Zone Equip Inlet")
                zone_inlet <- paste(zone_name, "Supply Inlet")
                term_name <- paste(zone_name, "CV")
                adu_name <- paste(zone_name, "ATU")
                model$add(
                    `AirTerminal:SingleDuct:ConstantVolume:NoReheat` = list(
                        name = term_name,
                        availability_schedule_name = NULL,
                        air_inlet_node_name = splitter_out,
                        air_outlet_node_name = zone_inlet,
                        maximum_air_flow_rate = max_flow
                    ),
                    `ZoneHVAC:AirDistributionUnit` = list(
                        name = adu_name,
                        air_distribution_unit_outlet_node_name = zone_inlet,
                        air_terminal_object_type = "AirTerminal:SingleDuct:ConstantVolume:NoReheat",
                        air_terminal_name = term_name
                    )
                )
                eq1_type <- "ZoneHVAC:AirDistributionUnit"
                eq1_name <- adu_name
            }
        } else if (is_single_cav && has_reheat) {
            splitter_out <- paste(zone_name, "Terminal Reheat Inlet")
            zone_inlet <- paste(zone_name, "Zone Equip Inlet")
            coil_name <- paste(zone_name, "Terminal Electric Reheat")
            term_name <- paste(zone_name, "Air Terminal")
            adu_name <- paste(zone_name, "Terminal Air Distribution Unit")
            model$add(
                `Coil:Heating:Electric` = list(
                    name = coil_name,
                    availability_schedule_name = NULL,
                    efficiency = 1,
                    nominal_capacity = zones$terminal_capacity_w[[i]],
                    air_inlet_node_name = splitter_out,
                    air_outlet_node_name = zone_inlet
                ),
                `AirTerminal:SingleDuct:ConstantVolume:Reheat` = list(
                    name = term_name,
                    availability_schedule_name = NULL,
                    air_outlet_node_name = zone_inlet,
                    air_inlet_node_name = splitter_out,
                    maximum_air_flow_rate = max_flow,
                    reheat_coil_object_type = "Coil:Heating:Electric",
                    reheat_coil_name = coil_name
                ),
                `ZoneHVAC:AirDistributionUnit` = list(
                    name = adu_name,
                    air_distribution_unit_outlet_node_name = zone_inlet,
                    air_terminal_object_type = "AirTerminal:SingleDuct:ConstantVolume:Reheat",
                    air_terminal_name = term_name
                )
            )
            model$object(coil_name)$comment(
                c(
                    sprintf(
                        "DeST ROOM %s SET_TERMINAL_MAX=%g W; terminal type origin=%s.",
                        zones$room_id[[i]],
                        zones$terminal_capacity_w[[i]],
                        zones$terminal_type_origin[[i]]
                    ),
                    "Target electric-to-heat efficiency=1; native zone-demand control; no inferred AHU reheat."
                ),
                append = TRUE
            )
            eq1_type <- "ZoneHVAC:AirDistributionUnit"
            eq1_name <- adu_name
        } else if (!has_reheat) {
            splitter_out <- paste(zone_name, "Zone Equip Inlet")
            zone_inlet <- paste(zone_name, "Supply Inlet")
            term_name <- paste(zone_name, "VAV")
            adu_name <- paste(zone_name, "ATU")
            model$add(
                `AirTerminal:SingleDuct:VAV:NoReheat` = list(
                    name = term_name,
                    availability_schedule_name = NULL,
                    air_outlet_node_name = zone_inlet,
                    air_inlet_node_name = splitter_out,
                    maximum_air_flow_rate = max_flow,
                    zone_minimum_air_flow_input_method = "FixedFlowRate",
                    constant_minimum_air_flow_fraction = 0.2,
                    fixed_minimum_air_flow_rate = min_flow
                ),
                `ZoneHVAC:AirDistributionUnit` = list(
                    name = adu_name,
                    air_distribution_unit_outlet_node_name = zone_inlet,
                    air_terminal_object_type = "AirTerminal:SingleDuct:VAV:NoReheat",
                    air_terminal_name = term_name
                )
            )
            eq1_type <- "ZoneHVAC:AirDistributionUnit"
            eq1_name <- adu_name
        } else {
            splitter_out <- paste(zone_name, "Zone Equip Inlet")
            damper_outlet <- paste(zone_name, "Damper Outlet")
            zone_inlet <- paste(zone_name, "Supply Inlet")
            coil_name <- paste(zone_name, "Reheat Coil")
            term_name <- paste(zone_name, "VAV Reheat")
            adu_name <- paste(zone_name, "ATU")
            model$add(
                `Coil:Heating:Electric` = list(
                    name = coil_name,
                    availability_schedule_name = availability,
                    efficiency = 1,
                    nominal_capacity = zones$terminal_capacity_w[[i]],
                    air_inlet_node_name = damper_outlet,
                    air_outlet_node_name = zone_inlet
                ),
                `AirTerminal:SingleDuct:VAV:Reheat` = list(
                    name = term_name,
                    availability_schedule_name = NULL,
                    damper_air_outlet_node_name = damper_outlet,
                    air_inlet_node_name = splitter_out,
                    maximum_air_flow_rate = max_flow,
                    zone_minimum_air_flow_input_method = "FixedFlowRate",
                    constant_minimum_air_flow_fraction = 0.2,
                    fixed_minimum_air_flow_rate = min_flow,
                    reheat_coil_object_type = "Coil:Heating:Electric",
                    reheat_coil_name = coil_name,
                    air_outlet_node_name = zone_inlet,
                    convergence_tolerance = 0.001,
                    damper_heating_action = "Reverse"
                ),
                `ZoneHVAC:AirDistributionUnit` = list(
                    name = adu_name,
                    air_distribution_unit_outlet_node_name = zone_inlet,
                    air_terminal_object_type = "AirTerminal:SingleDuct:VAV:Reheat",
                    air_terminal_name = term_name
                )
            )
            eq1_type <- "ZoneHVAC:AirDistributionUnit"
            eq1_name <- adu_name
        }

        eq_list <- hvac_direct__equipment_list_record(
            model = model,
            zone_name = zone_name,
            eq1_type = eq1_type,
            eq1_name = eq1_name,
            exhaust_fan_name = exhaust_fan_name
        )
        dsoa_name <- paste("SZ DSOA", zone_name)
        dszad_name <- paste("SZ DSZAD", zone_name)
        dual_sp_name <- if (is_single_cav) {
            paste(zone_name, "DeST HVAC Thermostat Dual SP Control")
        } else {
            paste0(
                "DeST ROOM ",
                zones$room_id[[i]],
                " HVAC Thermostat Dual SP Control"
            )
        }

        model$add(
            `Fan:ZoneExhaust` = list(
                name = exhaust_fan_name,
                availability_schedule_name = availability,
                fan_total_efficiency = options$zone_exhaust_fan_total_efficiency,
                pressure_rise = options$zone_exhaust_fan_pressure_rise_pa,
                maximum_flow_rate = oa_flow,
                air_inlet_node_name = exhaust_node,
                air_outlet_node_name = exhaust_outlet,
                end_use_subcategory = "General"
            ),
            `ZoneHVAC:EquipmentList` = eq_list,
            `ZoneHVAC:EquipmentConnections` = list(
                zone_name = zone_name,
                zone_conditioning_equipment_list_name = eq_list$name,
                zone_air_inlet_node_or_nodelist_name = zone_inlet,
                zone_air_exhaust_node_or_nodelist_name = exhaust_node,
                zone_air_node_name = zone_air_node,
                zone_return_air_node_or_nodelist_name = zone_return
            ),
            `ThermostatSetpoint:DualSetpoint` = list(
                name = dual_sp_name,
                heating_setpoint_temperature_schedule_name = zones$heating_schedule[[
                    i
                ]],
                cooling_setpoint_temperature_schedule_name = zones$cooling_schedule[[
                    i
                ]]
            ),
            `ZoneControl:Thermostat` = list(
                name = paste(zone_name, "Thermostat"),
                zone_or_zonelist_name = zone_name,
                control_type_schedule_name = sched$dual_setpoint_control,
                control_1_object_type = "ThermostatSetpoint:DualSetpoint",
                control_1_name = dual_sp_name
            ),
            `DesignSpecification:OutdoorAir` = list(
                name = dsoa_name,
                outdoor_air_method = "Flow/Zone",
                outdoor_air_flow_per_person = 0,
                outdoor_air_flow_per_zone_floor_area = 0,
                outdoor_air_flow_per_zone = oa_flow
            ),
            `DesignSpecification:ZoneAirDistribution` = list(
                name = dszad_name,
                zone_air_distribution_effectiveness_in_cooling_mode = 1,
                zone_air_distribution_effectiveness_in_heating_mode = 1
            ),
            `Sizing:Zone` = list(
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

        splitter_outlets[[i]] <- splitter_out
        zone_inlets[[i]] <- zone_inlet
        zone_returns[[i]] <- zone_return
        exhaust_outlets[[i]] <- exhaust_outlet
    }

    list(
        splitter_outlets = splitter_outlets,
        zone_inlets = zone_inlets,
        zone_returns = zone_returns,
        exhaust_outlets = exhaust_outlets
    )
}

# Build one complete direct AirLoopHVAC system (fans, OA system, optional heat
# recovery, water coils, optional electric steam humidifier, controllers,
# setpoint managers, sizing, zone paths, humidity controls, and optional
# supply-RH EMS). Returns water-coil connection metadata and EMS provenance.
hvac_direct__add_air_system <- function(
    model,
    descriptor,
    humidity_schedules,
    supply_rh_schedule
) {
    system <- hvac__descriptor_system(descriptor)
    zones <- hvac__descriptor_zones(descriptor)
    options <- descriptor$options
    path <- descriptor$path
    recovery <- descriptor$recovery
    treatment <- descriptor$air_treatment
    sched <- hvac_direct__schedule_names()

    is_single_cav <- path == "single_zone_cav"
    is_multi_cav <- path == "multizone_cav"
    is_vav <- path == "multizone_vav"
    has_recovery <- identical(recovery$type, "Sensible")
    has_humidifier <- !identical(treatment$target_type, "None")

    system_name <- hvac__system_name(system$ac_system_id[[1L]])
    availability <- system$availability_schedule[[1L]]
    max_supply_flow <- system$maximum_supply_flow_m3_s[[1L]]
    min_supply_flow <- system$minimum_supply_flow_m3_s[[1L]]
    return_flow <- if (is_single_cav) {
        system$return_air_flow_m3_s[[1L]]
    } else {
        system$return_air_capacity_m3_s[[1L]]
    }

    # Add per-zone terminals, exhaust fans, thermostats, and Sizing:Zone first
    # so exhaust outlet and zone inlet nodes are ready for recovery and loop wiring.
    zone_nodes <- hvac_direct__add_system_zones(model, descriptor)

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

    # Single-zone CAV orders Heating Coil before Cooling Coil; multizone orders
    # Cooling Coil before Heating Coil (matching verified ExpandObjects layout).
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

    # Central fans: return fan + draw-through supply fan.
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
    }

    do.call(
        model$add,
        c(
            stats::setNames(
                list(ret_fan_fields, sup_fan_fields),
                c(ret_fan_type, sup_fan_type)
            ),
            list(.default = FALSE)
        )
    )

    # Outdoor-air system and optional constant sensible heat recovery.
    oa_mixer_in <- oa_inlet
    oa_equip_name <- hvac__component_name(system_name, "OA System Equipment")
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
            model = model,
            system_name = system_name,
            recovery = recovery,
            oa_inlet = oa_inlet,
            hr_supply_outlet = hr_sup_out,
            exhaust_inlet = zone_nodes$exhaust_outlets[[1L]],
            hr_exhaust_outlet = hr_exh_out
        )
        do.call(
            model$add,
            list(
                `HeatExchanger:AirToAir:SensibleAndLatent` = hr_record,
                .default = TRUE
            )
        )
        model$object(hr_record$name)$comment(
            c(
                "DeST HEAT_RECOVER=2; equal seasonal sensible maxima retained.",
                recovery$target_assumptions
            ),
            append = TRUE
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
    oa_ctrl_list <- hvac__component_name(system_name, "OA System Controllers")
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
    branch_slots <- list(
        list(
            type = ret_fan_type,
            name = ret_fan_name,
            inlet = air_loop_inlet,
            outlet = ret_fan_out
        ),
        list(
            type = "AirLoopHVAC:OutdoorAirSystem",
            name = oa_sys_name,
            inlet = ret_fan_out,
            outlet = mixed_out
        )
    )
    if (is_single_cav) {
        branch_slots[[length(branch_slots) + 1L]] <- list(
            type = "Coil:Heating:Water",
            name = heat_coil_name,
            inlet = heat_air_in,
            outlet = heat_out
        )
        branch_slots[[length(branch_slots) + 1L]] <- list(
            type = "Coil:Cooling:Water",
            name = cool_coil_name,
            inlet = cool_air_in,
            outlet = cool_out
        )
    } else {
        branch_slots[[length(branch_slots) + 1L]] <- list(
            type = "Coil:Cooling:Water",
            name = cool_coil_name,
            inlet = cool_air_in,
            outlet = cool_out
        )
        branch_slots[[length(branch_slots) + 1L]] <- list(
            type = "Coil:Heating:Water",
            name = heat_coil_name,
            inlet = heat_air_in,
            outlet = heat_out
        )
    }
    if (has_humidifier) {
        hum_name <- hvac__component_name(system_name, "Humidifier")
        branch_slots[[length(branch_slots) + 1L]] <- list(
            type = "Humidifier:Steam:Electric",
            name = hum_name,
            inlet = coils_out,
            outlet = hum_out
        )
    }
    branch_slots[[length(branch_slots) + 1L]] <- list(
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

    controllers_record <- list(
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
        )]] <- zone_nodes$splitter_outlets[[
            zi
        ]]
        mixer_fields[[sprintf(
            "inlet_%d_node_name",
            zi
        )]] <- zone_nodes$zone_returns[[
            zi
        ]]
    }

    if (has_humidifier) {
        hum_name <- hvac__component_name(system_name, "Humidifier")
        model$add(
            `Humidifier:Steam:Electric` = list(
                name = hum_name,
                availability_schedule_name = availability,
                rated_capacity = "Autosize",
                rated_power = "Autosize",
                rated_fan_power = 0,
                standby_power = 0,
                air_inlet_node_name = coils_out,
                air_outlet_node_name = hum_out
            ),
            .default = FALSE
        )
        model$object(hum_name)$comment(
            c(
                "DeST AHU.HUMIDIFIER=2 (electric).",
                "Capacity/power: EnergyPlus autosizing; source has no equipment rating.",
                "No separately specified blower or standby power: assumed zero.",
                "Room RH schedules come from effective ROOM_TYPE_DATA."
            ),
            append = TRUE
        )
    }

    model$add(
        `OutdoorAir:NodeList` = list(node_or_nodelist_name_1 = oa_inlet),
        `OutdoorAir:Mixer` = list(
            name = oa_mixer_name,
            mixed_air_node_name = mixed_out,
            outdoor_air_stream_node_name = oa_mixer_in,
            relief_air_stream_node_name = relief_out,
            return_air_stream_node_name = ret_fan_out
        ),
        `Controller:OutdoorAir` = list(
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
        ),
        `AirLoopHVAC:ControllerList` = list(
            name = oa_ctrl_list,
            controller_1_object_type = "Controller:OutdoorAir",
            controller_1_name = oa_ctrl_name
        ),
        `AirLoopHVAC:OutdoorAirSystem:EquipmentList` = oa_equip,
        `AirLoopHVAC:OutdoorAirSystem` = list(
            name = oa_sys_name,
            controller_list_name = oa_ctrl_list,
            outdoor_air_equipment_list_name = oa_equip_name
        ),
        `Coil:Cooling:Water` = list(
            name = cool_coil_name,
            availability_schedule_name = NULL,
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
        ),
        `Coil:Heating:Water` = list(
            name = heat_coil_name,
            availability_schedule_name = availability,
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
        ),
        `Controller:WaterCoil` = list(
            name = cool_ctrl_name,
            control_variable = "Temperature",
            action = "Reverse",
            actuator_variable = "Flow",
            sensor_node_name = cool_out,
            actuator_node_name = chw_in,
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        ),
        `Controller:WaterCoil` = list(
            name = heat_ctrl_name,
            control_variable = "Temperature",
            action = "Normal",
            actuator_variable = "Flow",
            sensor_node_name = heat_out,
            actuator_node_name = hw_in,
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        ),
        `AirLoopHVAC:ControllerList` = controllers_record,
        `AvailabilityManager:NightCycle` = list(
            name = avail_mgr_name,
            applicability_schedule_name = sched$always_on,
            fan_schedule_name = availability,
            control_type = "StayOff",
            thermostat_tolerance = 0.2,
            cycling_run_time_control_type = "FixedRunTime",
            cycling_run_time = 3600
        ),
        `AvailabilityManagerAssignmentList` = list(
            name = avail_list_name,
            availability_manager_1_object_type = "AvailabilityManager:NightCycle",
            availability_manager_1_name = avail_mgr_name
        ),
        Branch = main_branch_fields,
        BranchList = list(
            name = branch_list_name,
            branch_1_name = main_branch_name
        ),
        `AirLoopHVAC:ZoneSplitter` = splitter_fields,
        `AirLoopHVAC:ZoneMixer` = mixer_fields,
        `AirLoopHVAC:SupplyPath` = list(
            name = supply_path_name,
            supply_air_path_inlet_node_name = supply_path_in,
            component_1_object_type = "AirLoopHVAC:ZoneSplitter",
            component_1_name = splitter_name
        ),
        `AirLoopHVAC:ReturnPath` = list(
            name = return_path_name,
            return_air_path_outlet_node_name = return_air_out,
            component_1_object_type = "AirLoopHVAC:ZoneMixer",
            component_1_name = mixer_name
        ),
        AirLoopHVAC = list(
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

    model$add(
        `Sizing:System` = list(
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
        ),
        NodeList = list(
            name = mixed_nodes_name,
            node_1_name = cool_out,
            node_2_name = mixed_out
        ),
        `SetpointManager:MixedAir` = list(
            name = hvac__component_name(
                system_name,
                "Cooling Coil Air Temp Manager"
            ),
            control_variable = "Temperature",
            reference_setpoint_node_name = sup_fan_out,
            fan_inlet_node_name = sup_fan_in,
            fan_outlet_node_name = sup_fan_out,
            setpoint_node_or_nodelist_name = mixed_nodes_name
        ),
        `SetpointManager:MixedAir` = list(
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
    )

    if (is_single_cav) {
        ctrl_zone <- zones$zone_name[[1L]]
        zone_air_node <- paste(ctrl_zone, "Zone Air Node")
        zone_inlet <- zone_nodes$zone_inlets[[1L]]
        model$add(
            `SetpointManager:SingleZone:Cooling` = list(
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
            ),
            `SetpointManager:SingleZone:Heating` = list(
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
        )
    } else {
        sp_sched <- system$supply_temperature_schedule[[1L]]
        model$add(
            `SetpointManager:Scheduled` = list(
                name = hvac__component_name(
                    system_name,
                    "Cooling Supply Air Temp Manager"
                ),
                control_variable = "Temperature",
                schedule_name = sp_sched,
                setpoint_node_or_nodelist_name = sup_fan_out
            ),
            `SetpointManager:Scheduled` = list(
                name = hvac__component_name(
                    system_name,
                    "Heating Supply Air Temp Manager"
                ),
                control_variable = "Temperature",
                schedule_name = sp_sched,
                setpoint_node_or_nodelist_name = supply_path_in
            )
        )
    }

    # Room humidistats, cooling-coil dehumidification override, humidifier
    # setpoint manager, and optional supply-RH EMS coordinate conversion.
    humidity_zones <- zones$zone_name[collapse::fmatch(
        treatment$controls$ROOM_ID,
        zones$room_id
    )]
    hvac__refine_room_humidity(
        model = model,
        treatment = treatment,
        schedules = humidity_schedules,
        zone_name = humidity_zones
    )
    ems_provenance <- hvac__empty_ems_provenance()
    if (has_humidifier) {
        hum_mgr <- list(
            name = hvac__component_name(
                system_name,
                "Humidification Setpoint Manager"
            )
        )
        if (length(humidity_zones) == 1L) {
            hum_mgr_cls <- "SetpointManager:SingleZone:Humidity:Minimum"
            hum_mgr$setpoint_node_or_nodelist_name <- hum_out
            hum_mgr$control_zone_air_node_name <- paste(
                humidity_zones[[1L]],
                "Zone Air Node"
            )
        } else {
            hum_mgr_cls <- "SetpointManager:MultiZone:Humidity:Minimum"
            hum_mgr$hvac_air_loop_name <- system_name
            hum_mgr$minimum_setpoint_humidity_ratio <- treatment$target_humidity_ratio_bounds[[
                "minimum"
            ]]
            hum_mgr$maximum_setpoint_humidity_ratio <- treatment$target_humidity_ratio_bounds[[
                "maximum"
            ]]
            hum_mgr$setpoint_node_or_nodelist_name <- hum_out
        }
        do.call(
            model$add,
            c(
                stats::setNames(list(hum_mgr), hum_mgr_cls),
                list(.default = FALSE)
            )
        )
        ems_provenance <- hvac__refine_supply_humidity(
            model = model,
            treatment = treatment,
            schedule_name = supply_rh_schedule
        )
    }

    list(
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
            branch = hvac__component_name(system_name, "Heating Coil HW Branch")
        ),
        ems_provenance = ems_provenance
    )
}

# Build shared chilled-water and hot-water boundary PlantLoops using
# PlantComponent:TemperatureSource and zero-head Pump:VariableSpeed, connecting
# every air system's cooling/heating coil on the demand side.
hvac_direct__add_plant_loops <- function(model, sources, water, coil_links) {
    sched <- hvac_direct__schedule_names()
    design_options <- sources[[1L]]$options

    for (index in seq_len(nrow(water))) {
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
        coil_branches <- lapply(coils, function(cinfo) {
            list(
                name = cinfo$branch,
                component_1_object_type = coil_class,
                component_1_name = cinfo$name,
                component_1_inlet_node_name = cinfo$inlet,
                component_1_outlet_node_name = cinfo$outlet
            )
        })
        do.call(
            model$add,
            stats::setNames(coil_branches, rep("Branch", length(coil_branches)))
        )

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
            )]] <- all_dem_branches[[
                bi
            ]]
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
            )]] <- dem_parallel[[
                pi
            ]]
            dem_mixer_fields[[sprintf(
                "inlet_branch_%d_name",
                pi
            )]] <- dem_parallel[[
                pi
            ]]
        }

        op_fields <- list(
            name = op_name,
            load_range_1_lower_limit = 0,
            load_range_1_upper_limit = 1e15,
            range_1_equipment_list_name = eq_list_name
        )

        # Zero-head variable-speed pump introduces no invented pump electricity
        # while matching coil flow demand cleanly on prescribed water loops.
        model$add(
            `Pump:VariableSpeed` = list(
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
            `PlantComponent:TemperatureSource` = list(
                name = source_name,
                inlet_node = src_in,
                outlet_node = src_out,
                design_volume_flow_rate = "Autosize",
                temperature_specification_type = "Scheduled",
                source_temperature_schedule_name = water$schedule_name[[index]]
            ),
            `Pipe:Adiabatic` = list(
                name = sup_byp_pipe,
                inlet_node_name = sup_byp_in,
                outlet_node_name = sup_byp_out
            ),
            `Pipe:Adiabatic` = list(
                name = sup_out_pipe,
                inlet_node_name = sup_out_pipe_in,
                outlet_node_name = sup_out
            ),
            `Pipe:Adiabatic` = list(
                name = dem_in_pipe,
                inlet_node_name = dem_in,
                outlet_node_name = dem_in_pipe_out
            ),
            `Pipe:Adiabatic` = list(
                name = dem_byp_pipe,
                inlet_node_name = dem_byp_in,
                outlet_node_name = dem_byp_out
            ),
            `Pipe:Adiabatic` = list(
                name = dem_out_pipe,
                inlet_node_name = dem_out_pipe_in,
                outlet_node_name = dem_out
            ),
            Branch = list(
                name = sup_in_br,
                component_1_object_type = "Pump:VariableSpeed",
                component_1_name = pump_name,
                component_1_inlet_node_name = sup_in,
                component_1_outlet_node_name = pump_out
            ),
            Branch = list(
                name = src_br,
                component_1_object_type = "PlantComponent:TemperatureSource",
                component_1_name = source_name,
                component_1_inlet_node_name = src_in,
                component_1_outlet_node_name = src_out
            ),
            Branch = list(
                name = sup_byp_br,
                component_1_object_type = "Pipe:Adiabatic",
                component_1_name = sup_byp_pipe,
                component_1_inlet_node_name = sup_byp_in,
                component_1_outlet_node_name = sup_byp_out
            ),
            Branch = list(
                name = sup_out_br,
                component_1_object_type = "Pipe:Adiabatic",
                component_1_name = sup_out_pipe,
                component_1_inlet_node_name = sup_out_pipe_in,
                component_1_outlet_node_name = sup_out
            ),
            Branch = list(
                name = dem_in_br,
                component_1_object_type = "Pipe:Adiabatic",
                component_1_name = dem_in_pipe,
                component_1_inlet_node_name = dem_in,
                component_1_outlet_node_name = dem_in_pipe_out
            ),
            Branch = list(
                name = dem_byp_br,
                component_1_object_type = "Pipe:Adiabatic",
                component_1_name = dem_byp_pipe,
                component_1_inlet_node_name = dem_byp_in,
                component_1_outlet_node_name = dem_byp_out
            ),
            Branch = list(
                name = dem_out_br,
                component_1_object_type = "Pipe:Adiabatic",
                component_1_name = dem_out_pipe,
                component_1_inlet_node_name = dem_out_pipe_in,
                component_1_outlet_node_name = dem_out
            ),
            BranchList = list(
                name = sup_br_list,
                branch_1_name = sup_in_br,
                branch_2_name = src_br,
                branch_3_name = sup_byp_br,
                branch_4_name = sup_out_br
            ),
            BranchList = dem_branch_list_fields,
            `Connector:Splitter` = list(
                name = sup_splitter,
                inlet_branch_name = sup_in_br,
                outlet_branch_1_name = src_br,
                outlet_branch_2_name = sup_byp_br
            ),
            `Connector:Mixer` = list(
                name = sup_mixer,
                outlet_branch_name = sup_out_br,
                inlet_branch_1_name = src_br,
                inlet_branch_2_name = sup_byp_br
            ),
            ConnectorList = list(
                name = sup_conn_list,
                connector_1_object_type = "Connector:Splitter",
                connector_1_name = sup_splitter,
                connector_2_object_type = "Connector:Mixer",
                connector_2_name = sup_mixer
            ),
            `Connector:Splitter` = dem_splitter_fields,
            `Connector:Mixer` = dem_mixer_fields,
            ConnectorList = list(
                name = dem_conn_list,
                connector_1_object_type = "Connector:Splitter",
                connector_1_name = dem_splitter,
                connector_2_object_type = "Connector:Mixer",
                connector_2_name = dem_mixer
            ),
            PlantEquipmentList = list(
                name = eq_list_name,
                equipment_1_object_type = "PlantComponent:TemperatureSource",
                equipment_1_name = source_name
            )
        )

        do.call(model$add, stats::setNames(list(op_fields), op_class))

        model$add(
            PlantEquipmentOperationSchemes = list(
                name = op_scheme_name,
                control_scheme_1_object_type = op_class,
                control_scheme_1_name = op_name,
                control_scheme_1_schedule_name = sched$always_on
            ),
            NodeList = list(
                name = sp_nodes_name,
                node_1_name = src_out,
                node_2_name = sup_out
            ),
            `SetpointManager:Scheduled` = list(
                name = mgr_name,
                control_variable = "Temperature",
                schedule_name = water$schedule_name[[index]],
                setpoint_node_or_nodelist_name = sp_nodes_name
            ),
            PlantLoop = list(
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
            ),
            `Sizing:Plant` = list(
                plant_or_condenser_loop_name = loop_name,
                loop_type = if (cold) "Cooling" else "Heating",
                design_loop_exit_temperature = if (cold) {
                    design_options$chilled_water_design_setpoint_c
                } else {
                    design_options$hot_water_design_setpoint_c
                },
                loop_design_temperature_difference = if (cold) 6.67 else 11
            )
        )
    }

    hvac__apply_water_phase(model, sources)
    invisible(model)
}

# Build the complete direct EnergyPlus HVAC graph directly on `model` from
# canonical `sources` and `water` descriptors. Returns a typed EMS provenance
# data.table matching `hvac__empty_ems_provenance()`.
hvac_direct__build <- function(
    model,
    sources,
    water,
    humidity_names,
    supply_rh_names
) {
    checkmate::assert_class(model, "Idf")
    hvac_direct__assert_capabilities(model, sources)
    hvac_direct__add_common(model)

    n_systems <- length(sources)
    coil_links <- vector("list", n_systems)
    ems_pieces <- vector("list", n_systems)

    for (index in seq_len(n_systems)) {
        built <- hvac_direct__add_air_system(
            model = model,
            descriptor = sources[[index]],
            humidity_schedules = humidity_names[[index]],
            supply_rh_schedule = supply_rh_names[[index]]
        )
        coil_links[[index]] <- built
        ems_pieces[[index]] <- built$ems_provenance
    }

    hvac_direct__add_plant_loops(model, sources, water, coil_links)

    ems_pieces <- Filter(function(x) !is.null(x) && nrow(x) > 0L, ems_pieces)
    if (length(ems_pieces) > 0L) {
        data.table::rbindlist(ems_pieces)
    } else {
        hvac__empty_ems_provenance()
    }
}
