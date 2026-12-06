# Build a minimal self-contained DeST SQLite database for end-to-end physical
# HVAC pipeline tests covering single-zone CAV, multizone CAV, and multizone VAV.
hvac_test__synthetic_dest <- function(
    ac_sys_type = 0L,
    n_rooms = 1L,
    fresh_air_type = 1L,
    water_type = 2L,
    terminal_max = rep(0, n_rooms),
    humidifier = 0L,
    heat_recover = 0L,
    recovery_eff = 0,
    room_rh_min = 0,
    room_rh_max = 1,
    supply_rh_min = 0,
    supply_rh_max = 1,
    supply_t_min = 14,
    supply_t_max = if (ac_sys_type == 0L && n_rooms == 1L) 32 else 14
) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    room_ids <- seq_len(n_rooms)
    room_names <- paste0("Zone_", room_ids)
    DBI::dbWriteTable(
        con,
        "ROOM",
        data.frame(
            ID = room_ids,
            NAME = room_names,
            TYPE = room_ids,
            OF_ROOM_GROUP = rep(1L, n_rooms),
            VOLUME = rep(100, n_rooms),
            SET_AIR_FLOWNUM_MIN = rep(2, n_rooms),
            SET_AIR_FLOWNUM_MAX = rep(6, n_rooms),
            SET_TERMINAL_MAX = as.numeric(terminal_max),
            MIN_FRESH_FLOW_NUM = rep(0, n_rooms),
            EXT_PROPERTY = rep(0L, n_rooms)
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 1L,
            IS_AC_ROOM = 1L,
            OF_AC_SYS = 1L,
            EXT_PROPERTY = 0L
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = room_ids,
            AC_SCHEDULE_ID = rep(1L, n_rooms),
            SET_T_MIN_SCHEDULE = rep(2L, n_rooms),
            SET_T_MAX_SCHEDULE = rep(3L, n_rooms),
            SET_RH_MIN_SCHEDULE = rep(4L, n_rooms),
            SET_RH_MAX_SCHEDULE = rep(5L, n_rooms)
        )
    )
    DBI::dbWriteTable(
        con,
        "AC_SYS",
        data.frame(
            AC_SYS_ID = 1L,
            NAME = "Test Air System",
            AC_SYS_TYPE = as.integer(ac_sys_type),
            WATER_TYPE = 0L,
            FRESH_AIR_TYPE = as.integer(fresh_air_type),
            MIN_FRESH_AIR_VOLUME = 120 * n_rooms,
            MAX_FRESH_AIR_VOLUME = 360 * n_rooms,
            SUPPLY_T_MIN = 6L,
            SUPPLY_T_MAX = 7L,
            SUPPLY_STATE_FLAG = 0L,
            EXT_PROPERTY = 100L
        )
    )
    DBI::dbWriteTable(
        con,
        "AHU",
        data.frame(
            AHU_ID = 10L,
            OF_AC_SYS = 1L,
            HEATER = -1L,
            REHEAT_TYPE = 0L,
            COOLING_COIL = 20L,
            FAN = 600 * n_rooms,
            AHURES = 0L,
            HUMIDIFIER = as.integer(humidifier),
            HEAT_RECOVER = as.integer(heat_recover),
            MIN_T_EX_COEF = 0,
            MAX_T_EX_COEF = recovery_eff,
            MIN_D_EX_COEF = 0,
            MAX_D_EX_COEF = recovery_eff,
            EXT_PROPERTY = 200L
        )
    )
    DBI::dbWriteTable(
        con,
        "EXT_PROPERTY",
        data.frame(
            PROPERTY_ID = c(100L, 101L, 200L, 201L, 202L, 203L),
            NEXT_PROPERTY = c(101L, 0L, 201L, 202L, 203L, 0L),
            NAME = c(
                "AC_SYS_MINF_SCH",
                "AC_SYS_MAXF_SCH",
                "AHU_WATER_TYPE",
                "AHU_TWO_PIPE_WATER_SCH",
                "AHU_FOUR_PIPE_COLD_WATER_SCH",
                "AHU_FOUR_PIPE_HOT_WATER_SCH"
            ),
            TYPE = rep(0L, 6L),
            DATA_LONG = c(11L, 12L, as.integer(water_type), 8L, 9L, 10L),
            DATA_DOUBLE = rep(0, 6L)
        )
    )
    two_pipe_values <- rep(c(rep(7, 4380L), rep(60, 4380L)), length.out = 8760L)
    schedule_specs <- list(
        list(id = 1L, name = "AC Avail", values = rep(1, 8760L)),
        list(id = 2L, name = "Heat SP", values = rep(20, 8760L)),
        list(id = 3L, name = "Cool SP", values = rep(26, 8760L)),
        list(id = 4L, name = "Room RH Min", values = rep(room_rh_min, 8760L)),
        list(id = 5L, name = "Room RH Max", values = rep(room_rh_max, 8760L)),
        list(id = 6L, name = "Supply T Min", values = rep(supply_t_min, 8760L)),
        list(id = 7L, name = "Supply T Max", values = rep(supply_t_max, 8760L)),
        list(id = 8L, name = "Two Pipe Water", values = two_pipe_values),
        list(id = 9L, name = "Cold Water", values = rep(7, 8760L)),
        list(id = 10L, name = "Hot Water", values = rep(60, 8760L)),
        list(
            id = 11L,
            name = "Supply RH Min",
            values = rep(supply_rh_min, 8760L)
        ),
        list(
            id = 12L,
            name = "Supply RH Max",
            values = rep(supply_rh_max, 8760L)
        )
    )
    DBI::dbWriteTable(
        con,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = vapply(schedule_specs, `[[`, integer(1L), "id"),
            NAME = vapply(schedule_specs, `[[`, character(1L), "name"),
            DATA = I(lapply(schedule_specs, function(s) {
                destep_test_schedule_blob(s$values)
            }))
        )
    )
    con
}

# Build a synthetic multi-system DeST SQLite database with System 1 (single-zone
# CAV, 1 room) and System 2 (multizone VAV, 2 rooms) sharing a 4-pipe water
# boundary so multi-system plant-loop demand branching is exercised end-to-end.
hvac_test__synthetic_multi_system_dest <- function() {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        con,
        "ROOM",
        data.frame(
            ID = 1:3,
            NAME = c("SZ_Zone", "VAV_Zone_1", "VAV_Zone_2"),
            TYPE = 1:3,
            OF_ROOM_GROUP = c(1L, 2L, 2L),
            VOLUME = c(100, 120, 80),
            SET_AIR_FLOWNUM_MIN = c(2, 2, 2),
            SET_AIR_FLOWNUM_MAX = c(6, 6, 6),
            SET_TERMINAL_MAX = c(0, 2500, 0),
            MIN_FRESH_FLOW_NUM = c(0, 0, 0),
            EXT_PROPERTY = c(0L, 0L, 0L)
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = c(1L, 2L),
            IS_AC_ROOM = c(1L, 1L),
            OF_AC_SYS = c(1L, 2L),
            EXT_PROPERTY = c(0L, 0L)
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1:3,
            AC_SCHEDULE_ID = c(1L, 1L, 1L),
            SET_T_MIN_SCHEDULE = c(2L, 2L, 2L),
            SET_T_MAX_SCHEDULE = c(3L, 3L, 3L),
            SET_RH_MIN_SCHEDULE = c(4L, 4L, 4L),
            SET_RH_MAX_SCHEDULE = c(5L, 5L, 5L)
        )
    )
    DBI::dbWriteTable(
        con,
        "AC_SYS",
        data.frame(
            AC_SYS_ID = c(1L, 2L),
            NAME = c("SZ System", "VAV System"),
            AC_SYS_TYPE = c(0L, 1L),
            WATER_TYPE = c(0L, 0L),
            FRESH_AIR_TYPE = c(5L, 1L),
            MIN_FRESH_AIR_VOLUME = c(120, 240),
            MAX_FRESH_AIR_VOLUME = c(360, 720),
            SUPPLY_T_MIN = c(6L, 6L),
            SUPPLY_T_MAX = c(7L, 6L),
            SUPPLY_STATE_FLAG = c(0L, 0L),
            EXT_PROPERTY = c(100L, 110L)
        )
    )
    DBI::dbWriteTable(
        con,
        "AHU",
        data.frame(
            AHU_ID = c(10L, 20L),
            OF_AC_SYS = c(1L, 2L),
            HEATER = c(-1L, -1L),
            REHEAT_TYPE = c(0L, 0L),
            COOLING_COIL = c(30L, 31L),
            FAN = c(600, 1200),
            AHURES = c(0L, 0L),
            HUMIDIFIER = c(0L, 0L),
            HEAT_RECOVER = c(0L, 0L),
            MIN_T_EX_COEF = c(0, 0),
            MAX_T_EX_COEF = c(0, 0),
            MIN_D_EX_COEF = c(0, 0),
            MAX_D_EX_COEF = c(0, 0),
            EXT_PROPERTY = c(200L, 210L)
        )
    )
    DBI::dbWriteTable(
        con,
        "EXT_PROPERTY",
        data.frame(
            PROPERTY_ID = c(
                100L,
                101L,
                110L,
                111L,
                200L,
                201L,
                202L,
                203L,
                210L,
                211L,
                212L,
                213L
            ),
            NEXT_PROPERTY = c(
                101L,
                0L,
                111L,
                0L,
                201L,
                202L,
                203L,
                0L,
                211L,
                212L,
                213L,
                0L
            ),
            NAME = c(
                "AC_SYS_MINF_SCH",
                "AC_SYS_MAXF_SCH",
                "AC_SYS_MINF_SCH",
                "AC_SYS_MAXF_SCH",
                "AHU_WATER_TYPE",
                "AHU_TWO_PIPE_WATER_SCH",
                "AHU_FOUR_PIPE_COLD_WATER_SCH",
                "AHU_FOUR_PIPE_HOT_WATER_SCH",
                "AHU_WATER_TYPE",
                "AHU_TWO_PIPE_WATER_SCH",
                "AHU_FOUR_PIPE_COLD_WATER_SCH",
                "AHU_FOUR_PIPE_HOT_WATER_SCH"
            ),
            TYPE = rep(0L, 12L),
            DATA_LONG = c(
                11L,
                12L,
                11L,
                12L,
                2L,
                8L,
                9L,
                10L,
                2L,
                8L,
                9L,
                10L
            ),
            DATA_DOUBLE = rep(0, 12L)
        )
    )
    schedule_specs <- list(
        list(id = 1L, name = "AC Avail", values = rep(1, 8760L)),
        list(id = 2L, name = "Heat SP", values = rep(20, 8760L)),
        list(id = 3L, name = "Cool SP", values = rep(26, 8760L)),
        list(id = 4L, name = "Room RH Min", values = rep(0, 8760L)),
        list(id = 5L, name = "Room RH Max", values = rep(1, 8760L)),
        list(id = 6L, name = "Supply T Min", values = rep(14, 8760L)),
        list(id = 7L, name = "Supply T Max", values = rep(32, 8760L)),
        list(id = 8L, name = "Two Pipe Water", values = rep(7, 8760L)),
        list(id = 9L, name = "Cold Water", values = rep(7, 8760L)),
        list(id = 10L, name = "Hot Water", values = rep(60, 8760L)),
        list(id = 11L, name = "Supply RH Min", values = rep(0, 8760L)),
        list(id = 12L, name = "Supply RH Max", values = rep(1, 8760L))
    )
    DBI::dbWriteTable(
        con,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = vapply(schedule_specs, `[[`, integer(1L), "id"),
            NAME = vapply(schedule_specs, `[[`, character(1L), "name"),
            DATA = I(lapply(schedule_specs, function(s) {
                destep_test_schedule_blob(s$values)
            }))
        )
    )
    con
}

# Build a matching base Idf containing the zones and Schedule:Constant objects
# expected by hvac__convert() before template expansion.
hvac_test__base_idf <- function(con, version = "9.1.0") {
    ep <- eplusr::empty_idf(version)
    ep$add(
        Building = list(name = "Synthetic Test Building"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        ),
        ScheduleTypeLimits = list(name = "Any Number")
    )
    rooms <- DBI::dbGetQuery(con, "SELECT NAME FROM ROOM ORDER BY ID")
    for (zone_name in rooms$NAME) {
        ep$add(Zone = list(name = zone_name))
    }
    schedules <- DBI::dbGetQuery(
        con,
        "SELECT SCHEDULE_ID, NAME FROM SCHEDULE_YEAR ORDER BY SCHEDULE_ID"
    )
    for (i in seq_len(nrow(schedules))) {
        ep$add(
            `Schedule:Constant` = list(
                name = schedules$NAME[[i]],
                schedule_type_limits_name = "Any Number",
                hourly_value = 1
            )
        )
    }
    ep
}

# In-memory template-expansion adapter for hvac__convert(..., expander = ...).
# Translates HVACTemplate:* objects into a valid direct EnergyPlus IDF graph
# without spawning the external ExpandObjects binary.
hvac_test__in_memory_expander <- function(model) {
    out <- eplusr::empty_idf(as.character(model$version()))
    out$add(
        ScheduleTypeLimits = list(name = "Any Number"),
        `Schedule:Constant` = list(
            name = "Always On",
            schedule_type_limits_name = "Any Number",
            hourly_value = 1
        )
    )
    for (cls in c(
        "Building",
        "GlobalGeometryRules",
        "SimulationControl",
        "Sizing:Parameters",
        "SizingPeriod:WeatherFileDays",
        "Zone",
        "Schedule:Constant"
    )) {
        if (!cls %in% model$class_name()) {
            next
        }
        tbl <- model$to_table(class = cls, wide = TRUE)
        for (i in seq_len(nrow(tbl))) {
            obj <- model$object(tbl$id[[i]])
            vals <- obj$value()
            if (
                cls == "Schedule:Constant" && identical(vals[[1L]], "Always On")
            ) {
                next
            }
            do.call(out$add, stats::setNames(list(vals), cls))
        }
    }

    # Expand cooling and heating water coils collected across air systems so
    # both plant loops stay topologically valid under eplusr::Idf$is_valid().
    chw_coils <- list()
    hw_coils <- list()

    expand_air_system <- function(sys_obj, is_vav) {
        sys_name <- sys_obj$name()
        avail <- unname(unlist(sys_obj$value(
            "system_availability_schedule_name"
        )))
        min_oa <- as.numeric(unlist(sys_obj$value(
            "minimum_outdoor_air_flow_rate"
        )))
        max_oa <- as.numeric(unlist(sys_obj$value(
            "maximum_outdoor_air_flow_rate"
        )))
        econ <- unname(unlist(sys_obj$value("economizer_type")))
        hr_type <- unname(unlist(sys_obj$value("heat_recovery_type")))
        hr_eff <- if (identical(hr_type, "Sensible")) {
            as.numeric(unlist(sys_obj$value(
                "sensible_heat_recovery_effectiveness"
            )))
        } else {
            0
        }
        supply_flow <- as.numeric(unlist(sys_obj$value(
            "supply_fan_maximum_flow_rate"
        )))
        s_eff <- as.numeric(unlist(sys_obj$value(
            "supply_fan_total_efficiency"
        )))
        s_dp <- as.numeric(unlist(sys_obj$value("supply_fan_delta_pressure")))
        s_meff <- as.numeric(unlist(sys_obj$value(
            "supply_fan_motor_efficiency"
        )))
        s_mfrac <- as.numeric(unlist(sys_obj$value(
            "supply_fan_motor_in_air_stream_fraction"
        )))
        r_eff <- as.numeric(unlist(sys_obj$value(
            "return_fan_total_efficiency"
        )))
        r_dp <- as.numeric(unlist(sys_obj$value("return_fan_delta_pressure")))
        r_meff <- as.numeric(unlist(sys_obj$value(
            "return_fan_motor_efficiency"
        )))
        r_mfrac <- as.numeric(unlist(sys_obj$value(
            "return_fan_motor_in_air_stream_fraction"
        )))

        inlet_node <- paste(sys_name, "Air Loop Inlet")
        ret_fan_out <- paste(sys_name, "Return Fan Outlet")
        mixed_out <- paste(sys_name, "Mixed Air Outlet")
        cool_out <- paste(sys_name, "Cooling Coil Outlet")
        heat_out <- paste(sys_name, "Heating Coil Outlet")
        sup_fan_out <- paste(sys_name, "Supply Fan Outlet")
        demand_in <- paste(sys_name, "Zone Equipment Inlet")
        demand_out <- paste(sys_name, "Zone Equipment Outlet")
        oa_inlet <- paste(sys_name, "Outside Air Inlet")
        relief_out <- paste(sys_name, "Relief Air Outlet")
        chw_in <- paste(sys_name, "Cooling Coil ChW Inlet")
        chw_out <- paste(sys_name, "Cooling Coil ChW Outlet")
        hw_in <- paste(sys_name, "Heating Coil HW Inlet")
        hw_out <- paste(sys_name, "Heating Coil HW Outlet")

        chw_coils[[length(chw_coils) + 1L]] <<- list(
            name = paste(sys_name, "Cooling Coil"),
            inlet = chw_in,
            outlet = chw_out
        )
        hw_coils[[length(hw_coils) + 1L]] <<- list(
            name = paste(sys_name, "Heating Coil"),
            inlet = hw_in,
            outlet = hw_out
        )

        # Resolve zone templates attached to this system.
        z_class <- if (is_vav) {
            "HVACTemplate:Zone:VAV"
        } else {
            "HVACTemplate:Zone:ConstantVolume"
        }
        z_tbl <- model$to_table(class = z_class, wide = TRUE)
        sys_col <- if (is_vav) {
            "Template VAV System Name"
        } else {
            "Template Constant Volume System Name"
        }
        z_tbl <- z_tbl[z_tbl[[sys_col]] == sys_name]

        t_tbl <- model$to_table(class = "HVACTemplate:Thermostat", wide = TRUE)

        fan_cls <- if (is_vav) "Fan:VariableVolume" else "Fan:ConstantVolume"
        make_fan <- function(name, flow, eff, dp, meff, mfrac, fin, fout) {
            fields <- list(
                name = name,
                availability_schedule_name = avail,
                fan_total_efficiency = eff,
                pressure_rise = dp,
                maximum_flow_rate = flow,
                motor_efficiency = meff,
                motor_in_airstream_fraction = mfrac,
                air_inlet_node_name = fin,
                air_outlet_node_name = fout
            )
            if (is_vav) {
                fields$fan_power_minimum_flow_rate_input_method <- "Fraction"
                fields$fan_power_minimum_flow_fraction <- 0.2
                fields$fan_power_coefficient_1 <- 0.35071223
                fields$fan_power_coefficient_2 <- 0.30850535
                fields$fan_power_coefficient_3 <- -0.54137364
                fields$fan_power_coefficient_4 <- 0.87198823
                fields$fan_power_coefficient_5 <- 0
            }
            fields
        }

        do.call(
            out$add,
            stats::setNames(
                list(
                    make_fan(
                        paste(sys_name, "Return Fan"),
                        supply_flow,
                        r_eff,
                        r_dp,
                        r_meff,
                        r_mfrac,
                        inlet_node,
                        ret_fan_out
                    ),
                    make_fan(
                        paste(sys_name, "Supply Fan"),
                        supply_flow,
                        s_eff,
                        s_dp,
                        s_meff,
                        s_mfrac,
                        heat_out,
                        sup_fan_out
                    )
                ),
                c(fan_cls, fan_cls)
            )
        )

        # OA system, optional sensible heat recovery, coils, controllers.
        oa_mixer_in <- oa_inlet
        oa_equip <- list(
            name = paste(sys_name, "OA Equipment"),
            component_1_object_type = "OutdoorAir:Mixer",
            component_1_name = paste(sys_name, "OA Mixing Box")
        )
        if (identical(hr_type, "Sensible")) {
            hr_sup_out <- paste(sys_name, "Heat Recovery Supply Outlet")
            hr_exh_out <- paste(sys_name, "Heat Recovery Exhaust Outlet")
            oa_mixer_in <- hr_sup_out
            out$add(
                `HeatExchanger:AirToAir:SensibleAndLatent` = list(
                    name = paste(sys_name, "Heat Recovery"),
                    availability_schedule_name = avail,
                    nominal_supply_air_flow_rate = "Autosize",
                    sensible_effectiveness_at_100_heating_air_flow = hr_eff,
                    latent_effectiveness_at_100_heating_air_flow = 0,
                    sensible_effectiveness_at_75_heating_air_flow = hr_eff +
                        0.05,
                    latent_effectiveness_at_75_heating_air_flow = 0,
                    sensible_effectiveness_at_100_cooling_air_flow = hr_eff,
                    latent_effectiveness_at_100_cooling_air_flow = 0,
                    sensible_effectiveness_at_75_cooling_air_flow = hr_eff +
                        0.05,
                    latent_effectiveness_at_75_cooling_air_flow = 0,
                    supply_air_inlet_node_name = oa_inlet,
                    supply_air_outlet_node_name = hr_sup_out,
                    exhaust_air_inlet_node_name = relief_out,
                    exhaust_air_outlet_node_name = hr_exh_out,
                    nominal_electric_power = 250,
                    supply_air_outlet_temperature_control = "Yes",
                    heat_exchanger_type = "Plate",
                    frost_control_type = "None"
                ),
                `SetpointManager:Scheduled` = list(
                    name = paste(sys_name, "Heat Recovery Air Temp Manager"),
                    control_variable = "Temperature",
                    schedule_name = "Always On",
                    setpoint_node_or_nodelist_name = hr_sup_out
                )
            )
            oa_equip <- list(
                name = paste(sys_name, "OA Equipment"),
                component_1_object_type = "HeatExchanger:AirToAir:SensibleAndLatent",
                component_1_name = paste(sys_name, "Heat Recovery"),
                component_2_object_type = "OutdoorAir:Mixer",
                component_2_name = paste(sys_name, "OA Mixing Box")
            )
        }

        out$add(
            `OutdoorAir:NodeList` = list(node_or_nodelist_name_1 = oa_inlet),
            `OutdoorAir:Mixer` = list(
                name = paste(sys_name, "OA Mixing Box"),
                mixed_air_node_name = mixed_out,
                outdoor_air_stream_node_name = oa_mixer_in,
                relief_air_stream_node_name = relief_out,
                return_air_stream_node_name = ret_fan_out
            ),
            `Controller:OutdoorAir` = list(
                name = paste(sys_name, "OA Controller"),
                relief_air_outlet_node_name = relief_out,
                return_air_node_name = ret_fan_out,
                mixed_air_node_name = mixed_out,
                actuator_node_name = oa_inlet,
                minimum_outdoor_air_flow_rate = min_oa,
                maximum_outdoor_air_flow_rate = max_oa,
                economizer_control_type = econ
            ),
            `AirLoopHVAC:ControllerList` = list(
                name = paste(sys_name, "OA Controllers"),
                controller_1_object_type = "Controller:OutdoorAir",
                controller_1_name = paste(sys_name, "OA Controller")
            ),
            `AirLoopHVAC:OutdoorAirSystem:EquipmentList` = oa_equip,
            `AirLoopHVAC:OutdoorAirSystem` = list(
                name = paste(sys_name, "OA System"),
                controller_list_name = paste(sys_name, "OA Controllers"),
                outdoor_air_equipment_list_name = paste(
                    sys_name,
                    "OA Equipment"
                )
            ),
            `Coil:Cooling:Water` = list(
                name = paste(sys_name, "Cooling Coil"),
                availability_schedule_name = avail,
                design_water_flow_rate = "Autosize",
                design_air_flow_rate = "Autosize",
                design_inlet_water_temperature = "Autosize",
                design_inlet_air_temperature = "Autosize",
                design_outlet_air_temperature = "Autosize",
                design_inlet_air_humidity_ratio = "Autosize",
                design_outlet_air_humidity_ratio = "Autosize",
                water_inlet_node_name = chw_in,
                water_outlet_node_name = chw_out,
                air_inlet_node_name = mixed_out,
                air_outlet_node_name = cool_out
            ),
            `Coil:Heating:Water` = list(
                name = paste(sys_name, "Heating Coil"),
                availability_schedule_name = avail,
                u_factor_times_area_value = "Autosize",
                maximum_water_flow_rate = "Autosize",
                water_inlet_node_name = hw_in,
                water_outlet_node_name = hw_out,
                air_inlet_node_name = cool_out,
                air_outlet_node_name = heat_out
            ),
            `Controller:WaterCoil` = list(
                name = paste(sys_name, "Cooling Coil Controller"),
                control_variable = "Temperature",
                action = "Reverse",
                actuator_variable = "Flow",
                sensor_node_name = cool_out,
                actuator_node_name = chw_in,
                controller_convergence_tolerance = 0.002,
                maximum_actuated_flow = "Autosize",
                minimum_actuated_flow = 0
            ),
            `Controller:WaterCoil` = list(
                name = paste(sys_name, "Heating Coil Controller"),
                control_variable = "Temperature",
                action = "Normal",
                actuator_variable = "Flow",
                sensor_node_name = heat_out,
                actuator_node_name = hw_in,
                controller_convergence_tolerance = 0.002,
                maximum_actuated_flow = "Autosize",
                minimum_actuated_flow = 0
            ),
            `AirLoopHVAC:ControllerList` = list(
                name = paste(sys_name, "Controllers"),
                controller_1_object_type = "Controller:WaterCoil",
                controller_1_name = paste(sys_name, "Cooling Coil Controller"),
                controller_2_object_type = "Controller:WaterCoil",
                controller_2_name = paste(sys_name, "Heating Coil Controller")
            ),
            Branch = list(
                name = paste(sys_name, "Main Branch"),
                component_1_object_type = fan_cls,
                component_1_name = paste(sys_name, "Return Fan"),
                component_1_inlet_node_name = inlet_node,
                component_1_outlet_node_name = ret_fan_out,
                component_2_object_type = "AirLoopHVAC:OutdoorAirSystem",
                component_2_name = paste(sys_name, "OA System"),
                component_2_inlet_node_name = ret_fan_out,
                component_2_outlet_node_name = mixed_out,
                component_3_object_type = "Coil:Cooling:Water",
                component_3_name = paste(sys_name, "Cooling Coil"),
                component_3_inlet_node_name = mixed_out,
                component_3_outlet_node_name = cool_out,
                component_4_object_type = "Coil:Heating:Water",
                component_4_name = paste(sys_name, "Heating Coil"),
                component_4_inlet_node_name = cool_out,
                component_4_outlet_node_name = heat_out,
                component_5_object_type = fan_cls,
                component_5_name = paste(sys_name, "Supply Fan"),
                component_5_inlet_node_name = heat_out,
                component_5_outlet_node_name = sup_fan_out
            ),
            BranchList = list(
                name = paste(sys_name, "Branches"),
                branch_1_name = paste(sys_name, "Main Branch")
            )
        )

        # Zone terminals, splitter, mixer, and thermostats.
        splitter_fields <- list(
            name = paste(sys_name, "Zone Splitter"),
            inlet_node_name = demand_in
        )
        mixer_fields <- list(
            name = paste(sys_name, "Zone Mixer"),
            outlet_node_name = demand_out
        )
        for (zi in seq_len(nrow(z_tbl))) {
            zname <- z_tbl[["Zone Name"]][[zi]]
            z_in <- paste(zname, "Supply Inlet")
            z_ret <- paste(zname, "Return Outlet")
            z_air <- paste(zname, "Zone Air Node")
            splitter_fields[[paste0("outlet_", zi, "_node_name")]] <- z_in
            mixer_fields[[paste0("inlet_", zi, "_node_name")]] <- z_ret

            if (is_vav) {
                has_reheat <- identical(
                    z_tbl[["Reheat Coil Type"]][[zi]],
                    "Electric"
                )
                damp_out <- paste(zname, "Damper Outlet")
                term_name <- paste(
                    zname,
                    if (has_reheat) "VAV Reheat" else "VAV"
                )
                adu_name <- paste(zname, "AT")
                if (has_reheat) {
                    coil_name <- paste(zname, "VAV Reheat Coil")
                    out$add(
                        `Coil:Heating:Electric` = list(
                            name = coil_name,
                            availability_schedule_name = avail,
                            efficiency = 1,
                            nominal_capacity = "Autosize",
                            air_inlet_node_name = damp_out,
                            air_outlet_node_name = z_in
                        ),
                        `AirTerminal:SingleDuct:VAV:Reheat` = list(
                            name = term_name,
                            availability_schedule_name = avail,
                            damper_air_outlet_node_name = damp_out,
                            air_inlet_node_name = paste(zname, "VAV Inlet"),
                            maximum_air_flow_rate = "Autosize",
                            zone_minimum_air_flow_input_method = "Constant",
                            constant_minimum_air_flow_fraction = 0.3,
                            reheat_coil_object_type = "Coil:Heating:Electric",
                            reheat_coil_name = coil_name,
                            air_outlet_node_name = z_in
                        )
                    )
                    splitter_fields[[paste0(
                        "outlet_",
                        zi,
                        "_node_name"
                    )]] <- paste(
                        zname,
                        "VAV Inlet"
                    )
                    term_cls <- "AirTerminal:SingleDuct:VAV:Reheat"
                } else {
                    out$add(
                        `AirTerminal:SingleDuct:VAV:NoReheat` = list(
                            name = term_name,
                            availability_schedule_name = avail,
                            air_outlet_node_name = z_in,
                            air_inlet_node_name = paste(zname, "VAV Inlet"),
                            maximum_air_flow_rate = "Autosize",
                            zone_minimum_air_flow_input_method = "Constant",
                            constant_minimum_air_flow_fraction = 0.3
                        )
                    )
                    splitter_fields[[paste0(
                        "outlet_",
                        zi,
                        "_node_name"
                    )]] <- paste(
                        zname,
                        "VAV Inlet"
                    )
                    term_cls <- "AirTerminal:SingleDuct:VAV:NoReheat"
                }
                out$add(
                    `ZoneHVAC:AirDistributionUnit` = list(
                        name = adu_name,
                        air_distribution_unit_outlet_node_name = z_in,
                        air_terminal_object_type = term_cls,
                        air_terminal_name = term_name
                    )
                )
                eq1_cls <- "ZoneHVAC:AirDistributionUnit"
                eq1_name <- adu_name
            } else {
                term_name <- paste(zname, "Direct Air")
                out$add(
                    `AirTerminal:SingleDuct:Uncontrolled` = list(
                        name = term_name,
                        availability_schedule_name = avail,
                        zone_supply_air_node_name = z_in,
                        maximum_air_flow_rate = "Autosize"
                    )
                )
                eq1_cls <- "AirTerminal:SingleDuct:Uncontrolled"
                eq1_name <- term_name
            }

            eq_list <- paste(zname, "Equipment")
            out$add(
                `ZoneHVAC:EquipmentList` = list(
                    name = eq_list,
                    zone_equipment_1_object_type = eq1_cls,
                    zone_equipment_1_name = eq1_name,
                    zone_equipment_1_cooling_sequence = 1,
                    zone_equipment_1_heating_or_no_load_sequence = 1
                ),
                `ZoneHVAC:EquipmentConnections` = list(
                    zone_name = zname,
                    zone_conditioning_equipment_list_name = eq_list,
                    zone_air_inlet_node_or_nodelist_name = z_in,
                    zone_air_node_name = z_air,
                    zone_return_air_node_or_nodelist_name = z_ret
                )
            )
            t_name <- z_tbl[["Template Thermostat Name"]][[zi]]
            t_row <- t_tbl[t_tbl[["Name"]] == t_name]
            out$add(
                `ThermostatSetpoint:DualSetpoint` = list(
                    name = paste(zname, "Dual SP"),
                    heating_setpoint_temperature_schedule_name = t_row[[
                        "Heating Setpoint Schedule Name"
                    ]][[1L]],
                    cooling_setpoint_temperature_schedule_name = t_row[[
                        "Cooling Setpoint Schedule Name"
                    ]][[1L]]
                ),
                `ZoneControl:Thermostat` = list(
                    name = paste(zname, "Thermostat"),
                    zone_or_zonelist_name = zname,
                    control_type_schedule_name = "Always On",
                    control_1_object_type = "ThermostatSetpoint:DualSetpoint",
                    control_1_name = paste(zname, "Dual SP")
                )
            )
        }

        do.call(out$add, list(`AirLoopHVAC:ZoneSplitter` = splitter_fields))
        do.call(out$add, list(`AirLoopHVAC:ZoneMixer` = mixer_fields))
        out$add(
            `AirLoopHVAC:SupplyPath` = list(
                name = paste(sys_name, "Supply Path"),
                supply_air_path_inlet_node_name = demand_in,
                component_1_object_type = "AirLoopHVAC:ZoneSplitter",
                component_1_name = paste(sys_name, "Zone Splitter")
            ),
            `AirLoopHVAC:ReturnPath` = list(
                name = paste(sys_name, "Return Path"),
                return_air_path_outlet_node_name = demand_out,
                component_1_object_type = "AirLoopHVAC:ZoneMixer",
                component_1_name = paste(sys_name, "Zone Mixer")
            ),
            AirLoopHVAC = list(
                name = sys_name,
                controller_list_name = paste(sys_name, "Controllers"),
                design_supply_air_flow_rate = "Autosize",
                branch_list_name = paste(sys_name, "Branches"),
                supply_side_inlet_node_name = inlet_node,
                demand_side_outlet_node_name = demand_out,
                demand_side_inlet_node_names = demand_in,
                supply_side_outlet_node_names = sup_fan_out
            )
        )

        if (!is_vav) {
            ctrl_zone <- z_tbl[["Zone Name"]][[1L]]
            out$add(
                `SetpointManager:MixedAir` = list(
                    name = paste(sys_name, "Cooling Coil Air Temp Manager"),
                    control_variable = "Temperature",
                    reference_setpoint_node_name = sup_fan_out,
                    fan_inlet_node_name = heat_out,
                    fan_outlet_node_name = sup_fan_out,
                    setpoint_node_or_nodelist_name = cool_out
                ),
                `SetpointManager:MixedAir` = list(
                    name = paste(sys_name, "Economizer Air Temp Manager"),
                    control_variable = "Temperature",
                    reference_setpoint_node_name = sup_fan_out,
                    fan_inlet_node_name = heat_out,
                    fan_outlet_node_name = sup_fan_out,
                    setpoint_node_or_nodelist_name = mixed_out
                ),
                `SetpointManager:SingleZone:Cooling` = list(
                    name = paste(sys_name, "Cooling Supply Air Temp Manager"),
                    minimum_supply_air_temperature = 12,
                    maximum_supply_air_temperature = 36,
                    control_zone_name = ctrl_zone,
                    zone_node_name = paste(ctrl_zone, "Zone Air Node"),
                    zone_inlet_node_name = paste(ctrl_zone, "Supply Inlet"),
                    setpoint_node_or_nodelist_name = sup_fan_out
                ),
                `SetpointManager:SingleZone:Heating` = list(
                    name = paste(sys_name, "Heating Supply Air Temp Manager"),
                    minimum_supply_air_temperature = 12,
                    maximum_supply_air_temperature = 36,
                    control_zone_name = ctrl_zone,
                    zone_node_name = paste(ctrl_zone, "Zone Air Node"),
                    zone_inlet_node_name = paste(ctrl_zone, "Supply Inlet"),
                    setpoint_node_or_nodelist_name = sup_fan_out
                )
            )
        } else {
            sp_sched <- unname(unlist(sys_obj$value(
                "cooling_coil_setpoint_schedule_name"
            )))
            out$add(
                `SetpointManager:Scheduled` = list(
                    name = paste(sys_name, "Supply Air Temp Manager"),
                    control_variable = "Temperature",
                    schedule_name = sp_sched,
                    setpoint_node_or_nodelist_name = sup_fan_out
                )
            )
        }
    }

    if ("HVACTemplate:System:ConstantVolume" %in% model$class_name()) {
        for (obj in model$objects_in_class(
            "HVACTemplate:System:ConstantVolume"
        )) {
            expand_air_system(obj, is_vav = FALSE)
        }
    }
    if ("HVACTemplate:System:VAV" %in% model$class_name()) {
        for (obj in model$objects_in_class("HVACTemplate:System:VAV")) {
            expand_air_system(obj, is_vav = TRUE)
        }
    }

    # Expand both boundary water plant loops (Chilled Water & Hot Water).
    add_plant_loop <- function(role, coils) {
        cold <- role == "cooling"
        loop_name <- hvac__plant_loop_name(role, expanded = TRUE)
        mgr_name <- hvac__plant_temp_manager_name(role)
        dist_cls <- if (cold) "DistrictCooling" else "DistrictHeating"
        dist_name <- if (cold) {
            "DeST Water Cooling Boundary"
        } else {
            "DeST Water Heating Boundary"
        }
        prefix <- if (cold) "ChW" else "HW"
        dist_in <- paste(prefix, "Source Inlet")
        dist_out <- paste(prefix, "Source Outlet")
        dist_fields <- list(
            name = dist_name,
            nominal_capacity = "Autosize"
        )
        if (cold) {
            dist_fields$chilled_water_inlet_node_name <- dist_in
            dist_fields$chilled_water_outlet_node_name <- dist_out
        } else {
            dist_fields$hot_water_inlet_node_name <- dist_in
            dist_fields$hot_water_outlet_node_name <- dist_out
        }
        do.call(out$add, stats::setNames(list(dist_fields), dist_cls))

        sup_branch <- paste(prefix, "Supply Source Branch")
        dem_branch <- paste(prefix, "Demand Coil Branch")
        coil_info <- coils[[1L]]
        out$add(
            Branch = list(
                name = sup_branch,
                component_1_object_type = dist_cls,
                component_1_name = dist_name,
                component_1_inlet_node_name = dist_in,
                component_1_outlet_node_name = dist_out
            ),
            BranchList = list(
                name = paste(prefix, "Supply Branches"),
                branch_1_name = sup_branch
            ),
            Branch = list(
                name = dem_branch,
                component_1_object_type = if (cold) {
                    "Coil:Cooling:Water"
                } else {
                    "Coil:Heating:Water"
                },
                component_1_name = coil_info$name,
                component_1_inlet_node_name = coil_info$inlet,
                component_1_outlet_node_name = coil_info$outlet
            ),
            BranchList = list(
                name = paste(prefix, "Demand Branches"),
                branch_1_name = dem_branch
            ),
            PlantEquipmentList = list(
                name = paste(prefix, "Equipment"),
                equipment_1_object_type = dist_cls,
                equipment_1_name = dist_name
            ),
            `PlantEquipmentOperation:Uncontrolled` = list(
                name = paste(prefix, "Uncontrolled"),
                equipment_list_name = paste(prefix, "Equipment")
            ),
            PlantEquipmentOperationSchemes = list(
                name = paste(prefix, "Operations"),
                control_scheme_1_object_type = "PlantEquipmentOperation:Uncontrolled",
                control_scheme_1_name = paste(prefix, "Uncontrolled"),
                control_scheme_1_schedule_name = "Always On"
            ),
            `SetpointManager:Scheduled` = list(
                name = mgr_name,
                control_variable = "Temperature",
                schedule_name = "Always On",
                setpoint_node_or_nodelist_name = dist_out
            ),
            PlantLoop = list(
                name = loop_name,
                fluid_type = "Water",
                plant_equipment_operation_scheme_name = paste(
                    prefix,
                    "Operations"
                ),
                loop_temperature_setpoint_node_name = dist_out,
                maximum_loop_temperature = 98,
                minimum_loop_temperature = 10,
                maximum_loop_flow_rate = "Autosize",
                minimum_loop_flow_rate = 0,
                plant_loop_volume = "Autocalculate",
                plant_side_inlet_node_name = dist_in,
                plant_side_outlet_node_name = dist_out,
                plant_side_branch_list_name = paste(prefix, "Supply Branches"),
                demand_side_inlet_node_name = coil_info$inlet,
                demand_side_outlet_node_name = coil_info$outlet,
                demand_side_branch_list_name = paste(prefix, "Demand Branches")
            )
        )
    }

    add_plant_loop("cooling", chw_coils)
    add_plant_loop("heating", hw_coils)
    out
}
