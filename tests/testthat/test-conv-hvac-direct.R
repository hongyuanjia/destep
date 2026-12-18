# Extract populated Branch component object types and names in slot order.
hvac_test__branch_components <- function(branch) {
    tbl <- branch$to_table()
    comp <- tbl[tbl$index >= 3L, ]
    n_slots <- max(comp$index - 2L) %/% 4L
    slots <- seq_len(n_slots)
    base <- 3L + 4L * (slots - 1L)
    types <- comp$value[match(base, comp$index)]
    names <- comp$value[match(base + 1L, comp$index)]
    keep <- !is.na(types) & nzchar(types)
    list(object_type = types[keep], name = names[keep])
}

test_that("native direct HVAC builds valid final IDFs across EnergyPlus 9.0.1 to 26.2.0 without ExpandObjects", {
    versions <- c("9.0.1", "9.1.0", "9.2.0", "23.1.0", "26.2.0")

    # Single-zone CAV without reheat: version-aware terminal class and EquipmentList fractions.
    con_plain <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = 0
    )
    on.exit(DBI::dbDisconnect(con_plain), add = TRUE)

    for (ver in versions) {
        base <- hvac_test__base_idf(con_plain, ver)
        out <- hvac_test__commit(con_plain, base)
        ep <- out$model
        expect_true(ep$is_valid("final"), info = paste("SZ-CAV plain", ver))
        expect_false(any(grepl(
            "^(HVACTemplate:|District|Chiller:|Boiler:|CoolingTower:)",
            ep$class_name()
        )))
        if (numeric_version(ver) < numeric_version("9.3.0")) {
            expect_equal(
                ep$object_num(class = "AirTerminal:SingleDuct:Uncontrolled"),
                1L
            )
            expect_equal(
                ep$object_num(class = "ZoneHVAC:AirDistributionUnit"),
                0L
            )
        } else {
            expect_equal(
                ep$object_num(
                    class = "AirTerminal:SingleDuct:ConstantVolume:NoReheat"
                ),
                1L
            )
            expect_equal(
                ep$object_num(class = "ZoneHVAC:AirDistributionUnit"),
                1L
            )
        }
        eq <- ep$to_table(class = "ZoneHVAC:EquipmentList", wide = TRUE)
        if (ver == "9.0.1") {
            expect_false(
                "Zone Equipment 1 Sequential Cooling Fraction" %in% names(eq)
            )
            expect_false(
                "Zone Equipment 1 Sequential Cooling Fraction Schedule Name" %in%
                    names(eq)
            )
        } else if (ver == "9.1.0") {
            expect_equal(
                as.numeric(eq[[
                    "Zone Equipment 1 Sequential Cooling Fraction"
                ]]),
                1
            )
        } else {
            expect_true(
                "Zone Equipment 1 Sequential Cooling Fraction Schedule Name" %in%
                    names(eq)
            )
        }
        sizing_dst <- ep$to_table(class = "SizingPeriod:WeatherFileDays")
        expect_identical(
            sizing_dst$value[
                sizing_dst$field == "Use Weather File Daylight Saving Period"
            ],
            "No"
        )
        pumps <- ep$to_table(class = "Pump:VariableSpeed", wide = TRUE)
        expect_equal(nrow(pumps), 2L)
        expect_equal(as.numeric(pumps[["Design Pump Head"]]), c(0, 0))
    }

    # Full-feature single-zone CAV: reheat, sensible heat recovery, humidifier,
    # dehumidification, supply-RH EMS, and 2-pipe water boundary across all versions.
    con_full <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 1L,
        terminal_max = 1500,
        humidifier = 2L,
        heat_recover = 2L,
        recovery_eff = 0.55,
        room_rh_min = 0.4,
        room_rh_max = 0.6,
        supply_rh_min = 0.25,
        supply_rh_max = 1
    )
    on.exit(DBI::dbDisconnect(con_full), add = TRUE)

    for (ver in versions) {
        base <- hvac_test__base_idf(con_full, ver)
        expect_warning(
            out <- hvac_test__commit(con_full, base),
            class = "destep_assumed_hvac_terminal_type"
        )
        ep <- out$model
        expect_true(ep$is_valid("final"), info = paste("SZ-CAV full", ver))
        expect_equal(ep$object_num(class = "ZoneControl:Humidistat"), 1L)
        expect_equal(
            ep$object_num(class = "HeatExchanger:AirToAir:SensibleAndLatent"),
            1L
        )
        expect_equal(ep$object_num(class = "Humidifier:Steam:Electric"), 1L)
        expect_equal(
            ep$object_num(class = "PlantComponent:TemperatureSource"),
            2L
        )
        expect_equal(nrow(out$result$audit$ems_provenance), 2L)
        if (ver == "26.2.0") {
            hm <- ep$to_table(class = "ZoneControl:Humidistat", wide = TRUE)
            expect_identical(
                hm[["Humidifying Setpoint Schedule Name"]],
                "Room RH Min"
            )
            expect_identical(
                hm[["Dehumidifying Setpoint Schedule Name"]],
                "Room RH Max"
            )
        }
    }

    # Multizone CAV, multizone VAV, and multi-system models across versions.
    con_mzcav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        fresh_air_type = 6L,
        water_type = 2L,
        terminal_max = c(2000, 0),
        humidifier = 2L,
        room_rh_min = 0.35,
        room_rh_max = 0.65
    )
    on.exit(DBI::dbDisconnect(con_mzcav), add = TRUE)

    con_mzvav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = c(3000, 4000)
    )
    on.exit(DBI::dbDisconnect(con_mzvav), add = TRUE)

    con_multi <- hvac_test__synthetic_multi_system_dest()
    on.exit(DBI::dbDisconnect(con_multi), add = TRUE)

    for (ver in versions) {
        base_cav <- hvac_test__base_idf(con_mzcav, ver)
        out_cav <- suppressWarnings(hvac_test__commit(con_mzcav, base_cav))
        expect_true(
            out_cav$model$is_valid("final"),
            info = paste("MZ-CAV", ver)
        )
        expect_equal(
            out_cav$model$object_num(class = "Fan:ConstantVolume"),
            2L
        )
        expect_equal(
            out_cav$model$object_num(class = "Fan:VariableVolume"),
            0L
        )

        base_vav <- hvac_test__base_idf(con_mzvav, ver)
        out_vav <- suppressWarnings(hvac_test__commit(
            con_mzvav,
            base_vav,
            options = list(return_fan_power_coefficient_1 = 0.25)
        ))
        expect_true(
            out_vav$model$is_valid("final"),
            info = paste("MZ-VAV", ver)
        )
        expect_equal(
            out_vav$model$object_num(class = "Fan:VariableVolume"),
            2L
        )

        base_multi <- hvac_test__base_idf(con_multi, ver)
        out_multi <- suppressWarnings(hvac_test__commit(con_multi, base_multi))
        ep_m <- out_multi$model
        expect_true(
            ep_m$is_valid("final"),
            info = paste("Multi-system", ver)
        )
        expect_equal(ep_m$object_num(class = "AirLoopHVAC"), 2L)
        expect_equal(ep_m$object_num(class = "PlantLoop"), 2L)
        expect_equal(
            ep_m$object_num(class = "PlantComponent:TemperatureSource"),
            2L
        )
        # Each shared water loop connects both air systems' coils plus bypass.
        chw_split <- ep_m$object(
            "DeST Chilled Water Loop ChW Demand Splitter"
        )$to_table()
        expect_true(
            "DeST AC_SYS 1 Cooling Coil ChW Branch" %in% chw_split$value
        )
        expect_true(
            "DeST AC_SYS 2 Cooling Coil ChW Branch" %in% chw_split$value
        )
        hw_split <- ep_m$object(
            "DeST Hot Water Loop HW Demand Splitter"
        )$to_table()
        expect_true(
            "DeST AC_SYS 1 Heating Coil HW Branch" %in% hw_split$value
        )
        expect_true(
            "DeST AC_SYS 2 Heating Coil HW Branch" %in% hw_split$value
        )
    }
})

test_that("native direct HVAC emits pure-ASCII objects and intact EMS sensors on 9.0.1 with upfront normalization", {
    con <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 2L,
        terminal_max = 1200,
        humidifier = 2L,
        room_rh_min = 0.4,
        room_rh_max = 0.6,
        supply_rh_min = 0.25,
        supply_rh_max = 1
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(
        con,
        "UPDATE ROOM SET NAME = '\u529e\u516c\u5ba41' WHERE ID = 1"
    )
    DBI::dbExecute(
        con,
        "UPDATE SCHEDULE_YEAR SET NAME = '\u7a7a\u8c03\u65f6\u95f4\u8868' WHERE SCHEDULE_ID = 1"
    )
    DBI::dbExecute(
        con,
        "UPDATE SCHEDULE_YEAR SET NAME = '\u623f\u95f4\u6e7f\u5ea6\u4e0b\u9650' WHERE SCHEDULE_ID = 4"
    )
    DBI::dbExecute(
        con,
        "UPDATE SCHEDULE_YEAR SET NAME = '\u9001\u98ce\u6e7f\u5ea6\u4e0b\u9650' WHERE SCHEDULE_ID = 11"
    )

    # Upfront tmpdb normalization converts all non-ASCII source names to pure
    # ASCII before base IDF assembly and HVAC conversion.
    conv__update_names(con, ascii_only = TRUE)
    base <- hvac_test__base_idf(con, "9.0.1")
    before <- base$to_table()
    res <- suppressWarnings(hvac__convert(con, base, compile = FALSE))
    # hvac__convert() performs zero in-place mutations on `base` even on 9.0.1.
    expect_identical(base$to_table(), before)

    conv__commit_outputs(base, res)
    expect_true(base$is_valid("final"))
    all_names <- unlist(base$object_name(), use.names = FALSE)
    expect_false(any(grepl("[^\\x01-\\x7f]", all_names, perl = TRUE)))

    # Supply-RH EMS sensor references the exact upfront-normalized ASCII schedule.
    sensors <- base$to_table(
        class = "EnergyManagementSystem:Sensor",
        wide = TRUE,
        string_value = TRUE
    )
    rh_sensor <- sensors[sensors$Name == "DeST_Supply_RH_1_RH", ]
    expect_equal(nrow(rh_sensor), 1L)
    expect_identical(
        rh_sensor[["Output:Variable or Output:Meter Index Key Name"]],
        "DeST Schedule Year 11"
    )
    expect_true(
        "DeST Schedule Year 11" %in%
            base$object_name(class = "Schedule:Constant", simplify = TRUE)
    )
})

test_that("native direct HVAC preserves Main Branch topology, controller order, and plant wiring", {
    # 1. Single-zone CAV: Heating Coil before Cooling Coil, Humidifier before
    #    Supply Fan, HX recovering from zone exhaust, and 2-pipe water boundary.
    con_sz <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 1L,
        terminal_max = 1500,
        humidifier = 2L,
        heat_recover = 2L,
        recovery_eff = 0.55,
        room_rh_min = 0.4,
        room_rh_max = 0.6,
        supply_rh_min = 0.25,
        supply_rh_max = 1
    )
    on.exit(DBI::dbDisconnect(con_sz), add = TRUE)
    ep_sz <- suppressWarnings(hvac_test__commit(
        con_sz,
        hvac_test__base_idf(con_sz, "26.2.0")
    ))$model
    expect_true(ep_sz$is_valid("final"))
    sz_branch <- hvac_test__branch_components(
        ep_sz$object("DeST AC_SYS 1 Main Branch")
    )
    expect_identical(
        sz_branch$object_type,
        c(
            "Fan:ConstantVolume",
            "AirLoopHVAC:OutdoorAirSystem",
            "Coil:Heating:Water",
            "Coil:Cooling:Water",
            "Humidifier:Steam:Electric",
            "Fan:ConstantVolume"
        )
    )
    sz_ctrl <- unname(unlist(ep_sz$object("DeST AC_SYS 1 Controllers")$value()))
    expect_identical(
        sz_ctrl[c(3L, 5L)],
        c(
            "DeST AC_SYS 1 Heating Coil Controller",
            "DeST AC_SYS 1 Cooling Coil Controller"
        )
    )
    hx <- ep_sz$object("DeST AC_SYS 1 Heat Recovery")
    exh <- ep_sz$object("Zone_1 Exhaust Fan")
    expect_identical(
        unname(unlist(hx$value("exhaust_air_inlet_node_name"))),
        unname(unlist(exh$value("air_outlet_node_name")))
    )
    expect_equal(as.numeric(unlist(hx$value("nominal_electric_power"))), 0)
    expect_identical(
        unname(unlist(hx$value("supply_air_outlet_temperature_control"))),
        "No"
    )
    pl_sz <- ep_sz$to_table(class = "PlantLoop", wide = TRUE)
    expect_equal(as.numeric(pl_sz[["Minimum Loop Temperature"]]), c(0.1, 0.1))
    expect_equal(as.numeric(pl_sz[["Maximum Loop Temperature"]]), c(99.9, 99.9))
    expect_identical(
        tolower(pl_sz[["Plant Loop Volume"]]),
        c("autocalculate", "autocalculate")
    )
    pumps_sz <- ep_sz$to_table(class = "Pump:VariableSpeed", wide = TRUE)
    expect_equal(as.numeric(pumps_sz[["Design Pump Head"]]), c(0, 0))
    expect_equal(
        as.numeric(pumps_sz[[
            "Fraction of Motor Inefficiencies to Fluid Stream"
        ]]),
        c(0, 0)
    )
    # Single-pass emission binds final two-pipe coil/loop availability, cooling
    # coil dehumidification override, and object comments directly at birth.
    expect_identical(
        unname(unlist(
            ep_sz$object("DeST AC_SYS 1 Cooling Coil")$value(
                "availability_schedule_name"
            )
        )),
        "DeST Two Pipe Cooling Availability"
    )
    expect_identical(
        unname(unlist(
            ep_sz$object("DeST AC_SYS 1 Heating Coil")$value(
                "availability_schedule_name"
            )
        )),
        "DeST Two Pipe Heating Availability"
    )
    expect_identical(
        unname(unlist(
            ep_sz$object(
                "DeST Chilled Water Loop Chilled Water Loop"
            )$value("availability_manager_list_name")
        )),
        "DeST Two Pipe Cooling Availability Manager List"
    )
    expect_identical(
        unname(unlist(
            ep_sz$object("DeST Hot Water Loop Hot Water Loop")$value(
                "availability_manager_list_name"
            )
        )),
        "DeST Two Pipe Heating Availability Manager List"
    )
    cool_ctrl <- ep_sz$object("DeST AC_SYS 1 Cooling Coil Controller")
    expect_identical(
        unname(unlist(cool_ctrl$value("control_variable"))),
        "TemperatureAndHumidityRatio"
    )
    expect_match(
        paste(cool_ctrl$comment(), collapse = "\n"),
        "Room RH maximum",
        fixed = TRUE
    )
    expect_match(
        paste(
            ep_sz$object("Zone_1 Terminal Electric Reheat")$comment(),
            collapse = "\n"
        ),
        "SET_TERMINAL_MAX=1500 W",
        fixed = TRUE
    )
    expect_match(
        paste(hx$comment(), collapse = "\n"),
        "DeST HEAT_RECOVER=2",
        fixed = TRUE
    )
    expect_match(
        paste(
            ep_sz$object("DeST AC_SYS 1 Humidifier")$comment(),
            collapse = "\n"
        ),
        "DeST AHU.HUMIDIFIER=2",
        fixed = TRUE
    )
    expect_match(
        paste(
            ep_sz$object("DeST Two Pipe Cooling Availability")$comment(),
            collapse = "\n"
        ),
        "Derived from source two-pipe water",
        fixed = TRUE
    )

    # 2. Multizone CAV: Cooling Coil before Heating Coil, Humidifier before
    #    Supply Fan, ConstantVolume central fans, and matching ControllerList.
    con_mzcav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        fresh_air_type = 6L,
        water_type = 2L,
        terminal_max = c(2000, 0),
        humidifier = 2L,
        room_rh_min = 0.35,
        room_rh_max = 0.65
    )
    on.exit(DBI::dbDisconnect(con_mzcav), add = TRUE)
    ep_mzcav <- suppressWarnings(hvac_test__commit(
        con_mzcav,
        hvac_test__base_idf(con_mzcav, "26.2.0")
    ))$model
    expect_true(ep_mzcav$is_valid("final"))
    mzcav_branch <- hvac_test__branch_components(
        ep_mzcav$object("DeST AC_SYS 1 Main Branch")
    )
    expect_identical(
        mzcav_branch$object_type,
        c(
            "Fan:ConstantVolume",
            "AirLoopHVAC:OutdoorAirSystem",
            "Coil:Cooling:Water",
            "Coil:Heating:Water",
            "Humidifier:Steam:Electric",
            "Fan:ConstantVolume"
        )
    )
    mzcav_ctrl <- unname(unlist(
        ep_mzcav$object("DeST AC_SYS 1 Controllers")$value()
    ))
    expect_identical(
        mzcav_ctrl[c(3L, 5L)],
        c(
            "DeST AC_SYS 1 Cooling Coil Controller",
            "DeST AC_SYS 1 Heating Coil Controller"
        )
    )

    # 3. Multizone VAV: Cooling Coil before Heating Coil, VariableVolume central
    #    fans, return-fan curve override isolated from Supply Fan curve.
    con_mzvav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = c(3000, 4000)
    )
    on.exit(DBI::dbDisconnect(con_mzvav), add = TRUE)
    ep_mzvav <- suppressWarnings(hvac_test__commit(
        con_mzvav,
        hvac_test__base_idf(con_mzvav, "26.2.0"),
        options = list(return_fan_power_coefficient_1 = 0.25)
    ))$model
    expect_true(ep_mzvav$is_valid("final"))
    mzvav_branch <- hvac_test__branch_components(
        ep_mzvav$object("DeST AC_SYS 1 Main Branch")
    )
    expect_identical(
        mzvav_branch$object_type,
        c(
            "Fan:VariableVolume",
            "AirLoopHVAC:OutdoorAirSystem",
            "Coil:Cooling:Water",
            "Coil:Heating:Water",
            "Fan:VariableVolume"
        )
    )
    vav_fans <- ep_mzvav$to_table(class = "Fan:VariableVolume", wide = TRUE)
    expect_equal(
        as.numeric(vav_fans[["Fan Power Coefficient 1"]][
            grepl("Return Fan$", vav_fans$Name)
        ]),
        0.25
    )
    expect_equal(
        as.numeric(vav_fans[["Fan Power Coefficient 1"]][
            grepl("Supply Fan$", vav_fans$Name)
        ]),
        0
    )
    expect_equal(
        as.numeric(vav_fans[["Fan Power Coefficient 4"]][
            grepl("Supply Fan$", vav_fans$Name)
        ]),
        1
    )

    # 4. Multi-system shared 4-pipe water loops preserve per-system coil ordering
    #    and shared PlantComponent:TemperatureSource + Sizing:Plant parameters.
    con_multi <- hvac_test__synthetic_multi_system_dest()
    on.exit(DBI::dbDisconnect(con_multi), add = TRUE)
    ep_multi <- suppressWarnings(hvac_test__commit(
        con_multi,
        hvac_test__base_idf(con_multi, "26.2.0")
    ))$model
    expect_true(ep_multi$is_valid("final"))
    expect_identical(
        hvac_test__branch_components(
            ep_multi$object("DeST AC_SYS 1 Main Branch")
        )$object_type[3:4],
        c("Coil:Heating:Water", "Coil:Cooling:Water")
    )
    expect_identical(
        hvac_test__branch_components(
            ep_multi$object("DeST AC_SYS 2 Main Branch")
        )$object_type[3:4],
        c("Coil:Cooling:Water", "Coil:Heating:Water")
    )
    ts_tbl <- ep_multi$to_table(
        class = "PlantComponent:TemperatureSource",
        wide = TRUE
    )
    expect_setequal(
        ts_tbl[["Source Temperature Schedule Name"]],
        c("Cold Water", "Hot Water")
    )
    sp_tbl <- ep_multi$to_table(class = "Sizing:Plant", wide = TRUE)
    expect_equal(nrow(sp_tbl), 2L)
})

test_that("hvac_direct__target_profile unifies capability checks and IDD metadata in one pass", {
    con <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 1L,
        terminal_max = 1500,
        humidifier = 2L,
        heat_recover = 2L,
        recovery_eff = 0.55,
        room_rh_min = 0.4,
        room_rh_max = 0.6,
        supply_rh_min = 0.25,
        supply_rh_max = 1
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    sources <- suppressWarnings(hvac__system_sources(con))

    prof_901 <- hvac_direct__target_profile(eplusr::empty_idf("9.0.1"), sources)
    expect_true(prof_901$use_uncontrolled)
    expect_false(prof_901$eq_has_seq_fraction)
    expect_true(prof_901$hx_has_75_fields)
    expect_length(prof_901$humidistat_rh_fields, 2L)
    expect_true(prof_901$features$has_single_cav)
    expect_true(prof_901$features$has_single_reheat)
    expect_true(prof_901$features$has_recovery)
    expect_true(prof_901$features$has_humidifier)
    expect_true(prof_901$features$has_humidity_control)
    expect_true(prof_901$features$has_single_humidity)
    expect_true(prof_901$features$has_supply_rh_ems)
    expect_false(prof_901$features$has_multi_humidity)

    prof_910 <- hvac_direct__target_profile(eplusr::empty_idf("9.1.0"), sources)
    expect_true(prof_910$use_uncontrolled)
    expect_true(prof_910$eq_has_seq_fraction)
    expect_true(prof_910$hx_has_75_fields)

    prof_262 <- hvac_direct__target_profile(
        eplusr::empty_idf("26.2.0"),
        sources
    )
    expect_false(prof_262$use_uncontrolled)
    expect_false(prof_262$eq_has_seq_fraction)
    expect_false(prof_262$hx_has_75_fields)
    expect_identical(
        prof_262$humidistat_rh_fields,
        c(
            "Humidifying Setpoint Schedule Name",
            "Dehumidifying Setpoint Schedule Name"
        )
    )

    # Missing required IDD class fails cleanly with the typed condition class.
    fake_model <- list(
        class_name = function(all = FALSE) c("AirLoopHVAC", "Branch"),
        version = function() numeric_version("9.0.1")
    )
    expect_error(
        hvac_direct__target_profile(fake_model, sources),
        class = "destep_unsupported_hvac_target_capability"
    )
})

test_that("deferred HVAC spec chunks isolate per-object comments strictly by (id, class)", {
    ep <- eplusr::empty_idf("23.1.0")
    shared_name <- "DeST AC_SYS 1 Shared Component"

    # Two distinct classes intentionally share the exact same object name;
    # comments must attach strictly to (id, class) without leaking across
    # classes even when names collide.
    chunk_a <- list(
        "Pipe:Adiabatic" = list(
            name = shared_name,
            inlet_node_name = "Pipe In",
            outlet_node_name = "Pipe Out"
        )
    )
    chunk_b <- list(
        "Controller:WaterCoil" = list(
            name = shared_name,
            control_variable = "TemperatureAndHumidityRatio",
            action = "Reverse",
            actuator_variable = "Flow",
            sensor_node_name = "Cool Out",
            actuator_node_name = "ChW In",
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        ),
        "Controller:WaterCoil" = list(
            name = "DeST AC_SYS 1 Heating Coil Controller",
            control_variable = "Temperature",
            action = "Normal",
            actuator_variable = "Flow",
            sensor_node_name = "Heat Out",
            actuator_node_name = "HW In",
            controller_convergence_tolerance = "Autosize",
            maximum_actuated_flow = "Autosize",
            minimum_actuated_flow = 0
        )
    )
    comments_b <- list(
        list(c("Dehumidification line 1", "Dehumidification line 2")),
        NULL
    )

    flat <- hvac_direct__flatten_spec_chunks(
        list(chunk_a, chunk_b),
        list(NULL, comments_b)
    )
    bundle <- conv__records_from_specs(ep, flat$specs, comments = flat$comments)
    expect_true(conv__is_record_bundle(bundle))
    expect_identical(bundle$comments$class, "Controller:WaterCoil")
    expect_identical(bundle$comments$id, 2L)

    conv__commit_outputs(ep, conv__result(records = bundle))
    pipe_obj <- ep$objects_in_class("Pipe:Adiabatic")[[1L]]
    ctrl_objs <- ep$objects_in_class("Controller:WaterCoil")
    expect_null(pipe_obj$comment())
    expect_identical(
        ctrl_objs[[1L]]$comment(),
        c("Dehumidification line 1", "Dehumidification line 2")
    )
    expect_null(ctrl_objs[[2L]]$comment())
})

test_that("hvac_direct__build performs zero in-place SimulationControl mutation and matches compile = FALSE vs TRUE", {
    con <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 1L,
        terminal_max = 1500,
        humidifier = 2L,
        heat_recover = 2L,
        recovery_eff = 0.55,
        room_rh_min = 0.4,
        room_rh_max = 0.6,
        supply_rh_min = 0.25,
        supply_rh_max = 1
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    # Pre-existing SimulationControl on `base` must NOT be mutated in place
    # by hvac_direct__build() or hvac__convert() (both compile = TRUE and FALSE).
    base_sim <- hvac_test__base_idf(con, "23.1.0")
    base_sim$add(
        SimulationControl = list(
            do_zone_sizing_calculation = "No",
            do_system_sizing_calculation = "No",
            do_plant_sizing_calculation = "No",
            run_simulation_for_sizing_periods = "No",
            run_simulation_for_weather_file_run_periods = "No"
        )
    )
    sim_before <- base_sim$to_table(class = "SimulationControl")
    classes_before <- base_sim$class_name()

    res_eager <- suppressWarnings(hvac__convert(con, base_sim, compile = TRUE))
    expect_identical(base_sim$class_name(), classes_before)
    expect_identical(
        base_sim$to_table(class = "SimulationControl"),
        sim_before
    )

    res_def <- suppressWarnings(hvac__convert(con, base_sim, compile = FALSE))
    expect_null(res_def$objects)
    expect_true(is.list(res_def$records) && length(res_def$records) > 0L)
    expect_identical(base_sim$class_name(), classes_before)
    expect_identical(
        base_sim$to_table(class = "SimulationControl"),
        sim_before
    )

    # include_simulation_control = FALSE omits SimulationControl records even
    # when the target IDF does not yet contain one (used by to_idf()).
    empty_23 <- eplusr::empty_idf("23.1.0")
    common_no_sim <- hvac_direct__common_records(
        empty_23,
        include_simulation_control = FALSE
    )
    expect_false("SimulationControl" %in% common_no_sim$class)
    common_with_sim <- hvac_direct__common_records(
        empty_23,
        include_simulation_control = TRUE
    )
    expect_true("SimulationControl" %in% common_with_sim$class)

    # Deferred (compile = FALSE) and eager (compile = TRUE) produce identical
    # final IDFs across single-zone CAV (full features), multizone CAV, and VAV.
    con_mzcav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        fresh_air_type = 6L,
        water_type = 2L,
        terminal_max = c(2000, 0),
        humidifier = 2L,
        room_rh_min = 0.35,
        room_rh_max = 0.65
    )
    on.exit(DBI::dbDisconnect(con_mzcav), add = TRUE)
    con_mzvav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = c(3000, 4000)
    )
    on.exit(DBI::dbDisconnect(con_mzvav), add = TRUE)

    for (cfg in list(
        list(label = "sz_full", con = con),
        list(label = "mz_cav", con = con_mzcav),
        list(label = "mz_vav", con = con_mzvav)
    )) {
        ep_eager <- hvac_test__base_idf(cfg$con, "23.1.0")
        ep_defer <- hvac_test__base_idf(cfg$con, "23.1.0")
        out_eager <- suppressWarnings(hvac__convert(
            cfg$con,
            ep_eager,
            compile = TRUE
        ))
        out_defer <- suppressWarnings(hvac__convert(
            cfg$con,
            ep_defer,
            compile = FALSE
        ))
        conv__commit_outputs(ep_eager, out_eager)
        conv__commit_outputs(ep_defer, out_defer)
        expect_true(ep_eager$is_valid("final"), info = cfg$label)
        expect_true(ep_defer$is_valid("final"), info = cfg$label)
        expect_identical(
            ep_defer$to_table(),
            ep_eager$to_table(),
            info = cfg$label
        )
        expect_identical(
            eplusr::get_priv_env(ep_defer)$idf_env()$object$comment,
            eplusr::get_priv_env(ep_eager)$idf_env()$object$comment,
            info = cfg$label
        )
    }
})

test_that("source AHU fan-power mapping, VAV overrides, and airside coil autosizing validate across 9.0.1 to 26.2.0 with deferred parity", {
    fan_coeffs <- function(tbl, pattern) {
        as.numeric(unlist(tbl[
            grepl(pattern, Name),
            paste("Fan Power Coefficient", 1:5),
            with = FALSE
        ]))
    }

    con_sz <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        min_fresh_air_m3_h = 120,
        max_fresh_air_m3_h = 600,
        supply_fan_power_kw = 0.25,
        return_fan_power_kw = 0
    )
    con_vav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        min_fresh_air_m3_h = 400,
        max_fresh_air_m3_h = 720,
        supply_fan_power_kw = 0.6,
        return_fan_power_kw = 0.2
    )
    con_vav_fb <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        min_fresh_air_m3_h = 400,
        max_fresh_air_m3_h = 720
    )
    on.exit(
        {
            DBI::dbDisconnect(con_sz)
            DBI::dbDisconnect(con_vav)
            DBI::dbDisconnect(con_vav_fb)
        },
        add = TRUE
    )

    vav_override <- destep_hvac_opts(
        supply_fan_power_coefficient_1 = 0.1,
        supply_fan_power_coefficient_4 = 0.9
    )

    for (ver in c("9.0.1", "23.1.0", "26.2.0")) {
        ep_sz <- hvac_test__commit(
            con_sz,
            hvac_test__base_idf(con_sz, ver)
        )$model
        expect_true(ep_sz$is_valid("final"), info = paste("SZ", ver))
        expect_equal(ep_sz$object_num(class = "Fan:ConstantVolume"), 2L)
        expect_equal(ep_sz$object_num(class = "Fan:VariableVolume"), 0L)
        ss_sz <- ep_sz$to_table(class = "Sizing:System", wide = TRUE)
        expect_identical(ss_sz[["100% Outdoor Air in Cooling"]], "Yes")
        expect_identical(ss_sz[["100% Outdoor Air in Heating"]], "No")
        expect_equal(
            as.numeric(ss_sz[[
                "Central Cooling Design Supply Air Temperature"
            ]]),
            12.761583,
            tolerance = 1e-5
        )
        hw_sz <- ep_sz$to_table(class = "Coil:Heating:Water", wide = TRUE)
        expect_equal(
            as.numeric(c(
                hw_sz[["Rated Inlet Water Temperature"]],
                hw_sz[["Rated Outlet Water Temperature"]]
            )),
            c(60, 49)
        )
        sp_sz <- ep_sz$to_table(class = "Sizing:Parameters", wide = TRUE)
        expect_equal(
            as.numeric(c(
                sp_sz[["Heating Sizing Factor"]],
                sp_sz[["Cooling Sizing Factor"]]
            )),
            c(1.25, 1)
        )

        ep_vav <- hvac_test__commit(
            con_vav,
            hvac_test__base_idf(con_vav, ver)
        )$model
        expect_true(ep_vav$is_valid("final"), info = paste("VAV", ver))
        expect_equal(ep_vav$object_num(class = "Fan:VariableVolume"), 2L)

        ep_fb <- hvac_test__commit(
            con_vav_fb,
            hvac_test__base_idf(con_vav_fb, ver),
            options = vav_override
        )$model
        expect_true(ep_fb$is_valid("final"), info = paste("VAV fb", ver))
        fb_fans <- ep_fb$to_table(class = "Fan:VariableVolume", wide = TRUE)
        expect_equal(fan_coeffs(fb_fans, "Supply Fan$"), c(0.1, 0, 0, 0.9, 0))
        expect_equal(fan_coeffs(fb_fans, "Return Fan$"), c(0, 0, 0, 1, 0))
        ss_fb <- ep_fb$to_table(class = "Sizing:System", wide = TRUE)
        expect_identical(ss_fb[["100% Outdoor Air in Cooling"]], "No")
        expect_identical(ss_fb[["100% Outdoor Air in Heating"]], "Yes")
        expect_equal(
            as.numeric(ss_fb[[
                "Central Cooling Design Supply Air Temperature"
            ]]),
            12.230833,
            tolerance = 1e-5
        )
        w_fb <- as.numeric(ss_fb[[
            "Central Cooling Design Supply Air Humidity Ratio"
        ]])
        expect_lt(w_fb, 0.008)
        expect_equal(w_fb, 0.007979, tolerance = 1e-3)
    }

    # Deferred (compile = FALSE) vs eager (compile = TRUE) exact parity.
    for (cfg in list(
        list(label = "sz_econ", con = con_sz, options = NULL),
        list(
            label = "sz_clamp",
            con = con_sz,
            options = destep_hvac_opts(supply_fan_delta_pressure_pa = 10000)
        ),
        list(label = "vav_src_fan", con = con_vav, options = NULL)
    )) {
        ep_eager <- hvac_test__base_idf(cfg$con, "26.2.0")
        ep_defer <- hvac_test__base_idf(cfg$con, "26.2.0")
        conv__commit_outputs(
            ep_eager,
            hvac__convert(
                cfg$con,
                ep_eager,
                options = cfg$options,
                compile = TRUE
            )
        )
        conv__commit_outputs(
            ep_defer,
            hvac__convert(
                cfg$con,
                ep_defer,
                options = cfg$options,
                compile = FALSE
            )
        )
        expect_true(ep_eager$is_valid("final"), info = cfg$label)
        expect_identical(
            ep_defer$to_table(),
            ep_eager$to_table(),
            info = cfg$label
        )
    }
})

test_that("Sizing:System aligns cooling 100% OA, analytical fan heat rise, and sub-saturated humidity ratio", {
    run_sizing <- function(..., options = NULL) {
        con <- hvac_test__synthetic_dest(ac_sys_type = 0L, n_rooms = 1L, ...)
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        hvac_test__commit(
            con,
            hvac_test__base_idf(con, "26.2.0"),
            options = options
        )$model$to_table(class = "Sizing:System", wide = TRUE)
    }

    # 1. Partial OA vs economizer (types 5 & 6) vs fixed >= 0.999 OA boundary.
    ss_part <- run_sizing(
        fresh_air_type = 1L,
        min_fresh_air_m3_h = 120,
        max_fresh_air_m3_h = 360
    )
    expect_identical(ss_part[["100% Outdoor Air in Cooling"]], "No")
    # Default CAV fallback: delta_t_fan = (600/0.7 + 300/0.7) / (1.204 * 1006)
    # = 1.061500 K -> cool_sizing_t = 12.938500 C (0.9 * W_sat > 0.008).
    expect_equal(
        as.numeric(ss_part[["Central Cooling Design Supply Air Temperature"]]),
        12.938500,
        tolerance = 1e-5
    )
    expect_equal(
        as.numeric(ss_part[[
            "Central Cooling Design Supply Air Humidity Ratio"
        ]]),
        0.008,
        tolerance = 1e-6
    )

    for (fa_type in c(5L, 6L)) {
        ss_econ <- run_sizing(
            fresh_air_type = fa_type,
            min_fresh_air_m3_h = 120,
            max_fresh_air_m3_h = 600
        )
        expect_identical(
            ss_econ[["100% Outdoor Air in Cooling"]],
            "Yes",
            info = paste("FRESH_AIR_TYPE =", fa_type)
        )
    }
    expect_identical(
        run_sizing(
            fresh_air_type = 1L,
            min_fresh_air_m3_h = 599.5,
            max_fresh_air_m3_h = 600
        )[["100% Outdoor Air in Cooling"]],
        "Yes"
    )
    expect_identical(
        run_sizing(
            fresh_air_type = 1L,
            min_fresh_air_m3_h = 598,
            max_fresh_air_m3_h = 600
        )[["100% Outdoor Air in Cooling"]],
        "No"
    )

    # 2. Custom motor/airstream fractions and source AHU fan power drive
    #    analytical -delta_t_fan.
    ss_custom <- run_sizing(
        fresh_air_type = 1L,
        min_fresh_air_m3_h = 120,
        max_fresh_air_m3_h = 360,
        options = destep_hvac_opts(
            supply_fan_delta_pressure_pa = 1000,
            supply_fan_total_efficiency = 0.8,
            supply_fan_motor_efficiency = 0.8,
            supply_fan_motor_in_air_fraction = 0.5,
            return_fan_delta_pressure_pa = 400,
            return_fan_total_efficiency = 0.8,
            return_fan_motor_efficiency = 0.8,
            return_fan_motor_in_air_fraction = 0
        )
    )
    expect_equal(
        as.numeric(ss_custom[[
            "Central Cooling Design Supply Air Temperature"
        ]]),
        12.740943,
        tolerance = 1e-5
    )
    ss_src <- run_sizing(supply_fan_power_kw = 0.25, return_fan_power_kw = 0)
    expect_equal(
        as.numeric(ss_src[["Central Cooling Design Supply Air Temperature"]]),
        12.761583,
        tolerance = 1e-5
    )

    # 3. Chilled-water lower clamp (chw_design + 1.0 = 8.0 C) + sub-saturated W,
    #    and upper guard keeping low source cool_design_t (7.5 C) unraised.
    ss_clamp <- run_sizing(
        options = destep_hvac_opts(supply_fan_delta_pressure_pa = 10000)
    )
    expect_equal(
        as.numeric(ss_clamp[["Central Cooling Design Supply Air Temperature"]]),
        8.0,
        tolerance = 1e-6
    )
    w_clamp <- as.numeric(ss_clamp[[
        "Central Cooling Design Supply Air Humidity Ratio"
    ]])
    expect_lt(w_clamp, 0.006656)
    expect_equal(w_clamp, 0.005990, tolerance = 1e-3)

    ss_low <- run_sizing(supply_t_min = 7.5, supply_t_max = 32)
    expect_equal(
        as.numeric(ss_low[["Central Cooling Design Supply Air Temperature"]]),
        7.5,
        tolerance = 1e-6
    )
    w_low <- as.numeric(ss_low[[
        "Central Cooling Design Supply Air Humidity Ratio"
    ]])
    expect_lt(w_low, 0.006430)
    expect_equal(w_low, 0.005787, tolerance = 1e-3)
})

test_that("heating coil ratings, 100% OA in heating, and Sizing:Parameters align with 60/49 C hot-water plant", {
    run_ep <- function(...) {
        con <- hvac_test__synthetic_dest(...)
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        hvac_test__commit(con, hvac_test__base_idf(con, "26.2.0"))$model
    }

    # 1. VAV (min_supply = 400 m3/h) <= 1.001 vs > 1.001 boundary and CAV OA.
    oa_cases <- list(
        list(ac = 1L, n = 2L, oa = 399.0, max_oa = 720, expected = "No"),
        list(ac = 1L, n = 2L, oa = 399.7, max_oa = 720, expected = "Yes"),
        list(ac = 0L, n = 1L, oa = 600.0, max_oa = 600, expected = "Yes"),
        list(ac = 0L, n = 1L, oa = 120.0, max_oa = 360, expected = "No")
    )
    for (case in oa_cases) {
        ep <- run_ep(
            ac_sys_type = case$ac,
            n_rooms = case$n,
            fresh_air_type = 1L,
            min_fresh_air_m3_h = case$oa,
            max_fresh_air_m3_h = case$max_oa
        )
        expect_identical(
            ep$to_table(class = "Sizing:System", wide = TRUE)[[
                "100% Outdoor Air in Heating"
            ]],
            case$expected,
            info = paste("ac=", case$ac, "oa=", case$oa)
        )
    }

    # 2. 60/49 C Coil:Heating:Water matches 11 K Sizing:Plant heating loop and
    #    Sizing:Parameters uses heating_sizing_factor = 1.25 / cooling = 1.
    ep_hw <- run_ep(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 1L,
        min_fresh_air_m3_h = 120,
        max_fresh_air_m3_h = 360
    )
    hw_coil <- ep_hw$to_table(class = "Coil:Heating:Water", wide = TRUE)
    expect_equal(
        as.numeric(c(
            hw_coil[["Rated Inlet Water Temperature"]],
            hw_coil[["Rated Outlet Water Temperature"]]
        )),
        c(60, 49)
    )
    plant_sz <- ep_hw$to_table(class = "Sizing:Plant", wide = TRUE)
    hw_plant <- plant_sz[plant_sz[["Loop Type"]] == "Heating", ]
    expect_equal(
        as.numeric(c(
            hw_plant[["Design Loop Exit Temperature"]],
            hw_plant[["Loop Design Temperature Difference"]]
        )),
        c(60, 11)
    )
    sz_params <- ep_hw$to_table(class = "Sizing:Parameters", wide = TRUE)
    expect_equal(
        as.numeric(c(
            sz_params[["Heating Sizing Factor"]],
            sz_params[["Cooling Sizing Factor"]]
        )),
        c(1.25, 1)
    )
})
