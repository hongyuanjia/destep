# Helper asserting structural and physical golden equivalence between native
# direct HVAC output (`expander = NULL`) and live ExpandObjects output
# (`expander = hvac__expand_templates`) on EnergyPlus 9.1.0.
hvac_test__expect_golden_parity <- function(native_out, expand_out) {
    native <- native_out$model
    golden <- expand_out$model

    expect_true(native$is_valid("final"))
    expect_true(golden$is_valid("final"))
    expect_false(any(grepl(
        "^(HVACTemplate:|District|Chiller:|Boiler:|CoolingTower:)",
        native$class_name()
    )))

    # Conversion audit metadata must match identically.
    expect_equal(native_out$result, expand_out$result)

    # AirLoopHVAC names and design supply-air flows (order-independent across
    # systems because ExpandObjects expands VAV templates before CAV templates).
    n_loops <- native$to_table(class = "AirLoopHVAC", wide = TRUE)
    g_loops <- golden$to_table(class = "AirLoopHVAC", wide = TRUE)
    expect_setequal(n_loops$Name, g_loops$Name)
    n_loops <- n_loops[match(g_loops$Name, n_loops$Name)]
    expect_equal(
        as.numeric(n_loops[["Design Supply Air Flow Rate"]]),
        as.numeric(g_loops[["Design Supply Air Flow Rate"]])
    )

    # Main Branch component sequences and object types must match per system.
    for (sys_name in g_loops$Name) {
        n_slots <- hvac__branch_slots(native$object(paste(
            sys_name,
            "Main Branch"
        )))
        g_slots <- hvac__branch_slots(golden$object(paste(
            sys_name,
            "Main Branch"
        )))
        expect_identical(n_slots$object_type, g_slots$object_type)
        expect_identical(n_slots$name, g_slots$name)

        # ControllerList order must match coil order on the branch.
        n_ctrl <- native$object(paste(sys_name, "Controllers"))$value()
        g_ctrl <- golden$object(paste(sys_name, "Controllers"))$value()
        expect_identical(unname(unlist(n_ctrl)), unname(unlist(g_ctrl)))
    }

    # Central fans (ConstantVolume and VariableVolume).
    for (fan_cls in c("Fan:ConstantVolume", "Fan:VariableVolume")) {
        expect_identical(
            native$object_num(class = fan_cls),
            golden$object_num(class = fan_cls)
        )
        if (golden$object_num(class = fan_cls) == 0L) {
            next
        }
        nf <- native$to_table(class = fan_cls, wide = TRUE)
        gf <- golden$to_table(class = fan_cls, wide = TRUE)
        ord_n <- match(gf$Name, nf$Name)
        expect_false(anyNA(ord_n))
        nf <- nf[ord_n]
        for (col in c(
            "Availability Schedule Name",
            "Fan Total Efficiency",
            "Pressure Rise",
            "Maximum Flow Rate",
            "Motor Efficiency",
            "Motor In Airstream Fraction"
        )) {
            expect_equal(nf[[col]], gf[[col]], info = paste(fan_cls, col))
        }
        if (fan_cls == "Fan:VariableVolume") {
            for (col in c(
                "Fan Power Minimum Flow Rate Input Method",
                "Fan Power Minimum Flow Fraction",
                "Fan Power Minimum Air Flow Rate",
                paste("Fan Power Coefficient", 1:5)
            )) {
                expect_equal(nf[[col]], gf[[col]], info = paste(fan_cls, col))
            }
        }
    }

    # Water coils and water-coil controllers.
    n_cc <- native$to_table(class = "Coil:Cooling:Water", wide = TRUE)
    g_cc <- golden$to_table(class = "Coil:Cooling:Water", wide = TRUE)
    n_cc <- n_cc[match(g_cc$Name, n_cc$Name)]
    expect_equal(
        as.numeric(n_cc[["Design Air Flow Rate"]]),
        as.numeric(g_cc[["Design Air Flow Rate"]])
    )
    expect_identical(
        n_cc[["Availability Schedule Name"]],
        g_cc[["Availability Schedule Name"]]
    )

    n_hc <- native$to_table(class = "Coil:Heating:Water", wide = TRUE)
    g_hc <- golden$to_table(class = "Coil:Heating:Water", wide = TRUE)
    n_hc <- n_hc[match(g_hc$Name, n_hc$Name)]
    expect_identical(
        n_hc[["Availability Schedule Name"]],
        g_hc[["Availability Schedule Name"]]
    )
    expect_equal(
        as.numeric(n_hc[["Rated Ratio for Air and Water Convection"]]),
        as.numeric(g_hc[["Rated Ratio for Air and Water Convection"]])
    )

    n_wc <- native$to_table(class = "Controller:WaterCoil", wide = TRUE)
    g_wc <- golden$to_table(class = "Controller:WaterCoil", wide = TRUE)
    n_wc <- n_wc[match(g_wc$Name, n_wc$Name)]
    for (col in c(
        "Control Variable",
        "Action",
        "Actuator Variable",
        "Sensor Node Name",
        "Actuator Node Name"
    )) {
        expect_identical(
            n_wc[[col]],
            g_wc[[col]],
            info = paste("WaterCoil", col)
        )
    }

    # Outdoor-air controller parameters.
    n_oa <- native$to_table(class = "Controller:OutdoorAir", wide = TRUE)
    g_oa <- golden$to_table(class = "Controller:OutdoorAir", wide = TRUE)
    n_oa <- n_oa[match(g_oa$Name, n_oa$Name)]
    for (col in c(
        "Minimum Outdoor Air Flow Rate",
        "Maximum Outdoor Air Flow Rate",
        "Economizer Control Type",
        "Economizer Control Action Type",
        "Lockout Type",
        "Minimum Limit Type"
    )) {
        expect_equal(n_oa[[col]], g_oa[[col]], info = paste("OA", col))
    }

    # Air terminals and electric reheat coils.
    for (term_cls in c(
        "AirTerminal:SingleDuct:Uncontrolled",
        "AirTerminal:SingleDuct:ConstantVolume:NoReheat",
        "AirTerminal:SingleDuct:ConstantVolume:Reheat",
        "AirTerminal:SingleDuct:VAV:NoReheat",
        "AirTerminal:SingleDuct:VAV:Reheat"
    )) {
        expect_identical(
            native$object_num(class = term_cls),
            golden$object_num(class = term_cls),
            info = term_cls
        )
        if (golden$object_num(class = term_cls) == 0L) {
            next
        }
        nt <- native$to_table(class = term_cls, wide = TRUE)
        gt <- golden$to_table(class = term_cls, wide = TRUE)
        nt <- nt[match(gt$Name, nt$Name)]
        expect_equal(
            as.numeric(nt[["Maximum Air Flow Rate"]]),
            as.numeric(gt[["Maximum Air Flow Rate"]])
        )
        if ("Fixed Minimum Air Flow Rate" %in% names(gt)) {
            expect_equal(
                as.numeric(nt[["Fixed Minimum Air Flow Rate"]]),
                as.numeric(gt[["Fixed Minimum Air Flow Rate"]])
            )
        }
        if ("Reheat Coil Name" %in% names(gt)) {
            expect_identical(nt[["Reheat Coil Name"]], gt[["Reheat Coil Name"]])
        }
    }

    expect_identical(
        native$object_num(class = "Coil:Heating:Electric"),
        golden$object_num(class = "Coil:Heating:Electric")
    )
    if (golden$object_num(class = "Coil:Heating:Electric") > 0L) {
        ne <- native$to_table(class = "Coil:Heating:Electric", wide = TRUE)
        ge <- golden$to_table(class = "Coil:Heating:Electric", wide = TRUE)
        ne <- ne[match(ge$Name, ne$Name)]
        expect_equal(
            as.numeric(ne[["Nominal Capacity"]]),
            as.numeric(ge[["Nominal Capacity"]])
        )
        expect_equal(
            as.numeric(ne[["Efficiency"]]),
            as.numeric(ge[["Efficiency"]])
        )
    }

    # Balanced zone exhaust fans.
    n_exh <- native$to_table(class = "Fan:ZoneExhaust", wide = TRUE)
    g_exh <- golden$to_table(class = "Fan:ZoneExhaust", wide = TRUE)
    n_exh <- n_exh[match(g_exh$Name, n_exh$Name)]
    expect_equal(
        as.numeric(n_exh[["Maximum Flow Rate"]]),
        as.numeric(g_exh[["Maximum Flow Rate"]])
    )
    expect_equal(
        as.numeric(n_exh[["Pressure Rise"]]),
        as.numeric(g_exh[["Pressure Rise"]])
    )

    # Heat recovery exchanger parity when present.
    expect_identical(
        native$object_num(class = "HeatExchanger:AirToAir:SensibleAndLatent"),
        golden$object_num(class = "HeatExchanger:AirToAir:SensibleAndLatent")
    )
    if (
        golden$object_num(class = "HeatExchanger:AirToAir:SensibleAndLatent") >
            0L
    ) {
        nhx <- native$to_table(
            class = "HeatExchanger:AirToAir:SensibleAndLatent",
            wide = TRUE
        )
        ghx <- golden$to_table(
            class = "HeatExchanger:AirToAir:SensibleAndLatent",
            wide = TRUE
        )
        nhx <- nhx[match(ghx$Name, nhx$Name)]
        for (col in c(
            "Sensible Effectiveness at 100% Heating Air Flow",
            "Sensible Effectiveness at 75% Heating Air Flow",
            "Sensible Effectiveness at 100% Cooling Air Flow",
            "Sensible Effectiveness at 75% Cooling Air Flow",
            "Latent Effectiveness at 100% Heating Air Flow",
            "Nominal Electric Power",
            "Supply Air Outlet Temperature Control",
            "Exhaust Air Inlet Node Name",
            "Heat Exchanger Type",
            "Frost Control Type",
            "Economizer Lockout"
        )) {
            expect_equal(nhx[[col]], ghx[[col]], info = paste("HX", col))
        }
    }

    # Humidifier, humidistat, humidity setpoint managers, and EMS.
    for (cls in c(
        "Humidifier:Steam:Electric",
        "ZoneControl:Humidistat",
        "SetpointManager:SingleZone:Humidity:Minimum",
        "SetpointManager:SingleZone:Humidity:Maximum",
        "SetpointManager:MultiZone:Humidity:Minimum",
        "SetpointManager:MultiZone:Humidity:Maximum",
        "SetpointManager:SingleZone:Cooling",
        "SetpointManager:SingleZone:Heating",
        "EnergyManagementSystem:Program",
        "EnergyManagementSystem:ProgramCallingManager",
        "EnergyManagementSystem:Sensor",
        "EnergyManagementSystem:Actuator"
    )) {
        expect_identical(
            native$object_num(class = cls),
            golden$object_num(class = cls),
            info = cls
        )
    }
    if (golden$object_num(class = "SetpointManager:SingleZone:Cooling") > 0L) {
        for (cls in c(
            "SetpointManager:SingleZone:Cooling",
            "SetpointManager:SingleZone:Heating"
        )) {
            ns <- native$to_table(class = cls, wide = TRUE)
            gs <- golden$to_table(class = cls, wide = TRUE)
            ns <- ns[match(gs$Name, ns$Name)]
            expect_equal(
                as.numeric(ns[["Minimum Supply Air Temperature"]]),
                as.numeric(gs[["Minimum Supply Air Temperature"]])
            )
            expect_equal(
                as.numeric(ns[["Maximum Supply Air Temperature"]]),
                as.numeric(gs[["Maximum Supply Air Temperature"]])
            )
        }
    }

    # Shared plant loops, TemperatureSource boundaries, Sizing:Plant, and zero-head pumps.
    n_pl <- native$to_table(class = "PlantLoop", wide = TRUE)
    g_pl <- golden$to_table(class = "PlantLoop", wide = TRUE)
    n_pl <- n_pl[match(g_pl$Name, n_pl$Name)]
    expect_equal(
        as.numeric(n_pl[["Minimum Loop Temperature"]]),
        as.numeric(g_pl[["Minimum Loop Temperature"]])
    )
    expect_equal(
        as.numeric(n_pl[["Maximum Loop Temperature"]]),
        as.numeric(g_pl[["Maximum Loop Temperature"]])
    )
    expect_identical(
        tolower(n_pl[["Plant Loop Volume"]]),
        tolower(g_pl[["Plant Loop Volume"]])
    )
    expect_identical(
        n_pl[["Availability Manager List Name"]],
        g_pl[["Availability Manager List Name"]]
    )

    n_ts <- native$to_table(
        class = "PlantComponent:TemperatureSource",
        wide = TRUE
    )
    g_ts <- golden$to_table(
        class = "PlantComponent:TemperatureSource",
        wide = TRUE
    )
    n_ts <- n_ts[match(g_ts$Name, n_ts$Name)]
    expect_identical(
        n_ts[["Source Temperature Schedule Name"]],
        g_ts[["Source Temperature Schedule Name"]]
    )

    n_sp <- native$to_table(class = "Sizing:Plant", wide = TRUE)
    g_sp <- golden$to_table(class = "Sizing:Plant", wide = TRUE)
    n_sp <- n_sp[match(
        g_sp[["Plant or Condenser Loop Name"]],
        n_sp[["Plant or Condenser Loop Name"]]
    )]
    expect_equal(
        as.numeric(n_sp[["Design Loop Exit Temperature"]]),
        as.numeric(g_sp[["Design Loop Exit Temperature"]])
    )
    expect_equal(
        as.numeric(n_sp[["Loop Design Temperature Difference"]]),
        as.numeric(g_sp[["Loop Design Temperature Difference"]])
    )

    # Native direct plant loops use zero-head Pump:VariableSpeed (no pump electricity).
    n_pumps <- native$to_table(class = "Pump:VariableSpeed", wide = TRUE)
    expect_equal(nrow(n_pumps), 2L)
    expect_equal(as.numeric(n_pumps[["Design Pump Head"]]), c(0, 0))
    expect_equal(
        as.numeric(n_pumps[[
            "Fraction of Motor Inefficiencies to Fluid Stream"
        ]]),
        c(0, 0)
    )
}

test_that("native direct HVAC builds valid final IDFs across EnergyPlus 9.1.0 to 26.2.0 without ExpandObjects", {
    versions <- c("9.1.0", "9.2.0", "23.1.0", "26.1.0", "26.2.0")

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
        out <- hvac__convert(con_plain, base)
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
        if (ver == "9.1.0") {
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
            out <- hvac__convert(con_full, base),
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
        expect_equal(nrow(out$result$ems_provenance), 2L)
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
        out_cav <- suppressWarnings(hvac__convert(con_mzcav, base_cav))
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
        out_vav <- suppressWarnings(hvac__convert(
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
        out_multi <- suppressWarnings(hvac__convert(con_multi, base_multi))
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

test_that("native direct HVAC normalizes non-ASCII zone and schedule names cleanly on 9.0.1", {
    con <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 2L,
        terminal_max = 1200,
        humidifier = 2L,
        room_rh_min = 0.4,
        room_rh_max = 0.6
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

    base <- hvac_test__base_idf(con, "9.0.1")
    out <- suppressWarnings(hvac__convert(con, base))
    ep <- out$model
    expect_true(ep$is_valid("final"))
    all_names <- unlist(ep$object_name(), use.names = FALSE)
    expect_false(any(grepl("[^\\x01-\\x7f]", all_names, perl = TRUE)))
})

test_that("native direct HVAC matches live ExpandObjects golden output on 9.1.0", {
    skip_on_cran()
    exe <- tryCatch(
        eplusr::path_eplus_processor("9.1.0", "ExpandObjects"),
        error = function(e) ""
    )
    skip_if(
        !nzchar(exe) || !file.exists(exe),
        "EnergyPlus 9.1.0 ExpandObjects is required for golden parity tests"
    )

    # 1. Single-zone CAV with reheat, sensible heat recovery, humidifier,
    #    dehumidification, supply-RH EMS, and 2-pipe water boundary.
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
    native_sz <- suppressWarnings(hvac__convert(
        con_sz,
        hvac_test__base_idf(con_sz, "9.1.0")
    ))
    golden_sz <- suppressWarnings(hvac__convert(
        con_sz,
        hvac_test__base_idf(con_sz, "9.1.0"),
        expander = hvac__expand_templates
    ))
    hvac_test__expect_golden_parity(native_sz, golden_sz)

    # 2. Multizone CAV with mixed reheat/no-reheat, 4-pipe water, humidifier,
    #    and cooling-coil dehumidification.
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
    native_mzcav <- suppressWarnings(hvac__convert(
        con_mzcav,
        hvac_test__base_idf(con_mzcav, "9.1.0")
    ))
    golden_mzcav <- suppressWarnings(hvac__convert(
        con_mzcav,
        hvac_test__base_idf(con_mzcav, "9.1.0"),
        expander = hvac__expand_templates
    ))
    hvac_test__expect_golden_parity(native_mzcav, golden_mzcav)

    # 3. Multizone VAV with return-fan curve override and balanced exhaust.
    con_mzvav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = c(3000, 4000)
    )
    on.exit(DBI::dbDisconnect(con_mzvav), add = TRUE)
    vav_opts <- list(return_fan_power_coefficient_1 = 0.25)
    native_mzvav <- suppressWarnings(hvac__convert(
        con_mzvav,
        hvac_test__base_idf(con_mzvav, "9.1.0"),
        options = vav_opts
    ))
    golden_mzvav <- suppressWarnings(hvac__convert(
        con_mzvav,
        hvac_test__base_idf(con_mzvav, "9.1.0"),
        options = vav_opts,
        expander = hvac__expand_templates
    ))
    hvac_test__expect_golden_parity(native_mzvav, golden_mzvav)

    # 4. Multi-system (single-zone CAV + multizone VAV sharing 4-pipe water loops).
    con_multi <- hvac_test__synthetic_multi_system_dest()
    on.exit(DBI::dbDisconnect(con_multi), add = TRUE)
    native_multi <- suppressWarnings(hvac__convert(
        con_multi,
        hvac_test__base_idf(con_multi, "9.1.0")
    ))
    golden_multi <- suppressWarnings(hvac__convert(
        con_multi,
        hvac_test__base_idf(con_multi, "9.1.0"),
        expander = hvac__expand_templates
    ))
    hvac_test__expect_golden_parity(native_multi, golden_multi)
})
