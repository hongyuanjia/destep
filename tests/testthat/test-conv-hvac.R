test_that("maps verified DeST outdoor-air control types", {
    expect_identical(hvac__economizer_type(1L), "NoEconomizer")
    expect_identical(hvac__economizer_type(5L), "DifferentialDryBulb")
    expect_identical(hvac__economizer_type(6L), "DifferentialEnthalpy")
    expect_error(hvac__economizer_type(2L), "DeST FRESH_AIR_TYPE")
})

test_that("selects fan parameters for each operating mode", {
    coefficients <- c(
        paste0("supply_fan_power_coefficient_", seq_len(5L)),
        paste0("return_fan_power_coefficient_", seq_len(5L))
    )

    expect_false(any(
        coefficients %in% hvac__required_options("single_zone_cav")
    ))
    expect_false(any(coefficients %in% hvac__required_options("multizone_cav")))
    expect_true(all(coefficients %in% hvac__required_options("multizone_vav")))
    expect_true(
        "heating_coil_rated_air_water_convection_ratio" %in%
            hvac__required_options("multizone_cav")
    )
    expect_true(
        "heating_coil_rated_air_water_convection_ratio" %in%
            hvac__required_options("multizone_vav")
    )
})

# Main coil technology comes from the water-source model; no plant selection,
# fuel parameter, or hardcoded template coil label belongs to validated options.
test_that("main water coil does not require user-selected plant technology", {
    required <- hvac__required_options("single_zone_cav")
    expect_true(all(
        c(
            "cooling_coil_design_setpoint_c",
            "heating_coil_design_setpoint_c",
            "heating_coil_rated_air_water_convection_ratio"
        ) %in%
            required
    ))
    expect_false(any(
        c(
            "heating_coil_type",
            "cooling_coil_type",
            "preheat_coil_type",
            "reheat_coil_type",
            "boiler_type",
            "chiller_nominal_cop",
            "tower_type"
        ) %in%
            required
    ))
    expect_false(any(
        c("cooling_coil_type", "preheat_coil_type", "reheat_coil_type") %in%
            hvac__required_options("multizone_vav")
    ))
})

# Regression test: single_zone_cav must pass through the same unified option
# validation contract as multizone_cav and multizone_vav so invalid user
# overrides cannot slip through silently.
test_that("hvac__resolve_system_options validates user overrides uniformly across all 3 HVAC paths", {
    con_single <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    con_cav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    con_vav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    on.exit(DBI::dbDisconnect(con_single), add = TRUE)
    on.exit(DBI::dbDisconnect(con_cav), add = TRUE)
    on.exit(DBI::dbDisconnect(con_vav), add = TRUE)

    cases <- list(
        list(
            path = "single_zone_cav",
            dest = con_single,
            source = hvac__single_zone_cav_source(con_single, 1L)
        ),
        list(
            path = "multizone_cav",
            dest = con_cav,
            source = hvac__multizone_airside_source(con_cav, 1L)
        ),
        list(
            path = "multizone_vav",
            dest = con_vav,
            source = hvac__multizone_airside_source(con_vav, 1L)
        )
    )
    invalid_overrides <- list(
        list(supply_fan_total_efficiency = 2),
        list(supply_fan_total_efficiency = 0),
        list(supply_fan_delta_pressure_pa = -100),
        list(return_fan_motor_efficiency = 1.5),
        list(zone_exhaust_fan_pressure_rise_pa = -10)
    )

    for (entry in cases) {
        resolved <- hvac__resolve_system_options(entry$source, entry$path)
        expect_true(is.list(resolved$options))
        expect_equal(nrow(resolved$source$system), 1L)
        for (bad in invalid_overrides) {
            expect_error(
                hvac__resolve_system_options(entry$source, entry$path, bad),
                info = paste(entry$path, names(bad)[[1L]])
            )
            expect_error(
                hvac__system_sources(entry$dest, bad),
                info = paste("system_sources", entry$path, names(bad)[[1L]])
            )
        }
    }

    # Supply bounds passed on single_zone_cav populate design setpoints and are validated.
    bounded <- hvac__resolve_system_options(
        cases[[1L]]$source,
        "single_zone_cav",
        supply_bounds = c(14, 32)
    )
    expect_equal(bounded$options$cooling_coil_design_setpoint_c, 14)
    expect_equal(bounded$options$heating_coil_design_setpoint_c, 32)
})

test_that("reconciles only small VAV minimum-flow closure gaps", {
    source <- c(0.09438998, 0.14155992)

    expect_warning(
        reconciled <- hvac__reconcile_minimum_supply_flows(source, 0.23597),
        class = "destep_normalized_hvac_minimum_flow"
    )
    expect_equal(sum(reconciled), 0.23597, tolerance = 1e-12)
    expect_equal(
        reconciled[[1L]] / reconciled[[2L]],
        source[[1L]] / source[[2L]]
    )

    expect_error(
        hvac__reconcile_minimum_supply_flows(source, 0.24),
        class = "destep_invalid_hvac_air_balance"
    )
})

# DeST distinguishes an absent heater from a present but unselected one; the
# independent heater presence must not forbid a source main water coil.
test_that("heater presence is checked before adding a physical coil", {
    expect_invisible(hvac__assert_heater_source(-1L, 10L))
    expect_invisible(hvac__assert_heater_source(0L, 10L))
    expect_error(
        hvac__assert_heater_source(12L, 10L),
        class = "destep_unsupported_hvac_heater_state"
    )
    expect_error(
        hvac__assert_heater_source(NA_integer_, 10L),
        class = "destep_unsupported_hvac_heater_state"
    )
})

# An archived single-room DeST air system checks that the guard runs before
# the constant-volume template creates a hot-water heating coil.
test_that("single-room air systems retain source heater and pipe fields", {
    skip_on_cran()
    path <- Sys.getenv("DESTEP_TEST_HVAC_SINGLE_SQLITE", unset = "")
    if (!nzchar(path) || !file.exists(path)) {
        skip("The archived AE101 DeST source database is required.")
    }
    # Use a disposable copy so changing one field cannot affect the archive.
    isolated <- tempfile(fileext = ".sqlite")
    expect_true(file.copy(path, isolated))
    on.exit(unlink(isolated), add = TRUE)
    model <- DBI::dbConnect(RSQLite::SQLite(), isolated)
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    sources <- hvac__system_sources(model, list())
    expect_error(
        hvac__system_sources(
            model,
            list(zone_outdoor_air_flow_m3_s = c("1" = 0.1))
        ),
        class = "destep_unused_hvac_equipment_options"
    )
    expect_length(sources, 1L)
    expect_identical(sources[[1L]]$path, "single_zone_cav")
    expect_identical(sources[[1L]]$system$source_heater_id[[1L]], -1L)
    expect_identical(sources[[1L]]$system$source_water_type[[1L]], 0L)

    DBI::dbExecute(model, "UPDATE ROOM SET SET_TERMINAL_MAX=1000")
    expect_equal(
        hvac__system_sources(model, list())[[1L]]$zones$terminal_capacity_w,
        1000
    )
    DBI::dbExecute(model, "UPDATE ROOM SET SET_TERMINAL_MAX=0")

    # The only changed input is the heater ID in this independent DBI copy.
    DBI::dbExecute(model, "UPDATE AHU SET HEATER=0")
    expect_length(hvac__system_sources(model), 1L)
})

# A real source model verifies that selected water temperature inputs survive
# expansion without a user-selected heater technology or invented plant.
test_that("single-room main water coil uses the source water boundary", {
    skip_on_cran()
    path <- Sys.getenv("DESTEP_TEST_HVAC_SINGLE_ACCDB", unset = "")
    if (!nzchar(path) || !file.exists(path)) {
        skip("The real AE201 model is required.")
    }
    model <- read_dest(path)
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    DBI::dbExecute(
        model,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON=0, E_MAX_HUM=0, E_MIN_HUM=0"
    )
    target <- suppressWarnings(to_idf(model, "9.0.1"))
    expect_true(target$is_valid())
    expect_equal(target$object_num(class = "Coil:Heating:Water"), 1L)
    expect_equal(
        target$object_num(class = "PlantComponent:TemperatureSource"),
        2L
    )
    expect_false(any(grepl(
        "^(Chiller:|Boiler:|CoolingTower:|DistrictHeating$|DistrictCooling$)",
        target$class_name()
    )))
    expect_equal(target$object_num(class = "Coil:Heating:Electric"), 0L)
    water <- destep_audit(target)$hvac$water
    expect_equal(water$schedule_id, c(52L, 52L))
    expect_equal(water$minimum_c, c(60, 60))
    manager <- target$to_table(
        class = "SetpointManager:SingleZone:Heating",
        wide = TRUE
    )
    expect_equal(as.numeric(manager$`Minimum Supply Air Temperature`), 14)
    expect_equal(as.numeric(manager$`Maximum Supply Air Temperature`), 32)
    expect_error(
        suppressWarnings(to_idf(
            model,
            "9.0.1",
            options = destep_opts(
                hvac_options = list(heating_coil_type = "Electric")
            )
        )),
        class = "destep_conflicting_hvac_equipment_option"
    )
})

# Matching expanders must preserve moisture EMS and source airflow, including
# 9.1's direct terminal and the ADU-wrapped terminals in newer releases.
test_that("modern physical targets retain source moisture and terminal references", {
    skip_on_cran()
    path <- Sys.getenv("DESTEP_TEST_HVAC_SINGLE_ACCDB", unset = "")
    if (!nzchar(path) || !file.exists(path)) {
        skip("The real AE201 model is required.")
    }
    versions <- c("9.1.0", "9.6.0", "23.1.0")
    installed <- vapply(
        versions,
        function(version) {
            directory <- tryCatch(
                eplusr::eplus_config(version)$dir,
                error = function(error) ""
            )
            file.exists(file.path(directory, "ExpandObjects"))
        },
        logical(1L)
    )
    if (!all(installed)) {
        skip("EnergyPlus 9.1.0, 9.6.0 and 23.1.0 ExpandObjects are required.")
    }
    model <- read_dest(path)
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    # Retain all source moisture, unlike the independent 9.0.1 graph check.
    source <- hvac__system_sources(model)[[1L]]$system
    moisture <- DBI::dbGetQuery(
        model,
        paste(
            "SELECT R.NAME, T.O_MAXNUMBER, T.O_DAMP_PER_PERSON FROM ROOM R",
            "JOIN ROOM_TYPE_DATA T ON R.TYPE=T.ID"
        )
    )
    expect_true(any(moisture$O_MAXNUMBER * moisture$O_DAMP_PER_PERSON > 0))
    for (version in versions) {
        target <- suppressWarnings(to_idf(model, version))
        expect_true(target$is_valid())
        expect_identical(as.character(target$version()), version)
        if (version == "9.1.0") {
            direct <- target$to_table(
                class = "AirTerminal:SingleDuct:Uncontrolled",
                wide = TRUE
            )
            expect_equal(nrow(direct), 1L)
            terminal <- target$object(direct$id[[1L]])
        } else {
            unit <- target$to_table(
                class = "ZoneHVAC:AirDistributionUnit",
                wide = TRUE
            )
            expect_equal(nrow(unit), 1L)
            terminal <- target$object(unit$`Air Terminal Name`[[1L]])
            expect_identical(
                unit$`Air Terminal Object Type`[[1L]],
                "AirTerminal:SingleDuct:ConstantVolume:NoReheat"
            )
        }
        expect_equal(
            as.numeric(unlist(terminal$value("maximum_air_flow_rate"))),
            source$maximum_supply_flow_m3_s[[1L]]
        )
        gains <- target$to_table(class = "OtherEquipment", wide = TRUE)
        wet <- gains[gains$`End-Use Subcategory` == "DeST People Moisture", ]
        expect_equal(
            nrow(wet),
            sum(moisture$O_MAXNUMBER * moisture$O_DAMP_PER_PERSON > 0)
        )
        expect_true(all(as.numeric(wet$`Fraction Latent`) == 1))
        managers <- target$to_table(
            class = "EnergyManagementSystem:ProgramCallingManager",
            wide = TRUE
        )
        expect_true(all(
            managers$`EnergyPlus Model Calling Point` ==
                "BeginZoneTimestepBeforeInitHeatBalance"
        ))
        expect_false(any(grepl(
            "^(HVACTemplate:|District)",
            target$class_name()
        )))
    }
})

# AE401 defines terminal capacities even though central AHU reheat is absent.
# Actual expanded objects verify source units, room-specific classes and audit.
test_that("room terminal capacity is independent of central AHU reheat", {
    skip_on_cran()
    path <- Sys.getenv("DESTEP_TEST_HVAC_TYPE1_ACCDB", unset = "")
    if (!nzchar(path) || !file.exists(path)) {
        skip("The real AE401 DeST model is required.")
    }
    installation <- tryCatch(
        eplusr::eplus_config("9.0.1")$dir,
        error = function(error) ""
    )
    if (!file.exists(file.path(installation, "ExpandObjects"))) {
        skip("EnergyPlus 9.0.1 ExpandObjects is required.")
    }
    model <- read_dest(path)
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    system_id <- DBI::dbGetQuery(
        model,
        "SELECT AC_SYS_ID FROM AC_SYS"
    )$AC_SYS_ID[[1L]]
    source <- hvac__multizone_airside_source(model, system_id)
    expect_identical(source$system$source_reheat_type[[1L]], 0L)
    expect_true(all(source$zones$terminal_has_reheat))
    expect_equal(source$zones$terminal_capacity_w, c(10000, 10000))
    resolved <- hvac__resolve_system_options(source, "multizone_vav")
    expect_false("zone_outdoor_air_flow_m3_s" %in% names(resolved$options))
    validated <- resolved$source
    expect_equal(
        sum(validated$zones$outdoor_air_flow_m3_s),
        source$system$outdoor_air_flow_m3_s[[1L]]
    )
    expect_false("outdoor_air_flow_m3_s" %in% names(source$zones))
    expect_error(
        hvac__boundary_options(model, list(reheat_coil_type = "Electric")),
        class = "destep_conflicting_hvac_equipment_option"
    )
    unsupported <- list(
        system = data.table::copy(source$system),
        zones = source$zones
    )
    for (type in 1:2) {
        data.table::set(unsupported$system, 1L, "source_reheat_type", type)
        expect_error(
            hvac__resolve_system_options(unsupported, "multizone_vav"),
            class = "destep_unsupported_hvac_reheat_type"
        )
    }
    # Moisture is zeroed only in a DBI copy to isolate the existing 9.0.1 graph.
    DBI::dbExecute(
        model,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON=0, E_MAX_HUM=0, E_MIN_HUM=0"
    )
    idf <- suppressWarnings(to_idf(
        model,
        "9.0.1",
        options = destep_opts(hvac = "physical")
    ))
    expect_true(idf$is_valid())
    expect_equal(
        idf$object_num(class = "AirTerminal:SingleDuct:VAV:Reheat"),
        2L
    )
    terminals <- idf$to_table(
        class = "AirTerminal:SingleDuct:VAV:Reheat",
        wide = TRUE
    )
    coils <- idf$to_table(class = "Coil:Heating:Electric", wide = TRUE)
    expect_equal(
        as.numeric(coils$`Nominal Capacity`[match(
            terminals$`Reheat Coil Name`,
            coils$Name
        )]),
        c(10000, 10000)
    )
    audit <- destep_audit(idf)$hvac$terminals
    expect_equal(audit$terminal_capacity_w, c(10000, 10000))
    expect_identical(
        unique(audit$terminal_type_origin),
        "converter_default_electric"
    )
    expect_true(any(grepl(
        "capacity=10000 W",
        un_list(idf$Version$comment()),
        fixed = TRUE
    )))
    # A single room capacity change must affect only its own terminal.
    DBI::dbExecute(
        model,
        "UPDATE ROOM SET SET_TERMINAL_MAX=0 WHERE ID=?",
        params = list(source$zones$room_id[[1L]])
    )
    mixed <- suppressWarnings(to_idf(
        model,
        "9.0.1",
        options = destep_opts(hvac = "physical")
    ))
    expect_true(mixed$is_valid())
    expect_equal(
        mixed$object_num(class = "AirTerminal:SingleDuct:VAV:Reheat"),
        1L
    )
    expect_equal(
        mixed$object_num(class = "AirTerminal:SingleDuct:VAV:NoReheat"),
        1L
    )
    # Central reheat is never substituted by a different set of room terminals.
    DBI::dbExecute(model, "UPDATE AHU SET REHEAT_TYPE=1")
    expect_error(
        suppressWarnings(to_idf(
            model,
            "9.0.1",
            options = destep_opts(hvac = "physical")
        )),
        class = "destep_unsupported_hvac_reheat_type"
    )
})

# Exercise the production descriptor path with an independent source copy:
# adding an unused network must not change the converted system or defaults.
test_that("unused AHU networks do not change production system descriptors", {
    skip_on_cran()
    path <- Sys.getenv("DESTEP_TEST_HVAC_SINGLE_SQLITE", unset = "")
    if (!nzchar(path) || !file.exists(path)) {
        skip("The archived AE101 DeST source database is required.")
    }
    isolated <- tempfile(fileext = ".sqlite")
    expect_true(file.copy(path, isolated))
    on.exit(unlink(isolated), add = TRUE)
    model <- DBI::dbConnect(RSQLite::SQLite(), isolated)
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    baseline <- hvac__system_sources(model)
    handler <- DBI::dbReadTable(model, "AHU")[1L, , drop = FALSE]
    handler$AHU_ID <- 987654L
    handler$OF_AC_SYS <- 987655L
    handler$AHURES <- 987656L
    DBI::dbAppendTable(model, "AHU", handler)
    expect_equal(hvac__system_sources(model), baseline)
    # Referencing the same unsupported network must still fail before any
    # target template can substitute generic fan values.
    DBI::dbExecute(
        model,
        "UPDATE AHU SET AHURES=987656 WHERE AHU_ID=?",
        params = list(baseline[[1L]]$system$ahu_id[[1L]])
    )
    expect_error(
        hvac__system_sources(model),
        "DUCTNET=987656",
        class = "destep_unsupported_hvac_fan_mapping"
    )
})

# Compare two actual expanded VAV models: changing the return fan's curve must
# leave the supply fan's native curve and source flow bounds unchanged.
test_that("return fan power overrides do not alter the supply fan", {
    skip_on_cran()
    path <- Sys.getenv("DESTEP_TEST_HVAC_VAV_SQLITE", unset = "")
    skip_if(!file.exists(path), "Archived VAV AE source is required")
    original <- DBI::dbConnect(
        RSQLite::SQLite(),
        path,
        flags = RSQLite::SQLITE_RO
    )
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    RSQLite::sqliteCopyDatabase(original, con)
    DBI::dbDisconnect(original)
    DBI::dbExecute(
        con,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON=0, E_MAX_HUM=0, E_MIN_HUM=0"
    )
    baseline <- suppressWarnings(to_idf(con, "9.0.1"))
    override <- suppressWarnings(to_idf(
        con,
        "9.0.1",
        options = destep_opts(
            hvac_options = list(return_fan_power_coefficient_1 = 0.2)
        )
    ))
    expect_true(override$is_valid())
    before <- baseline$to_table(class = "Fan:VariableVolume", wide = TRUE)
    after <- override$to_table(class = "Fan:VariableVolume", wide = TRUE)
    supply <- grepl("Supply Fan$", before$Name)
    returned <- grepl("Return Fan$", before$Name)
    expect_true(any(supply))
    expect_true(any(returned))
    fields <- c(paste("Fan Power Coefficient", 1:5), "Maximum Flow Rate")
    expect_equal(after[supply, ..fields], before[supply, ..fields])
    expect_equal(
        as.numeric(after$`Fan Power Coefficient 1`[returned]),
        rep(0.2, sum(returned))
    )
})

# Unified canonical descriptor accessors handle single-zone CAV and multizone
# CAV/VAV uniformly, and hvac__convert() performs zero in-place mutations on
# `model` across both legacy (9.0.1) and modern (> 9.0.1) targets.
test_that("descriptor accessors and air-treatment guards handle single-zone and multizone plans", {
    single <- list(
        system_id = 1L,
        path = "single_zone_cav",
        system = data.table::data.table(
            ac_system_id = 1L,
            ahu_id = 10L,
            availability_schedule = "\u7a7a\u8c03\u65f6\u95f4\u8868"
        ),
        zones = data.table::data.table(
            room_id = 101L,
            zone_name = "\u529e\u516c\u5ba41",
            availability_schedule = "\u7a7a\u8c03\u65f6\u95f4\u8868",
            heating_schedule = "Heat SP",
            cooling_schedule = "Cool SP"
        ),
        humidity_schedule_names = c("\u6e7f\u5ea6\u4e0b\u9650", "Cool SP"),
        supply_rh_schedule_name = "\u6e7f\u5ea6\u4e0b\u9650"
    )
    multi <- list(
        system_id = 2L,
        path = "multizone_vav",
        system = data.table::data.table(
            ac_system_id = 2L,
            ahu_id = 20L,
            availability_schedule = "AC Avail",
            supply_temperature_schedule = "\u9001\u98ce\u6e29\u5ea6"
        ),
        zones = data.table::data.table(
            room_id = c(201L, 202L),
            zone_name = c("Room_A", "\u4f1a\u8bae\u5ba4B"),
            availability_schedule = c("AC Avail", "AC Avail"),
            heating_schedule = c("Heat SP", "Heat SP"),
            cooling_schedule = c("Cool SP", "Cool SP")
        ),
        humidity_schedule_names = character(),
        supply_rh_schedule_name = NULL
    )

    expect_identical(hvac__descriptor_system(single), single$system)
    expect_identical(hvac__descriptor_zones(single), single$zones)
    expect_identical(
        hvac__descriptor_zones(single)$zone_name,
        "\u529e\u516c\u5ba41"
    )

    expect_identical(hvac__descriptor_system(multi), multi$system)
    expect_identical(hvac__descriptor_zones(multi), multi$zones)
    expect_identical(
        hvac__descriptor_zones(multi)$zone_name,
        c("Room_A", "\u4f1a\u8bae\u5ba4B")
    )

    expect_error(
        hvac__validate_air_treatment_path(
            list(
                target_type = "None",
                controls = data.table::data.table(ROOM_ID = 1:2),
                supply_humidity_control = "none",
                dehumidification = "none",
                heat_recovery = list(
                    type = "Sensible",
                    sensible_effectiveness = 0.7
                )
            ),
            "multizone_cav"
        ),
        class = "destep_unsupported_hvac_heat_recovery"
    )

    # hvac__convert() never mutates `model` in place on either 9.0.1 or 23.1.0.
    con <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 2L,
        humidifier = 2L,
        room_rh_min = 0.4,
        room_rh_max = 0.6,
        supply_rh_min = 0.25,
        supply_rh_max = 1
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    for (ver in c("9.0.1", "23.1.0")) {
        base <- hvac_test__base_idf(con, ver)
        before <- base$to_table()
        res <- hvac__convert(con, base, compile = FALSE)
        expect_identical(base$to_table(), before, info = ver)
        expect_null(res$objects)
        expect_false(is.null(res$records))
    }
})

# Exercise hvac__convert() end-to-end via the pure-R native direct HVAC builder
# across single-zone CAV (with two-pipe phase, terminal reheat, heat recovery,
# humidification, dehumidification, and supply-RH EMS), multizone CAV, and
# multizone VAV.
test_that("hvac__convert assembles single-zone CAV with reheat, recovery, and humidity directly", {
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
    conv__cache_init(con)
    on.exit(conv__cache_clear(con), add = TRUE)

    # Prepared schedule IDs collect active two-pipe water (8), active EMS supply
    # minimum RH (11), and active room control IDs without over-reporting unused
    # four-pipe water (9, 10) or unmapped supply maximum RH (12).
    prep <- hvac__prepare_sources(con)
    expect_setequal(prep$schedule_ids, c(1L, 2L, 3L, 4L, 5L, 8L, 11L))
    expect_setequal(prep$rh_schedule_ids, c(4L, 5L))

    base <- hvac_test__base_idf(con, "9.1.0")
    expect_warning(
        hvac_out <- hvac_test__commit(con, base, options = NULL),
        class = "destep_assumed_hvac_terminal_type"
    )
    direct <- hvac_out$model
    result <- hvac_out$result$audit
    expect_true(direct$is_valid())
    expect_null(attr(direct, "hvac_result"))

    # Structured result replaces all legacy ad-hoc attributes without leaking
    # onto the returned Idf object.
    expect_true(is.list(result))
    expect_setequal(
        names(result),
        c(
            "systems",
            "terminals",
            "water",
            "air_treatment",
            "effective_options",
            "ems_provenance"
        )
    )
    expect_null(attr(direct, "hvac_terminals"))
    expect_null(attr(direct, "hvac_water"))
    expect_null(attr(direct, "hvac_air_treatment"))
    expect_null(attr(direct, "hvac_effective_options"))

    # Canonical 1-system / 1-zone descriptor shape.
    expect_length(result$systems, 1L)
    desc <- result$systems[[1L]]
    expect_identical(desc$path, "single_zone_cav")
    expect_equal(nrow(desc$system), 1L)
    expect_equal(nrow(desc$zones), 1L)
    expect_equal(desc$zones$terminal_capacity_w, 1500)
    expect_identical(desc$recovery$status, "constant_sensible")
    expect_identical(desc$air_treatment$status, "native_electric_steam")
    expect_identical(
        desc$humidity_schedule_names,
        c("Room RH Min", "Room RH Max")
    )
    expect_identical(desc$supply_rh_schedule_name, "Supply RH Min")

    # Boundary plants replaced with PlantComponent:TemperatureSource and
    # two-pipe availability schedules wired to loops and coils.
    expect_equal(
        direct$object_num(class = "PlantComponent:TemperatureSource"),
        2L
    )
    expect_false(any(
        c("DistrictCooling", "DistrictHeating") %in% direct$class_name()
    ))
    expect_true("Schedule:Compact" %in% direct$class_name())

    # Single-zone electric terminal reheat, sensible heat recovery,
    # humidifier, dehumidification, and balanced exhaust fan are all wired.
    expect_equal(
        direct$object_num(
            class = "AirTerminal:SingleDuct:ConstantVolume:Reheat"
        ),
        1L
    )
    expect_equal(
        as.numeric(unlist(
            direct$objects_in_class("Coil:Heating:Electric")[[1L]]$value(
                "nominal_capacity"
            )
        )),
        1500
    )
    hx <- direct$objects_in_class("HeatExchanger:AirToAir:SensibleAndLatent")[[
        1L
    ]]
    expect_equal(
        as.numeric(unlist(hx$value(
            "sensible_effectiveness_at_75_heating_air_flow"
        ))),
        0.55
    )
    expect_equal(as.numeric(unlist(hx$value("nominal_electric_power"))), 0)
    expect_identical(
        unname(unlist(hx$value("supply_air_outlet_temperature_control"))),
        "No"
    )
    expect_equal(direct$object_num(class = "Humidifier:Steam:Electric"), 1L)
    expect_equal(direct$object_num(class = "ZoneControl:Humidistat"), 1L)
    expect_equal(
        direct$object_num(
            class = "SetpointManager:SingleZone:Humidity:Minimum"
        ),
        1L
    )
    expect_equal(
        direct$object_num(
            class = "SetpointManager:SingleZone:Humidity:Maximum"
        ),
        1L
    )
    expect_equal(direct$object_num(class = "Fan:ZoneExhaust"), 1L)

    # Supply-RH EMS provenance is recorded structurally without IDF scraping.
    prov <- result$ems_provenance
    expect_true(data.table::is.data.table(prov))
    expect_equal(nrow(prov), 2L)
    expect_identical(
        prov$program,
        c("DeST_Supply_RH_1_Cache", "DeST_Supply_RH_1_Convert")
    )
    expect_identical(prov$purpose, c("supply_humidity", "supply_humidity"))
    expect_identical(prov$requirement, c("source_input", "source_input"))
    expect_true(all(is.na(prov$zone_name)))
    expect_identical(prov$object_name, c("DeST AC_SYS 1", "DeST AC_SYS 1"))
})

test_that("hvac__convert assembles multizone CAV and VAV directly", {
    # Multizone CAV with mixed reheat/no-reheat terminals and room humidification + dehumidification.
    con_cav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        fresh_air_type = 6L,
        water_type = 2L,
        terminal_max = c(2000, 0),
        humidifier = 2L,
        room_rh_min = 0.35,
        room_rh_max = 0.65
    )
    on.exit(DBI::dbDisconnect(con_cav), add = TRUE)
    base_cav <- hvac_test__base_idf(con_cav, "9.1.0")
    expect_warning(
        cav_out <- hvac_test__commit(con_cav, base_cav, options = NULL),
        class = "destep_assumed_hvac_terminal_type"
    )
    direct_cav <- cav_out$model
    res_cav <- cav_out$result$audit
    expect_true(direct_cav$is_valid())
    expect_null(attr(direct_cav, "hvac_result"))
    expect_identical(res_cav$systems[[1L]]$path, "multizone_cav")
    expect_equal(nrow(res_cav$terminals), 2L)
    expect_equal(direct_cav$object_num(class = "Fan:ConstantVolume"), 2L)
    expect_equal(direct_cav$object_num(class = "Fan:VariableVolume"), 0L)
    expect_equal(
        direct_cav$object_num(class = "AirTerminal:SingleDuct:VAV:Reheat"),
        1L
    )
    expect_equal(
        direct_cav$object_num(class = "AirTerminal:SingleDuct:VAV:NoReheat"),
        1L
    )
    expect_equal(direct_cav$object_num(class = "Humidifier:Steam:Electric"), 1L)
    expect_equal(direct_cav$object_num(class = "ZoneControl:Humidistat"), 2L)
    expect_equal(
        direct_cav$object_num(
            class = "SetpointManager:MultiZone:Humidity:Minimum"
        ),
        1L
    )
    expect_equal(
        direct_cav$object_num(
            class = "SetpointManager:MultiZone:Humidity:Maximum"
        ),
        1L
    )
    expect_equal(nrow(res_cav$ems_provenance), 0L)

    # Multizone VAV with return-fan curve override and zero-row EMS provenance.
    con_vav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = c(3000, 4000)
    )
    on.exit(DBI::dbDisconnect(con_vav), add = TRUE)
    base_vav <- hvac_test__base_idf(con_vav, "9.1.0")
    expect_warning(
        vav_out <- hvac_test__commit(
            con_vav,
            base_vav,
            options = list(return_fan_power_coefficient_1 = 0.25)
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    direct_vav <- vav_out$model
    res_vav <- vav_out$result$audit
    expect_true(direct_vav$is_valid())
    expect_null(attr(direct_vav, "hvac_result"))
    expect_identical(res_vav$systems[[1L]]$path, "multizone_vav")
    expect_equal(nrow(res_vav$ems_provenance), 0L)
    expect_identical(
        names(res_vav$ems_provenance),
        c("program", "purpose", "requirement", "zone_name", "object_name")
    )
    fans <- direct_vav$to_table(class = "Fan:VariableVolume", wide = TRUE)
    expect_equal(nrow(fans), 2L)
    ret_row <- which(grepl("Return Fan$", fans$Name))
    sup_row <- which(grepl("Supply Fan$", fans$Name))
    expect_equal(as.numeric(fans[["Fan Power Coefficient 1"]][[ret_row]]), 0.25)
    expect_equal(
        as.numeric(fans[["Fan Power Coefficient 1"]][[sup_row]]),
        0
    )
    expect_equal(
        as.numeric(fans[["Fan Power Coefficient 4"]][[sup_row]]),
        1
    )
    expect_equal(
        direct_vav$object_num(class = "AirTerminal:SingleDuct:VAV:Reheat"),
        2L
    )
    expect_equal(direct_vav$object_num(class = "Fan:ZoneExhaust"), 2L)
})

test_that("hvac__convert returns a pure conv__result bundle with schedule_ids and deferred commit", {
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
    base <- hvac_test__base_idf(con, "23.1.0")
    before_classes <- base$class_name()

    conv_res <- suppressWarnings(hvac__convert(con, base))
    expect_true(conv__is_result(conv_res))
    expect_true(is.list(conv_res$objects))
    expect_true(nrow(conv_res$objects$object) > 0L)
    expect_null(conv_res$records)

    # Pure builder does not commit HVAC loops onto `base` before explicit commit.
    expect_identical(base$class_name(), before_classes)
    expect_false("AirLoopHVAC" %in% base$class_name())

    # Deferred mode (compile = FALSE) emits unified unexpanded $records (all
    # HVAC objects + supply-RH EMS) with $objects = NULL and zero model edits.
    base_def <- hvac_test__base_idf(con, "23.1.0")
    conv_res_def <- suppressWarnings(hvac__convert(
        con,
        base_def,
        compile = FALSE
    ))
    expect_true(conv__is_result(conv_res_def))
    expect_null(conv_res_def$objects)
    expect_true(
        is.list(conv_res_def$records) && length(conv_res_def$records) > 0L
    )
    expect_identical(base_def$class_name(), before_classes)

    # facts$schedule_ids includes exact active two-pipe water (8) + EMS supply
    # RH (11) + room control IDs without unused four-pipe water (9, 10) or
    # unmapped max RH (12).
    expect_setequal(
        conv_res$facts$schedule_ids,
        c(1L, 2L, 3L, 4L, 5L, 8L, 11L)
    )
    expect_setequal(conv_res$facts$rh_schedule_ids, c(4L, 5L))
    expect_false(anyNA(conv_res$facts$schedule_ids))
    expect_false(anyDuplicated(conv_res$facts$schedule_ids) > 0L)

    # EMS provenance is carried symmetrically in both facts and audit.
    expect_identical(
        conv_res$facts$ems_provenance,
        conv_res$audit$ems_provenance
    )
    expect_equal(nrow(conv_res$facts$ems_provenance), 2L)

    # Committing either the eager or deferred conv__result() bundle yields the
    # same valid final EnergyPlus IDF including EMS programs.
    conv__commit_outputs(base, conv_res)
    conv__commit_outputs(base_def, conv_res_def)
    expect_true(base$is_valid("final"))
    expect_true(base_def$is_valid("final"))
    expect_equal(base$object_num(class = "AirLoopHVAC"), 1L)
    expect_equal(base$object_num(class = "EnergyManagementSystem:Program"), 2L)
    expect_identical(base_def$to_table(), base$to_table())

    # Without supply-RH EMS, eager compile = TRUE still returns compiled
    # $objects with $records = NULL while schedule_ids covers multizone
    # supply-temperature and room control schedules.
    con_mz <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = c(3000, 4000)
    )
    on.exit(DBI::dbDisconnect(con_mz), add = TRUE)
    base_mz <- hvac_test__base_idf(con_mz, "23.1.0")
    res_mz <- suppressWarnings(hvac__convert(con_mz, base_mz))
    expect_true(conv__is_result(res_mz))
    expect_true(nrow(res_mz$objects$object) > 0L)
    expect_null(res_mz$records)
    expect_equal(nrow(res_mz$facts$ems_provenance), 0L)
    expect_setequal(res_mz$facts$schedule_ids, c(1L, 2L, 3L, 6L, 9L, 10L))
    expect_identical(res_mz$facts$rh_schedule_ids, integer())
    expect_true(
        res_mz$facts$systems[[1L]]$system$supply_temperature_schedule_id[[
            1L
        ]] %in%
            res_mz$facts$schedule_ids
    )
})

test_that("hvac__read_airside_base() and hvac__system_sources() emit structured destep_error classes", {
    empty_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(empty_db), add = TRUE)

    err_schema <- tryCatch(
        hvac__read_airside_base(empty_db, 1L),
        destep_error = identity
    )
    expect_s3_class(err_schema, "destep_invalid_hvac_source_schema")
    expect_s3_class(err_schema, "destep_error")

    con_mz <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    on.exit(DBI::dbDisconnect(con_mz), add = TRUE)
    err_alloc <- tryCatch(
        hvac__system_sources(
            con_mz,
            options = list(zone_outdoor_air_flow_m3_s = c("999" = 0.1))
        ),
        destep_error = identity
    )
    expect_s3_class(err_alloc, "destep_invalid_options")
    expect_s3_class(err_alloc, "destep_error")
})

test_that("CAV-only models reject VAV fan coefficients while mixed CAV+VAV and convection overrides align", {
    vav_overrides <- list(
        destep_hvac_opts(return_fan_power_coefficient_1 = 0.25),
        destep_hvac_opts(supply_fan_power_coefficient_1 = 0.2)
    )

    # Single-zone CAV and multizone CAV reject VAV-only supply/return fan overrides.
    con_sz <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    on.exit(DBI::dbDisconnect(con_sz), add = TRUE)
    for (vav_override in vav_overrides) {
        err_sz <- tryCatch(
            hvac__system_sources(con_sz, options = vav_override),
            destep_error = identity
        )
        expect_s3_class(err_sz, "destep_unused_hvac_equipment_options")
        expect_s3_class(err_sz, "destep_error")
    }

    con_mzcav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    on.exit(DBI::dbDisconnect(con_mzcav), add = TRUE)
    for (vav_override in vav_overrides) {
        err_mzcav <- tryCatch(
            hvac__system_sources(con_mzcav, options = vav_override),
            destep_error = identity
        )
        expect_s3_class(err_mzcav, "destep_unused_hvac_equipment_options")
        expect_s3_class(err_mzcav, "destep_error")
    }

    # Multizone CAV emits and audits heating_coil_rated_air_water_convection_ratio
    # and never carries return_fan_power_coefficient_* in effective options.
    base_cav <- hvac_test__base_idf(con_mzcav, "23.1.0")
    out_cav <- suppressWarnings(hvac_test__commit(
        con_mzcav,
        base_cav,
        options = destep_hvac_opts(
            heating_coil_rated_air_water_convection_ratio = 0.75
        )
    ))
    eff_cav <- out_cav$result$audit$effective_options[[1L]]
    expect_equal(
        eff_cav$options$heating_coil_rated_air_water_convection_ratio,
        0.75
    )
    expect_identical(
        unname(eff_cav$origins[
            "heating_coil_rated_air_water_convection_ratio"
        ]),
        "user_override"
    )
    expect_false(any(
        hvac__option_spec()$vav_only_fields %in% names(eff_cav$options)
    ))
    expect_false(any(
        hvac__option_spec()$vav_only_fields %in% names(eff_cav$origins)
    ))
    coils <- out_cav$model$to_table(class = "Coil:Heating:Water", wide = TRUE)
    expect_equal(
        as.numeric(coils[["Rated Ratio for Air and Water Convection"]]),
        0.75
    )

    # Mixed single-zone CAV + multizone VAV accepts VAV return-fan overrides,
    # stamping "user_override" ONLY on the VAV system and omitting them on CAV.
    con_multi <- hvac_test__synthetic_multi_system_dest()
    on.exit(DBI::dbDisconnect(con_multi), add = TRUE)
    base_multi <- hvac_test__base_idf(con_multi, "23.1.0")
    out_multi <- suppressWarnings(hvac_test__commit(
        con_multi,
        base_multi,
        options = destep_hvac_opts(
            supply_fan_power_coefficient_1 = 0.15,
            return_fan_power_coefficient_1 = 0.25,
            heating_coil_rated_air_water_convection_ratio = 0.8
        )
    ))
    eff_list <- out_multi$result$audit$effective_options
    eff_sys1 <- eff_list[[which(
        vapply(eff_list, `[[`, numeric(1L), "system_id") == 1L
    )]]
    eff_sys2 <- eff_list[[which(
        vapply(eff_list, `[[`, numeric(1L), "system_id") == 2L
    )]]
    expect_false(any(
        hvac__option_spec()$vav_only_fields %in% names(eff_sys1$options)
    ))
    expect_false(any(
        hvac__option_spec()$vav_only_fields %in% names(eff_sys1$origins)
    ))
    expect_equal(eff_sys2$options$supply_fan_power_coefficient_1, 0.15)
    expect_identical(
        unname(eff_sys2$origins["supply_fan_power_coefficient_1"]),
        "user_override"
    )
    expect_equal(eff_sys2$options$return_fan_power_coefficient_1, 0.25)
    expect_identical(
        unname(eff_sys2$origins["return_fan_power_coefficient_1"]),
        "user_override"
    )
    expect_equal(
        eff_sys2$options$heating_coil_rated_air_water_convection_ratio,
        0.8
    )
    expect_identical(
        unname(eff_sys2$origins[
            "heating_coil_rated_air_water_convection_ratio"
        ]),
        "user_override"
    )
})

test_that("airside descriptors share strictly symmetric system and zone schemas across all 3 paths", {
    con_sz <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 5L,
        water_type = 2L
    )
    con_mzcav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        fresh_air_type = 6L,
        water_type = 2L
    )
    con_mzvav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        fresh_air_type = 1L,
        water_type = 2L
    )
    on.exit(DBI::dbDisconnect(con_sz), add = TRUE)
    on.exit(DBI::dbDisconnect(con_mzcav), add = TRUE)
    on.exit(DBI::dbDisconnect(con_mzvav), add = TRUE)

    # Raw airside plans from hvac__plan_airside_systems() match column names and
    # storage types identically across single_zone_cav, multizone_cav, and multizone_vav.
    raw_sz <- hvac__plan_airside_systems(con_sz)[[1L]]
    raw_cav <- hvac__plan_airside_systems(con_mzcav)[[1L]]
    raw_vav <- hvac__plan_airside_systems(con_mzvav)[[1L]]

    expect_identical(names(raw_sz$system), names(raw_cav$system))
    expect_identical(names(raw_sz$system), names(raw_vav$system))
    expect_identical(
        vapply(raw_sz$system, typeof, character(1L)),
        vapply(raw_cav$system, typeof, character(1L))
    )
    expect_identical(
        vapply(raw_sz$system, typeof, character(1L)),
        vapply(raw_vav$system, typeof, character(1L))
    )
    expect_identical(names(raw_sz$zones), names(raw_cav$zones))
    expect_identical(names(raw_sz$zones), names(raw_vav$zones))
    expect_identical(
        vapply(raw_sz$zones, typeof, character(1L)),
        vapply(raw_cav$zones, typeof, character(1L))
    )
    expect_identical(
        vapply(raw_sz$zones, typeof, character(1L)),
        vapply(raw_vav$zones, typeof, character(1L))
    )

    # Legacy asymmetric columns are removed; unified columns carry exact semantics.
    expect_false("return_air_flow_m3_s" %in% names(raw_sz$system))
    expect_false("supply_flow_m3_s" %in% names(raw_sz$system))
    expect_false("supply_flow_m3_s" %in% names(raw_sz$zones))
    expect_true(all(
        c(
            "return_air_capacity_m3_s",
            "maximum_outdoor_air_flow_m3_s",
            "cooling_design_supply_temperature_c",
            "heating_design_supply_temperature_c",
            "source_reheat_type"
        ) %in%
            names(raw_sz$system)
    ))
    expect_equal(
        raw_sz$system$return_air_capacity_m3_s,
        raw_sz$system$maximum_supply_flow_m3_s -
            raw_sz$system$outdoor_air_flow_m3_s
    )
    # Economizer paths use outdoor_air_capacity_m3_s; NoEconomizer uses outdoor_air_flow_m3_s.
    expect_equal(
        raw_sz$system$maximum_outdoor_air_flow_m3_s,
        raw_sz$system$outdoor_air_capacity_m3_s
    )
    expect_equal(
        raw_vav$system$maximum_outdoor_air_flow_m3_s,
        raw_vav$system$outdoor_air_flow_m3_s
    )
    expect_equal(raw_sz$system$cooling_design_supply_temperature_c, 14)
    expect_equal(raw_sz$system$heating_design_supply_temperature_c, 32)
    expect_true(is.na(raw_vav$system$heating_design_supply_temperature_c))

    # Fully prepared descriptors from hvac__prepare_sources() preserve strict
    # symmetry across mixed single-zone and multizone systems.
    con_multi <- hvac_test__synthetic_multi_system_dest()
    on.exit(DBI::dbDisconnect(con_multi), add = TRUE)
    prep <- hvac__prepare_sources(con_multi)
    expect_length(prep$sources, 2L)
    d1 <- prep$sources[[1L]]
    d2 <- prep$sources[[2L]]
    expect_identical(d1$path, "single_zone_cav")
    expect_identical(d2$path, "multizone_vav")
    expect_identical(names(d1$system), names(d2$system))
    expect_identical(names(d1$zones), names(d2$zones))
    expect_identical(
        vapply(d1$system, typeof, character(1L)),
        vapply(d2$system, typeof, character(1L))
    )
    expect_identical(
        vapply(d1$zones, typeof, character(1L)),
        vapply(d2$zones, typeof, character(1L))
    )
    expect_equal(
        d1$zones$outdoor_air_flow_m3_s,
        d1$system$outdoor_air_flow_m3_s
    )
    expect_identical(
        d1$zones$outdoor_air_allocation_origin,
        "source_single_zone_system_total"
    )
})

test_that("cached hvac__prepare_sources executes zero bypassed SQL on AHU, AC_SYS, and SCHEDULE_YEAR", {
    # Exercise single-zone CAV with two-pipe water, heat recovery, humidifier,
    # dehumidification, and supply-RH EMS (hits water, treatment, and supply_rh paths).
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
    conv__cache_init(con)
    on.exit(conv__cache_clear(con), add = TRUE)

    # Pre-warm table and schedule-index caches, then verify hvac__prepare_sources()
    # never bypasses them with direct SQL queries against AHU, AC_SYS, or
    # SCHEDULE_YEAR metadata.
    sql_log <- character()
    read_log <- character()
    capture_sql <- function(sql) {
        sql_log <<- c(sql_log, as.character(sql))
    }
    capture_read <- function(tbl) {
        read_log <<- c(read_log, as.character(tbl))
    }
    suppressMessages(trace(
        DBI::dbGetQuery,
        tracer = bquote(.(capture_sql)(statement)),
        print = FALSE
    ))
    suppressMessages(trace(
        DBI::dbReadTable,
        tracer = bquote(.(capture_read)(name)),
        print = FALSE
    ))
    on.exit(suppressMessages(untrace(DBI::dbGetQuery)), add = TRUE)
    on.exit(suppressMessages(untrace(DBI::dbReadTable)), add = TRUE)

    prep_first <- hvac__prepare_sources(con)
    expect_length(prep_first$sources, 1L)

    # Zero bypassed peer SQL against AHU or AC_SYS (tables are read once via
    # hvac__read_table -> DBI::dbReadTable, never via ad-hoc WHERE queries).
    expect_false(any(grepl(
        "SELECT\\s+COOLING_COIL|SELECT\\s+AHU_ID.*FROM\\s+AHU\\s+WHERE",
        sql_log,
        ignore.case = TRUE
    )))
    expect_false(any(grepl(
        "SELECT\\s+SUPPLY_STATE_FLAG\\s+FROM\\s+AC_SYS",
        sql_log,
        ignore.case = TRUE
    )))
    # Zero bypassed SCHEDULE_YEAR metadata lookups (only schedule_store__index
    # and schedule_store__read_values BLOB reads may touch SCHEDULE_YEAR).
    expect_false(any(grepl(
        "SELECT\\s+(SCHEDULE_ID,\\s*)?NAME\\s+FROM\\s+SCHEDULE_YEAR\\s+WHERE",
        sql_log,
        ignore.case = TRUE
    )))
    # Each cached source table is read at most once via dbReadTable.
    expect_lte(sum(read_log == "AHU"), 1L)
    expect_lte(sum(read_log == "AC_SYS"), 1L)
    expect_lte(sum(read_log == "ROOM"), 1L)

    # A second cached hvac__prepare_sources() pass hits every cache with zero SQL.
    sql_log <- character()
    read_log <- character()
    prep_second <- hvac__prepare_sources(con)
    expect_identical(prep_second, prep_first)
    expect_length(sql_log, 0L)
    expect_length(read_log, 0L)
})

test_that("physical HVAC rewires inverted heating setpoints to clamped derived schedules", {
    con <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 1L,
        water_type = 1L,
        terminal_max = 1500
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    # Inject a 1-hour setpoint inversion (21 C heating > 18 C cooling) on the
    # room's SET_T_MIN_SCHEDULE / SET_T_MAX_SCHEDULE pair.
    rtd <- DBI::dbGetQuery(
        con,
        "SELECT SET_T_MIN_SCHEDULE, SET_T_MAX_SCHEDULE FROM ROOM_TYPE_DATA LIMIT 1"
    )
    heat_id <- as.integer(rtd$SET_T_MIN_SCHEDULE[[1L]])
    cool_id <- as.integer(rtd$SET_T_MAX_SCHEDULE[[1L]])
    vals <- schedule_store__read_values(con, c(heat_id, cool_id))
    heat <- vals[[as.character(heat_id)]]
    cool <- vals[[as.character(cool_id)]]
    heat[[7667L]] <- 21
    cool[[7667L]] <- 18
    DBI::dbExecute(
        con,
        "ALTER TABLE SCHEDULE_YEAR ADD COLUMN TYPE INTEGER DEFAULT 5"
    )
    DBI::dbExecute(
        con,
        "UPDATE SCHEDULE_YEAR SET DATA = ? WHERE SCHEDULE_ID = ?",
        params = list(list(destep_test_schedule_blob(heat)), heat_id)
    )
    DBI::dbExecute(
        con,
        "UPDATE SCHEDULE_YEAR SET DATA = ? WHERE SCHEDULE_ID = ?",
        params = list(list(destep_test_schedule_blob(cool)), cool_id)
    )

    plan <- control__thermostat_repair_plan(con)
    expect_equal(nrow(plan$pairs), 1L)
    repaired_name <- plan$pairs$REPAIRED_SCHEDULE_NAME[[1L]]

    ep <- eplusr::empty_idf("23.1.0")
    ep$add(
        Building = list(name = "Synthetic Test Building"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        ),
        Zone = list(name = "Zone_1")
    )
    hvac_res <- suppressWarnings(hvac__convert(con, ep, compile = FALSE))
    expect_false(heat_id %in% hvac_res$facts$schedule_ids)
    expect_true(cool_id %in% hvac_res$facts$schedule_ids)

    sched_res <- suppressWarnings(schedule__convert(
        con,
        ep,
        derived = plan$derived,
        required_ids = hvac_res$facts$schedule_ids,
        rh_ids = hvac_res$facts$rh_schedule_ids,
        include_rh = FALSE,
        compile = FALSE
    ))
    conv__commit_outputs(
        ep,
        conv__combine_outputs(
            list(schedule = sched_res, hvac = hvac_res),
            ep = ep
        )
    )
    expect_true(ep$is_valid(level = "final"))
    ds <- ep$to_table(class = "ThermostatSetpoint:DualSetpoint", wide = TRUE)
    expect_identical(
        ds[["Heating Setpoint Temperature Schedule Name"]],
        repaired_name
    )
})

test_that("source AHU fan-power mapping propagates to fans, audit origins, and Version comments", {
    # 1. Single-zone CAV with positive supply power (0.3 kW = 300 W) and 0 W return fan.
    #    Room volume 100 m3 * 6 ACH = 600 m3/h = 1/6 m3/s supply; 120 m3/h OA -> 480/3600 return.
    con_sz <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        supply_fan_power_kw = 0.3,
        return_fan_power_kw = 0
    )
    on.exit(DBI::dbDisconnect(con_sz), add = TRUE)
    out_sz <- hvac_test__commit(con_sz, hvac_test__base_idf(con_sz, "23.1.0"))
    expect_true(out_sz$model$is_valid("final"))
    expect_equal(out_sz$model$object_num(class = "Fan:ConstantVolume"), 2L)
    expect_equal(out_sz$model$object_num(class = "Fan:VariableVolume"), 0L)

    sz_fans <- out_sz$model$to_table(class = "Fan:ConstantVolume", wide = TRUE)
    sz_sup <- which(grepl("Supply Fan$", sz_fans$Name))
    sz_ret <- which(grepl("Return Fan$", sz_fans$Name))
    expect_equal(
        as.numeric(sz_fans[["Pressure Rise"]][[sz_sup]]),
        300 * 0.7 / (600 / 3600)
    )
    expect_equal(as.numeric(sz_fans[["Motor Efficiency"]][[sz_sup]]), 1)
    expect_equal(
        as.numeric(sz_fans[["Motor In Airstream Fraction"]][[sz_sup]]),
        0
    )
    expect_equal(as.numeric(sz_fans[["Pressure Rise"]][[sz_ret]]), 0)
    expect_equal(as.numeric(sz_fans[["Motor Efficiency"]][[sz_ret]]), 1)
    expect_equal(
        as.numeric(sz_fans[["Motor In Airstream Fraction"]][[sz_ret]]),
        0
    )

    eff_sz <- out_sz$result$audit$effective_options[[1L]]
    expect_identical(
        unname(eff_sz$origins[c(
            "supply_fan_delta_pressure_pa",
            "supply_fan_motor_efficiency",
            "supply_fan_motor_in_air_fraction",
            "return_fan_delta_pressure_pa",
            "return_fan_motor_efficiency",
            "return_fan_motor_in_air_fraction"
        )]),
        rep("source_ahu_fan_power", 6L)
    )
    expect_identical(
        unname(eff_sz$origins[c(
            "supply_fan_total_efficiency",
            "return_fan_total_efficiency"
        )]),
        rep("target_representation_default", 2L)
    )
    water_comments <- hvac__water_comments(
        out_sz$result$audit$water,
        out_sz$result$audit$effective_options
    )
    expect_true(any(grepl(
        "supply_fan_delta_pressure_pa=1260; origin=source_ahu_fan_power",
        water_comments,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "return_fan_delta_pressure_pa=0; origin=source_ahu_fan_power",
        water_comments,
        fixed = TRUE
    )))

    # 2. Multizone VAV with source AHU supply+return fan powers and user
    #    overrides (efficiency recalculation + explicit pressure override +
    #    supply curve override).
    con_vav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        supply_fan_power_kw = 0.6,
        return_fan_power_kw = 0.24
    )
    on.exit(DBI::dbDisconnect(con_vav), add = TRUE)
    out_vav <- hvac_test__commit(
        con_vav,
        hvac_test__base_idf(con_vav, "26.2.0"),
        options = destep_hvac_opts(
            supply_fan_total_efficiency = 0.6,
            supply_fan_power_coefficient_1 = 0.25,
            return_fan_delta_pressure_pa = 450
        )
    )
    expect_true(out_vav$model$is_valid("final"))
    vav_fans <- out_vav$model$to_table(
        class = "Fan:VariableVolume",
        wide = TRUE
    )
    vav_sup <- which(grepl("Supply Fan$", vav_fans$Name))
    vav_ret <- which(grepl("Return Fan$", vav_fans$Name))
    # Supply design flow = 2 * 100 * 6 / 3600 = 1/3 m3/s; dp = 600 * 0.6 / (1/3) = 1080 Pa
    expect_equal(as.numeric(vav_fans[["Pressure Rise"]][[vav_sup]]), 1080)
    expect_equal(as.numeric(vav_fans[["Fan Total Efficiency"]][[vav_sup]]), 0.6)
    expect_equal(as.numeric(vav_fans[["Motor Efficiency"]][[vav_sup]]), 1)
    expect_equal(
        as.numeric(vav_fans[["Motor In Airstream Fraction"]][[vav_sup]]),
        0
    )
    expect_equal(
        as.numeric(unlist(vav_fans[
            vav_sup,
            paste("Fan Power Coefficient", 1:5),
            with = FALSE
        ])),
        c(0.25, 0, 0, 0, 0)
    )
    expect_equal(as.numeric(vav_fans[["Pressure Rise"]][[vav_ret]]), 450)
    expect_equal(as.numeric(vav_fans[["Motor Efficiency"]][[vav_ret]]), 1)
    expect_equal(
        as.numeric(vav_fans[["Motor In Airstream Fraction"]][[vav_ret]]),
        0
    )
    expect_equal(
        as.numeric(unlist(vav_fans[
            vav_ret,
            paste("Fan Power Coefficient", 1:5),
            with = FALSE
        ])),
        c(1, 0, 0, 0, 0)
    )

    eff_vav <- out_vav$result$audit$effective_options[[1L]]
    expect_identical(
        unname(eff_vav$origins[c(
            "supply_fan_total_efficiency",
            "supply_fan_power_coefficient_1",
            "return_fan_delta_pressure_pa"
        )]),
        rep("user_override", 3L)
    )
    expect_identical(
        unname(eff_vav$origins[c(
            "supply_fan_delta_pressure_pa",
            "supply_fan_motor_efficiency",
            "supply_fan_motor_in_air_fraction",
            "supply_fan_power_coefficient_2",
            "supply_fan_power_coefficient_4",
            "return_fan_motor_efficiency",
            "return_fan_motor_in_air_fraction",
            "return_fan_power_coefficient_1",
            "return_fan_power_coefficient_4"
        )]),
        rep("source_ahu_fan_power", 9L)
    )

    # 3. 100% outdoor-air CAV (return_air_capacity_m3_s == 0) with positive
    #    source return power guards cleanly without Inf/NaN while mapping supply.
    con_oa100 <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        min_fresh_air_m3_h = 600,
        max_fresh_air_m3_h = 600,
        supply_fan_power_kw = 0.25,
        return_fan_power_kw = 0.1
    )
    on.exit(DBI::dbDisconnect(con_oa100), add = TRUE)
    out_oa100 <- hvac_test__commit(
        con_oa100,
        hvac_test__base_idf(con_oa100, "26.2.0")
    )
    expect_true(out_oa100$model$is_valid("final"))
    eff_oa <- out_oa100$result$audit$effective_options[[1L]]
    expect_equal(
        eff_oa$options$supply_fan_delta_pressure_pa,
        250 * 0.7 / (600 / 3600)
    )
    expect_equal(eff_oa$options$return_fan_delta_pressure_pa, 300)
    expect_identical(
        unname(eff_oa$origins["supply_fan_delta_pressure_pa"]),
        "source_ahu_fan_power"
    )
    expect_identical(
        unname(eff_oa$origins["return_fan_delta_pressure_pa"]),
        "target_representation_default"
    )

    # 4. Partial fan power presence (supply only on VAV): supply maps via
    #    source AHU fan-power mapping, return falls back cleanly to target
    #    defaults with cubic VFD [0, 0, 0, 1, 0].
    con_partial <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        supply_fan_power_kw = 0.4
    )
    on.exit(DBI::dbDisconnect(con_partial), add = TRUE)
    out_partial <- hvac_test__commit(
        con_partial,
        hvac_test__base_idf(con_partial, "23.1.0")
    )
    expect_true(out_partial$model$is_valid("final"))
    eff_part <- out_partial$result$audit$effective_options[[1L]]
    expect_identical(
        unname(eff_part$origins["supply_fan_power_coefficient_1"]),
        "source_ahu_fan_power"
    )
    expect_identical(
        unname(eff_part$origins["return_fan_power_coefficient_4"]),
        "target_representation_default"
    )
    part_fans <- out_partial$model$to_table(
        class = "Fan:VariableVolume",
        wide = TRUE
    )
    p_sup <- which(grepl("Supply Fan$", part_fans$Name))
    p_ret <- which(grepl("Return Fan$", part_fans$Name))
    expect_equal(
        as.numeric(unlist(part_fans[
            p_sup,
            paste("Fan Power Coefficient", 1:5),
            with = FALSE
        ])),
        c(1, 0, 0, 0, 0)
    )
    expect_equal(
        as.numeric(unlist(part_fans[
            p_ret,
            paste("Fan Power Coefficient", 1:5),
            with = FALSE
        ])),
        c(0, 0, 0, 1, 0)
    )
})
