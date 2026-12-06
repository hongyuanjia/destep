test_that("maps verified DeST outdoor-air control types", {
    expect_identical(hvac__economizer_type(1L), "NoEconomizer")
    expect_identical(hvac__economizer_type(5L), "DifferentialDryBulb")
    expect_identical(hvac__economizer_type(6L), "DifferentialEnthalpy")
    expect_error(hvac__economizer_type(2L), "DeST FRESH_AIR_TYPE")
})

test_that("selects fan parameters for each multizone operating mode", {
    coefficients <- paste0("return_fan_power_coefficient_", seq_len(5L))

    expect_false(any(coefficients %in% hvac__required_options("multizone_cav")))
    expect_true(all(coefficients %in% hvac__required_options("multizone_vav")))
})

# Main coil technology comes from the water-source model; no plant selection
# or fuel parameter belongs to the resolved graph requirements.
test_that("main water coil does not require user-selected plant technology", {
    required <- hvac__required_options("single_zone_cav")
    expect_true("heating_coil_type" %in% required)
    expect_false(any(
        c("boiler_type", "chiller_nominal_cop", "tower_type") %in% required
    ))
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
    water <- attr(target, "conversion")$hvac$water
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
            source$supply_flow_m3_s[[1L]]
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
    options <- hvac__boundary_system_options(source, "multizone_vav")
    expect_false("zone_outdoor_air_flow_m3_s" %in% names(options))
    validated <- hvac__validate_terminal_options(options, source)
    expect_equal(
        sum(validated$zones$outdoor_air_flow_m3_s),
        source$system$outdoor_air_flow_m3_s[[1L]]
    )
    expect_false("outdoor_air_flow_m3_s" %in% names(source$zones))
    conflicting <- options
    conflicting$reheat_coil_type <- "Electric"
    expect_error(
        hvac__validate_terminal_options(conflicting, source),
        class = "destep_conflicting_hvac_equipment_option"
    )
    unsupported <- list(
        system = data.table::copy(source$system),
        zones = source$zones
    )
    for (type in 1:2) {
        data.table::set(unsupported$system, 1L, "source_reheat_type", type)
        expect_error(
            hvac__validate_terminal_options(options, unsupported),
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
    audit <- attr(idf, "conversion")$hvac$terminals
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

# Unified canonical descriptor accessors and zone-name refresh must handle both
# single-zone CAV (1-row zones) and multizone CAV/VAV (n-row zones) uniformly.
test_that("descriptor accessors and zone-name refresh handle canonical single-zone and multizone plans", {
    single <- list(
        system_id = 1L,
        path = "single_zone_cav",
        system = data.table::data.table(
            ac_system_id = 1L,
            ahu_id = 10L
        ),
        zones = data.table::data.table(
            room_id = 101L,
            zone_name = "Room_1"
        )
    )
    multi <- list(
        system_id = 2L,
        path = "multizone_vav",
        system = data.table::data.table(
            ac_system_id = 2L,
            ahu_id = 20L
        ),
        zones = data.table::data.table(
            room_id = c(201L, 202L),
            zone_name = c("Room_A", "Room_B")
        )
    )

    expect_identical(hvac__descriptor_system(single), single$system)
    expect_identical(hvac__descriptor_zones(single), single$zones)
    expect_identical(hvac__descriptor_zone_names(single), "Room_1")

    expect_identical(hvac__descriptor_system(multi), multi$system)
    expect_identical(hvac__descriptor_zones(multi), multi$zones)
    expect_identical(hvac__descriptor_zone_names(multi), c("Room_A", "Room_B"))

    ep <- eplusr::empty_idf("9.1")
    ep$add(
        Zone = list(name = "Room_1"),
        Zone = list(name = "Room_A"),
        Zone = list(name = "Room_B")
    )
    single_ids <- hvac__zone_object_ids(ep, hvac__descriptor_zone_names(single))
    multi_ids <- hvac__zone_object_ids(ep, hvac__descriptor_zone_names(multi))

    ep$object(single_ids[[1L]])$set(name = "Zone_1_ASCII")
    ep$object(multi_ids[[1L]])$set(name = "Zone_A_ASCII")
    ep$object(multi_ids[[2L]])$set(name = "Zone_B_ASCII")

    single <- hvac__refresh_system_zone_names(ep, single, single_ids)
    multi <- hvac__refresh_system_zone_names(ep, multi, multi_ids)

    expect_identical(hvac__descriptor_zone_names(single), "Zone_1_ASCII")
    expect_identical(single$zones$zone_name, "Zone_1_ASCII")
    expect_identical(
        hvac__descriptor_zone_names(multi),
        c("Zone_A_ASCII", "Zone_B_ASCII")
    )
    expect_identical(
        multi$zones$zone_name,
        c("Zone_A_ASCII", "Zone_B_ASCII")
    )

    expect_invisible(hvac__refine_heat_recovery(
        ep,
        2L,
        list(type = "None"),
        hvac__descriptor_zone_names(multi)
    ))
    expect_error(
        hvac__refine_heat_recovery(
            ep,
            2L,
            list(type = "Sensible", sensible_effectiveness = 0.7),
            hvac__descriptor_zone_names(multi)
        ),
        "single-zone heat-recovery exhaust zone name"
    )
})

# Exercise hvac__convert() end-to-end via the injected in-memory expander
# adapter across single-zone CAV (with two-pipe phase, terminal reheat,
# heat recovery, humidification, dehumidification, and supply-RH EMS),
# multizone CAV, and multizone VAV.
test_that("hvac__convert assembles single-zone CAV with reheat, recovery, and humidity via in-memory adapter", {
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

    # Required schedule IDs collect AHU water and AC_SYS supply-RH references.
    req_ids <- hvac__required_schedule_ids(con)
    expect_setequal(req_ids, c(8L, 9L, 10L, 11L, 12L))

    base <- hvac_test__base_idf(con, "9.1.0")
    expect_warning(
        hvac_out <- hvac__convert(
            con,
            base,
            options = NULL,
            expander = hvac_test__in_memory_expander
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    direct <- hvac_out$model
    result <- hvac_out$result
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

test_that("hvac__convert assembles multizone CAV and VAV via in-memory adapter", {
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
        cav_out <- hvac__convert(
            con_cav,
            base_cav,
            options = NULL,
            expander = hvac_test__in_memory_expander
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    direct_cav <- cav_out$model
    res_cav <- cav_out$result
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
        vav_out <- hvac__convert(
            con_vav,
            base_vav,
            options = list(return_fan_power_coefficient_1 = 0.25),
            expander = hvac_test__in_memory_expander
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    direct_vav <- vav_out$model
    res_vav <- vav_out$result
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
        0.35071223
    )
    expect_equal(
        direct_vav$object_num(class = "AirTerminal:SingleDuct:VAV:Reheat"),
        2L
    )
    expect_equal(direct_vav$object_num(class = "Fan:ZoneExhaust"), 2L)
})

# Exercise the default production ExpandObjects adapter when an EnergyPlus
# installation with ExpandObjects is available locally.
test_that("hvac__convert works end-to-end with the live ExpandObjects adapter", {
    skip_on_cran()
    installed <- tryCatch(eplusr::avail_eplus(), error = function(e) NULL)
    candidate <- NULL
    if (length(installed) > 0L) {
        for (v in as.character(installed)) {
            if (numeric_version(v) < numeric_version("9.0.1")) {
                next
            }
            exe <- tryCatch(
                eplusr::path_eplus_processor(v, "ExpandObjects"),
                error = function(e) ""
            )
            if (nzchar(exe) && file.exists(exe)) {
                candidate <- v
                break
            }
        }
    }
    skip_if(is.null(candidate), "No local EnergyPlus ExpandObjects installed")

    con <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        fresh_air_type = 1L,
        water_type = 2L,
        terminal_max = 1200,
        heat_recover = 2L,
        recovery_eff = 0.5
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    base <- hvac_test__base_idf(con, candidate)
    expect_warning(
        live_out <- hvac__convert(
            con,
            base,
            expander = hvac__expand_templates
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    direct <- live_out$model
    result <- live_out$result
    expect_true(direct$is_valid())
    expect_null(attr(direct, "hvac_result"))
    sizing_dst <- direct$to_table(class = "SizingPeriod:WeatherFileDays")
    expect_identical(
        sizing_dst$value[
            sizing_dst$field == "Use Weather File Daylight Saving Period"
        ],
        "No"
    )
    expect_identical(result$systems[[1L]]$path, "single_zone_cav")
    expect_equal(
        direct$object_num(class = "PlantComponent:TemperatureSource"),
        2L
    )
    expect_equal(
        direct$object_num(
            class = "AirTerminal:SingleDuct:ConstantVolume:Reheat"
        ),
        1L
    )
    expect_equal(
        direct$object_num(class = "HeatExchanger:AirToAir:SensibleAndLatent"),
        1L
    )
})

test_that("dynamic Branch slot helpers locate and insert components without fixed indices", {
    ep <- eplusr::empty_idf("9.1.0")
    ep$add(
        `Schedule:Constant` = list(name = "Always On", hourly_value = 1),
        `Fan:ConstantVolume` = list(
            name = "Return Fan",
            availability_schedule_name = "Always On",
            fan_total_efficiency = 0.7,
            pressure_rise = 100,
            maximum_flow_rate = 1,
            motor_efficiency = 0.9,
            motor_in_airstream_fraction = 1,
            air_inlet_node_name = "Inlet",
            air_outlet_node_name = "Ret Out"
        ),
        `Coil:Cooling:Water` = list(
            name = "Cooling Coil",
            availability_schedule_name = "Always On",
            design_water_flow_rate = "Autosize",
            design_air_flow_rate = "Autosize",
            design_inlet_water_temperature = 7,
            design_inlet_air_temperature = 26,
            design_outlet_air_temperature = 14,
            design_inlet_air_humidity_ratio = 0.012,
            design_outlet_air_humidity_ratio = 0.008,
            water_inlet_node_name = "ChW In",
            water_outlet_node_name = "ChW Out",
            air_inlet_node_name = "Ret Out",
            air_outlet_node_name = "Cool Out"
        ),
        `Humidifier:Steam:Electric` = list(
            name = "Humidifier",
            availability_schedule_name = "Always On",
            rated_capacity = "Autosize",
            rated_power = "Autosize",
            rated_fan_power = 0,
            standby_power = 0,
            air_inlet_node_name = "Cool Out",
            air_outlet_node_name = "Hum Out"
        ),
        `Fan:ConstantVolume` = list(
            name = "Supply Fan",
            availability_schedule_name = "Always On",
            fan_total_efficiency = 0.7,
            pressure_rise = 200,
            maximum_flow_rate = 1,
            motor_efficiency = 0.9,
            motor_in_airstream_fraction = 1,
            air_inlet_node_name = "Cool Out",
            air_outlet_node_name = "Outlet"
        ),
        Branch = list(
            name = "Demo Main Branch",
            component_1_object_type = "Fan:ConstantVolume",
            component_1_name = "Return Fan",
            component_1_inlet_node_name = "Inlet",
            component_1_outlet_node_name = "Ret Out",
            component_2_object_type = "Coil:Cooling:Water",
            component_2_name = "Cooling Coil",
            component_2_inlet_node_name = "Ret Out",
            component_2_outlet_node_name = "Cool Out",
            component_3_object_type = "Fan:ConstantVolume",
            component_3_name = "Supply Fan",
            component_3_inlet_node_name = "Cool Out",
            component_3_outlet_node_name = "Outlet"
        )
    )
    branch <- ep$object("Demo Main Branch")
    expect_identical(hvac__branch_find_slot(branch, "Supply Fan"), 3L)
    expect_error(
        hvac__branch_find_slot(branch, "Missing Component"),
        "found 0"
    )

    ep$object("Supply Fan")$set(air_inlet_node_name = "Hum Out")
    hvac__branch_insert_before(
        branch = branch,
        target_name = "Supply Fan",
        object_type = "Humidifier:Steam:Electric",
        name = "Humidifier",
        inlet_node = "Cool Out",
        outlet_node = "Hum Out"
    )
    slots <- hvac__branch_slots(branch)
    expect_identical(
        slots$name,
        c("Return Fan", "Cooling Coil", "Humidifier", "Supply Fan")
    )
    expect_identical(slots$inlet_node[[3L]], "Cool Out")
    expect_identical(slots$outlet_node[[3L]], "Hum Out")
    expect_identical(slots$inlet_node[[4L]], "Hum Out")
    expect_identical(slots$outlet_node[[4L]], "Outlet")
})
