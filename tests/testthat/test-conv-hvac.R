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
        direct <- hvac__convert(
            con,
            base,
            options = NULL,
            expander = hvac_test__in_memory_expander
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    expect_true(direct$is_valid())

    # Structured hvac_result replaces the 4 legacy ad-hoc attributes.
    result <- attr(direct, "hvac_result")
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
        direct_cav <- hvac__convert(
            con_cav,
            base_cav,
            options = NULL,
            expander = hvac_test__in_memory_expander
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    expect_true(direct_cav$is_valid())
    res_cav <- attr(direct_cav, "hvac_result")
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
        direct_vav <- hvac__convert(
            con_vav,
            base_vav,
            options = list(return_fan_power_coefficient_1 = 0.25),
            expander = hvac_test__in_memory_expander
        ),
        class = "destep_assumed_hvac_terminal_type"
    )
    expect_true(direct_vav$is_valid())
    res_vav <- attr(direct_vav, "hvac_result")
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
            dir <- tryCatch(eplusr::eplus_config(v)$dir, error = function(e) "")
            if (nzchar(dir) && file.exists(file.path(dir, "ExpandObjects"))) {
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
        direct <- hvac__convert(con, base),
        class = "destep_assumed_hvac_terminal_type"
    )
    expect_true(direct$is_valid())
    result <- attr(direct, "hvac_result")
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
