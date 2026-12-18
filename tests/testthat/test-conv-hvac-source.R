test_that("HVAC source units are converted to SI", {
    expect_equal(
        hvac__flow_m3_h_to_m3_s(c(0, 3600, 11380)),
        c(0, 1, 11380 / 3600)
    )
    expect_equal(hvac__capacity_kw_to_w(c(0, 1, 93.8)), c(0, 1000, 93800))
})

# This fixture reproduces the GUI-confirmed AE201 property layout, including
# legacy TYPE=0 on DATA_DOUBLE powers and a disconnected property chain.
hvac_test__property_model <- function() {
    model <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        model,
        "AHU",
        data.frame(
            AHU_ID = c(4898L, 9999L),
            EXT_PROPERTY = c(4903L, 9000L)
        )
    )
    DBI::dbWriteTable(
        model,
        "EXT_PROPERTY",
        data.frame(
            PROPERTY_ID = c(4903L, 4904L, 8280L, 8281L, 9000L),
            NEXT_PROPERTY = c(4904L, 8280L, 8281L, 0L, 9000L),
            NAME = c(
                "AHU_TWO_PIPE_WATER_SCH",
                "AHU_WATER_TYPE",
                "AHU_POWER_OF_SUPPLY_FAN",
                "AHU_POWER_OF_RETURN_FAN",
                "UNUSED"
            ),
            TYPE = rep(0L, 5L),
            DATA_LONG = c(52L, 1L, 0L, 0L, 0L),
            DATA_DOUBLE = c(0, 0, 0.201455, 0.100728, 0)
        )
    )
    model
}

test_that("AHU property chains preserve source controls and power units", {
    model <- hvac_test__property_model()
    on.exit(DBI::dbDisconnect(model))
    out <- hvac__read_ahu_properties(model, 4898L)
    expect_identical(out$property_id, c(4903L, 4904L, 8280L, 8281L))
    expect_identical(out$property_order, 1:4)
    expect_identical(out$declared_type, rep(0L, 4L))
    expect_equal(out$fan_power_w, c(NA, NA, 201.455, 100.728))
    expect_identical(
        out$schedule_id,
        c(52L, NA_integer_, NA_integer_, NA_integer_)
    )
    expect_equal(out$data_long[[2L]], 1)
    expect_equal(out$data_double[[3L]], 0.201455)
    expect_error(
        hvac__read_ahu_properties(model),
        class = "destep_unresolved_hvac_property"
    )
    expect_error(
        hvac__read_ahu_properties(model, 42L),
        class = "destep_unresolved_hvac_property"
    )
    expect_equal(nrow(hvac__read_ahu_properties(model, integer())), 0L)
})

test_that("AHU property chains reject broken reachable identities", {
    model <- hvac_test__property_model()
    on.exit(DBI::dbDisconnect(model))
    DBI::dbExecute(
        model,
        "UPDATE EXT_PROPERTY SET NEXT_PROPERTY=42 WHERE PROPERTY_ID=8281"
    )
    expect_error(
        hvac__read_ahu_properties(model, 4898L),
        class = "destep_unresolved_hvac_property"
    )
    DBI::dbExecute(
        model,
        "UPDATE EXT_PROPERTY SET NEXT_PROPERTY=0 WHERE PROPERTY_ID=8281"
    )
    DBI::dbExecute(
        model,
        "INSERT INTO EXT_PROPERTY SELECT * FROM EXT_PROPERTY WHERE PROPERTY_ID=4904"
    )
    expect_error(
        hvac__read_ahu_properties(model, 4898L),
        class = "destep_unresolved_hvac_property"
    )
    DBI::dbExecute(model, "DELETE FROM EXT_PROPERTY WHERE PROPERTY_ID=4904")
    expect_error(
        hvac__read_ahu_properties(model, 4898L),
        class = "destep_unresolved_hvac_property"
    )
})

test_that("absent AHU property roots remain absent", {
    model <- hvac_test__property_model()
    on.exit(DBI::dbDisconnect(model))
    DBI::dbExecute(model, "UPDATE AHU SET EXT_PROPERTY=NULL")
    expect_equal(nrow(hvac__read_ahu_properties(model)), 0L)
    DBI::dbExecute(model, "DROP TABLE EXT_PROPERTY")
    DBI::dbExecute(model, "UPDATE AHU SET EXT_PROPERTY=0")
    expect_equal(nrow(hvac__read_ahu_properties(model)), 0L)
    DBI::dbExecute(model, "UPDATE AHU SET EXT_PROPERTY=4903 WHERE AHU_ID=4898")
    expect_error(
        hvac__read_ahu_properties(model),
        class = "destep_invalid_hvac_source_schema"
    )
})

# Near-integer foreign keys must not be truncated onto an existing schedule.
test_that("AHU water references require exact representable integer IDs", {
    model <- hvac_test__property_model()
    on.exit(DBI::dbDisconnect(model))
    for (id in c(52 + 1e-9, 52.5, Inf, .Machine$integer.max + 1)) {
        DBI::dbExecute(
            model,
            "UPDATE EXT_PROPERTY SET DATA_LONG=? WHERE PROPERTY_ID=4903",
            params = list(id)
        )
        expect_error(hvac__read_ahu_properties(model, 4898L))
    }
})

test_that("AHU property values retain explicit failure boundaries", {
    model <- hvac_test__property_model()
    on.exit(DBI::dbDisconnect(model))
    DBI::dbExecute(
        model,
        "UPDATE EXT_PROPERTY SET NEXT_PROPERTY=NULL WHERE PROPERTY_ID=8281"
    )
    expect_error(
        hvac__read_ahu_properties(model, 4898L),
        class = "destep_unresolved_hvac_property"
    )
    DBI::dbExecute(
        model,
        "UPDATE EXT_PROPERTY SET NEXT_PROPERTY=0, DATA_DOUBLE=-1 WHERE PROPERTY_ID=8281"
    )
    expect_error(
        hvac__read_ahu_properties(model, 4898L),
        "not >= 0"
    )
    DBI::dbExecute(
        model,
        "UPDATE EXT_PROPERTY SET DATA_DOUBLE=NULL WHERE PROPERTY_ID=8281"
    )
    expect_error(hvac__read_ahu_properties(model, 4898L), "missing")
    DBI::dbExecute(
        model,
        "UPDATE EXT_PROPERTY SET DATA_DOUBLE=0, NAME='AHU_POWER_OF_SUPPLY_FAN' WHERE PROPERTY_ID=8281"
    )
    expect_error(
        hvac__read_ahu_properties(model, 4898L),
        class = "destep_unresolved_hvac_property"
    )
})

# Check the linked references against a real Access model; this is a source
# extraction test, not evidence for a particular EnergyPlus plant topology.
test_that("AE201 AHU controls are read from the original Access input", {
    skip_on_cran()
    path <- Sys.getenv("DESTEP_TEST_HVAC_SINGLE_ACCDB", unset = "")
    if (!nzchar(path) || !file.exists(path)) {
        skip("The real AE201 DeST model is required.")
    }
    model <- read_dest(path, tables = c("AHU", "EXT_PROPERTY", "SCHEDULE_YEAR"))
    on.exit(DBI::dbDisconnect(model))
    out <- hvac__read_ahu_properties(model, 4898L)
    expect_identical(out$property_id, c(4903L, 4904L, 8280L, 8281L))
    expect_identical(out$schedule_id[[1L]], 52L)
    expect_equal(out$data_long[[2L]], 1)
    expect_equal(out$fan_power_w[3:4], c(201.455, 100.728))
    schedule <- DBI::dbGetQuery(
        model,
        "SELECT NAME, DATA FROM SCHEDULE_YEAR WHERE SCHEDULE_ID=52"
    )
    expect_identical(
        schedule_store__decode(schedule$DATA[[1L]], id = schedule$NAME[[1L]]),
        rep(60, 8760)
    )
})

test_that("HVAC representation follows effective source state", {
    expect_identical(destep_opts()$hvac, "auto")
    for (entry in list(
        list(state = "unconditioned", resolved = "none"),
        list(state = "load_only", resolved = "ideal_loads"),
        list(state = "system_defined", resolved = "physical")
    )) {
        expect_identical(
            hvac__resolve_representation("auto", list(state = entry$state)),
            entry$resolved
        )
    }
    expect_error(
        hvac__resolve_representation(
            "auto",
            list(state = "mixed_load_and_system")
        ),
        class = "destep_incomplete_hvac_source"
    )
    expect_error(
        hvac__resolve_representation("physical", list(state = "load_only")),
        class = "destep_incomplete_hvac_source"
    )
    expect_identical(
        hvac__resolve_representation("ideal_loads", list(state = "incomplete")),
        "ideal_loads"
    )
})

test_that("selected model-local plant products resolve to their source rows", {
    skip_on_cran()
    model_path <- Sys.getenv("DESTEP_TEST_HVAC_PLANT_ACCDB", unset = "")
    if (!nzchar(model_path) || !file.exists(model_path)) {
        skip("A DeST model with selected plant products is required.")
    }

    model <- read_dest(
        model_path,
        tables = c(
            "CHILLER",
            "LIB_CHILLER",
            "BOILER",
            "LIB_BOILER",
            "COOLINGTOWER",
            "LIB_COOLINGTOWER"
        )
    )
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    plant <- hvac__read_model_plant(model)
    expect_equal(nrow(plant$chillers), 2L)
    expect_true(all(plant$chillers$SELECTION_STATE == "selected"))
    expect_setequal(plant$chillers$LIB_CHILLER_ID, 23L)
    expect_equal(plant$chillers$RATED_COP, c(5, 5))
    expect_equal(
        plant$chillers$CAPACITY_KW,
        rep(1225.5104, 2L),
        tolerance = 1e-4
    )
    expect_equal(nrow(plant$boilers), 1L)
    expect_identical(plant$boilers$LIB_BOILER_ID, 17L)
    expect_equal(plant$boilers$RATED_EFFICIENCY, 1)
    expect_equal(nrow(plant$cooling_towers), 2L)
    expect_true(all(plant$cooling_towers$LIB_COOLINGTOWER_ID == 15L))
    expect_equal(plant$cooling_towers$FAN_POWER_KW, rep(12.944877, 2L))

    # A model-selected ID with no matching library row is an input error;
    # substituting a different catalogue product would invent equipment.
    DBI::dbExecute(
        model,
        "UPDATE CHILLER SET LIB_CHILLER_ID = 999999 WHERE CHILLER_ID = 40766"
    )
    expect_error(
        hvac__read_model_plant(model),
        class = "destep_unresolved_hvac_plant_product"
    )
})

# Isolate numeric foreign keys and binary schedule integrity from HVAC topology.
hvac_test__supply_database <- function() {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        con,
        "AC_SYS",
        data.frame(AC_SYS_ID = 1L, SUPPLY_T_MIN = 50, SUPPLY_T_MAX = 51)
    )
    DBI::dbWriteTable(
        con,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 50:51,
            NAME = c("Supply Minimum", "Supply Maximum"),
            DATA = I(rep(list(destep_test_schedule_blob(rep(12, 8760L))), 2L))
        )
    )
    con
}

# Invalid foreign keys must fail before any lossy integer conversion occurs.
test_that("supply temperature references are validated before coercion", {
    con <- hvac_test__supply_database()
    on.exit(DBI::dbDisconnect(con))
    expect_equal(hvac__single_supply_bounds(con, 1L), c(12, 12))
    for (id in c(50.5, 50 + 1e-9, NA_real_, Inf, .Machine$integer.max + 1)) {
        DBI::dbExecute(
            con,
            "UPDATE AC_SYS SET SUPPLY_T_MIN=?",
            params = list(id)
        )
        source <- data.table::as.data.table(DBI::dbReadTable(con, "AC_SYS"))
        expect_error(hvac__single_supply_bounds(con, 1L), "references")
        expect_error(hvac__supply_temperature_source(con, source), "references")
    }
})

# Both source paths must enforce the complete non-leap payload, not only read
# its first 8760 doubles, and reject missing hourly values or duplicate IDs.
test_that("supply temperatures require complete unambiguous hourly input", {
    con <- hvac_test__supply_database()
    on.exit(DBI::dbDisconnect(con))
    source <- data.table::as.data.table(DBI::dbReadTable(con, "AC_SYS"))
    expect_equal(
        hvac__supply_temperature_source(
            con,
            source
        )$cooling_design_supply_temperature_c,
        12
    )
    for (hours in list(rep(12, 8759L), rep(12, 8761L), rep(NA_real_, 8760L))) {
        DBI::dbExecute(
            con,
            "UPDATE SCHEDULE_YEAR SET DATA=?",
            params = list(list(destep_test_schedule_blob(hours)))
        )
        expect_error(hvac__single_supply_bounds(con, 1L))
        expect_error(hvac__supply_temperature_source(con, source))
    }
    DBI::dbExecute(
        con,
        "UPDATE SCHEDULE_YEAR SET DATA=?",
        params = list(list(destep_test_schedule_blob(rep(12, 8760L))))
    )
    DBI::dbExecute(
        con,
        "INSERT INTO SCHEDULE_YEAR SELECT * FROM SCHEDULE_YEAR WHERE SCHEDULE_ID=50"
    )
    expect_error(hvac__single_supply_bounds(con, 1L))
    expect_error(
        hvac__supply_temperature_source(con, source),
        class = "destep_invalid_hvac_source_key"
    )
})

test_that("hvac__traverse_ext_property_chain handles long chains and cycles without full-table allocation", {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    n <- 45L
    DBI::dbWriteTable(
        con,
        "EXT_PROPERTY",
        data.frame(
            PROPERTY_ID = seq_len(n),
            NEXT_PROPERTY = c(seq_len(n - 1L) + 1L, 0L),
            NAME = paste0("PROP_", seq_len(n)),
            DATA_LONG = seq_len(n)
        )
    )
    chain <- hvac__traverse_ext_property_chain(con, 1L)
    expect_equal(nrow(chain), n)
    expect_identical(as.integer(chain$PROPERTY_ID), seq_len(n))

    # Cycle near the tail after upgrading to the hashed visited set must abort.
    DBI::dbExecute(
        con,
        "UPDATE EXT_PROPERTY SET NEXT_PROPERTY = 10 WHERE PROPERTY_ID = 45"
    )
    expect_error(
        hvac__traverse_ext_property_chain(con, 1L),
        class = "destep_unresolved_hvac_property"
    )
})

test_that("hvac__read_table caches snapshots per conversion session", {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbWriteTable(con, "AC_SYS", data.frame(AC_SYS_ID = 1L, NAME = "A"))

    conv__cache_init(con)
    on.exit(conv__cache_clear(con), add = TRUE)
    first <- hvac__read_table(con, "AC_SYS")
    DBI::dbExecute(con, "UPDATE AC_SYS SET NAME = 'B' WHERE AC_SYS_ID = 1")
    second <- hvac__read_table(con, "AC_SYS")
    expect_identical(first$NAME, "A")
    expect_identical(second$NAME, "A")

    conv__cache_clear(con)
    fresh <- hvac__read_table(con, "AC_SYS")
    expect_identical(fresh$NAME, "B")
})

test_that("hvac__plan_airside_systems returns symmetric plans through the source seam", {
    con <- hvac_test__synthetic_multi_system_dest()
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    plans <- hvac__plan_airside_systems(con)
    expect_length(plans, 2L)
    expect_identical(
        vapply(plans, `[[`, character(1L), "path"),
        c(
            "single_zone_cav",
            "multizone_vav"
        )
    )
    expect_identical(names(plans[[1L]]$system), names(plans[[2L]]$system))
    expect_identical(names(plans[[1L]]$zones), names(plans[[2L]]$zones))
    expect_false("outdoor_air_flow_m3_s" %in% names(plans[[1L]]$zones))
    expect_false("outdoor_air_flow_m3_s" %in% names(plans[[2L]]$zones))
})

test_that("hvac__source_component_counts batches present tables and handles missing tables", {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    # Zero tables present returns typed NAs with zero queries.
    empty <- hvac__source_component_counts(con)
    expect_equal(nrow(empty), 10L)
    expect_true(all(!empty$PRESENT))
    expect_true(all(is.na(empty$ROW_COUNT)))

    DBI::dbWriteTable(con, "CHILLER", data.frame(ID = 1:2))
    DBI::dbWriteTable(con, "FAN", data.frame(ID = integer()))
    DBI::dbWriteTable(con, "LIB_CHILLER", data.frame(ID = 1:5))

    conv__cache_init(con)
    on.exit(conv__cache_clear(con), add = TRUE)

    counts <- hvac__source_component_counts(con)
    expect_identical(counts[TABLE == "CHILLER", ROW_COUNT], 2L)
    expect_identical(counts[TABLE == "FAN", ROW_COUNT], 0L)
    expect_identical(counts[TABLE == "LIB_CHILLER", ROW_COUNT], 5L)
    expect_true(is.na(counts[TABLE == "BOILER", ROW_COUNT]))
    expect_identical(counts[TABLE == "BOILER", PRESENT], FALSE)

    # Cached snapshot ignores post-cache mutations and protects against caller edits.
    data.table::set(counts, 1L, "ROW_COUNT", 999L)
    DBI::dbExecute(con, "DELETE FROM CHILLER")
    again <- hvac__source_component_counts(con)
    expect_identical(again[TABLE == "CHILLER", ROW_COUNT], 2L)
})

test_that("airside source plans forward AHU duct-network state and fan powers symmetrically", {
    # Single-zone CAV with both supply and return fan powers (including 0 W return fan).
    con_sz <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 1L,
        supply_fan_power_kw = 0.25,
        return_fan_power_kw = 0
    )
    on.exit(DBI::dbDisconnect(con_sz), add = TRUE)
    sz_sys <- hvac__plan_airside_systems(con_sz)[[1L]]$system
    expect_identical(sz_sys$source_ahu_has_duct_network, FALSE)
    expect_equal(sz_sys$source_supply_fan_power_w, 250)
    expect_equal(sz_sys$source_return_fan_power_w, 0)

    # Multizone CAV with supply fan power only; absent return fan power stays NA_real_.
    con_cav <- hvac_test__synthetic_dest(
        ac_sys_type = 0L,
        n_rooms = 2L,
        supply_fan_power_kw = 0.6
    )
    on.exit(DBI::dbDisconnect(con_cav), add = TRUE)
    cav_sys <- hvac__plan_airside_systems(con_cav)[[1L]]$system
    expect_identical(cav_sys$source_ahu_has_duct_network, FALSE)
    expect_equal(cav_sys$source_supply_fan_power_w, 600)
    expect_true(is.na(cav_sys$source_return_fan_power_w))
    expect_identical(typeof(cav_sys$source_return_fan_power_w), "double")

    # Multizone VAV without AHU fan powers keeps NA_real_ on both sides and
    # matches single-zone/multizone CAV column names and storage types identically.
    con_vav <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L
    )
    on.exit(DBI::dbDisconnect(con_vav), add = TRUE)
    vav_sys <- hvac__plan_airside_systems(con_vav)[[1L]]$system
    expect_identical(vav_sys$source_ahu_has_duct_network, FALSE)
    expect_true(is.na(vav_sys$source_supply_fan_power_w))
    expect_true(is.na(vav_sys$source_return_fan_power_w))
    expect_identical(names(sz_sys), names(cav_sys))
    expect_identical(names(sz_sys), names(vav_sys))
    expect_identical(
        vapply(sz_sys, typeof, character(1L)),
        vapply(vav_sys, typeof, character(1L))
    )

    # When AHURES > 0 on a direct airside reader call, source_ahu_has_duct_network
    # is TRUE and source AHU fan-power mapping inputs stay NA_real_.
    DBI::dbExecute(con_sz, "UPDATE AHU SET AHURES = 77")
    sz_net <- hvac__single_zone_cav_source(con_sz, 1L)$system
    expect_identical(sz_net$source_ahu_has_duct_network, TRUE)
    expect_true(is.na(sz_net$source_supply_fan_power_w))
    expect_true(is.na(sz_net$source_return_fan_power_w))
})
