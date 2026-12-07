# Binary source inputs isolate schedule identity, topology and units without
# borrowing any EnergyPlus reference model or real-model catalogue defaults.
hvac__water_fixture <- function() {
    con <- DBI::dbConnect(RSQLite::SQLite(), ':memory:')
    DBI::dbWriteTable(
        con,
        'AHU',
        data.frame(
            AHU_ID = 10L,
            EXT_PROPERTY = 1L,
            COOLING_COIL = 20L,
            REHEAT_TYPE = 0L
        )
    )
    DBI::dbWriteTable(
        con,
        'EXT_PROPERTY',
        data.frame(
            PROPERTY_ID = 1:4,
            NEXT_PROPERTY = c(2L, 3L, 4L, 0L),
            NAME = c(
                'AHU_WATER_TYPE',
                'AHU_TWO_PIPE_WATER_SCH',
                'AHU_FOUR_PIPE_COLD_WATER_SCH',
                'AHU_FOUR_PIPE_HOT_WATER_SCH'
            ),
            TYPE = 0L,
            DATA_LONG = c(1L, 50L, 51L, 52L),
            DATA_DOUBLE = 0
        )
    )
    DBI::dbWriteTable(
        con,
        'SCHEDULE_YEAR',
        data.frame(
            SCHEDULE_ID = 50:52,
            NAME = c('Shared Water', 'Cold Water', 'Hot Water')
        )
    )
    DBI::dbExecute(con, 'ALTER TABLE SCHEDULE_YEAR ADD COLUMN DATA BLOB')
    for (id in 50:52) {
        hours <- if (id == 50L) {
            rep(c(7, 60), length.out = 8760L)
        } else {
            rep(if (id == 51L) 7 else 60, 8760L)
        }
        DBI::dbExecute(
            con,
            'UPDATE SCHEDULE_YEAR SET DATA=? WHERE SCHEDULE_ID=?',
            params = list(
                list(writeBin(hours, raw(), size = 8L, endian = 'little')),
                id
            )
        )
    }
    con
}

test_that('two- and four-pipe water source identities stay separate from design points', {
    con <- hvac__water_fixture()
    on.exit(DBI::dbDisconnect(con))
    water <- hvac__water_boundary_source(con, 10L)
    expect_identical(water$role, c('cooling', 'heating'))
    expect_equal(water$schedule_id, c(50L, 50L))
    expect_equal(water$minimum_c, c(7, 7))
    expect_equal(water$maximum_c, c(60, 60))
    DBI::dbExecute(
        con,
        'UPDATE EXT_PROPERTY SET DATA_LONG=2 WHERE PROPERTY_ID=1'
    )
    water <- hvac__water_boundary_source(con, 10L)
    expect_equal(water$schedule_id, c(51L, 52L))
    expect_equal(water$minimum_c, c(7, 60))
    expect_equal(water$maximum_c, c(7, 60))
    DBI::dbExecute(
        con,
        'UPDATE EXT_PROPERTY SET DATA_LONG=999 WHERE PROPERTY_ID=3'
    )
    expect_error(
        hvac__water_boundary_source(con, 10L),
        class = 'destep_unresolved_hvac_water_boundary'
    )
})

test_that('invalid water input and absent main coil cannot become synthetic plant', {
    con <- hvac__water_fixture()
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, 'UPDATE AHU SET COOLING_COIL=0')
    expect_error(
        hvac__water_boundary_source(con, 10L),
        class = 'destep_unsupported_hvac_water_coil'
    )
    DBI::dbExecute(con, 'UPDATE AHU SET COOLING_COIL=20, REHEAT_TYPE=1')
    expect_error(
        hvac__water_boundary_source(con, 10L),
        class = 'destep_unsupported_hvac_reheat_type'
    )
    DBI::dbExecute(con, 'UPDATE AHU SET REHEAT_TYPE=0')
    DBI::dbExecute(
        con,
        'UPDATE SCHEDULE_YEAR SET DATA=? WHERE SCHEDULE_ID=50',
        params = list(list(raw(8)))
    )
    expect_error(
        hvac__water_boundary_source(con, 10L),
        class = 'destep_unresolved_hvac_water_boundary'
    )
    expect_error(
        hvac__boundary_options(con, list(chiller_nominal_cop = 4)),
        class = 'destep_conflicting_hvac_equipment_option'
    )
    expect_error(
        hvac__boundary_options(con, list(heating_coil_type = 'Electric')),
        class = 'destep_conflicting_hvac_equipment_option'
    )
})

# Water boundaries must reject missing hours at the source-reader boundary,
# before NA extrema can reach sizing or loop ownership checks.
test_that("water boundaries reject missing hourly temperatures", {
    con <- hvac__water_fixture()
    on.exit(DBI::dbDisconnect(con))
    hours <- rep(7, 8760L)
    hours[[8760L]] <- NA_real_
    DBI::dbExecute(
        con,
        "UPDATE SCHEDULE_YEAR SET DATA=? WHERE SCHEDULE_ID=50",
        params = list(list(destep_test_schedule_blob(hours)))
    )
    expect_error(hvac__water_boundary_source(con, 10L), "missing")
})

test_that('missing target parameters receive disclosed per-system defaults', {
    source <- list(system = data.table::data.table(ac_system_id = 1L))
    cav <- hvac__boundary_system_options(source, 'multizone_cav')
    vav <- hvac__boundary_system_options(
        source,
        'multizone_vav',
        list(supply_fan_delta_pressure_pa = 800)
    )
    expect_equal(cav$supply_fan_delta_pressure_pa, 600)
    expect_equal(cav$return_fan_delta_pressure_pa, 300)
    expect_equal(vav$supply_fan_delta_pressure_pa, 800)
    expect_equal(vav$return_fan_delta_pressure_pa, 500)
    expect_identical(cav$preheat_coil_type, 'None')
    expect_identical(cav$heating_coil_type, 'HotWater')
    expect_equal(cav$zone_exhaust_fan_pressure_rise_pa, 0)
    expect_false(any(
        c('chiller_type', 'tower_type', 'boiler_type') %in% names(cav)
    ))
    expect_error(hvac__boundary_system_options(
        source,
        'multizone_cav',
        list(typo = 1)
    ))
})
# Supply-water temperature, not month or a guessed outdoor threshold, selects
# the compatible equivalent stage. Ambiguous ranges stay explicit failures.
test_that("two-pipe stage availability follows source temperature bounds", {
    con <- hvac__water_fixture()
    on.exit(DBI::dbDisconnect(con))
    DBI::dbWriteTable(
        con,
        "AC_SYS",
        data.frame(AC_SYS_ID = 1L, SUPPLY_T_MIN = 53L, SUPPLY_T_MAX = 54L)
    )
    for (id in 53:54) {
        DBI::dbExecute(
            con,
            "INSERT INTO SCHEDULE_YEAR VALUES(?,?,?)",
            params = list(
                id,
                paste("Air", id),
                list(writeBin(
                    rep(if (id == 53L) 14 else 32, 8760L),
                    raw(),
                    endian = "little"
                ))
            )
        )
    }
    water <- hvac__water_boundary_source(con, 10L)
    phase <- hvac__two_pipe_phase(con, 1L, water)
    expect_identical(phase$cooling, rep(c(1L, 0L), 4380L))
    expect_identical(phase$heating, 1L - phase$cooling)
    for (temperature in c(14, 20, 32)) {
        DBI::dbExecute(
            con,
            "UPDATE SCHEDULE_YEAR SET DATA=? WHERE SCHEDULE_ID=50",
            params = list(list(writeBin(
                rep(temperature, 8760L),
                raw(),
                endian = "little"
            )))
        )
        expect_error(
            hvac__two_pipe_phase(con, 1L, water),
            class = "destep_unsupported_hvac_water_changeover"
        )
    }
    data.table::set(water, NULL, "water_type", 2L)
    expect_null(hvac__two_pipe_phase(con, 1L, water))
})

# Network ownership determines support, independently of unused catalogue rows.
test_that("fan network restrictions identify only referenced systems", {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con))
    DBI::dbWriteTable(
        con,
        "AHU",
        data.frame(
            AHU_ID = c(10L, 20L, 30L, 40L),
            OF_AC_SYS = c(1L, 2L, 3L, NA_integer_),
            AHURES = c(0L, 200L, 300L, 400L)
        )
    )
    expect_invisible(hvac__assert_supported_fan_networks(con, integer()))
    expect_invisible(hvac__assert_supported_fan_networks(con, 1L))
    expect_error(
        hvac__assert_supported_fan_networks(con, c(1L, 2L)),
        "AC_SYS=2, AHU=20, DUCTNET=200",
        class = "destep_unsupported_hvac_fan_mapping"
    )
    expect_error(
        hvac__assert_supported_fan_networks(con, c(2L, 3L)),
        "AC_SYS=2, AHU=20, DUCTNET=200; AC_SYS=3, AHU=30, DUCTNET=300"
    )
    DBI::dbExecute(con, "DELETE FROM AHU")
    expect_invisible(hvac__assert_supported_fan_networks(con, 1L))
})

# Decode the emitted availability schedules independently, including frequent
# day changes, and verify pure pre-computation returns the exact coil and loop
# references plus batched Schedule:Compact and AvailabilityManager objects.
test_that("batched two-pipe water availability builds schedules, managers, and references", {
    ep <- eplusr::empty_idf("9.1")

    # Four-pipe systems (all NULL water_phase) emit no two-pipe objects.
    four_pipe <- hvac__two_pipe_availability(
        ep,
        list(list(system_id = 1L, water_phase = NULL))
    )
    expect_false(four_pipe$active)
    expect_null(four_pipe$objects)
    expect_null(four_pipe$records)
    expect_null(four_pipe$coil_schedule$cooling)
    expect_null(four_pipe$loop_manager_list$cooling)

    cooling <- rep(rep(c(0L, 1L), length.out = 365L), each = 24L)
    phases <- list(cooling = cooling, heating = 1L - cooling)
    other_phases <- list(cooling = 1L - cooling, heating = cooling)
    expect_error(
        hvac__two_pipe_availability(
            ep,
            list(
                list(system_id = 1L, water_phase = phases),
                list(system_id = 2L, water_phase = other_phases)
            )
        ),
        class = "destep_unsupported_hvac_water_loop_mapping"
    )

    built <- hvac__two_pipe_availability(
        ep,
        list(list(system_id = 1L, water_phase = phases))
    )
    expect_true(built$active)
    expect_null(built$records)
    expect_identical(
        built$coil_schedule$cooling,
        "DeST Two Pipe Cooling Availability"
    )
    expect_identical(
        built$coil_schedule$heating,
        "DeST Two Pipe Heating Availability"
    )
    expect_identical(
        built$loop_manager_list$cooling,
        "DeST Two Pipe Cooling Availability Manager List"
    )
    expect_identical(
        built$loop_manager_list$heating,
        "DeST Two Pipe Heating Availability Manager List"
    )

    conv__commit_outputs(ep, built$objects)
    for (role in c("cooling", "heating")) {
        label <- if (role == "cooling") "Cooling" else "Heating"
        name <- paste("DeST Two Pipe", label, "Availability")
        sched_obj <- ep$object(name)
        fields <- sched_obj$to_table()$value
        expect_equal(
            destep_test_expand_compact(fields),
            as.double(phases[[role]])
        )
        expect_match(
            paste(sched_obj$comment(), collapse = "\n"),
            "Derived from source two-pipe water",
            fixed = TRUE
        )
        manager <- ep$object(paste(name, "Manager"))
        expect_identical(unname(unlist(manager$value("schedule_name"))), name)
        mgr_list <- ep$object(paste(name, "Manager List"))
        expect_identical(
            unname(unlist(mgr_list$value("availability_manager_1_name"))),
            paste(name, "Manager")
        )
    }

    # Deferred mode (compile = FALSE) emits unexpanded record fragments that
    # compile and commit identically to eager mode.
    ep_def <- eplusr::empty_idf("9.1")
    built_def <- hvac__two_pipe_availability(
        ep_def,
        list(list(system_id = 1L, water_phase = phases)),
        compile = FALSE
    )
    expect_true(built_def$active)
    expect_null(built_def$objects)
    expect_true(is.list(built_def$records) && length(built_def$records) == 2L)
    expect_true(conv__is_record_bundle(built_def$records[[1L]]))
    conv__commit_outputs(ep_def, conv__result(records = built_def$records))
    expect_identical(ep_def$to_table(), ep$to_table())
    expect_identical(
        eplusr::get_priv_env(ep_def)$idf_env()$object$comment,
        eplusr::get_priv_env(ep)$idf_env()$object$comment
    )
})
