# Helper constructing a minimal in-memory EPW source database for audit tests.
audit_test__epw_db <- function() {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        con,
        "ENVIRONMENT",
        data.frame(
            CITY_ID = 1L,
            CITY_NAME = "Audit City",
            PROVINCE = "Audit Province",
            COUNTRY = "Audit Country",
            LATITUDE = 30,
            LONGITUDE = 120,
            ELEVATION = 10,
            PROPERTY = 12000L
        )
    )
    DBI::dbWriteTable(
        con,
        "CLIMATE_DATA",
        data.frame(
            ID = rep(1L, 8760L),
            HOUR = 0:8759,
            DRY_BULB_T = rep(20, 8760L),
            DAMP = rep(7.5, 8760L),
            HORI_TOTAL_RAD = rep(0, 8760L),
            HORI_SCATTER_RAD = rep(0, 8760L),
            T_GROUND = rep(15, 8760L),
            T_SKY = rep(260, 8760L),
            WS = c(NA_real_, rep(2, 8759L)),
            WD = rep(1L, 8760L),
            B = rep(101325, 8760L)
        )
    )
    con
}

test_that("destep_audit() validates targets and returns defensive copies", {
    expect_error(destep_audit(NULL), class = "destep_invalid_audit_target")
    expect_error(destep_audit(NULL), class = "destep_error")
    expect_error(destep_audit(list()), class = "destep_invalid_audit_target")
    expect_error(
        destep_audit(eplusr::empty_idf("23.1")),
        class = "destep_invalid_audit_target"
    )
    expect_error(
        epw__build_audit(NULL),
        class = "destep_invalid_audit_target"
    )
    expect_error(
        summary.destep_audit(structure(list(), class = "destep_audit")),
        class = "destep_invalid_audit_target"
    )

    # Synthetic IDF carrying a typed audit with populated data.tables at
    # top-level and nested positions.
    raw_vent <- data.table::data.table(
        ID = c(1L, 2L),
        NAME = c("V1", "V2"),
        OF_BUILDING = c(1L, 1L),
        ROOM_ID = c(10L, 11L),
        ROOM_NAME = c("Room A", NA_character_),
        RELA_ROOM_ID = c(0L, 99L),
        OUTSIDE_NAME = c("Outside", NA_character_),
        RELA_ROOM_NAME = c(NA_character_, NA_character_),
        VENT_SCHEDULE_ID = c(5L, 6L),
        VENT_SET_MAX = c(NA_integer_, NA_integer_),
        VENT_TYPE = c(0L, 0L),
        START_POINT_ID = c(100L, 101L),
        END_POINT_ID = c(102L, 103L),
        EXT_PROPERTY = c(0L, 0L),
        SCHEDULE_NAME = c("Sched A", NA_character_),
        MAX_SCHEDULE_NAME = c(NA_character_, NA_character_),
        IS_OUTDOOR_RELATION = c(TRUE, FALSE),
        IS_INTERZONE_RELATION = c(FALSE, FALSE),
        RELATION_KIND = c("outdoor", NA_character_),
        IS_AC_ROOM = c(1L, NA_integer_),
        ROOM_VOLUME = c(50, NA_real_),
        MIN_ACH_MIN = c(NA_real_, NA_real_),
        MAX_ACH_MAX = c(NA_real_, NA_real_),
        INCREMENT_SCHEDULE_NAME = c(NA_character_, NA_character_),
        INCREMENT_AIR_CHANGES_PER_HOUR = c(NA_real_, NA_real_),
        HEATING_SCHEDULE_NAME = c(NA_character_, NA_character_),
        COOLING_SCHEDULE_NAME = c(NA_character_, NA_character_),
        SKIP_REASON = c(NA_character_, "ROOM_ID does not reference ROOM"),
        CAN_CONVERT = c(TRUE, FALSE),
        RANGE_CONTROL_CONVERTED = c(TRUE, TRUE),
        DENSITY_BASIS = c("outdoor", "outdoor"),
        ENERGYPLUS_CLASS = c("ZoneVentilation:DesignFlowRate", NA_character_),
        RANGE_CONTROL_METHOD = c("fixed_schedule", "fixed_schedule"),
        RANGE_CONTROL_FIDELITY = c("source_schedule", "source_schedule"),
        HVAC_AVAILABILITY_GATED = c(FALSE, FALSE),
        VARIANT_VENT_ENABLED = c(TRUE, TRUE),
        VARIANT_VENT_SELECTION = c("saved_option", "saved_option"),
        AIR_CHANGES_PER_HOUR = c(1, 1),
        ENERGYPLUS_NAME = c("Room A Vent", "Unconverted Vent"),
        RANGE_ENERGYPLUS_NAME = c("Room A Vent Supp", "Unconverted Vent Supp")
    )

    idf <- eplusr::empty_idf("23.1")
    built <- conv__build_idf_audit(
        options = destep_opts(),
        versions = list(
            generation = "23.1.0",
            target = "23.1.0",
            transition = "none"
        ),
        ventilation = raw_vent,
        hvac = list(
            requested = "auto",
            resolved = "ideal_loads",
            source = list(
                state = "none",
                components = data.table::data.table(table = "AC_SYS", rows = 0L)
            ),
            audit = NULL
        )
    )
    attr(idf, "destep_audit") <- built

    a1 <- destep_audit(idf)
    expect_s3_class(a1, c("destep_idf_audit", "destep_audit"))

    # Mutating returned data.tables in place must never corrupt stored audit.
    data.table::set(a1$ventilation, 1L, "status", "corrupted")
    data.table::set(a1$hvac$source$components, 1L, "rows", 999L)
    a1$versions$target <- "0.0.0"

    a2 <- destep_audit(idf)
    expect_identical(a2$ventilation$status, c("converted", "skipped"))
    expect_identical(a2$hvac$source$components$rows, 0L)
    expect_identical(a2$versions$target, "23.1.0")
})

test_that("conv__build_idf_audit() enforces curated ventilation, deduplication, and typed empty slots", {
    raw_vent <- data.table::data.table(
        ID = c(1L, 2L),
        NAME = c("V1", "V2"),
        OF_BUILDING = c(1L, 1L),
        ROOM_ID = c(10L, 11L),
        ROOM_NAME = c("Room A", NA_character_),
        RELA_ROOM_ID = c(0L, 99L),
        OUTSIDE_NAME = c("Outside", NA_character_),
        RELA_ROOM_NAME = c(NA_character_, NA_character_),
        VENT_SCHEDULE_ID = c(5L, 6L),
        VENT_SET_MAX = c(NA_integer_, NA_integer_),
        VENT_TYPE = c(0L, 1L),
        START_POINT_ID = c(100L, 101L),
        END_POINT_ID = c(102L, 103L),
        EXT_PROPERTY = c(0L, 0L),
        SCHEDULE_NAME = c("Sched A", NA_character_),
        MAX_SCHEDULE_NAME = c(NA_character_, "Sched Max"),
        IS_OUTDOOR_RELATION = c(TRUE, FALSE),
        IS_INTERZONE_RELATION = c(FALSE, FALSE),
        RELATION_KIND = c("outdoor", NA_character_),
        IS_AC_ROOM = c(1L, 0L),
        ROOM_VOLUME = c(50, 60),
        MIN_ACH_MIN = c(NA_real_, 0.5),
        MAX_ACH_MAX = c(NA_real_, 2.0),
        INCREMENT_SCHEDULE_NAME = c(NA_character_, NA_character_),
        INCREMENT_AIR_CHANGES_PER_HOUR = c(NA_real_, 1.5),
        HEATING_SCHEDULE_NAME = c(NA_character_, NA_character_),
        COOLING_SCHEDULE_NAME = c(NA_character_, NA_character_),
        SKIP_REASON = c(NA_character_, "ROOM_ID does not reference ROOM"),
        CAN_CONVERT = c(TRUE, FALSE),
        RANGE_CONTROL_CONVERTED = c(TRUE, FALSE),
        DENSITY_BASIS = c("outdoor", "outdoor"),
        ENERGYPLUS_CLASS = c("ZoneVentilation:DesignFlowRate", NA_character_),
        RANGE_CONTROL_METHOD = c(
            "fixed_schedule",
            "documented_outdoor_temperature_band"
        ),
        RANGE_CONTROL_FIDELITY = c(
            "source_schedule",
            "documented_rule_not_solver_equivalent"
        ),
        HVAC_AVAILABILITY_GATED = c(FALSE, FALSE),
        VARIANT_VENT_ENABLED = c(TRUE, TRUE),
        VARIANT_VENT_SELECTION = c("saved_option", "saved_option"),
        AIR_CHANGES_PER_HOUR = c(1, 1),
        ENERGYPLUS_NAME = c("Room A Vent", "Skipped Vent"),
        RANGE_ENERGYPLUS_NAME = c("Room A Vent Supp", "Skipped Vent Supp")
    )

    state_ctrl_raw <- list(
        ventilation_density = "outdoor",
        occupant_sensible = "nominal",
        ventilation_control = "outdoor_band",
        people = list(),
        ventilation = list(),
        ems_provenance = ems__empty_provenance(),
        source_results_consumed = FALSE,
        prediction_site_policy = "EnergyPlus_location_policy",
        limitations = "People moisture remains nominal"
    )

    empty_audit <- conv__build_idf_audit(
        options = destep_opts(),
        versions = list(
            generation = "23.1.0",
            target = "23.1.0",
            transition = "none"
        ),
        state_controls = state_ctrl_raw
    )
    pop_audit <- conv__build_idf_audit(
        options = destep_opts(),
        versions = list(
            generation = "23.1.0",
            target = "23.1.0",
            transition = "none"
        ),
        state_controls = state_ctrl_raw,
        ventilation = raw_vent
    )

    # Deduplication: no top-level preset/effective, no option/EMS dupes in state_controls.
    expect_false("effective" %in% names(empty_audit))
    expect_false("preset" %in% names(empty_audit))
    expect_false(any(
        c(
            "ventilation_density",
            "occupant_sensible",
            "ventilation_control",
            "ems_provenance"
        ) %in%
            names(empty_audit$state_controls)
    ))
    expect_named(
        empty_audit$state_controls,
        c(
            "people",
            "ventilation",
            "thermostat_tolerance",
            "source_results_consumed",
            "prediction_site_policy",
            "limitations"
        )
    )

    # Curated ventilation columns: strict snake_case, zero raw SQL working cols.
    expected_vent_cols <- c(
        "relation_id",
        "room_id",
        "room_name",
        "relation_kind",
        "vent_type",
        "status",
        "skip_reason",
        "energyplus_class",
        "energyplus_name",
        "schedule_name",
        "max_schedule_name",
        "air_changes_per_hour",
        "density_basis",
        "range_control_method",
        "range_control_fidelity",
        "range_control_converted",
        "variant_vent_enabled",
        "variant_vent_selection",
        "increment_ach"
    )
    expect_identical(names(pop_audit$ventilation), expected_vent_cols)
    expect_identical(names(empty_audit$ventilation), expected_vent_cols)
    expect_equal(nrow(empty_audit$ventilation), 0L)
    expect_identical(pop_audit$ventilation$status, c("converted", "skipped"))
    expect_identical(
        pop_audit$ventilation$energyplus_name,
        c("Room A Vent", NA_character_)
    )
    leaked_sql_cols <- c(
        "START_POINT_ID",
        "END_POINT_ID",
        "EXT_PROPERTY",
        "CAN_CONVERT",
        "OF_BUILDING",
        "IS_OUTDOOR_RELATION",
        "IS_INTERZONE_RELATION",
        "OUTSIDE_NAME",
        "RELA_ROOM_NAME",
        "DENSITY_BASIS"
    )
    expect_false(any(leaked_sql_cols %in% names(pop_audit$ventilation)))

    # Every table slot is a typed 0-row data.table (never NULL or 0-column).
    table_slots <- list(
        ems = empty_audit$ems,
        window_bindings = empty_audit$window_bindings,
        surface_boundaries = empty_audit$surface_boundaries,
        surface_geometry = empty_audit$surface_geometry,
        hvac_terminals = empty_audit$hvac$terminals,
        hvac_water = empty_audit$hvac$water,
        windows = empty_audit$windows,
        opening_schedules = empty_audit$opening_schedules,
        ventilation = empty_audit$ventilation,
        interzone_mixing = empty_audit$interzone_mixing,
        temperature_conflicts = empty_audit$schedules$temperature_conflicts,
        solar_bindings = empty_audit$solar$bindings,
        solar_receivers = empty_audit$solar$receivers
    )
    for (slot_name in names(table_slots)) {
        tbl <- table_slots[[slot_name]]
        expect_s3_class(tbl, "data.table")
        expect_equal(nrow(tbl), 0L, info = slot_name)
        expect_gt(ncol(tbl), 0L, label = slot_name)
    }

    # Non-table collection slots never degrade to NULL.
    expect_identical(empty_audit$hvac$air_treatment, list())
    expect_identical(empty_audit$hvac$effective_options, list())
    expect_identical(empty_audit$schedules$files, character())
    expect_identical(empty_audit$storey_expansion$mode, "group")
    expect_s3_class(empty_audit$storey_expansion$storeys, "data.table")
    expect_equal(nrow(empty_audit$storey_expansion$storeys), 0L)

    # Solar always carries all 5 keys; unevaluated distribution uses typed NAs.
    expect_named(
        empty_audit$solar,
        c("bindings", "receivers", "target", "distribution", "limits")
    )
    expect_identical(empty_audit$solar$distribution$requested, NA_character_)
    expect_identical(empty_audit$solar$distribution$effective, NA_character_)
    expect_identical(empty_audit$solar$distribution$selection, NA_character_)
    expect_identical(empty_audit$solar$distribution$n_solar_zones, NA_integer_)
    expect_identical(
        empty_audit$solar$distribution$n_nonconvex_zones,
        NA_integer_
    )
    expect_true(nzchar(empty_audit$solar$target))
    expect_gt(length(empty_audit$solar$limits), 0L)

    # Surface geometry column casing is strictly snake_case (output_id).
    expect_true("output_id" %in% names(empty_audit$surface_geometry))
    expect_false("OUTPUT_ID" %in% names(empty_audit$surface_geometry))

    # Print and summary methods are compact and return expected objects.
    printed <- capture.output(res <- print(pop_audit))
    expect_identical(res, pop_audit)
    expect_lte(length(printed), 15L)
    expect_true(any(grepl("<destep_idf_audit>", printed, fixed = TRUE)))
    expect_true(any(grepl(
        "2 relations (1 converted, 1 skipped)",
        printed,
        fixed = TRUE
    )))

    s <- summary(pop_audit)
    expect_s3_class(s, "summary_destep_audit")
    expect_identical(s$type, "idf")
    expect_identical(s$counts[["ventilation_total"]], 2L)
    expect_identical(s$counts[["ventilation_converted"]], 1L)
    expect_identical(s$counts[["ventilation_skipped"]], 1L)
    expect_true(s$flags[["has_skipped_ventilation"]])
    sum_printed <- capture.output(s_res <- print(s))
    expect_identical(s_res, s)
    expect_lte(length(sum_printed), 10L)
    expect_true(any(grepl(
        "<summary_destep_audit (idf)>",
        sum_printed,
        fixed = TRUE
    )))

    # conv__mode_comments() works directly on destep_idf_audit without top-level effective.
    comments <- conv__mode_comments(pop_audit)
    expect_true(any(grepl("storey_multiplier=group", comments, fixed = TRUE)))
    expect_true(any(grepl("surface_convection=dest", comments, fixed = TRUE)))
    expect_true(any(grepl(
        "destep EMS purposes: none generated",
        comments,
        fixed = TRUE
    )))
})

test_that("to_epw() produces typed destep_epw_audit with compact print/summary and defensive copy", {
    con <- audit_test__epw_db()
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    epw <- to_epw(con)
    audit <- destep_audit(epw)
    expect_s3_class(audit, c("destep_epw_audit", "destep_audit"))
    expect_identical(audit$wind_speed_filled_hours, 1L)

    # Mutating returned audit does not corrupt stored EPW audit.
    audit$wind_speed_filled_hours <- 999L
    expect_identical(destep_audit(epw)$wind_speed_filled_hours, 1L)

    printed <- capture.output(res <- print(destep_audit(epw)))
    expect_s3_class(res, "destep_epw_audit")
    expect_lte(length(printed), 10L)
    expect_true(any(grepl("<destep_epw_audit>", printed, fixed = TRUE)))
    expect_true(any(grepl("WS=1 h", printed, fixed = TRUE)))

    s <- summary(destep_audit(epw))
    expect_s3_class(s, "summary_destep_audit")
    expect_identical(s$type, "epw")
    expect_identical(s$counts[["hours"]], 8760L)
    expect_true(s$flags[["has_wind_repairs"]])
    sum_printed <- capture.output(print(s))
    expect_lte(length(sum_printed), 8L)
    expect_true(any(grepl(
        "<summary_destep_audit (epw)>",
        sum_printed,
        fixed = TRUE
    )))
})

test_that("real fixture conversions preserve invariant typed audit across windowed and windowless models", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    idf_win <- suppressWarnings(to_idf(src, "23.1"))
    aud_win <- destep_audit(idf_win)

    expect_s3_class(aud_win, c("destep_idf_audit", "destep_audit"))
    expect_named(
        aud_win$solar,
        c("bindings", "receivers", "target", "distribution", "limits")
    )
    expect_gt(nrow(aud_win$windows), 0L)
    expect_gt(nrow(aud_win$solar$bindings), 0L)
    expect_gt(nrow(aud_win$surface_geometry), 0L)
    expect_true("output_id" %in% names(aud_win$surface_geometry))
    expect_false("OUTPUT_ID" %in% names(aud_win$surface_geometry))
    expect_false(any(
        c("START_POINT_ID", "END_POINT_ID", "EXT_PROPERTY", "CAN_CONVERT") %in%
            names(aud_win$ventilation)
    ))

    # Defensive copy check on real conversion output.
    first_oid <- aud_win$surface_geometry$output_id[[1L]]
    data.table::set(aud_win$surface_geometry, 1L, "output_id", "MUTATED")
    data.table::set(aud_win$solar$bindings, 1L, "SOURCE_STATUS", "MUTATED")
    fresh <- destep_audit(idf_win)
    expect_identical(fresh$surface_geometry$output_id[[1L]], first_oid)
    expect_false(identical(fresh$solar$bindings$SOURCE_STATUS[[1L]], "MUTATED"))

    # Remove all windows and disable AC -> verify invariant schema on empty slots.
    DBI::dbExecute(src, "DELETE FROM WINDOW")
    DBI::dbExecute(src, "DELETE FROM ROOM_RELATION")
    DBI::dbExecute(src, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0")
    idf_empty <- suppressWarnings(to_idf(src, "23.1"))
    aud_empty <- destep_audit(idf_empty)

    expect_s3_class(aud_empty, c("destep_idf_audit", "destep_audit"))
    expect_identical(names(aud_empty), names(aud_win))
    expect_identical(names(aud_empty$solar), names(aud_win$solar))
    expect_identical(
        names(aud_empty$solar$bindings),
        names(aud_win$solar$bindings)
    )
    expect_identical(
        names(aud_empty$solar$receivers),
        names(aud_win$solar$receivers)
    )
    expect_identical(names(aud_empty$windows), names(aud_win$windows))
    expect_identical(names(aud_empty$ventilation), names(aud_win$ventilation))
    expect_identical(
        names(aud_empty$surface_geometry),
        names(aud_win$surface_geometry)
    )
    expect_equal(nrow(aud_empty$windows), 0L)
    expect_equal(nrow(aud_empty$ventilation), 0L)
    expect_equal(nrow(aud_empty$solar$bindings), 0L)
    expect_gt(ncol(aud_empty$windows), 0L)

    expect_named(
        aud_win$surface_geometry_repairs,
        c(
            "structural_holes",
            "omitted_slivers",
            "simplified_notches",
            "unclosed_source_rooms"
        )
    )
    expect_identical(
        names(aud_empty$surface_geometry_repairs$structural_holes),
        names(aud_win$surface_geometry_repairs$structural_holes)
    )

    # Compact print output even on a real multi-room building.
    out_lines <- capture.output(print(aud_win))
    expect_lte(length(out_lines), 15L)
})

test_that("audit__auxiliary_energy() and audit__heating_system() enforce Ticket 08 boundaries", {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    DBI::dbWriteTable(
        con,
        "ROOM",
        data.frame(
            ID = 1:2,
            NAME = c("Room A", "Room B"),
            OF_HEATING_PIPE = c(0L, 0L),
            RADIATOR_AREA = c(2, 2),
            RADIATOR_FLOW_SCHEDULE = c(0L, 0L),
            SET_FCU_MAX_COOL = c(70, 70),
            SET_FCU_MAX_HEAT = c(60, 60)
        )
    )
    DBI::dbWriteTable(
        con,
        "HEATING_SYSTEM",
        data.frame(
            HEATING_SYSTEM_ID = 21L,
            NAME = "Default Heating",
            TYPE = 0L,
            SUPPLY_T_SCHEDULE = 101L,
            RADIATOR_AREA_MODE = 0L
        )
    )
    DBI::dbWriteTable(
        con,
        "HEATING_PIPE",
        data.frame(HEATING_PIPE_ID = integer(), NAME = character())
    )
    DBI::dbWriteTable(
        con,
        "ENERGY_LIFT_ESCALATOR",
        data.frame(ID = 147746L, NAME = "Lift147746", SCHEDULE = 15L)
    )
    DBI::dbWriteTable(
        con,
        "ENERGY_PUMP_FAN",
        data.frame(ID = 24548L, NAME = "ToiletExaustFan24548", SCHEDULE = 4629L)
    )
    DBI::dbWriteTable(
        con,
        "ENERGY_PUMP_GROUP",
        data.frame(ID = 24547L, NAME = "FeedPump24547", SCHEDULE = 4606L)
    )

    aux <- audit__auxiliary_energy(con)
    expect_identical(
        aux$heat_balance_policy,
        "never_convert_to_internal_gains"
    )
    expect_identical(
        aux$records$source_table,
        c("ENERGY_LIFT_ESCALATOR", "ENERGY_PUMP_FAN", "ENERGY_PUMP_GROUP")
    )
    expect_true(all(aux$records$heat_balance_impact == "none"))
    expect_true(all(aux$records$status == "audited_not_converted"))

    # OF_HEATING_PIPE == 0 must trigger ZERO warnings even when HEATING_SYSTEM,
    # RADIATOR_AREA = 2, and SET_FCU_MAX_* are populated.
    expect_no_warning(
        heat_inert <- audit__heating_system(con, warn_unconverted = TRUE)
    )
    expect_identical(heat_inert$status, "inert_template_placeholder")
    expect_identical(heat_inert$active_heating_pipe_rooms, 0L)
    expect_equal(nrow(heat_inert$rooms), 0L)

    # Only ROOM.OF_HEATING_PIPE > 0 triggers destep_unconverted_heating_system.
    DBI::dbExecute(con, "UPDATE ROOM SET OF_HEATING_PIPE = 5 WHERE ID = 2")
    expect_warning(
        heat_active <- audit__heating_system(con, warn_unconverted = TRUE),
        class = "destep_unconverted_heating_system"
    )
    expect_identical(heat_active$status, "unconverted_active_heating")
    expect_identical(heat_active$active_heating_pipe_rooms, 1L)
    expect_identical(heat_active$rooms$room_id, 2L)
    expect_identical(heat_active$rooms$of_heating_pipe, 5L)

    # Typed slots survive conv__build_idf_audit() and defensive copying.
    idf <- eplusr::empty_idf("23.1")
    built <- conv__build_idf_audit(
        options = destep_opts(),
        versions = list(
            generation = "23.1.0",
            target = "23.1.0",
            transition = "none"
        ),
        auxiliary_energy = aux,
        heating_system = heat_active
    )
    attr(idf, "destep_audit") <- built
    a1 <- destep_audit(idf)
    data.table::set(a1$auxiliary_energy$records, 1L, "status", "corrupted")
    data.table::set(a1$heating_system$rooms, 1L, "status", "corrupted")
    a2 <- destep_audit(idf)
    expect_identical(
        a2$auxiliary_energy$records$status[[1L]],
        "audited_not_converted"
    )
    expect_identical(
        a2$heating_system$rooms$status[[1L]],
        "unconverted_active_heating"
    )
})

# Augment hvac_test__synthetic_dest() with minimal envelope/site metadata so
# to_idf() runs end-to-end without external fixtures for HVAC audit tests.
audit_test__physical_hvac_db <- function(
    supply_fan_power_kw = 0.6,
    return_fan_power_kw = 0.24
) {
    con <- hvac_test__synthetic_dest(
        ac_sys_type = 1L,
        n_rooms = 2L,
        supply_fan_power_kw = supply_fan_power_kw,
        return_fan_power_kw = return_fan_power_kw
    )
    DBI::dbWriteTable(
        con,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "AuditBldg")
    )
    DBI::dbWriteTable(
        con,
        "STOREY",
        data.frame(
            ID = 1L,
            NAME = "F1",
            MULTIPLE = 1L,
            HEIGHT = 3,
            NO = 0L,
            OF_BUILDING = 1L
        )
    )
    DBI::dbExecute(
        con,
        "ALTER TABLE ROOM ADD COLUMN OF_STOREY INTEGER DEFAULT 1"
    )
    DBI::dbExecute(con, "ALTER TABLE ROOM ADD COLUMN AREA REAL DEFAULT 33.333")
    DBI::dbExecute(
        con,
        "ALTER TABLE ROOM_GROUP ADD COLUMN NAME TEXT DEFAULT 'Grp1'"
    )
    DBI::dbExecute(
        con,
        "ALTER TABLE SCHEDULE_YEAR ADD COLUMN TYPE INTEGER DEFAULT 1"
    )
    DBI::dbWriteTable(
        con,
        "DIST_MODE",
        data.frame(DIST_MODE_ID = 1L, NAME = "DefaultDist", DIST_AIR = 0.5)
    )
    DBI::dbWriteTable(
        con,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1:2,
            NAME = c("RT1", "RT2"),
            FURNITURE_COEF = c(1, 1),
            O_MAXNUMBER = c(0, 0),
            O_MINNUMBER = c(0, 0),
            O_PER_AREA = c(0L, 0L),
            O_SCHEDULE = c(0L, 0L),
            O_DIST_MODE = c(1L, 1L),
            O_HEAT_PER_PERSON = c(0, 0),
            O_DAMP_PER_PERSON = c(0, 0),
            L_MAXPOWER = c(0, 0),
            L_MINPOWER = c(0, 0),
            L_PER_AREA = c(1L, 1L),
            L_SCHEDULE = c(0L, 0L),
            L_DIST_MODE = c(1L, 1L),
            L_HEAT_RATE = c(0.9, 0.9),
            E_MAXPOWER = c(0, 0),
            E_MINPOWER = c(0, 0),
            E_PER_AREA = c(1L, 1L),
            E_SCHEDULE = c(0L, 0L),
            E_DIST_MODE = c(1L, 1L),
            E_MAX_HUM = c(0, 0),
            E_MIN_HUM = c(0, 0),
            O_MIN_REQUIRE_FRESH_AIR = c(0, 0),
            AC_SCHEDULE_ID = c(1L, 1L),
            SET_T_MIN_SCHEDULE = c(2L, 2L),
            SET_T_MAX_SCHEDULE = c(3L, 3L),
            SET_RH_MIN_SCHEDULE = c(4L, 4L),
            SET_RH_MAX_SCHEDULE = c(5L, 5L)
        ),
        overwrite = TRUE
    )
    DBI::dbWriteTable(
        con,
        "ENVIRONMENT",
        data.frame(
            ENVIRONMENT_ID = 1L,
            NAME = "Env1",
            SOUTH_DIRECTION = 90,
            CITY_ID = 1L,
            CITY_NAME = "City",
            PROVINCE = "P",
            COUNTRY = "C",
            LATITUDE = 40,
            LONGITUDE = 116,
            ELEVATION = 50,
            PROPERTY = 12000L
        )
    )
    DBI::dbWriteTable(
        con,
        "SYS_CITY",
        data.frame(CITY_ID = 1L, CNAME = "City", T_MIN = -10, T_MAX = 35)
    )
    DBI::dbWriteTable(
        con,
        "GROUND_DATA",
        data.frame(ID = integer(), HOUR = integer(), T = numeric())
    )
    DBI::dbWriteTable(
        con,
        "DEFAULT_SETTING",
        data.frame(
            TABLE_NAME = character(),
            FIELD_NAME = character(),
            TYPE = integer(),
            KIND = integer(),
            LONG = integer()
        )
    )
    DBI::dbWriteTable(
        con,
        "SYS_MATERIAL",
        data.frame(
            MATERIAL_ID = 1:2,
            CNAME = c("Concrete", "Plaster"),
            CONDUCTIVITY = c(1.74, 0.87),
            DENSITY = c(2500, 1700),
            SPECIFIC_HEAT = c(920, 1050)
        )
    )
    DBI::dbWriteTable(
        con,
        "SYS_APP_MATERIAL",
        data.frame(
            APP_MATERIAL_ID = 1L,
            CNAME = "Glass",
            THICK = 6,
            CONDUCTIVITY = 0.9,
            DENSITY = 2500,
            SPECIFIC_HEAT = 840,
            GROUP_ID = 1L,
            EX_COEF = 0.02,
            RF_COEF = 1.526,
            EMISSIVITY = 0.84
        )
    )
    for (tbl in c(
        "SYS_OUTWALL",
        "SYS_INWALL",
        "SYS_ROOF",
        "SYS_GROUNDFLOOR",
        "SYS_MIDDLEFLOOR",
        "SYS_AIRFLOOR"
    )) {
        DBI::dbWriteTable(
            con,
            tbl,
            data.frame(STRUCT_ID = 1L, CNAME = paste0("C_", tbl))
        )
        DBI::dbWriteTable(
            con,
            paste0(tbl, "_MATERIAL"),
            data.frame(
                STRUCT_ID = c(1L, 1L),
                LAYER_NO = c(1L, 2L),
                LENGTH = c(200, 20),
                MATERIAL_ID = c(1L, 2L)
            )
        )
    }
    DBI::dbWriteTable(
        con,
        "SYS_DOOR",
        data.frame(
            DOOR_ID = integer(),
            CNAME = character(),
            MATERIAL_ID = integer(),
            GAP_LENGTH = numeric(),
            APP_FLAG = integer(),
            APP_ID = integer(),
            GLASS_RAT = numeric()
        )
    )
    DBI::dbWriteTable(
        con,
        "SYS_WINDOW",
        data.frame(
            WINDOW_ID = 1L,
            CNAME = "WinConst",
            CONDUCTIVITY = 2.8,
            SHADING_COEF = 0.7
        )
    )
    DBI::dbWriteTable(
        con,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = 1L,
            NAME = "WinType",
            LAYER_NUM = 2L,
            K = 2.8,
            SC = 0.7
        )
    )
    DBI::dbWriteTable(
        con,
        "POINT",
        data.frame(
            POINT_ID = 1:8,
            X = c(0, 5, 5, 0, 5, 10, 10, 5),
            Y = rep(0, 8),
            Z = c(0, 0, 3, 3, 0, 0, 3, 3)
        )
    )
    DBI::dbWriteTable(
        con,
        "LOOP_POINT",
        data.frame(
            LOOP_ID = c(rep(1L, 4L), rep(2L, 4L)),
            POINT = 1:8,
            POINT_NO = c(0:3, 0:3),
            OF_GEOMETRY = c(rep(1L, 4L), rep(2L, 4L))
        )
    )
    DBI::dbWriteTable(
        con,
        "GEOMETRY",
        data.frame(GEOMETRY_ID = 1:2, BOUNDARY_LOOP_ID = 1:2)
    )
    DBI::dbWriteTable(
        con,
        "PLANE",
        data.frame(PLANE_ID = 1:2, GEOMETRY = 1:2)
    )
    DBI::dbWriteTable(
        con,
        "SURFACE",
        data.frame(
            SURFACE_ID = 1:4,
            NAME = c("Z1_South", "Out_Z1_South", "Z2_South", "Out_Z2_South"),
            TYPE = c(0L, 1L, 0L, 1L),
            OF_ROOM = c(1L, 0L, 2L, 0L),
            AZIMUTH = c(0, 180, 0, 180),
            TILT = c(90, 90, 90, 90),
            ABSORB_COEF = rep(0.7, 4),
            BLACKNESS = rep(0.9, 4),
            VENTILATION_COEF = c(8.7, 23.3, 8.7, 23.3),
            GEOMETRY = rep(0L, 4),
            OF_SHADING = rep(0L, 4)
        )
    )
    DBI::dbWriteTable(
        con,
        "MAIN_ENCLOSURE",
        data.frame(
            ID = 1:2,
            KIND = c(1L, 1L),
            SIDE1 = c(1L, 3L),
            SIDE2 = c(2L, 4L),
            MIDDLE_PLANE = 1:2,
            CONSTRUCTION = c(1L, 1L)
        )
    )
    DBI::dbWriteTable(
        con,
        "WINDOW",
        data.frame(
            ID = integer(),
            NAME = character(),
            TYPE = integer(),
            WINDOW_CONSTRUCTION = integer(),
            OF_ENCLOSURE = integer(),
            SIDE1 = integer(),
            SIDE2 = integer(),
            MIDDLE_PLANE = integer(),
            SC = numeric(),
            SHADINGID = integer()
        )
    )
    DBI::dbWriteTable(
        con,
        "DOOR",
        data.frame(
            ID = integer(),
            NAME = character(),
            DOOR_CONSTRUCTION = integer(),
            OF_ENCLOSURE = integer(),
            SIDE1 = integer(),
            SIDE2 = integer(),
            MIDDLE_PLANE = integer()
        )
    )
    DBI::dbWriteTable(
        con,
        "SHADING",
        data.frame(
            ID = integer(),
            NAME = character(),
            TAO = numeric(),
            ROU = numeric(),
            LIB_SHADING_ID = integer()
        )
    )
    DBI::dbWriteTable(
        con,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 0L, NAME = "Outside")
    )
    DBI::dbWriteTable(
        con,
        "GROUND",
        data.frame(GROUND_ID = 0L, NAME = "Ground")
    )
    con
}

test_that("to_idf() records source_ahu_fan_power and user_override origins in destep_audit()", {
    con <- audit_test__physical_hvac_db(
        supply_fan_power_kw = 0.6,
        return_fan_power_kw = 0.24
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    source_fan_fields <- c(
        "supply_fan_delta_pressure_pa",
        "supply_fan_motor_efficiency",
        "supply_fan_motor_in_air_fraction",
        paste0("supply_fan_power_coefficient_", seq_len(5L)),
        "return_fan_delta_pressure_pa",
        "return_fan_motor_efficiency",
        "return_fan_motor_in_air_fraction",
        paste0("return_fan_power_coefficient_", seq_len(5L))
    )

    idf_default <- suppressWarnings(to_idf(
        con,
        "23.1",
        options = destep_opts(hvac = "physical")
    ))
    expect_true(idf_default$is_valid("final"))
    eff_default <- destep_audit(idf_default)$hvac$effective_options[[1L]]
    expect_identical(
        unname(eff_default$origins[source_fan_fields]),
        rep("source_ahu_fan_power", length(source_fan_fields))
    )
    expect_identical(
        unname(eff_default$origins[c(
            "supply_fan_total_efficiency",
            "return_fan_total_efficiency"
        )]),
        rep("target_representation_default", 2L)
    )

    idf_override <- suppressWarnings(to_idf(
        con,
        "23.1",
        options = destep_opts(
            hvac = "physical",
            hvac_options = destep_hvac_opts(supply_fan_delta_pressure_pa = 900)
        )
    ))
    expect_true(idf_override$is_valid("final"))
    eff_override <- destep_audit(idf_override)$hvac$effective_options[[1L]]
    expect_equal(eff_override$options$supply_fan_delta_pressure_pa, 900)
    expect_identical(
        unname(eff_override$origins[["supply_fan_delta_pressure_pa"]]),
        "user_override"
    )
    untouched_fields <- setdiff(
        source_fan_fields,
        "supply_fan_delta_pressure_pa"
    )
    expect_identical(
        unname(eff_override$origins[untouched_fields]),
        rep("source_ahu_fan_power", length(untouched_fields))
    )
})
