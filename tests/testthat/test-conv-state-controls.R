# Multiple People in one room share feedback, while a second room retains its
# own state even when the source nominal activity level is shared.
test_that("state_controls__apply returns pure conv__result without mutating model", {
    ep <- eplusr::empty_idf("26.2")
    ep$add(
        Zone = list(name = "A"),
        Zone = list(name = "B"),
        `Schedule:Constant` = list(name = "One", hourly_value = 1)
    )
    facts <- list(
        people = data.table::data.table(
            zone_name = c("A", "A", "B"),
            people_name = c("A Minimum", "A Scheduled", "B People"),
            activity_schedule_name = c(
                "DeST_People_Feedback_1_Activity",
                "DeST_People_Feedback_1_Activity",
                "DeST_People_Feedback_2_Activity"
            ),
            activity_level = rep(61, 3L),
            sensible_heat_fraction = rep(1, 3L),
            temperature_feedback = rep(TRUE, 3L)
        ),
        hvac = "ideal_loads"
    )
    before_classes <- ep$class_name()
    res <- state_controls__apply(
        ep,
        destep_opts(occupant_sensible = "temperature_feedback"),
        facts
    )

    # Pure builder: must not mutate ep before conv__commit_outputs().
    expect_true(conv__is_result(res))
    expect_identical(ep$class_name(), before_classes)
    expect_false(is.null(res$objects))

    audit <- res$audit
    expect_length(audit$people, 2L)
    expect_identical(
        audit$people[[1L]]$schedule,
        "DeST_People_Feedback_1_Activity"
    )
    expect_identical(
        audit$people[[2L]]$schedule,
        "DeST_People_Feedback_2_Activity"
    )
    expect_false(audit$source_results_consumed)

    # Commit upfront-bound People together with state-control EMS in one batch.
    people_objs <- conv__add(
        ep,
        "People" := list(
            name = c("A Minimum", "A Scheduled", "B People"),
            `Zone or ZoneList or Space or SpaceList Name` = c("A", "A", "B"),
            number_of_people_schedule_name = "One",
            number_of_people_calculation_method = "People",
            number_of_people = c(1, 2, 3),
            fraction_radiant = 0.4,
            sensible_heat_fraction = 1,
            activity_level_schedule_name = c(
                "DeST_People_Feedback_1_Activity",
                "DeST_People_Feedback_1_Activity",
                "DeST_People_Feedback_2_Activity"
            )
        )
    )
    conv__commit_outputs(
        ep,
        conv__combine_outputs(
            list(people = people_objs, state_controls = res)
        )
    )

    actual <- ep$to_table(class = "People", wide = TRUE, string_value = TRUE)
    expect_identical(
        actual[["Activity Level Schedule Name"]][[1L]],
        actual[["Activity Level Schedule Name"]][[2L]]
    )
    expect_false(identical(
        actual[["Activity Level Schedule Name"]][[1L]],
        actual[["Activity Level Schedule Name"]][[3L]]
    ))
    expect_false("OtherEquipment" %in% ep$class_name())
    expect_false("ElectricEquipment" %in% ep$class_name())
    programs <- ep$to_table(class = "EnergyManagementSystem:Program")$value
    expect_true(any(grepl("IF TimeStepNum == 1", programs, fixed = TRUE)))
    expect_true(any(grepl("5.536", programs, fixed = TRUE)))
    ems <- conv__mode_audit(
        destep_opts(),
        ems_provenance = audit$ems_provenance
    )$ems
    expect_equal(nrow(ems), 6L)
    expect_true(all(ems$purpose == "people_sensible_temperature_feedback"))
    expect_true(all(ems$requirement == "selected_target_state_approximation"))
})

test_that("state_controls__apply returns empty objects when no controls are active", {
    ep <- eplusr::empty_idf("23.1")
    res <- state_controls__apply(
        ep,
        destep_opts(),
        list(hvac = "ideal_loads")
    )
    expect_true(conv__is_result(res))
    expect_null(res$objects)
    expect_length(res$audit$people, 0L)
    expect_length(res$audit$ventilation, 0L)
    expect_equal(nrow(res$audit$ems_provenance), 0L)
})

test_that("state_controls__apply compiles people and ventilation prediction in one batch", {
    ep <- suppressMessages(eplusr::empty_idf("26.2"))
    facts <- list(
        zones = data.table::data.table(
            zone_name = c("A", "B"),
            volume = c(100, 150)
        ),
        people = data.table::data.table(
            zone_name = c("A", "A", "B"),
            people_name = c("A Min", "A Sch", "B Ppl"),
            activity_schedule_name = c(
                "DeST_People_Feedback_1_Activity",
                "DeST_People_Feedback_1_Activity",
                "DeST_People_Feedback_2_Activity"
            ),
            activity_level = c(61, 61, 61),
            sensible_heat_fraction = c(1, 1, 1),
            temperature_feedback = c(TRUE, TRUE, TRUE)
        ),
        ventilation = data.table::data.table(
            role = c("base", "range_supplement"),
            zone_name = c("A", "A"),
            object_name = c("A BaseVent", "A SuppVent"),
            schedule_name = c("AlwaysOn", "VentBound"),
            design_flow_rate_calculation_method = c(
                "AirChanges/Hour",
                "AirChanges/Hour"
            ),
            air_changes_per_hour = c(0.5, 2.5)
        ),
        ideal_loads = data.table::data.table(
            zone_name = "A",
            availability_schedule = "HvacAvail"
        ),
        thermostats = data.table::data.table(
            zone_name = "A",
            heating_schedule = "HeatSP",
            cooling_schedule = "CoolSP"
        ),
        location = list(elevation = 50),
        hvac = "ideal_loads"
    )
    opts <- destep_opts(
        ventilation_density = "standard",
        occupant_sensible = "temperature_feedback",
        ventilation_control = "target_prediction"
    )

    seen_warn <- NULL
    res <- withCallingHandlers(
        state_controls__apply(ep, opts, facts),
        destep_warning = function(w) {
            seen_warn <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(seen_warn, "destep_approximate_ventilation_control")
    expect_s3_class(seen_warn, "destep_warning")
    expect_true(conv__is_result(res))
    expect_length(res$audit$people, 2L)
    expect_length(res$audit$ventilation, 1L)
    expect_equal(nrow(res$audit$ems_provenance), 10L)

    conv__commit_outputs(ep, res)
    expect_true("EnergyManagementSystem:OutputVariable" %in% ep$class_name())
    ov <- ep$to_table(
        class = "EnergyManagementSystem:OutputVariable",
        wide = TRUE,
        string_value = TRUE
    )
    expect_identical(ov$Units, "m3/s")
    expect_true(is.na(ov[["EMS Program or Subroutine Name"]]))
    expect_equal(
        length(ep$object_name("Schedule:Constant", simplify = TRUE)),
        2L
    )
})

test_that("state_controls__apply() emits structured destep_error classes for invalid facts and prerequisites", {
    ep <- eplusr::empty_idf(26.1)
    opts <- destep_opts(
        ventilation_density = "standard",
        ventilation_control = "target_prediction"
    )

    err_facts <- tryCatch(
        state_controls__apply(ep, opts, facts = NULL),
        destep_error = identity
    )
    expect_s3_class(err_facts, "destep_invalid_argument")
    expect_s3_class(err_facts, "destep_error")

    err_hvac <- tryCatch(
        state_controls__apply(ep, opts, facts = list(hvac = "physical")),
        destep_error = identity
    )
    expect_s3_class(err_hvac, "destep_unsupported_state_control")
    expect_s3_class(err_hvac, "destep_error")
    expect_match(conditionMessage(err_hvac), "ideal_loads")
})

test_that("state_controls__people consumes people_records$activity_schedule_name directly and validates contract", {
    # Reordered / custom schedule names from upstream must be honored directly
    # without independently re-deriving sequential indices.
    reordered <- data.table::data.table(
        zone_name = c("B", "A", "A"),
        people_name = c("B People", "A Min", "A Sch"),
        activity_schedule_name = c(
            "DeST_People_Feedback_5_Activity",
            "Custom_RoomA_Feedback",
            "Custom_RoomA_Feedback"
        ),
        activity_level = c(75, 61, 61),
        sensible_heat_fraction = c(1, 1, 1),
        temperature_feedback = c(TRUE, TRUE, TRUE)
    )
    res <- state_controls__people(reordered)
    expect_length(res$registers, 2L)
    expect_identical(
        res$registers[[1L]]$schedule,
        "DeST_People_Feedback_5_Activity"
    )
    expect_identical(res$registers[[1L]]$zone, "B")
    expect_identical(res$registers[[2L]]$schedule, "Custom_RoomA_Feedback")
    expect_identical(res$registers[[2L]]$zone, "A")
    expect_true(all(
        c("DeST_People_Feedback_5_Activity", "Custom_RoomA_Feedback") %in%
            res$records$value
    ))
    # Default-shaped schedule name keeps its matching prefix, while custom names
    # receive a clean unique EMS identifier prefix.
    expect_true("DeST_People_Feedback_5_Init" %in% res$ems_provenance$program)
    expect_true("DeST_People_Feedback_1_Init" %in% res$ems_provenance$program)

    # Missing or blank activity_schedule_name must fail structurally.
    missing_sched <- data.table::copy(reordered)
    data.table::set(missing_sched, 1L, "activity_schedule_name", NA_character_)
    expect_error(
        state_controls__people(missing_sched),
        class = "destep_unsupported_state_control"
    )

    # Two rows sharing one activity_schedule_name with conflicting zone or level
    # must fail rather than silently dropping one binding.
    conflict_zone <- data.table::data.table(
        zone_name = c("A", "B"),
        people_name = c("A Ppl", "B Ppl"),
        activity_schedule_name = c("Shared_Act", "Shared_Act"),
        activity_level = c(61, 61),
        sensible_heat_fraction = c(1, 1),
        temperature_feedback = c(TRUE, TRUE)
    )
    expect_error(
        state_controls__people(conflict_zone),
        class = "destep_unsupported_state_control"
    )

    conflict_level <- data.table::data.table(
        zone_name = c("A", "A"),
        people_name = c("A Ppl 1", "A Ppl 2"),
        activity_schedule_name = c("Shared_Act", "Shared_Act"),
        activity_level = c(61, 80),
        sensible_heat_fraction = c(1, 1),
        temperature_feedback = c(TRUE, TRUE)
    )
    expect_error(
        state_controls__people(conflict_level),
        class = "destep_unsupported_state_control"
    )
})

test_that("state_controls__apply generates valid EMS for standalone, coupled ventilation, joint people feedback, and long zone names", {
    long_zone <- paste(rep("LongZone测试房间", 5L), collapse = "_")
    facts <- list(
        hvac = "ideal_loads",
        location = list(elevation = 43.5, standard_pressure = 100802),
        zones = data.table::data.table(
            zone_name = c("ZoneA", long_zone, "ZoneSkipped"),
            volume = c(100, 120, 80)
        ),
        ideal_loads = data.table::data.table(
            zone_name = c("ZoneA", long_zone, "ZoneSkipped"),
            object_name = c(
                "ZoneA Ideal Loads",
                paste(long_zone, "Ideal Loads"),
                "ZoneSkipped Ideal Loads"
            ),
            availability_schedule = c("Sch_AC", "Sch_AC", "Sch_AC")
        ),
        thermostats = data.table::data.table(
            zone_name = c("ZoneA", long_zone, "ZoneSkipped"),
            heating_schedule = rep("Sch_SetMin", 3L),
            cooling_schedule = rep("Sch_SetMax", 3L),
            control_name = c(
                "ZoneA Thermostat",
                paste(long_zone, "Thermostat"),
                "ZoneSkipped Thermostat"
            )
        ),
        thermostat_tolerance = data.table::data.table(
            room_id = c(1L, 2L, 3L),
            zone_name = c("ZoneA", long_zone, "ZoneSkipped"),
            ac_schedule = c("Sch_AC", "Sch_AC", "Sch_AC"),
            heating_schedule = rep("Sch_SetMin", 3L),
            cooling_schedule = rep("Sch_SetMax", 3L),
            ac_t_min_schedule = c("Sch_TolMin", "Sch_TolMin", "Sch_InvMin"),
            ac_t_max_schedule = c("Sch_TolMax", "Sch_TolMax", "Sch_InvMax"),
            tolerance_status = c("active", "active", "skipped_inverted"),
            tolerance_reason = c(NA_character_, NA_character_, "inverted")
        ),
        ventilation = data.table::data.table(
            role = c("base", "range_supplement", "base"),
            zone_name = c("ZoneA", "ZoneA", long_zone),
            object_name = c("ZoneA Base", "ZoneA Pred", "Long Base"),
            schedule_name = c("Sch_BaseVent", "Sch_TLower", "Sch_BaseVent"),
            design_flow_rate_calculation_method = c(
                "AirChanges/Hour",
                "AirChanges/Hour",
                "AirChanges/Hour"
            ),
            air_changes_per_hour = c(0.5, 5.0, 0.5)
        ),
        people = data.table::data.table(
            zone_name = "ZoneA",
            people_name = "ZoneA People",
            activity_schedule_name = "DeST_People_Feedback_1_Activity",
            activity_level = 61,
            sensible_heat_fraction = 1,
            temperature_feedback = TRUE
        )
    )

    # 1. Standalone dest_startup without ventilation_control
    ep_sa <- eplusr::empty_idf(26.1)
    opts_sa <- destep_opts(thermostat_tolerance = "dest_startup")
    res_sa <- state_controls__apply(
        ep_sa,
        opts_sa,
        facts = facts,
        compile = FALSE
    )
    expect_identical(
        res_sa$audit$thermostat_tolerance$status,
        c("active", "active", "skipped_inverted")
    )
    expect_identical(
        res_sa$audit$thermostat_tolerance$coupled_ventilation,
        c(FALSE, FALSE, FALSE)
    )
    expect_identical(nrow(res_sa$facts$ideal_loads_availability), 2L)

    # Verify IdealLoads heating/cooling availability patching helper (including
    # NULL sibling entries such as humidistat = NULL on models without humidity
    # control). Availability Schedule Name (index 2) must remain the source
    # AC_SCHEDULE so unconditioned DesignSpecification:OutdoorAir continues
    # flowing during AC_SCHEDULE == 1 standby, while Heating/Cooling Availability
    # (indices 16 and 17) are wired to DeST_AC_Startup_*_Avail.
    il_mock <- list(
        records = list(
            humidistat = NULL,
            ideal_loads = data.table::data.table(
                id = c(1L, 1L, 2L, 2L, 2L, 3L, 3L),
                class = "ZoneHVAC:IdealLoadsAirSystem",
                index = c(1L, 2L, 1L, 2L, 16L, 1L, 2L),
                value = c(
                    "ZoneA Ideal Loads",
                    "Sch_AC",
                    paste(long_zone, "Ideal Loads"),
                    "Sch_AC",
                    "Preexisting_Heat",
                    "ZoneSkipped Ideal Loads",
                    "Sch_AC"
                )
            ),
            sequential_fraction = NULL
        )
    )
    il_patched <- state_controls__patch_ideal_loads(
        il_mock,
        res_sa,
        ep = ep_sa
    )
    expect_null(il_patched$records$humidistat)
    rec_patched <- il_patched$records$ideal_loads
    expect_identical(
        rec_patched[index == 2L]$value,
        c("Sch_AC", "Sch_AC", "Sch_AC")
    )
    expect_identical(
        rec_patched[index == 16L][order(id)]$value,
        c("DeST_AC_Startup_1_Avail", "DeST_AC_Startup_2_Avail")
    )
    expect_identical(
        rec_patched[index == 17L][order(id)]$value,
        c("DeST_AC_Startup_1_Avail", "DeST_AC_Startup_2_Avail")
    )
    expect_identical(nrow(rec_patched[id == 3L & index %in% c(16L, 17L)]), 0L)

    # Verify IdealLoads patching also rewires expanded entry lists produced by
    # storey_expand__ideal_loads() and fails closed on missing targets.
    il_expanded_mock <- list(
        records = list(
            list(
                records = data.table::copy(il_mock$records$ideal_loads),
                comments = NULL
            )
        )
    )
    il_exp_patched <- state_controls__patch_ideal_loads(
        il_expanded_mock,
        res_sa,
        ep = ep_sa
    )
    rec_exp_patched <- il_exp_patched$records[[1L]]$records
    expect_identical(
        rec_exp_patched[index == 2L]$value,
        c("Sch_AC", "Sch_AC", "Sch_AC")
    )
    expect_identical(
        rec_exp_patched[index == 16L][order(id)]$value,
        c("DeST_AC_Startup_1_Avail", "DeST_AC_Startup_2_Avail")
    )
    expect_identical(
        rec_exp_patched[index == 17L][order(id)]$value,
        c("DeST_AC_Startup_1_Avail", "DeST_AC_Startup_2_Avail")
    )
    il_empty_mock <- list(
        records = list(
            list(
                records = il_mock$records$ideal_loads[0L],
                comments = NULL
            )
        )
    )
    expect_error(
        state_controls__patch_ideal_loads(il_empty_mock, res_sa, ep = ep_sa),
        class = "destep_unsupported_state_control"
    )

    # 2. Joint dest_startup + target_prediction + temperature_feedback
    ep_joint <- eplusr::empty_idf(26.1)
    opts_joint <- destep_opts(
        ventilation_density = "standard",
        ventilation_control = "target_prediction",
        occupant_sensible = "temperature_feedback",
        thermostat_tolerance = "dest_startup"
    )
    expect_warning(
        res_joint <- state_controls__apply(
            ep_joint,
            opts_joint,
            facts = facts,
            compile = FALSE
        ),
        class = "destep_approximate_ventilation_control"
    )
    expect_identical(
        res_joint$audit$thermostat_tolerance$coupled_ventilation,
        c(TRUE, FALSE, FALSE)
    )

    rec <- data.table::rbindlist(
        res_joint$records,
        use.names = TRUE,
        fill = TRUE
    )
    # Ensure placeholder substitution never corrupted DeST_Vent_Predict_1_* tokens
    expect_false(any(grepl("DESDeST_", rec$value, fixed = TRUE)))
    expect_false(any(grepl("TOL_", rec$value, fixed = TRUE)))
    expect_false(any(grepl("VENT_", rec$value, fixed = TRUE)))

    # Coupled ZoneA programs and shared P_AcOn latch exist
    prog_names <- rec[
        class == "EnergyManagementSystem:Program" & index == 1L
    ]$value
    expect_true("DeST_AC_Startup_1_Begin" %in% prog_names)
    expect_true("DeST_Vent_Predict_1_Begin" %in% prog_names)
    expect_true(any(grepl(
        "DeST_AC_Startup_1_AcOn > 0.5",
        rec$value,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "SET DeST_AC_Startup_1_AvailAct = DeST_AC_Startup_1_AcOn",
        rec$value,
        fixed = TRUE
    )))
    # EMS program names and object names stay valid ASCII <= 100 chars even for long non-ASCII zones
    expect_true(all(nchar(prog_names, type = "bytes") <= 100L))
    expect_true(anyDuplicated(prog_names) == 0L)
})

test_that("coupled target_prediction nighttime gate uses @MIN(P_Heat, TOL_AcMin) without altering globals, daytime, or non-tolerance paths", {
    facts <- list(
        hvac = "ideal_loads",
        location = list(elevation = 43.5, standard_pressure = 100802),
        zones = data.table::data.table(
            zone_name = c("ZonePlain", "ZoneCoupled"),
            volume = c(90, 110)
        ),
        ideal_loads = data.table::data.table(
            zone_name = c("ZonePlain", "ZoneCoupled"),
            object_name = c(
                "ZonePlain Ideal Loads",
                "ZoneCoupled Ideal Loads"
            ),
            availability_schedule = c("Sch_AC_Plain", "Sch_AC_Coupled")
        ),
        thermostats = data.table::data.table(
            zone_name = c("ZonePlain", "ZoneCoupled"),
            heating_schedule = c("Sch_SetMin_Plain", "Sch_SetMin_Coupled"),
            cooling_schedule = c("Sch_SetMax_Plain", "Sch_SetMax_Coupled"),
            control_name = c("ZonePlain Thermostat", "ZoneCoupled Thermostat")
        ),
        thermostat_tolerance = data.table::data.table(
            room_id = c(1L, 2L),
            zone_name = c("ZonePlain", "ZoneCoupled"),
            ac_schedule = c("Sch_AC_Plain", "Sch_AC_Coupled"),
            heating_schedule = c("Sch_SetMin_Plain", "Sch_SetMin_Coupled"),
            cooling_schedule = c("Sch_SetMax_Plain", "Sch_SetMax_Coupled"),
            ac_t_min_schedule = c("Sch_TolMin_Plain", "Sch_TolMin_Coupled"),
            ac_t_max_schedule = c("Sch_TolMax_Plain", "Sch_TolMax_Coupled"),
            tolerance_status = c("skipped_inverted", "active"),
            tolerance_reason = c("inverted", NA_character_)
        ),
        ventilation = data.table::data.table(
            role = c("base", "range_supplement", "base", "range_supplement"),
            zone_name = c(
                "ZonePlain",
                "ZonePlain",
                "ZoneCoupled",
                "ZoneCoupled"
            ),
            object_name = c(
                "ZonePlain Base",
                "ZonePlain Supp",
                "ZoneCoupled Base",
                "ZoneCoupled Supp"
            ),
            schedule_name = c(
                "Sch_Base",
                "Sch_Bound_Plain",
                "Sch_Base",
                "Sch_Bound_Coupled"
            ),
            design_flow_rate_calculation_method = rep("AirChanges/Hour", 4L),
            air_changes_per_hour = c(0.5, 4.0, 0.5, 4.0)
        )
    )

    ep_coupled <- suppressMessages(eplusr::empty_idf("26.1"))
    opts_coupled <- destep_opts(
        ventilation_density = "standard",
        ventilation_control = "target_prediction",
        thermostat_tolerance = "dest_startup"
    )
    expect_warning(
        res_coupled <- state_controls__apply(
            ep_coupled,
            opts_coupled,
            facts = facts,
            compile = TRUE
        ),
        class = "destep_approximate_ventilation_control"
    )
    conv__commit_outputs(ep_coupled, res_coupled)

    # Helper to extract ordered Erl program lines for a named EMS Program.
    program_lines <- function(idf, prog_name) {
        tab <- idf$to_table(class = "EnergyManagementSystem:Program")
        obj_id <- tab[index == 1L & value == prog_name]$id
        expect_length(obj_id, 1L)
        lines <- tab[id == obj_id & index >= 2L]
        lines[order(index)]$value
    }

    # ZoneCoupled is supplement #2 (DeST_Vent_Predict_2) and active tolerance #1
    # (DeST_AC_Startup_1), verifying distinct prefix substitution.
    coupled_begin <- program_lines(ep_coupled, "DeST_Vent_Predict_2_Begin")
    gate_idx <- match(
        "IF (DeST_Vent_Predict_2_Gate == 1) && (DeST_Vent_Predict_2_A > 0)",
        coupled_begin
    )
    expect_false(is.na(gate_idx))
    expect_identical(
        coupled_begin[gate_idx + 1:4],
        c(
            "SET DeST_Vent_Predict_2_NightMin = @MIN DeST_Vent_Predict_2_Heat DeST_AC_Startup_1_AcMin",
            "IF (DeST_Vent_Predict_2_Available <= 0.5) && (DeST_Vent_Predict_2_Tout >= DeST_Vent_Predict_2_NightMin)",
            "SET DeST_Vent_Predict_2_Flow = DeST_Vent_Predict_2_Limit",
            "ELSEIF DeST_Vent_Predict_2_Available > 0.5"
        )
    )
    expect_false(any(grepl(
        "DeST_Vent_Predict_2_Tout >= DeST_AC_Startup_1_AcMin",
        coupled_begin,
        fixed = TRUE
    )))

    # P_NightMin stays a program-local Erl variable (not a GlobalVariable or Init line).
    global_vals <- ep_coupled$to_table(
        class = "EnergyManagementSystem:GlobalVariable"
    )$value
    expect_false("DeST_Vent_Predict_2_NightMin" %in% global_vals)
    coupled_init <- program_lines(ep_coupled, "DeST_Vent_Predict_2_Init")
    expect_false(any(grepl("NightMin", coupled_init, fixed = TRUE)))

    # Daytime eligibility and TOL_AcOn latch logic remain unchanged.
    expect_true(
        "IF DeST_AC_Startup_1_AcOn == 0" %in% coupled_begin
    )
    expect_true(
        "SET DeST_Vent_Predict_2_Upper = DeST_AC_Startup_1_AcMax" %in%
            coupled_begin
    )
    expect_true(
        "ELSEIF (DeST_AC_Startup_1_AcOn == 0) && (DeST_Vent_Predict_2_Plo >= DeST_AC_Startup_1_AcMin) && (DeST_Vent_Predict_2_Plo >= DeST_Vent_Predict_2_Heat) && (DeST_Vent_Predict_2_Phi <= DeST_Vent_Predict_2_Upper)" %in%
            coupled_begin
    )
    tol_begin <- program_lines(ep_coupled, "DeST_AC_Startup_1_Begin")
    expect_identical(
        tol_begin,
        c(
            "IF DeST_Vent_Predict_2_Available <= 0.5",
            "SET DeST_AC_Startup_1_AcOn = 0",
            "ELSEIF (DeST_AC_Startup_1_AcOn == 0) && (DeST_Vent_Predict_2_Ready == 1) && (DeST_Vent_Predict_2_Count >= 3) && (DeST_Vent_Predict_2_A > 0)",
            "IF (DeST_Vent_Predict_2_Plo < DeST_AC_Startup_1_AcMin) || ((DeST_Vent_Predict_2_Flow <= 0) && (DeST_Vent_Predict_2_Plo > DeST_AC_Startup_1_AcMax))",
            "SET DeST_AC_Startup_1_AcOn = 1",
            "ENDIF",
            "ENDIF",
            "SET DeST_AC_Startup_1_AvailAct = DeST_AC_Startup_1_AcOn"
        )
    )

    # Zero unexpanded placeholders and valid <= 100-byte ASCII Erl identifiers.
    all_ems_vals <- ep_coupled$to_table()$value
    expect_false(any(grepl("\\bP_", all_ems_vals)))
    expect_false(any(grepl("TOL_", all_ems_vals, fixed = TRUE)))
    expect_false(any(grepl("VENT_", all_ems_vals, fixed = TRUE)))

    erl_ids <- unique(unlist(
        regmatches(
            all_ems_vals,
            gregexpr("DeST_[A-Za-z0-9_]+", all_ems_vals)
        ),
        use.names = FALSE
    ))
    expect_true("DeST_Vent_Predict_2_NightMin" %in% erl_ids)
    expect_true(all(grepl("^[A-Za-z0-9_]+$", erl_ids)))
    expect_true(all(nchar(erl_ids, type = "bytes") <= 100L))

    # Non-tolerance zone (has_tol = FALSE) keeps P_Tout >= P_Heat unchanged.
    plain_begin <- program_lines(ep_coupled, "DeST_Vent_Predict_1_Begin")
    expect_true(
        "IF (DeST_Vent_Predict_1_Available <= 0.5) && (DeST_Vent_Predict_1_Tout >= DeST_Vent_Predict_1_Heat)" %in%
            plain_begin
    )
    expect_false(any(grepl("NightMin", plain_begin, fixed = TRUE)))
    expect_false(any(grepl("DeST_AC_Startup_", plain_begin, fixed = TRUE)))

    # Standalone target_prediction with thermostat_tolerance = "none" stays unchanged.
    ep_notol <- suppressMessages(eplusr::empty_idf("26.1"))
    opts_notol <- destep_opts(
        ventilation_density = "standard",
        ventilation_control = "target_prediction",
        thermostat_tolerance = "none"
    )
    expect_warning(
        res_notol <- state_controls__apply(
            ep_notol,
            opts_notol,
            facts = facts,
            compile = TRUE
        ),
        class = "destep_approximate_ventilation_control"
    )
    conv__commit_outputs(ep_notol, res_notol)
    notol_begin <- program_lines(ep_notol, "DeST_Vent_Predict_2_Begin")
    expect_true(
        "IF (DeST_Vent_Predict_2_Available <= 0.5) && (DeST_Vent_Predict_2_Tout >= DeST_Vent_Predict_2_Heat)" %in%
            notol_begin
    )
    expect_false(any(grepl("NightMin", notol_begin, fixed = TRUE)))
})
