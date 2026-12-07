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
