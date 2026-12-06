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
        NULL,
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
            list(people = people_objs, state_controls = res),
            attach_table = FALSE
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
        conv__conversion_options(destep_opts()),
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
