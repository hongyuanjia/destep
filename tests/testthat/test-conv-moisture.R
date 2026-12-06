test_that("moisture__objects emits equivalent EMS objects and provenance across versions", {
    source_dt <- data.table::data.table(
        NAME = c("Room1 People", "Room2 People", "Room3 Zero"),
        ROOM_NAME = c("Zone1", "Zone2", "Zone3"),
        SCHEDULE_NAME = c("Sch1", "Sch2", "Sch3"),
        METHOD = c("Watts/Area", "EquipmentLevel", "Watts/Area"),
        CALCULATION_BASIS = c(1L, 0L, 1L),
        MAX_HUM = c(0.36, 1.44, 0),
        MIN_HUM = c(0.036, 0, 0)
    )

    for (ver in c("9.1.0", "23.1.0", "26.2.0")) {
        ep <- suppressMessages(eplusr::empty_idf(ver))
        res <- moisture__objects(
            NULL,
            ep,
            source_dt,
            prefix_base = "DeST_People_Moist_",
            label = "People"
        )
        expect_true(conv__is_result(res))
        expect_false(is.null(res$objects))

        conv__commit_outputs(ep, res)
        oe <- ep$to_table(class = "OtherEquipment", string_value = TRUE)
        expect_identical(
            oe[index == 1L, value],
            c("Room1 People Moisture", "Room2 People Moisture")
        )
        expect_identical(oe[index == 3L, value], c("Zone1", "Zone2"))
        expect_equal(as.numeric(oe[id == 2L & index == 7L, value]), 250)
        expect_equal(as.numeric(oe[id == 3L & index == 6L, value]), 1000)
        expect_identical(
            oe[index == 13L, value],
            rep("DeST People Moisture", 2L)
        )

        # Only the per-area source emits a Zone Floor Area InternalVariable.
        iv <- ep$to_table(
            class = "EnergyManagementSystem:InternalVariable",
            wide = TRUE,
            string_value = TRUE
        )
        expect_equal(nrow(iv), 1L)
        expect_identical(iv$Name, "DeST_People_Moist_1_Area")

        prov <- res$audit$ems_provenance
        expect_equal(nrow(prov), 2L)
        expect_identical(
            prov$program,
            c("DeST_People_Moist_1_Control", "DeST_People_Moist_2_Control")
        )
        expect_identical(prov$purpose, rep("people_moisture", 2L))
        expect_identical(prov$requirement, rep("source_input", 2L))
        expect_identical(prov$zone_name, c("Zone1", "Zone2"))
    }
})

test_that("moisture__objects returns NULL for zero moisture and guards legacy 9.0.1", {
    zero_src <- data.table::data.table(
        NAME = "Room1 People",
        ROOM_NAME = "Zone1",
        SCHEDULE_NAME = "Sch1",
        METHOD = "EquipmentLevel",
        CALCULATION_BASIS = 0L,
        MAX_HUM = 0,
        MIN_HUM = 0
    )
    ep_901 <- suppressMessages(eplusr::empty_idf("9.0.1"))
    expect_null(moisture__objects(
        NULL,
        ep_901,
        zero_src,
        "DeST_People_Moist_",
        "People"
    ))

    nonzero_src <- data.table::copy(zero_src)
    data.table::set(nonzero_src, 1L, "MAX_HUM", 0.5)
    expect_error(
        moisture__objects(
            NULL,
            ep_901,
            nonzero_src,
            "DeST_People_Moist_",
            "People"
        ),
        "9.1.0 or newer"
    )
})
