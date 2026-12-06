test_that("ems__compile_records and ems__build_objects compile all EMS classes across IDDs", {
    specs <- list(
        `EnergyManagementSystem:Program` = list(
            name = "Prog_1",
            lines = c("SET A = 1", "SET B = 2", "SET C = A + B", "SET D = C")
        ),
        `EnergyManagementSystem:Program` = list(
            name = "Prog_Empty",
            lines = character()
        ),
        `EnergyManagementSystem:Sensor` = list(
            name = "Sens_1",
            output_variable_or_output_meter_index_key_name = "Zone1",
            output_variable_or_output_meter_name = "Zone Air Temperature"
        ),
        `EnergyManagementSystem:InternalVariable` = list(
            name = "IV_1",
            internal_data_index_key_name = "Zone1",
            internal_data_type = "Zone Floor Area"
        ),
        `EnergyManagementSystem:Actuator` = list(
            name = "Act_1",
            actuated_component_unique_name = "Equip_1",
            actuated_component_type = "OtherEquipment",
            actuated_component_control_type = "Power Level"
        ),
        `EnergyManagementSystem:GlobalVariable` = list(
            variables = c("G1", "G2", "G3", "G4", "G5")
        ),
        `EnergyManagementSystem:ProgramCallingManager` = list(
            name = "Mgr_1",
            energyplus_model_calling_point = "BeginNewEnvironment",
            programs = c("Prog_1", "Prog_Empty")
        ),
        `EnergyManagementSystem:OutputVariable` = list(
            name = "Out_1",
            ems_variable_name = "G1",
            type_of_data_in_variable = "Averaged",
            update_frequency = "ZoneTimestep",
            ems_program_or_subroutine_name = NULL,
            units = "m3/s"
        ),
        `Schedule:Constant` = list(
            name = "Sch_1",
            schedule_type_limits_name = NULL,
            hourly_value = 61
        ),
        OtherEquipment = list(
            name = "Equip_1",
            fuel_type = "None",
            zone_name = "Zone1",
            schedule_name = "Sch_1",
            design_level_calculation_method = "Watts/Area",
            power_per_floor_area = 12.5,
            fraction_latent = 1,
            fraction_radiant = 0,
            fraction_lost = 0,
            end_use_subcategory = "Test"
        )
    )

    records <- ems__compile_records(specs)
    expect_s3_class(records, "data.table")
    expect_identical(names(records), c("id", "class", "index", "value"))
    expect_identical(unique(records$id), 1:10)

    # Verify single-pass compilation works identically across 9.0.1 through 26.2.0.
    for (ver in c("9.0.1", "9.1.0", "23.1.0", "26.2.0")) {
        ep <- suppressMessages(eplusr::empty_idf(ver))
        out <- ems__build_objects(NULL, ep, specs)
        conv__commit_outputs(ep, out)

        expect_equal(nrow(out$object), 10L)
        progs <- ep$to_table(
            class = "EnergyManagementSystem:Program",
            string_value = TRUE
        )
        expect_true(all(
            c("SET A = 1", "SET B = 2", "SET C = A + B", "SET D = C") %in%
                progs$value
        ))
        gv <- ep$to_table(
            class = "EnergyManagementSystem:GlobalVariable",
            string_value = TRUE
        )
        expect_identical(gv$value, c("G1", "G2", "G3", "G4", "G5"))
        mgr <- ep$to_table(
            class = "EnergyManagementSystem:ProgramCallingManager",
            string_value = TRUE
        )
        expect_identical(
            mgr$value,
            c("Mgr_1", "BeginNewEnvironment", "Prog_1", "Prog_Empty")
        )
        ov <- ep$to_table(
            class = "EnergyManagementSystem:OutputVariable",
            wide = TRUE,
            string_value = TRUE
        )
        expect_identical(ov$Units, "m3/s")
        expect_true(is.na(ov[["EMS Program or Subroutine Name"]]))
        oe <- ep$to_table(class = "OtherEquipment", string_value = TRUE)
        expect_identical(oe[index == 3L, value], "Zone1")
        expect_identical(oe[index == 7L, value], "12.5")
        expect_identical(oe[index == 13L, value], "Test")
    }
})

test_that("ems__compile_records handles class_order, NULLs, empty input, and errors", {
    empty <- ems__compile_records(list(NULL, NULL))
    expect_equal(nrow(empty), 0L)
    expect_identical(names(empty), c("id", "class", "index", "value"))
    expect_null(ems__build_objects(NULL, eplusr::empty_idf("23.1"), list()))

    specs <- list(
        `EnergyManagementSystem:Program` = list(
            name = "P1",
            lines = "SET X = 1"
        ),
        NULL,
        `EnergyManagementSystem:Sensor` = list(
            name = "S1",
            output_variable_or_output_meter_index_key_name = "Z1",
            output_variable_or_output_meter_name = "Zone Air Temperature"
        ),
        `EnergyManagementSystem:Program` = list(
            name = "P2",
            lines = "SET Y = 2"
        )
    )
    recs <- ems__compile_records(
        specs,
        class_order = c(
            "EnergyManagementSystem:Sensor",
            "EnergyManagementSystem:Program"
        )
    )
    expect_identical(
        recs[index == 1L, value],
        c("S1", "P1", "P2")
    )

    expect_error(ems__compile_records(list(list(name = "X"))), "named list")
    expect_error(
        ems__compile_records(list(UnknownClass = list(name = "X"))),
        "Unsupported EMS object class"
    )
    expect_error(
        ems__compile_records(list(
            `EnergyManagementSystem:GlobalVariable` = list(
                variables = character()
            )
        )),
        "non-empty character"
    )
    expect_error(
        ems__compile_records(list(
            OtherEquipment = list(name = "OE", bogus_field = 1)
        )),
        "Unsupported OtherEquipment field"
    )
})

test_that("ems__substitute_prefix and provenance helpers behave deterministically", {
    expect_identical(
        ems__substitute_prefix("DeST_P1", c("SET P_A = P_B", "P_C")),
        c("SET DeST_P1_A = DeST_P1_B", "DeST_P1_C")
    )
    empty <- ems__empty_provenance()
    expect_equal(nrow(empty), 0L)
    expect_identical(
        names(empty),
        c("program", "purpose", "requirement", "zone_name", "object_name")
    )
    expect_identical(ems__combine_provenance(NULL, empty), empty)
    expect_error(
        ems__combine_provenance(data.table::data.table(program = "P1")),
        "missing required column"
    )
})
