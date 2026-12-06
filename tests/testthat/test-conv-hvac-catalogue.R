test_that("HVAC catalogue duct length units are converted to SI", {
    expect_equal(hvac__length_mm_to_m(c(0, 500, 1000)), c(0, 0.5, 1))
})

test_that("hvac__read_source_equipment resolves synthetic model and catalogue tables", {
    model <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    equipment <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    on.exit(DBI::dbDisconnect(equipment), add = TRUE)

    DBI::dbWriteTable(
        model,
        "AC_SYS",
        data.frame(
            AC_SYS_ID = 1L,
            NAME = "Sys 1",
            AC_SYS_TYPE = 0L,
            FRESH_AIR_TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        model,
        "AHU",
        data.frame(
            AHU_ID = 10L,
            NAME = "AHU 1",
            OF_AC_SYS = 1L,
            COOLING_COIL = 14L,
            COIL_NUM = 1L,
            FAN = 3600,
            AHURES = 20L
        )
    )
    DBI::dbWriteTable(
        model,
        "DUCTNET",
        data.frame(
            ID = 20L,
            AHUType = 1L,
            RunMode = 0L,
            Constant_P_Point_value = 250,
            Filter_P = 100,
            Filter_G = 3600,
            Coil_P = 120,
            Coil_G = 3600,
            Reheater_P = 0,
            Reheater_G = 0,
            SprayRoom_P = 0,
            SprayRoom_G = 0,
            RecoverHeat_P = 0,
            RecoverHeat_G = 0,
            S_Muffler_Ksai = 0.5,
            S_Muffler_Number = 1L,
            S_Elbow_Ksai = 0.2,
            S_Elbow_Number = 2L,
            R_Muffler_Ksai = 0.5,
            R_Muffler_Number = 1L,
            R_Elbow_Ksai = 0.2,
            R_Elbow_Number = 1L,
            F_Muffler_Ksai = 0,
            F_Muffler_Number = 0L,
            F_Elbow_Ksai = 0,
            F_Elbow_Number = 0L,
            E_Muffler_Ksai = 0,
            E_Muffler_Number = 0L,
            E_Elbow_Ksai = 0,
            E_Elbow_Number = 0L,
            S_FAN = 30L,
            R_FAN = 0L,
            F_FAN = 0L,
            E_FAN = 0L,
            Fresh_Duct_H = 500,
            Fresh_Duct_W = 1000,
            Fresh_Duct_L = 2000,
            Exhaust_Duct_H = 400,
            Exhaust_Duct_W = 800,
            Exhaust_Duct_L = 1500
        )
    )
    DBI::dbWriteTable(
        model,
        "FAN",
        data.frame(
            ID = 30L,
            FLOWRATE = 3600,
            PRESSURE = 600,
            EFFICIENCY = 0.7,
            CURVE_PF = 101L,
            CURVE_EF = 102L
        )
    )
    curve_df <- data.frame(
        LIB_CURVE_ID = c(101L, 102L),
        TYPE = c(1L, 2L),
        NAME = c("PF", "EF"),
        COUNT = c(3L, 3L)
    )
    for (col in LETTERS[1:12]) {
        curve_df[[col]] <- c(1.0, 0.5)
    }
    DBI::dbWriteTable(model, "LIB_CURVE", curve_df)

    DBI::dbWriteTable(
        equipment,
        "_Coil_Cooling",
        data.frame(
            DevID = 14L,
            ProductID = 14L,
            ProductName = "Coil-14",
            RowNum = 6L,
            Load = 50,
            Air_volume = 3600,
            Fd = 2.5,
            Fy = 0.8,
            Fw = 0.02,
            Ep2_a = 1,
            Ep2_b = 0.1,
            Ep2_c = 0.01,
            Ks_a = 1.1,
            Ks_b = 0.2,
            Ks_c = 0.3,
            Ks_d = 0.4,
            Ks_e = 0.5
        )
    )
    esp_df <- data.frame(
        DevID = 14L,
        a = 0.8,
        b = 2.5,
        c = 0.02,
        d = 6L,
        e = 1.1,
        f = 0.4,
        g = 0.2,
        h = 0.5,
        i = 0.3
    )
    names(esp_df) <- c(
        "DevID",
        "Facing area (m^2)",
        "Transfer area per row (m^2)",
        "Pipe section area (m^2)",
        "Number of rows",
        "Coef A",
        "Coef B",
        "Coef m",
        "Coef n",
        "Coef p"
    )
    DBI::dbWriteTable(equipment, "Esp1CCoil", esp_df)

    res <- hvac__read_source_equipment(model, equipment)
    expect_equal(nrow(res$systems), 1L)
    expect_equal(res$systems$ahu_rated_air_flow_m3_s, 1)
    expect_true(res$systems$cooling_coil_air_flow_matches)
    expect_equal(res$networks$fresh_duct_height_m, 0.5)
    expect_equal(res$networks$fresh_duct_width_m, 1)
    expect_equal(res$networks$exhaust_duct_length_m, 1.5)
    expect_equal(res$fans$rated_flow_m3_s, 1)
    expect_equal(res$cooling_coils$rated_capacity_w, 50000)
    expect_true(res$cooling_coils$specific_parameters_match)

    expect_error(
        hvac__read_source_equipment("not_a_conn", equipment),
        class = "destep_invalid_hvac_source_connection"
    )
    expect_error(
        hvac__read_source_equipment(model, "not_a_conn"),
        class = "destep_invalid_hvac_equipment_connection"
    )
})

test_that("real DeST HVAC equipment relations are resolved", {
    skip_on_cran()

    model_path <- destep_test_fixture_file(
        "example.accdb",
        "DESTEP_TEST_HVAC_ACCDB"
    )
    equipment_path <- destep_test_fixture_file(
        "devlib.accdb",
        "DESTEP_TEST_EQUIPMENT_ACCDB"
    )
    if (!file.exists(model_path) || !file.exists(equipment_path)) {
        skip(paste(
            "Real DeST HVAC fixtures are not available.",
            "Set DESTEP_TEST_HVAC_ACCDB and DESTEP_TEST_EQUIPMENT_ACCDB."
        ))
    }

    # Read only the source tables required by the relation resolver.
    model <- read_dest(
        model_path,
        tables = c("AC_SYS", "AHU", "DUCTNET", "FAN", "LIB_CURVE")
    )
    on.exit(DBI::dbDisconnect(model), add = TRUE)
    equipment <- read_dest(
        equipment_path,
        tables = c("_Coil_Cooling", "Esp1CCoil")
    )
    on.exit(DBI::dbDisconnect(equipment), add = TRUE)

    result <- hvac__read_source_equipment(model, equipment)
    expect_true(all(vapply(result, data.table::is.data.table, logical(1))))

    expect_equal(nrow(result$systems), 3L)
    expect_true(all(result$systems$ac_system_type == 3L))
    expect_equal(length(unique(result$systems$ahu_id)), 3L)
    expect_equal(length(unique(result$systems$duct_network_id)), 3L)
    expect_setequal(result$systems$ahu_id, c(17675L, 17677L, 17679L))
    expect_setequal(
        result$systems$duct_network_id,
        c(24039L, 24040L, 24041L)
    )

    expect_equal(nrow(result$fan_links), 12L)
    expect_equal(
        nrow(result$fan_links[resolution_status == "model_record"]),
        6L
    )
    expect_equal(
        nrow(result$fan_links[resolution_status == "automatic"]),
        6L
    )
    expect_equal(nrow(result$fans), 6L)
    expect_true(all(result$fans$rated_flow_m3_s == 10000 / 3600))
    expect_true(all(result$fans$pressure_rise_pa == 700))
    expect_equal(
        result$fans$rated_efficiency,
        rep(0.7, 6L),
        tolerance = 1e-7
    )
    expect_true(all(result$fans$pressure_curve_id == 101L))
    expect_true(all(result$fans$efficiency_curve_id == 102L))

    expect_setequal(result$curves$curve_id, c(101L, 102L))
    expect_true(all(result$curves$coefficient_count == 3L))
    expect_equal(
        result$curves[curve_id == 101L, coefficient_a],
        1.6252,
        tolerance = 1e-6
    )
    expect_equal(
        result$curves[curve_id == 102L, coefficient_a],
        0.40089,
        tolerance = 1e-6
    )

    expect_equal(nrow(result$cooling_coils), 1L)
    expect_equal(result$cooling_coils$cooling_coil_id, 14L)
    expect_equal(result$cooling_coils$product_name, "JW20-4")
    expect_equal(result$cooling_coils$row_count, 6L)
    expect_equal(
        result$cooling_coils$rated_capacity_w,
        93800,
        tolerance = 0.01
    )
    expect_equal(
        result$cooling_coils$rated_air_flow_m3_s,
        11380 / 3600,
        tolerance = 1e-8
    )
    expect_true(result$cooling_coils$specific_parameters_match)

    expect_true(all(result$systems$ahu_rated_air_flow_m3_h == 11380))
    expect_true(all(result$systems$cooling_coil_air_flow_matches))
    expect_false(any(
        result$systems$ahu_rated_air_flow_m3_h %in% result$fans$fan_id
    ))

    # The same real model remains useful as source evidence while its type-3
    # systems must be rejected by the EnergyPlus conversion entry point.
    complete_model <- read_dest(model_path)
    on.exit(DBI::dbDisconnect(complete_model), add = TRUE)
    inventory <- hvac__source_inventory(complete_model)
    expect_equal(inventory$components[TABLE == "FAN", ROW_COUNT], 6L)
    expect_equal(inventory$components[TABLE == "CHILLER", ROW_COUNT], 0L)
    expect_error(
        to_idf(complete_model, "9.0.1"),
        regexp = paste0(
            "supports AC_SYS_TYPE values 0 and 1 only: ",
            "17674 \\(NAME=2-1, AC_SYS_TYPE=3\\)"
        ),
        class = "destep_unsupported_hvac_system_type"
    )

    # Removing only the room references leaves type-3 library records in the
    # source; those unowned records must not force an HVAC representation.
    DBI::dbExecute(
        complete_model,
        "UPDATE ROOM_GROUP SET OF_AC_SYS = 0 WHERE OF_AC_SYS > 0"
    )
    detached <- hvac__source_inventory(complete_model)
    expect_equal(nrow(detached$systems), 0L)
    expect_identical(detached$state, "load_only")
    expect_invisible(hvac__assert_supported_system_types(
        complete_model,
        detached
    ))
})

test_that("real type-0 and type-1 models can omit unreferenced duct networks", {
    skip_on_cran()

    equipment_path <- Sys.getenv("DESTEP_TEST_EQUIPMENT_ACCDB", unset = "")
    type0_path <- Sys.getenv("DESTEP_TEST_HVAC_TYPE0_ACCDB", unset = "")
    type1_path <- Sys.getenv("DESTEP_TEST_HVAC_TYPE1_ACCDB", unset = "")
    if (!all(file.exists(c(equipment_path, type0_path, type1_path)))) {
        skip(
            "Real type-0/type-1 DeST models and equipment library are required."
        )
    }

    equipment <- read_dest(
        equipment_path,
        tables = c("_Coil_Cooling", "Esp1CCoil")
    )
    on.exit(DBI::dbDisconnect(equipment), add = TRUE)

    # The selected AHUs point to product 10 but leave DUCTNET, FAN, and
    # LIB_CURVE empty. These tables are valid when their records are unused.
    for (entry in list(
        list(path = type0_path, type = 0L),
        list(path = type1_path, type = 1L)
    )) {
        model <- read_dest(
            entry$path,
            tables = c("AC_SYS", "AHU", "DUCTNET", "FAN", "LIB_CURVE")
        )
        result <- hvac__read_source_equipment(model, equipment)
        DBI::dbExecute(
            model,
            paste(
                "INSERT INTO AC_SYS",
                "(AC_SYS_ID, NAME, AC_SYS_TYPE, FRESH_AIR_TYPE)",
                "VALUES (999999, 'Unused template', 3, 1)"
            )
        )
        DBI::dbExecute(
            model,
            paste(
                "INSERT INTO AC_SYS",
                "(AC_SYS_ID, NAME, AC_SYS_TYPE, FRESH_AIR_TYPE)",
                "VALUES (999999, 'Unused duplicate', 3, 1)"
            )
        )
        filtered <- hvac__read_source_equipment(
            model,
            equipment,
            system_ids = result$systems$ac_system_id
        )
        expect_equal(nrow(filtered$systems), 1L)
        expect_identical(
            filtered$systems$ac_system_id,
            result$systems$ac_system_id
        )
        expect_error(
            hvac__read_source_equipment(model, equipment, system_ids = 999998L),
            class = "destep_unresolved_hvac_system_relation"
        )
        DBI::dbDisconnect(model)

        complete_model <- read_dest(entry$path)
        inventory <- hvac__source_inventory(complete_model)
        source <- hvac__multizone_airside_source(
            complete_model,
            inventory$systems$AC_SYS_ID[[1L]]
        )
        expect_identical(source$system$source_reheat_type[[1L]], 0L)
        expect_error(
            suppressWarnings(to_idf(complete_model, "9.0.1")),
            regexp = "9.1.0 or newer"
        )
        DBI::dbDisconnect(complete_model)
        expect_identical(inventory$state, "system_defined")
        expect_equal(
            sum(inventory$rooms$SOURCE_HVAC_STATE == "system_reference"),
            2L
        )
        expect_identical(inventory$systems$AC_SYS_TYPE, entry$type)
        expect_identical(
            inventory$systems$COOLING_COIL_STATE,
            "selected_unverified"
        )
        expect_true(all(
            inventory$components[SOURCE_ROLE == "model_component", ROW_COUNT] ==
                0L
        ))
        expect_true(all(
            inventory$components[SOURCE_ROLE == "catalogue", ROW_COUNT] > 0L
        ))

        expect_equal(nrow(result$systems), 1L)
        expect_identical(result$systems$ac_system_type, entry$type)
        expect_identical(result$systems$cooling_coil_id, 10L)
        expect_equal(result$systems$ahu_rated_air_flow_m3_s, 4598 / 3600)
        expect_true(result$systems$cooling_coil_air_flow_matches)
        expect_equal(nrow(result$networks), 0L)
        expect_equal(nrow(result$fan_links), 0L)
        expect_equal(nrow(result$fans), 0L)
        expect_equal(nrow(result$curves), 0L)
        expect_identical(result$cooling_coils$cooling_coil_id, 10L)
        expect_true(result$cooling_coils$specific_parameters_match)
    }
})
