test_that("hvac__option_spec is the single source of truth for HVAC option keys and defaults", {
    spec <- hvac__option_spec()
    expect_length(spec$forbidden, 17L)
    expect_length(spec$scalar_fields, 21L)
    expect_length(spec$vav_only_fields, 10L)
    expect_setequal(
        spec$vav_only_fields,
        c(
            paste0("supply_fan_power_coefficient_", seq_len(5L)),
            paste0("return_fan_power_coefficient_", seq_len(5L))
        )
    )
    expect_identical(spec$allocation_field, "zone_outdoor_air_flow_m3_s")
    expect_length(
        intersect(spec$forbidden, c(spec$scalar_fields, spec$allocation_field)),
        0L
    )
    expect_identical(
        setdiff(names(formals(destep_hvac_opts)), "..."),
        c(spec$scalar_fields, spec$allocation_field)
    )
    expect_identical(
        hvac__common_required_options(),
        setdiff(spec$scalar_fields, spec$vav_only_fields)
    )
    expect_true(
        "heating_coil_rated_air_water_convection_ratio" %in%
            hvac__common_required_options()
    )
    expect_true(
        "heating_coil_rated_air_water_convection_ratio" %in%
            hvac__required_options("multizone_cav")
    )
    expect_true(
        "heating_coil_rated_air_water_convection_ratio" %in%
            hvac__required_options("multizone_vav")
    )
    expect_false(any(
        spec$vav_only_fields %in% hvac__required_options("single_zone_cav")
    ))
    expect_false(any(
        spec$vav_only_fields %in% hvac__required_options("multizone_cav")
    ))
    expect_true(all(
        spec$vav_only_fields %in% hvac__required_options("multizone_vav")
    ))

    source <- list(system = data.table::data.table(ac_system_id = 1L))
    sz_defaults <- hvac__boundary_system_options(source, "single_zone_cav")
    cav_defaults <- hvac__boundary_system_options(source, "multizone_cav")
    vav_defaults <- hvac__boundary_system_options(source, "multizone_vav")
    expect_true(all(hvac__common_required_options() %in% names(sz_defaults)))
    expect_true(all(hvac__common_required_options() %in% names(cav_defaults)))
    expect_false(any(spec$vav_only_fields %in% names(sz_defaults)))
    expect_false(any(spec$vav_only_fields %in% names(cav_defaults)))
    expect_true(all(spec$scalar_fields %in% names(vav_defaults)))
    # Absent source AHU fan powers fall back to standard cubic VFD [0, 0, 0, 1, 0]
    # for both VAV supply and return fans.
    expect_equal(
        unname(unlist(vav_defaults[paste0(
            "supply_fan_power_coefficient_",
            seq_len(5L)
        )])),
        c(0, 0, 0, 1, 0)
    )
    expect_equal(
        unname(unlist(vav_defaults[paste0(
            "return_fan_power_coefficient_",
            seq_len(5L)
        )])),
        c(0, 0, 0, 1, 0)
    )
})

test_that("hvac__validate_option_overrides rejects forbidden keys, unknown keys, bad types, and out-of-range values", {
    expect_null(hvac__validate_option_overrides(NULL))
    expect_identical(hvac__validate_option_overrides(list()), list())

    spec <- hvac__option_spec()
    for (key in spec$forbidden) {
        err <- tryCatch(
            hvac__validate_option_overrides(stats::setNames(list(1), key)),
            destep_error = identity
        )
        expect_s3_class(err, "destep_conflicting_hvac_equipment_option")
        expect_s3_class(err, "destep_error")
    }

    # Forbidden key precedence over unknown keys ensures conflicting equipment
    # overrides always surface their structured error class.
    expect_error(
        hvac__validate_option_overrides(list(
            typo = 1,
            heating_coil_type = "Electric"
        )),
        class = "destep_conflicting_hvac_equipment_option"
    )

    invalid_overrides <- list(
        list(typo = 1),
        list(0.7),
        c(supply_fan_total_efficiency = 0.7),
        list(supply_fan_total_efficiency = 0),
        list(supply_fan_total_efficiency = 1.05),
        list(supply_fan_motor_in_air_fraction = -0.01),
        list(supply_fan_delta_pressure_pa = -1),
        list(heating_coil_rated_air_water_convection_ratio = 0),
        list(heating_coil_rated_air_water_convection_ratio = -0.2),
        list(supply_fan_power_coefficient_1 = "0.2"),
        list(supply_fan_power_coefficient_4 = Inf),
        list(return_fan_power_coefficient_2 = NA_real_),
        list(zone_outdoor_air_flow_m3_s = c(0.1)),
        list(zone_outdoor_air_flow_m3_s = c("1" = -0.1)),
        list(
            zone_outdoor_air_flow_m3_s = stats::setNames(numeric(), character())
        )
    )
    for (bad in invalid_overrides) {
        err <- tryCatch(
            hvac__validate_option_overrides(bad),
            destep_error = identity
        )
        expect_s3_class(err, "destep_invalid_options")
        expect_s3_class(err, "destep_error")
    }

    valid <- list(
        supply_fan_total_efficiency = 0.75,
        supply_fan_delta_pressure_pa = 0,
        supply_fan_motor_in_air_fraction = 0,
        supply_fan_power_coefficient_4 = 1,
        return_fan_power_coefficient_3 = -0.5,
        heating_coil_rated_air_water_convection_ratio = 0.8,
        zone_outdoor_air_flow_m3_s = c("10" = 0, "20" = 0.15)
    )
    expect_identical(hvac__validate_option_overrides(valid), valid)
})

test_that("hvac__validate_options enforces shared physical bounds across all paths", {
    source <- list(system = data.table::data.table(ac_system_id = 1L))
    for (path in c("single_zone_cav", "multizone_cav", "multizone_vav")) {
        eff <- hvac__boundary_system_options(source, path)
        expect_identical(hvac__validate_options(eff, path), eff)

        bad_eff <- eff
        bad_eff$supply_fan_total_efficiency <- 0
        expect_error(
            hvac__validate_options(bad_eff, path),
            class = "destep_invalid_options",
            info = path
        )

        bad_conv <- eff
        bad_conv$heating_coil_rated_air_water_convection_ratio <- 0
        expect_error(
            hvac__validate_options(bad_conv, path),
            class = "destep_invalid_options",
            info = path
        )
    }
})

test_that("destep_hvac_opts() builds, validates, and prints typed HVAC override objects", {
    empty <- destep_hvac_opts()
    expect_s3_class(empty, "destep_hvac_options")
    expect_length(empty, 0L)
    out_empty <- capture.output(res_empty <- print(empty))
    expect_identical(res_empty, empty)
    expect_match(out_empty[[1L]], "^<destep_hvac_options>$")
    expect_true(any(grepl("no overrides", out_empty, fixed = TRUE)))

    opts <- destep_hvac_opts(
        supply_fan_delta_pressure_pa = 800,
        heating_coil_rated_air_water_convection_ratio = 0.75,
        zone_outdoor_air_flow_m3_s = c("10" = 0.05, "20" = 0.1)
    )
    expect_s3_class(opts, "destep_hvac_options")
    expect_named(
        opts,
        c(
            "supply_fan_delta_pressure_pa",
            "heating_coil_rated_air_water_convection_ratio",
            "zone_outdoor_air_flow_m3_s"
        )
    )
    out_opts <- capture.output(res_opts <- print(opts))
    expect_identical(res_opts, opts)
    expect_true(any(grepl(
        "supply_fan_delta_pressure_pa: 800",
        out_opts,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "zone_outdoor_air_flow_m3_s: 10=0.05, 20=0.10",
        out_opts,
        fixed = TRUE
    )))

    # Unknown, unnamed, out-of-range, and forbidden keys fail fast.
    expect_error(
        destep_hvac_opts(0.7),
        class = "destep_invalid_options"
    )
    expect_error(
        destep_hvac_opts(unknown_knob = 1),
        class = "destep_invalid_options"
    )
    expect_error(
        destep_hvac_opts(supply_fan_total_efficiency = 0),
        class = "destep_invalid_options"
    )
    for (key in hvac__option_spec()$forbidden) {
        err <- tryCatch(
            do.call(destep_hvac_opts, stats::setNames(list(1), key)),
            destep_error = identity
        )
        expect_s3_class(err, "destep_conflicting_hvac_equipment_option")
        expect_s3_class(err, "destep_error")
    }
    expect_error(
        destep_hvac_opts(typo = 1, chiller_type = "Electric"),
        class = "destep_conflicting_hvac_equipment_option"
    )

    # CAV paths omit VAV-only supply/return fan_power_coefficient_* even when
    # overrides contain them (mixed-system case), and single_zone_cav omits OA.
    source <- list(system = data.table::data.table(ac_system_id = 1L))
    mixed_overrides <- destep_hvac_opts(
        supply_fan_delta_pressure_pa = 750,
        supply_fan_power_coefficient_1 = 0.15,
        return_fan_power_coefficient_1 = 0.25,
        zone_outdoor_air_flow_m3_s = c("1" = 0.1)
    )
    sz_eff <- hvac__boundary_system_options(
        source,
        "single_zone_cav",
        mixed_overrides
    )
    cav_eff <- hvac__boundary_system_options(
        source,
        "multizone_cav",
        mixed_overrides
    )
    vav_eff <- hvac__boundary_system_options(
        source,
        "multizone_vav",
        mixed_overrides
    )
    expect_equal(sz_eff$supply_fan_delta_pressure_pa, 750)
    expect_false("supply_fan_power_coefficient_1" %in% names(sz_eff))
    expect_false("return_fan_power_coefficient_1" %in% names(sz_eff))
    expect_false("zone_outdoor_air_flow_m3_s" %in% names(sz_eff))
    expect_false("supply_fan_power_coefficient_1" %in% names(cav_eff))
    expect_false("return_fan_power_coefficient_1" %in% names(cav_eff))
    expect_equal(cav_eff$zone_outdoor_air_flow_m3_s, c("1" = 0.1))
    expect_equal(vav_eff$supply_fan_power_coefficient_1, 0.15)
    expect_equal(vav_eff$return_fan_power_coefficient_1, 0.25)

    # Pre-validated destep_hvac_options objects skip redundant re-validation in
    # mid-pipeline boundary helpers, while raw lists are still validated.
    unvalidated_marker <- structure(
        list(supply_fan_delta_pressure_pa = 750),
        class = "destep_hvac_options"
    )
    expect_equal(
        hvac__boundary_system_options(
            source,
            "multizone_cav",
            unvalidated_marker
        )$supply_fan_delta_pressure_pa,
        750
    )
    expect_error(
        hvac__boundary_system_options(
            source,
            "multizone_cav",
            list(unknown_knob = 1)
        ),
        class = "destep_invalid_options"
    )
})

test_that("source AHU fan-power mapping handles fan powers independently with guards and user override precedence", {
    # 1. Both supply and return powers present with AHURES = 0 on VAV:
    #    exact pressure rise, motor_efficiency = 1, motor_in_air_fraction = 0,
    #    and constant part-load curve [1, 0, 0, 0, 0].
    vav_source <- list(
        system = data.table::data.table(
            ac_system_id = 1L,
            source_ahu_has_duct_network = FALSE,
            source_supply_fan_power_w = 500,
            source_return_fan_power_w = 200,
            maximum_supply_flow_m3_s = 1.0,
            return_air_capacity_m3_s = 0.8
        )
    )
    eff_vav <- hvac__boundary_system_options(vav_source, "multizone_vav")
    expect_equal(eff_vav$supply_fan_total_efficiency, 0.7)
    expect_equal(eff_vav$supply_fan_delta_pressure_pa, 500 * 0.7 / 1.0)
    expect_equal(eff_vav$supply_fan_motor_efficiency, 1)
    expect_equal(eff_vav$supply_fan_motor_in_air_fraction, 0)
    expect_equal(
        unname(unlist(eff_vav[paste0(
            "supply_fan_power_coefficient_",
            seq_len(5L)
        )])),
        c(1, 0, 0, 0, 0)
    )
    expect_equal(eff_vav$return_fan_total_efficiency, 0.7)
    expect_equal(eff_vav$return_fan_delta_pressure_pa, 200 * 0.7 / 0.8)
    expect_equal(eff_vav$return_fan_motor_efficiency, 1)
    expect_equal(eff_vav$return_fan_motor_in_air_fraction, 0)
    expect_equal(
        unname(unlist(eff_vav[paste0(
            "return_fan_power_coefficient_",
            seq_len(5L)
        )])),
        c(1, 0, 0, 0, 0)
    )

    # 2. User efficiency override recalculates mapped delta_pressure_pa so
    #    design fan power remains exact; overriding delta_pressure_pa wins.
    eff_override <- hvac__boundary_system_options(
        vav_source,
        "multizone_vav",
        destep_hvac_opts(
            supply_fan_total_efficiency = 0.6,
            return_fan_total_efficiency = 0.8,
            return_fan_delta_pressure_pa = 450,
            supply_fan_power_coefficient_1 = 0.25
        )
    )
    expect_equal(eff_override$supply_fan_total_efficiency, 0.6)
    expect_equal(eff_override$supply_fan_delta_pressure_pa, 500 * 0.6 / 1.0)
    expect_equal(eff_override$supply_fan_power_coefficient_1, 0.25)
    expect_equal(eff_override$supply_fan_power_coefficient_4, 0)
    expect_equal(eff_override$return_fan_total_efficiency, 0.8)
    expect_equal(eff_override$return_fan_delta_pressure_pa, 450)

    # 3. Zero return-fan power (0 W) maps cleanly to 0 Pa even at zero return flow.
    zero_ret_source <- list(
        system = data.table::data.table(
            ac_system_id = 1L,
            source_ahu_has_duct_network = FALSE,
            source_supply_fan_power_w = 240,
            source_return_fan_power_w = 0,
            maximum_supply_flow_m3_s = 0.5,
            return_air_capacity_m3_s = 0
        )
    )
    eff_zero <- hvac__boundary_system_options(zero_ret_source, "multizone_vav")
    expect_equal(eff_zero$supply_fan_delta_pressure_pa, 240 * 0.7 / 0.5)
    expect_equal(eff_zero$return_fan_delta_pressure_pa, 0)
    expect_equal(eff_zero$return_fan_motor_efficiency, 1)
    expect_equal(eff_zero$return_fan_motor_in_air_fraction, 0)
    expect_equal(eff_zero$return_fan_power_coefficient_1, 1)
    expect_equal(eff_zero$return_fan_power_coefficient_4, 0)

    # 4. 100% OA zero-return-flow guard: positive return power with 0 return flow
    #    falls back cleanly to target defaults without Inf/NaN while supply maps.
    oa100_source <- list(
        system = data.table::data.table(
            ac_system_id = 1L,
            source_ahu_has_duct_network = FALSE,
            source_supply_fan_power_w = 300,
            source_return_fan_power_w = 100,
            maximum_supply_flow_m3_s = 0.5,
            return_air_capacity_m3_s = 0
        )
    )
    eff_oa100 <- hvac__boundary_system_options(oa100_source, "multizone_vav")
    expect_equal(eff_oa100$supply_fan_delta_pressure_pa, 300 * 0.7 / 0.5)
    expect_equal(eff_oa100$supply_fan_motor_efficiency, 1)
    expect_equal(eff_oa100$supply_fan_motor_in_air_fraction, 0)
    expect_equal(eff_oa100$return_fan_delta_pressure_pa, 500)
    expect_equal(eff_oa100$return_fan_motor_efficiency, 0.9)
    expect_equal(eff_oa100$return_fan_motor_in_air_fraction, 1)
    expect_equal(
        unname(unlist(eff_oa100[paste0(
            "return_fan_power_coefficient_",
            seq_len(5L)
        )])),
        c(0, 0, 0, 1, 0)
    )

    # 5. Partial presence: supply only -> return keeps target defaults;
    #    return only -> supply keeps target defaults.
    sup_only <- list(
        system = data.table::data.table(
            ac_system_id = 1L,
            source_ahu_has_duct_network = FALSE,
            source_supply_fan_power_w = 300,
            source_return_fan_power_w = NA_real_,
            maximum_supply_flow_m3_s = 0.5,
            return_air_capacity_m3_s = 0.4
        )
    )
    eff_sup_only <- hvac__boundary_system_options(sup_only, "single_zone_cav")
    expect_equal(eff_sup_only$supply_fan_delta_pressure_pa, 300 * 0.7 / 0.5)
    expect_equal(eff_sup_only$supply_fan_motor_efficiency, 1)
    expect_equal(eff_sup_only$supply_fan_motor_in_air_fraction, 0)
    expect_equal(eff_sup_only$return_fan_delta_pressure_pa, 300)
    expect_equal(eff_sup_only$return_fan_motor_efficiency, 0.9)
    expect_equal(eff_sup_only$return_fan_motor_in_air_fraction, 1)

    ret_only <- list(
        system = data.table::data.table(
            ac_system_id = 1L,
            source_ahu_has_duct_network = FALSE,
            source_supply_fan_power_w = NA_real_,
            source_return_fan_power_w = 120,
            maximum_supply_flow_m3_s = 0.5,
            return_air_capacity_m3_s = 0.4
        )
    )
    eff_ret_only <- hvac__boundary_system_options(ret_only, "multizone_vav")
    expect_equal(eff_ret_only$supply_fan_delta_pressure_pa, 1000)
    expect_equal(eff_ret_only$supply_fan_motor_efficiency, 0.9)
    expect_equal(eff_ret_only$supply_fan_motor_in_air_fraction, 1)
    expect_equal(eff_ret_only$supply_fan_power_coefficient_4, 1)
    expect_equal(eff_ret_only$return_fan_delta_pressure_pa, 120 * 0.7 / 0.4)
    expect_equal(eff_ret_only$return_fan_motor_efficiency, 1)
    expect_equal(eff_ret_only$return_fan_motor_in_air_fraction, 0)
    expect_equal(eff_ret_only$return_fan_power_coefficient_1, 1)

    # 6. Active duct network (AHURES > 0) disables source AHU fan-power mapping
    #    even if power is present.
    net_source <- list(
        system = data.table::data.table(
            ac_system_id = 1L,
            source_ahu_has_duct_network = TRUE,
            source_supply_fan_power_w = 500,
            source_return_fan_power_w = 200,
            maximum_supply_flow_m3_s = 1.0,
            return_air_capacity_m3_s = 0.8
        )
    )
    eff_net <- hvac__boundary_system_options(net_source, "multizone_vav")
    expect_equal(eff_net$supply_fan_delta_pressure_pa, 1000)
    expect_equal(eff_net$return_fan_delta_pressure_pa, 500)
    expect_equal(eff_net$supply_fan_motor_efficiency, 0.9)
    expect_equal(eff_net$return_fan_motor_efficiency, 0.9)
})
