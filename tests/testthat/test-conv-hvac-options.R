test_that("hvac__option_spec is the single source of truth for HVAC option keys and defaults", {
    spec <- hvac__option_spec()
    expect_length(spec$forbidden, 17L)
    expect_length(spec$scalar_fields, 16L)
    expect_identical(spec$allocation_field, "zone_outdoor_air_flow_m3_s")
    expect_length(
        intersect(spec$forbidden, c(spec$scalar_fields, spec$allocation_field)),
        0L
    )
    expect_identical(
        hvac__common_required_options(),
        setdiff(
            spec$scalar_fields,
            "heating_coil_rated_air_water_convection_ratio"
        )
    )

    source <- list(system = data.table::data.table(ac_system_id = 1L))
    cav_defaults <- hvac__boundary_system_options(source, "multizone_cav")
    expect_true(all(spec$scalar_fields %in% names(cav_defaults)))
})

test_that("hvac__validate_option_overrides rejects forbidden keys, unknown keys, bad types, and out-of-range values", {
    expect_null(hvac__validate_option_overrides(NULL))
    expect_identical(hvac__validate_option_overrides(list()), list())

    spec <- hvac__option_spec()
    for (key in spec$forbidden) {
        expect_error(
            hvac__validate_option_overrides(stats::setNames(list(1), key)),
            class = "destep_conflicting_hvac_equipment_option",
            info = key
        )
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

    expect_error(hvac__validate_option_overrides(list(typo = 1)))
    expect_error(hvac__validate_option_overrides(list(0.7)))
    expect_error(hvac__validate_option_overrides(c(
        supply_fan_total_efficiency = 0.7
    )))

    expect_error(hvac__validate_option_overrides(list(
        supply_fan_total_efficiency = 0
    )))
    expect_error(hvac__validate_option_overrides(list(
        supply_fan_total_efficiency = 1.05
    )))
    expect_error(hvac__validate_option_overrides(list(
        supply_fan_motor_in_air_fraction = -0.01
    )))
    expect_error(hvac__validate_option_overrides(list(
        supply_fan_delta_pressure_pa = -1
    )))
    expect_error(hvac__validate_option_overrides(list(
        heating_coil_rated_air_water_convection_ratio = 0
    )))
    expect_error(hvac__validate_option_overrides(list(
        heating_coil_rated_air_water_convection_ratio = -0.2
    )))
    expect_error(hvac__validate_option_overrides(list(
        return_fan_power_coefficient_2 = NA_real_
    )))
    expect_error(hvac__validate_option_overrides(list(
        zone_outdoor_air_flow_m3_s = c(0.1)
    )))
    expect_error(hvac__validate_option_overrides(list(
        zone_outdoor_air_flow_m3_s = c("1" = -0.1)
    )))
    expect_error(hvac__validate_option_overrides(list(
        zone_outdoor_air_flow_m3_s = stats::setNames(numeric(), character())
    )))

    valid <- list(
        supply_fan_total_efficiency = 0.75,
        supply_fan_delta_pressure_pa = 0,
        supply_fan_motor_in_air_fraction = 0,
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
        expect_error(hvac__validate_options(bad_eff, path), info = path)
    }

    single <- hvac__boundary_system_options(source, "single_zone_cav")
    single$heating_coil_rated_air_water_convection_ratio <- 0
    expect_error(hvac__validate_options(single, "single_zone_cav"))
})
