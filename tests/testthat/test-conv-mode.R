test_that("one options entry point retains source inputs and representation choices", {
    expect_named(
        formals(to_idf),
        c("dest", "ver", "copy", "verbose", "options")
    )
    expect_identical(formals(to_idf)$options, quote(destep_opts()))
    basic <- destep_opts()
    expect_s3_class(basic, "destep_options")
    expect_false("preset" %in% names(basic))
    expect_false(any(
        c("window_model", "window_weather", "window_directory") %in%
            names(basic)
    ))
    expect_identical(basic$storey_multiplier, "group")
    expect_identical(basic$surface_convection, "dest")
    expect_error(
        conv__resolve_options("objects"),
        "destep_opts",
        class = "destep_invalid_options"
    )
    expect_identical(conv__resolve_options(basic), basic)
    expect_identical(unserialize(serialize(basic, NULL)), basic)
    expect_false(any(
        c(
            "window_optics",
            "source_distribution",
            "exterior_boundary",
            "weather",
            "directory",
            "sky_radiation"
        ) %in%
            names(basic)
    ))
    custom <- destep_opts(
        surface_convection = "energyplus"
    )
    expect_identical(custom$surface_convection, "energyplus")
    expect_identical(conv__resolve_options(custom), custom)
})

test_that("retired solver adapter options and legacy preset arguments fail fast", {
    expect_error(
        destep_opts("objects"),
        "Unknown or unnamed",
        class = "destep_invalid_options"
    )
    expect_error(
        destep_opts("dest"),
        "Unknown or unnamed",
        class = "destep_invalid_options"
    )
    expect_error(
        destep_opts(preset = "objects"),
        "Unknown or unnamed",
        class = "destep_invalid_options"
    )
    for (option in c(
        "source_distribution",
        "exterior_boundary",
        "sky_radiation",
        "weather",
        "directory",
        "people_heat",
        "partition_boundary",
        "window_optics",
        "terrain",
        "shadow_update_days",
        "window_model",
        "window_weather",
        "window_directory"
    )) {
        args <- stats::setNames(list("dest"), option)
        expect_error(
            do.call(destep_opts, args),
            "Unknown or unnamed",
            info = option
        )
    }
    expect_error(
        destep_opts(c("objects", "dest")),
        "Unknown or unnamed",
        class = "destep_invalid_options"
    )
    expect_error(
        destep_opts("objects", "constant"),
        "Unknown or unnamed",
        class = "destep_invalid_options"
    )
    empty_list_opts <- destep_opts(hvac_options = list())
    expect_s3_class(empty_list_opts, "destep_options")
    expect_null(empty_list_opts$hvac_options)
    expect_null(destep_opts(hvac_options = destep_hvac_opts())$hvac_options)
    expect_null(
        destep_opts(hvac = "ideal_loads", hvac_options = list())$hvac_options
    )
    expect_null(
        destep_opts(
            hvac = "ideal_loads",
            hvac_options = destep_hvac_opts()
        )$hvac_options
    )
    expect_error(
        destep_opts(
            hvac = "ideal_loads",
            hvac_options = list(supply_fan_delta_pressure_pa = 800)
        ),
        "hvac_options",
        class = "destep_invalid_options"
    )
    expect_error(
        destep_opts(
            hvac = "ideal_loads",
            hvac_options = destep_hvac_opts(supply_fan_delta_pressure_pa = 800)
        ),
        "hvac_options",
        class = "destep_invalid_options"
    )
    expect_s3_class(destep_opts(hvac = "physical"), "destep_options")
    expect_error(
        destep_opts(
            hvac = "physical",
            hvac_options = list(chiller_nominal_cop = 4)
        ),
        class = "destep_conflicting_hvac_equipment_option"
    )
    opts <- destep_opts(
        hvac = "physical",
        hvac_options = list(supply_fan_delta_pressure_pa = 800)
    )
    expect_s3_class(opts$hvac_options, "destep_hvac_options")
    expect_equal(opts$hvac_options$supply_fan_delta_pressure_pa, 800)
    invalid <- destep_opts()
    invalid$terrain <- "Forest"
    expect_error(to_idf(NULL, options = invalid), "fields")
    invalid <- destep_opts()
    invalid$unknown <- TRUE
    expect_error(to_idf(NULL, options = invalid), "fields")
    invalid <- destep_opts()
    invalid$preset <- "objects"
    expect_error(to_idf(NULL, options = invalid), "fields")
    # A previously prepared option must fail at the public boundary, rather
    # than silently generating the single direct representation instead.
    for (method in c("equivalent", "source_equivalent", "n2_multilayer")) {
        expect_error(destep_opts(window_model = method), "Unknown or unnamed")
        invalid <- destep_opts()
        invalid$window_model <- method
        expect_error(to_idf(NULL, options = invalid), "fields")
    }
    expect_error(
        to_idf(NULL, options = list()),
        "destep_opts",
        class = "destep_invalid_options"
    )
    expect_error(
        to_idf(NULL, options = "objects"),
        "destep_opts",
        class = "destep_invalid_options"
    )
})

test_that("destep_opts eagerly validates hvac_options overrides at construction time", {
    spec <- hvac__option_spec()
    expect_length(spec$forbidden, 17L)
    for (key in spec$forbidden) {
        expect_error(
            destep_opts(
                hvac = "physical",
                hvac_options = stats::setNames(list(1), key)
            ),
            class = "destep_conflicting_hvac_equipment_option",
            info = key
        )
    }

    # Unknown keys, non-list inputs, unnamed lists, and duplicate names fail fast.
    expect_error(destep_opts(hvac_options = list(unknown_knob = 1)))
    expect_error(destep_opts(
        hvac_options = c(supply_fan_total_efficiency = 0.7)
    ))
    expect_error(destep_opts(hvac_options = list(0.7)))
    expect_error(destep_opts(
        hvac_options = list(
            supply_fan_total_efficiency = 0.7,
            supply_fan_total_efficiency = 0.8
        )
    ))

    # Wrong types and non-finite / out-of-range physical values fail fast.
    invalid_cases <- list(
        list(supply_fan_total_efficiency = "0.7"),
        list(supply_fan_total_efficiency = TRUE),
        list(supply_fan_total_efficiency = NULL),
        list(supply_fan_total_efficiency = c(0.6, 0.7)),
        list(supply_fan_total_efficiency = NA_real_),
        list(supply_fan_total_efficiency = Inf),
        list(supply_fan_total_efficiency = 0),
        list(supply_fan_total_efficiency = -0.1),
        list(supply_fan_total_efficiency = 1.01),
        list(supply_fan_motor_efficiency = 0),
        list(supply_fan_motor_efficiency = 1.1),
        list(supply_fan_motor_in_air_fraction = -0.01),
        list(supply_fan_motor_in_air_fraction = 1.01),
        list(supply_fan_delta_pressure_pa = -1),
        list(return_fan_total_efficiency = 0),
        list(return_fan_motor_efficiency = 0),
        list(return_fan_motor_in_air_fraction = -0.1),
        list(return_fan_delta_pressure_pa = -10),
        list(supply_fan_power_coefficient_1 = "0.2"),
        list(supply_fan_power_coefficient_3 = NA_real_),
        list(supply_fan_power_coefficient_5 = Inf),
        list(return_fan_power_coefficient_1 = "0.2"),
        list(return_fan_power_coefficient_3 = NA_real_),
        list(return_fan_power_coefficient_5 = Inf),
        list(zone_exhaust_fan_total_efficiency = 0),
        list(zone_exhaust_fan_total_efficiency = 1.5),
        list(zone_exhaust_fan_pressure_rise_pa = -0.1),
        list(heating_coil_rated_air_water_convection_ratio = 0),
        list(heating_coil_rated_air_water_convection_ratio = -0.5),
        list(heating_coil_rated_air_water_convection_ratio = Inf),
        list(zone_outdoor_air_flow_m3_s = c(0.1, 0.2)),
        list(zone_outdoor_air_flow_m3_s = c("1" = -0.05)),
        list(zone_outdoor_air_flow_m3_s = c("1" = NA_real_)),
        list(zone_outdoor_air_flow_m3_s = c("1" = Inf)),
        list(zone_outdoor_air_flow_m3_s = c("1" = 0.1, "1" = 0.2)),
        list(
            zone_outdoor_air_flow_m3_s = stats::setNames(numeric(), character())
        ),
        list(zone_outdoor_air_flow_m3_s = list("1" = 0.1))
    )
    for (bad in invalid_cases) {
        expect_error(
            destep_opts(hvac = "physical", hvac_options = bad),
            info = paste(names(bad)[[1L]], deparse(bad[[1L]]))
        )
    }

    # Valid overrides across all 22 accepted keys succeed, including exact boundaries.
    valid <- list(
        supply_fan_total_efficiency = 1,
        supply_fan_delta_pressure_pa = 0,
        supply_fan_motor_efficiency = 0.85,
        supply_fan_motor_in_air_fraction = 0,
        supply_fan_power_coefficient_1 = 0,
        supply_fan_power_coefficient_2 = 0,
        supply_fan_power_coefficient_3 = 0,
        supply_fan_power_coefficient_4 = 1,
        supply_fan_power_coefficient_5 = 0,
        return_fan_total_efficiency = 0.75,
        return_fan_delta_pressure_pa = 0,
        return_fan_motor_efficiency = 1,
        return_fan_motor_in_air_fraction = 1,
        return_fan_power_coefficient_1 = 0.35,
        return_fan_power_coefficient_2 = 0.30,
        return_fan_power_coefficient_3 = -0.54,
        return_fan_power_coefficient_4 = 0.87,
        return_fan_power_coefficient_5 = 0,
        zone_exhaust_fan_total_efficiency = 0.6,
        zone_exhaust_fan_pressure_rise_pa = 0,
        heating_coil_rated_air_water_convection_ratio = 0.5,
        zone_outdoor_air_flow_m3_s = c("1" = 0, "2" = 0.25)
    )
    opts <- destep_opts(hvac = "physical", hvac_options = valid)
    expect_s3_class(opts, "destep_options")
    expect_s3_class(opts$hvac_options, "destep_hvac_options")
    expect_identical(unclass(opts$hvac_options), valid)
    expect_identical(
        opts$hvac_options,
        do.call(destep_hvac_opts, valid)
    )

    # Post-construction mutation is also caught at the conv__resolve_options() boundary.
    mutated <- opts
    mutated$hvac_options$supply_fan_total_efficiency <- 2
    expect_error(
        conv__resolve_options(mutated),
        class = "destep_invalid_options"
    )
})

test_that("conversion audit accepts destep_options directly and labels necessary moisture EMS", {
    opts <- destep_opts()
    expect_equal(nrow(conv__mode_audit(opts)$ems), 0L)
    expect_false("preset" %in% names(opts))
    equip_prov <- data.table::data.table(
        program = "DeST_Moisture_1_Control",
        purpose = "equipment_moisture",
        requirement = "source_input",
        zone_name = "Room 1",
        object_name = "Room 1 Equipment Moisture"
    )
    audit <- conv__mode_audit(opts, ems_provenance = equip_prov)
    expect_identical(audit$effective$surface_convection, "dest")
    expect_identical(audit$ems$purpose, "equipment_moisture")
    expect_identical(audit$ems$requirement, "source_input")
    expect_match(
        conv__mode_comments(audit)[[1L]],
        "surface_convection=dest",
        fixed = TRUE
    )
    people_prov <- data.table::data.table(
        program = "DeST_People_Moisture_1_Control",
        purpose = "people_moisture",
        requirement = "source_input",
        zone_name = "Room 1",
        object_name = "Room 1 People Moisture"
    )
    combined <- ems__combine_provenance(equip_prov, people_prov)
    audit <- conv__mode_audit(opts, ems_provenance = combined)
    expect_identical(tail(audit$ems$purpose, 1L), "people_moisture")
    expect_true(all(audit$ems$requirement == "source_input"))
})

# Use a real source database to verify that the public entry point routes
# defaults and custom settings into generated objects, not just audit metadata.
test_that("default options and explicit destep_opts() produce equivalent real conversions", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    expect_error(
        to_idf(src, "23.1", options = "objects"),
        "destep_opts",
        class = "destep_invalid_options"
    )
    from_default <- suppressWarnings(to_idf(src, "23.1"))
    opts <- destep_opts()
    from_object <- suppressWarnings(to_idf(src, "23.1", options = opts))
    expect_equal(from_object$to_table(), from_default$to_table())
    expect_equal(
        destep_audit(from_object),
        destep_audit(from_default)
    )
    expect_null(attr(from_object, "conversion"))
    expect_null(attr(from_object, "ventilation"))
    expect_identical(opts, destep_opts())
    custom <- destep_opts(surface_convection = "energyplus")
    converted <- suppressWarnings(to_idf(src, "23.1", options = custom))
    expect_true(converted$is_valid())
    audit <- destep_audit(converted)
    expect_identical(audit$options, custom)
    expect_s3_class(audit$hvac$source$components, "data.table")
    expect_true(any(grepl(
        "destep model-local plant records:",
        un_list(converted$Version$comment()),
        fixed = TRUE
    )))
    expect_equal(audit$options$surface_convection, "energyplus")
    expect_equal(audit$simulation, destep_audit(from_default)$simulation)
    expect_true(all(audit$simulation$selection == "retained_default"))
    expect_identical(
        audit$simulation$effective$solar_distribution,
        "FullExterior"
    )
    expect_identical(
        audit$solar$distribution$selection,
        "auto_nonconvex_fallback"
    )
    expect_true(
        "SurfaceProperty:ConvectionCoefficients" %in%
            from_default$to_table()$class
    )
    # Furniture keeps its source exchange definition independently of the
    # envelope setting. Only InternalMass coefficients should remain here.
    fields <- converted$to_table()
    programs <- fields$value[
        fields$class == "EnergyManagementSystem:Program" &
            fields$index == 1L
    ]
    expect_false(any(grepl(
        "SourceCorrectionUpdate|DeSTSkyWeatherUpdate",
        programs
    )))
    expect_null(attr(converted, "source_distribution"))
    expect_null(attr(converted, "exterior_boundary"))
    remaining <- fields$value[
        fields$class == "SurfaceProperty:ConvectionCoefficients" &
            fields$index == 1L
    ]
    furniture <- fields$value[
        fields$class == "InternalMass" & fields$index == 1L
    ]
    expect_setequal(remaining, furniture)
    original <- from_default$to_table()
    expect_gt(
        sum(
            original$class == "SurfaceProperty:ConvectionCoefficients" &
                original$index == 1L
        ),
        length(remaining)
    )
    expect_identical(custom$surface_convection, "energyplus")
})

# Public model/weather names are paired, with no legacy export or wrapper.
test_that("model conversion exports to_idf alongside to_epw", {
    exports <- getNamespaceExports("destep")
    expect_true(all(c("to_idf", "to_epw", "destep_opts") %in% exports))
    expect_false("to_eplus" %in% exports)
    expect_false(exists(
        "to_eplus",
        envir = asNamespace("destep"),
        inherits = FALSE
    ))
})

# HVAC-generated coordinate conversion is a required source input; structured
# provenance records only converter-owned EMS rather than scraping the IDF.
test_that("conversion audit identifies supply humidity EMS", {
    supply_prov <- data.table::data.table(
        program = c("DeST_Supply_RH_1_Cache", "DeST_Supply_RH_1_Convert"),
        purpose = c("supply_humidity", "supply_humidity"),
        requirement = c("source_input", "source_input"),
        zone_name = c(NA_character_, NA_character_),
        object_name = c("DeST AC_SYS 1", "DeST AC_SYS 1")
    )
    audit <- conv__mode_audit(
        destep_opts(),
        ems_provenance = supply_prov
    )
    expect_identical(
        audit$ems$purpose,
        c("supply_humidity", "supply_humidity")
    )
    expect_identical(
        audit$ems$requirement,
        c("source_input", "source_input")
    )
    expect_match(
        conv__mode_comments(audit)[[2L]],
        "supply_humidity:source_input",
        fixed = TRUE
    )
    expect_equal(nrow(audit$ems), 2L)
})

# Public options must make approximations explicit and prevent internally
# inconsistent flow-density assumptions before touching a source database.
test_that("state control choices are explicit and validated", {
    options <- destep_opts(
        ventilation_density = "standard",
        occupant_sensible = "temperature_feedback",
        ventilation_control = "target_prediction"
    )
    expect_identical(conv__resolve_options(options), options)
    expect_identical(destep_opts()$occupant_sensible, "nominal")
    expect_identical(destep_opts()$ventilation_control, "outdoor_band")
    expect_error(
        destep_opts(ventilation_control = "target_prediction"),
        "standard",
        class = "destep_invalid_options"
    )
    expect_error(
        destep_opts(occupant_sensible = "native_replay"),
        "occupant_sensible"
    )
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db))
    expect_error(
        conv__generation_version(db, "23.1", options),
        "26.1",
        class = "destep_unsupported_target_version"
    )
    expect_equal(
        as.character(conv__generation_version(db, "26.1", options)),
        "26.1.0"
    )
    expect_equal(
        as.character(conv__generation_version(db, "26.2", options)),
        "26.2.0"
    )
    expect_equal(
        as.character(conv__generation_version(
            db,
            "26.2",
            destep_opts(
                ventilation_density = "standard",
                hvac = "physical"
            )
        )),
        "26.2.0"
    )
    feedback_opts <- destep_opts(occupant_sensible = "temperature_feedback")
    expect_error(
        conv__generation_version(db, "9.1", feedback_opts),
        "9.2",
        class = "destep_unsupported_target_version"
    )
    expect_equal(
        as.character(conv__generation_version(db, "26.2", feedback_opts)),
        "26.2.0"
    )
    expect_equal(
        as.character(conv__generation_version(
            db,
            "26.2",
            destep_opts(
                occupant_sensible = "temperature_feedback",
                hvac = "physical"
            )
        )),
        "26.2.0"
    )
})

# Standard density, site-location retention, feedback comments, and target
# prediction EMS flow cleanly through to_idf() with zero post-commit scraping.
test_that("target-state controls emit upfront fields and structured provenance", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    opts <- destep_opts(
        ventilation_density = "standard",
        occupant_sensible = "temperature_feedback",
        ventilation_control = "target_prediction"
    )
    idf <- suppressWarnings(to_idf(src, "26.2", options = opts))
    expect_equal(as.character(idf$version()), "26.2.0")
    expect_true(idf$is_valid())

    vents <- idf$to_table(
        class = "ZoneVentilation:DesignFlowRate",
        wide = TRUE,
        string_value = TRUE
    )
    expect_gt(nrow(vents), 0L)
    expect_true(all(vents[["Density Basis"]] == "Standard"))

    loc <- idf$to_table(
        class = "Site:Location",
        wide = TRUE,
        string_value = TRUE
    )
    expect_identical(loc[["Keep Site Location Information"]], "Yes")

    people_comments <- unlist(
        lapply(idf$object_name("People", simplify = TRUE), function(nm) {
            idf$object(nm)$comment()
        }),
        use.names = FALSE
    )
    expect_false(any(grepl(
        "temperature feedback is not reproduced",
        people_comments,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "Standalone EMS sensible feedback",
        people_comments,
        fixed = TRUE
    )))

    audit <- destep_audit(idf)
    expect_identical(audit$versions$generation, "26.2.0")
    expect_identical(audit$versions$target, "26.2.0")
    expect_identical(audit$versions$transition, "none")
    expect_true(
        "people_sensible_temperature_feedback" %in% audit$ems$purpose
    )
    expect_true(
        "natural_ventilation_target_prediction" %in% audit$ems$purpose
    )
    expect_identical(
        audit$state_controls$prediction_site_policy,
        "source_location_retained_including_elevation"
    )
    expect_true(all(audit$ventilation$density_basis == "standard"))
    expect_null(attr(idf, "ventilation"))
    expect_null(attr(idf, "conversion"))
})

# A small source database distinguishes effective inputs from unused catalogue
# rows when selecting the generation baseline; it does not simulate HVAC.
version_test__source <- function() {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(con, "ROOM", data.frame(TYPE = 1L))
    DBI::dbWriteTable(
        con,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = c(1L, 2L),
            O_MAXNUMBER = c(0, 5),
            O_MINNUMBER = 0,
            O_DAMP_PER_PERSON = 100,
            E_MIN_HUM = 0,
            E_MAX_HUM = c(0, 1)
        )
    )
    con
}

test_that("conv__normalize_version and conv__validate_target_version enforce feature gates", {
    expect_identical(as.character(conv__normalize_version("26.1")), "26.1.0")
    expect_identical(as.character(conv__normalize_version("9.0.1")), "9.0.1")
    expect_identical(
        as.character(conv__validate_target_version("23.1")),
        "23.1.0"
    )
    expect_error(
        conv__validate_target_version("8.6"),
        class = "destep_unsupported_target_version"
    )
    expect_error(
        conv__validate_target_version("9.0.1", has_moisture = TRUE),
        class = "destep_unsupported_moisture_target"
    )
    expect_identical(
        as.character(conv__validate_target_version(
            "9.1",
            has_moisture = TRUE
        )),
        "9.1.0"
    )
    expect_error(
        conv__validate_target_version(
            "9.1",
            destep_opts(occupant_sensible = "temperature_feedback")
        ),
        "9.2"
    )
    expect_error(
        conv__validate_target_version(
            "23.1",
            destep_opts(ventilation_density = "standard")
        ),
        "26.1"
    )
})

test_that("only active source features gate target versions for direct emission", {
    con <- version_test__source()
    on.exit(DBI::dbDisconnect(con))
    # All HVAC modes emit directly at the normalized target version.
    expect_identical(
        as.character(conv__generation_version(con, "23.1")),
        "23.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(
            con,
            "23.1",
            destep_opts(hvac = "physical")
        )),
        "23.1.0"
    )
    expect_error(
        conv__generation_version(con, "8.6"),
        class = "destep_unsupported_target_version"
    )
    DBI::dbExecute(con, "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER=2 WHERE ID=1")
    expect_identical(
        as.character(conv__generation_version(con, "23.1")),
        "23.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(
            con,
            "23.1",
            destep_opts(hvac = "physical")
        )),
        "23.1.0"
    )
    expect_error(
        conv__generation_version(con, "9.0.1"),
        class = "destep_unsupported_moisture_target"
    )
    DBI::dbExecute(
        con,
        "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER=0, E_MAX_HUM=0.2 WHERE ID=1"
    )
    expect_identical(
        as.character(conv__generation_version(con, "23.1")),
        "23.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(
            con,
            "23.1",
            destep_opts(hvac = "physical")
        )),
        "23.1.0"
    )
})

# A selected N2 window needs angular tables even without moisture. An unused
# catalogue entry must not raise the minimum version for an otherwise dry model.
test_that("effective angular glazing raises the complete conversion baseline", {
    con <- version_test__source()
    on.exit(DBI::dbDisconnect(con))
    DBI::dbWriteTable(
        con,
        "WINDOW",
        data.frame(
            ID = integer(),
            TYPE = integer(),
            WINDOW_CONSTRUCTION = integer(),
            K = double(),
            SIDE1 = integer(),
            SIDE2 = integer()
        )
    )
    DBI::dbWriteTable(
        con,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = 46L,
            NAME = "Selected N2",
            K = 1.9,
            SC = .883,
            LAYER_NUM = 2L
        )
    )
    DBI::dbWriteTable(
        con,
        "SURFACE",
        data.frame(
            SURFACE_ID = 1:2,
            BLACKNESS = c(.84, .2)
        )
    )
    expect_identical(
        as.character(conv__generation_version(con, "9.0.1")),
        "9.0.1"
    )
    expect_identical(
        as.character(conv__generation_version(
            con,
            "9.0.1",
            destep_opts(hvac = "physical")
        )),
        "9.0.1"
    )
    DBI::dbExecute(con, "INSERT INTO WINDOW VALUES (1,46,4,1,1,2)")
    expect_identical(
        as.character(conv__generation_version(con, "26.1")),
        "26.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(
            con,
            "26.1",
            destep_opts(hvac = "physical")
        )),
        "26.1.0"
    )
    expect_error(
        conv__generation_version(con, "9.1"),
        class = "destep_unsupported_window_angle_target"
    )
    DBI::dbExecute(con, "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER=2 WHERE ID=1")
    expect_identical(
        as.character(conv__generation_version(con, "26.1")),
        "26.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(
            con,
            "26.1",
            destep_opts(hvac = "physical")
        )),
        "26.1.0"
    )
})

# Non-physical HVAC emits directly at every supported target version (9.2 -> 26.2)
# without eplusr::transition() hops, adapting BuildingSurface:Detailed (9.6+) and
# ZoneControl:Humidistat (26.2+) cleanly from the target IDD.
test_that("direct target-version emission produces valid IDFs across 9.2 to 26.2", {
    skip_on_cran()
    targets <- c(
        "9.2.0",
        "9.6.0",
        "23.1.0",
        "24.1.0",
        "25.1.0",
        "26.1.0",
        "26.2.0"
    )
    installed <- intersect(targets, as.character(eplusr::avail_eplus()))
    skip_if(length(installed) == 0L, "No target EnergyPlus versions installed.")

    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    for (ver in installed) {
        idf <- suppressWarnings(to_idf(src, ver = ver))
        audit <- destep_audit(idf)
        expect_identical(as.character(idf$version()), ver)
        expect_identical(audit$versions$generation, ver)
        expect_identical(audit$versions$target, ver)
        expect_identical(audit$versions$transition, "none")
        expect_true(idf$is_valid(level = "final"), info = ver)
        expect_true(
            any(grepl(
                sprintf(
                    "destep IDF syntax: generated with %s; requested %s; transition=none",
                    ver,
                    ver
                ),
                un_list(idf$Version$comment()),
                fixed = TRUE
            )),
            info = ver
        )

        # BuildingSurface:Detailed shifts field 5+ by +1 at 9.6.0 (Space Name).
        surf <- idf$to_table(class = "BuildingSurface:Detailed", all = TRUE)
        obc_index <- if (numeric_version(ver) >= numeric_version("9.6.0")) {
            6L
        } else {
            5L
        }
        obc_fields <- unique(surf$field[surf$index == obc_index])
        expect_identical(obc_fields, "Outside Boundary Condition", info = ver)

        # ZoneControl:Humidistat renamed setpoint schedule fields in 26.2.0.
        hum <- idf$to_table(class = "ZoneControl:Humidistat", all = TRUE)
        expect_gt(nrow(hum), 0L)
        expected_hum_fields <- if (
            numeric_version(ver) >= numeric_version("26.2.0")
        ) {
            c(
                "Humidifying Setpoint Schedule Name",
                "Dehumidifying Setpoint Schedule Name"
            )
        } else {
            c(
                "Humidifying Relative Humidity Setpoint Schedule Name",
                "Dehumidifying Relative Humidity Setpoint Schedule Name"
            )
        }
        expect_true(all(expected_hum_fields %in% hum$field), info = ver)
        expect_false(
            anyNA(hum$value[hum$field %in% expected_hum_fields]),
            info = ver
        )
    }
})

# Target prediction with standard density emits directly at 26.2 with zero
# transition hops.
test_that("direct target-version emission works for target_prediction on 26.2", {
    skip_on_cran()
    targets <- "26.2.0"

    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    opts <- destep_opts(
        ventilation_density = "standard",
        ventilation_control = "target_prediction"
    )

    for (ver in targets) {
        idf <- suppressWarnings(to_idf(src, ver = ver, options = opts))
        audit <- destep_audit(idf)
        expect_identical(as.character(idf$version()), ver)
        expect_identical(audit$versions$generation, ver)
        expect_identical(audit$versions$target, ver)
        expect_identical(audit$versions$transition, "none")
        expect_true(idf$is_valid(level = "final"), info = ver)
    }
})

# Verify direct emission for unconditioned (hvac = "none") models and older
# 9.0.1 / 9.1.0 baselines when source features permit those targets.
test_that("direct emission handles hvac = none and 9.0.1/9.1.0 targets", {
    skip_on_cran()
    installed <- intersect(
        c("9.0.1", "9.1.0", "9.6.0", "26.2.0"),
        as.character(eplusr::avail_eplus())
    )
    skip_if(
        length(installed) == 0L,
        "Target EnergyPlus versions not installed."
    )

    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    # Remove windows and moisture and disable AC so the model is eligible down
    # to 9.0.1 with resolved hvac = "none".
    DBI::dbExecute(src, "DELETE FROM WINDOW")
    DBI::dbExecute(
        src,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON = 0, E_MAX_HUM = 0, E_MIN_HUM = 0"
    )
    DBI::dbExecute(src, "UPDATE ROOM_GROUP SET IS_AC_ROOM = 0")

    for (ver in installed) {
        idf <- suppressWarnings(to_idf(src, ver = ver))
        audit <- destep_audit(idf)
        expect_identical(audit$hvac$resolved, "none", info = ver)
        expect_identical(as.character(idf$version()), ver)
        expect_identical(audit$versions$generation, ver)
        expect_identical(audit$versions$transition, "none")
        expect_true(idf$is_valid(level = "final"), info = ver)
    }
})

test_that("destep_audit() validates targets and reads unified to_idf()/to_epw() audits", {
    expect_error(destep_audit(NULL), class = "destep_invalid_audit_target")
    expect_error(destep_audit(NULL), class = "destep_error")
    expect_error(destep_audit(list()), class = "destep_invalid_audit_target")
    expect_error(destep_audit(42L), class = "destep_invalid_audit_target")
    fake <- structure(list(), destep_audit = list(preset = "objects"))
    expect_error(destep_audit(fake), class = "destep_invalid_audit_target")
    expect_error(
        destep_audit(eplusr::empty_idf("23.1")),
        class = "destep_invalid_audit_target"
    )
    expect_false(exists(
        "conv__conversion_options",
        envir = asNamespace("destep"),
        inherits = FALSE
    ))

    # All destep_opts() validation errors inherit both destep_invalid_options
    # and the package-wide destep_error base class.
    bad_opt_calls <- list(
        function() destep_opts("dest"),
        function() destep_opts(schedule_format = "invalid"),
        function() destep_opts(schedule_format = "file"),
        function() destep_opts(run_period = c(0L, 365L)),
        function() destep_opts(hvac = "invalid"),
        function() destep_opts(storey_multiplier = "invalid"),
        function() destep_opts(surface_convection = "invalid"),
        function() destep_opts(solar_distribution = "invalid"),
        function() destep_opts(ventilation_density = "invalid"),
        function() destep_opts(occupant_sensible = "invalid"),
        function() destep_opts(ventilation_control = "invalid"),
        function() destep_opts(hvac_options = list(unknown_knob = 1))
    )
    for (fn in bad_opt_calls) {
        err <- tryCatch(fn(), destep_error = identity)
        expect_s3_class(err, "destep_invalid_options")
        expect_s3_class(err, "destep_error")
    }
    conflicting <- tryCatch(
        destep_opts(
            hvac = "physical",
            hvac_options = list(chiller_type = "Electric")
        ),
        destep_error = identity
    )
    expect_s3_class(conflicting, "destep_conflicting_hvac_equipment_option")
    expect_s3_class(conflicting, "destep_error")

    # Synthetic EPW output carries the unified destep_audit attribute readable via destep_audit().
    epw_con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(epw_con), add = TRUE)
    DBI::dbWriteTable(
        epw_con,
        "ENVIRONMENT",
        data.frame(
            CITY_ID = 1L,
            CITY_NAME = "Test City",
            PROVINCE = "Test Province",
            COUNTRY = "Test Country",
            LATITUDE = 0,
            LONGITUDE = 120,
            ELEVATION = 10,
            PROPERTY = 12000L
        )
    )
    DBI::dbWriteTable(
        epw_con,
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
            WS = rep(2, 8760L),
            WD = rep(1L, 8760L),
            B = rep(101325, 8760L)
        )
    )
    epw <- to_epw(epw_con)
    epw_audit <- destep_audit(epw)
    expect_type(epw_audit, "list")
    expect_identical(epw_audit$hour_count, 8760L)
    expect_null(attr(epw, "conversion"))
})

test_that("destep_opts() enforces static invariants upfront with zero disk I/O", {
    # Static HVAC + target_prediction incompatibility fails at construction time.
    err_phys <- tryCatch(
        destep_opts(
            hvac = "physical",
            ventilation_density = "standard",
            ventilation_control = "target_prediction"
        ),
        destep_error = identity
    )
    expect_s3_class(err_phys, "destep_invalid_options")
    expect_s3_class(err_phys, "destep_error")

    err_none <- tryCatch(
        destep_opts(
            hvac = "none",
            ventilation_density = "standard",
            ventilation_control = "target_prediction"
        ),
        destep_error = identity
    )
    expect_s3_class(err_none, "destep_invalid_options")
    expect_s3_class(err_none, "destep_error")

    # IDF delimiters in schedule_directory fail upfront without touching disk.
    parent_dir <- withr::local_tempdir()
    for (bad_leaf in c("a,b", "a;b", "a!b", "a\rb", "a\nb")) {
        target_dir <- file.path(parent_dir, bad_leaf)
        err <- tryCatch(
            destep_opts(
                schedule_format = "file",
                schedule_directory = target_dir
            ),
            destep_error = identity
        )
        expect_s3_class(err, "destep_invalid_schedule_directory")
        expect_s3_class(err, "destep_invalid_options")
        expect_s3_class(err, "destep_error")
        expect_false(dir.exists(target_dir))
    }
})

test_that("print.destep_options() formats a concise summary and returns invisibly", {
    default_opts <- destep_opts()
    out_default <- capture.output(res <- print(default_opts))
    expect_identical(res, default_opts)
    expect_match(out_default[[1L]], "^<destep_options>$")
    expect_true(any(grepl("schedule: compact", out_default, fixed = TRUE)))
    expect_true(any(grepl(
        "run_period: day 1 to 365",
        out_default,
        fixed = TRUE
    )))
    expect_true(any(grepl("hvac: auto", out_default, fixed = TRUE)))
    expect_true(any(grepl(
        "storey_multiplier: group",
        out_default,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "ventilation: density=outdoor, control=outdoor_band",
        out_default,
        fixed = TRUE
    )))

    custom_opts <- destep_opts(
        schedule_format = "file",
        schedule_directory = "schedules",
        run_period = c(59L, 61L),
        hvac = "physical",
        hvac_options = destep_hvac_opts(
            supply_fan_delta_pressure_pa = 800,
            return_fan_delta_pressure_pa = 400
        ),
        surface_convection = "energyplus",
        ventilation_density = "standard",
        occupant_sensible = "temperature_feedback"
    )
    out_custom <- capture.output(res2 <- print(custom_opts))
    expect_identical(res2, custom_opts)
    expect_true(any(grepl(
        "schedule: file (directory: schedules)",
        out_custom,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "2 overrides: supply_fan_delta_pressure_pa, return_fan_delta_pressure_pa",
        out_custom,
        fixed = TRUE
    )))

    one_override <- destep_opts(
        hvac = "physical",
        hvac_options = destep_hvac_opts(supply_fan_delta_pressure_pa = 800)
    )
    out_one <- capture.output(print(one_override))
    expect_true(any(grepl(
        "1 override: supply_fan_delta_pressure_pa",
        out_one,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "thermostat_tolerance: none",
        out_one,
        fixed = TRUE
    )))
})

test_that("thermostat_tolerance option validates choice, hvac mode, and target EnergyPlus version", {
    expect_identical(destep_opts()$thermostat_tolerance, "none")

    opts_tol <- destep_opts(thermostat_tolerance = "dest_startup")
    expect_identical(opts_tol$thermostat_tolerance, "dest_startup")
    out_tol <- capture.output(print(opts_tol))
    expect_true(any(grepl(
        "thermostat_tolerance: dest_startup",
        out_tol,
        fixed = TRUE
    )))

    expect_error(
        destep_opts(thermostat_tolerance = "invalid"),
        class = "destep_invalid_options"
    )
    expect_error(
        destep_opts(hvac = "physical", thermostat_tolerance = "dest_startup"),
        class = "destep_invalid_options"
    )
    expect_error(
        destep_opts(hvac = "none", thermostat_tolerance = "dest_startup"),
        class = "destep_invalid_options"
    )

    expect_error(
        conv__validate_target_version(23.1, opts_tol),
        class = "destep_unsupported_target_version"
    )
    expect_error(
        conv__validate_target_version(25.2, opts_tol),
        class = "destep_unsupported_target_version"
    )
    expect_silent(conv__validate_target_version(26.1, opts_tol))
    expect_silent(conv__validate_target_version(26.2, opts_tol))

    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    idf_26 <- suppressWarnings(to_idf(src, ver = 26.1, options = opts_tol))
    expect_s3_class(destep_audit(idf_26), "destep_idf_audit")
})

test_that("solar_distribution end-to-end auto-upgrades convex models, evaluates expanded zones, and warns on forced non-convex", {
    skip_on_cran()
    expect_identical(destep_opts()$solar_distribution, "auto")
    expect_true(any(grepl(
        "solar_distribution: auto",
        capture.output(print(destep_opts())),
        fixed = TRUE
    )))

    # 1. Convex fixture (example.accdb): auto -> FullInteriorAndExterior
    example_path <- testthat::test_path("fixture", "example.accdb")
    if (file.exists(example_path)) {
        idf_ok <- suppressWarnings(to_idf(
            example_path,
            ver = 23.1,
            options = destep_opts(hvac = "ideal_loads")
        ))
        aud_ok <- destep_audit(idf_ok)
        expect_identical(
            idf_ok$Building$Solar_Distribution,
            "FullInteriorAndExterior"
        )
        expect_identical(
            aud_ok$simulation$selection[["solar_distribution"]],
            "non_default"
        )
        expect_identical(aud_ok$solar$distribution$selection, "auto_convex")
        expect_identical(aud_ok$solar$distribution$n_nonconvex_zones, 0L)
    }

    # 2. Multiplied non-convex fixture + storey_multiplier = "expand": evaluates
    #    on replicated ::L<k> zones and safely retains FullExterior
    src <- destep_test__memory_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    idf_exp <- suppressWarnings(to_idf(
        src,
        ver = 23.1,
        options = destep_opts(
            hvac = "ideal_loads",
            storey_multiplier = "expand"
        )
    ))
    aud_exp <- destep_audit(idf_exp)
    expect_identical(idf_exp$Building$Solar_Distribution, "FullExterior")
    expect_identical(
        aud_exp$simulation$selection[["solar_distribution"]],
        "retained_default"
    )
    expect_identical(
        aud_exp$solar$distribution$selection,
        "auto_nonconvex_fallback"
    )
    expect_gt(aud_exp$solar$distribution$n_nonconvex_zones, 0L)
    expect_true(any(grepl("::L[0-9]+$", aud_exp$solar$distribution$zones$ZONE)))

    # 3. Explicit full_interior_and_exterior on non-convex model warns and emits
    cap_nc <- suppressWarnings(geom_test__capture_nonconvex_warning(
        to_idf(
            src,
            ver = 23.1,
            options = destep_opts(
                hvac = "ideal_loads",
                solar_distribution = "full_interior_and_exterior"
            )
        )
    ))
    expect_s3_class(cap_nc$warning, "destep_nonconvex_solar_distribution")
    expect_identical(
        cap_nc$value$Building$Solar_Distribution,
        "FullInteriorAndExterior"
    )
})

test_that("destep_opts accepts solar_distribution = 'minimal_shadowing' while keeping 'auto' default", {
    expect_identical(destep_opts()$solar_distribution, "auto")

    opts_min <- destep_opts(solar_distribution = "minimal_shadowing")
    expect_s3_class(opts_min, "destep_options")
    expect_identical(opts_min$solar_distribution, "minimal_shadowing")
    expect_identical(
        conv__resolve_options(opts_min)$solar_distribution,
        "minimal_shadowing"
    )
    expect_true(any(grepl(
        "solar_distribution: minimal_shadowing",
        capture.output(print(opts_min)),
        fixed = TRUE
    )))
})

test_that("solar_distribution = 'minimal_shadowing' propagates through to_idf audit and comments", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    warn_classes <- character()
    idf <- withCallingHandlers(
        to_idf(
            src,
            ver = 23.1,
            options = destep_opts(
                hvac = "ideal_loads",
                solar_distribution = "minimal_shadowing"
            )
        ),
        warning = function(w) {
            warn_classes <<- c(warn_classes, class(w)[[1L]])
            invokeRestart("muffleWarning")
        }
    )
    expect_false(
        "destep_minimal_shadowing_with_exterior_shading" %in% warn_classes
    )
    expect_false("destep_nonconvex_solar_distribution" %in% warn_classes)
    expect_identical(idf$Building$Solar_Distribution, "MinimalShadowing")

    aud <- destep_audit(idf)
    expect_identical(aud$options$solar_distribution, "minimal_shadowing")
    expect_identical(aud$solar$distribution$requested, "minimal_shadowing")
    expect_identical(aud$solar$distribution$effective, "MinimalShadowing")
    expect_identical(aud$solar$distribution$selection, "explicit_option")
    expect_identical(
        aud$simulation$effective$solar_distribution,
        "MinimalShadowing"
    )
    expect_identical(
        aud$simulation$selection[["solar_distribution"]],
        "non_default"
    )

    comments <- idf$Version$comment()
    expect_true(any(grepl(
        "solar_distribution=minimal_shadowing",
        comments,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "solar_distribution=MinimalShadowing",
        comments,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "destep solar distribution: requested=minimal_shadowing; effective=MinimalShadowing; selection=explicit_option;",
        comments,
        fixed = TRUE
    )))
})
