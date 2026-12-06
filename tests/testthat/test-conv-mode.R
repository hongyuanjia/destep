test_that("one options entry point retains source inputs and representation choices", {
    expect_named(
        formals(to_idf),
        c("dest", "ver", "copy", "verbose", "options")
    )
    expect_identical(formals(to_idf)$options, "objects")
    basic <- destep_opts()
    expect_s3_class(basic, "destep_options")
    expect_false(any(
        c("window_model", "window_weather", "window_directory") %in%
            names(basic)
    ))
    expect_identical(basic$surface_convection, "dest")
    expect_identical(conv__resolve_options("objects"), basic)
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

test_that("retired solver adapter options cannot silently alter a model", {
    expect_error(destep_opts("dest"), "preset")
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
        "solar_distribution",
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
    expect_error(destep_opts(c("objects", "dest")), "preset")
    expect_error(destep_opts("objects", "constant"), "Unknown or unnamed")
    expect_s3_class(destep_opts(hvac_options = list()), "destep_options")
    expect_error(
        destep_opts(hvac = "ideal_loads", hvac_options = list()),
        "hvac_options"
    )
    expect_s3_class(destep_opts(hvac = "physical"), "destep_options")
    opts <- destep_opts(
        hvac = "physical",
        hvac_options = list(chiller_nominal_cop = 4)
    )
    expect_equal(opts$hvac_options$chiller_nominal_cop, 4)
    invalid <- destep_opts()
    invalid$terrain <- "Forest"
    expect_error(to_idf(NULL, options = invalid), "fields")
    invalid <- destep_opts()
    invalid$unknown <- TRUE
    expect_error(to_idf(NULL, options = invalid), "fields")
    # A previously prepared option must fail at the public boundary, rather
    # than silently generating the single direct representation instead.
    for (method in c("equivalent", "source_equivalent", "n2_multilayer")) {
        expect_error(destep_opts(window_model = method), "Unknown or unnamed")
        invalid <- destep_opts()
        invalid$window_model <- method
        expect_error(to_idf(NULL, options = invalid), "fields")
    }
    expect_error(to_idf(NULL, options = list()), "destep_opts")
})

test_that("conversion audit labels necessary moisture EMS", {
    basic <- conv__conversion_options(destep_opts())
    expect_equal(nrow(conv__mode_audit(basic)$ems), 0L)
    equip_prov <- data.table::data.table(
        program = "DeST_Moisture_1_Control",
        purpose = "equipment_moisture",
        requirement = "source_input",
        zone_name = "Room 1",
        object_name = "Room 1 Equipment Moisture"
    )
    audit <- conv__mode_audit(basic, ems_provenance = equip_prov)
    expect_identical(audit$ems$purpose, "equipment_moisture")
    expect_identical(audit$ems$requirement, "source_input")
    expect_match(
        conv__mode_comments(audit)[[2L]],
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
    audit <- conv__mode_audit(basic, ems_provenance = combined)
    expect_identical(tail(audit$ems$purpose, 1L), "people_moisture")
    expect_true(all(audit$ems$requirement == "source_input"))
})

# Use a real source database to verify that the public entry point routes both
# presets and custom settings into generated objects, not just audit metadata.
test_that("preset strings and options objects produce equivalent real conversions", {
    skip_on_cran()
    src <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    from_string <- suppressWarnings(to_idf(src, "23.1", options = "objects"))
    opts <- destep_opts()
    from_object <- suppressWarnings(to_idf(src, "23.1", options = opts))
    expect_equal(from_object$to_table(), from_string$to_table())
    expect_equal(
        attr(from_object, "conversion"),
        attr(from_string, "conversion")
    )
    expect_identical(opts, destep_opts())
    custom <- destep_opts(surface_convection = "energyplus")
    converted <- suppressWarnings(to_idf(src, "23.1", options = custom))
    expect_true(converted$is_valid())
    audit <- attr(converted, "conversion")
    expect_identical(audit$options, custom)
    expect_s3_class(audit$hvac$source$components, "data.table")
    expect_true(any(grepl(
        "destep model-local plant records:",
        un_list(converted$Version$comment()),
        fixed = TRUE
    )))
    expect_equal(audit$effective$surface_convection, "energyplus")
    expect_equal(audit$simulation, attr(from_string, "conversion")$simulation)
    expect_true(all(audit$simulation$selection == "retained_default"))
    expect_true(
        "SurfaceProperty:ConvectionCoefficients" %in%
            from_string$to_table()$class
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
    original <- from_string$to_table()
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
    hvac_result <- list(
        ems_provenance = data.table::data.table(
            program = c("DeST_Supply_RH_1_Cache", "DeST_Supply_RH_1_Convert"),
            purpose = c("supply_humidity", "supply_humidity"),
            requirement = c("source_input", "source_input"),
            zone_name = c(NA_character_, NA_character_),
            object_name = c("DeST AC_SYS 1", "DeST AC_SYS 1")
        )
    )
    audit <- conv__mode_audit(
        list(mode = "objects"),
        hvac_result = hvac_result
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
        conv__mode_comments(audit)[[3L]],
        "supply_humidity:source_input",
        fixed = TRUE
    )
    # Passing both pre-combined provenance and hvac_result does not duplicate rows.
    dedup <- conv__mode_audit(
        list(mode = "objects"),
        ems_provenance = hvac_result$ems_provenance,
        hvac_result = hvac_result
    )
    expect_equal(nrow(dedup$ems), 2L)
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
        "standard"
    )
    expect_error(
        destep_opts(occupant_sensible = "native_replay"),
        "occupant_sensible"
    )
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db))
    expect_error(conv__generation_version(db, "23.1", options), "26.1")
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
    expect_error(conv__generation_version(db, "9.1", feedback_opts), "9.2")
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

# Multiple People in one room share feedback, while a second room retains its
# own state even when the source nominal activity schedule is shared.
test_that("people feedback binds independent room states without duplicate heat", {
    ep <- eplusr::empty_idf("26.2")
    ep$add(
        Zone = list(name = "A"),
        Zone = list(name = "B"),
        `Schedule:Constant` = list(name = "One", hourly_value = 1),
        `Schedule:Constant` = list(name = "Nominal", hourly_value = 61),
        People = list(
            name = "A Minimum",
            zone_or_zonelist_or_space_or_spacelist_name = "A",
            number_of_people_schedule_name = "One",
            number_of_people_calculation_method = "People",
            number_of_people = 1,
            fraction_radiant = .4,
            sensible_heat_fraction = 1,
            activity_level_schedule_name = "Nominal"
        ),
        People = list(
            name = "A Scheduled",
            zone_or_zonelist_or_space_or_spacelist_name = "A",
            number_of_people_schedule_name = "One",
            number_of_people_calculation_method = "People",
            number_of_people = 2,
            fraction_radiant = .4,
            sensible_heat_fraction = 1,
            activity_level_schedule_name = "Nominal"
        ),
        People = list(
            name = "B People",
            zone_or_zonelist_or_space_or_spacelist_name = "B",
            number_of_people_schedule_name = "One",
            number_of_people_calculation_method = "People",
            number_of_people = 3,
            fraction_radiant = .4,
            sensible_heat_fraction = 1,
            activity_level_schedule_name = "Nominal"
        )
    )
    original <- ep$to_table(class = "People", wide = TRUE, string_value = TRUE)
    facts <- list(
        people = data.table::data.table(
            zone_name = c("A", "A", "B"),
            people_name = c("A Minimum", "A Scheduled", "B People"),
            activity_schedule_name = rep("Nominal", 3L),
            activity_level = rep(61, 3L),
            sensible_heat_fraction = rep(1, 3L),
            temperature_feedback = rep(TRUE, 3L)
        ),
        hvac = "ideal_loads"
    )
    audit <- state_controls__apply(
        ep,
        destep_opts(occupant_sensible = "temperature_feedback"),
        facts
    )
    actual <- ep$to_table(class = "People", wide = TRUE, string_value = TRUE)
    expect_length(audit$people, 2L)
    expect_identical(
        actual[["Activity Level Schedule Name"]][[1L]],
        actual[["Activity Level Schedule Name"]][[2L]]
    )
    expect_false(identical(
        actual[["Activity Level Schedule Name"]][[1L]],
        actual[["Activity Level Schedule Name"]][[3L]]
    ))
    unchanged_cols <- setdiff(names(original), "Activity Level Schedule Name")
    expect_identical(
        original[, unchanged_cols, with = FALSE],
        actual[, unchanged_cols, with = FALSE]
    )
    expect_false("OtherEquipment" %in% ep$class_name())
    expect_false("ElectricEquipment" %in% ep$class_name())
    programs <- ep$to_table(class = "EnergyManagementSystem:Program")$value
    expect_true(any(grepl("IF TimeStepNum == 1", programs, fixed = TRUE)))
    expect_true(any(grepl("5.536", programs, fixed = TRUE)))
    expect_false(audit$source_results_consumed)
    ems <- conv__mode_audit(
        conv__conversion_options(destep_opts()),
        ems_provenance = audit$ems_provenance
    )$ems
    expect_equal(nrow(ems), 6L)
    expect_true(all(ems$purpose == "people_sensible_temperature_feedback"))
    expect_true(all(ems$requirement == "selected_target_state_approximation"))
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

    audit <- attr(idf, "conversion")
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
    expect_true(all(attr(idf, "ventilation")$DENSITY_BASIS == "standard"))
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
        audit <- attr(idf, "conversion")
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
        "objects",
        ventilation_density = "standard",
        ventilation_control = "target_prediction"
    )

    for (ver in targets) {
        idf <- suppressWarnings(to_idf(src, ver = ver, options = opts))
        audit <- attr(idf, "conversion")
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
        audit <- attr(idf, "conversion")
        expect_identical(audit$hvac$resolved, "none", info = ver)
        expect_identical(as.character(idf$version()), ver)
        expect_identical(audit$versions$generation, ver)
        expect_identical(audit$versions$transition, "none")
        expect_true(idf$is_valid(level = "final"), info = ver)
    }
})
