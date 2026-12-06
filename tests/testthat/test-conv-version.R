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

test_that("only active source features gate target versions and physical baselines", {
    con <- version_test__source()
    on.exit(DBI::dbDisconnect(con))
    # Non-physical HVAC emits directly at the normalized target version.
    expect_identical(
        as.character(conv__generation_version(con, "23.1")),
        "23.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(con, "23.1", hvac = "none")),
        "23.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(
            con,
            "23.1",
            hvac = "ideal_loads"
        )),
        "23.1.0"
    )
    # Physical HVAC keeps the maintained minimum feature baseline.
    expect_identical(
        as.character(conv__generation_version(con, "23.1", hvac = "physical")),
        "9.0.1"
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
        as.character(conv__generation_version(con, "23.1", hvac = "physical")),
        "9.1.0"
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
        as.character(conv__generation_version(con, "23.1", hvac = "physical")),
        "9.1.0"
    )
})

# The public eplusr updater must preserve external schedules, provenance and
# comments while adapting schemas; temporary IDF storage must not leak into
# the returned model's backing path or copy the user's CSV into temp storage.
test_that("upward transition preserves file dependencies and conversion metadata", {
    skip_if_not(all(c("9.1.0", "9.6.0") %in% eplusr::avail_eplus()))
    directory <- tempfile("destep-version-test-")
    dir.create(directory)
    on.exit(unlink(directory, recursive = TRUE))
    path <- file.path(normalizePath(directory), "schedule.csv")
    writeLines(rep("1", 8760), path)
    before <- tools::md5sum(path)
    model <- eplusr::empty_idf("9.1")
    model$add(
        Building = list(name = "Version fixture"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        ),
        `Schedule:File` = list(
            name = "External hourly input",
            file_name = path,
            column_number = 1,
            rows_to_skip_at_top = 0,
            number_of_hours_of_data = 8760,
            column_separator = "Comma",
            interpolate_to_timestep = "No",
            minutes_per_item = 60
        )
    )
    model$Version$comment("Source provenance comment")
    audit <- list(
        versions = list(generation = "9.1.0", target = "9.6.0"),
        schedules = list(files = path)
    )
    attr(model, "conversion") <- audit
    transitioned <- conv__transition(model, numeric_version("9.6.0"))
    expect_identical(as.character(transitioned$version()), "9.6.0")
    expect_true(transitioned$is_valid())
    expect_null(transitioned$path())
    expect_identical(attr(transitioned, "conversion"), audit)
    expect_identical(
        unname(unlist(transitioned$object("External hourly input")$value(
            "file_name"
        ))),
        path
    )
    expect_identical(tools::md5sum(path), before)
    expect_true(any(grepl(
        "Source provenance comment",
        unlist(transitioned$Version$comment()),
        fixed = TRUE
    )))
    expect_identical(list.files(directory), "schedule.csv")
})

test_that("optional blank equipment fractions use the documented unchanged default", {
    path <- tempfile(fileext = ".idf")
    on.exit(unlink(path))
    writeLines(
        c(
            "Version,23.1;",
            "Building,Transition fixture;",
            "GlobalGeometryRules,UpperLeftCorner,Counterclockwise,Relative;",
            "ZoneHVAC:IdealLoadsAirSystem,Ideal,,Supply;",
            "ZoneHVAC:EquipmentList,List,SequentialLoad,ZoneHVAC:IdealLoadsAirSystem,Ideal,1,1;"
        ),
        path
    )
    ep <- eplusr::read_idf(path)
    normalized <- conv__complete_equipment_lists(ep)
    expect_equal(nrow(normalized$validate()$incomplete_extensible), 0L)
    schedule <- normalized$to_table(class = "Schedule:Constant")
    expect_equal(
        as.numeric(schedule$value[schedule$field == "Hourly Value"]),
        1
    )
    lists <- normalized$to_table(class = "ZoneHVAC:EquipmentList")
    expect_equal(
        lists$value[lists$field == "Zone Equipment 1 Cooling Sequence"],
        "1"
    )
    expect_equal(
        lists$value[
            lists$field == "Zone Equipment 1 Heating or No-Load Sequence"
        ],
        "1"
    )
    expect_equal(
        lists$value[
            lists$field ==
                "Zone Equipment 1 Sequential Cooling Fraction Schedule Name"
        ],
        "destep Sequential Fraction One"
    )
    expect_equal(
        lists$value[
            lists$field ==
                "Zone Equipment 1 Sequential Heating Fraction Schedule Name"
        ],
        "destep Sequential Fraction One"
    )
    # Re-running on an already complete equipment list is a no-op.
    after <- normalized$to_table()
    expect_identical(
        conv__complete_equipment_lists(normalized)$to_table(),
        after
    )
    normalized$save(path, overwrite = TRUE)
    expect_true(eplusr::read_idf(path)$is_valid())
})

test_that("transition default completion preserves existing fractions and source names", {
    path <- tempfile(fileext = ".idf")
    on.exit(unlink(path))
    writeLines(
        c(
            "Version,23.1;",
            "Building,Transition fixture;",
            "GlobalGeometryRules,UpperLeftCorner,Counterclockwise,Relative;",
            "Schedule:Constant,Cooling half,,.5;",
            "Schedule:Constant,DESTEP SEQUENTIAL FRACTION ONE,,.25;",
            "ZoneHVAC:IdealLoadsAirSystem,Ideal,,Supply;",
            "ZoneHVAC:EquipmentList,List,SequentialLoad,ZoneHVAC:IdealLoadsAirSystem,Ideal,1,1,Cooling half;"
        ),
        path
    )
    source <- eplusr::read_idf(path)
    ep <- conv__complete_equipment_lists(source)
    fields <- ep$to_table(class = "ZoneHVAC:EquipmentList")
    expect_equal(
        fields$value[
            fields$field ==
                "Zone Equipment 1 Sequential Cooling Fraction Schedule Name"
        ],
        "Cooling half"
    )
    expect_equal(
        fields$value[
            fields$field ==
                "Zone Equipment 1 Sequential Heating Fraction Schedule Name"
        ],
        "destep Sequential Fraction One 1"
    )
    schedule <- ep$to_table(class = "Schedule:Constant")
    expect_equal(
        as.numeric(schedule$value[
            schedule$name == "DESTEP SEQUENTIAL FRACTION ONE" &
                schedule$field == "Hourly Value"
        ]),
        .25
    )
    expect_true(ep$is_valid())
})

# A dry-gain model starts at 9.0.1. Upgrading its four-field equipment group
# introduces optional fraction schedules; their blank default is constant one.
test_that("9.0 equipment transitions retain full sequential load fractions", {
    model <- eplusr::empty_idf("9.0.1")
    model$add(
        Building = list(name = "Dry gain fixture"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        ),
        `ZoneHVAC:IdealLoadsAirSystem` = list(
            name = "Ideal loads",
            zone_supply_air_node_name = "Supply node"
        ),
        `ZoneHVAC:EquipmentList` = list(
            name = "Equipment",
            load_distribution_scheme = "SequentialLoad",
            zone_equipment_1_object_type = "ZoneHVAC:IdealLoadsAirSystem",
            zone_equipment_1_name = "Ideal loads",
            zone_equipment_1_cooling_sequence = 1,
            zone_equipment_1_heating_or_no_load_sequence = 1
        )
    )
    before <- model$to_table()
    target <- conv__transition(model, numeric_version("23.1.0"))
    expect_true(target$is_valid())
    fields <- target$to_table(class = "ZoneHVAC:EquipmentList")
    fractions <- fields$value[grepl("Fraction Schedule Name$", fields$field)]
    expect_length(fractions, 2L)
    expect_false(anyNA(fractions))
    expect_length(unique(fractions), 1L)
    schedule <- target$to_table(which = unique(fractions))
    expect_equal(schedule$value[schedule$field == "Hourly Value"], "1")
    expect_equal(
        fields$value[
            fields$field %in%
                c(
                    "Zone Equipment 1 Cooling Sequence",
                    "Zone Equipment 1 Heating or No-Load Sequence"
                )
        ],
        c("1", "1")
    )
    expect_identical(model$to_table(), before)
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
        as.character(conv__generation_version(con, "9.0.1", hvac = "physical")),
        "9.0.1"
    )
    DBI::dbExecute(con, "INSERT INTO WINDOW VALUES (1,46,4,1,1,2)")
    expect_identical(
        as.character(conv__generation_version(con, "26.1")),
        "26.1.0"
    )
    expect_identical(
        as.character(conv__generation_version(con, "26.1", hvac = "physical")),
        "9.2.0"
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
        as.character(conv__generation_version(con, "26.1", hvac = "physical")),
        "9.2.0"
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

# Target prediction with standard density also emits directly at 26.1 and 26.2
# with zero transition hops.
test_that("direct target-version emission works for target_prediction on 26.1 and 26.2", {
    skip_on_cran()
    targets <- intersect(
        c("26.1.0", "26.2.0"),
        as.character(eplusr::avail_eplus())
    )
    skip_if(length(targets) == 0L, "EnergyPlus 26.1+ not installed.")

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
