test_that("conv__update_names respects table dependencies", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(
            BUILDING_ID = 1L,
            NAME = "Building"
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1:2,
            NAME = c(".", ".")
        )
    )
    DBI::dbWriteTable(
        dest,
        "SURFACE",
        data.frame(
            SURFACE_ID = 11:12,
            NAME = c(".", "."),
            OF_ROOM = 1:2,
            TYPE = 0L
        )
    )
    DBI::dbWriteTable(
        dest,
        "MAIN_ENCLOSURE",
        data.frame(
            SIDE1 = 11:12,
            SIDE2 = c(NA_integer_, NA_integer_),
            KIND = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "OUTSIDE",
        data.frame(
            OUTSIDE_ID = integer(),
            NAME = character()
        )
    )
    DBI::dbWriteTable(
        dest,
        "GROUND",
        data.frame(
            GROUND_ID = integer(),
            NAME = character()
        )
    )
    DBI::dbWriteTable(
        dest,
        "SHADING",
        data.frame(
            ID = integer(),
            NAME = character()
        )
    )

    # The caller order is intentionally reversed; dependencies must win.
    conv__update_names(dest, c("SURFACE", "ROOM"))

    expect_equal(DBI::dbReadTable(dest, "ROOM")$NAME, c("Room", "Room 1"))
    expect_equal(
        DBI::dbReadTable(dest, "SURFACE")$NAME,
        c("Room Wall", "Room 1 Wall")
    )
})

test_that("conv__update_names prefixes storeys in multi-building models", {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "BUILDING",
        data.frame(
            BUILDING_ID = 1:2,
            NAME = c("North Building", "South Building")
        )
    )
    DBI::dbWriteTable(
        dest,
        "STOREY",
        data.frame(
            ID = 11:12,
            NAME = c(".", "."),
            NO = c(0L, 0L),
            OF_BUILDING = 1:2
        )
    )

    conv__update_names(dest, "STOREY")

    expect_equal(
        DBI::dbReadTable(dest, "STOREY")$NAME,
        c("North Building Storey 1", "South Building Storey 1")
    )
})

test_that("conv__add_objects expands one EnergyPlus class", {
    ep <- eplusr::empty_idf(23.1)
    values <- list(
        list(name = "First", hourly_value = 1),
        list(name = "Second", hourly_value = 2)
    )

    out <- conv__add_objects(NULL, ep, "Schedule:Constant", values)

    expect_equal(out$object$class_name, rep("Schedule:Constant", 2L))
    expect_equal(
        out$value[
            field_name == "Name",
            value_chr
        ],
        c("First", "Second")
    )
    expect_null(conv__add_objects(NULL, ep, "Schedule:Constant", list()))
})

test_that("EnergyPlus 9.0.1 object names remain executable", {
    ep <- eplusr::empty_idf("9.0.1")
    ep$add(
        Schedule_Constant = list(
            name = "全天开启",
            hourly_value = 1
        ),
        ThermostatSetpoint_SingleHeating = list(
            name = "供暖设定点",
            setpoint_temperature_schedule_name = "全天开启"
        )
    )

    conv__normalize_object_names(ep)

    objects <- unique(ep$to_table()[!is.na(name), .(id, name)])
    expect_false(any(grepl("[^\\x01-\\x7f]", objects$name, perl = TRUE)))
    setpoint <- ep$to_table(
        class = "ThermostatSetpoint:SingleHeating",
        wide = TRUE,
        string_value = TRUE
    )
    schedule <- ep$to_table(
        class = "Schedule:Constant",
        wide = TRUE,
        string_value = TRUE
    )
    expect_equal(
        setpoint[["Setpoint Temperature Schedule Name"]],
        schedule$Name
    )

    # Targeting EnergyPlus > 9.0.1 preserves UTF-8 names even when generated
    # from the 9.0.1 baseline.
    ep2 <- eplusr::empty_idf("9.0.1")
    ep2$add(Schedule_Constant = list(name = "全天开启", hourly_value = 1))
    conv__normalize_object_names(ep2, target_version = "23.1")
    expect_identical(
        ep2$object_name(class = "Schedule:Constant")[[1L]],
        "全天开启"
    )
})

test_that("to_idf() works", {
    skip_on_cran()
    eplusr::use_idd(23.1, "auto")
    ep <- eplusr::empty_idf(23.1)

    path <- ensure_dest_test_file()
    dest <- destep_test__unmultiplied_fixture()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    # can insert a comment about the original DeST version in `Version` comment
    expect_equal(
        conv__version_comment(dest, ep)$object$comment[[1]],
        "Converted from DeST v2.6"
    )

    # can update all necessary names before conversion
    conv__update_names(dest)
    expect_equal(DBI::dbReadTable(dest, "STOREY")$NAME, paste("Storey", 1:3))
    expect_true(any(grepl(
        "3-N-1 Wall",
        DBI::dbReadTable(dest, "SURFACE")$NAME
    )))
    expect_true(any(grepl(
        "DefaultOutside Wall",
        DBI::dbReadTable(dest, "SURFACE")$NAME
    )))
    expect_true(any(grepl(
        "DefaultGround Floor",
        DBI::dbReadTable(dest, "SURFACE")$NAME
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_OUTWALL")$CNAME,
        "ExtWall - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_INWALL")$CNAME,
        "IntWall - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_ROOF")$CNAME,
        "Roof - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_GROUNDFLOOR")$CNAME,
        "GroundFloor - "
    )))
    expect_true(all(startsWith(
        DBI::dbReadTable(dest, "SYS_MIDDLEFLOOR")$CNAME,
        "Ceiling - "
    )))

    # can convert 'Building'
    expect_type(bld <- building__convert(dest, ep), "list")
    expect_named(bld, c("object", "value"))
    expect_s3_class(attr(bld, "table"), "data.table")
    # can specify which building to extract
    expect_error(building__convert(dest, ep, TRUE), "integer or character")
    expect_equal(
        building__convert(dest, ep, 1),
        building__convert(dest, ep, "国管局1#")
    )

    # can convert 'Site:Location'
    expect_type(loc <- location__convert(dest, ep), "list")
    expect_named(loc, c("object", "value"))
    expect_s3_class(attr(loc, "table"), "data.table")
    expect_equal(loc$value$value_chr[[1L]], "DefaultEnvironment")

    # can convert 'Zone', 'ZoneList', 'ZoneGroup'
    expect_type(zn <- zone__convert(dest, ep), "list")
    expect_named(zn, c("object", "value"))
    expect_equal(
        unique(zn$object$class_name),
        c("Zone", "ZoneList", "ZoneGroup")
    )
    expect_s3_class(attr(zn, "table"), "data.table")

    # can convert 'Material', 'Construction'
    expect_type(const <- const__convert(dest, ep), "list")
    expect_named(const, c("object", "value"))
    # SC-derived N2 glazing replaces the former SimpleGlazing fallback in the
    # real fixture; construction order does not affect this object-class check.
    expect_setequal(
        unique(const$object$class_name),
        c(
            "Material",
            "WindowMaterial:Glazing",
            "Construction",
            "Table:IndependentVariable",
            "Table:IndependentVariableList",
            "Table:Lookup"
        )
    )
    expect_s3_class(attr(const, "table"), "data.table")

    # can convert 'BuildingSurface:Detailed'
    expect_type(surface <- surface__convert(dest, ep), "list")
    expect_named(surface, c("object", "value"))
    expect_setequal(
        unique(surface$object$class_name),
        c("BuildingSurface:Detailed", "SurfaceProperty:ConvectionCoefficients")
    )
    expect_s3_class(attr(surface, "table"), "data.table")

    # Preserve the exact source value so the integration assertion covers the
    # Access/SQLite numeric representation instead of a rounded decimal.
    expected_ground_reflectance <- as.numeric(
        DBI::dbGetQuery(
            dest,
            "SELECT GROUND_REFLECT_COEF FROM ENVIRONMENT"
        )$GROUND_REFLECT_COEF
    )

    # can convert a DeST model to a valid EnergyPlus model
    warnings <- character()
    idf <- withCallingHandlers(
        to_idf(dest, 23.1),
        warning = function(condition) {
            warnings <<- c(warnings, conditionMessage(condition))
            invokeRestart("muffleWarning")
        }
    )
    expect_true(any(grepl(
        "nominal SimpleGlazing K/SC approximation",
        warnings,
        fixed = TRUE
    )))
    expect_s3_class(idf, "Idf")
    expect_true(nrow(attr(idf, "conversion")$windows) > 0L)
    expect_false("window_optics" %in% names(attr(idf, "conversion")$options))
    expect_true("Table:Lookup" %in% idf$to_table()$class)
    expect_true(idf$is_valid())
    saved <- tempfile(fileext = ".idf")
    idf$save(saved)
    saved_lines <- readLines(saved, warn = FALSE)
    expect_true(any(grepl(
        "DeST TYPE=35;",
        saved_lines,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "Saved LIGHT_TRANS_RATIO=0.78 and LIGHT_REFLECT_RATIO=0.8 are not used",
        saved_lines,
        fixed = TRUE
    )))
    # Request the raw field table because eplusr versions differ in the default
    # shape returned by `$to_table()` for a one-object class.
    run_period <- idf$to_table(class = "RunPeriod", all = TRUE)
    expect_equal(run_period$value[run_period$field == "Name"], "Annual")
    expect_equal(
        run_period$value[
            run_period$field == "Day of Week for Start Day"
        ],
        "Monday"
    )
    timestep <- idf$to_table(class = "Timestep", all = TRUE)
    expect_equal(
        timestep$value[
            timestep$field == "Number of Timesteps per Hour"
        ],
        "12"
    )
    ground_reflectance <- idf$to_table(
        class = "Site:GroundReflectance",
        all = TRUE
    )
    expect_equal(
        as.numeric(ground_reflectance$value[
            grepl(
                "Ground Reflectance",
                ground_reflectance$field,
                fixed = TRUE
            )
        ]),
        rep(expected_ground_reflectance, 12L)
    )
    geometry_rules <- idf$to_table(class = "GlobalGeometryRules", all = TRUE)
    expect_equal(
        geometry_rules$value[
            geometry_rules$field == "Coordinate System"
        ],
        "Relative"
    )
    zone_geometry <- idf$to_table(class = "Zone", all = TRUE)
    expect_true(all(
        zone_geometry$value[
            zone_geometry$field %in%
                c(
                    "Direction of Relative North",
                    "X Origin",
                    "Y Origin",
                    "Z Origin"
                )
        ] ==
            0
    ))

    validity <- idf$validate()
    issue_count <- vapply(
        validity,
        function(issue) {
            if (is.data.frame(issue)) nrow(issue) else length(issue)
        },
        integer(1)
    )
    expect_equal(
        issue_count,
        setNames(rep(0L, length(issue_count)), names(issue_count))
    )
})
