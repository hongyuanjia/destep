# Construct a source relation with three windows of the same type but distinct
# material-area factors and ordered emissivities; geometry is deliberately absent.
window_test__performance_db <- function() {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        db,
        "WINDOW",
        data.frame(
            ID = 1:3,
            TYPE = 46L,
            WINDOW_CONSTRUCTION = 4L,
            K = c(1, 2, 1),
            SIDE1 = 1:3,
            SIDE2 = 4:6
        )
    )
    DBI::dbWriteTable(
        db,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = 46L,
            NAME = "Native two-layer",
            K = 1.9,
            SC = .883,
            LIGHT_TRANS_RATIO = .703,
            LIGHT_REFLECT_RATIO = .128,
            LAYER_NUM = 2L
        )
    )
    DBI::dbWriteTable(
        db,
        "SURFACE",
        data.frame(SURFACE_ID = 1:6, BLACKNESS = c(.84, .84, .2, .84, .84, .84))
    )
    db
}

test_that("native normal and fixed-60-degree optics agree with independently retained evidence", {
    # These constants were recovered and independently checked against original
    # PE instructions and native diffuse QT before the converter implementation.
    optical <- window__layer_optics(.883, 2L)
    expect_equal(
        unname(optical[c("tau", "rho", "diffuse_tau", "diffuse_alpha")]),
        c(
            .7515969409937324,
            .1380098240762757,
            .6100395965174817,
            .13129574489050247
        ),
        tolerance = 1e-12
    )
    expect_gt(optical[["nominal_tau"]], optical[["tau"]])
})

test_that("source angular branch and grazing endpoint preserve independent N2 evidence", {
    # Retained Python reconstruction from the native PE checks uses an explicit
    # per-layer absorption flux, independently of this R backward recurrence.
    expected <- rbind(
        c(.74674010936077295, .13723058000687838),
        c(.74200723722993178, .14159751114135555),
        c(.74097577549888072, .14223144649944885),
        c(.61003959651748174, .25866465859201571),
        c(.0056647250982294235, .93352465317546918),
        c(0, 1)
    )
    parameter <- window__layer_optics(.883, 2L)[["parameter"]]
    actual <- t(vapply(
        c(29, 30, 31, 60, 89, 90) * pi / 180,
        function(angle) unname(window__layer_angle(parameter, 2L, angle)),
        numeric(2L)
    ))
    expect_equal(actual, expected, tolerance = 1e-12)
    # A high, unreachable nominal SC retains the bounded source search rather
    # than rescaling the angle curve to hit .87*SC or an annual load target.
    expect_lt(window__layer_optics(1.2, 2L)[["tau"]], .87 * 1.2)
    for (sc in c(0, .1, .480459770114943, .883, 1.2)) {
        parameter <- window__layer_optics(sc, 2L)[["parameter"]]
        curve <- vapply(
            0:90 * pi / 180,
            function(angle) {
                window__layer_angle(parameter, 2L, angle)
            },
            numeric(2L)
        )
        expect_true(all(is.finite(curve)))
        expect_true(all(curve >= 0 & curve <= 1))
        expect_true(all(colSums(curve) <= 1 + 1e-12))
    }
})

test_that("single-layer N1 optical model matches Ticket 04 spectrometer evidence", {
    # Verified Ticket 04 N1 parameters and fixed-60-degree diffuse targets
    # from control-optics/report.md (3-interface stack: [1, 1.526, p, 1],
    # kL = [0, 0.0588, 0, 0]).
    cases <- list(
        list(
            sc = 0.30,
            param = 8.40674572666855,
            diff_tau = 0.26954548587147265,
            diff_alpha = 0.1093204059274051
        ),
        list(
            sc = 0.50,
            param = 4.796651159119953,
            diff_tau = 0.42466961356359617,
            diff_alpha = 0.09667354123824967
        ),
        list(
            sc = 0.70,
            param = 3.139222257863178,
            diff_tau = 0.5645271381653288,
            diff_alpha = 0.08527132279735816
        ),
        list(
            sc = 0.849425287356,
            param = 2.3108851997387765,
            diff_tau = 0.6637408772106898,
            diff_alpha = 0.07718268596387867
        ),
        list(
            sc = 0.85,
            param = 2.307687899605475,
            diff_tau = 0.6641640776329766,
            diff_alpha = 0.07714818353955122
        ),
        list(
            sc = 0.99,
            param = 1.5514893113760169,
            diff_tau = 0.767706828016139,
            diff_alpha = 0.06870661372626075
        )
    )
    for (case in cases) {
        opt <- window__layer_optics(case$sc, 1L)
        expect_equal(opt[["parameter"]], case$param, tolerance = 1e-12)
        expect_equal(opt[["diffuse_tau"]], case$diff_tau, tolerance = 1e-12)
        expect_equal(opt[["diffuse_alpha"]], case$diff_alpha, tolerance = 1e-12)
        expect_equal(
            unname(window__layer_angle(opt[["parameter"]], 1L, pi / 2)),
            c(0, 1)
        )
        curve <- vapply(
            0:90 * pi / 180,
            function(angle) window__layer_angle(opt[["parameter"]], 1L, angle),
            numeric(2L)
        )
        expect_true(all(is.finite(curve)))
        expect_true(all(curve >= 0 & curve <= 1))
        expect_true(all(colSums(curve) <= 1 + 1e-12))
    }
    # 30-degree normal-Fresnel kink: 29 deg differs from unpolarized 30 deg branch.
    p85 <- window__layer_optics(0.85, 1L)[["parameter"]]
    at_29 <- window__layer_angle(p85, 1L, 29 * pi / 180)
    at_30 <- window__layer_angle(p85, 1L, 30 * pi / 180)
    expect_gt(abs(at_29[["tau"]] - at_30[["tau"]]), 0.002)
    expect_error(
        window__layer_angle(2.0, 3L, 0),
        "Unsupported verified window layer count"
    )
})

test_that("only emitted N1/N2 source angle tables require the newer table schema", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    expect_identical(
        window__angle_generation_version(db, "26.1"),
        numeric_version("9.2.0")
    )
    expect_error(
        window__angle_generation_version(db, "9.1"),
        class = "destep_unsupported_window_angle_target"
    )
    glazing <- window__type_objects(window__type_performance(
        db
    ))$glazing
    expect_error(
        window__equivalent_objects(eplusr::empty_idf("9.1"), glazing),
        class = "destep_unsupported_window_angle_target"
    )
    # Single-layer N1 windows now also require 9.2.0 or newer.
    DBI::dbExecute(
        db,
        "UPDATE WINDOW_TYPE_DATA SET LAYER_NUM=1, K=5.7, SC=0.85"
    )
    expect_identical(
        window__angle_generation_version(db, "26.1"),
        numeric_version("9.2.0")
    )
    expect_error(
        window__angle_generation_version(db, "9.1"),
        class = "destep_unsupported_window_angle_target"
    )
    # The unsupported-layer fallback (e.g. N3) is unchanged; an unused N1/N2
    # catalogue row must not raise the generation version of actual N3 windows.
    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET LAYER_NUM=3, K=1.9")
    expect_null(window__angle_generation_version(db, "9.0.1"))
    DBI::dbExecute(db, "DELETE FROM WINDOW")
    expect_null(window__angle_generation_version(db, "9.0.1"))
})

test_that("source angle table order and references survive EnergyPlus serialization", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    ep <- eplusr::empty_idf("9.2")
    ep$add(
        Building = list(name = "Angle fixture"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        )
    )
    converted <- window__equivalent_objects(
        ep,
        window__type_objects(window__type_performance(db))$glazing
    )
    table <- conv__combine_outputs(list(converted))
    # Add all related classes together through the single eplusr commit seam so
    # the IDD validates every named curve and independent axis reference.
    conv__commit_outputs(ep, table)
    expect_true(ep$is_valid())
    fragment <- tempfile(fileext = ".idf")
    on.exit(unlink(fragment))
    ep$save(fragment, overwrite = TRUE)
    reread <- eplusr::read_idf(fragment)
    expect_true(reread$is_valid())
    objects <- reread$to_table()
    expect_true(all(
        objects$value[objects$field == "Optical Data Type"] ==
            "SpectralAndAngle"
    ))
    values <- reread$Table_Lookup[[1L]]$to_table()
    # Two wavelengths repeat within each angle; transposing these dimensions
    # used to produce valid IDF syntax but the wrong optical response.
    tau <- as.numeric(values$value[values$index >= 11L])
    expected <- vapply(
        0:90 * pi / 180,
        function(angle) {
            window__layer_angle(
                window__layer_optics(.883, 2L)[["parameter"]],
                2L,
                angle
            )[["tau"]]
        },
        numeric(1L)
    )
    expect_equal(tau, rep(expected, each = 2L), tolerance = 1e-12)
    expect_equal(length(tau), 182L)
    front <- reread$Table_Lookup[[2L]]$to_table()
    back <- reread$Table_Lookup[[3L]]$to_table()
    front <- as.numeric(front$value[front$index >= 11L])
    back <- as.numeric(back$value[back$index >= 11L])
    expect_equal(front, back)
    expect_true(all(tau + front <= 1 + 1e-12))
    angle <- reread$Table_IndependentVariable[[1L]]$to_table()
    wave <- reread$Table_IndependentVariable[[2L]]$to_table()
    expect_equal(as.numeric(angle$value[angle$index >= 11L]), 0:90)
    expect_equal(as.numeric(wave$value[wave$index >= 11L]), c(.1, 4))
    # Runtime 9.2/23.1 use output-unit validation for independent axes. Their
    # WindowManager still passes the first coordinate as degrees, independently
    # of this metadata; both axes must use the compatible Dimensionless value.
    expect_identical(angle$value[angle$field == "Unit Type"], "Dimensionless")
    expect_identical(wave$value[wave$field == "Unit Type"], "Dimensionless")
})

test_that("row K and ordered emissivities prevent incorrect same-type merging", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    source <- window__type_performance(db)
    source <- source[order(source$WINDOW_ID)]
    expect_true(all(source$DETAILED_EQUIVALENT))
    expect_equal(
        source$GLASS_RESISTANCE,
        c(.36845478947368415, .18422739473684208, .36845478947368415)
    )
    expect_equal(length(unique(source$TYPE_CONSTRUCTION_NAME)), 3L)
    object <- window__type_objects(source)
    expect_equal(nrow(object$glazing), 3L)
    expect_equal(nrow(object$construction), 6L)
    ep <- eplusr::empty_idf("9.2.0")
    converted <- window__equivalent_objects(ep, object$glazing)
    # All three variants share SC = 0.883: 6 deduplicated angular tables +
    # 6 normal/reverse WindowMaterial:Glazing objects = 12 objects total.
    expect_equal(nrow(converted$object), 12L)
    expect_equal(sum(converted$object$class_name == "Table:Lookup"), 3L)
    expect_equal(
        sum(converted$object$class_name == "WindowMaterial:Glazing"),
        6L
    )
    fields <- converted$value
    front <- fields[
        fields$field_name == "Front Side Infrared Hemispherical Emissivity",
        "value_num"
    ][[1L]]
    back <- fields[
        fields$field_name == "Back Side Infrared Hemispherical Emissivity",
        "value_num"
    ][[1L]]
    expect_equal(front, c(.84, .84, .84, .84, .2, .84))
    expect_equal(back, c(.84, .84, .84, .84, .84, .2))
    conductivity <- fields[fields$field_name == "Conductivity", "value_num"][[
        1L
    ]]
    expect_equal(
        conductivity,
        rep(
            c(.016284223116140367, .032568446232280734, .016284223116140367),
            each = 2L
        )
    )
    expect_false(any(
        converted$object$class_name == "WindowMaterial:SimpleGlazingSystem"
    ))
    DBI::dbExecute(db, "UPDATE SURFACE SET BLACKNESS=.84 WHERE SURFACE_ID=3")
    shared <- window__type_performance(db)
    expect_equal(length(unique(shared$TYPE_CONSTRUCTION_NAME)), 2L)
})

test_that("invalid saved row factors and emissivities are refused", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    for (invalid in c("0", "-1", "NULL")) {
        DBI::dbExecute(
            db,
            paste0("UPDATE WINDOW SET K=", invalid, " WHERE ID=2")
        )
        expect_error(
            window__type_performance(db),
            class = "destep_invalid_window_factor"
        )
    }
    DBI::dbExecute(db, "UPDATE WINDOW SET K=2 WHERE ID=2")
    DBI::dbExecute(db, "UPDATE SURFACE SET BLACKNESS=1.2 WHERE SURFACE_ID=3")
    expect_error(
        window__type_performance(db),
        class = "destep_invalid_window_emissivity"
    )
})

test_that("other layer counts remain an explicit aggregate approximation", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET LAYER_NUM=3")
    source <- window__type_performance(db)
    expect_false(any(source$DETAILED_EQUIVALENT))
    expect_equal(length(unique(source$TYPE_CONSTRUCTION_NAME)), 2L)
    expect_equal(
        source$GLASS_RESISTANCE[source$WINDOW_ID == 2L],
        (1 / 1.9 - 1 / 8.7 - 1 / 23.3) / 2
    )
    expect_true(all(is.finite(
        window__type_objects(source)$glazing$TARGET_U_FACTOR
    )))
})

test_that("saved visible fields do not control the verified positive N2 optics", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    DBI::dbExecute(
        db,
        paste(
            "UPDATE WINDOW_TYPE_DATA SET SC=.480459770114943,",
            "LIGHT_TRANS_RATIO=.78, LIGHT_REFLECT_RATIO=.8"
        )
    )
    source <- window__type_performance(db)
    expect_true(all(source$DETAILED_EQUIVALENT))
    expect_equal(source$SOURCE_LIGHT_TRANS_RATIO, rep(.78, 3L))
    expect_equal(source$SOURCE_LIGHT_REFLECT_RATIO, rep(.8, 3L))
    expect_equal(
        source$NORMAL_VISIBLE_TAU,
        rep(.418044085369104, 3L),
        tolerance = 1e-12
    )
    expect_equal(
        source$NORMAL_VISIBLE_RHO,
        rep(.471562679700904, 3L),
        tolerance = 1e-12
    )
    ep <- eplusr::empty_idf("9.2.0")
    fields <- window__equivalent_objects(
        ep,
        window__type_objects(source)$glazing
    )$value
    vt <- fields[
        fields$field_name == "Visible Transmittance at Normal Incidence",
        "value_num"
    ][[1L]]
    expect_equal(vt, rep(.418044085369104, 6L), tolerance = 1e-12)
    vr <- fields[
        grepl(
            "Side Visible Reflectance at Normal Incidence$",
            fields$field_name
        ),
        "value_num"
    ][[1L]]
    expect_equal(vr, rep(.471562679700904, 12L), tolerance = 1e-12)
    expect_true(all(grepl("not_used", source$SOURCE_VISIBLE_USAGE)))
    # Even nonphysical saved placeholders are metadata on this source branch.
    DBI::dbExecute(
        db,
        "UPDATE WINDOW_TYPE_DATA SET LIGHT_TRANS_RATIO=-2, LIGHT_REFLECT_RATIO=10"
    )
    changed <- window__type_performance(db)
    expect_equal(changed$NORMAL_VISIBLE_TAU, source$NORMAL_VISIBLE_TAU)
    expect_equal(changed$NORMAL_VISIBLE_RHO, source$NORMAL_VISIBLE_RHO)
    expect_equal(changed$GLASS_RESISTANCE, source$GLASS_RESISTANCE)
    expect_equal(changed$SOURCE_LIGHT_TRANS_RATIO, rep(-2, 3L))
    expect_equal(changed$SOURCE_LIGHT_REFLECT_RATIO, rep(10, 3L))
})

test_that("absent saved visible fields cannot block a complete positive N2 type", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    DBI::dbExecute(
        db,
        "ALTER TABLE WINDOW_TYPE_DATA DROP COLUMN LIGHT_TRANS_RATIO"
    )
    DBI::dbExecute(
        db,
        "ALTER TABLE WINDOW_TYPE_DATA DROP COLUMN LIGHT_REFLECT_RATIO"
    )
    source <- window__type_performance(db)
    expect_true(all(source$DETAILED_EQUIVALENT))
    expect_true(all(is.na(source$SOURCE_LIGHT_TRANS_RATIO)))
    expect_true(all(is.na(source$SOURCE_LIGHT_REFLECT_RATIO)))
    expect_equal(source$NORMAL_VISIBLE_TAU, source$NORMAL_SOLAR_TAU)
    expect_equal(source$NORMAL_VISIBLE_RHO, source$NORMAL_SOLAR_RHO)
})

test_that("positive N2 aggregate fallback retains SC-derived visible transmission", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    DBI::dbExecute(db, "UPDATE SURFACE SET BLACKNESS=0")
    source <- window__type_performance(db)
    expect_false(any(source$DETAILED_EQUIVALENT))
    # Losing a target emissivity representation does not change the native
    # thermal branch. Its exact film constant still applies to the fallback.
    expect_equal(
        source$GLASS_RESISTANCE,
        (1 / 1.9 - .157861) / c(1, 2, 1),
        tolerance = 1e-12
    )
    expect_equal(
        source$LIGHT_TRANS_RATIO,
        rep(window__layer_optics(.883, 2L)[["tau"]], 3L)
    )
    expect_equal(source$SOURCE_LIGHT_TRANS_RATIO, rep(.703, 3L))
    expect_true(all(is.na(source$NORMAL_SOLAR_TAU)))
    # Only the verified two-layer branch substitutes the saved visible input.
    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET LAYER_NUM=3")
    other <- window__type_performance(db)
    expect_equal(other$LIGHT_TRANS_RATIO, rep(.703, 3L))
    expect_true(all(is.na(other$NORMAL_VISIBLE_TAU)))
    expect_true(all(
        other$SOURCE_VISIBLE_USAGE == "unverified_native_visible_path"
    ))
    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET ID=-46, LAYER_NUM=2")
    DBI::dbExecute(db, "UPDATE WINDOW SET TYPE=-46")
    negative <- window__type_performance(db)
    expect_false(any(negative$DETAILED_EQUIVALENT))
    expect_equal(negative$LIGHT_TRANS_RATIO, rep(.703, 3L))
    expect_true(all(is.na(negative$NORMAL_VISIBLE_TAU)))
})

test_that("missing active window types cannot create an unverified stack fallback", {
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db))
    DBI::dbExecute(db, "DROP TABLE WINDOW_TYPE_DATA")
    expect_error(
        window__type_performance(db),
        "missing WINDOW_TYPE_DATA table or required fields"
    )
    # A different saved construction cannot silently replace active K/SC data.
    DBI::dbExecute(db, "UPDATE WINDOW SET WINDOW_CONSTRUCTION=100")
    expect_error(
        window__type_performance(db),
        "missing WINDOW_TYPE_DATA table or required fields"
    )
})

test_that("window__convert_constructions owns glazing objects, comments and warnings", {
    expect_identical(
        names(formals(window__convert_constructions)),
        c("dest", "ep", "compile")
    )
    db <- window_test__performance_db()
    on.exit(DBI::dbDisconnect(db), add = TRUE)

    # Detailed positive-TYPE N2 branch emits EquivalentGlazing + angle tables.
    detailed <- window__convert_constructions(db, eplusr::empty_idf("9.2.0"))
    expect_equal(nrow(detailed$effective_glazing), 3L)
    expect_equal(nrow(detailed$simple_glazing), 0L)
    expect_equal(nrow(detailed$construction), 6L)
    expect_equal(nrow(detailed$diagnostics), 3L)
    expect_length(detailed$comments, 0L)
    expect_setequal(
        unique(detailed$glazing$object$class_name),
        c(
            "Table:IndependentVariable",
            "Table:IndependentVariableList",
            "Table:Lookup",
            "WindowMaterial:Glazing"
        )
    )

    # Aggregate fallback branch emits SimpleGlazingSystem with IDF comments
    # and warns on EnergyPlus 9.0-9.3 targets.
    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET LAYER_NUM = 3")
    expect_warning(
        simple <- window__convert_constructions(db, eplusr::empty_idf("9.2.0")),
        "corrected in EnergyPlus 9.4"
    )
    expect_equal(nrow(simple$simple_glazing), 2L)
    expect_equal(nrow(simple$effective_glazing), 0L)
    expect_equal(nrow(simple$construction), 4L)
    expect_equal(
        unique(simple$glazing$object$class_name),
        "WindowMaterial:SimpleGlazingSystem"
    )
    expect_length(simple$comments, 2L)
    expect_equal(simple$glazing$object$comment, simple$comments)
    expect_true(all(vapply(
        simple$comments,
        function(lines) any(grepl("BLACKNESS", lines, fixed = TRUE)),
        logical(1L)
    )))

    # Approximate-window warning helper emits structured warning when non-empty.
    caught <- NULL
    withCallingHandlers(
        expect_true(window__warn_approximate(simple$diagnostics)),
        warning = function(cond) {
            caught <<- cond
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(caught, "destep_approximate_windows")
    expect_equal(caught$windows, simple$diagnostics)
    expect_no_warning(expect_false(window__warn_approximate(NULL)))
    expect_no_warning(expect_false(window__warn_approximate(
        data.table::data.table()
    )))

    # Missing WINDOW table yields a clean empty bundle.
    empty_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(empty_db), add = TRUE)
    empty_res <- window__convert_constructions(
        empty_db,
        eplusr::empty_idf("9.2.0")
    )
    expect_null(empty_res$glazing)
    expect_equal(nrow(empty_res$construction), 0L)
    expect_equal(nrow(empty_res$diagnostics), 0L)
})

test_that("window__type_performance maps multiple N2 types via fmatch and window__diagnostics reuses preloaded blackness", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db), add = TRUE)
    DBI::dbWriteTable(
        db,
        "WINDOW",
        data.frame(
            ID = 1:4,
            TYPE = c(10L, 20L, 10L, 30L),
            WINDOW_CONSTRUCTION = 1L,
            K = c(1, 1, 1.5, 1),
            SIDE1 = c(1L, 2L, 3L, 4L),
            SIDE2 = c(5L, 6L, 7L, 8L)
        )
    )
    DBI::dbWriteTable(
        db,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = c(10L, 20L, 30L),
            NAME = c("N2 Clear", "N2 LowE", "N3 Triple"),
            K = c(2.0, 1.6, 1.2),
            SC = c(0.85, 0.45, 0.50),
            LIGHT_TRANS_RATIO = c(0.75, 0.60, 0.65),
            LIGHT_REFLECT_RATIO = c(0.12, 0.18, 0.15),
            LAYER_NUM = c(2L, 2L, 3L)
        )
    )
    DBI::dbWriteTable(
        db,
        "SURFACE",
        data.frame(
            SURFACE_ID = 1:8,
            BLACKNESS = c(0.84, 0.84, 0.0, 0.84, 0.84, 0.20, 0.84, 0.84)
        )
    )

    perf <- window__type_performance(db)
    opt10 <- window__layer_optics(0.85, 2L)
    opt20 <- window__layer_optics(0.45, 2L)
    expect_identical(perf$DETAILED_EQUIVALENT, c(TRUE, TRUE, FALSE, FALSE))
    expect_equal(
        perf$NORMAL_VISIBLE_TAU[1:3],
        c(opt10[["tau"]], opt20[["tau"]], opt10[["tau"]])
    )
    expect_true(is.na(perf$NORMAL_VISIBLE_TAU[[4L]]))
    expect_equal(
        perf$NORMAL_SOLAR_TAU[1:2],
        c(opt10[["tau"]], opt20[["tau"]])
    )
    expect_true(all(is.na(perf$NORMAL_SOLAR_TAU[3:4])))

    # Dropping SURFACE proves window__diagnostics operates purely on preloaded columns.
    DBI::dbExecute(db, "DROP TABLE SURFACE")
    diag <- window__diagnostics(perf)
    expect_equal(diag$SIDE1_BLACKNESS, c(0.84, 0.84, 0.0, 0.84))
    expect_equal(diag$SIDE2_BLACKNESS, c(0.84, 0.20, 0.84, 0.84))

    # Rejects tables lacking preloaded blackness columns or with duplicate WINDOW_ID.
    no_blackness <- data.table::copy(perf)
    data.table::set(no_blackness, NULL, "SIDE1_BLACKNESS", NULL)
    expect_error(
        window__diagnostics(no_blackness),
        "Could not resolve one source face pair per WINDOW.ID"
    )
    dup_perf <- rbind(perf, perf[1L])
    expect_error(
        window__diagnostics(dup_perf),
        "Could not resolve one source face pair per WINDOW.ID"
    )
})

test_that("window__equivalent_objects deduplicates angular tables by SC across variants", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db), add = TRUE)
    DBI::dbWriteTable(
        db,
        "WINDOW",
        data.frame(
            ID = 1:3,
            TYPE = c(10L, 20L, 30L),
            WINDOW_CONSTRUCTION = 1L,
            K = c(1, 1.5, 1),
            SIDE1 = c(1L, 2L, 3L),
            SIDE2 = c(4L, 5L, 6L)
        )
    )
    DBI::dbWriteTable(
        db,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = c(10L, 20L, 30L),
            NAME = c("Type A", "Type B Same SC", "Type C Different SC"),
            K = c(2.0, 1.8, 1.6),
            SC = c(0.85, 0.85, 0.45),
            LAYER_NUM = c(2L, 2L, 2L)
        )
    )
    DBI::dbWriteTable(
        db,
        "SURFACE",
        data.frame(
            SURFACE_ID = 1:6,
            BLACKNESS = c(0.84, 0.20, 0.84, 0.84, 0.84, 0.84)
        )
    )

    ep <- eplusr::empty_idf("23.1")
    ep$add(
        Building = list(name = "SC Dedup"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        )
    )
    glazing <- window__type_objects(window__type_performance(db))$glazing
    expect_equal(nrow(glazing), 3L)

    converted <- window__equivalent_objects(ep, glazing)
    # 2 distinct SCs (0.85, 0.45) -> 2 * 6 = 12 angular table objects +
    # 3 * 2 = 6 glazing objects = 18 objects total.
    expect_equal(nrow(converted$object), 18L)
    expect_equal(
        sum(converted$object$class_name == "Table:IndependentVariable"),
        4L
    )
    expect_equal(
        sum(converted$object$class_name == "Table:IndependentVariableList"),
        2L
    )
    expect_equal(sum(converted$object$class_name == "Table:Lookup"), 6L)
    expect_equal(
        sum(converted$object$class_name == "WindowMaterial:Glazing"),
        6L
    )

    conv__commit_outputs(ep, converted)
    expect_true(ep$is_valid())
    glz_tbl <- ep$to_table(
        class = "WindowMaterial:Glazing",
        wide = TRUE,
        string_value = TRUE
    )
    tau_col <- "Window Glass Spectral and Incident Angle Transmittance Data Set Table Name"
    # Type A (rows 1-2) and Type B (rows 3-4) share SC = 0.85 -> same table.
    expect_identical(glz_tbl[[tau_col]][[1L]], glz_tbl[[tau_col]][[3L]])
    # Type C (rows 5-6) has SC = 0.45 -> distinct table.
    expect_false(identical(glz_tbl[[tau_col]][[1L]], glz_tbl[[tau_col]][[5L]]))
})

test_that("positive-TYPE N1 windows support detailed equivalent glazing, validation, and N1/N2 dedup isolation", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db), add = TRUE)
    DBI::dbWriteTable(
        db,
        "WINDOW",
        data.frame(
            ID = 1:4,
            TYPE = c(1L, 1L, 2L, 3L),
            WINDOW_CONSTRUCTION = 4L,
            K = c(1, 2, 1, 1),
            SIDE1 = 1:4,
            SIDE2 = 5:8
        )
    )
    DBI::dbWriteTable(
        db,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = c(1L, 2L, 3L),
            NAME = c("N1 Single 6mm", "N2 Double Equal SC", "N3 Triple"),
            K = c(5.7, 2.0, 1.2),
            SC = c(0.85, 0.85, 0.50),
            LIGHT_TRANS_RATIO = c(0.78, 0.78, 0.65),
            LIGHT_REFLECT_RATIO = c(0.80, 0.80, 0.15),
            LAYER_NUM = c(1L, 2L, 3L)
        )
    )
    DBI::dbWriteTable(
        db,
        "SURFACE",
        data.frame(
            SURFACE_ID = 1:8,
            BLACKNESS = c(0.85, 0.20, 0.85, 0.85, 0.85, 0.85, 0.85, 0.85)
        )
    )

    perf <- window__type_performance(db)
    perf <- perf[order(perf$WINDOW_ID)]
    expect_identical(perf$DETAILED_EQUIVALENT, c(TRUE, TRUE, TRUE, FALSE))
    expect_identical(
        perf$SOURCE_VISIBLE_USAGE,
        c(
            "not_used_in_verified_positive_N1_branch",
            "not_used_in_verified_positive_N1_branch",
            "not_used_in_verified_positive_N2_branch",
            "unverified_native_visible_path"
        )
    )
    expect_equal(
        perf$GLASS_RESISTANCE[1:3],
        c(
            1 / 5.7 - 0.157864,
            (1 / 5.7 - 0.157864) / 2,
            1 / 2.0 - 0.157861
        ),
        tolerance = 1e-12
    )
    opt_n1 <- window__layer_optics(0.85, 1L)
    opt_n2 <- window__layer_optics(0.85, 2L)
    expect_false(isTRUE(all.equal(opt_n1[["tau"]], opt_n2[["tau"]])))
    expect_equal(
        perf$NORMAL_SOLAR_TAU[1:3],
        c(opt_n1[["tau"]], opt_n1[["tau"]], opt_n2[["tau"]])
    )
    expect_equal(
        perf$NATIVE_DIFFUSE_TAU[1:3],
        c(
            opt_n1[["diffuse_tau"]],
            opt_n1[["diffuse_tau"]],
            opt_n2[["diffuse_tau"]]
        )
    )
    expect_equal(
        perf$NATIVE_DIFFUSE_ALPHA[1:3],
        c(
            opt_n1[["diffuse_alpha"]],
            opt_n1[["diffuse_alpha"]],
            opt_n2[["diffuse_alpha"]]
        )
    )

    ep <- eplusr::empty_idf("26.1")
    ep$add(
        Building = list(name = "N1 vs N2 Equal SC"),
        GlobalGeometryRules = list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            coordinate_system = "Relative"
        )
    )
    converted <- window__convert_constructions(db, ep, compile = TRUE)
    conv__commit_outputs(ep, converted$glazing)
    expect_true(ep$is_valid())
    glz_tbl <- ep$to_table(
        class = "WindowMaterial:Glazing",
        wide = TRUE,
        string_value = TRUE
    )
    # 2 N1 variants + 1 N2 variant -> 6 WindowMaterial:Glazing objects;
    # N1 and N2 share SC = 0.85 but emit distinct angular tables (2 * 3 = 6 Lookup tables).
    expect_equal(nrow(glz_tbl), 6L)
    expect_equal(length(ep$Table_Lookup), 6L)
    tau_col <- "Window Glass Spectral and Incident Angle Transmittance Data Set Table Name"
    # Two N1 variants share the N1 SC=0.85 table; N2 uses its own N2 SC=0.85 table.
    expect_identical(glz_tbl[[tau_col]][[1L]], glz_tbl[[tau_col]][[3L]])
    expect_false(identical(glz_tbl[[tau_col]][[1L]], glz_tbl[[tau_col]][[5L]]))

    # Verify ordered emissivities on N1 variant 2 (SIDE1=0.20, SIDE2=0.85).
    front_e <- as.numeric(glz_tbl[[
        "Front Side Infrared Hemispherical Emissivity"
    ]])
    back_e <- as.numeric(glz_tbl[[
        "Back Side Infrared Hemispherical Emissivity"
    ]])
    expect_equal(front_e[3:4], c(0.20, 0.85))
    expect_equal(back_e[3:4], c(0.85, 0.20))

    # N1 center-node thermal boundary comment is emitted on N1 objects.
    n1_comments <- converted$glazing$object$comment[
        converted$glazing$object$class_name == "WindowMaterial:Glazing"
    ][[1L]]
    expect_true(any(grepl("center-node", n1_comments, fixed = TRUE)))

    # Validate N1 K bounds [1e-6, 6.33456] and emissivity checks.
    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET K = 6.33456 WHERE ID = 1")
    at_max <- window__type_performance(db)
    expect_equal(at_max$GLASS_RESISTANCE[1:2], c(1e-6, 5e-7))

    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET K = 7.0 WHERE ID = 1")
    expect_error(window__type_performance(db), "6.33456")

    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET K = 1e-7 WHERE ID = 1")
    expect_error(window__type_performance(db), "6.33456")

    DBI::dbExecute(db, "UPDATE WINDOW_TYPE_DATA SET K = 5.7 WHERE ID = 1")
    DBI::dbExecute(
        db,
        "UPDATE SURFACE SET BLACKNESS = 1.2 WHERE SURFACE_ID = 1"
    )
    expect_error(
        window__type_performance(db),
        class = "destep_invalid_window_emissivity"
    )
    DBI::dbExecute(
        db,
        "UPDATE SURFACE SET BLACKNESS = 0.0 WHERE SURFACE_ID = 1"
    )
    zero_emiss <- window__type_performance(db)[order(WINDOW_ID)]
    expect_false(zero_emiss$DETAILED_EQUIVALENT[[1L]])
    expect_equal(
        zero_emiss$GLASS_RESISTANCE[[1L]],
        1 / 5.7 - 0.157864,
        tolerance = 1e-12
    )
    expect_equal(zero_emiss$LIGHT_TRANS_RATIO[[1L]], opt_n1[["tau"]])
})

test_that("window__warn_simple_glazing_version() emits destep_legacy_simple_glazing_defect inheriting destep_warning", {
    seen <- NULL
    withCallingHandlers(
        window__warn_simple_glazing_version(eplusr::empty_idf("9.0.1"), 1L),
        destep_warning = function(w) {
            seen <<- w
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(seen, "destep_legacy_simple_glazing_defect")
    expect_s3_class(seen, "destep_warning")
    expect_no_warning(
        window__warn_simple_glazing_version(eplusr::empty_idf("9.4.0"), 1L)
    )
})
