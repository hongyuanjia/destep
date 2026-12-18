test_that("solar modes retain source weights and unresolved window references", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db))
    DBI::dbWriteTable(
        db,
        "WINDOW",
        data.frame(ID = 1:3, SUN_TRANS_DIST_MODE = c(1L, 7L, NA_integer_))
    )
    DBI::dbWriteTable(
        db,
        "DIST_MODE",
        data.frame(
            DIST_MODE_ID = 1L,
            DIST_AIR = 0,
            DIST_ROOF = .167,
            DIST_FLOOR = .642,
            DIST_AROUND = .156
        )
    )
    audit <- solar__source_audit(db)
    expect_equal(audit$bindings$WINDOW_ID, 1:3)
    expect_equal(audit$bindings$SURFACE_WEIGHT_SUM[1L], .965)
    expect_equal(audit$bindings$DIST_FLOOR[1L], .642)
    expect_equal(
        audit$bindings$SOURCE_STATUS,
        c("saved_mode_retained_for_audit", "unresolved_mode", "unresolved_mode")
    )
    expect_true(all(is.na(audit$bindings$DIST_FLOOR[2:3])))
    warning <- NULL
    withCallingHandlers(
        window__warn_transmitted_solar_distribution(db),
        warning = function(condition) {
            warning <<- condition
            invokeRestart("muffleWarning")
        }
    )
    expect_s3_class(warning, "destep_unsupported_solar_distribution")
    expect_equal(warning$distributions, audit$bindings)
    comments <- solar__comments(audit)
    expect_true(any(grepl(
        "weights=0/0.167/0.642/0.156",
        comments,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "mode=7 status=unresolved_mode",
        comments,
        fixed = TRUE
    )))
    DBI::dbExecute(db, "UPDATE DIST_MODE SET DIST_FLOOR=-.1")
    expect_equal(
        solar__source_audit(db)$bindings$SOURCE_STATUS[1L],
        "invalid_source_weights"
    )
})

test_that("missing mode schema and no windows have stable transparent diagnostics", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db))
    DBI::dbWriteTable(db, "WINDOW", data.frame(ID = 1L))
    audit <- solar__source_audit(db)
    expect_equal(audit$bindings$SOURCE_STATUS, "missing_binding_field")
    expect_true(is.na(audit$bindings$MODE_ID))
    DBI::dbExecute(db, "DELETE FROM WINDOW")
    empty_audit <- solar__source_audit(db)
    expect_named(empty_audit, c("bindings", "receivers", "target", "limits"))
    expect_equal(nrow(empty_audit$bindings), 0L)
    expect_equal(nrow(empty_audit$receivers), 0L)
    expect_identical(
        names(empty_audit$receivers),
        c(
            "GROUP_ID",
            "ROOM_ID",
            "SURFACE_ID",
            "RAW_AREA",
            "AZIMUTH",
            "ROOM_COUNT",
            "FAMILY",
            "SCOPE"
        )
    )
    expect_identical(empty_audit$target, audit$target)
    expect_identical(empty_audit$limits, audit$limits)
    expect_length(solar__comments(empty_audit), 0L)
})

test_that("duplicate mode identities cannot disappear in an audit join", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db))
    DBI::dbWriteTable(
        db,
        "WINDOW",
        data.frame(ID = 1L, SUN_TRANS_DIST_MODE = 1L)
    )
    DBI::dbWriteTable(
        db,
        "DIST_MODE",
        data.frame(
            DIST_MODE_ID = c(1L, 1L),
            DIST_AIR = 0,
            DIST_ROOF = 0,
            DIST_FLOOR = 1,
            DIST_AROUND = 0
        )
    )
    expect_error(
        solar__source_audit(db),
        class = "destep_invalid_solar_distribution"
    )
})

test_that("receiver metadata includes native floor and roof room-face types", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db))
    DBI::dbWriteTable(
        db,
        "WINDOW",
        data.frame(
            ID = 872L,
            SUN_TRANS_DIST_MODE = 1L,
            SIDE1 = 873L,
            SIDE2 = 875L
        )
    )
    DBI::dbWriteTable(db, "ROOM", data.frame(ID = 199L, OF_ROOM_GROUP = 200L))
    DBI::dbWriteTable(
        db,
        "SURFACE",
        data.frame(
            SURFACE_ID = c(109L, 248L, 317L, 875L),
            OF_ROOM = 199L,
            TYPE = c(0L, 4L, 5L, 0L),
            AREA = c(21.6, 48, 48, 6),
            AZIMUTH = c(0, 999, -999, 270)
        )
    )
    DBI::dbWriteTable(
        db,
        "MAIN_ENCLOSURE",
        data.frame(SIDE1 = c(107L, 251L, 314L), SIDE2 = c(109L, 248L, 317L))
    )
    receivers <- solar__source_audit(db)$receivers
    expect_equal(nrow(receivers), 4L)
    expect_setequal(receivers$FAMILY, c("around", "floor", "roof"))
    expect_equal(sum(receivers$RAW_AREA), 123.6)
    expect_true(all(receivers$SCOPE == "single_room_group_saved_receivers"))
})

test_that("solar__audit attaches target Building solar distribution resolution and comments", {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(db), add = TRUE)

    dist_res <- list(
        requested = "auto",
        effective = "FullInteriorAndExterior",
        selection = "auto_convex",
        n_solar_zones = 2L,
        n_nonconvex_zones = 0L,
        zones = data.table::data.table(
            ZONE = c("Z1", "Z2"),
            CONVEX = c(TRUE, TRUE),
            REASON = c("convex", "convex"),
            MAX_OUTSIDE_DIST_M = c(0, 0)
        )
    )
    audit <- solar__audit(db, distribution = dist_res)
    expect_identical(
        audit$target,
        "EnergyPlus building-level solar algorithm (FullInteriorAndExterior)"
    )
    expect_identical(audit$distribution, dist_res)
    expect_true(any(grepl(
        "destep solar distribution: requested=auto; effective=FullInteriorAndExterior; selection=auto_convex; solar_zones=2; nonconvex_zones=0.",
        solar__comments(audit),
        fixed = TRUE
    )))

    # Explicit minimal_shadowing propagates cleanly into target label and comments.
    dist_min <- solar__distribution_record(
        requested = "minimal_shadowing",
        effective = "MinimalShadowing",
        selection = "explicit_option",
        n_solar_zones = 2L,
        n_nonconvex_zones = 1L,
        zones = dist_res$zones
    )
    audit_min <- solar__audit(db, distribution = dist_min)
    expect_identical(
        audit_min$target,
        "EnergyPlus building-level solar algorithm (MinimalShadowing)"
    )
    expect_identical(audit_min$distribution, dist_min)
    expect_true(any(grepl(
        "destep solar distribution: requested=minimal_shadowing; effective=MinimalShadowing; selection=explicit_option; solar_zones=2; nonconvex_zones=1.",
        solar__comments(audit_min),
        fixed = TRUE
    )))

    # Unevaluated distribution defaults to typed NAs and emits no summary line.
    uneval <- solar__coerce_distribution(NULL)
    expect_identical(uneval$requested, NA_character_)
    expect_identical(uneval$effective, NA_character_)
    expect_identical(uneval$selection, NA_character_)
    expect_identical(uneval$n_solar_zones, NA_integer_)
    expect_identical(uneval$n_nonconvex_zones, NA_integer_)
    expect_identical(nrow(uneval$zones), 0L)
    expect_identical(
        solar__comments(list(
            bindings = data.table::data.table(),
            distribution = uneval
        )),
        character()
    )
})
