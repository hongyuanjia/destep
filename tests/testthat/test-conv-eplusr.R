test_that("conv__result wraps objects, facts, and audit with S3 class", {
    ep <- eplusr::empty_idf("23.1")
    objs <- conv__add(
        ep,
        "Schedule:Constant" := list(name = "S1", hourly_value = 1)
    )
    res <- conv__result(
        objects = objs,
        facts = list(table = data.table::data.table(ID = 1L)),
        audit = list(count = 1L)
    )
    expect_true(conv__is_result(res))
    expect_s3_class(res, "destep_conv_result")
    expect_false(conv__is_result(objs))
    expect_false(conv__is_result(NULL))
    expect_identical(res$objects, objs)
    expect_equal(res$facts$table$ID, 1L)
    expect_equal(res$audit$count, 1L)
})

test_that("conv__combine_outputs combines conv__result bundles and raw fragments cleanly", {
    ep <- eplusr::empty_idf("23.1")
    fragment <- conv__add(
        ep,
        "Schedule:Constant" := list(name = "Fragment", hourly_value = 1)
    )

    modern_objs <- conv__add(
        ep,
        "Schedule:Constant" := list(
            name = c("Modern A", "Modern B"),
            hourly_value = c(2, 3)
        )
    )
    modern <- conv__result(
        objects = modern_objs,
        facts = list(
            table = data.table::data.table(ID = c(2L, 3L)),
            tag = "keep_me"
        ),
        audit = list(note = "preserved")
    )
    empty_res <- conv__result(
        objects = NULL,
        facts = list(empty = TRUE),
        audit = list(note = "empty")
    )

    combined <- conv__combine_outputs(list(
        FRAGMENT = fragment,
        SKIP = NULL,
        EMPTY = empty_res,
        MODERN = modern
    ))

    expect_equal(nrow(combined$object), 3L)
    expect_identical(combined$object$rleid, 1:3)
    expect_identical(
        combined$value[field_name == "Name", value_chr],
        c("Fragment", "Modern A", "Modern B")
    )
    # Caller conv__result facts and audit remain intact and no hidden table
    # attribute is propagated onto the combined object list.
    expect_identical(modern$facts$tag, "keep_me")
    expect_identical(modern$audit$note, "preserved")
    expect_null(attr(combined, "table"))

    # conv__commit_outputs accepts both conv__result and combined lists.
    ep2 <- eplusr::empty_idf("23.1")
    conv__commit_outputs(ep2, modern)
    expect_identical(
        ep2$object_name("Schedule:Constant", simplify = TRUE),
        c("Modern A", "Modern B")
    )
    # Combining must not mutate caller-owned rleid values in place.
    expect_identical(modern$objects$object$rleid, 1:2)
})

test_that("conv__compile_records rebases multiple fragments and attaches comments", {
    ep <- eplusr::empty_idf("23.1")
    expect_null(conv__compile_records(ep, NULL))
    expect_null(conv__compile_records(ep, list(NULL, data.table::data.table())))

    rec1 <- data.table::data.table(
        id = c(1L, 1L, 2L, 2L),
        class = "Schedule:Constant",
        index = c(1L, 3L, 1L, 3L),
        value = c("S1", "1", "S2", "2")
    )
    rec1_snapshot <- data.table::copy(rec1)

    rec2 <- data.table::data.table(
        id = c(1L, 1L),
        class = "Schedule:Constant",
        index = c(1L, 3L),
        value = c("S3", "3")
    )
    bundle2 <- list(
        records = rec2,
        comments = data.table::data.table(
            id = 1L,
            comment = list(c("Line A", "Line B"))
        )
    )
    bundle1 <- list(
        records = rec1,
        comments = c("First comment", NA_character_)
    )

    compiled <- conv__compile_records(ep, list(bundle1, NULL, bundle2))
    expect_equal(nrow(compiled$object), 3L)
    expect_identical(compiled$object$rleid, 1:3)
    expect_identical(
        compiled$value[field_index == 1L, value_chr],
        c("S1", "S2", "S3")
    )
    expect_identical(compiled$object$comment[[1L]], "First comment")
    expect_null(compiled$object$comment[[2L]])
    expect_identical(compiled$object$comment[[3L]], c("Line A", "Line B"))
    # Caller-owned record tables must never be mutated by conv__load().
    expect_identical(rec1, rec1_snapshot)

    # Named list containing an element named "records" alongside another table
    # is treated as a multi-fragment list, not a single record bundle.
    multi_named <- conv__compile_records(
        ep,
        list(type_limits = rec1, records = rec2)
    )
    expect_equal(nrow(multi_named$object), 3L)

    # Comment validation errors on line breaks, mismatched length, unknown id.
    expect_error(
        conv__compile_records(
            ep,
            list(records = rec2, comments = "bad\nline")
        ),
        "line breaks"
    )
    expect_error(
        conv__compile_records(
            ep,
            list(records = rec1, comments = "only one")
        ),
        "did not match"
    )
    expect_error(
        conv__compile_records(
            ep,
            list(
                records = rec2,
                comments = data.table::data.table(id = 99L, comment = "x")
            )
        ),
        "not present"
    )
})

test_that("conv__combine_outputs mixes expanded objects and deferred records in order", {
    ep <- eplusr::empty_idf("23.1")
    rec_a <- data.table::data.table(
        id = c(1L, 1L),
        class = "Schedule:Constant",
        index = c(1L, 3L),
        value = c("RecA", "10")
    )
    obj_b <- conv__add(
        ep,
        "Schedule:Constant" := list(name = "ObjB", hourly_value = 20)
    )
    rec_c <- data.table::data.table(
        id = c(1L, 1L),
        class = "Schedule:Constant",
        index = c(1L, 3L),
        value = c("RecC", "30")
    )
    res_a <- conv__result(
        records = list(records = rec_a, comments = "Comment A"),
        facts = list(tag = "a")
    )
    res_both <- conv__result(
        objects = obj_b,
        records = rec_c,
        audit = list(tag = "bc")
    )

    # Missing ep errors clearly when unexpanded records are present.
    expect_error(
        conv__combine_outputs(list(res_a, res_both)),
        "'ep' must be provided"
    )

    # Pure records fast path.
    only_recs <- conv__combine_outputs(list(res_a, rec_c), ep = ep)
    expect_identical(
        only_recs$value[field_index == 1L, value_chr],
        c("RecA", "RecC")
    )
    expect_identical(only_recs$object$comment[[1L]], "Comment A")

    # Mixed path preserves exact input order: RecA -> ObjB -> RecC.
    mixed <- conv__combine_outputs(list(res_a, res_both), ep = ep)
    expect_identical(mixed$object$rleid, 1:3)
    expect_identical(
        mixed$value[field_index == 1L, value_chr],
        c("RecA", "ObjB", "RecC")
    )
    expect_identical(mixed$object$comment[[1L]], "Comment A")
    expect_null(mixed$object$comment[[2L]])

    # conv__commit_outputs directly commits a records-only conv__result().
    ep2 <- eplusr::empty_idf("23.1")
    conv__commit_outputs(ep2, res_a)
    expect_identical(
        ep2$object_name("Schedule:Constant", simplify = TRUE),
        "RecA"
    )
    expect_identical(ep2$object("RecA")$comment(), "Comment A")
})

test_that("conv__read_epw_lines builds a detached in-memory Epw and cleans up temp files", {
    expect_error(conv__read_epw_lines(character()), "non-empty character")
    expect_error(
        conv__read_epw_lines(c("a", NA_character_)),
        "non-empty character"
    )
    expect_error(conv__read_epw_lines(123L), "non-empty character")

    prefix <- sprintf("destep-epw-test-%d-", Sys.getpid())
    before <- list.files(tempdir(), pattern = paste0("^", prefix))

    lines <- epw__missing_template_lines()
    epw <- conv__read_epw_lines(lines, prefix = prefix)
    expect_s3_class(epw, "Epw")
    expect_null(epw$path())
    expect_equal(nrow(epw$data()), 24L)
    expect_equal(epw$location()$city, "DeST Template")

    # Temporary backing file is removed on success.
    expect_identical(
        list.files(tempdir(), pattern = paste0("^", prefix)),
        before
    )

    # Temporary backing file is also removed when eplusr parsing fails.
    expect_error(conv__read_epw_lines("NOT A VALID EPW", prefix = prefix))
    expect_identical(
        list.files(tempdir(), pattern = paste0("^", prefix)),
        before
    )
})

test_that("conv__spec_records and conv__records_from_specs match eager conv__add", {
    ep <- eplusr::empty_idf("23.1")

    # Empty / NULL / zero-row specs return NULL cleanly.
    expect_null(conv__spec_records(ep, "Zone", NULL))
    expect_null(conv__spec_records(ep, "Zone", data.table::data.table()))
    expect_null(
        conv__spec_records(
            ep,
            "Zone",
            list(name = character(), direction_of_relative_north = 0)
        )
    )
    expect_null(conv__records_from_specs(ep, NULL))
    expect_null(conv__records_from_specs(ep, list()))
    expect_null(
        conv__records_from_specs(
            ep,
            list(
                "Zone" = NULL,
                "Schedule:Constant" = list(
                    name = character(),
                    hourly_value = 1
                )
            )
        )
    )

    # Single-class vectorized spec with scalar recycling, interior NULL fields,
    # and trailing NULL field preserves exact field span & values of conv__add.
    zone_fields <- list(
        name = c("Zone A", "Zone B"),
        direction_of_relative_north = 0,
        x_origin = 0,
        y_origin = 0,
        z_origin = 0,
        type = NULL,
        multiplier = NULL,
        ceiling_height = c(3, 3.5),
        volume = c(30, 42),
        floor_area = NULL
    )
    eager_zone <- conv__add(ep, "Zone" := zone_fields)
    deferred_zone <- conv__spec_records(ep, "Zone", zone_fields)
    expect_s3_class(deferred_zone, "data.table")
    expect_identical(names(deferred_zone), c("id", "class", "index", "value"))
    compiled_zone <- conv__compile_records(ep, deferred_zone)
    expect_identical(compiled_zone$object, eager_zone$object)
    expect_identical(compiled_zone$value, eager_zone$value)
    expect_identical(
        conv__spec_records(ep, "Zone", zone_fields, compile = TRUE),
        compiled_zone
    )

    # Empty list() spec emits one default-filled object matching conv__add.
    eager_sim <- conv__add(ep, "SimulationControl" := list())
    compiled_sim <- conv__spec_records(
        ep,
        "SimulationControl",
        list(),
        compile = TRUE
    )
    expect_identical(compiled_sim$object, eager_sim$object)
    expect_identical(compiled_sim$value, eager_sim$value)

    # Exact IDD field names (from conv__idd_field_name), underscored names,
    # positional unnamed fields, and ..N fields all resolve cleanly.
    zone_field <- conv__idd_field_name(ep, "InternalMass", 3L)
    mass_fields <- c(
        list(name = c("M1", "M2"), construction_name = "C1"),
        stats::setNames(list(c("Zone A", "Zone B")), zone_field),
        list(surface_area = c(10, 20))
    )
    eager_mass <- conv__add(ep, "InternalMass" := mass_fields)
    compiled_mass <- conv__spec_records(
        ep,
        "InternalMass",
        mass_fields,
        compile = TRUE
    )
    expect_identical(compiled_mass$object, eager_mass$object)
    expect_identical(compiled_mass$value, eager_mass$value)

    pos_compiled <- conv__spec_records(
        ep,
        "Schedule:Constant",
        list("PosSched", ..3 = 42),
        compile = TRUE
    )
    pos_eager <- conv__add(
        ep,
        "Schedule:Constant" := list("PosSched", ..3 = 42)
    )
    expect_identical(pos_compiled$object, pos_eager$object)
    expect_identical(pos_compiled$value, pos_eager$value)

    # Multi-class specs with skipped NULL entries and duplicate class names
    # across distinct field schemas match eager conv__add() object-for-object.
    branch_short <- list(
        name = "Short Branch",
        component_1_object_type = "Pipe:Adiabatic",
        component_1_name = "Pipe 1",
        component_1_inlet_node_name = "N1",
        component_1_outlet_node_name = "N2"
    )
    branch_long <- list(
        name = "Long Branch",
        component_1_object_type = "Pipe:Adiabatic",
        component_1_name = "Pipe 2",
        component_1_inlet_node_name = "N3",
        component_1_outlet_node_name = "N4",
        component_2_object_type = "Pipe:Adiabatic",
        component_2_name = "Pipe 3",
        component_2_inlet_node_name = "N4",
        component_2_outlet_node_name = "N5"
    )
    sched_fields <- list(
        name = c("AlwaysOn", "AlwaysOff"),
        hourly_value = c(1, 0)
    )
    eager_multi <- conv__add(
        ep,
        "Schedule:Constant" := sched_fields,
        "Branch" := branch_short,
        "Branch" := branch_long
    )
    deferred_multi <- conv__records_from_specs(
        ep,
        list(
            "Schedule:Constant" = sched_fields,
            "Zone" = NULL,
            "Branch" = branch_short,
            "Branch" = branch_long
        )
    )
    compiled_multi <- conv__compile_records(ep, deferred_multi)
    expect_identical(compiled_multi$object, eager_multi$object)
    expect_identical(compiled_multi$value, eager_multi$value)

    # Validation errors on malformed specs.
    expect_error(
        conv__spec_records(
            ep,
            "Schedule:Constant",
            list(name = c("A", "B"), hourly_value = c(1, 2, 3))
        ),
        "Incompatible field vector lengths"
    )
    expect_error(
        conv__spec_records(
            ep,
            "Schedule:Constant",
            list(name = "A", Name = "B")
        ),
        "Duplicate field index"
    )
    expect_error(
        conv__spec_records(
            ep,
            "Schedule:Constant",
            list(name = list("A"))
        ),
        "atomic vector or NULL"
    )
    expect_error(
        conv__records_from_specs(ep, list(list(name = "A"))),
        "named list keyed by EnergyPlus class name"
    )
})

test_that("deferred spec and record comments isolate cross-class same-name objects by (id, class)", {
    ep <- eplusr::empty_idf("23.1")

    # Two distinct classes share the exact same object Name ("Shared Name").
    # Comment on Coil:Heating:Electric must never leak onto Branch or Zone.
    bundle <- conv__records_from_specs(
        ep,
        list(
            "Branch" = list(
                name = c("Shared Name", "Other Branch"),
                component_1_object_type = "Pipe:Adiabatic",
                component_1_name = c("P1", "P2"),
                component_1_inlet_node_name = c("In1", "In2"),
                component_1_outlet_node_name = c("Out1", "Out2")
            ),
            "Coil:Heating:Electric" = list(
                name = "Shared Name",
                availability_schedule_name = NULL,
                efficiency = 1,
                nominal_capacity = 5000,
                air_inlet_node_name = "CoilIn",
                air_outlet_node_name = "CoilOut"
            ),
            "Schedule:Constant" = list(
                name = "Shared Name",
                hourly_value = 1
            )
        ),
        comments = list(
            c("Branch comment only", NA_character_),
            list(c("Coil line 1", "Coil line 2")),
            NULL
        )
    )

    expect_true(conv__is_record_bundle(bundle))
    expect_identical(names(bundle$comments), c("id", "class", "comment"))
    expect_identical(bundle$comments$id, c(1L, 3L))
    expect_identical(
        bundle$comments$class,
        c("Branch", "Coil:Heating:Electric")
    )

    ep_commit <- eplusr::empty_idf("23.1")
    conv__commit_outputs(ep_commit, conv__result(records = bundle))
    expect_identical(
        ep_commit$object("Shared Name", class = "Branch")$comment(),
        "Branch comment only"
    )
    expect_null(ep_commit$object("Other Branch", class = "Branch")$comment())
    expect_identical(
        ep_commit$object(
            "Shared Name",
            class = "Coil:Heating:Electric"
        )$comment(),
        c("Coil line 1", "Coil line 2")
    )
    expect_null(
        ep_commit$object("Shared Name", class = "Schedule:Constant")$comment()
    )

    # Explicit data.frame(id, class, comment) with shared local id = 1L across
    # two classes in raw records isolates strictly by (id, class).
    raw_shared_id <- data.table::data.table(
        id = c(1L, 1L, 1L),
        class = c("Zone", "Schedule:Constant", "Schedule:Constant"),
        index = c(1L, 1L, 3L),
        value = c("SameName", "SameName", "1")
    )
    raw_bundle <- list(
        records = raw_shared_id,
        comments = data.table::data.table(
            id = c(1L, 1L),
            class = c("Zone", "Schedule:Constant"),
            comment = list("Zone note", "Schedule note")
        )
    )
    compiled_raw <- conv__compile_records(ep, raw_bundle)
    expect_identical(compiled_raw$object$comment[[1L]], "Zone note")
    expect_identical(compiled_raw$object$comment[[2L]], "Schedule note")

    # Missing class when multiple classes share an id errors clearly.
    expect_error(
        conv__compile_records(
            ep,
            list(
                records = raw_shared_id,
                comments = data.table::data.table(id = 1L, comment = "ambig")
            )
        ),
        "must include 'class'"
    )

    # Wrong class for a valid object id in conv__records_from_specs errors.
    expect_error(
        conv__records_from_specs(
            ep,
            list(
                "Zone" = list(name = "SameName"),
                "Schedule:Constant" = list(name = "SameName", hourly_value = 1)
            ),
            comments = data.table::data.table(
                id = 1L,
                class = "Schedule:Constant",
                comment = "wrong class"
            )
        ),
        "not present"
    )

    # Duplicate (id, class) comment keys error in both seams.
    expect_error(
        conv__compile_records(
            ep,
            list(
                records = raw_shared_id,
                comments = data.table::data.table(
                    id = c(1L, 1L),
                    class = c("Zone", "Zone"),
                    comment = c("A", "B")
                )
            )
        ),
        "duplicate object comment"
    )
    expect_error(
        conv__spec_records(
            ep,
            "Zone",
            list(name = "Z1"),
            comments = "bad\ncomment"
        ),
        "line breaks"
    )
})

test_that("conv__idd_field_name(s) caches per IDD version and supports extensible fields", {
    ep9 <- eplusr::empty_idf("9.0.1")
    ep23 <- eplusr::empty_idf("23.1")

    # Snapshot and isolate package cache for deterministic hit counting.
    old_keys <- ls(conv__idd_cache, all.names = TRUE)
    old_vals <- mget(old_keys, envir = conv__idd_cache)
    rm(list = old_keys, envir = conv__idd_cache)
    on.exit(
        {
            rm(
                list = ls(conv__idd_cache, all.names = TRUE),
                envir = conv__idd_cache
            )
            for (k in names(old_vals)) {
                conv__idd_cache[[k]] <- old_vals[[k]]
            }
        },
        add = TRUE
    )

    read_calls <- 0L
    orig_read <- conv__idd_read_class_schema
    testthat::local_mocked_bindings(
        conv__idd_read_class_schema = function(ep, class) {
            read_calls <<- read_calls + 1L
            orig_read(ep, class)
        }
    )

    # Cross-version lookups resolve version-specific names and cache per version.
    f9_a <- conv__idd_field_name(ep9, "InternalMass", 3L)
    f9_b <- conv__idd_field_name(ep9, "InternalMass", 3L)
    f9_multi <- conv__idd_field_names(ep9, "InternalMass", c(1L, 3L, 4L))
    expect_identical(f9_a, "Zone Name")
    expect_identical(f9_b, "Zone Name")
    expect_identical(
        f9_multi,
        c("Name", "Construction Name", "Zone Name", "Surface Area")[c(
            1L,
            3L,
            4L
        )]
    )
    expect_identical(read_calls, 1L)

    f23_a <- conv__idd_field_name(ep23, "InternalMass", 3L)
    f23_b <- conv__idd_field_names(ep23, "InternalMass", c(3L, 1L))
    expect_identical(f23_a, "Zone or ZoneList Name")
    expect_identical(f23_b, c("Zone or ZoneList Name", "Name"))
    expect_identical(read_calls, 2L)

    # Deferred spec assembly reuses the cached class schema without re-reading.
    rec23 <- conv__spec_records(
        ep23,
        "InternalMass",
        list(
            name = "M1",
            construction_name = "C1",
            zone_or_zonelist_name = "Z1",
            surface_area = 10
        )
    )
    expect_s3_class(rec23, "data.table")
    expect_identical(read_calls, 2L)

    # Extensible field beyond initial IDD group count expands & refreshes cache.
    ext_name <- conv__idd_field_name(ep23, "Branch", 50L)
    expect_identical(ext_name, "Component 12 Outlet Node Name")
    calls_after_ext <- read_calls
    expect_identical(conv__idd_field_name(ep23, "Branch", 50L), ext_name)
    expect_identical(read_calls, calls_after_ext)
})

test_that("conv__combine_outputs Fast Path 1 compiles mixed spec and raw records in one load without full-model reorder", {
    ep <- eplusr::empty_idf("23.1")

    res_spec <- conv__result(
        records = conv__spec_records(
            ep,
            "Zone",
            list(name = c("Z1", "Z2"), ceiling_height = c(3, 3.2)),
            comments = c("Zone 1 note", NA_character_)
        ),
        facts = list(n = 2L)
    )
    raw_sched <- data.table::data.table(
        id = c(1L, 1L),
        class = "Schedule:Constant",
        index = c(1L, 3L),
        value = c("RawSched", "1")
    )
    res_multi <- conv__result(
        records = list(
            raw = raw_sched,
            specs = conv__records_from_specs(
                ep,
                list(
                    "Schedule:Constant" = list(
                        name = "SpecSched",
                        hourly_value = 0.5
                    ),
                    "Building" = list(
                        name = "MainBldg",
                        north_axis = 15,
                        minimum_number_of_warmup_days = 6L
                    )
                ),
                comments = list(
                    NULL,
                    list(c("Building note 1", "Building note 2"))
                )
            )
        )
    )

    load_calls <- 0L
    in_load <- FALSE
    setorderv_outside_load <- 0L
    orig_load <- conv__load
    orig_setorderv <- data.table::setorderv
    testthat::local_mocked_bindings(
        conv__load = function(ep, ..., .env = parent.frame()) {
            load_calls <<- load_calls + 1L
            in_load <<- TRUE
            on.exit(in_load <<- FALSE, add = TRUE)
            orig_load(ep, ..., .env = .env)
        }
    )
    testthat::local_mocked_bindings(
        setorderv = function(
            x,
            cols = colnames(x),
            order = 1L,
            na.last = FALSE
        ) {
            if (!in_load) {
                setorderv_outside_load <<- setorderv_outside_load + 1L
            }
            orig_setorderv(x, cols = cols, order = order, na.last = na.last)
        },
        .package = "data.table"
    )

    # All inputs are deferred records (plus nested record list & NULL) ->
    # Fast Path 1 executes exactly 1 conv__load() pass with zero full-model
    # setorderv() in conv__combine_outputs(), in exact input order.
    combined <- conv__combine_outputs(
        list(
            ZONES = res_spec,
            EMPTY = NULL,
            EXTRA = list(
                conv__spec_records(
                    ep,
                    "Schedule:Constant",
                    list(name = "NestedSched", hourly_value = 2)
                )
            ),
            MULTI = res_multi
        ),
        ep = ep
    )

    expect_identical(load_calls, 1L)
    expect_identical(setorderv_outside_load, 0L)
    expect_equal(nrow(combined$object), 6L)
    expect_identical(combined$object$rleid, 1:6)
    expect_identical(
        combined$object$class_name,
        c(
            "Zone",
            "Zone",
            "Schedule:Constant",
            "Schedule:Constant",
            "Schedule:Constant",
            "Building"
        )
    )
    expect_identical(
        combined$value[field_index == 1L, value_chr],
        c("Z1", "Z2", "NestedSched", "RawSched", "SpecSched", "MainBldg")
    )
    expect_identical(combined$object$comment[[1L]], "Zone 1 note")
    expect_null(combined$object$comment[[2L]])
    expect_null(combined$object$comment[[3L]])
    expect_null(combined$object$comment[[4L]])
    expect_null(combined$object$comment[[5L]])
    expect_identical(
        combined$object$comment[[6L]],
        c("Building note 1", "Building note 2")
    )
})

test_that("conv__added_object_ids resolves legacy $changed, modern $modified, and empty payloads", {
    # Legacy eplusr payload ($changed only)
    expect_identical(
        conv__added_object_ids(list(changed = c(2L, 3L))),
        c(2L, 3L)
    )
    # Modern eplusr 0.18.0.9001+ payload ($modified only)
    expect_identical(
        conv__added_object_ids(list(modified = c(4L, 5L))),
        c(4L, 5L)
    )
    # Explicit $changed precedence when both fields are present
    expect_identical(
        conv__added_object_ids(list(changed = 2L, modified = 9L)),
        2L
    )
    # Empty or missing payloads resolve to zero-length integer vector
    expect_identical(conv__added_object_ids(NULL), integer())
    expect_identical(conv__added_object_ids(list()), integer())
    expect_identical(
        conv__added_object_ids(list(changed = integer())),
        integer()
    )
    expect_identical(
        conv__added_object_ids(list(modified = integer())),
        integer()
    )
})

test_that("conv__commit_outputs commits expanded and deferred bundles atomically across legacy and modern eplusr payloads", {
    # Real eplusr commit of pre-expanded object/value bundle preserves insertion
    # order, comments, unsaved state, UUID rotation, and serialized IDF output.
    ep_exp <- eplusr::empty_idf("23.1")
    uuid_exp_before <- eplusr::get_priv_env(ep_exp)$uuid()
    expect_false(ep_exp$is_unsaved())

    expanded <- conv__add(
        ep_exp,
        "Schedule:Constant" := list(
            name = c("FirstSched", "SecondSched"),
            hourly_value = c(1, 2)
        )
    )
    data.table::set(
        expanded$object,
        NULL,
        "comment",
        list("First expanded comment", c("Second line 1", "Second line 2"))
    )

    conv__commit_outputs(ep_exp, expanded)
    expect_true(ep_exp$is_unsaved())
    expect_false(identical(
        eplusr::get_priv_env(ep_exp)$uuid(),
        uuid_exp_before
    ))
    expect_identical(
        ep_exp$object_name("Schedule:Constant", simplify = TRUE),
        c("FirstSched", "SecondSched")
    )
    expect_identical(
        ep_exp$object("FirstSched")$comment(),
        "First expanded comment"
    )
    expect_identical(
        ep_exp$object("SecondSched")$comment(),
        c("Second line 1", "Second line 2")
    )
    idf_str_exp <- paste(ep_exp$to_string(header = FALSE), collapse = "\n")
    expect_true(grepl("First expanded comment", idf_str_exp, fixed = TRUE))
    expect_true(
        regexpr("FirstSched", idf_str_exp, fixed = TRUE) <
            regexpr("SecondSched", idf_str_exp, fixed = TRUE)
    )

    # Real eplusr commit of deferred long-table record bundle preserves order,
    # comments, unsaved state, and UUID rotation.
    ep_def <- eplusr::empty_idf("23.1")
    uuid_def_before <- eplusr::get_priv_env(ep_def)$uuid()
    rec_bundle <- list(
        records = data.table::data.table(
            id = c(1L, 1L, 2L, 2L, 3L),
            class = c(
                "Schedule:Constant",
                "Schedule:Constant",
                "Schedule:Constant",
                "Schedule:Constant",
                "Zone"
            ),
            index = c(1L, 3L, 1L, 3L, 1L),
            value = c("DefFirst", "10", "DefSecond", "20", "ZoneOne")
        ),
        comments = list("Deferred first", NULL, c("Zone note A", "Zone note B"))
    )

    conv__commit_outputs(ep_def, conv__result(records = rec_bundle))
    expect_true(ep_def$is_unsaved())
    expect_false(identical(
        eplusr::get_priv_env(ep_def)$uuid(),
        uuid_def_before
    ))
    expect_identical(
        ep_def$object_name("Schedule:Constant", simplify = TRUE),
        c("DefFirst", "DefSecond")
    )
    expect_identical(ep_def$object_name("Zone", simplify = TRUE), "ZoneOne")
    expect_identical(ep_def$object("DefFirst")$comment(), "Deferred first")
    expect_null(ep_def$object("DefSecond")$comment())
    expect_identical(
        ep_def$object("ZoneOne")$comment(),
        c("Zone note A", "Zone note B")
    )
    idf_str_def <- paste(ep_def$to_string(header = FALSE), collapse = "\n")
    expect_true(grepl("Zone note B", idf_str_def, fixed = TRUE))
    expect_true(
        regexpr("DefFirst", idf_str_def, fixed = TRUE) <
            regexpr("DefSecond", idf_str_def, fixed = TRUE)
    )

    # Empty and zero-row commits remain clean no-ops without flipping unsaved
    # state, rotating UUID, or altering objects.
    ep_noop <- eplusr::empty_idf("23.1")
    uuid_noop_before <- eplusr::get_priv_env(ep_noop)$uuid()
    zero_bundle <- list(
        object = expanded$object[0L],
        value = expanded$value[0L]
    )

    conv__commit_outputs(ep_noop, NULL)
    conv__commit_outputs(ep_noop, conv__result())
    conv__commit_outputs(ep_noop, zero_bundle)
    expect_false(ep_noop$is_unsaved())
    expect_identical(eplusr::get_priv_env(ep_noop)$uuid(), uuid_noop_before)
    expect_identical(ep_noop$object_id(), list(Version = 1L))

    # Exercise both legacy ($changed-only), modern ($modified-only), and empty
    # eplusr::add_idf_object() return payloads through conv__commit_outputs().
    orig_add <- eplusr::add_idf_object

    ep_legacy <- eplusr::empty_idf("23.1")
    legacy_input <- conv__add(
        ep_legacy,
        "Schedule:Constant" := list(name = "LegacySched", hourly_value = 5)
    )
    testthat::local_mocked_bindings(
        add_idf_object = function(...) {
            res <- orig_add(...)
            ids <- if (!is.null(res$changed)) res$changed else res$modified
            res$modified <- NULL
            res$changed <- ids
            res
        },
        .package = "eplusr"
    )
    conv__commit_outputs(ep_legacy, legacy_input)
    expect_true(ep_legacy$is_unsaved())
    expect_identical(
        ep_legacy$object_name("Schedule:Constant", simplify = TRUE),
        "LegacySched"
    )

    ep_modern <- eplusr::empty_idf("23.1")
    modern_input <- conv__add(
        ep_modern,
        "Schedule:Constant" := list(name = "ModernSched", hourly_value = 6)
    )
    testthat::local_mocked_bindings(
        add_idf_object = function(...) {
            res <- orig_add(...)
            ids <- if (!is.null(res$changed)) res$changed else res$modified
            res$changed <- NULL
            res$modified <- ids
            res
        },
        .package = "eplusr"
    )
    conv__commit_outputs(ep_modern, modern_input)
    expect_true(ep_modern$is_unsaved())
    expect_identical(
        ep_modern$object_name("Schedule:Constant", simplify = TRUE),
        "ModernSched"
    )

    ep_empty_add <- eplusr::empty_idf("23.1")
    uuid_empty_add <- eplusr::get_priv_env(ep_empty_add)$uuid()
    empty_input <- conv__add(
        ep_empty_add,
        "Schedule:Constant" := list(name = "SkippedSched", hourly_value = 7)
    )
    testthat::local_mocked_bindings(
        add_idf_object = function(idd_env, idf_env, ...) {
            list(
                object = idf_env$object,
                value = idf_env$value,
                reference = idf_env$reference,
                modified = integer()
            )
        },
        .package = "eplusr"
    )
    conv__commit_outputs(ep_empty_add, empty_input)
    expect_false(ep_empty_add$is_unsaved())
    expect_identical(eplusr::get_priv_env(ep_empty_add)$uuid(), uuid_empty_add)
    expect_identical(ep_empty_add$object_id(), list(Version = 1L))
})
