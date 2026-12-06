# Isolate the 55-face room that exposed a cleanup-stage enclosure failure in
# the 26.1 prototype diagnostic. The CSV contains geometry only; synthetic
# self-references make this a non-repeated room without external dependencies.
surface_test__cleanup_room <- function() {
    surface <- data.table::fread(testthat::test_path(
        "fixture",
        "cleanup-junction-room.csv"
    ))
    value <- list(
        ID = surface$FACE,
        PLANE = surface$FACE,
        NAME = paste0("Face ", surface$FACE),
        OUTPUT_ID = as.character(surface$FACE),
        ORIGINAL_NAME = paste0("Face ", surface$FACE),
        ROOM = "Cleanup room",
        TYPE_SURFACE = 0L,
        SIDE = 1L,
        CONSTRUCTION = "Slab",
        BOUNDARY = "Surface",
        BOUNDARY_OBJECT = paste0("Face ", surface$FACE),
        STOREY_ID = 1L,
        STOREY_MULTIPLIER = 1L,
        AZIMUTH = 0.0,
        TILT = 90.0,
        PART = 1L,
        PART_COUNT = 1L
    )
    for (name in names(value)) {
        data.table::set(surface, j = name, value = value[[name]])
    }
    surface
}

# Create complete room-side metadata around a diagnostic outline.
closure_test__face <- function(
    id,
    x,
    y,
    z = 0,
    type = "Roof",
    boundary = "Outdoors"
) {
    data.table::data.table(
        ID = id,
        PLANE = id,
        NAME = paste0("Face ", id),
        ROOM = paste0("Room ", id),
        TYPE_SURFACE = 0L,
        TYPE = type,
        BOUNDARY = boundary,
        BOUNDARY_OBJECT = NA_character_,
        POINT_NO = seq_along(x) - 1L,
        POINT_X = x,
        POINT_Y = y,
        POINT_Z = z
    )
}

test_that("EnergyPlus-compatible closure accepts a harmless T-junction", {
    # One wall splits the roof's long edge at x=1. EnergyPlus inserts that
    # collinear point during its second closure pass, so no exported split is
    # required. Moving the point off the edge creates a genuine open shell.
    face <- function(name, type, coordinate) {
        data.table::data.table(
            ROOM = "Room",
            OUTPUT_ID = name,
            TYPE = type,
            POINT_NO = seq_len(nrow(coordinate)) - 1L,
            POINT_X = coordinate[, 1L],
            POINT_Y = coordinate[, 2L],
            POINT_Z = coordinate[, 3L]
        )
    }
    shell <- data.table::rbindlist(list(
        face(
            "Floor",
            "Floor",
            rbind(
                c(0, 0, 0),
                c(0, 1, 0),
                c(2, 1, 0),
                c(2, 0, 0)
            )
        ),
        face(
            "Roof",
            "Roof",
            rbind(
                c(0, 0, 1),
                c(2, 0, 1),
                c(2, 1, 1),
                c(0, 1, 1)
            )
        ),
        face(
            "Front",
            "Wall",
            rbind(
                c(0, 0, 0),
                c(2, 0, 0),
                c(2, 0, 1),
                c(1, 0, 1),
                c(0, 0, 1)
            )
        ),
        face(
            "Back",
            "Wall",
            rbind(
                c(2, 1, 0),
                c(0, 1, 0),
                c(0, 1, 1),
                c(2, 1, 1)
            )
        ),
        face(
            "Left",
            "Wall",
            rbind(
                c(0, 1, 0),
                c(0, 0, 0),
                c(0, 0, 1),
                c(0, 1, 1)
            )
        ),
        face(
            "Right",
            "Wall",
            rbind(
                c(2, 0, 0),
                c(2, 1, 0),
                c(2, 1, 1),
                c(2, 0, 1)
            )
        )
    ))

    expect_length(surface__energyplus_unclosed_rooms(shell), 0L)
    open_shell <- data.table::copy(shell)
    open_shell[OUTPUT_ID == "Front" & POINT_NO == 3L, POINT_Z := 0.95]
    expect_equal(surface__energyplus_unclosed_rooms(open_shell), "Room")
})

test_that("second-pass T-junction closure does not request extra cuts", {
    # Two front walls meet whole floor/roof edges halfway along their length.
    # This is a true T-junction, not a removable point within one source face.
    faces <- list(
        rbind(c(0, 0, 0), c(0, 1, 0), c(2, 1, 0), c(2, 0, 0)),
        rbind(c(0, 0, 1), c(2, 0, 1), c(2, 1, 1), c(0, 1, 1)),
        rbind(c(0, 0, 0), c(1, 0, 0), c(1, 0, 1), c(0, 0, 1)),
        rbind(c(1, 0, 0), c(2, 0, 0), c(2, 0, 1), c(1, 0, 1)),
        rbind(c(2, 1, 0), c(0, 1, 0), c(0, 1, 1), c(2, 1, 1)),
        rbind(c(0, 1, 0), c(0, 0, 0), c(0, 0, 1), c(0, 1, 1)),
        rbind(c(2, 0, 0), c(2, 1, 0), c(2, 1, 1), c(2, 0, 1))
    )
    shell <- data.table::rbindlist(lapply(seq_along(faces), function(index) {
        xyz <- faces[[index]]
        value <- closure_test__face(
            index,
            xyz[, 1L],
            xyz[, 2L],
            xyz[, 3L],
            type = c("Floor", "Roof", rep("Wall", 5L))[[index]]
        )
        data.table::set(value, j = "ROOM", value = "T junction")
        data.table::set(value, j = "OUTPUT_ID", value = as.character(index))
        value
    }))
    expect_length(surface__energyplus_unclosed_rooms(shell), 0L)
    diagnostic <- surface__energyplus_unclosed_rooms(shell, details = TRUE)
    expect_length(diagnostic$output_ids, 0L)
    expect_equal(diagnostic$defects, 0)
    expect_equal(diagnostic$first_defects, 0)
})

test_that("closure detects breaks exposed by removable vertex cleanup", {
    surface <- surface_test__cleanup_room()
    original <- data.table::copy(surface)
    expect_equal(surface__energyplus_unclosed_rooms(surface), "Cleanup room")
    expect_equal(surface, original)
    # A collapsed face must not be silently removed from the room inventory.
    collapsed <- surface[1:3]
    data.table::set(collapsed, j = "OUTPUT_ID", value = "Collapsed")
    data.table::set(collapsed, j = "POINT_X", value = c(0, 0.005, 0))
    data.table::set(collapsed, j = "POINT_Y", value = c(0, 0, 0.005))
    data.table::set(collapsed, j = "POINT_Z", value = 0.0)
    expect_equal(surface__energyplus_unclosed_rooms(collapsed), "Cleanup room")
    expect_length(surface__energyplus_unclosed_rooms(surface[0L]), 0L)
})

test_that("source-closed near-edge rooms are preserved with explicit diagnostics", {
    surface <- surface_test__cleanup_room()
    original <- data.table::copy(surface)
    before <- surface[, .(area = geom__polygon_area(.SD)), by = ID]
    expect_warning(
        repaired <- surface__preserve_boundaries(surface),
        class = "destep_geometry_closure_tolerance"
    )
    source_profile <- eplus_geom__profile()
    source_profile$closure_vertex_distance <- source_profile$plane_distance
    expect_length(
        surface__energyplus_unclosed_rooms(repaired, source_profile),
        0L
    )
    expect_equal(
        data.table::uniqueN(repaired$OUTPUT_ID),
        data.table::uniqueN(surface$OUTPUT_ID)
    )
    pieces <- repaired[,
        .(area = geom__polygon_area(.SD)),
        by = .(ID, OUTPUT_ID)
    ]
    after <- pieces[, .(area = sum(area)), by = ID]
    data.table::setorder(before, ID)
    data.table::setorder(after, ID)
    expect_equal(after, before, tolerance = 1e-8)
    expect_true(all(repaired$BOUNDARY == "Surface"))
    expect_true(all(repaired$BOUNDARY_OBJECT == repaired$NAME))
    expect_true(all(repaired$CONSTRUCTION == "Slab"))
    expect_true(all(repaired$STOREY_MULTIPLIER == 1L))
    expect_true(all(repaired$BOUNDARY_MODE == "source"))
    expect_equal(surface, original)
})

test_that("an independent open room does not pull source-closed rooms into repair", {
    closed <- surface_test__cleanup_room()
    open <- data.table::copy(closed[
        closed$OUTPUT_ID == closed$OUTPUT_ID[[1L]],
    ])
    data.table::set(open, j = "ROOM", value = "Actual gap")
    data.table::set(open, j = "OUTPUT_ID", value = "open-face")
    data.table::set(open, j = "NAME", value = "Open face")
    data.table::set(open, j = "BOUNDARY", value = "Outdoors")
    data.table::set(open, j = "BOUNDARY_OBJECT", value = NA_character_)
    visited <- character()
    split_edges <- surface__split_edges
    local_mocked_bindings(
        surface__split_edges = function(surface, all_coordinates, profile) {
            visited <<- c(visited, surface$ROOM[[1L]])
            split_edges(surface, all_coordinates, profile)
        },
        surface__local_cuts = function(face, profile) list()
    )
    profile <- eplus_geom__profile()
    profile$closure_vertex_distance <- profile$plane_distance
    expect_error(
        surface__repair_source_edges(
            rbind(closed, open),
            data.table::data.table(),
            profile
        ),
        "Actual gap"
    )
    expect_true(length(visited) > 0L)
    expect_true(all(visited == "Actual gap"))
})

test_that("closure cleanup cache and exact-then-tolerance dedup preserve parity", {
    surface <- surface_test__cleanup_room()
    profile <- eplus_geom__profile()
    source_profile <- profile
    source_profile$closure_vertex_distance <- profile$plane_distance

    # Shared cleanup cache across source and engine tolerances produces the
    # exact same diagnostics as independent uncached passes.
    cache <- new.env(hash = TRUE, parent = emptyenv())
    src_cached <- surface__energyplus_unclosed_rooms(
        surface,
        source_profile,
        details = TRUE,
        cleanup_cache = cache
    )
    eng_cached <- surface__energyplus_unclosed_rooms(
        surface,
        profile,
        details = TRUE,
        cleanup_cache = cache
    )
    expect_gt(length(ls(cache)), 0L)
    expect_equal(
        src_cached,
        surface__energyplus_unclosed_rooms(
            surface,
            source_profile,
            details = TRUE
        )
    )
    expect_equal(
        eng_cached,
        surface__energyplus_unclosed_rooms(surface, profile, details = TRUE)
    )

    # Tolerance clustering still merges vertices within 1 cm after exact dedup:
    # build a 6-face closed unit cube and perturb one corner by 5 mm on one face.
    cube_face <- function(id, x, y, z) {
        data.table::data.table(
            OUTPUT_ID = id,
            ROOM = "Box",
            TYPE = "Wall",
            POINT_X = x,
            POINT_Y = y,
            POINT_Z = z
        )
    }
    box <- data.table::rbindlist(list(
        cube_face("f1", c(0, 1, 1, 0), c(0, 0, 1, 1), c(0, 0, 0, 0)),
        cube_face("f2", c(0, 1, 1, 0), c(0, 0, 1, 1), c(1, 1, 1, 1)),
        cube_face("f3", c(0, 1, 1, 0), c(0, 0, 0, 0), c(0, 0, 1, 1)),
        cube_face("f4", c(0, 1, 1, 0), c(1, 1, 1, 1), c(0, 0, 1, 1)),
        cube_face("f5", c(0, 0, 0, 0), c(0, 1, 1, 0), c(0, 0, 1, 1)),
        cube_face("f6", c(1, 1, 1, 1), c(0, 1, 1, 0), c(0, 0, 1, 1))
    ))
    data.table::set(box, i = 9L, j = "POINT_X", value = 0.005)
    expect_length(surface__energyplus_unclosed_rooms(box, profile), 0L)
    expect_equal(
        surface__energyplus_unclosed_rooms(box, source_profile),
        "Box"
    )
})
