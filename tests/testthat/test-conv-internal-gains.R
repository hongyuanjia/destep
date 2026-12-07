# Build a minimal ROOM/ROOM_TYPE_DATA fixture so individual gain families and
# options can be tested through internal_gains__convert() without geometry.
gains_test__database <- function(
    dist_air = 1,
    area = 10,
    o_max = 0,
    o_min = 0,
    o_per_area = 0L,
    o_heat = 60,
    o_damp = 0,
    l_max = 0,
    l_min = 0,
    l_per_area = 0L,
    l_heat_rate = 1,
    e_max = 0,
    e_min = 0,
    e_per_area = 0L,
    e_max_hum = 0,
    e_min_hum = 0
) {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(ID = 1L, NAME = "Room 101", AREA = area, TYPE = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(SCHEDULE_ID = 10L, NAME = "Occupancy")
    )
    DBI::dbWriteTable(
        dest,
        "DIST_MODE",
        data.frame(DIST_MODE_ID = 1L, DIST_AIR = dist_air)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            NAME = "Test Room Type",
            O_SCHEDULE = 10L,
            O_MAXNUMBER = o_max,
            O_MINNUMBER = o_min,
            O_HEAT_PER_PERSON = o_heat,
            O_DAMP_PER_PERSON = o_damp,
            O_PER_AREA = as.integer(o_per_area),
            O_DIST_MODE = 1L,
            L_SCHEDULE = 10L,
            L_MAXPOWER = l_max,
            L_MINPOWER = l_min,
            L_HEAT_RATE = l_heat_rate,
            L_PER_AREA = as.integer(l_per_area),
            L_DIST_MODE = 1L,
            E_SCHEDULE = 10L,
            E_MAXPOWER = e_max,
            E_MINPOWER = e_min,
            E_MAX_HUM = e_max_hum,
            E_MIN_HUM = e_min_hum,
            E_PER_AREA = as.integer(e_per_area),
            E_DIST_MODE = 1L
        )
    )
    dest
}

test_that("can convert internal gains", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room 101",
            AREA = 10,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 10L,
            NAME = "Always On"
        )
    )
    DBI::dbWriteTable(
        dest,
        "DIST_MODE",
        data.frame(
            DIST_MODE_ID = c(2L, 3L, 4L),
            DIST_AIR = c(0.5, 0.3, 0.7),
            DIST_AROUND = c(0.25, 0.28, 0.1),
            DIST_FLOOR = c(0.05, 0.35, 0.1),
            DIST_ROOF = c(0.2, 0.07, 0.1)
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            NAME = "Dense Office",
            O_SCHEDULE = 10L,
            O_MAXNUMBER = 0.15,
            O_MINNUMBER = 0.05,
            O_HEAT_PER_PERSON = 61,
            O_DAMP_PER_PERSON = 109,
            O_MIN_REQUIRE_FRESH_AIR = 30,
            O_PER_AREA = 1L,
            O_DIST_MODE = 2L,
            L_SCHEDULE = 10L,
            L_MAXPOWER = 12,
            L_MINPOWER = 2,
            L_HEAT_RATE = 0.9,
            L_PER_AREA = 1L,
            L_DIST_MODE = 3L,
            E_SCHEDULE = 10L,
            E_MAXPOWER = 20,
            E_MINPOWER = 0,
            E_MAX_HUM = 0,
            E_MIN_HUM = 0,
            E_PER_AREA = 1L,
            E_DIST_MODE = 4L
        )
    )
    # Keep conflicting drawing-marker values in the fixture so the assertions
    # below prove that ROOM_TYPE_DATA, rather than these rows, controls Calload.
    DBI::dbWriteTable(
        dest,
        "OCCUPANT_GAINS",
        data.frame(
            GAIN_ID = 101L,
            NAME = "Marker People",
            OF_ROOM = 1L,
            SCHEDULE = 10L,
            PER_AREA = 1L,
            MAXNUMBER = 0.2,
            MINNUMBER = 0,
            HEAT_PER_PERSON = 40,
            DAMP_PER_PERSON = 0.1,
            MIN_REQUIRE_FRESH_AIR = 25,
            DIST_MODE = 2L
        )
    )
    DBI::dbWriteTable(
        dest,
        "LIGHT_GAINS",
        data.frame(
            GAIN_ID = 102L,
            NAME = "Marker Lights",
            OF_ROOM = 1L,
            SCHEDULE = 10L,
            PER_AREA = 1L,
            MAXPOWER = 10,
            MINPOWER = 1,
            HEAT_RATE = 0.9,
            DIST_MODE = 3L
        )
    )
    DBI::dbWriteTable(
        dest,
        "EQUIPMENT_GAINS",
        data.frame(
            GAIN_ID = 103L,
            NAME = "Marker Equipment",
            OF_ROOM = 1L,
            SCHEDULE = 10L,
            PER_AREA = 1L,
            MAXPOWER = 40,
            MINPOWER = 0,
            MAX_HUM = 0,
            MIN_HUM = 0,
            DIST_MODE = 4L
        )
    )

    expect_warning(
        gains <- internal_gains__convert(dest, ep),
        class = "destep_unsupported_gain_distribution"
    )

    expect_true(conv__is_result(gains))
    expect_named(gains$objects, c("object", "value"))
    expect_equal(
        unique(gains$objects$object$class_name),
        c(
            "Schedule:Constant",
            "People",
            "OtherEquipment",
            "EnergyManagementSystem:Sensor",
            "EnergyManagementSystem:InternalVariable",
            "EnergyManagementSystem:Actuator",
            "EnergyManagementSystem:Program",
            "EnergyManagementSystem:ProgramCallingManager",
            "Lights",
            "ElectricEquipment"
        )
    )
    expect_equal(
        unique(gains$objects$value$value_chr[
            gains$objects$value$class_name == "People" &
                gains$objects$value$field_name == "Activity Level Schedule Name"
        ]),
        "People Sensible Heat 61 W"
    )
    activity_object <- gains$objects$value[
        class_name == "Schedule:Constant" &
            field_name == "Name" &
            value_chr == "People Sensible Heat 61 W",
        rleid
    ]
    expect_equal(
        gains$objects$value[
            rleid == activity_object & field_name == "Hourly Value",
            value_num
        ],
        61
    )
    expect_equal(
        unique(gains$objects$value$value_num[
            gains$objects$value$class_name == "People" &
                gains$objects$value$field_name == "Sensible Heat Fraction"
        ]),
        1
    )
    expect_equal(sum(gains$objects$object$class_name == "People"), 2L)
    expect_equal(
        gains$objects$value$value_chr[
            gains$objects$value$class_name == "People" &
                gains$objects$value$field_name ==
                    "Number of People Schedule Name"
        ],
        c("Always On", DEST_INTERNAL_GAIN_ALWAYS_ON)
    )
    expect_equal(
        gains$objects$value$value_num[
            gains$objects$value$class_name == "People" &
                gains$objects$value$field_name == "People per Floor Area"
        ],
        c(0.10, 0.05)
    )
    expect_equal(sum(gains$objects$object$class_name == "Lights"), 2L)
    expect_equal(
        gains$objects$value$value_chr[
            gains$objects$value$class_name == "Lights" &
                gains$objects$value$field_name == "Schedule Name"
        ],
        c("Always On", DEST_INTERNAL_GAIN_ALWAYS_ON)
    )
    expect_equal(
        gains$objects$value$value_num[
            gains$objects$value$class_name == "Lights" &
                grepl("Watts per .*Floor Area", gains$objects$value$field_name)
        ],
        c(10, 2)
    )
    expect_equal(
        unique(gains$objects$value$value_num[
            gains$objects$value$class_name == "Lights" &
                gains$objects$value$field_name == "Fraction Visible"
        ]),
        0
    )
    expect_equal(
        unique(gains$objects$value$value_num[
            gains$objects$value$class_name == "Lights" &
                gains$objects$value$field_name == "Fraction Replaceable"
        ]),
        0
    )

    # Nominal sensible inputs do not acquire a temperature-dependent correction;
    # the only People EMS serves the independent prescribed moisture source.
    expect_true(any(
        grepl(
            "Room 101 People Moisture",
            gains$objects$value$value_chr,
            fixed = TRUE
        ),
        na.rm = TRUE
    ))
    programs <- gains$objects$value[
        class_name == "EnergyManagementSystem:Program",
        value_chr
    ]
    expect_true(any(grepl("HgAirFnWTdb", programs), na.rm = TRUE))
    expect_false(any(
        grepl(
            "5.536|DeST_People_T_|Temperature Correction",
            gains$objects$value$value_chr
        ),
        na.rm = TRUE
    ))
    expect_equal(
        gains$objects$value[
            class_name == "EnergyManagementSystem:ProgramCallingManager" &
                field_name == "EnergyPlus Model Calling Point",
            value_chr
        ],
        "BeginZoneTimestepBeforeInitHeatBalance"
    )

    # A zero nominal heat input stays zero, without a cold-room heat correction.
    original <- DBI::dbReadTable(dest, "ROOM_TYPE_DATA")
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET O_HEAT_PER_PERSON=0,",
            "O_DAMP_PER_PERSON=0, L_MAXPOWER=0, L_MINPOWER=0,",
            "E_MAXPOWER=0, E_MINPOWER=0"
        )
    )
    zero <- internal_gains__convert(dest, ep)
    expect_equal(
        zero$objects$value[
            class_name == "People" & field_name == "Sensible Heat Fraction",
            value_num
        ],
        c(1, 1)
    )
    expect_equal(
        zero$objects$value[
            class_name == "Schedule:Constant" & field_name == "Hourly Value",
            value_num
        ],
        c(1, 0)
    )
    expect_false(any(grepl(
        "EnergyManagementSystem|OtherEquipment",
        zero$objects$object$class_name
    )))

    # Moisture remains an independent source after removing redistribution.
    DBI::dbExecute(dest, "UPDATE ROOM_TYPE_DATA SET E_MAX_HUM=1")
    wet <- internal_gains__convert(dest, ep)
    expect_true(any(
        grepl(
            "Room 101 Equipment Moisture",
            wet$objects$value$value_chr,
            fixed = TRUE
        ),
        na.rm = TRUE
    ))

    # Negative source counts/power must not disappear as inactive rows or
    # become an inflated max-minus-min source with its negative minimum lost.
    for (prefix in c("O", "L", "E")) {
        fields <- paste0(
            prefix,
            if (prefix == "O") {
                c("_MINNUMBER", "_MAXNUMBER")
            } else {
                c("_MINPOWER", "_MAXPOWER")
            }
        )
        for (basis in 0:1) {
            for (bounds in list(c(-1, 10), c(-2, -1), c(0, -1))) {
                row <- original
                row$O_MINNUMBER <- 0
                row$O_MAXNUMBER <- 0
                row$O_DAMP_PER_PERSON <- 0
                row$L_MINPOWER <- 0
                row$L_MAXPOWER <- 0
                row$E_MINPOWER <- 0
                row$E_MAXPOWER <- 0
                row$E_MAX_HUM <- 0
                row$E_MIN_HUM <- 0
                row[[fields[[1L]]]] <- bounds[[1L]]
                row[[fields[[2L]]]] <- bounds[[2L]]
                row[[paste0(prefix, "_PER_AREA")]] <- basis
                DBI::dbWriteTable(dest, "ROOM_TYPE_DATA", row, overwrite = TRUE)
                expect_error(internal_gains__convert(dest, ep), "nonnegative")
            }
        }
    }
})

test_that("lighting heat ratio preserves electricity and scales minimum and variable heat", {
    ep <- eplusr::empty_idf(23.1)
    dest <- gains_test__database(
        dist_air = 0.3,
        area = 10,
        l_max = 12,
        l_min = 2,
        l_per_area = 1L,
        l_heat_rate = 0.9
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    gains <- internal_gains__convert(dest, ep)
    expect_equal(
        gains$objects$value[
            class_name == "Lights" &
                grepl("Watts per .*Floor Area", field_name),
            value_num
        ],
        c(10, 2)
    )
    expect_equal(
        gains$objects$value[
            class_name == "OtherEquipment" & field_name == "Design Level",
            value_num
        ],
        c(-10, -2)
    )
    expect_equal(
        gains$objects$value[
            class_name == "OtherEquipment" & field_name == "Schedule Name",
            value_chr
        ],
        c("Occupancy", DEST_INTERNAL_GAIN_ALWAYS_ON)
    )
    expect_true(all(
        gains$objects$value[
            class_name == "OtherEquipment" & field_name == "Fuel Type",
            value_chr
        ] ==
            "None"
    ))
    expect_equal(
        gains$objects$value[
            class_name == "OtherEquipment" & field_name == "Fraction Radiant",
            value_num
        ],
        c(0.7, 0.7)
    )
    correction_levels <- gains$objects$value[
        class_name == "OtherEquipment" & field_name == "Design Level",
        value_num
    ]
    for (fraction in c(0, 0.25, 1)) {
        electric <- 10 * (2 + 10 * fraction)
        correction_power <- correction_levels[[1L]] *
            fraction +
            correction_levels[[2L]]
        expect_equal(electric + correction_power, 0.9 * electric)
    }

    # Unity heat ratio emits no OtherEquipment correction.
    DBI::dbExecute(dest, "UPDATE ROOM_TYPE_DATA SET L_HEAT_RATE=1")
    unity <- internal_gains__convert(dest, ep)
    expect_equal(sum(unity$objects$object$class_name == "OtherEquipment"), 0L)

    # Zero heat ratio with total lighting power cancels total electrical heat.
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET L_HEAT_RATE=0, L_PER_AREA=0,",
            "L_MAXPOWER=100, L_MINPOWER=20"
        )
    )
    zero <- internal_gains__convert(dest, ep)
    expect_equal(
        zero$objects$value[
            class_name == "OtherEquipment" & field_name == "Design Level",
            value_num
        ],
        c(-80, -20)
    )

    # Positive ratio above 1 on a minimum-only per-area lighting gain emits
    # positive thermal correction referencing the source room.
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET L_HEAT_RATE=1.2, L_PER_AREA=1,",
            "L_MAXPOWER=2, L_MINPOWER=2"
        )
    )
    above_unity <- internal_gains__convert(dest, ep)
    expect_equal(
        above_unity$objects$value[
            class_name == "OtherEquipment" & field_name == "Design Level",
            value_num
        ],
        4
    )
    expect_identical(
        above_unity$objects$value[
            class_name == "OtherEquipment" &
                field_name == "Zone or ZoneList or Space or SpaceList Name",
            value_chr
        ],
        "Room 101"
    )

    # Invalid room areas fail loudly when per-area heat correction is active.
    for (area in c(0, -1, NA_real_, Inf)) {
        DBI::dbExecute(
            dest,
            "UPDATE ROOM SET AREA = ?",
            params = list(area)
        )
        expect_error(
            internal_gains__convert(dest, ep),
            "requires a positive finite room area"
        )
    }
    DBI::dbExecute(dest, "UPDATE ROOM SET AREA = 10")

    # Invalid heat-to-electricity ratios are always rejected.
    for (invalid in c(NA_real_, Inf, -1)) {
        DBI::dbExecute(
            dest,
            "UPDATE ROOM_TYPE_DATA SET L_HEAT_RATE = ?",
            params = list(invalid)
        )
        expect_error(
            internal_gains__convert(dest, ep),
            "finite and non-negative"
        )
    }
})

test_that("internal gains resolve target zone-reference fields", {
    skip_if_not("9.0.1" %in% eplusr::avail_eplus())

    old <- eplusr::empty_idf("9.0.1")
    current <- eplusr::empty_idf(23.1)
    dest <- gains_test__database(
        dist_air = 1,
        area = 10,
        o_max = 0.1,
        o_min = 0,
        o_per_area = 1L,
        o_heat = 60,
        o_damp = 0,
        l_max = 10,
        l_min = 0,
        l_per_area = 1L,
        l_heat_rate = 1,
        e_max = 15,
        e_min = 0,
        e_per_area = 1L
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    old_gains <- internal_gains__convert(dest, old)
    current_gains <- internal_gains__convert(dest, current)

    for (class in c("People", "Lights", "ElectricEquipment")) {
        expect_identical(
            old_gains$objects$value[
                class_name == class & field_index == 2L,
                field_name
            ],
            "Zone or ZoneList Name"
        )
        expect_identical(
            current_gains$objects$value[
                class_name == class & field_index == 2L,
                field_name
            ],
            "Zone or ZoneList or Space or SpaceList Name"
        )
    }
    expect_true(
        "People per Zone Floor Area" %in%
            old_gains$objects$value[class_name == "People", field_name]
    )
    expect_true(
        "People per Floor Area" %in%
            current_gains$objects$value[class_name == "People", field_name]
    )
})

test_that("rejects internal gain minimum values above their maximum", {
    ep <- eplusr::empty_idf(23.1)
    cases <- list(
        list(
            args = list(o_max = 1, o_min = 2),
            pattern = "Room 101 People.*minimum.*exceeds maximum"
        ),
        list(
            args = list(l_max = 5, l_min = 6),
            pattern = "Room 101 Lights.*minimum.*exceeds maximum"
        ),
        list(
            args = list(e_max = 10, e_min = 11),
            pattern = "Room 101 Equipment.*minimum.*exceeds maximum"
        )
    )
    for (case in cases) {
        local({
            dest <- do.call(gains_test__database, case$args)
            on.exit(DBI::dbDisconnect(dest), add = TRUE)
            expect_error(internal_gains__convert(dest, ep), case$pattern)
        })
    }
})

test_that("equipment moisture preserves sensible gains and uses an unmetered source", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room 101",
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = 10L,
            NAME = "Always On"
        )
    )
    DBI::dbWriteTable(
        dest,
        "DIST_MODE",
        data.frame(
            DIST_MODE_ID = 4L,
            DIST_AIR = 0.7
        )
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            E_SCHEDULE = 10L,
            E_PER_AREA = 0L,
            E_MAXPOWER = 40,
            E_MINPOWER = 0,
            E_MAX_HUM = 0.2,
            E_MIN_HUM = 0,
            E_DIST_MODE = 4L
        )
    )

    gain <- internal_gains__convert(dest, ep)
    # Older targets lack the execution point needed to preserve source timing.
    expect_error(
        internal_gains__convert(
            dest,
            eplusr::empty_idf("9.0.1")
        ),
        "Nonzero equipment moisture requires EnergyPlus 9.1.0 or newer"
    )
    expect_equal(sum(gain$objects$object$class_name == "ElectricEquipment"), 1L)
    expect_equal(sum(gain$objects$object$class_name == "OtherEquipment"), 1L)
    expect_equal(
        gain$objects$value[
            class_name == "ElectricEquipment" &
                field_name == "Design Level",
            value_num
        ],
        40
    )
    expect_equal(
        gain$objects$value[
            class_name == "ElectricEquipment" &
                field_name == "Fraction Latent",
            value_num
        ],
        0
    )
    expect_equal(
        gain$objects$value[
            class_name == "OtherEquipment" &
                field_name == "Fuel Type",
            value_chr
        ],
        "None"
    )
    expect_equal(
        gain$objects$value[
            class_name == "OtherEquipment" &
                field_name == "Fraction Latent",
            value_num
        ],
        1
    )
    expect_equal(
        gain$objects$value[
            class_name == "OtherEquipment" &
                field_name %in% c("Fraction Radiant", "Fraction Lost"),
            value_num
        ],
        c(0, 0)
    )
    expect_equal(
        sum(
            gain$objects$object$class_name ==
                "EnergyManagementSystem:InternalVariable"
        ),
        0L
    )

    # A pure moisture source with a nonzero minimum must also be supported.
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET E_MAXPOWER=0, E_MINPOWER=0,",
            "E_MIN_HUM=0.1, E_PER_AREA=1"
        )
    )
    area_gain <- internal_gains__convert(dest, ep)
    expect_equal(
        area_gain$objects$value[
            class_name == "OtherEquipment" &
                field_name == "Design Level Calculation Method",
            value_chr
        ],
        "Watts/Area"
    )
    expect_equal(
        area_gain$objects$value[
            class_name == "EnergyManagementSystem:InternalVariable" &
                field_name == "Internal Data Type",
            value_chr
        ],
        "Zone Floor Area"
    )

    # Unsupported negative sources must not disappear through the ACTIVE filter.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET E_MAX_HUM=0, E_MIN_HUM=-0.1"
    )
    expect_error(
        internal_gains__convert(dest, ep),
        "Invalid ROOM_TYPE_DATA equipment moisture generation"
    )
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET E_MAX_HUM=0.1, E_MIN_HUM=0.2"
    )
    expect_error(
        internal_gains__convert(dest, ep),
        "MIN_HUM <= MAX_HUM"
    )

    # Zero-moisture equipment keeps its original older-version support.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET E_MAX_HUM=0, E_MIN_HUM=0, E_MAXPOWER=40"
    )
    dry_gain <- internal_gains__convert(
        dest,
        eplusr::empty_idf("9.0.1")
    )
    expect_equal(
        unique(dry_gain$objects$object$class_name),
        "ElectricEquipment"
    )
})

test_that("equipment moisture rejects non-finite and inverted source ranges", {
    ep <- eplusr::empty_idf(23.1)
    dest <- gains_test__database(e_max = 10)
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    for (pair in list(c(Inf, 0), c(0, -1), c(1, 2), c(-1, 0))) {
        DBI::dbExecute(
            dest,
            "UPDATE ROOM_TYPE_DATA SET E_MAX_HUM = ?, E_MIN_HUM = ?",
            params = list(pair[[1L]], pair[[2L]])
        )
        expect_error(
            internal_gains__convert(dest, ep),
            "Room 101 Equipment"
        )
    }

    # Access NULL retains the zero-source convention, while IEEE NaN (which
    # SQLite cannot persist distinctly from NULL) stays rejected by the guard.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET E_MAX_HUM = NULL, E_MIN_HUM = NULL"
    )
    expect_silent(internal_gains__convert(dest, ep))
    expect_error(
        internal_gains__assert_moisture_values(
            "Invalid moisture",
            NaN,
            0,
            error_prefix = "Invalid moisture"
        ),
        "Invalid moisture"
    )
})

test_that("detects effective moisture across internal-gain families", {
    dest <- gains_test__database(
        o_max = 0,
        o_min = 0,
        o_damp = 100,
        e_max_hum = 0,
        e_min_hum = 0
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    # Zero-occupancy people with nonzero damp do not trigger moisture.
    expect_false(internal_gains__has_moisture(dest))
    expect_false(internal_gains__has_moisture(dest, "people"))
    expect_false(internal_gains__has_moisture(dest, "equipment"))

    # Active people moisture raises combined and people-only checks only.
    DBI::dbExecute(dest, "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER = 2")
    expect_true(internal_gains__has_moisture(dest))
    expect_true(internal_gains__has_moisture(dest, "people"))
    expect_false(internal_gains__has_moisture(dest, "equipment"))

    # Equipment moisture raises combined and equipment-only checks independently.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER = 0, E_MAX_HUM = 0.2"
    )
    expect_true(internal_gains__has_moisture(dest))
    expect_false(internal_gains__has_moisture(dest, "people"))
    expect_true(internal_gains__has_moisture(dest, "equipment"))

    # Unreferenced room types do not raise moisture requirements.
    DBI::dbExecute(dest, "DELETE FROM ROOM")
    expect_false(internal_gains__has_moisture(dest))
})

test_that("attaches structured people records and moisture EMS provenance", {
    ep <- eplusr::empty_idf(23.1)
    dest <- gains_test__database(
        dist_air = 1,
        o_max = 4,
        o_min = 1,
        o_per_area = 0L,
        o_heat = 61,
        o_damp = 109,
        e_max = 20,
        e_min = 0,
        e_per_area = 0L,
        e_max_hum = 0.25,
        e_min_hum = 0
    )
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    nominal <- internal_gains__convert(dest, ep)
    expect_true(conv__is_result(nominal))
    records <- nominal$facts$people_records
    expect_s3_class(records, "data.table")
    expect_named(
        records,
        c(
            "zone_name",
            "people_name",
            "activity_schedule_name",
            "activity_level",
            "sensible_heat_fraction",
            "temperature_feedback"
        )
    )
    expect_equal(nrow(records), 2L)
    expect_identical(records$zone_name, c("Room 101", "Room 101"))
    expect_identical(
        records$people_name,
        c("Room 101 People", "Room 101 People Minimum")
    )
    expect_identical(
        records$activity_schedule_name,
        rep("People Sensible Heat 61 W", 2L)
    )
    expect_equal(records$activity_level, c(61, 61))
    expect_equal(records$sensible_heat_fraction, c(1, 1))
    expect_identical(records$temperature_feedback, c(FALSE, FALSE))

    prov <- nominal$audit$ems_provenance
    expect_s3_class(prov, "data.table")
    expect_named(
        prov,
        c("program", "purpose", "requirement", "zone_name", "object_name")
    )
    expect_identical(
        prov$program,
        c("DeST_People_Moisture_1_Control", "DeST_Moisture_1_Control")
    )
    expect_identical(prov$purpose, c("people_moisture", "equipment_moisture"))
    expect_identical(prov$requirement, c("source_input", "source_input"))
    expect_identical(prov$zone_name, c("Room 101", "Room 101"))
    expect_identical(
        prov$object_name,
        c("Room 101 People Moisture", "Room 101 Equipment Moisture")
    )

    # Temperature-feedback option binds feedback activity schedule names and
    # comments upfront so state controls never patch People after commit.
    feedback <- internal_gains__convert(
        dest,
        ep,
        options = destep_opts(occupant_sensible = "temperature_feedback")
    )
    expect_identical(
        feedback$objects$value[
            class_name == "People" &
                field_name == "Activity Level Schedule Name",
            value_chr
        ],
        rep("DeST_People_Feedback_1_Activity", 2L)
    )
    expect_false(
        "People Sensible Heat 61 W" %in%
            feedback$objects$value[
                class_name == "Schedule:Constant" & field_name == "Name",
                value_chr
            ]
    )
    fb_people_comments <- unlist(
        feedback$objects$object[class_name == "People", comment],
        use.names = FALSE
    )
    expect_false(any(grepl(
        "temperature feedback is not reproduced",
        fb_people_comments,
        fixed = TRUE
    )))
    expect_true(any(grepl(
        "Standalone EMS sensible feedback",
        fb_people_comments,
        fixed = TRUE
    )))
    expect_identical(
        feedback$facts$people_records$activity_schedule_name,
        rep("DeST_People_Feedback_1_Activity", 2L)
    )
    expect_identical(
        feedback$facts$people_records$temperature_feedback,
        c(TRUE, TRUE)
    )

    # Minimum-only occupancy emits a single People record.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER = 1, O_MINNUMBER = 1"
    )
    min_only <- internal_gains__convert(dest, ep)
    expect_identical(
        min_only$facts$people_records$people_name,
        "Room 101 People Minimum"
    )

    # Lights-only models return typed empty tables for both facts and audit.
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER = 0, O_MINNUMBER = 0,",
            "E_MAXPOWER = 0, E_MAX_HUM = 0, L_MAXPOWER = 10"
        )
    )
    lights_only <- internal_gains__convert(dest, ep)
    expect_equal(nrow(lights_only$facts$people_records), 0L)
    expect_equal(nrow(lights_only$audit$ems_provenance), 0L)
    expect_named(
        lights_only$facts$people_records,
        names(records)
    )
    expect_named(
        lights_only$audit$ems_provenance,
        names(prov)
    )
})

test_that("can convert internal gains from a real DeST model", {
    skip_on_cran()

    ep <- eplusr::empty_idf(23.1)
    src <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    path_tmp <- tempfile(fileext = ".sql")
    dest <- DBI::dbConnect(RSQLite::SQLite(), path_tmp)
    on.exit(
        {
            DBI::dbDisconnect(dest)
            unlink(path_tmp)
        },
        add = TRUE
    )
    RSQLite::sqliteCopyDatabase(src, dest)
    conv__update_names(dest)

    expect_warning(
        gains <- internal_gains__convert(dest, ep),
        class = "destep_unsupported_gain_distribution"
    )
    expected <- DBI::dbGetQuery(
        dest,
        "
        SELECT
            SUM(
                CASE WHEN T.O_MAXNUMBER > 0 OR T.O_MINNUMBER > 0
                    THEN 1 + (T.O_MINNUMBER > 0) ELSE 0 END
            ) AS PEOPLE,
            SUM(
                CASE WHEN T.L_MAXPOWER > 0 OR T.L_MINPOWER > 0
                    THEN 1 + (T.L_MINPOWER > 0) ELSE 0 END
            ) AS LIGHTS,
            SUM(
                CASE WHEN T.E_MAXPOWER > 0 OR T.E_MINPOWER > 0
                    THEN 1 + (T.E_MINPOWER > 0) ELSE 0 END
            ) AS EQUIPMENT
        FROM ROOM R
        INNER JOIN ROOM_TYPE_DATA T
        ON R.TYPE = T.ID
        "
    )

    expect_equal(
        sum(gains$objects$object$class_name == "People"),
        expected$PEOPLE[[1L]]
    )
    expect_equal(
        sum(gains$objects$object$class_name == "Lights"),
        expected$LIGHTS[[1L]]
    )
    expect_equal(
        sum(gains$objects$object$class_name == "ElectricEquipment"),
        expected$EQUIPMENT[[1L]]
    )
    expect_equal(unique(gains$facts$table$SOURCE_TABLE), "ROOM_TYPE_DATA")
    expect_equal(
        nrow(gains$facts$people_records),
        expected$PEOPLE[[1L]]
    )
    expect_equal(
        nrow(gains$audit$ems_provenance),
        sum(gains$objects$object$class_name == "EnergyManagementSystem:Program")
    )
    expect_identical(
        gains$facts$schedule_ids,
        c(1503L, 1581L, 1582L, 4618L, 4636L)
    )
})

test_that("shares one always-on Schedule:Constant across all minimum internal gains", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1L,
            NAME = "Room 101",
            AREA = 20,
            TYPE = 1L
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(SCHEDULE_ID = 10L, NAME = "Occupancy")
    )
    DBI::dbWriteTable(
        dest,
        "DIST_MODE",
        data.frame(DIST_MODE_ID = 1L, DIST_AIR = 1.0)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            NAME = "All Minimums",
            O_SCHEDULE = 10L,
            O_MAXNUMBER = 4,
            O_MINNUMBER = 1,
            O_HEAT_PER_PERSON = 60,
            O_DAMP_PER_PERSON = 0,
            O_PER_AREA = 0L,
            O_DIST_MODE = 1L,
            L_SCHEDULE = 10L,
            L_MAXPOWER = 100,
            L_MINPOWER = 20,
            L_HEAT_RATE = 1,
            L_PER_AREA = 0L,
            L_DIST_MODE = 1L,
            E_SCHEDULE = 10L,
            E_MAXPOWER = 200,
            E_MINPOWER = 50,
            E_MAX_HUM = 0,
            E_MIN_HUM = 0,
            E_PER_AREA = 0L,
            E_DIST_MODE = 1L
        )
    )

    gains <- internal_gains__convert(dest, ep)
    const_names <- gains$objects$value$value_chr[
        gains$objects$value$class_name == "Schedule:Constant" &
            gains$objects$value$field_name == "Name"
    ]
    expect_equal(sum(const_names == DEST_INTERNAL_GAIN_ALWAYS_ON), 1L)
    expect_equal(
        gains$objects$value$value_chr[
            gains$objects$value$class_name == "People" &
                gains$objects$value$field_name ==
                    "Number of People Schedule Name"
        ],
        c("Occupancy", DEST_INTERNAL_GAIN_ALWAYS_ON)
    )
    expect_equal(
        gains$objects$value$value_chr[
            gains$objects$value$class_name == "Lights" &
                gains$objects$value$field_name == "Schedule Name"
        ],
        c("Occupancy", DEST_INTERNAL_GAIN_ALWAYS_ON)
    )
    expect_equal(
        gains$objects$value$value_chr[
            gains$objects$value$class_name == "ElectricEquipment" &
                gains$objects$value$field_name == "Schedule Name"
        ],
        c("Occupancy", DEST_INTERNAL_GAIN_ALWAYS_ON)
    )
})

# A small source fixture isolates effective room-type references from unused
# distribution records and avoids invoking geometry or EnergyPlus simulation.
gains_test__distribution_source <- function() {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(dest, "ROOM", data.frame(ID = 1:2, TYPE = 1L))
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1:2,
            O_DIST_MODE = 2L,
            O_MINNUMBER = 0,
            O_MAXNUMBER = 1,
            O_HEAT_PER_PERSON = 62,
            L_DIST_MODE = 3L,
            L_MINPOWER = 0,
            L_MAXPOWER = 10,
            L_HEAT_RATE = 0.9,
            E_DIST_MODE = 4L,
            E_MINPOWER = 0,
            E_MAXPOWER = 20
        )
    )
    DBI::dbWriteTable(
        dest,
        "DIST_MODE",
        data.frame(
            DIST_MODE_ID = 2:5,
            DIST_AIR = c(0.5, 0.3, 0.7, 0),
            DIST_AROUND = c(0.25, 0.28, 0.1, 0),
            DIST_FLOOR = c(0.05, 0.35, 0.1, 1),
            DIST_ROOF = c(0.2, 0.07, 0.1, 0)
        )
    )
    dest
}

test_that("gain distribution diagnostics deduplicate effective source modes", {
    dest <- gains_test__distribution_source()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    before <- DBI::dbReadTable(dest, "DIST_MODE")
    seen <- NULL
    expect_true(withCallingHandlers(
        internal_gains__warn_surface_distribution(dest),
        destep_unsupported_gain_distribution = function(w) {
            seen <<- w
            invokeRestart("muffleWarning")
        }
    ))
    expect_s3_class(seen, "destep_unsupported_gain_distribution")
    expect_match(
        conditionMessage(seen),
        "DIST_AROUND, DIST_FLOOR and DIST_ROOF"
    )
    expect_equal(seen$distributions$GAIN_TYPE, c("E", "L", "O"))
    expect_equal(seen$distributions$DIST_MODE_ID, c(4L, 3L, 2L))
    expect_equal(nrow(seen$distributions), 3L)
    expect_equal(DBI::dbReadTable(dest, "DIST_MODE"), before)
})

test_that("unused and zero-sensible gain sources do not warn", {
    dest <- gains_test__distribution_source()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    # Type 2 retains positive gains, but no room selects it. People with no
    # sensible activity and lighting with zero thermal ratio are also excluded.
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE ROOM_TYPE_DATA SET O_HEAT_PER_PERSON=0, L_HEAT_RATE=0,",
            "E_MAXPOWER=0 WHERE ID=1"
        )
    )
    expect_silent(expect_false(internal_gains__warn_surface_distribution(dest)))
    DBI::dbExecute(dest, "DELETE FROM ROOM")
    expect_silent(expect_false(internal_gains__warn_surface_distribution(dest)))
})

test_that("all-convective and absent surface-family schemas do not warn", {
    dest <- gains_test__distribution_source()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE DIST_MODE SET DIST_AIR=1, DIST_AROUND=0, DIST_FLOOR=0,",
            "DIST_ROOF=0 WHERE DIST_MODE_ID IN (2,3,4)"
        )
    )
    expect_silent(expect_false(internal_gains__warn_surface_distribution(dest)))
    DBI::dbExecute(dest, "ALTER TABLE DIST_MODE DROP COLUMN DIST_FLOOR")
    expect_silent(expect_false(internal_gains__warn_surface_distribution(dest)))
})

test_that("reduced gain-family schemas retain the applicable diagnostic", {
    dest <- gains_test__distribution_source()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(dest, "ALTER TABLE ROOM_TYPE_DATA DROP COLUMN L_HEAT_RATE")
    DBI::dbExecute(
        dest,
        "ALTER TABLE ROOM_TYPE_DATA DROP COLUMN O_HEAT_PER_PERSON"
    )
    expect_warning(
        internal_gains__warn_surface_distribution(dest),
        "mode\\(s\\) \\[4\\]",
        class = "destep_unsupported_gain_distribution"
    )
})

# A minimal active room type isolates source ownership and units without a
# large model whose other changes could mask a conversion error.
input_test__database <- function() {
    db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    DBI::dbWriteTable(
        db,
        "ROOM",
        data.frame(ID = 1L, NAME = "Input room", TYPE = 1L, AREA = 20)
    )
    DBI::dbWriteTable(
        db,
        "SCHEDULE_YEAR",
        data.frame(SCHEDULE_ID = 1L, NAME = "Source schedule")
    )
    DBI::dbWriteTable(
        db,
        "DIST_MODE",
        data.frame(DIST_MODE_ID = 1L, DIST_AIR = 0.87654321)
    )
    DBI::dbWriteTable(
        db,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            O_SCHEDULE = 1L,
            O_MAXNUMBER = 2,
            O_MINNUMBER = 0.5,
            O_PER_AREA = 0L,
            O_HEAT_PER_PERSON = 61,
            O_DAMP_PER_PERSON = 109,
            O_MIN_REQUIRE_FRESH_AIR = 0,
            O_DIST_MODE = 1L,
            L_SCHEDULE = 1L,
            L_MAXPOWER = 10,
            L_MINPOWER = 0,
            L_PER_AREA = 0L,
            L_HEAT_RATE = 1,
            L_DIST_MODE = 1L,
            E_SCHEDULE = 1L,
            E_MAXPOWER = 20,
            E_MINPOWER = 0,
            E_PER_AREA = 0L,
            E_MAX_HUM = 0,
            E_MIN_HUM = 0,
            E_DIST_MODE = 1L
        )
    )
    db
}

test_that("source radiant fractions retain all input digits", {
    db <- input_test__database()
    on.exit(DBI::dbDisconnect(db))
    ep <- eplusr::empty_idf("23.1")
    gains <- internal_gains__convert(db, ep)
    for (class in c("People", "Lights", "ElectricEquipment")) {
        values <- gains$objects$value
        actual <- values$value_num[
            values$class_name == class & values$field_name == "Fraction Radiant"
        ]
        expect_true(length(actual) > 0)
        expect_equal(
            actual,
            rep(1 - 0.87654321, length(actual)),
            tolerance = 1e-14
        )
    }
})

test_that("people mass source preserves counts units and version restrictions", {
    db <- input_test__database()
    on.exit(DBI::dbDisconnect(db))
    # Isolate occupant gains so zero-occupancy assertions check the full module.
    DBI::dbExecute(db, "UPDATE ROOM_TYPE_DATA SET L_MAXPOWER=0, E_MAXPOWER=0")
    ep <- eplusr::empty_idf("23.1")
    gain <- internal_gains__convert(db, ep)
    values <- gain$objects$value
    lines <- values$value_chr[
        values$class_name == "EnergyManagementSystem:Program"
    ]
    expect_true(any(grepl("SET MassRate =", lines, fixed = TRUE)))
    expect_true(any(grepl("@HgAirFnWTdb", lines, fixed = TRUE)))
    # Frozen kg/s coefficients from 0.5 and (2-0.5) persons at 109 g/h/person.
    expect_true(
        sprintf(
            "SET MassRate = %.17g + %.17g * DeST_People_Moisture_1_Schedule",
            0.5 * 109 / 1000 / 3600,
            1.5 * 109 / 1000 / 3600
        ) %in%
            lines
    )
    expect_equal(
        values$value_num[
            values$class_name == "People" &
                values$field_name == "Sensible Heat Fraction"
        ],
        c(1, 1)
    )
    expect_equal(
        values$value_chr[
            values$class_name == "OtherEquipment" &
                values$field_name == "Fuel Type"
        ],
        "None"
    )
    expect_error(
        internal_gains__convert(db, eplusr::empty_idf("9.0.1")),
        "Nonzero people moisture requires EnergyPlus 9.1"
    )

    DBI::dbExecute(
        db,
        "UPDATE ROOM_TYPE_DATA SET O_PER_AREA=1, O_MAXNUMBER=0.1, O_MINNUMBER=0.025"
    )
    area <- internal_gains__convert(db, ep)
    expect_true(
        "SET MassRate = MassRate * DeST_People_Moisture_1_Area" %in%
            area$objects$value$value_chr
    )
    for (invalid in c(Inf, -1)) {
        DBI::dbExecute(
            db,
            "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON = ?",
            params = list(invalid)
        )
        expect_error(
            internal_gains__convert(db, ep),
            "Invalid O_DAMP_PER_PERSON"
        )
    }
    expect_error(
        internal_gains__assert_moisture_values(
            "Bad source",
            NaN,
            error_prefix = "Invalid O_DAMP_PER_PERSON"
        ),
        "Invalid O_DAMP_PER_PERSON"
    )
    DBI::dbExecute(db, "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON=0")
    dry <- internal_gains__convert(db, eplusr::empty_idf("9.0.1"))
    expect_false(any(dry$objects$object$class_name == "OtherEquipment"))
    DBI::dbExecute(db, "UPDATE ROOM_TYPE_DATA SET O_MAXNUMBER=0, O_MINNUMBER=0")
    expect_null(internal_gains__convert(db, ep))
})

test_that("vectorized internal gains handle mixed total and per-area methods", {
    ep <- eplusr::empty_idf("23.1")
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(
            ID = 1:2,
            NAME = c("Total Room", "Area Room"),
            AREA = c(20, 30),
            TYPE = 1:2
        )
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(SCHEDULE_ID = 1L, NAME = "Occ")
    )
    DBI::dbWriteTable(
        dest,
        "DIST_MODE",
        data.frame(DIST_MODE_ID = 1L, DIST_AIR = 0.6)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1:2,
            NAME = c("Total Type", "Area Type"),
            O_SCHEDULE = 1L,
            O_MAXNUMBER = c(4, 0.2),
            O_MINNUMBER = c(1, 0),
            O_HEAT_PER_PERSON = c(60, 65),
            O_DAMP_PER_PERSON = c(0, 0),
            O_PER_AREA = c(0L, 1L),
            O_DIST_MODE = 1L,
            L_SCHEDULE = 1L,
            L_MAXPOWER = c(100, 10),
            L_MINPOWER = c(0, 2),
            L_HEAT_RATE = c(0.8, 0.9),
            L_PER_AREA = c(0L, 1L),
            L_DIST_MODE = 1L,
            E_SCHEDULE = 1L,
            E_MAXPOWER = c(200, 15),
            E_MINPOWER = c(50, 0),
            E_MAX_HUM = c(0, 0),
            E_MIN_HUM = c(0, 0),
            E_PER_AREA = c(0L, 1L),
            E_DIST_MODE = 1L
        )
    )

    res <- internal_gains__convert(dest, ep)
    expect_true(conv__is_result(res))
    vals <- res$objects$value
    expect_equal(
        vals[class_name == "People" & field_name == "Name", value_chr],
        c("Total Room People", "Total Room People Minimum", "Area Room People")
    )
    expect_equal(
        res$facts$people_records$people_name,
        c("Total Room People", "Total Room People Minimum", "Area Room People")
    )
    expect_equal(
        vals[
            class_name == "OtherEquipment" & field_name == "Design Level",
            value_num
        ],
        c(-20, -24, -6)
    )
})

test_that("internal_gains__convert reports exact consumed schedule_ids across variable, minimum-only, and moisture paths", {
    ep <- eplusr::empty_idf(23.1)
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    DBI::dbWriteTable(
        dest,
        "ROOM",
        data.frame(ID = 1L, NAME = "Room 1", AREA = 20, TYPE = 1L)
    )
    DBI::dbWriteTable(
        dest,
        "SCHEDULE_YEAR",
        data.frame(
            SCHEDULE_ID = c(11L, 12L, 13L, 99L),
            NAME = c("Occ", "Light", "Equip", "Unused Template")
        )
    )
    DBI::dbWriteTable(
        dest,
        "DIST_MODE",
        data.frame(DIST_MODE_ID = 1L, DIST_AIR = 1.0)
    )
    DBI::dbWriteTable(
        dest,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = c(1L, 2L),
            NAME = c("Active", "Unused"),
            O_SCHEDULE = c(11L, 99L),
            O_MAXNUMBER = c(2, 5),
            O_MINNUMBER = c(2, 0),
            O_HEAT_PER_PERSON = c(60, 60),
            O_DAMP_PER_PERSON = c(0, 0),
            O_PER_AREA = c(0L, 0L),
            O_DIST_MODE = c(1L, 1L),
            L_SCHEDULE = c(12L, 99L),
            L_MAXPOWER = c(100, 100),
            L_MINPOWER = c(20, 0),
            L_HEAT_RATE = c(1, 1),
            L_PER_AREA = c(0L, 0L),
            L_DIST_MODE = c(1L, 1L),
            E_SCHEDULE = c(13L, 99L),
            E_MAXPOWER = c(50, 50),
            E_MINPOWER = c(50, 0),
            E_MAX_HUM = c(0, 0),
            E_MIN_HUM = c(0, 0),
            E_PER_AREA = c(0L, 0L),
            E_DIST_MODE = c(1L, 1L)
        )
    )

    # Minimum-only people/equipment with zero moisture use only the constant
    # always-on schedule; only variable lighting consumes a SCHEDULE_YEAR ID.
    min_only <- internal_gains__convert(dest, ep)
    expect_identical(min_only$facts$schedule_ids, 12L)

    # Enabling moisture on minimum-only people and equipment brings their
    # source schedules back in because moisture EMS sensors reference them.
    DBI::dbExecute(
        dest,
        "UPDATE ROOM_TYPE_DATA SET O_DAMP_PER_PERSON = 50, E_MAX_HUM = 0.2 WHERE ID = 1"
    )
    with_moisture <- internal_gains__convert(dest, ep)
    expect_identical(with_moisture$facts$schedule_ids, c(11L, 12L, 13L))
})
