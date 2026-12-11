# Build the site row used by synthetic EPW tests. PROPERTY encodes UTC+8.
epw_test__environment <- function(latitude = 0, longitude = 120) {
    data.frame(
        CITY_ID = 10L,
        CITY_NAME = "Test City",
        PROVINCE = "Test Province",
        COUNTRY = "Test Country",
        LATITUDE = latitude,
        LONGITUDE = longitude,
        ELEVATION = 100,
        PROPERTY = 12000L
    )
}

# Create a complete non-leap climate series with a hand-checkable equinox noon
# radiation row and otherwise simple constant weather.
epw_test__climate <- function(id = 1L, offset = 0) {
    hour <- 0:8759
    local_hour <- hour %% 24L
    daylight <- local_hour >= 10L & local_hour <= 14L
    data.frame(
        ID = id,
        HOUR = hour,
        DRY_BULB_T = 20 + offset,
        DAMP = 7.5,
        HORI_TOTAL_RAD = ifelse(daylight, 400 + offset, 0),
        HORI_SCATTER_RAD = ifelse(daylight, 100, 0),
        T_GROUND = 15,
        T_SKY = 273.15,
        WS = 2,
        WD = rep(0:16, length.out = length(hour)),
        B = 101325
    )
}

# Assemble an in-memory DeST weather subset for public API tests.
epw_test__database <- function(ids = 1L, offsets = 0, latitude = 0) {
    dest <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    rows <- do.call(rbind, Map(epw_test__climate, ids, offsets))
    DBI::dbWriteTable(dest, "ENVIRONMENT", epw_test__environment(latitude))
    DBI::dbWriteTable(dest, "CLIMATE_DATA", rows)
    dest
}

# Independently compute humidity expectations without calling production EPW
# humidity helpers.
epw_test__humidity <- function(dry_bulb, damp, pressure) {
    humidity_ratio <- damp / 1000
    vapor_pressure <- pressure * humidity_ratio / (0.621945 + humidity_ratio)
    saturation_pressure <- 611.2 *
        exp(
            17.67 * dry_bulb / (dry_bulb + 243.5)
        )
    gamma <- log(vapor_pressure / 611.2)
    list(
        relative_humidity = 100 * vapor_pressure / saturation_pressure,
        dew_point_temperature = 243.5 * gamma / (17.67 - gamma)
    )
}

test_that("to_epw() maps a complete CLIMATE_DATA year", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    epw <- to_epw(dest)
    data <- epw$data()
    location <- epw$location()
    period <- epw$period()
    humidity <- epw_test__humidity(20, 7.5, 101325)
    audit <- destep_audit(epw)

    expect_s3_class(epw, "Epw")
    expect_s3_class(audit, c("destep_epw_audit", "destep_audit"))
    expect_equal(nrow(data), 8760L)
    expect_equal(period$start_day_of_week, "Monday")
    expect_equal(location$city, "Test City")
    expect_equal(location$state_province, "Test Province")
    expect_equal(location$country, "Test Country")
    expect_equal(location$time_zone, 8)
    expect_equal(data$year, rep(2001L, 8760L))
    expect_equal(data$dry_bulb_temperature, rep(20, 8760L))
    expect_equal(data$atmospheric_pressure, rep(101325, 8760L))
    expect_equal(
        data$relative_humidity[[1L]],
        humidity$relative_humidity,
        tolerance = 1e-6
    )
    expect_equal(
        data$dew_point_temperature[[1L]],
        humidity$dew_point_temperature,
        tolerance = 1e-6
    )
    expect_equal(audit$hour_count, 8760L)
    expect_equal(audit$epw_minute, 60L)
    expect_equal(audit$epw_start_day_of_week, "Monday")
})

test_that("to_epw() derives finite direct normal radiation and source flags", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    epw <- to_epw(dest)
    data <- epw$data()
    # March 21 around local standard noon at the time-zone meridian has solar
    # altitude close to 90 degrees at the equator, so DNI is close to GHI-DHI.
    equinox_noon <- (80L - 1L) * 24L + 12L + 1L

    expect_true(all(is.finite(data$direct_normal_radiation)))
    expect_equal(
        data$direct_normal_radiation[[equinox_noon]],
        300,
        tolerance = 5
    )
    expect_equal(nchar(data$data_source[[equinox_noon]]), 44L)
    expect_equal(
        substr(
            data$data_source[[equinox_noon]],
            13L,
            14L
        ),
        "D9"
    )
    expect_match(data$data_source[[equinox_noon]], "D9", fixed = TRUE)
    expect_true(all(
        data$direct_normal_radiation[data$global_horizontal_radiation == 0] == 0
    ))
    expect_lt(destep_audit(epw)$maximum_derived_dni_w_m2, 1500)
})

# Keep every positional pair and row name intact when expanding the two flags.
test_that("EPW source flags preserve all positional codes and empty input", {
    daylight <- c(night = FALSE, day = TRUE, night_again = FALSE)
    suffix <- paste(rep("?9", 15L), collapse = "")
    expected <- stats::setNames(
        c(
            paste0("?9E9E9?9?9?9?0", suffix),
            paste0("?9E9E9?9?9?9D9", suffix),
            paste0("?9E9E9?9?9?9?0", suffix)
        ),
        names(daylight)
    )
    expect_identical(epw__source_flags(daylight), expected)
    expect_identical(epw__source_flags(logical()), character())
    expect_error(epw__source_flags(c(TRUE, NA)), "missing")
})

test_that("DNI uses centered-hour solar geometry near sunrise", {
    environment <- epw_test__environment(latitude = 39.8, longitude = 116.4667)
    hour <- (80L - 1L) * 24L + 6L
    interval <- epw__solar_interval_sine(
        hour,
        environment$LATITUDE,
        environment$LONGITUDE,
        8
    )
    expected_dni <- 900
    beam_horizontal <- expected_dni * interval$mean_sunlit_sine
    climate <- data.frame(
        HOUR = hour,
        HORI_TOTAL_RAD = beam_horizontal + 20,
        HORI_SCATTER_RAD = 20
    )

    radiation <- epw__radiation(climate, environment)

    expect_equal(radiation$direct_normal, expected_dni, tolerance = 1e-10)
    expect_true(radiation$daylight)
    expect_equal(radiation$audit$solar_interval_samples, 60L)
    expect_match(radiation$audit$solar_representative_time, "centered")
})

test_that("imported TF radiation uses its documented hour-start interval", {
    environment <- epw_test__environment(39.833, -104.65)
    environment$PROPERTY <- 25535L
    # Actual TF600 source rows, independently paired with Denver TMY3 records
    # ending one hour after HOUR. HOUR 1590 previously produced 7516 W/m2;
    # HOUR 1158 had positive beam silently discarded by centered geometry.
    climate <- data.frame(
        HOUR = c(1590L, 1158L, 0L, 8759L),
        HORI_TOTAL_RAD = c(17, 1, 0, 0),
        HORI_SCATTER_RAD = c(9, 0, 0, 0)
    )
    source <- climate
    radiation <- epw__radiation(climate, environment, "hour_start")

    expect_identical(climate, source)
    expect_equal(radiation$global_horizontal, source$HORI_TOTAL_RAD)
    expect_equal(radiation$diffuse_horizontal, source$HORI_SCATTER_RAD)
    expect_true(all(radiation$direct_normal[1:2] > 0))
    expect_true(all(radiation$direct_normal < 1500))
    expect_equal(radiation$direct_normal[3:4], c(0, 0))
    expect_equal(radiation$audit$radiation_time, "hour_start")
    expect_equal(radiation$audit$solar_interval_start_offset_hours, 0)
    expect_equal(radiation$audit$solar_interval_end_offset_hours, 1)
    expect_error(
        epw__radiation(
            climate[1L, ],
            environment,
            weather_repair = "strict"
        ),
        "exceeds 1500 W/m2.*HOUR 1590.*centered"
    )
    expect_error(
        epw__radiation(
            climate[2L, ],
            environment,
            weather_repair = "strict"
        ),
        "without sunlight.*HOUR 1158.*centered"
    )
})

test_that("to_epw() records an explicit interval without moving source rows", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    centered <- to_epw(dest)
    following <- to_epw(dest, radiation_time = "hour_start")
    fields <- c(
        "datetime",
        "dry_bulb_temperature",
        "global_horizontal_radiation",
        "diffuse_horizontal_radiation",
        "atmospheric_pressure"
    )
    expect_equal(
        following$data()[, fields, with = FALSE],
        centered$data()[, fields, with = FALSE]
    )
    expect_false(identical(
        following$data()$direct_normal_radiation,
        centered$data()$direct_normal_radiation
    ))
    expect_equal(destep_audit(following)$radiation_time, "hour_start")
    expect_match(following$comment2(), "hour_start")
    bad_rt <- tryCatch(
        to_epw(dest, radiation_time = "automatic"),
        destep_error = identity
    )
    expect_s3_class(bad_rt, "destep_invalid_argument")
    expect_s3_class(bad_rt, "destep_error")
    expect_match(conditionMessage(bad_rt), "radiation_time")
    expect_error(
        to_epw(dest, radiation_time = c("centered", "auto")),
        class = "destep_invalid_argument"
    )
    expect_error(
        to_epw(dest, radiation_time = 1L),
        class = "destep_invalid_argument"
    )
})

test_that("hour-start radiation keeps physical guards at night and noon", {
    environment <- epw_test__environment()
    night <- data.frame(HOUR = 0L, HORI_TOTAL_RAD = 1, HORI_SCATTER_RAD = 0)
    noon <- data.frame(HOUR = 12L, HORI_TOTAL_RAD = 2000, HORI_SCATTER_RAD = 0)
    expect_error(
        epw__radiation(
            night,
            environment,
            "hour_start",
            weather_repair = "strict"
        ),
        "without sunlight.*HOUR 0"
    )
    expect_error(
        epw__radiation(
            noon,
            environment,
            "hour_start",
            weather_repair = "strict"
        ),
        "exceeds 1500 W/m2.*HOUR 12"
    )
})

test_that("automatic radiation selects the only passing source interval", {
    # Retained TF600 sunrise and Chongqin sunset observations discriminate
    # opposite conventions without synthesizing data from the solar helper.
    denver <- epw_test__environment(39.833, -104.65)
    denver$PROPERTY <- 25535L
    sunrise <- data.frame(
        HOUR = 1158L,
        HORI_TOTAL_RAD = 1,
        HORI_SCATTER_RAD = 0
    )
    following <- epw__radiation(sunrise, denver, "auto")
    explicit <- epw__radiation(sunrise, denver, "hour_start")
    expect_equal(following$direct_normal, explicit$direct_normal)
    expect_equal(following$audit$radiation_time, "hour_start")
    expect_equal(following$audit$radiation_time_requested, "auto")
    expect_equal(
        following$audit$radiation_time_selection_reason,
        "only_candidate_passing_physical_checks"
    )
    candidates <- following$audit$radiation_time_candidates
    expect_named(candidates, c("centered", "hour_start"))
    expect_false(candidates$centered$passed)
    expect_equal(
        candidates$centered$positive_beam_without_sun_hour_sample,
        1158L
    )
    expect_true(candidates$hour_start$passed)

    chongqin <- epw_test__environment(29.58333, 106.4667)
    sunset <- data.frame(
        HOUR = 6139L,
        HORI_TOTAL_RAD = 0.79,
        HORI_SCATTER_RAD = 0.28
    )
    centered <- epw__radiation(sunset, chongqin, "auto")
    expect_equal(centered$audit$radiation_time, "centered")
    expect_equal(
        centered$direct_normal,
        epw__radiation(sunset, chongqin, "centered")$direct_normal
    )
    expect_false(centered$audit$radiation_time_candidates$hour_start$passed)
    # An explicit invalid choice must fail under strict mode, without automatic fallback.
    expect_error(
        epw__radiation(
            sunset,
            chongqin,
            "hour_start",
            weather_repair = "strict"
        ),
        "without sunlight"
    )
})

test_that("automatic radiation rejects ambiguous and wholly invalid inputs", {
    environment <- epw_test__environment()
    noon <- data.frame(HOUR = 12L, HORI_TOTAL_RAD = 400, HORI_SCATTER_RAD = 100)
    ambiguous <- tryCatch(
        epw__radiation(noon, environment, "auto"),
        destep_radiation_time_error = identity
    )
    expect_s3_class(ambiguous, "destep_radiation_time_error")
    expect_equal(ambiguous$reason, "ambiguous")
    expect_true(all(vapply(ambiguous$candidates, `[[`, logical(1L), "passed")))
    expect_match(
        conditionMessage(ambiguous),
        "Both radiation-time candidates pass"
    )
    expect_match(
        conditionMessage(ambiguous),
        "hour interpretation cannot be determined"
    )
    expect_match(
        conditionMessage(ambiguous),
        "does not establish a source weather data error"
    )
    expect_match(conditionMessage(ambiguous), "centered:.*hour_start:")

    # A zero-beam series contains no information to distinguish the intervals.
    noon$HORI_TOTAL_RAD <- noon$HORI_SCATTER_RAD
    expect_error(epw__radiation(noon, environment, "auto"), "ambiguous")
    expect_error(
        epw__radiation(noon[FALSE, ], environment, "auto"),
        "ambiguous"
    )

    # Retain both classes of failure rather than stopping at the night row.
    invalid <- data.frame(
        HOUR = c(0L, 12L),
        HORI_TOTAL_RAD = c(1, 2000),
        HORI_SCATTER_RAD = c(0, 0)
    )
    original <- invalid
    failed <- tryCatch(
        epw__radiation(invalid, environment, "auto"),
        destep_radiation_time_error = identity
    )
    expect_s3_class(failed, "destep_radiation_time_error")
    expect_equal(failed$reason, "no_valid_candidate")
    expect_match(
        conditionMessage(failed),
        "Neither radiation-time candidate passes"
    )
    expect_match(
        conditionMessage(failed),
        "both supported hour interpretations"
    )
    expect_match(
        conditionMessage(failed),
        "choosing between them cannot resolve"
    )
    expect_identical(invalid, original)
    for (candidate in failed$candidates) {
        expect_false(candidate$passed)
        expect_equal(candidate$positive_beam_without_sun_hours, 1L)
        expect_equal(candidate$dni_above_1500_hours, 1L)
        expect_equal(candidate$positive_beam_without_sun_hour_sample, 0L)
        expect_equal(candidate$dni_above_1500_hour_sample, 12L)
    }
})

# A failed explicit choice can reflect either source inputs or the interval;
# the message must not diagnose bad source data or silently retry another one.
test_that("explicit radiation failures preserve uncertainty and source values", {
    environment <- epw_test__environment()
    for (hour in c(0L, 12L)) {
        climate <- data.frame(
            HOUR = hour,
            HORI_TOTAL_RAD = if (hour == 0L) 1 else 2000,
            HORI_SCATTER_RAD = 0
        )
        original <- climate
        for (choice in c("centered", "hour_start")) {
            error <- tryCatch(
                epw__radiation(
                    climate,
                    environment,
                    choice,
                    weather_repair = "strict"
                ),
                error = identity
            )
            expect_s3_class(error, "error")
            message <- conditionMessage(error)
            expect_match(message, paste0("radiation_time='", choice, "'"))
            expect_match(message, "does not identify which is wrong")
            expect_match(
                message,
                "No source radiation values were shifted or clipped"
            )
            expect_identical(climate, original)
        }
    }
})

# An inversion between the stored radiation components is independent of the
# solar interval. Exercise the public API and confirm failed exports leave the
# database untouched for every supported request, including automatic selection.
test_that("source radiation errors are distinguished from hour interpretation", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD=90, HORI_SCATTER_RAD=100",
            "WHERE HOUR=12"
        )
    )
    original <- DBI::dbReadTable(dest, "CLIMATE_DATA")
    for (choice in c("centered", "hour_start", "auto")) {
        error <- tryCatch(
            to_epw(dest, choice, weather_repair = "strict"),
            error = identity
        )
        expect_s3_class(error, "destep_invalid_climate_data")
        expect_false(inherits(error, "destep_radiation_time_error"))
        message <- conditionMessage(error)
        expect_match(message, "Source weather data error:", fixed = TRUE)
        expect_match(message, "independent of radiation_time", fixed = TRUE)
        expect_match(message, "maximum excess is 10.000000 W/m2", fixed = TRUE)
    }
    expect_identical(DBI::dbReadTable(dest, "CLIMATE_DATA"), original)
})

test_that("to_epw() propagates automatic selection and preserves weather values", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "ENVIRONMENT",
        transform(
            epw_test__environment(39.833, -104.65),
            PROPERTY = 25535L
        ),
        overwrite = TRUE
    )
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD=1, HORI_SCATTER_RAD=0",
            "WHERE HOUR=1158"
        )
    )
    automatic <- to_epw(dest, "auto")
    explicit <- to_epw(dest, "hour_start")
    expect_equal(automatic$data(), explicit$data())
    expect_equal(destep_audit(automatic)$radiation_time, "hour_start")
    expect_match(
        automatic$comment2(),
        "radiation_time=hour_start; requested=auto",
        fixed = TRUE
    )
    DBI::dbExecute(
        dest,
        "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD=0, HORI_SCATTER_RAD=0"
    )
    expect_error(to_epw(dest, "auto"), class = "destep_radiation_time_error")
    # Shared source validation still runs before candidate selection.
    DBI::dbExecute(
        dest,
        "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD=NULL WHERE HOUR=0"
    )
    expect_error(
        to_epw(dest, "auto"),
        "Source weather data validation failed.*HORI_TOTAL_RAD contains missing"
    )
})

test_that("to_epw() writes hour-ending minute 60", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    epw <- to_epw(dest)
    expect_null(epw$path())
    out <- tempfile(fileext = ".epw")
    on.exit(unlink(out), add = TRUE)
    epw$save(out, overwrite = TRUE)
    first_data_line <- readLines(out, n = 9L, warn = FALSE)[[9L]]
    fields <- strsplit(first_data_line, ",", fixed = TRUE)[[1L]]

    expect_equal(fields[[4L]], "1")
    expect_equal(fields[[5L]], "60")
})

test_that("to_epw() expands sparse DeST wind observations", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbExecute(
        dest,
        paste(
            "UPDATE CLIMATE_DATA SET WS = NULL, WD = NULL",
            "WHERE HOUR IN (0, 1, 3, 4, 5, 6, 7)"
        )
    )

    epw <- to_epw(dest)
    data <- epw$data()
    audit <- destep_audit(epw)

    expect_equal(data$wind_speed[1:8], c(0, 0, rep(2, 6)))
    expect_equal(data$wind_direction[1:8], c(0, 0, rep(22.5, 6)))
    expect_equal(audit$wind_speed_filled_hours, 7L)
    expect_equal(audit$wind_direction_filled_hours, 7L)
    expect_match(audit$wind_fill_method, "last observation carried forward")
})

test_that("to_epw() selects a city-linked climate series", {
    dest <- epw_test__database(ids = c(1L, 2L), offsets = c(0, 10))
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    DBI::dbWriteTable(
        dest,
        "SYS_CITY",
        data.frame(
            CITY_ID = 10L,
            CLIMATE_ID = 2L
        )
    )

    epw <- to_epw(dest)

    expect_equal(epw$data()$dry_bulb_temperature[[1L]], 30)
    expect_equal(destep_audit(epw)$climate_id, 2)
})

test_that("to_epw() rejects ambiguous or incomplete climate series", {
    ambiguous <- epw_test__database(ids = c(1L, 2L), offsets = c(0, 10))
    on.exit(DBI::dbDisconnect(ambiguous), add = TRUE)
    expect_error(
        to_epw(ambiguous),
        "Cannot choose CLIMATE_DATA ID",
        class = "destep_ambiguous_climate_id"
    )

    missing_hour <- epw_test__database()
    on.exit(DBI::dbDisconnect(missing_hour), add = TRUE)
    DBI::dbExecute(missing_hour, "DELETE FROM CLIMATE_DATA WHERE HOUR = 8759")
    expect_error(
        to_epw(missing_hour),
        "missing HOUR",
        class = "destep_invalid_climate_data"
    )

    duplicate_hour <- epw_test__database()
    on.exit(DBI::dbDisconnect(duplicate_hour), add = TRUE)
    row <- epw_test__climate()[1L, ]
    DBI::dbWriteTable(duplicate_hour, "CLIMATE_DATA", row, append = TRUE)
    expect_error(
        to_epw(duplicate_hour),
        "duplicate HOUR",
        class = "destep_invalid_climate_data"
    )
})

test_that("to_epw() audits small radiation rounding and rejects larger inversions", {
    rounded <- epw_test__database()
    on.exit(DBI::dbDisconnect(rounded), add = TRUE)
    DBI::dbExecute(
        rounded,
        paste(
            "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD = 99.5,",
            "HORI_SCATTER_RAD = 100 WHERE HOUR = 12"
        )
    )
    epw <- to_epw(rounded)
    expect_equal(destep_audit(epw)$dhi_above_ghi_rounding_hours, 1L)
    expect_equal(epw$data()$global_horizontal_radiation[[13L]], 100)

    invalid <- epw_test__database()
    on.exit(DBI::dbDisconnect(invalid), add = TRUE)
    DBI::dbExecute(
        invalid,
        paste(
            "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD = 90,",
            "HORI_SCATTER_RAD = 100 WHERE HOUR = 12"
        )
    )
    expect_error(
        to_epw(invalid, weather_repair = "strict"),
        "exceeds HORI_TOTAL_RAD by more than 1",
        class = "destep_invalid_climate_data"
    )
    expect_warning(
        repaired <- to_epw(invalid),
        class = "destep_epw_dhi_clamped_to_ghi"
    )
    expect_identical(destep_audit(repaired)$weather_repair, "dest_compat")
    expect_equal(repaired$data()$diffuse_horizontal_radiation[[13L]], 90)
    expect_equal(repaired$data()$global_horizontal_radiation[[13L]], 90)
})

test_that("to_epw() caps mild supersaturation and rejects larger violations", {
    mild <- epw_test__database()
    on.exit(DBI::dbDisconnect(mild), add = TRUE)
    # At 20 C and 101325 Pa, 14.8 g/kg is only mildly supersaturated.
    DBI::dbExecute(mild, "UPDATE CLIMATE_DATA SET DAMP = 14.8 WHERE HOUR = 0")
    epw <- to_epw(mild)
    expect_equal(destep_audit(epw)$supersaturation_hours, 1L)
    expect_equal(epw$data()$relative_humidity[[1L]], 100)
    expect_equal(epw$data()$dew_point_temperature[[1L]], 20)

    excessive <- epw_test__database()
    on.exit(DBI::dbDisconnect(excessive), add = TRUE)
    DBI::dbExecute(
        excessive,
        "UPDATE CLIMATE_DATA SET DAMP = 20 WHERE HOUR = 0"
    )
    expect_error(
        to_epw(excessive),
        "supersaturation exceeds supported rounding bounds"
    )
})

test_that("to_epw() converts the real DeST climate series", {
    skip_on_cran()

    src <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(src), add = TRUE)
    epw <- to_epw(src)
    automatic <- to_epw(src, "auto")
    expect_equal(automatic$data(), epw$data())
    expect_equal(destep_audit(automatic)$radiation_time, "centered")
    data <- epw$data()
    audit <- destep_audit(epw)
    raw <- data.table::as.data.table(DBI::dbReadTable(src, "CLIMATE_DATA"))
    data.table::setorder(raw, HOUR)

    expect_equal(nrow(data), 8760L)
    expect_equal(epw$location()$city, "Chongqin")
    expect_equal(epw$location()$time_zone, 8)
    expect_equal(data$dry_bulb_temperature, raw$DRY_BULB_T)
    expect_equal(data$atmospheric_pressure, raw$B)
    expect_equal(data$global_horizontal_radiation, raw$HORI_TOTAL_RAD)
    expect_equal(data$diffuse_horizontal_radiation, raw$HORI_SCATTER_RAD)
    expect_true(all(is.finite(data$direct_normal_radiation)))
    expect_equal(audit$supersaturation_hours, 125L)
    expect_equal(audit$maximum_derived_dni_w_m2, 1173.582, tolerance = 0.01)
    expect_equal(
        audit$positive_beam_horizontal_at_nonpositive_solar_altitude_hours,
        0L
    )
    expect_equal(audit$solar_interval_samples, 60L)
})

test_that("Chebyshev solar altitude and three-bin auto intervals match direct formulas within machine precision", {
    hour <- seq.int(0L, 8759L)
    lat <- 29.58333
    lon <- 106.4667
    tz <- 8

    # Direct reference NOAA calculation with explicit cos/sin(2g, 3g) calls.
    day <- hour %/% 24L + 1L
    local_hour <- hour %% 24L
    gamma <- 2 * pi / 365 * (day - 1 + (local_hour - 12) / 24)
    eot <- 229.18 *
        (0.000075 +
            0.001868 * cos(gamma) -
            0.032077 * sin(gamma) -
            0.014615 * cos(2 * gamma) -
            0.040849 * sin(2 * gamma))
    decl <- 0.006918 -
        0.399912 * cos(gamma) +
        0.070257 * sin(gamma) -
        0.006758 * cos(2 * gamma) +
        0.000907 * sin(2 * gamma) -
        0.002697 * cos(3 * gamma) +
        0.00148 * sin(3 * gamma)
    tst <- (local_hour * 60 + eot + 4 * lon - 60 * tz) %% 1440
    ha <- (tst / 4 - 180) * pi / 180
    lat_rad <- lat * pi / 180
    direct_sine <- sin(lat_rad) * sin(decl) + cos(lat_rad) * cos(decl) * cos(ha)

    cheb_sine <- epw__solar_sine_altitude(hour, lat, lon, tz)
    expect_lt(max(abs(cheb_sine - direct_sine)), 1e-14)

    # Three-bin shared [0, +0.5] auto path must match independent 60-sample runs.
    auto_ints <- epw__solar_auto_intervals(hour, lat, lon, tz)
    ref_centered <- epw__solar_interval_sine(hour, lat, lon, tz)
    ref_hour_start <- epw__solar_interval_sine(hour + 0.5, lat, lon, tz)

    expect_identical(auto_ints$centered$daylight, ref_centered$daylight)
    expect_identical(
        auto_ints$centered$sunlit_fraction,
        ref_centered$sunlit_fraction
    )
    expect_lt(
        max(abs(
            auto_ints$centered$mean_sunlit_sine - ref_centered$mean_sunlit_sine
        )),
        1e-14
    )
    expect_identical(auto_ints$hour_start$daylight, ref_hour_start$daylight)
    expect_identical(
        auto_ints$hour_start$sunlit_fraction,
        ref_hour_start$sunlit_fraction
    )
    expect_lt(
        max(abs(
            auto_ints$hour_start$mean_sunlit_sine -
                ref_hour_start$mean_sunlit_sine
        )),
        1e-14
    )

    # Empty input and invalid sample counts are handled cleanly.
    empty <- epw__solar_auto_intervals(numeric(), lat, lon, tz)
    expect_identical(empty$centered$daylight, logical())
    expect_identical(empty$hour_start$mean_sunlit_sine, numeric())
    expect_error(
        epw__solar_auto_intervals(hour[1:2], lat, lon, tz, samples = 3L),
        "positive even integer"
    )
})

test_that("night-time solar pruning is bit-for-bit identical across latitudes and offset spans", {
    # Unpruned direct reference matching the original offset accumulation loop.
    unpruned_accumulate <- function(hour, offsets, lat, lon, tz) {
        lat_rad <- lat * pi / 180
        sin_lat <- sin(lat_rad)
        cos_lat <- cos(lat_rad)
        n <- length(hour)
        sunlit_samples <- integer(n)
        sunlit_sine_sum <- numeric(n)
        for (offset in offsets) {
            sine <- epw__solar_sine_altitude(
                hour + offset,
                lat,
                lon,
                tz,
                sin_lat = sin_lat,
                cos_lat = cos_lat
            )
            pos <- sine > 0
            if (any(pos)) {
                sunlit_samples <- sunlit_samples + as.integer(pos)
                sunlit_sine_sum <- sunlit_sine_sum + ifelse(pos, sine, 0)
            }
        }
        list(
            sunlit_samples = sunlit_samples,
            sunlit_sine_sum = sunlit_sine_sum
        )
    }

    hours <- seq.int(0L, 8759L)
    centered_offsets <- (seq_len(60L) - 0.5) / 60L - 0.5
    bin3_offsets <- (seq_len(30L) - 0.5) / 60L + 0.5

    sites <- list(
        list(lat = 0, lon = 120, tz = 8),
        list(lat = 29.58333, lon = 106.4667, tz = 8),
        list(lat = 39.833, lon = -104.65, tz = -7),
        list(lat = 66.5, lon = 25, tz = 2),
        list(lat = -66.5, lon = 0, tz = 0)
    )
    for (site in sites) {
        lat_rad <- site$lat * pi / 180
        sin_lat <- sin(lat_rad)
        cos_lat <- cos(lat_rad)
        for (offs in list(centered_offsets, bin3_offsets)) {
            actual <- epw__solar_accumulate_offsets(
                hours,
                offs,
                site$lat,
                site$lon,
                site$tz,
                sin_lat = sin_lat,
                cos_lat = cos_lat
            )
            expected <- unpruned_accumulate(
                hours,
                offs,
                site$lat,
                site$lon,
                site$tz
            )
            expect_identical(actual$sunlit_samples, expected$sunlit_samples)
            expect_identical(actual$sunlit_sine_sum, expected$sunlit_sine_sum)
        }
    }

    # Edge cases: empty hours, empty offsets, all-dark, all-sunlit, wide span (> 1 h).
    lat_rad <- 80 * pi / 180
    sin_lat <- sin(lat_rad)
    cos_lat <- cos(lat_rad)
    empty_offs <- epw__solar_accumulate_offsets(
        hours[1:5],
        numeric(),
        80,
        0,
        0,
        sin_lat,
        cos_lat
    )
    expect_identical(empty_offs$sunlit_samples, integer(5L))
    expect_identical(empty_offs$sunlit_sine_sum, numeric(5L))

    polar_winter <- epw__solar_accumulate_offsets(
        0:23,
        centered_offsets,
        80,
        0,
        0,
        sin_lat,
        cos_lat
    )
    expect_identical(polar_winter$sunlit_samples, integer(24L))

    polar_summer <- epw__solar_accumulate_offsets(
        (171L * 24L):(171L * 24L + 23L),
        centered_offsets,
        80,
        0,
        0,
        sin_lat,
        cos_lat
    )
    expect_true(all(polar_summer$sunlit_samples == 60L))

    wide_offsets <- c(-1.5, 0, 1.5)
    wide_actual <- epw__solar_accumulate_offsets(
        0:23,
        wide_offsets,
        0,
        0,
        0,
        sin(0),
        cos(0)
    )
    wide_expected <- unpruned_accumulate(0:23, wide_offsets, 0, 0, 0)
    expect_identical(wide_actual$sunlit_samples, wide_expected$sunlit_samples)
    expect_identical(wide_actual$sunlit_sine_sum, wide_expected$sunlit_sine_sum)
})

test_that("epw__expand_sparse_wind and epw__data avoid attribute side channels and unused allocations", {
    dt <- data.table::data.table(
        WS = c(NA_real_, NA_real_, 3.5, NA_real_),
        WD = c(NA_real_, 4, NA_real_, NA_real_)
    )
    expanded <- epw__expand_sparse_wind(dt)
    expect_named(expanded, c("climate", "wind_audit"))
    expect_null(attr(expanded$climate, "destep_wind_audit"))
    expect_equal(expanded$climate$WS, c(0, 0, 3.5, 3.5))
    expect_equal(expanded$climate$WD, c(0, 4, 4, 4))
    expect_equal(expanded$wind_audit$wind_speed_filled_hours, 3L)
    expect_equal(expanded$wind_audit$wind_direction_filled_hours, 3L)

    # All-NA series fills cleanly to zero.
    all_na <- data.table::data.table(
        WS = c(NA_real_, NA_real_),
        WD = c(NA_real_, NA_real_)
    )
    res_na <- epw__expand_sparse_wind(all_na)
    expect_equal(res_na$climate$WS, c(0, 0))
    expect_equal(res_na$climate$WD, c(0, 0))
    expect_equal(res_na$wind_audit$wind_speed_filled_hours, 2L)

    # epw__data() omits unused POSIXct datetime and constant missing-code columns.
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    climate_src <- epw__climate_data(dest)
    env <- epw__environment(dest)
    converted <- epw__data(
        climate_src$climate,
        env,
        "centered",
        wind_audit = climate_src$wind_audit
    )
    expect_false("datetime" %in% names(converted$data))
    expect_false("total_sky_cover" %in% names(converted$data))
    expect_equal(ncol(converted$data), 11L)
    expect_equal(converted$audit$wind_speed_filled_hours, 0L)

    # epw__row_format() escapes percent characters defensively in constant fields.
    codes <- epw__missing_codes()
    codes_pct <- codes
    codes_pct$present_weather_codes <- "999%99999"
    fmt <- epw__row_format(codes_pct)
    expect_match(fmt, "999%%99999", fixed = TRUE)
})

test_that("to_epw() scopes db_open_source() to climate, environment, and city tables", {
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)

    captured_tables <- NULL
    orig_open <- db_open_source
    local_mocked_bindings(
        db_open_source = function(
            path,
            tables = NULL,
            verbose = FALSE
        ) {
            captured_tables <<- tables
            orig_open(
                path,
                tables = tables,
                verbose = verbose
            )
        }
    )

    epw <- to_epw(dest)
    expect_s3_class(epw, "Epw")
    expect_identical(
        captured_tables,
        c("CLIMATE_DATA", "ENVIRONMENT", "SYS_CITY")
    )
})

test_that("to_epw() on real Access fixture matches SQLite with 3-table scoped ingest", {
    skip_on_cran()
    accdb <- ensure_dest_test_file()
    src <- ensure_dest_sqlite_file()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    epw_accdb <- to_epw(accdb)
    epw_sql <- to_epw(src)

    expect_null(epw_accdb$path())
    expect_equal(epw_accdb$data(), epw_sql$data(), tolerance = 0)
    expect_identical(
        destep_audit(epw_accdb),
        destep_audit(epw_sql)
    )
})

test_that("to_epw() supports hour_end convention, extreme-cold quantization, and weather_repair='dest_compat'", {
    # 1. Explicit hour_end interval uses offset -0.5 h and records provenance
    dest <- epw_test__database()
    on.exit(DBI::dbDisconnect(dest), add = TRUE)
    w_end <- to_epw(dest, radiation_time = "hour_end")
    aud_end <- destep_audit(w_end)
    expect_identical(aud_end$radiation_time, "hour_end")
    expect_identical(aud_end$solar_interval_start_offset_hours, -1.0)
    expect_identical(aud_end$solar_interval_end_offset_hours, 0.0)
    expect_true(is.numeric(aud_end$ghi_solar_noon_offset_minutes))
    expect_true(is.numeric(aud_end$cma_001mj_quantized_fraction))

    # Clean models remain bit-for-bit identical between strict and dest_compat
    w_strict <- to_epw(
        dest,
        radiation_time = "centered",
        weather_repair = "strict"
    )
    expect_no_warning(
        w_compat <- to_epw(
            dest,
            radiation_time = "centered",
            weather_repair = "dest_compat"
        )
    )
    # Only the weather_repair label in COMMENTS 2 differs; data rows are bit-for-bit equal
    expect_equal(w_compat$data(), w_strict$data(), tolerance = 0)
    expect_match(
        w_compat$comment2(),
        "weather_repair=dest_compat",
        fixed = TRUE
    )

    # 2. Extreme-cold 0.01 g/kg DAMP quantization (-39.6 C, 97290 Pa, DAMP = 0.13 g/kg)
    cold <- epw_test__database()
    on.exit(DBI::dbDisconnect(cold), add = TRUE)
    DBI::dbExecute(
        cold,
        "UPDATE CLIMATE_DATA SET DRY_BULB_T = -39.6, B = 97290, DAMP = 0.13 WHERE HOUR = 1"
    )
    epw_cold <- to_epw(cold)
    expect_equal(epw_cold$data()$relative_humidity[[2L]], 100)
    expect_equal(epw_cold$data()$dew_point_temperature[[2L]], -39.6)
    expect_equal(destep_audit(epw_cold)$supersaturation_hours, 1L)

    # Real excess above 0.0055 g/kg in extreme cold still aborts
    DBI::dbExecute(cold, "UPDATE CLIMATE_DATA SET DAMP = 0.25 WHERE HOUR = 1")
    expect_error(
        to_epw(cold),
        class = "destep_invalid_climate_data"
    )

    # 3. weather_repair='dest_compat' performs all 3 repairs with structured warnings
    rep_db <- epw_test__database()
    on.exit(DBI::dbDisconnect(rep_db), add = TRUE)
    DBI::dbExecute(
        rep_db,
        "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD = 100, HORI_SCATTER_RAD = 350 WHERE HOUR = 12"
    )
    DBI::dbExecute(
        rep_db,
        "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD = 5, HORI_SCATTER_RAD = 0 WHERE HOUR = 0"
    )
    DBI::dbExecute(
        rep_db,
        "UPDATE CLIMATE_DATA SET HORI_TOTAL_RAD = 2000, HORI_SCATTER_RAD = 0 WHERE HOUR = 13"
    )

    expect_error(
        to_epw(rep_db, weather_repair = "strict"),
        class = "destep_invalid_climate_data"
    )

    # Default weather_repair is 'dest_compat' and performs all 3 repairs with warnings
    warn_classes <- character()
    w_rep <- withCallingHandlers(
        to_epw(rep_db, radiation_time = "centered"),
        warning = function(w) {
            warn_classes <<- c(warn_classes, class(w)[1L])
            invokeRestart("muffleWarning")
        }
    )
    expect_true(all(
        c(
            "destep_epw_dhi_clamped_to_ghi",
            "destep_epw_night_beam_zeroed",
            "destep_epw_dni_capped"
        ) %in%
            warn_classes
    ))
    rep_data <- w_rep$data()
    # HOUR 12 -> row 13: DHI clamped to min(DHI, GHI) = 100, DNI = 0
    expect_equal(rep_data$global_horizontal_radiation[[13L]], 100)
    expect_equal(rep_data$diffuse_horizontal_radiation[[13L]], 100)
    expect_equal(rep_data$direct_normal_radiation[[13L]], 0)
    # HOUR 0 -> row 1: night beam zeroed (GHI = DHI = 0, DNI = 0)
    expect_equal(rep_data$global_horizontal_radiation[[1L]], 0)
    expect_equal(rep_data$direct_normal_radiation[[1L]], 0)
    # HOUR 13 -> row 14: DNI capped at 1500 while conserving GHI = 2000
    expect_equal(rep_data$direct_normal_radiation[[14L]], 1500)
    expect_equal(rep_data$global_horizontal_radiation[[14L]], 2000)

    aud_rep <- destep_audit(w_rep)
    expect_identical(aud_rep$weather_repair, "dest_compat")
    expect_identical(aud_rep$dhi_clamped_to_ghi_hours, 1L)
    expect_identical(aud_rep$night_beam_zeroed_hours, 1L)
    expect_identical(aud_rep$dni_capped_hours, 1L)
})
