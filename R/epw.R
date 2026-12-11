#' Convert DeST climate data to an EnergyPlus weather object
#'
#' `to_epw()` converts the selected `CLIMATE_DATA` hourly series in a DeST
#' model to an eplusr `Epw` object. The returned object stays in memory;
#' call its `$save()` method to write an EPW file.
#'
#' @param dest A DBI connection, a path to a SQLite database produced by
#'   [read_dest()], or a path to a DeST Access `.accdb`/`.mdb` file.
#' @param radiation_time Solar interval represented by each source radiation
#'   record. `"centered"` (the existing default approximation) uses
#'   `[HOUR - 0.5, HOUR + 0.5]`. `"hour_start"` uses `[HOUR, HOUR + 1]`,
#'   for hourly interval data imported with zero-based hour indices, such as
#'   the ASHRAE 140 TF models prepared from TMY3. `"hour_end"` uses
#'   `[HOUR - 1, HOUR]`, matching CMA/CSWD hour-ending observations. `"auto"`
#'   evaluates `"centered"` and `"hour_start"` and selects one only when it
#'   alone passes the sunlight and DNI checks. If both pass or both fail,
#'   conversion stops with both diagnostics. Explicit choices should follow
#'   source provenance.
#' @param weather_repair Error handling mode for inconsistent source radiation.
#'   `"dest_compat"` (default) reproduces verified native DeST (`bshell.exe`)
#'   behavior non-silently: clamping `DHI <- min(DHI, GHI)`, zeroing
#'   non-daylight horizontal beam (`DNI = 0`, `GHI = DHI`), and capping
#'   `DNI <= 1500 W/m2` while issuing structured warnings and recording all
#'   repaired hours in [destep_audit()]. `"strict"` enables fail-closed
#'   validation and stops on `DHI > GHI + 1`, positive horizontal beam without
#'   sunlight, or derived `DNI > 1500 W/m2`.
#'
#' @details
#' DNI is estimated from horizontal beam radiation and the mean positive sine
#' of solar altitude over the selected interval. GHI and DHI alone do not
#' uniquely recover measured hourly DNI; the estimate assumes constant DNI
#' during the sunlit part of the interval. No radiation values are shifted or
#' interpolated, and output rows retain the EPW hours 1 through 24.
#' The centered convention retains the existing conversion approximation;
#' its solar support is half an hour earlier than the EPW record interval.
#' Under the default `weather_repair = "dest_compat"`, inconsistent `DHI > GHI + 1`,
#' positive horizontal beam without sunlight, and derived `DNI > 1500 W/m2` are
#' repaired non-silently with structured warnings and audit records; pass
#' `weather_repair = "strict"` to reject such records instead.
#'
#' Automatic selection is an inference from physical consistency, not proof of
#' the source timestamp definition. It never selects the smaller DNI or the
#' candidate with fewer failures. With no discriminating radiation (including
#' an all-zero year), both candidates can pass and an explicit choice is needed.
#' The audit records the requested and selected conventions, selection reason,
#' and candidate diagnostics. Automatic-selection errors inherit from
#' `destep_radiation_time_error` and expose these diagnostics as `$candidates`.
#'
#' @return An `eplusr::Epw` object. Use [destep_audit()] to read the attached
#'   input repairs and radiation diagnostics.
#'
#' @seealso [destep_audit()], [to_idf()]
#' @export
to_epw <- function(
    dest,
    radiation_time = c("centered", "hour_start", "hour_end", "auto"),
    weather_repair = c("dest_compat", "strict")
) {
    radiation_time <- match_choice(
        radiation_time,
        c("centered", "hour_start", "hour_end", "auto"),
        name = "radiation_time"
    )
    weather_repair <- match_choice(
        weather_repair,
        c("dest_compat", "strict"),
        name = "weather_repair"
    )
    source <- db_open_source(
        dest,
        tables = c("CLIMATE_DATA", "ENVIRONMENT", "SYS_CITY")
    )
    con <- source$conn
    if (isTRUE(source$own)) {
        on.exit(DBI::dbDisconnect(con), add = TRUE)
    }

    climate_src <- epw__climate_data(con)
    environment <- epw__environment(con)
    missing <- epw__missing_codes()
    converted <- epw__data(
        climate_src$climate,
        environment,
        radiation_time,
        wind_audit = climate_src$wind_audit,
        weather_repair = weather_repair
    )

    lines <- epw__format_lines(
        converted$data,
        environment,
        missing,
        converted$audit$radiation_time,
        radiation_time,
        weather_repair
    )
    epw <- conv__read_epw_lines(lines)
    attr(epw, "destep_audit") <- epw__build_audit(converted$audit)
    epw
}

# Select and validate the single complete non-leap CLIMATE_DATA series.
epw__climate_data <- function(dest) {
    if (!db_has_rows(dest, "CLIMATE_DATA")) {
        abort(
            "No CLIMATE_DATA rows found in the DeST model.",
            class = "destep_missing_climate_data"
        )
    }
    required <- c(
        "ID",
        "HOUR",
        "DRY_BULB_T",
        "DAMP",
        "HORI_TOTAL_RAD",
        "HORI_SCATTER_RAD",
        "T_GROUND",
        "T_SKY",
        "WS",
        "WD",
        "B"
    )
    db_assert_schema(dest, list(CLIMATE_DATA = required))

    climate_id <- epw__select_climate_id(dest)
    climate <- DBI::dbGetQuery(
        dest,
        sprintf(
            paste(
                "SELECT ID, HOUR, DRY_BULB_T, DAMP, HORI_TOTAL_RAD,",
                "HORI_SCATTER_RAD, T_GROUND, T_SKY, WS, WD, B",
                "FROM CLIMATE_DATA WHERE ID = %s ORDER BY HOUR"
            ),
            DBI::dbQuoteLiteral(dest, climate_id)
        )
    )
    data.table::setDT(climate)
    dt_force_numeric(climate, names(climate))
    expanded <- epw__expand_sparse_wind(climate)
    epw__validate_climate(expanded$climate, climate_id)
    expanded
}

# Cache version-matched eplusr EPW missing codes and reference calendar prefixes
# across to_epw() calls.
.epw_cache <- new.env(parent = emptyenv())

# Expand the six-hourly wind observations stored by DeST Access models using
# the same zero-initialized last-observation rule found in DeST's solver input.
# Returns list(climate, wind_audit) explicitly instead of attaching hidden
# attributes to the climate data.table.
epw__expand_sparse_wind <- function(climate) {
    fields <- c("WS", "WD")
    missing <- integer(length(fields))
    names(missing) <- fields
    for (field in fields) {
        value <- climate[[field]]
        n_missing <- length(value) - collapse::fnobs(value)
        missing[[field]] <- n_missing
        if (n_missing > 0L) {
            # na_locf(set = FALSE) returns a copy; leading NAs (including the
            # all-NA case) remain NA and are zero-filled via copyv() so caller-
            # owned vectors are never mutated in place.
            filled <- collapse::na_locf(value)
            if (is.na(filled[[1L]])) {
                filled <- collapse::copyv(filled, NA, 0)
            }
            data.table::set(climate, NULL, field, filled)
        }
    }
    list(
        climate = climate,
        wind_audit = list(
            wind_speed_filled_hours = unname(missing[["WS"]]),
            wind_direction_filled_hours = unname(missing[["WD"]]),
            wind_fill_method = paste(
                "zero-initialized last observation carried forward",
                "matching DeST solver serialization"
            )
        )
    )
}

# Resolve the active climate through ENVIRONMENT/SYS_CITY when possible, then
# fall back only when CLIMATE_DATA itself contains one unambiguous ID.
epw__select_climate_id <- function(dest) {
    resolved <- epw__resolved_city_climate_ids(dest)
    if (length(resolved) == 1L) {
        return(resolved[[1L]])
    }
    if (length(resolved) > 1L) {
        abort(
            sprintf(
                "Multiple CLIMATE_DATA IDs are referenced by ENVIRONMENT/SYS_CITY: %s",
                paste(resolved, collapse = ", ")
            ),
            class = "destep_ambiguous_climate_id"
        )
    }

    ids <- DBI::dbGetQuery(
        dest,
        "SELECT DISTINCT ID FROM CLIMATE_DATA ORDER BY ID"
    )$ID
    ids <- collapse::na_rm(ids)
    if (length(ids) == 1L) {
        return(ids[[1L]])
    }
    abort(
        sprintf(
            paste(
                "Cannot choose CLIMATE_DATA ID; multiple IDs are present and",
                "ENVIRONMENT/SYS_CITY did not select one: %s"
            ),
            paste(ids, collapse = ", ")
        ),
        class = "destep_ambiguous_climate_id"
    )
}

# Return city-linked climate IDs without guessing when library rows are absent.
epw__resolved_city_climate_ids <- function(dest) {
    required <- list(
        ENVIRONMENT = "CITY_ID",
        SYS_CITY = c("CITY_ID", "CLIMATE_ID"),
        CLIMATE_DATA = character()
    )
    if (!db_has_schema(dest, required)) {
        return(numeric())
    }

    ids <- DBI::dbGetQuery(
        dest,
        paste(
            "SELECT DISTINCT C.CLIMATE_ID AS ID FROM ENVIRONMENT E",
            "INNER JOIN SYS_CITY C ON E.CITY_ID = C.CITY_ID",
            "INNER JOIN CLIMATE_DATA D ON C.CLIMATE_ID = D.ID",
            "WHERE C.CLIMATE_ID IS NOT NULL ORDER BY C.CLIMATE_ID"
        )
    )$ID
    collapse::na_rm(ids)
}

# Reject incomplete or physically unsupported weather before EPW serialization.
epw__validate_climate <- function(climate, climate_id) {
    issues <- character()
    hour <- climate$HOUR
    expected_hours <- seq.int(0L, DEST_HOURS_PER_YEAR - 1L)
    if (nrow(climate) != DEST_HOURS_PER_YEAR) {
        issues <- c(
            issues,
            sprintf(
                "expected %i rows but found %i",
                DEST_HOURS_PER_YEAR,
                nrow(climate)
            )
        )
    }
    if (anyNA(hour)) {
        issues <- c(issues, "HOUR contains missing values")
    } else {
        missing_hour <- setdiff(expected_hours, hour)
        duplicate_hour <- unique(hour[collapse::fduplicated(hour)])
        unexpected_hour <- setdiff(hour, expected_hours)
        if (length(missing_hour)) {
            issues <- c(
                issues,
                sprintf(
                    "missing HOUR value(s): %s",
                    fmt_integer_sample(missing_hour)
                )
            )
        }
        if (length(duplicate_hour)) {
            issues <- c(
                issues,
                sprintf(
                    "duplicate HOUR value(s): %s",
                    fmt_integer_sample(duplicate_hour)
                )
            )
        }
        if (length(unexpected_hour)) {
            issues <- c(
                issues,
                sprintf(
                    "unexpected HOUR value(s): %s",
                    fmt_integer_sample(unexpected_hour)
                )
            )
        }
    }

    core <- c(
        "DRY_BULB_T",
        "DAMP",
        "HORI_TOTAL_RAD",
        "HORI_SCATTER_RAD",
        "T_SKY",
        "WS",
        "WD",
        "B"
    )
    missing_core <- core[vapply(
        core,
        function(field) anyNA(climate[[field]]),
        logical(1L)
    )]
    if (length(missing_core) > 0L) {
        issues <- c(
            issues,
            sprintf("%s contains missing values", missing_core)
        )
    }
    if (
        any(climate$DRY_BULB_T <= -70 | climate$DRY_BULB_T >= 70, na.rm = TRUE)
    ) {
        issues <- c(issues, "DRY_BULB_T contains value(s) outside (-70, 70) C")
    }
    if (any(climate$DAMP < 0 | climate$DAMP > 100, na.rm = TRUE)) {
        issues <- c(issues, "DAMP contains value(s) outside 0:100 g/kg dry air")
    }
    if (any(climate$HORI_TOTAL_RAD < 0, na.rm = TRUE)) {
        issues <- c(issues, "HORI_TOTAL_RAD contains negative values")
    }
    if (any(climate$HORI_SCATTER_RAD < 0, na.rm = TRUE)) {
        issues <- c(issues, "HORI_SCATTER_RAD contains negative values")
    }
    if (any(climate$T_SKY < 100 | climate$T_SKY > 400, na.rm = TRUE)) {
        issues <- c(issues, "T_SKY contains value(s) outside 100:400 K")
    }
    if (any(climate$WS < 0 | climate$WS > 40, na.rm = TRUE)) {
        issues <- c(issues, "WS contains value(s) outside 0:40 m/s")
    }
    if (any(!(climate$WD %in% 0:16), na.rm = TRUE)) {
        issues <- c(issues, "WD contains value(s) outside integer codes 0:16")
    }
    if (any(climate$B <= 31000 | climate$B >= 120000, na.rm = TRUE)) {
        issues <- c(issues, "B contains value(s) outside (31000, 120000) Pa")
    }
    if (length(issues)) {
        abort(
            sprintf(
                paste(
                    "Source weather data validation failed.",
                    "Invalid CLIMATE_DATA series for ID %s: %s.",
                    "Changing radiation_time cannot resolve these source-field errors."
                ),
                climate_id,
                paste(issues, collapse = "; ")
            ),
            class = "destep_invalid_climate_data"
        )
    }
    invisible(climate)
}

# Read the unique site metadata row required by the EPW LOCATION header.
epw__environment <- function(dest) {
    if (!db_has_rows(dest, "ENVIRONMENT")) {
        abort(
            "No ENVIRONMENT rows found in the DeST model.",
            class = "destep_missing_environment_data"
        )
    }
    required <- c(
        "CITY_ID",
        "CITY_NAME",
        "PROVINCE",
        "COUNTRY",
        "LATITUDE",
        "LONGITUDE",
        "ELEVATION",
        "PROPERTY"
    )
    db_assert_schema(dest, list(ENVIRONMENT = required))
    environment <- data.table::setDT(DBI::dbGetQuery(
        dest,
        paste(
            "SELECT CITY_ID, CITY_NAME, PROVINCE, COUNTRY, LATITUDE,",
            "LONGITUDE, ELEVATION, PROPERTY FROM ENVIRONMENT"
        )
    ))
    if (nrow(environment) != 1L) {
        abort(
            sprintf(
                "Expected one ENVIRONMENT row but found %i.",
                nrow(environment)
            ),
            class = "destep_invalid_environment_data"
        )
    }
    dt_force_numeric(
        environment,
        c(
            "CITY_ID",
            "LATITUDE",
            "LONGITUDE",
            "ELEVATION",
            "PROPERTY"
        )
    )
    if (
        is.na(environment$LATITUDE) ||
            abs(environment$LATITUDE) > 90 ||
            is.na(environment$LONGITUDE) ||
            abs(environment$LONGITUDE) > 180
    ) {
        abort(
            "ENVIRONMENT contains an invalid latitude or longitude.",
            class = "destep_invalid_environment_data"
        )
    }
    environment
}

# Decode the standard meridian stored in the low 16 bits of PROPERTY.
epw__time_zone <- function(environment) {
    property <- environment$PROPERTY[[1L]]
    if (!is.na(property)) {
        code <- bitwAnd(as.integer(property), 65535L)
        if (!is.na(code) && code >= 0L && code <= 36000L) {
            longitude <- if (code <= 18000L) {
                code / 100
            } else {
                -(36000L - code) / 100
            }
            time_zone <- longitude / 15
            if (time_zone >= -12 && time_zone <= 14) return(time_zone)
        }
    }
    round(environment$LONGITUDE[[1L]] / 15)
}

# Convert DeST humidity ratio to EPW dew point and RH. Mild supersaturation is
# treated as source rounding only within the supported physical bounds.
epw__humidity <- function(dry_bulb, humidity_ratio_g_kg, pressure) {
    humidity_ratio <- humidity_ratio_g_kg / 1000
    vapor_pressure <- pressure * humidity_ratio / (0.621945 + humidity_ratio)
    saturation_pressure <- 611.2 *
        exp(
            17.67 * dry_bulb / (dry_bulb + 243.5)
        )
    raw_rh <- 100 * vapor_pressure / saturation_pressure
    gamma <- log(pmax(vapor_pressure, 1e-6) / 611.2)
    raw_dew_point <- 243.5 * gamma / (17.67 - gamma)
    supersaturated <- raw_rh > 100 | raw_dew_point > dry_bulb
    # DeST stores humidity ratio at 0.01 g/kg resolution. In extreme cold (e.g.
    # -40 C where w_sat ~ 0.13 g/kg), one half-step (+/-0.005 g/kg) shifts RH by
    # ~4%; require both conventional excess AND > 0.0055 g/kg above saturation.
    sat_humidity_ratio_g_kg <- 1000 *
        0.621945 *
        saturation_pressure /
        pmax(pressure - saturation_pressure, 1e-6)
    excessive <- (raw_rh > 101.5 | raw_dew_point - dry_bulb > 0.25) &
        ((humidity_ratio_g_kg - sat_humidity_ratio_g_kg) > 0.0055)
    if (any(excessive)) {
        abort(
            sprintf(
                paste(
                    "CLIMATE_DATA supersaturation exceeds supported rounding bounds at",
                    "%i hour(s); max RH=%.6f%% and max dew-point excess=%.6f C."
                ),
                sum(excessive),
                max(raw_rh),
                max(raw_dew_point - dry_bulb)
            ),
            class = "destep_invalid_climate_data"
        )
    }

    capped_vapor_pressure <- pmin(vapor_pressure, saturation_pressure)
    capped_ratio <- 0.621945 *
        capped_vapor_pressure /
        (pressure - capped_vapor_pressure)
    list(
        dew_point_temperature = pmin(raw_dew_point, dry_bulb),
        relative_humidity = pmin(raw_rh, 100),
        audit = list(
            supersaturation_hours = sum(supersaturated),
            maximum_raw_relative_humidity_percent = max(raw_rh),
            maximum_dew_point_excess_c = max(raw_dew_point - dry_bulb),
            maximum_humidity_ratio_adjustment_g_kg = max(
                (humidity_ratio - capped_ratio) * 1000
            )
        )
    )
}

# Approximate the sine of solar altitude at each DeST HOUR timestamp using the
# NOAA fractional-year equations and local standard time. Optional precomputed
# sin_lat/cos_lat avoid repeating constant site trig calls across sub-hour steps,
# and Chebyshev identities derive 2*gamma and 3*gamma harmonics from cos(gamma)
# and sin(gamma) without extra trigonometric evaluations.
epw__solar_sine_altitude <- function(
    hour,
    latitude,
    longitude,
    time_zone,
    sin_lat = NULL,
    cos_lat = NULL
) {
    day <- hour %/% 24L + 1L
    local_hour <- hour %% 24L
    gamma <- 2 * pi / 365 * (day - 1 + (local_hour - 12) / 24)
    cos_gamma <- cos(gamma)
    sin_gamma <- sin(gamma)
    cos_2gamma <- 2 * cos_gamma * cos_gamma - 1
    sin_2gamma <- 2 * sin_gamma * cos_gamma
    cos_3gamma <- cos_gamma * (2 * cos_2gamma - 1)
    sin_3gamma <- sin_gamma * (2 * cos_2gamma + 1)
    equation_of_time <- 229.18 *
        (0.000075 +
            0.001868 * cos_gamma -
            0.032077 * sin_gamma -
            0.014615 * cos_2gamma -
            0.040849 * sin_2gamma)
    declination <- 0.006918 -
        0.399912 * cos_gamma +
        0.070257 * sin_gamma -
        0.006758 * cos_2gamma +
        0.000907 * sin_2gamma -
        0.002697 * cos_3gamma +
        0.00148 * sin_3gamma
    # Preserve exact left-to-right addition/subtraction order for bit-for-bit
    # parity with the baseline NOAA true-solar-time calculation.
    true_solar_minutes <- (local_hour *
        60 +
        equation_of_time +
        4 * longitude -
        60 * time_zone) %%
        1440
    hour_angle <- (true_solar_minutes / 4 - 180) * pi / 180
    if (is.null(sin_lat) || is.null(cos_lat)) {
        latitude <- latitude * pi / 180
        sin_lat <- sin(latitude)
        cos_lat <- cos(latitude)
    }
    sin_lat *
        sin(declination) +
        cos_lat * cos(declination) * cos(hour_angle)
}

# Accumulate positive solar-altitude counts and sine sums across sub-hour
# offsets without allocating full n x samples matrices. When offsets lie within
# +/-0.5 h of their midpoint, sin(altitude) changes by at most ~0.131 over the
# half-span (<= 0.5 h earth rotation + declination drift), so hours with
# midpoint sine < -0.15 are provably dark across every offset and skipped
# before running the sub-hour integration loop.
epw__solar_accumulate_offsets <- function(
    hour,
    offsets,
    latitude,
    longitude,
    time_zone,
    sin_lat,
    cos_lat
) {
    n <- length(hour)
    if (n == 0L || length(offsets) == 0L) {
        return(list(
            sunlit_samples = integer(n),
            sunlit_sine_sum = numeric(n)
        ))
    }

    off_range <- range(offsets)
    mid_offset <- 0.5 * (off_range[[1L]] + off_range[[2L]])
    half_span <- 0.5 * (off_range[[2L]] - off_range[[1L]])

    cand <- if (half_span <= 0.5) {
        sine_mid <- epw__solar_sine_altitude(
            hour + mid_offset,
            latitude,
            longitude,
            time_zone,
            sin_lat = sin_lat,
            cos_lat = cos_lat
        )
        which(sine_mid >= -0.15)
    } else {
        seq_len(n)
    }

    n_cand <- length(cand)
    if (n_cand == 0L) {
        return(list(
            sunlit_samples = integer(n),
            sunlit_sine_sum = numeric(n)
        ))
    }

    use_subset <- n_cand < n
    work_hour <- if (use_subset) hour[cand] else hour
    work_samples <- integer(n_cand)
    work_sine_sum <- numeric(n_cand)
    for (offset in offsets) {
        sine <- epw__solar_sine_altitude(
            work_hour + offset,
            latitude,
            longitude,
            time_zone,
            sin_lat = sin_lat,
            cos_lat = cos_lat
        )
        pos <- sine > 0
        if (any(pos)) {
            collapse::setop(work_samples, "+", pos)
            collapse::setv(sine, pos, 0, invert = TRUE)
            collapse::setop(work_sine_sum, "+", sine)
        }
    }

    if (use_subset) {
        sunlit_samples <- integer(n)
        sunlit_sine_sum <- numeric(n)
        sunlit_samples[cand] <- work_samples
        sunlit_sine_sum[cand] <- work_sine_sum
        return(list(
            sunlit_samples = sunlit_samples,
            sunlit_sine_sum = sunlit_sine_sum
        ))
    }
    list(
        sunlit_samples = work_samples,
        sunlit_sine_sum = work_sine_sum
    )
}

# Convert accumulated sunlit counts and sine sums into the hourly interval
# summary consumed by DNI estimation and physical checks.
epw__solar_finalize_interval <- function(
    sunlit_samples,
    sunlit_sine_sum,
    samples
) {
    list(
        mean_sunlit_sine = sunlit_sine_sum / pmax(sunlit_samples, 1L),
        daylight = sunlit_samples > 0L,
        sunlit_fraction = sunlit_samples / samples,
        samples = samples
    )
}

# Average positive solar altitude over the hourly support centered on the
# supplied local standard hour; the caller resolves its offset from HOUR.
# Minute midpoints avoid dividing hourly radiation by one sunrise/sunset instant.
epw__solar_interval_sine <- function(
    hour,
    latitude,
    longitude,
    time_zone,
    samples = 60L
) {
    if (
        length(samples) != 1L ||
            is.na(samples) ||
            samples < 1L ||
            samples != as.integer(samples)
    ) {
        abort(
            "`samples` must be one positive integer.",
            class = "destep_invalid_argument"
        )
    }
    samples <- as.integer(samples)
    offsets <- (seq_len(samples) - 0.5) / samples - 0.5
    # Hoist constant site trig terms once across all minute offsets.
    lat_rad <- latitude * pi / 180
    sin_lat <- sin(lat_rad)
    cos_lat <- cos(lat_rad)
    acc <- epw__solar_accumulate_offsets(
        hour,
        offsets,
        latitude,
        longitude,
        time_zone,
        sin_lat = sin_lat,
        cos_lat = cos_lat
    )
    epw__solar_finalize_interval(
        acc$sunlit_samples,
        acc$sunlit_sine_sum,
        samples
    )
}

# Compute both automatic radiation-time intervals by splitting the covered
# 1.5-hour window into three non-overlapping half-hour bins: [-0.5, 0],
# [0, +0.5], and [+0.5, +1.0]. Reusing the shared [0, +0.5] bin avoids
# evaluating it twice when comparing "centered" against "hour_start".
epw__solar_auto_intervals <- function(
    hour,
    latitude,
    longitude,
    time_zone,
    samples = 60L
) {
    if (
        length(samples) != 1L ||
            is.na(samples) ||
            samples < 2L ||
            samples != as.integer(samples) ||
            samples %% 2L != 0L
    ) {
        abort(
            "`samples` must be one positive even integer.",
            class = "destep_invalid_argument"
        )
    }
    samples <- as.integer(samples)
    half <- samples %/% 2L
    half_offsets <- (seq_len(half) - 0.5) / samples
    lat_rad <- latitude * pi / 180
    sin_lat <- sin(lat_rad)
    cos_lat <- cos(lat_rad)
    bin1 <- epw__solar_accumulate_offsets(
        hour,
        half_offsets - 0.5,
        latitude,
        longitude,
        time_zone,
        sin_lat = sin_lat,
        cos_lat = cos_lat
    )
    bin2 <- epw__solar_accumulate_offsets(
        hour,
        half_offsets,
        latitude,
        longitude,
        time_zone,
        sin_lat = sin_lat,
        cos_lat = cos_lat
    )
    bin3 <- epw__solar_accumulate_offsets(
        hour,
        half_offsets + 0.5,
        latitude,
        longitude,
        time_zone,
        sin_lat = sin_lat,
        cos_lat = cos_lat
    )
    list(
        centered = epw__solar_finalize_interval(
            bin1$sunlit_samples + bin2$sunlit_samples,
            bin1$sunlit_sine_sum + bin2$sunlit_sine_sum,
            samples
        ),
        hour_start = epw__solar_finalize_interval(
            bin2$sunlit_samples + bin3$sunlit_samples,
            bin2$sunlit_sine_sum + bin3$sunlit_sine_sum,
            samples
        )
    )
}

# Evaluate one time interpretation without stopping at its first failure, so
# automatic selection can retain comparable diagnostics for both candidates.
epw__radiation_candidate <- function(
    climate,
    environment,
    beam,
    radiation_time,
    interval = NULL
) {
    offset <- switch(
        radiation_time,
        centered = 0,
        hour_start = 0.5,
        hour_end = -0.5,
        abort(
            sprintf("Unsupported radiation_time '%s'.", radiation_time),
            class = "destep_invalid_argument"
        )
    )
    if (is.null(interval)) {
        interval <- epw__solar_interval_sine(
            climate$HOUR + offset,
            environment$LATITUDE[[1L]],
            environment$LONGITUDE[[1L]],
            epw__time_zone(environment)
        )
    }
    daylight <- interval$daylight
    direct_normal <- numeric(nrow(climate))
    direct_normal[daylight] <- beam[daylight] /
        interval$mean_sunlit_sine[daylight]
    without_sun <- beam > 0 & !daylight
    above_limit <- direct_normal > 1500
    list(
        interval = interval,
        direct_normal = direct_normal,
        offset = offset,
        diagnostics = list(
            radiation_time = radiation_time,
            passed = !any(without_sun) && !any(above_limit),
            positive_beam_without_sun_hours = sum(without_sun),
            positive_beam_without_sun_hour_sample = utils::head(
                climate$HOUR[without_sun],
                10L
            ),
            maximum_beam_without_sun_w_m2 = max(beam[without_sun], 0),
            dni_above_1500_hours = sum(above_limit),
            dni_above_1500_hour_sample = utils::head(
                climate$HOUR[above_limit],
                10L
            ),
            maximum_derived_dni_w_m2 = max(direct_normal, 0)
        )
    )
}

# Reject ambiguous or wholly inconsistent automatic candidates, keeping their
# structured evidence on the condition for callers as well as in the message.
epw__radiation_selection_error <- function(diagnostics, ambiguous) {
    summary <- vapply(
        diagnostics,
        function(x) {
            sprintf(
                "%s: beam_without_sun=%i hours, DNI_above_1500=%i hours, max_DNI=%.6f W/m2",
                x$radiation_time,
                x$positive_beam_without_sun_hours,
                x$dni_above_1500_hours,
                x$maximum_derived_dni_w_m2
            )
        },
        character(1L)
    )
    # Passing both candidates leaves the timestamp unresolved; failing one or
    # both does not by itself locate an error in the upstream weather record.
    reason <- if (ambiguous) {
        paste(
            "Both radiation-time candidates pass; the interval is ambiguous.",
            "The hour interpretation cannot be determined from these checks;",
            "this does not establish a source weather data error.",
            "Specify radiation_time='centered' or 'hour_start' from source provenance."
        )
    } else {
        paste(
            "Neither radiation-time candidate passes.",
            "Source weather radiation checks fail under both supported hour interpretations;",
            "choosing between them cannot resolve the failures.",
            "Check the original HORI_TOTAL_RAD/HORI_SCATTER_RAD values, units",
            "and site metadata against the source hour definition.",
            "No source radiation values were shifted or clipped."
        )
    }
    abort(
        paste(reason, paste(summary, collapse = "; ")),
        class = "destep_radiation_time_error",
        radiation_time_requested = "auto",
        reason = if (ambiguous) "ambiguous" else "no_valid_candidate",
        candidates = diagnostics
    )
}

epw__radiation_provenance_diagnostics <- function(
    climate,
    environment
) {
    ghi <- as.double(climate$HORI_TOTAL_RAD)
    pos <- which(!is.na(ghi) & ghi > 0)
    cma_frac <- if (length(pos) > 0L) {
        step_w_m2 <- 10000 / 3600
        residual <- abs(ghi[pos] - round(ghi[pos] / step_w_m2) * step_w_m2)
        mean(residual <= 0.02)
    } else {
        NA_real_
    }
    noon_offset_min <- if (nrow(climate) >= 24L && length(pos) > 0L) {
        hr <- as.double(climate$HOUR[pos])
        day <- hr %/% 24 + 1
        local_hour <- hr %% 24
        gamma <- 2 * pi / 365 * (day - 1)
        eot_min <- 229.18 *
            (0.000075 +
                0.001868 * cos(gamma) -
                0.032077 * sin(gamma) -
                0.014615 * cos(2 * gamma) -
                0.040849 * sin(2 * gamma))
        tz <- epw__time_zone(environment)
        lon <- as.double(environment$LONGITUDE[[1L]])
        local_noon <- 12 + (60 * tz - 4 * lon - eot_min) / 60
        diff_h <- ((local_hour - local_noon + 12) %% 24) - 12
        60 * sum(ghi[pos] * diff_h) / sum(ghi[pos])
    } else {
        NA_real_
    }
    list(
        ghi_solar_noon_offset_minutes = noon_offset_min,
        cma_001mj_quantized_fraction = cma_frac
    )
}

# Derive hourly DNI using an explicit or uniquely passing interval. Dividing by
# the mean sunlit sine estimates full-hour normal radiation under constant
# sunlit DNI; it cannot recover the within-hour irradiance distribution.
epw__radiation <- function(
    climate,
    environment,
    radiation_time = c("centered", "hour_start", "hour_end", "auto"),
    weather_repair = c("dest_compat", "strict")
) {
    radiation_time <- match.arg(radiation_time)
    weather_repair <- match.arg(weather_repair)
    provenance <- epw__radiation_provenance_diagnostics(climate, environment)
    global_raw <- as.double(climate$HORI_TOTAL_RAD)
    diffuse <- as.double(climate$HORI_SCATTER_RAD)
    discrepancy <- diffuse - global_raw
    big_inv <- discrepancy > 1
    dhi_clamped_hours <- integer()
    max_dhi_clamped <- 0
    if (any(big_inv)) {
        if (identical(weather_repair, "strict")) {
            abort(
                sprintf(
                    paste(
                        "Source weather data error:",
                        "HORI_SCATTER_RAD exceeds HORI_TOTAL_RAD by more than 1 W/m2",
                        "at %i hour(s); maximum excess is %.6f W/m2.",
                        "This field inconsistency is independent of radiation_time;",
                        "check the original radiation values and units."
                    ),
                    sum(big_inv),
                    max(discrepancy)
                ),
                class = "destep_invalid_climate_data"
            )
        }
        dhi_clamped_hours <- as.integer(climate$HOUR[big_inv])
        max_dhi_clamped <- max(discrepancy[big_inv])
        # Match verified native DeST bshell.exe behavior: DHI <- min(DHI, GHI).
        diffuse[big_inv] <- global_raw[big_inv]
        warn(
            sprintf(
                paste(
                    "weather_repair='dest_compat': clamped HORI_SCATTER_RAD > HORI_TOTAL_RAD + 1",
                    "using DHI <- min(DHI, GHI) at %i hour(s), including HOUR %s",
                    "(max excess %.2f W/m2)."
                ),
                length(dhi_clamped_hours),
                fmt_integer_sample(dhi_clamped_hours),
                max_dhi_clamped
            ),
            class = "destep_epw_dhi_clamped_to_ghi",
            hours = dhi_clamped_hours,
            max_excess_w_m2 = max_dhi_clamped
        )
    }
    global <- pmax(global_raw, diffuse)
    beam_horizontal <- pmax(global - diffuse, 0)
    requested <- radiation_time
    choices <- if (requested == "auto") {
        c("centered", "hour_start")
    } else {
        requested
    }
    # Only centered and hour_start participate in automatic selection; explicit
    # requests (including "hour_end") evaluate once without fallback.
    auto_intervals <- if (requested == "auto") {
        epw__solar_auto_intervals(
            climate$HOUR,
            environment$LATITUDE[[1L]],
            environment$LONGITUDE[[1L]],
            epw__time_zone(environment)
        )
    }
    candidates <- lapply(choices, function(choice) {
        epw__radiation_candidate(
            climate,
            environment,
            beam_horizontal,
            choice,
            interval = if (!is.null(auto_intervals)) auto_intervals[[choice]]
        )
    })
    names(candidates) <- choices
    diagnostics <- lapply(candidates, `[[`, "diagnostics")
    if (requested == "auto") {
        passed <- vapply(diagnostics, `[[`, logical(1L), "passed")
        if (sum(passed) != 1L) {
            epw__radiation_selection_error(diagnostics, all(passed))
        }
        radiation_time <- choices[passed]
    }
    selected <- candidates[[radiation_time]]
    solar_interval <- selected$interval
    solar_offset <- selected$offset
    daylight <- solar_interval$daylight
    direct_normal <- selected$direct_normal

    unrepresented <- beam_horizontal > 0 & !daylight
    night_beam_hours <- integer()
    discarded_night_beam <- 0
    if (any(unrepresented)) {
        if (identical(weather_repair, "strict")) {
            abort(
                sprintf(
                    paste(
                        "Positive horizontal beam radiation without sunlight at",
                        "%i hour(s), including HOUR %s; radiation_time='%s'.",
                        "The source radiation, site metadata and selected hour interpretation",
                        "are inconsistent; this check alone does not identify which is wrong.",
                        "Verify the original values and source hour definition.",
                        "No source radiation values were shifted or clipped."
                    ),
                    sum(unrepresented),
                    fmt_integer_sample(climate$HOUR[unrepresented]),
                    radiation_time
                ),
                class = "destep_invalid_radiation"
            )
        }
        night_beam_hours <- as.integer(climate$HOUR[unrepresented])
        discarded_vec <- beam_horizontal[unrepresented]
        discarded_night_beam <- sum(discarded_vec)
        direct_normal[unrepresented] <- 0
        global[unrepresented] <- diffuse[unrepresented]
        warn(
            sprintf(
                paste(
                    "weather_repair='dest_compat': zeroed positive horizontal beam",
                    "without sunlight (DNI=0, GHI=DHI) at %i hour(s), including HOUR %s",
                    "(total %.2f Wh/m2; max %.2f W/m2); radiation_time='%s'."
                ),
                length(night_beam_hours),
                fmt_integer_sample(night_beam_hours),
                discarded_night_beam,
                max(discarded_vec),
                radiation_time
            ),
            class = "destep_epw_night_beam_zeroed",
            hours = night_beam_hours,
            discarded_beam_wh_m2 = discarded_night_beam,
            max_beam_w_m2 = max(discarded_vec)
        )
    }

    above_limit <- direct_normal > 1500
    dni_capped_hours <- integer()
    max_uncapped_dni <- max(direct_normal, 0)
    if (any(above_limit)) {
        if (identical(weather_repair, "strict")) {
            abort(
                sprintf(
                    paste(
                        "Derived direct normal radiation exceeds 1500 W/m2;",
                        "maximum is %.6f W/m2 at HOUR %s; radiation_time='%s'.",
                        "The source radiation, site metadata and selected hour interpretation",
                        "are inconsistent; this check alone does not identify which is wrong.",
                        "Verify the original values and source hour definition.",
                        "No source radiation values were shifted or clipped."
                    ),
                    max(direct_normal),
                    climate$HOUR[[which.max(direct_normal)]],
                    radiation_time
                ),
                class = "destep_invalid_radiation"
            )
        }
        dni_capped_hours <- as.integer(climate$HOUR[above_limit])
        max_uncapped_dni <- max(direct_normal[above_limit])
        direct_normal[above_limit] <- 1500
        capped_beam <- 1500 * solar_interval$mean_sunlit_sine[above_limit]
        diffuse[above_limit] <- pmax(global[above_limit] - capped_beam, 0)
        warn(
            sprintf(
                paste(
                    "weather_repair='dest_compat': capped derived DNI to 1500 W/m2",
                    "(conserving GHI = DHI + beam) at %i hour(s), including HOUR %s",
                    "(max uncapped %.2f W/m2); radiation_time='%s'."
                ),
                length(dni_capped_hours),
                fmt_integer_sample(dni_capped_hours),
                max_uncapped_dni,
                radiation_time
            ),
            class = "destep_epw_dni_capped",
            hours = dni_capped_hours,
            max_uncapped_dni_w_m2 = max_uncapped_dni
        )
    }

    rep_time <- switch(
        radiation_time,
        centered = "hourly interval centered on DeST HOUR timestamp",
        hour_start = "hourly interval from DeST HOUR to HOUR + 1",
        hour_end = "hourly interval from DeST HOUR - 1 to HOUR"
    )

    list(
        global_horizontal = global,
        direct_normal = direct_normal,
        diffuse_horizontal = diffuse,
        daylight = daylight,
        audit = list(
            weather_repair = weather_repair,
            dhi_above_ghi_rounding_hours = sum(discrepancy > 0 & !big_inv),
            maximum_dhi_above_ghi_w_m2 = max(discrepancy[!big_inv], 0),
            dhi_clamped_to_ghi_hours = length(dhi_clamped_hours),
            dhi_clamped_to_ghi_hour_sample = utils::head(
                dhi_clamped_hours,
                10L
            ),
            maximum_dhi_clamped_w_m2 = max_dhi_clamped,
            positive_beam_horizontal_at_nonpositive_solar_altitude_hours = sum(
                beam_horizontal > 0 & !daylight
            ),
            maximum_discarded_beam_horizontal_w_m2 = max(
                beam_horizontal[!daylight],
                0
            ),
            night_beam_zeroed_hours = length(night_beam_hours),
            night_beam_zeroed_hour_sample = utils::head(night_beam_hours, 10L),
            discarded_night_beam_wh_m2 = discarded_night_beam,
            dni_capped_hours = length(dni_capped_hours),
            dni_capped_hour_sample = utils::head(dni_capped_hours, 10L),
            maximum_uncapped_dni_w_m2 = max_uncapped_dni,
            maximum_derived_dni_w_m2 = max(direct_normal, 0),
            radiation_time = radiation_time,
            radiation_time_requested = requested,
            radiation_time_selection_reason = if (requested == "auto") {
                "only_candidate_passing_physical_checks"
            } else {
                "explicit_or_default"
            },
            radiation_time_candidates = diagnostics,
            solar_interval_start_offset_hours = solar_offset - 0.5,
            solar_interval_end_offset_hours = solar_offset + 0.5,
            solar_representative_time = rep_time,
            solar_interval_samples = solar_interval$samples,
            partial_sunlight_hours = sum(
                solar_interval$sunlit_fraction > 0 &
                    solar_interval$sunlit_fraction < 1
            ),
            ghi_solar_noon_offset_minutes = provenance$ghi_solar_noon_offset_minutes,
            cma_001mj_quantized_fraction = provenance$cma_001mj_quantized_fraction
        )
    )
}

# Mark derived meteorological quantities with E and derived DNI with D, using
# uncertainty 9 because the source database does not provide uncertainty data.
epw__source_flags <- function(daylight) {
    # Only the seventh pair changes. Construct the two strings once rather
    # than rebuilding the same 22 pairs for all 8760 hourly records.
    checkmate::assert_logical(daylight, any.missing = FALSE)
    suffix <- paste(rep("?9", 15L), collapse = "")
    flags <- data.table::fifelse(
        daylight,
        paste0("?9E9E9?9?9?9D9", suffix),
        paste0("?9E9E9?9?9?9?0", suffix)
    )
    names(flags) <- names(daylight)
    flags
}

# Construct the dynamic EPW weather series and attach machine-readable
# diagnostics. Constant missing-code columns and calendar timestamps are baked
# during serialization rather than replicated across 8,760 rows here.
epw__data <- function(
    climate,
    environment,
    radiation_time = "centered",
    wind_audit = NULL,
    weather_repair = "dest_compat"
) {
    humidity <- epw__humidity(
        climate$DRY_BULB_T,
        climate$DAMP,
        climate$B
    )
    radiation <- epw__radiation(
        climate,
        environment,
        radiation_time,
        weather_repair = weather_repair
    )
    ref_year <- as.integer(format(DEST_REF_YEAR_START, "%Y"))
    data <- data.table::data.table(
        data_source = epw__source_flags(radiation$daylight),
        dry_bulb_temperature = climate$DRY_BULB_T,
        dew_point_temperature = humidity$dew_point_temperature,
        relative_humidity = humidity$relative_humidity,
        atmospheric_pressure = climate$B,
        horizontal_infrared_radiation_intensity_from_sky = 5.6697e-8 *
            climate$T_SKY^4,
        global_horizontal_radiation = radiation$global_horizontal,
        direct_normal_radiation = radiation$direct_normal,
        diffuse_horizontal_radiation = radiation$diffuse_horizontal,
        wind_direction = epw__wind_direction(climate$WD),
        wind_speed = climate$WS
    )
    list(
        data = data,
        audit = c(
            list(
                climate_id = unique(climate$ID),
                hour_count = nrow(climate),
                hour_minimum = min(climate$HOUR),
                hour_maximum = max(climate$HOUR),
                epw_year = ref_year,
                epw_start_day_of_week = "Monday",
                epw_minute = 60L,
                time_zone = epw__time_zone(environment)
            ),
            wind_audit,
            humidity$audit,
            radiation$audit
        )
    )
}

# Convert the DeST 16-point wind code to degrees clockwise from north.
epw__wind_direction <- function(wind_direction) {
    data.table::fifelse(wind_direction == 0, 0, (wind_direction - 1) * 22.5)
}

# Ask eplusr for its version-matched EPW missing-code table using a minimal
# 1-day placeholder template and cache it per eplusr version.
epw__missing_codes <- function() {
    key <- as.character(utils::packageVersion("eplusr"))
    if (exists(key, envir = .epw_cache, inherits = FALSE)) {
        return(get(key, envir = .epw_cache, inherits = FALSE))
    }
    epw <- conv__read_epw_lines(
        epw__missing_template_lines(),
        prefix = "destep-missing-code-"
    )
    codes <- epw$missing_code()
    assign(key, codes, envir = .epw_cache)
    codes
}

# Generate and cache the pre-formatted non-leap 2001 calendar prefix
# ("YYYY,M,D,H,60") shared by template lookup and full EPW serialization.
epw__calendar_prefix <- function() {
    key <- paste0("calendar_prefix_", format(DEST_REF_YEAR_START, "%Y-%m-%d"))
    if (exists(key, envir = .epw_cache, inherits = FALSE)) {
        return(get(key, envir = .epw_cache, inherits = FALSE))
    }
    ref_year <- as.integer(format(DEST_REF_YEAR_START, "%Y"))
    dates <- seq(DEST_REF_YEAR_START, length.out = 365L, by = "day")
    month <- rep(as.integer(format(dates, "%m")), each = 24L)
    day <- rep(as.integer(format(dates, "%d")), each = 24L)
    hour <- rep(seq_len(24L), times = length(dates))
    prefix <- sprintf("%d,%d,%d,%d,60", ref_year, month, day, hour)
    assign(key, prefix, envir = .epw_cache)
    prefix
}

# Build the eight-line EPW header block shared between template and export runs.
epw__format_header <- function(
    location_line,
    comment1,
    comment2,
    data_periods = "DATA PERIODS,1,1,Data,Monday, 1/ 1,12/31"
) {
    c(
        location_line,
        "DESIGN CONDITIONS,0",
        "TYPICAL/EXTREME PERIODS,0",
        "GROUND TEMPERATURES,0",
        "HOLIDAYS/DAYLIGHT SAVINGS,No,0,0,0",
        paste0("COMMENTS 1,", comment1),
        paste0("COMMENTS 2,", comment2),
        data_periods
    )
}

# Build a minimal valid 1-day placeholder EPW used only to query eplusr's
# version-matched missing-code table once per session.
epw__missing_template_lines <- function() {
    header <- epw__format_header(
        "LOCATION,DeST Template,NA,Unknown,DeST,000000,0,0,0,0",
        "Generated by destep for EPW missing-code lookup",
        "Weather data are placeholders",
        data_periods = "DATA PERIODS,1,1,Data,Monday, 1/ 1, 1/ 1"
    )
    prefix <- epw__calendar_prefix()[seq_len(24L)]
    data <- paste0(
        prefix,
        ",?,20,10,50,101325,9999,9999,300,0,",
        "9999,0,999999,999999,999999,9999,0,0,99,99,9999,",
        "99999,9,999999999,999,0.999,999,99,999,999,99"
    )
    c(header, data)
}

# Bake the 19 constant EPW missing-code columns once into a single sprintf
# template so hourly row serialization formats only the 12 varying fields.
epw__row_format <- function(missing) {
    escape_pct <- function(x) gsub("%", "%%", x, fixed = TRUE)
    extraterrestrial <- escape_pct(sprintf(
        "%.10g,%.10g",
        missing$extraterrestrial_horizontal_radiation,
        missing$extraterrestrial_direct_normal_radiation
    ))
    illuminance <- escape_pct(sprintf(
        "%.10g,%.10g,%.10g,%.10g",
        missing$global_horizontal_illuminance,
        missing$direct_normal_illuminance,
        missing$diffuse_horizontal_illuminance,
        missing$zenith_luminance
    ))
    tail_missing <- escape_pct(sprintf(
        paste0(
            "%.10g,%.10g,%.10g,%.10g,%d,%s,",
            "%.10g,%.10g,%.10g,%d,%.10g,%.10g,%.10g"
        ),
        missing$total_sky_cover,
        missing$opaque_sky_cover,
        missing$visibility,
        missing$ceiling_height,
        missing$present_weather_observation,
        missing$present_weather_codes,
        missing$precipitable_water,
        missing$aerosol_optical_depth,
        missing$snow_depth,
        missing$days_since_last_snow,
        missing$albedo,
        missing$liquid_precip_depth,
        missing$liquid_precip_rate
    ))
    paste0(
        "%s,%s,%.10g,%.10g,%.10g,%.10g,",
        extraterrestrial,
        ",%.10g,%.10g,%.10g,%.10g,",
        illuminance,
        ",%.10g,%.10g,",
        tail_missing
    )
}

# Format a complete EPW line vector with hour-ending timestamps on the non-leap
# 2001 calendar. Converted schedules select dates independently of weekdays.
epw__format_lines <- function(
    weather,
    environment,
    missing,
    radiation_time = "centered",
    radiation_time_requested = radiation_time,
    weather_repair = "dest_compat"
) {
    header <- epw__format_header(
        sprintf(
            "LOCATION,%s,%s,%s,DeST CLIMATE_DATA,%s,%s,%s,%s,%s",
            epw__header_value(environment$CITY_NAME, "DeST"),
            epw__header_value(environment$PROVINCE, "NA"),
            epw__header_value(environment$COUNTRY, "Unknown"),
            epw__header_value(environment$CITY_ID, "000000"),
            epw__header_value(environment$LATITUDE, 0),
            epw__header_value(environment$LONGITUDE, 0),
            epw__header_value(epw__time_zone(environment), 0),
            epw__header_value(environment$ELEVATION, 0)
        ),
        "Generated by destep from DeST CLIMATE_DATA",
        sprintf(
            paste(
                "DNI estimated from GHI and DHI; radiation_time=%s;",
                "requested=%s; weather_repair=%s;",
                "mild supersaturation capped within supported bounds"
            ),
            radiation_time,
            radiation_time_requested,
            weather_repair
        )
    )
    data <- sprintf(
        epw__row_format(missing),
        epw__calendar_prefix(),
        weather$data_source,
        weather$dry_bulb_temperature,
        weather$dew_point_temperature,
        weather$relative_humidity,
        weather$atmospheric_pressure,
        weather$horizontal_infrared_radiation_intensity_from_sky,
        weather$global_horizontal_radiation,
        weather$direct_normal_radiation,
        weather$diffuse_horizontal_radiation,
        weather$wind_direction,
        weather$wind_speed
    )
    c(header, data)
}

# Normalize required LOCATION values and prevent comma-delimited header damage.
epw__header_value <- function(value, default) {
    value <- as.character(value[[1L]])
    if (is.na(value) || !nzchar(value)) {
        value <- as.character(default)
    }
    gsub(",", " ", value, fixed = TRUE)
}
