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
#'   the ASHRAE 140 TF models prepared from TMY3. `"auto"` evaluates both
#'   intervals and selects one only when it alone passes the sunlight and DNI
#'   checks. If both pass or both fail, conversion stops with both diagnostics.
#'   Explicit choices should follow source provenance.
#'
#' @details
#' DNI is estimated from horizontal beam radiation and the mean positive sine
#' of solar altitude over the selected interval. GHI and DHI alone do not
#' uniquely recover measured hourly DNI; the estimate assumes constant DNI
#' during the sunlit part of the interval. No radiation values are shifted or
#' interpolated, and output rows retain the EPW hours 1 through 24.
#' The centered convention retains the existing conversion approximation;
#' its solar support is half an hour earlier than the EPW record interval.
#' Inconsistent positive beam radiation without sunlight and DNI above
#' 1500 W/m2 are rejected rather than discarded or clipped.
#'
#' Automatic selection is an inference from physical consistency, not proof of
#' the source timestamp definition. It never selects the smaller DNI or the
#' candidate with fewer failures. With no discriminating radiation (including
#' an all-zero year), both candidates can pass and an explicit choice is needed.
#' The audit records the requested and selected conventions, selection reason,
#' and candidate diagnostics. Automatic-selection errors inherit from
#' `destep_radiation_time_error` and expose these diagnostics as `$candidates`.
#'
#' @return An `eplusr::Epw` object. The `destep_audit` attribute records input
#'   repairs and radiation diagnostics.
#'
#' @export
to_epw <- function(dest, radiation_time = c("centered", "hour_start", "auto")) {
    radiation_time <- match.arg(radiation_time)
    connection <- epw__connection(dest)
    con <- connection$con
    if (isTRUE(connection$disconnect)) {
        on.exit(DBI::dbDisconnect(con), add = TRUE)
    }

    climate <- epw__climate_data(con)
    environment <- epw__environment(con)
    missing <- epw__missing_codes()
    converted <- epw__data(climate, environment, missing, radiation_time)

    path <- tempfile("destep-", fileext = ".epw")
    on.exit(unlink(path), add = TRUE)
    epw__write(
        path,
        converted$data,
        environment,
        converted$audit$radiation_time,
        radiation_time
    )
    epw <- suppressWarnings(eplusr::read_epw(path))
    # Detach the deleted temporary backing path so the returned in-memory Epw
    # does not carry a dangling file path; callers persist via $save().
    private <- eplusr::get_priv_env(epw)
    private$m_path <- NULL
    attr(epw, "destep_audit") <- converted$audit
    epw
}

# Open a supported DeST input and share read_dest()'s Access fallback behavior.
epw__connection <- function(dest) {
    if (inherits(dest, "DBIConnection")) {
        if (!DBI::dbIsValid(dest)) {
            stop("`dest` is not a valid DBI connection.", call. = FALSE)
        }
        return(list(con = dest, disconnect = FALSE))
    }
    if (!is.character(dest) || length(dest) != 1L || is.na(dest)) {
        stop(
            "`dest` must be a DBI connection or a path to a DeST database.",
            call. = FALSE
        )
    }
    if (!file.exists(dest)) {
        stop("DeST database does not exist: ", dest, call. = FALSE)
    }

    extension <- tolower(tools::file_ext(dest))
    if (extension %in% c("accdb", "mdb")) {
        return(list(con = read_dest(dest), disconnect = TRUE))
    }
    list(con = DBI::dbConnect(RSQLite::SQLite(), dest), disconnect = TRUE)
}

# Select and validate the single complete non-leap CLIMATE_DATA series.
epw__climate_data <- function(dest) {
    if (!db_has_rows(dest, "CLIMATE_DATA")) {
        stop("No CLIMATE_DATA rows found in the DeST model.", call. = FALSE)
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
    missing <- setdiff(required, DBI::dbListFields(dest, "CLIMATE_DATA"))
    if (length(missing)) {
        stop(
            sprintf(
                "CLIMATE_DATA is missing required field(s): %s",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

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
    climate <- epw__expand_sparse_wind(climate)
    epw__validate_climate(climate, climate_id)
    climate
}

# Cache version-matched eplusr EPW missing codes across to_epw() calls.
.epw_cache <- new.env(parent = emptyenv())

# Expand the six-hourly wind observations stored by DeST Access models using
# the same zero-initialized last-observation rule found in DeST's solver input.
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
    attr(climate, "destep_wind_audit") <- list(
        wind_speed_filled_hours = unname(missing[["WS"]]),
        wind_direction_filled_hours = unname(missing[["WD"]]),
        wind_fill_method = paste(
            "zero-initialized last observation carried forward",
            "matching DeST solver serialization"
        )
    )
    climate
}

# Resolve the active climate through ENVIRONMENT/SYS_CITY when possible, then
# fall back only when CLIMATE_DATA itself contains one unambiguous ID.
epw__select_climate_id <- function(dest) {
    resolved <- epw__resolved_city_climate_ids(dest)
    if (length(resolved) == 1L) {
        return(resolved[[1L]])
    }
    if (length(resolved) > 1L) {
        stop(
            sprintf(
                "Multiple CLIMATE_DATA IDs are referenced by ENVIRONMENT/SYS_CITY: %s",
                paste(resolved, collapse = ", ")
            ),
            call. = FALSE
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
    stop(
        sprintf(
            paste(
                "Cannot choose CLIMATE_DATA ID; multiple IDs are present and",
                "ENVIRONMENT/SYS_CITY did not select one: %s"
            ),
            paste(ids, collapse = ", ")
        ),
        call. = FALSE
    )
}

# Return city-linked climate IDs without guessing when library rows are absent.
epw__resolved_city_climate_ids <- function(dest) {
    tables <- DBI::dbListTables(dest)
    if (!all(c("ENVIRONMENT", "SYS_CITY", "CLIMATE_DATA") %in% tables)) {
        return(numeric())
    }
    if (
        !db_has_fields(dest, "ENVIRONMENT", "CITY_ID") ||
            !db_has_fields(dest, "SYS_CITY", c("CITY_ID", "CLIMATE_ID"))
    ) {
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
    if (nrow(climate) != 8760L) {
        issues <- c(
            issues,
            sprintf("expected 8760 rows but found %i", nrow(climate))
        )
    }
    if (anyNA(hour)) {
        issues <- c(issues, "HOUR contains missing values")
    } else {
        missing_hour <- setdiff(0:8759, hour)
        duplicate_hour <- unique(hour[collapse::fduplicated(hour)])
        unexpected_hour <- setdiff(hour, 0:8759)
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
    for (field in core) {
        if (anyNA(climate[[field]])) {
            issues <- c(issues, sprintf("%s contains missing values", field))
        }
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
        stop(
            sprintf(
                paste(
                    "Source weather data validation failed.",
                    "Invalid CLIMATE_DATA series for ID %s: %s.",
                    "Changing radiation_time cannot resolve these source-field errors."
                ),
                climate_id,
                paste(issues, collapse = "; ")
            ),
            call. = FALSE
        )
    }
    invisible(climate)
}

# Read the unique site metadata row required by the EPW LOCATION header.
epw__environment <- function(dest) {
    if (!db_has_rows(dest, "ENVIRONMENT")) {
        stop("No ENVIRONMENT rows found in the DeST model.", call. = FALSE)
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
    missing <- setdiff(required, DBI::dbListFields(dest, "ENVIRONMENT"))
    if (length(missing)) {
        stop(
            sprintf(
                "ENVIRONMENT is missing required field(s): %s",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }
    environment <- data.table::as.data.table(DBI::dbGetQuery(
        dest,
        paste(
            "SELECT CITY_ID, CITY_NAME, PROVINCE, COUNTRY, LATITUDE,",
            "LONGITUDE, ELEVATION, PROPERTY FROM ENVIRONMENT"
        )
    ))
    if (nrow(environment) != 1L) {
        stop(
            sprintf(
                "Expected one ENVIRONMENT row but found %i.",
                nrow(environment)
            ),
            call. = FALSE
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
        stop(
            "ENVIRONMENT contains an invalid latitude or longitude.",
            call. = FALSE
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
    excessive <- raw_rh > 101.5 | raw_dew_point - dry_bulb > 0.25
    if (any(excessive)) {
        stop(
            sprintf(
                paste(
                    "CLIMATE_DATA supersaturation exceeds supported rounding bounds at",
                    "%i hour(s); max RH=%.6f%% and max dew-point excess=%.6f C."
                ),
                sum(excessive),
                max(raw_rh),
                max(raw_dew_point - dry_bulb)
            ),
            call. = FALSE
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
# sin_lat/cos_lat avoid repeating constant site trig calls across sub-hour steps.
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
    gamma2 <- 2 * gamma
    cos_2gamma <- cos(gamma2)
    sin_2gamma <- sin(gamma2)
    gamma3 <- 3 * gamma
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
        0.002697 * cos(gamma3) +
        0.00148 * sin(gamma3)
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
        stop("`samples` must be one positive integer.", call. = FALSE)
    }
    samples <- as.integer(samples)
    offsets <- (seq_len(samples) - 0.5) / samples - 0.5
    n <- length(hour)
    # Hoist constant site trig terms and accumulate sunlit counts/sines across
    # minute offsets to avoid allocating three n x samples matrices.
    lat_rad <- latitude * pi / 180
    sin_lat <- sin(lat_rad)
    cos_lat <- cos(lat_rad)
    sunlit_samples <- numeric(n)
    sunlit_sine_sum <- numeric(n)
    for (offset in offsets) {
        sine <- epw__solar_sine_altitude(
            hour + offset,
            latitude,
            longitude,
            time_zone,
            sin_lat = sin_lat,
            cos_lat = cos_lat
        )
        pos <- sine > 0
        if (any(pos)) {
            sunlit_samples[pos] <- sunlit_samples[pos] + 1
            sunlit_sine_sum[pos] <- sunlit_sine_sum[pos] + sine[pos]
        }
    }
    mean_sunlit_sine <- sunlit_sine_sum / pmax(sunlit_samples, 1L)
    list(
        mean_sunlit_sine = mean_sunlit_sine,
        daylight = sunlit_samples > 0L,
        sunlit_fraction = sunlit_samples / samples,
        samples = samples
    )
}

# Evaluate one time interpretation without stopping at its first failure, so
# automatic selection can retain comparable diagnostics for both candidates.
epw__radiation_candidate <- function(
    climate,
    environment,
    beam,
    radiation_time
) {
    offset <- if (radiation_time == "hour_start") 0.5 else 0
    interval <- epw__solar_interval_sine(
        climate$HOUR + offset,
        environment$LATITUDE[[1L]],
        environment$LONGITUDE[[1L]],
        epw__time_zone(environment)
    )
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
    stop(errorCondition(
        paste(reason, paste(summary, collapse = "; ")),
        class = "destep_radiation_time_error",
        radiation_time_requested = "auto",
        reason = if (ambiguous) "ambiguous" else "no_valid_candidate",
        candidates = diagnostics
    ))
}

# Derive hourly DNI using an explicit or uniquely passing interval. Dividing by
# the mean sunlit sine estimates full-hour normal radiation under constant
# sunlit DNI; it cannot recover the within-hour irradiance distribution.
epw__radiation <- function(
    climate,
    environment,
    radiation_time = c("centered", "hour_start", "auto")
) {
    radiation_time <- match.arg(radiation_time)
    discrepancy <- climate$HORI_SCATTER_RAD - climate$HORI_TOTAL_RAD
    if (any(discrepancy > 1)) {
        stop(
            sprintf(
                paste(
                    "Source weather data error:",
                    "HORI_SCATTER_RAD exceeds HORI_TOTAL_RAD by more than 1 W/m2",
                    "at %i hour(s); maximum excess is %.6f W/m2.",
                    "This field inconsistency is independent of radiation_time;",
                    "check the original radiation values and units."
                ),
                sum(discrepancy > 1),
                max(discrepancy)
            ),
            call. = FALSE
        )
    }
    global <- pmax(climate$HORI_TOTAL_RAD, climate$HORI_SCATTER_RAD)
    beam_horizontal <- pmax(global - climate$HORI_SCATTER_RAD, 0)
    requested <- radiation_time
    choices <- if (requested == "auto") {
        c("centered", "hour_start")
    } else {
        requested
    }
    # Only two fixed candidates are evaluated. Explicit requests are evaluated
    # once and never retried under a different interpretation on failure.
    candidates <- lapply(choices, function(choice) {
        epw__radiation_candidate(climate, environment, beam_horizontal, choice)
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
    unrepresented <- beam_horizontal > 0 & !daylight
    if (any(unrepresented)) {
        stop(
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
            call. = FALSE
        )
    }
    direct_normal <- selected$direct_normal
    if (any(direct_normal > 1500)) {
        stop(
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
            call. = FALSE
        )
    }

    list(
        global_horizontal = global,
        direct_normal = direct_normal,
        diffuse_horizontal = climate$HORI_SCATTER_RAD,
        daylight = daylight,
        audit = list(
            dhi_above_ghi_rounding_hours = sum(discrepancy > 0),
            maximum_dhi_above_ghi_w_m2 = max(discrepancy, 0),
            positive_beam_horizontal_at_nonpositive_solar_altitude_hours = sum(
                beam_horizontal > 0 & !daylight
            ),
            maximum_discarded_beam_horizontal_w_m2 = max(
                beam_horizontal[!daylight],
                0
            ),
            maximum_derived_dni_w_m2 = max(direct_normal),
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
            solar_representative_time = if (radiation_time == "centered") {
                "hourly interval centered on DeST HOUR timestamp"
            } else {
                "hourly interval from DeST HOUR to HOUR + 1"
            },
            solar_interval_samples = solar_interval$samples,
            partial_sunlight_hours = sum(
                solar_interval$sunlit_fraction > 0 &
                    solar_interval$sunlit_fraction < 1
            )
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

# Construct the 35 EPW data fields and attach machine-readable diagnostics.
epw__data <- function(
    climate,
    environment,
    missing,
    radiation_time = "centered"
) {
    humidity <- epw__humidity(
        climate$DRY_BULB_T,
        climate$DAMP,
        climate$B
    )
    radiation <- epw__radiation(climate, environment, radiation_time)
    datetime <- as.POSIXct("2001-01-01 01:00:00", tz = "UTC") +
        climate$HOUR * 3600
    data <- data.table::data.table(
        datetime = datetime,
        year = 2001L,
        data_source = epw__source_flags(radiation$daylight),
        dry_bulb_temperature = climate$DRY_BULB_T,
        dew_point_temperature = humidity$dew_point_temperature,
        relative_humidity = humidity$relative_humidity,
        atmospheric_pressure = climate$B,
        extraterrestrial_horizontal_radiation = missing$extraterrestrial_horizontal_radiation,
        extraterrestrial_direct_normal_radiation = missing$extraterrestrial_direct_normal_radiation,
        horizontal_infrared_radiation_intensity_from_sky = 5.6697e-8 *
            climate$T_SKY^4,
        global_horizontal_radiation = radiation$global_horizontal,
        direct_normal_radiation = radiation$direct_normal,
        diffuse_horizontal_radiation = radiation$diffuse_horizontal,
        global_horizontal_illuminance = missing$global_horizontal_illuminance,
        direct_normal_illuminance = missing$direct_normal_illuminance,
        diffuse_horizontal_illuminance = missing$diffuse_horizontal_illuminance,
        zenith_luminance = missing$zenith_luminance,
        wind_direction = epw__wind_direction(climate$WD),
        wind_speed = climate$WS,
        total_sky_cover = missing$total_sky_cover,
        opaque_sky_cover = missing$opaque_sky_cover,
        visibility = missing$visibility,
        ceiling_height = missing$ceiling_height,
        present_weather_observation = missing$present_weather_observation,
        present_weather_codes = missing$present_weather_codes,
        precipitable_water = missing$precipitable_water,
        aerosol_optical_depth = missing$aerosol_optical_depth,
        snow_depth = missing$snow_depth,
        days_since_last_snow = missing$days_since_last_snow,
        albedo = missing$albedo,
        liquid_precip_depth = missing$liquid_precip_depth,
        liquid_precip_rate = missing$liquid_precip_rate
    )
    list(
        data = data,
        audit = c(
            list(
                climate_id = unique(climate$ID),
                hour_count = nrow(climate),
                hour_minimum = min(climate$HOUR),
                hour_maximum = max(climate$HOUR),
                epw_year = 2001L,
                epw_start_day_of_week = "Monday",
                epw_minute = 60L,
                time_zone = epw__time_zone(environment)
            ),
            attr(climate, "destep_wind_audit"),
            humidity$audit,
            radiation$audit
        )
    )
}

# Convert the DeST 16-point wind code to degrees clockwise from north.
epw__wind_direction <- function(wind_direction) {
    data.table::fifelse(wind_direction == 0, 0, (wind_direction - 1) * 22.5)
}

# Ask eplusr for its version-matched EPW missing-code table and cache it per
# eplusr version so to_epw() avoids writing and parsing a placeholder EPW.
epw__missing_codes <- function() {
    key <- as.character(utils::packageVersion("eplusr"))
    if (exists(key, envir = .epw_cache, inherits = FALSE)) {
        return(get(key, envir = .epw_cache, inherits = FALSE))
    }
    path <- tempfile("destep-missing-code-", fileext = ".epw")
    on.exit(unlink(path), add = TRUE)
    epw__write_missing_template(path)
    codes <- suppressWarnings(eplusr::read_epw(path)$missing_code())
    assign(key, codes, envir = .epw_cache)
    codes
}

# Write a valid placeholder year used only to initialize missing-code lookup.
epw__write_missing_template <- function(path) {
    header <- c(
        "LOCATION,DeST Template,NA,Unknown,DeST,000000,0,0,0,0",
        "DESIGN CONDITIONS,0",
        "TYPICAL/EXTREME PERIODS,0",
        "GROUND TEMPERATURES,0",
        "HOLIDAYS/DAYLIGHT SAVINGS,No,0,0,0",
        "COMMENTS 1,Generated by destep for EPW missing-code lookup",
        "COMMENTS 2,Weather data are placeholders",
        "DATA PERIODS,1,1,Data,Monday, 1/ 1,12/31"
    )
    dates <- seq(as.Date("2001-01-01"), as.Date("2001-12-31"), by = "day")
    month <- rep(as.integer(format(dates, "%m")), each = 24L)
    day <- rep(as.integer(format(dates, "%d")), each = 24L)
    hour <- rep(1:24, times = length(dates))
    data <- sprintf(
        paste0(
            "2001,%d,%d,%d,60,?,20,10,50,101325,9999,9999,300,0,",
            "9999,0,999999,999999,999999,9999,0,0,99,99,9999,",
            "99999,9,999999999,999,0.999,999,99,999,999,99"
        ),
        month,
        day,
        hour
    )
    writeLines(c(header, data), path, useBytes = TRUE)
}

# Serialize a complete EPW file with hour-ending timestamps on the non-leap
# 2001 calendar. Converted schedules select dates independently of weekdays.
epw__write <- function(
    path,
    weather,
    environment,
    radiation_time = "centered",
    radiation_time_requested = radiation_time
) {
    header <- c(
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
        "DESIGN CONDITIONS,0",
        "TYPICAL/EXTREME PERIODS,0",
        "GROUND TEMPERATURES,0",
        "HOLIDAYS/DAYLIGHT SAVINGS,No,0,0,0",
        "COMMENTS 1,Generated by destep from DeST CLIMATE_DATA",
        sprintf(
            paste(
                "COMMENTS 2,DNI estimated from GHI and DHI; radiation_time=%s;",
                "requested=%s; mild supersaturation capped within supported bounds"
            ),
            radiation_time,
            radiation_time_requested
        ),
        "DATA PERIODS,1,1,Data,Monday, 1/ 1,12/31"
    )
    dates <- seq(as.Date("2001-01-01"), as.Date("2001-12-31"), by = "day")
    month <- rep(as.integer(format(dates, "%m")), each = 24L)
    day <- rep(as.integer(format(dates, "%d")), each = 24L)
    hour <- rep(1:24, times = length(dates))
    data <- sprintf(
        paste(
            "2001,%d,%d,%d,60,%s,",
            "%.10g,%.10g,%.10g,%.10g,%.10g,%.10g,%.10g,%.10g,",
            "%.10g,%.10g,%.10g,%.10g,%.10g,%.10g,%.10g,%.10g,",
            "%.10g,%.10g,%.10g,%.10g,%d,%s,%.10g,%.10g,%.10g,%d,",
            "%.10g,%.10g,%.10g",
            sep = ""
        ),
        month,
        day,
        hour,
        weather$data_source,
        weather$dry_bulb_temperature,
        weather$dew_point_temperature,
        weather$relative_humidity,
        weather$atmospheric_pressure,
        weather$extraterrestrial_horizontal_radiation,
        weather$extraterrestrial_direct_normal_radiation,
        weather$horizontal_infrared_radiation_intensity_from_sky,
        weather$global_horizontal_radiation,
        weather$direct_normal_radiation,
        weather$diffuse_horizontal_radiation,
        weather$global_horizontal_illuminance,
        weather$direct_normal_illuminance,
        weather$diffuse_horizontal_illuminance,
        weather$zenith_luminance,
        weather$wind_direction,
        weather$wind_speed,
        weather$total_sky_cover,
        weather$opaque_sky_cover,
        weather$visibility,
        weather$ceiling_height,
        weather$present_weather_observation,
        weather$present_weather_codes,
        weather$precipitable_water,
        weather$aerosol_optical_depth,
        weather$snow_depth,
        weather$days_since_last_snow,
        weather$albedo,
        weather$liquid_precip_depth,
        weather$liquid_precip_rate
    )
    writeLines(c(header, data), path, useBytes = TRUE)
}

# Normalize required LOCATION values and prevent comma-delimited header damage.
epw__header_value <- function(value, default) {
    value <- as.character(value[[1L]])
    if (is.na(value) || !nzchar(value)) {
        value <- as.character(default)
    }
    gsub(",", " ", value, fixed = TRUE)
}
