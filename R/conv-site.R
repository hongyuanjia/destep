# Site conversion module: ENVIRONMENT -> Site:Location,
# ENVIRONMENT.GROUND_REFLECT_COEF -> Site:GroundReflectance, and
# GROUND_DATA (bridged via ENVIRONMENT.CITY_ID / SYS_CITY) ->
# Site:GroundTemperature:BuildingSurface.
#
# All three converters share one cached ENVIRONMENT read and validation seam so
# multi-environment source models consistently raise
# `destep_multiple_environments`.

# Emit one consistent structured error whenever ENVIRONMENT has more than one
# row, since EnergyPlus site objects accept a single site definition per model.
site__abort_multiple_environments <- function(n, names = NULL) {
    detail <- if (!is.null(names) && length(names) > 0L) {
        sprintf("%i: %s", n, paste(names, collapse = ", "))
    } else {
        sprintf("%i", n)
    }
    abort(
        sprintf(
            "Multiple ENVIRONMENT records (%s) cannot be represented in one EnergyPlus site definition.",
            detail
        ),
        class = "destep_multiple_environments"
    )
}

# Read and validate the single DeST ENVIRONMENT record shared across site
# converters. Cached per conversion so ENVIRONMENT is queried and validated
# once per to_idf() call; returns NULL when ENVIRONMENT is absent or empty.
site__read_environment <- function(dest) {
    conv__cache_get(dest, "site_environment", function() {
        if (!db_has_rows(dest, "ENVIRONMENT")) {
            return(NULL)
        }
        available <- db_list_fields(dest, "ENVIRONMENT")
        # Select only site-relevant columns present in this schema so both full
        # DeST databases and minimal test fixtures work uniformly.
        wanted <- c(
            "ENVIRONMENT_ID",
            "NAME",
            "LATITUDE",
            "LONGITUDE",
            "ELEVATION",
            "PROPERTY",
            "GROUND_REFLECT_COEF",
            "CITY_ID"
        )
        cols <- intersect(wanted, available)
        if (length(cols) == 0L) {
            n_rows <- DBI::dbGetQuery(
                dest,
                "SELECT COUNT(*) AS N FROM ENVIRONMENT"
            )$N[[1L]]
            if (n_rows > 1L) {
                site__abort_multiple_environments(n_rows)
            }
            return(data.table::data.table())
        }
        quoted <- vapply(
            cols,
            function(col) as.character(DBI::dbQuoteIdentifier(dest, col)),
            character(1L)
        )
        env <- DBI::dbGetQuery(
            dest,
            paste("SELECT", paste(quoted, collapse = ", "), "FROM ENVIRONMENT")
        )
        data.table::setDT(env)
        if (nrow(env) > 1L) {
            names_vec <- if ("NAME" %in% names(env)) env$NAME else NULL
            site__abort_multiple_environments(nrow(env), names_vec)
        }
        num_cols <- intersect(
            c(
                "LATITUDE",
                "LONGITUDE",
                "ELEVATION",
                "PROPERTY",
                "GROUND_REFLECT_COEF"
            ),
            names(env)
        )
        if (length(num_cols) > 0L) {
            dt_force_numeric(env, num_cols)
        }
        env
    })
}

# ENVIRONMENT -> Site:Location
# When keep_site_location is TRUE (target_prediction), emit EnergyPlus's
# Keep Site Location Information = "Yes" directly so reference density stays
# bound to the source elevation without post-commit IDF mutation.
site__convert_location <- function(
    dest,
    ep,
    keep_site_location = FALSE,
    compile = TRUE
) {
    checkmate::assert_flag(keep_site_location)
    checkmate::assert_flag(compile)
    env <- site__read_environment(dest)
    if (is.null(env)) {
        return(NULL)
    }
    required_cols <- c(
        "ENVIRONMENT_ID",
        "NAME",
        "LATITUDE",
        "LONGITUDE",
        "ELEVATION",
        "PROPERTY"
    )
    missing_cols <- setdiff(required_cols, names(env))
    if (length(missing_cols) > 0L) {
        abort(
            sprintf(
                "Site:Location conversion: ENVIRONMENT is missing required field(s): %s",
                paste(missing_cols, collapse = ", ")
            ),
            class = "destep_invalid_environment_data"
        )
    }

    loc <- data.table::data.table(
        ID = env$ENVIRONMENT_ID,
        NAME = env$NAME,
        LATITUDE = env$LATITUDE,
        LONGITUDE = env$LONGITUDE,
        ELEVATION = env$ELEVATION,
        PROPERTY = env$PROPERTY
    )

    # PROPERTY stores the standard meridian used by DeST weather calculations.
    time_zone <- epw__time_zone(loc)

    fields <- list(
        name = loc$NAME,
        latitude = loc$LATITUDE,
        longitude = loc$LONGITUDE,
        time_zone = time_zone,
        elevation = loc$ELEVATION
    )
    if (isTRUE(keep_site_location)) {
        fields$keep_site_location_information <- "Yes"
    }

    records <- conv__spec_records(ep, "Site:Location", fields)

    # Return structured elevation/pressure facts for downstream state controls
    # alongside the full ENVIRONMENT snapshot.
    elevation <- loc$ELEVATION[[1L]]
    facts <- list(
        table = loc,
        location = list(
            name = loc$NAME[[1L]],
            elevation = elevation,
            standard_pressure = 101325 *
                (1 - 2.25577e-5 * elevation)^5.2559,
            keep_site_location = isTRUE(keep_site_location)
        )
    )
    if (!compile) {
        return(conv__result(
            records = records,
            facts = facts
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, records),
        facts = facts
    )
}

# ENVIRONMENT.GROUND_REFLECT_COEF -> Site:GroundReflectance.
# DeST stores one annual ground-albedo value, while EnergyPlus exposes twelve
# monthly fields, so the source value is repeated without seasonal inference.
site__convert_ground_reflectance <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    env <- site__read_environment(dest)
    if (is.null(env) || !"GROUND_REFLECT_COEF" %in% names(env)) {
        return(NULL)
    }

    value <- env$GROUND_REFLECT_COEF[[1L]]
    if (is.na(value)) {
        return(NULL)
    }
    if (!is.finite(value) || value < 0 || value > 1) {
        abort(
            sprintf(
                "ENVIRONMENT.GROUND_REFLECT_COEF must be within [0, 1], but found %s.",
                format(value)
            ),
            class = "destep_invalid_environment_data"
        )
    }

    reflectance <- data.table::data.table(GROUND_REFLECTANCE = value)
    records <- conv__spec_records(
        ep,
        "Site:GroundReflectance",
        site__ground_reflectance_fields(value)
    )
    if (!compile) {
        return(conv__result(
            records = records,
            facts = list(table = reflectance)
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, records),
        facts = list(table = reflectance)
    )
}

# Build the twelve monthly EnergyPlus fields from DeST's single annual value.
site__ground_reflectance_fields <- function(reflectance) {
    values <- as.list(rep(reflectance, 12L))
    names(values) <- paste0(
        tolower(month.name),
        "_ground_reflectance"
    )
    values
}

# GROUND_DATA -> Site:GroundTemperature:BuildingSurface.
# EnergyPlus uses this object for building surfaces whose outside boundary
# condition is Ground, so DeST's hourly user-defined ground temperatures are
# reduced to the 12 monthly values required by the IDD.
site__convert_ground_temperature <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (!db_has_rows(dest, "GROUND_DATA")) {
        return(NULL)
    }

    ground <- site__ground_temperature_table(dest)
    if (nrow(ground) == 0L) {
        return(NULL)
    }
    monthly <- site__monthly_ground_temperature(ground)

    # The source series has no verified depth metadata. Do not infer that its
    # reference plane matches the restored 1.2 m soil layer from temperatures.
    records <- conv__spec_records(
        ep,
        "Site:GroundTemperature:BuildingSurface",
        site__ground_temperature_fields(monthly),
        comments = list(c(
            "Monthly means of the selected DeST GROUND_DATA hourly series.",
            "The automatic soil thickness is 1.2 m; GROUND_DATA reference depth is not independently established.",
            "Monthly averaging does not preserve the hourly ground-temperature boundary."
        ))
    )

    if (!compile) {
        return(conv__result(
            records = records,
            facts = list(table = monthly)
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, records),
        facts = list(table = monthly)
    )
}

# Select one GROUND_DATA series and return the validated hourly table used by
# the converter. The selection mirrors the DeST library path when available
# and keeps the unique-ID fallback explicit for models like the current fixture.
site__ground_temperature_table <- function(dest) {
    ground_id <- site__select_ground_data_id(dest)
    if (is.null(ground_id)) {
        return(data.table::data.table())
    }

    ground <- DBI::dbGetQuery(
        dest,
        sprintf(
            "
            SELECT
                ID,
                HOUR,
                T
            FROM GROUND_DATA
            WHERE ID = %s
            ORDER BY HOUR
            ",
            DBI::dbQuoteLiteral(dest, ground_id)
        )
    )
    data.table::setDT(ground)
    dt_force_numeric(ground, c("ID", "HOUR", "T"))
    site__validate_ground_temperature(ground, ground_id)

    ground
}

# Resolve the ground-temperature data set from ENVIRONMENT/SYS_CITY first.
# If that bridge is absent or points outside GROUND_DATA, a single available
# GROUND_DATA.ID is safe; multiple IDs need a deliberate selection rule.
site__select_ground_data_id <- function(dest) {
    resolved <- site__resolve_city_ground_ids(dest)
    if (length(resolved) == 1L) {
        return(resolved[[1L]])
    }
    if (length(resolved) > 1L) {
        abort(
            sprintf(
                "Multiple GROUND_DATA IDs are referenced by ENVIRONMENT/SYS_CITY: %s",
                paste(resolved, collapse = ", ")
            ),
            class = "destep_ambiguous_ground_data_id"
        )
    }

    ids <- DBI::dbGetQuery(
        dest,
        "SELECT DISTINCT ID FROM GROUND_DATA ORDER BY ID"
    )$ID
    ids <- collapse::na_rm(ids)
    if (length(ids) == 0L) {
        return(NULL)
    }
    if (length(ids) == 1L) {
        return(ids[[1L]])
    }

    abort(
        sprintf(
            paste(
                "Cannot choose GROUND_DATA ID;",
                "multiple IDs are present and ENVIRONMENT/SYS_CITY did not select one: %s"
            ),
            paste(ids, collapse = ", ")
        ),
        class = "destep_ambiguous_ground_data_id"
    )
}

# Keep the ENVIRONMENT/SYS_CITY bridge optional because ad hoc fixtures and some
# DeST exports may carry GROUND_DATA without a resolvable city-library row.
# Still validate ENVIRONMENT first so multi-environment models consistently
# raise destep_multiple_environments across all site converters.
site__resolve_city_ground_ids <- function(dest) {
    env <- site__read_environment(dest)
    if (is.null(env) || !"CITY_ID" %in% names(env)) {
        return(numeric())
    }
    city_id <- env$CITY_ID[[1L]]
    if (is.na(city_id)) {
        return(numeric())
    }
    if (
        !db_has_schema(
            dest,
            list(
                SYS_CITY = c("CITY_ID", "GROUND_ID"),
                GROUND_DATA = "ID"
            )
        )
    ) {
        return(numeric())
    }

    ids <- DBI::dbGetQuery(
        dest,
        sprintf(
            "
            SELECT DISTINCT C.GROUND_ID AS ID
            FROM SYS_CITY C
            INNER JOIN GROUND_DATA G
            ON C.GROUND_ID = G.ID
            WHERE C.CITY_ID = %s
              AND C.GROUND_ID IS NOT NULL
            ORDER BY C.GROUND_ID
            ",
            DBI::dbQuoteLiteral(dest, city_id)
        )
    )$ID

    collapse::na_rm(ids)
}

# A BuildingSurface ground-temperature object has no room for gaps or duplicate
# hours, so the selected DeST series must be exactly one non-leap 8760-hour year.
site__validate_ground_temperature <- function(ground, ground_id) {
    issues <- character()
    hour <- ground$HOUR

    if (nrow(ground) != DEST_HOURS_PER_YEAR) {
        issues <- c(
            issues,
            sprintf(
                "expected %i rows but found %i",
                DEST_HOURS_PER_YEAR,
                nrow(ground)
            )
        )
    }
    if (anyNA(hour)) {
        issues <- c(issues, "HOUR contains missing values")
    } else {
        expected_hours <- seq.int(0L, DEST_HOURS_PER_YEAR - 1L)
        missing_hours <- setdiff(expected_hours, hour)
        duplicate_hours <- collapse::funique(hour[collapse::fduplicated(hour)])
        unexpected_hours <- setdiff(hour, expected_hours)

        if (length(missing_hours)) {
            issues <- c(
                issues,
                sprintf(
                    "missing HOUR value(s): %s",
                    fmt_integer_sample(missing_hours)
                )
            )
        }
        if (length(duplicate_hours)) {
            issues <- c(
                issues,
                sprintf(
                    "duplicate HOUR value(s): %s",
                    fmt_integer_sample(duplicate_hours)
                )
            )
        }
        if (length(unexpected_hours)) {
            issues <- c(
                issues,
                sprintf(
                    "unexpected HOUR value(s): %s",
                    fmt_integer_sample(unexpected_hours)
                )
            )
        }
    }
    if (anyNA(ground$T)) {
        issues <- c(issues, "T contains missing values")
    } else if (any(!is.finite(ground$T))) {
        issues <- c(issues, "T contains non-finite values")
    }

    if (length(issues)) {
        abort(
            sprintf(
                "Invalid GROUND_DATA series for ID %s: %s",
                ground_id,
                paste(issues, collapse = "; ")
            ),
            class = "destep_invalid_ground_data"
        )
    }

    invisible(ground)
}

# Aggregate the validated hourly series using the standard non-leap calendar
# implied by DeST's HOUR = 0:8759 convention.
site__monthly_ground_temperature <- function(ground) {
    month_hours <- DEST_MONTH_HOURS
    month <- rep(seq_along(month_hours), month_hours)
    month_group <- collapse::qG(month, sort = TRUE, na.exclude = FALSE)
    # Two-pass compensated mean in collapse avoids single-pass double rounding
    # drift on arm64 (e.g. constant monthly series) and matches base::mean().
    mean_first <- collapse::fmean(
        ground$T,
        g = month_group,
        na.rm = FALSE,
        use.g.names = FALSE
    )
    mean_monthly <- mean_first +
        collapse::fmean(
            ground$T - mean_first[month_group],
            g = month_group,
            na.rm = FALSE,
            use.g.names = FALSE
        )

    data.table::data.table(
        GROUND_DATA_ID = collapse::funique(ground$ID),
        MONTH = seq_along(month_hours),
        GROUND_TEMPERATURE = mean_monthly
    )
}

# Build the exact EnergyPlus field list for Site:GroundTemperature:BuildingSurface.
site__ground_temperature_fields <- function(monthly) {
    values <- as.list(monthly$GROUND_TEMPERATURE)
    names(values) <- paste0(
        tolower(month.name),
        "_ground_temperature"
    )
    values
}
