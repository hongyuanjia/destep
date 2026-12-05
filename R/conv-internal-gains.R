# Collect nominal room-type gains without reproducing DeST solver feedback.
# Emit the shared constant-1 minimum schedule once across People, Lights, and
# ElectricEquipment when any family defines a positive minimum gain.
internal_gains__convert <- function(dest, ep) {
    families <- Filter(
        Negate(is.null),
        list(
            PEOPLE = people__convert(dest, ep, emit_always_on = FALSE),
            LIGHTS = light__convert(dest, ep, emit_always_on = FALSE),
            EQUIPMENT = equipment__convert(dest, ep, emit_always_on = FALSE)
        )
    )
    if (length(families) == 0L) {
        return(NULL)
    }

    has_min <- any(vapply(
        families,
        function(item) isTRUE(attr(item, "has_minimum")),
        logical(1L)
    ))
    conv <- if (has_min) {
        c(
            list(MINIMUM_SCHEDULE = internal_gains__always_on(dest, ep)),
            families
        )
    } else {
        families
    }

    out <- conv__combine_outputs(conv)
    if (is.null(out)) {
        return(NULL)
    }

    internal_gains__warn_surface_distribution(dest)

    # All three object families are projections of the same room-type record.
    data.table::set(attr(out, "table"), NULL, "SOURCE_TABLE", "ROOM_TYPE_DATA")
    out
}

# Only the air/total-radiant split has an established target projection. Warn
# once for effective sensible sources whose surface-family shares are omitted;
# unused room types, pure latent sources and all-convective modes do not qualify.
internal_gains__warn_surface_distribution <- function(dest) {
    distribution_fields <- c(
        "DIST_MODE_ID",
        "DIST_AIR",
        "DIST_AROUND",
        "DIST_FLOOR",
        "DIST_ROOF"
    )
    if (
        !db_has_rows(dest, "ROOM") ||
            !db_has_rows(dest, "ROOM_TYPE_DATA") ||
            !db_has_rows(dest, "DIST_MODE") ||
            !db_has_fields(dest, "DIST_MODE", distribution_fields)
    ) {
        return(invisible(FALSE))
    }

    # These three fixed schema branches allow reduced input schemas without
    # querying absent gain-family columns. The UNION removes repeated room types.
    branches <- character(3L)
    families <- c("O", "L", "E")
    for (i in seq_along(families)) {
        prefix <- families[[i]]
        bounds <- if (prefix == "O") {
            c("MINNUMBER", "MAXNUMBER")
        } else {
            c("MINPOWER", "MAXPOWER")
        }
        fields <- paste0(prefix, "_", c("DIST_MODE", bounds))
        factor <- c(
            O = "O_HEAT_PER_PERSON",
            L = "L_HEAT_RATE",
            E = ""
        )[[prefix]]
        if (
            !db_has_fields(
                dest,
                "ROOM_TYPE_DATA",
                c(fields, factor[nzchar(factor)])
            )
        ) {
            next
        }
        sensible <- if (nzchar(factor)) {
            paste0(" AND T.", factor, " > 0")
        } else {
            ""
        }
        branches[[i]] <- sprintf(
            paste(
                "SELECT '%s' AS GAIN_TYPE, D.DIST_MODE_ID, D.DIST_AIR,",
                "D.DIST_AROUND, D.DIST_FLOOR, D.DIST_ROOF",
                "FROM ROOM R JOIN ROOM_TYPE_DATA T ON R.TYPE=T.ID",
                "JOIN DIST_MODE D ON T.%s=D.DIST_MODE_ID",
                "WHERE (T.%s > 0 OR T.%s > 0)%s",
                "AND D.DIST_AIR < 1",
                "AND (D.DIST_AROUND > 0 OR D.DIST_FLOOR > 0 OR D.DIST_ROOF > 0)"
            ),
            prefix,
            fields[[1L]],
            fields[[2L]],
            fields[[3L]],
            sensible
        )
    }
    branches <- branches[nzchar(branches)]
    if (!length(branches)) {
        return(invisible(FALSE))
    }
    modes <- DBI::dbGetQuery(
        dest,
        paste0(
            paste(branches, collapse = " UNION "),
            " ORDER BY GAIN_TYPE, DIST_MODE_ID"
        )
    )
    if (!nrow(modes)) {
        return(invisible(FALSE))
    }
    warn(
        sprintf(
            paste(
                "DeST internal-gain surface distribution mode(s) [%s] are not",
                "fully converted. Air and total radiant fractions are retained,",
                "but DIST_AROUND, DIST_FLOOR and DIST_ROOF are not mapped",
                "separately; EnergyPlus determines the receiving-surface",
                "distribution of radiant internal gains."
            ),
            fmt_integer_sample(unique(modes$DIST_MODE_ID))
        ),
        class = "destep_unsupported_gain_distribution",
        distributions = modes
    )
    invisible(TRUE)
}

# Internal gains used by Calload exist only when rooms can select a room-type
# template; per-room drawing objects are not the authoritative numeric source.
internal_gains__has_room_type_data <- function(dest) {
    db_has_rows(dest, "ROOM") && db_has_rows(dest, "ROOM_TYPE_DATA")
}

# Detect whether any referenced room-type record satisfies a moisture-presence
# SQL predicate before selecting generation syntax.
internal_gains__has_moisture <- function(dest, where_clause) {
    if (!internal_gains__has_room_type_data(dest)) {
        return(FALSE)
    }
    nrow(DBI::dbGetQuery(
        dest,
        paste(
            "SELECT 1 FROM ROOM R JOIN ROOM_TYPE_DATA T ON R.TYPE=T.ID",
            "WHERE",
            where_clause,
            "LIMIT 1"
        )
    )) >
        0L
}

# Query, validate references, filter active rows, and coerce numeric columns for
# one ROOM_TYPE_DATA internal-gain family (occupants, lighting, or equipment).
internal_gains__query_family <- function(dest, spec) {
    if (!internal_gains__has_room_type_data(dest)) {
        return(NULL)
    }

    active_expr <- sprintf("T.%s != 0 OR T.%s != 0", spec$max_col, spec$min_col)
    if (!is.null(spec$active_extra) && nzchar(spec$active_extra)) {
        active_expr <- paste(active_expr, "OR", spec$active_extra)
    }

    select_cols <- c(
        "R.ID AS ID",
        sprintf("R.NAME || ' %s' AS NAME", spec$suffix),
        "R.ID AS ROOM_ID",
        "R.NAME AS ROOM_NAME",
        "R.TYPE AS ROOM_TYPE_ID",
        "T.ID AS ROOM_TYPE_DATA_ID",
        sprintf("T.%s_SCHEDULE AS SCHEDULE_ID", spec$prefix),
        "S.NAME AS SCHEDULE_NAME",
        sprintf("T.%s_DIST_MODE AS DIST_MODE_ID", spec$prefix),
        sprintf("T.%s_PER_AREA AS CALCULATION_BASIS", spec$prefix),
        sprintf("CASE WHEN %s THEN 1 ELSE 0 END AS ACTIVE", active_expr),
        sprintf(
            "CASE WHEN T.%s_PER_AREA = 1 THEN '%s' ELSE '%s' END AS METHOD",
            spec$prefix,
            spec$per_area_method,
            spec$total_method
        ),
        sprintf(
            "CASE WHEN T.%s_PER_AREA != 1 THEN T.%s ELSE NULL END AS %s",
            spec$prefix,
            spec$max_col,
            spec$total_col
        ),
        sprintf(
            "CASE WHEN T.%s_PER_AREA = 1 THEN T.%s ELSE NULL END AS %s",
            spec$prefix,
            spec$max_col,
            spec$area_col
        ),
        sprintf(
            "CASE WHEN T.%s_PER_AREA != 1 THEN T.%s ELSE NULL END AS %s",
            spec$prefix,
            spec$min_col,
            spec$min_total_col
        ),
        sprintf(
            "CASE WHEN T.%s_PER_AREA = 1 THEN T.%s ELSE NULL END AS %s",
            spec$prefix,
            spec$min_col,
            spec$min_area_col
        ),
        "1.0 - DM.DIST_AIR AS FRACTION_RADIANT",
        spec$extra_select
    )

    sql <- sprintf(
        paste(
            "SELECT %s",
            "FROM ROOM R",
            "LEFT JOIN ROOM_TYPE_DATA T ON R.TYPE = T.ID",
            "LEFT JOIN SCHEDULE_YEAR S ON T.%s_SCHEDULE = S.SCHEDULE_ID",
            "LEFT JOIN DIST_MODE DM ON T.%s_DIST_MODE = DM.DIST_MODE_ID",
            "ORDER BY R.ID"
        ),
        paste(select_cols, collapse = ", "),
        spec$prefix,
        spec$prefix
    )

    gain <- data.table::setDT(DBI::dbGetQuery(dest, sql))
    internal_gains__assert_references(gain, spec$label)
    gain <- gain[gain$ACTIVE != 0L]
    if (nrow(gain) == 0L) {
        return(NULL)
    }

    dt_force_numeric(
        gain,
        c(
            spec$total_col,
            spec$area_col,
            spec$min_total_col,
            spec$min_area_col,
            "FRACTION_RADIANT",
            spec$extra_numeric
        )
    )
    gain
}

# Build per-room minimum/variable value bundles and track whether any row in the
# family requires the shared constant-1 always-on schedule.
internal_gains__build_family_values <- function(gain, min_cols, row_factory) {
    has_min <- any(
        internal_gains__has_positive_minimum(gain[[min_cols[[1L]]]]) |
            internal_gains__has_positive_minimum(gain[[min_cols[[2L]]]])
    )
    by_room <- lapply(seq_len(nrow(gain)), function(i) {
        row_factory(gain, i)
    })
    list(
        has_min = has_min,
        by_room = by_room,
        objects = unlist(by_room, recursive = FALSE)
    )
}

# Validate nonnegative finite moisture source parameters (either a single rate
# vector for occupants or a MIN_HUM/MAX_HUM pair for equipment). Access NULL
# retains the established zero-source convention while NaN remains an error.
internal_gains__assert_moisture_values <- function(
    names,
    max_values,
    min_values = NULL,
    error_prefix
) {
    max_val <- max_values
    max_val[is.na(max_val) & !is.nan(max_val)] <- 0
    if (is.null(min_values)) {
        invalid <- !is.finite(max_val) | max_val < 0
        if (any(invalid)) {
            stop(
                sprintf(
                    "%s: %s",
                    error_prefix,
                    paste(names[invalid], collapse = "; ")
                ),
                call. = FALSE
            )
        }
        return(invisible(max_val))
    }

    min_val <- min_values
    min_val[is.na(min_val) & !is.nan(min_val)] <- 0
    invalid <- !is.finite(max_val) |
        !is.finite(min_val) |
        max_val < 0 |
        min_val < 0 |
        min_val > max_val
    if (any(invalid)) {
        detail <- paste(
            sprintf(
                "%s: MIN_HUM=%s, MAX_HUM=%s",
                names[invalid],
                min_values[invalid],
                max_values[invalid]
            ),
            collapse = "; "
        )
        stop(
            sprintf("%s: %s", error_prefix, detail),
            call. = FALSE
        )
    }
    invisible(list(max = max_val, min = min_val))
}

# Fail on dangling room-type, schedule, or distribution references before an
# invalid or silently incomplete EnergyPlus gain object can be generated.
internal_gains__assert_references <- function(gain, label) {
    missing_type <- is.na(gain$ROOM_TYPE_DATA_ID)
    active <- !is.na(gain$ACTIVE) & gain$ACTIVE != 0L
    missing_schedule <- active &
        !missing_type &
        (is.na(gain$SCHEDULE_ID) |
            gain$SCHEDULE_ID == 0L |
            is.na(gain$SCHEDULE_NAME))
    missing_distribution <- active &
        !missing_type &
        (is.na(gain$DIST_MODE_ID) | is.na(gain$FRACTION_RADIANT))
    invalid_basis <- active &
        !missing_type &
        (is.na(gain$CALCULATION_BASIS) |
            !gain$CALCULATION_BASIS %in% c(0L, 1L))
    invalid <- missing_type |
        missing_schedule |
        missing_distribution |
        invalid_basis
    if (!any(invalid)) {
        return(invisible(NULL))
    }

    rows <- gain[invalid]
    detail <- paste(
        sprintf(
            paste0(
                "%s: TYPE=%s, SCHEDULE=%s, DIST_MODE=%s, ",
                "CALCULATION_BASIS=%s"
            ),
            rows$ROOM_NAME,
            rows$ROOM_TYPE_ID,
            rows$SCHEDULE_ID,
            rows$DIST_MODE_ID,
            rows$CALCULATION_BASIS
        ),
        collapse = "; "
    )
    stop(
        sprintf(
            "Cannot resolve supported ROOM_TYPE_DATA %s reference(s): %s",
            label,
            detail
        ),
        call. = FALSE
    )
}

# Split one DeST internal gain into a scheduled maximum-minus-minimum object and
# an optional always-on minimum object, with shared source-value validation.
internal_gains__split_minimum <- function(
    gain,
    i,
    max_value,
    min_value,
    field,
    always_on,
    value_factory
) {
    min_value <- internal_gains__zero_if_na(min_value)
    name <- gain$NAME[[i]]
    if (!is.finite(max_value) || !is.finite(min_value)) {
        stop(
            sprintf(
                "Internal gain '%s' has a non-finite minimum or maximum value.",
                name
            ),
            call. = FALSE
        )
    }
    # A negative minimum cannot be represented by dropping its constant
    # component: that would increase every resulting hourly gain.
    if (min_value < 0 || max_value < 0) {
        stop(
            sprintf(
                "Internal gain '%s' requires nonnegative minimum and maximum values.",
                name
            ),
            call. = FALSE
        )
    }
    if (min_value > max_value) {
        stop(
            sprintf(
                "Internal gain '%s' minimum (%s) exceeds maximum (%s).",
                name,
                min_value,
                max_value
            ),
            call. = FALSE
        )
    }

    variable_value <- max_value - min_value
    out <- list()
    if (variable_value > 0 || min_value <= 0) {
        value <- value_factory(
            gain,
            i,
            name,
            gain$SCHEDULE_NAME[[i]]
        )
        value[[field]] <- variable_value
        out <- c(out, list(value))
    }
    if (min_value > 0) {
        value <- value_factory(
            gain,
            i,
            paste(name, "Minimum"),
            always_on
        )
        value[[field]] <- min_value
        out <- c(out, list(value))
    }
    out
}

# Resolve the version-specific zone-reference label shared by internal-gain
# objects from field 2 of the selected target IDD class.
internal_gains__zone_field_name <- function(ep, class) {
    conv__idd_field_name(ep, class, 2L)
}

# Identify assigned positive minima that require an always-on companion.
internal_gains__has_positive_minimum <- function(x) {
    !is.na(x) & x > 0
}

# Preserve the established zero convention for absent optional minima.
internal_gains__zero_if_na <- function(x) {
    if (is.na(x)) 0 else x
}

# Create the constant-1 schedule shared by minimum gain components.
internal_gains__always_on <- function(
    dest,
    ep,
    name = DEST_INTERNAL_GAIN_ALWAYS_ON
) {
    conv__add(
        dest,
        ep,
        "Schedule:Constant" := list(
            name = name,
            schedule_type_limits_name = NULL,
            hourly_value = 1
        )
    )
}
