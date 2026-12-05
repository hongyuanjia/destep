# ROOM_RELATION -> ZoneVentilation:DesignFlowRate for relations connected to OUTSIDE.
# VENT_SCHEDULE_ID is a foreign key to SCHEDULE_YEAR. The Access field comment
# says that the referenced 8760-value schedule corresponds to air changes, so
# those hourly schedule values are treated as hourly ACH values. For
# VENT_TYPE=1, VENT_SET_MAX is a second SCHEDULE_YEAR foreign key containing the
# maximum ACH. The documented rule is represented by a base minimum object and
# a max-minus-min supplement gated by outdoor-temperature setpoint schedules.
# Native controlled runs also require ROOM_GROUP.IS_AC_ROOM to be nonzero;
# the AC availability schedule does not gate this ventilation increment.
ventilation__convert <- function(dest, ep, control = "outdoor_band") {
    if (!db_has_rows(dest, "ROOM_RELATION")) {
        return(NULL)
    }

    relation <- DBI::dbGetQuery(
        dest,
        "
        SELECT
            RR.ID,
            RR.NAME,
            RR.OF_BUILDING,
            RR.ROOM_ID,
            R.NAME AS ROOM_NAME,
            RR.RELA_ROOM_ID,
            O.NAME AS OUTSIDE_NAME,
            RR.VENT_SCHEDULE_ID,
            S.NAME AS SCHEDULE_NAME,
            RR.VENT_SET_MAX,
            SMAX.NAME AS MAX_SCHEDULE_NAME,
            RR.VENT_TYPE,
            RR.START_POINT_ID,
            RR.END_POINT_ID,
            RR.EXT_PROPERTY
        FROM ROOM_RELATION RR
        LEFT JOIN ROOM R
        ON RR.ROOM_ID = R.ID
        LEFT JOIN OUTSIDE O
        ON RR.RELA_ROOM_ID = O.OUTSIDE_ID
        LEFT JOIN SCHEDULE_YEAR S
        ON RR.VENT_SCHEDULE_ID = S.SCHEDULE_ID
        LEFT JOIN SCHEDULE_YEAR SMAX
        ON RR.VENT_TYPE = 1 AND RR.VENT_SET_MAX = SMAX.SCHEDULE_ID
        ORDER BY RR.ID
        "
    )
    data.table::setDT(relation)
    data.table::set(
        relation,
        NULL,
        "IS_OUTDOOR_RELATION",
        !is.na(relation$OUTSIDE_NAME)
    )

    # Resolve and validate every documented range-control dependency before
    # building objects, so malformed ranges cannot silently fall back to their
    # minimum ACH schedule.
    selection <- ventilation__variant_selection(dest)
    range <- ventilation__range_controls(dest)
    range_index <- match(relation$ID, range$RELATION_ID)
    range_fields <- c(
        "IS_AC_ROOM",
        "INCREMENT_SCHEDULE_NAME",
        "INCREMENT_AIR_CHANGES_PER_HOUR",
        "HEATING_SCHEDULE_NAME",
        "COOLING_SCHEDULE_NAME"
    )
    for (field in range_fields) {
        value <- if (field %in% names(range)) {
            range[[field]][range_index]
        } else if (
            field %in% c("IS_AC_ROOM", "INCREMENT_AIR_CHANGES_PER_HOUR")
        ) {
            rep(NA_real_, nrow(relation))
        } else {
            rep(NA_character_, nrow(relation))
        }
        data.table::set(relation, NULL, field, value)
    }

    # Only OUTSIDE-linked records have an unambiguous ZoneVentilation mapping.
    # Inter-room records need a separate ZoneMixing interpretation.
    skip_reason <- rep(NA_character_, nrow(relation))
    skip_reason[
        !relation$IS_OUTDOOR_RELATION
    ] <- "RELA_ROOM_ID does not reference OUTSIDE"
    skip_reason[is.na(relation$ROOM_NAME)] <- "ROOM_ID does not reference ROOM"
    skip_reason[is.na(
        relation$SCHEDULE_NAME
    )] <- "VENT_SCHEDULE_ID does not reference SCHEDULE_YEAR"
    data.table::set(relation, NULL, "SKIP_REASON", skip_reason)
    data.table::set(relation, NULL, "CAN_CONVERT", is.na(skip_reason))
    data.table::set(
        relation,
        NULL,
        "RANGE_CONTROL_CONVERTED",
        relation$VENT_TYPE != 1L |
            !selection$enabled |
            !is.na(relation$INCREMENT_AIR_CHANGES_PER_HOUR)
    )
    data.table::set(
        relation,
        NULL,
        "RANGE_CONTROL_METHOD",
        data.table::fcase(
            relation$VENT_TYPE != 1L                             , "fixed_schedule" ,
            relation$VENT_TYPE == 1L & !selection$enabled        ,
            "saved_switch_minimum_only"                          ,
            relation$VENT_TYPE == 1L & relation$IS_AC_ROOM == 0L ,
            "non_air_conditioned_minimum_only"                   ,
            default = "documented_outdoor_temperature_band"
        )
    )
    data.table::set(
        relation,
        NULL,
        "RANGE_CONTROL_FIDELITY",
        data.table::fcase(
            relation$VENT_TYPE != 1L                             , "source_schedule" ,
            relation$VENT_TYPE == 1L & !selection$enabled        ,
            "source_disabled_range"                              ,
            relation$VENT_TYPE == 1L & relation$IS_AC_ROOM == 0L ,
            "source_non_ac_zone_minimum_only"                    ,
            default = "documented_rule_not_solver_equivalent"
        )
    )
    data.table::set(relation, NULL, "HVAC_AVAILABILITY_GATED", FALSE)
    data.table::set(relation, NULL, "VARIANT_VENT_ENABLED", selection$enabled)
    data.table::set(relation, NULL, "VARIANT_VENT_SELECTION", selection$source)
    # EnergyPlus multiplies the ACH design level by the schedule fraction/value;
    # use a unit ACH design level so the referenced DeST schedule DATA values
    # pass through as the actual hourly ACH sequence.
    data.table::set(relation, NULL, "AIR_CHANGES_PER_HOUR", 1)
    data.table::set(
        relation,
        NULL,
        "ENERGYPLUS_NAME",
        ventilation__names(relation)
    )

    supplement_candidates <- paste(
        relation$ENERGYPLUS_NAME,
        "Documented Range Supplement"
    )
    data.table::set(
        relation,
        NULL,
        "RANGE_ENERGYPLUS_NAME",
        ventilation__reserve_names(
            supplement_candidates,
            relation$ENERGYPLUS_NAME
        )
    )

    if (any(!relation$CAN_CONVERT)) {
        warn(sprintf(
            "Skipped %i ROOM_RELATION row(s) that do not describe supported outdoor ventilation.",
            sum(!relation$CAN_CONVERT)
        ))
    }
    unresolved_range <- relation$CAN_CONVERT &
        relation$VENT_TYPE == 1L &
        !relation$RANGE_CONTROL_CONVERTED
    if (any(unresolved_range)) {
        abort(sprintf(
            paste0(
                "Cannot resolve documented ventilation-range control for ",
                "ROOM_RELATION ID(s): [%s]."
            ),
            fmt_integer_sample(relation$ID[unresolved_range])
        ))
    }
    range_converted <- selection$enabled &
        relation$CAN_CONVERT &
        relation$VENT_TYPE == 1L &
        !is.na(relation$IS_AC_ROOM) &
        relation$IS_AC_ROOM != 0L &
        relation$RANGE_CONTROL_CONVERTED
    if (any(range_converted) && control == "outdoor_band") {
        warn(sprintf(
            paste0(
                "Mapped %i DeST ventilation-range ROOM_RELATION row(s) using ",
                "the documented outdoor-temperature-band rule in AC zones. This preserves ",
                "the declared minimum/maximum ACH schedules but does not claim ",
                "equivalence to DeST's undocumented solver-state coupling.",
                if (selection$source == "legacy_missing_option") {
                    paste0(
                        " No saved VARIANT_VENT switch was found; ",
                        "the legacy enabled setting is assumed."
                    )
                } else {
                    ""
                }
            ),
            sum(range_converted)
        ))
    }

    ventilation <- relation[relation$CAN_CONVERT]
    if (nrow(ventilation) == 0L) {
        return(NULL)
    }
    zone_field_name <- ventilation__zone_field_name(ep)

    base_values <- lapply(seq_len(nrow(ventilation)), function(i) {
        ventilation__value(ventilation, i, zone_field_name)
    })
    supplement <- ventilation[
        selection$enabled &
            ventilation$VENT_TYPE == 1L &
            !is.na(ventilation$IS_AC_ROOM) &
            ventilation$IS_AC_ROOM != 0L &
            ventilation$INCREMENT_AIR_CHANGES_PER_HOUR > 0
    ]
    supplement_values <- lapply(seq_len(nrow(supplement)), function(i) {
        ventilation__range_value(supplement, i, zone_field_name)
    })
    out <- conv__combine_outputs(
        list(
            base = conv__add_objects(
                dest,
                ep,
                "ZoneVentilation:DesignFlowRate",
                base_values
            ),
            range = conv__add_objects(
                dest,
                ep,
                "ZoneVentilation:DesignFlowRate",
                supplement_values
            )
        ),
        table = relation
    )

    out
}

# A saved zero disables only the variable increment; fixed/minimum ventilation
# still follows its source schedule. Older or exported schemas can omit this
# GUI option, in which case retain the documented legacy rule and record that
# the enabled state was assumed rather than read from the source.
ventilation__variant_selection <- function(dest) {
    conv__cache_get(dest, "ventilation_variant_selection", function() {
        fallback <- list(enabled = TRUE, source = "legacy_missing_option")
        if (
            !"OPTION" %in% db_list_tables(dest) ||
                !db_has_fields(dest, "OPTION", c("KEYWORD", "OPTION_STRING"))
        ) {
            return(fallback)
        }
        values <- DBI::dbGetQuery(
            dest,
            "SELECT OPTION_STRING FROM OPTION
            WHERE KEYWORD = 'VARIANT_VENT'"
        )$OPTION_STRING
        if (!length(values)) {
            return(fallback)
        }
        if (length(values) != 1L || is.na(values) || !values %in% c("0", "1")) {
            abort("Invalid or ambiguous VARIANT_VENT option.")
        }
        list(enabled = values == "1", source = "saved_option")
    })
}

# Resolve the version-specific zone-reference label at its stable IDD position.
ventilation__zone_field_name <- function(ep) {
    conv__idd_field_name(ep, "ZoneVentilation:DesignFlowRate", 2L)
}

# Allocate deterministic derived names without renaming any source schedule or
# ventilation object that already occupies the requested name.
ventilation__reserve_names <- function(candidates, reserved = character()) {
    n <- length(candidates)
    if (n == 0L) {
        return(character())
    }
    reserved_clean <- reserved[!is.na(reserved) & nzchar(reserved)]
    # Fast path when all candidates are distinct and disjoint from reserved
    # names, avoiding per-element hashing in the common collision-free case.
    if (
        !anyNA(candidates) &&
            !collapse::any_duplicated(candidates) &&
            (length(reserved_clean) == 0L ||
                collapse::allNA(collapse::fmatch(candidates, reserved_clean)))
    ) {
        return(candidates)
    }

    # Track occupied names in a hash environment so collision checks remain
    # O(1) amortized instead of growing and rescanning a character vector.
    used <- new.env(
        hash = TRUE,
        parent = emptyenv(),
        size = length(reserved_clean) + n
    )
    for (name in reserved_clean) {
        assign(name, TRUE, envir = used)
    }
    used_empty <- FALSE
    used_na <- FALSE
    out <- character(n)
    for (i in seq_len(n)) {
        root <- candidates[[i]]
        value <- root
        suffix <- 2L
        repeat {
            taken <- if (is.na(value)) {
                used_na
            } else if (!nzchar(value)) {
                used_empty
            } else {
                exists(value, envir = used, inherits = FALSE)
            }
            if (!taken) {
                break
            }
            value <- sprintf("%s (%i)", root, suffix)
            suffix <- suffix + 1L
        }
        out[[i]] <- value
        if (is.na(value)) {
            used_na <- TRUE
        } else if (!nzchar(value)) {
            used_empty <- TRUE
        } else {
            assign(value, TRUE, envir = used)
        }
    }
    out
}

# Decode one DeST yearly schedule and reject truncated or non-finite BLOB data
# before it can participate in range arithmetic or temperature comparisons.
ventilation__schedule_values <- function(blob, schedule_id, role) {
    value <- readBin(blob, "double", n = 8761L)
    if (length(value) != 8760L) {
        abort(sprintf(
            "%s schedule %s contains %i values; expected 8760.",
            role,
            schedule_id,
            length(value)
        ))
    }
    invalid <- which(!is.finite(value))
    if (length(invalid) > 0L) {
        abort(sprintf(
            "%s schedule %s is non-finite at DeST hour index %i.",
            role,
            schedule_id,
            invalid[[1L]] - 1L
        ))
    }
    value
}

# Resolve the published DeST range-control inputs and derive a fractional
# max-minus-min schedule for every unique schedule pair. This reproduces the
# manual rule for AC-enabled room groups only. Native flag/schedule controls
# show that an AC-zone flag is required even when the AC schedule stays zero;
# no HVAC-availability gate is inferred here.
ventilation__range_controls <- function(dest) {
    data.table::copy(conv__cache_get(
        dest,
        "ventilation_range_controls",
        function() {
            # Disabled ranges do not consume the maximum or temperature limits.
            # Do not validate unused foreign keys or emit an unused derived
            # increment schedule.
            if (!ventilation__variant_selection(dest)$enabled) {
                return(data.table::data.table())
            }
            required_tables <- c(
                "ROOM_RELATION",
                "ROOM",
                "ROOM_GROUP",
                "OUTSIDE",
                "ROOM_TYPE_DATA",
                "SCHEDULE_YEAR"
            )
            if (
                !all(required_tables %in% db_list_tables(dest)) ||
                    !db_has_rows(dest, "ROOM_RELATION")
            ) {
                return(data.table::data.table())
            }

            # Fetch only schedule identifiers and names per relation row first;
            # 70 KB SCHEDULE_YEAR.DATA BLOBs are loaded once per distinct ID
            # below instead of repeating 4x per room row in SQLite.
            control <- data.table::setDT(DBI::dbGetQuery(
                dest,
                "
                SELECT
                    RR.ID AS RELATION_ID,
                    RR.NAME AS RELATION_NAME,
                    R.NAME AS ROOM_NAME,
                    G.IS_AC_ROOM,
                    RR.VENT_SCHEDULE_ID AS MIN_SCHEDULE_ID,
                    VMIN.NAME AS MIN_SCHEDULE_NAME,
                    RR.VENT_SET_MAX AS MAX_SCHEDULE_ID,
                    VMAX.NAME AS MAX_SCHEDULE_NAME,
                    R.TYPE AS ROOM_TYPE_ID,
                    T.ID AS ROOM_TYPE_DATA_ID,
                    T.SET_T_MIN_SCHEDULE AS HEATING_SCHEDULE_ID,
                    TMIN.NAME AS HEATING_SCHEDULE_NAME,
                    T.SET_T_MAX_SCHEDULE AS COOLING_SCHEDULE_ID,
                    TMAX.NAME AS COOLING_SCHEDULE_NAME
                FROM ROOM_RELATION RR
                INNER JOIN ROOM R
                ON RR.ROOM_ID = R.ID
                LEFT JOIN ROOM_GROUP G
                ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID
                INNER JOIN OUTSIDE O
                ON RR.RELA_ROOM_ID = O.OUTSIDE_ID
                LEFT JOIN SCHEDULE_YEAR VMIN
                ON RR.VENT_SCHEDULE_ID = VMIN.SCHEDULE_ID
                LEFT JOIN SCHEDULE_YEAR VMAX
                ON RR.VENT_SET_MAX = VMAX.SCHEDULE_ID
                LEFT JOIN ROOM_TYPE_DATA T
                ON R.TYPE = T.ID
                LEFT JOIN SCHEDULE_YEAR TMIN
                ON T.SET_T_MIN_SCHEDULE = TMIN.SCHEDULE_ID
                LEFT JOIN SCHEDULE_YEAR TMAX
                ON T.SET_T_MAX_SCHEDULE = TMAX.SCHEDULE_ID
                WHERE RR.VENT_TYPE = 1
                ORDER BY RR.ID
            "
            ))
            if (nrow(control) == 0L) {
                return(control)
            }

            # Every range needs a known room flag and minimum. Non-AC rooms never
            # consume a maximum or temperature gate, so unused references cannot make
            # their valid minimum-only ventilation fail conversion.
            required <- c(
                "MAX_SCHEDULE_NAME",
                "ROOM_TYPE_DATA_ID",
                "HEATING_SCHEDULE_NAME",
                "COOLING_SCHEDULE_NAME"
            )
            active <- !is.na(control$IS_AC_ROOM) & control$IS_AC_ROOM != 0L
            unresolved <- is.na(control$IS_AC_ROOM) |
                is.na(control$MIN_SCHEDULE_NAME) |
                (active &
                    rowSums(is.na(control[, required, with = FALSE])) > 0L)
            if (any(unresolved)) {
                rows <- control[unresolved]
                abort(sprintf(
                    paste0(
                        "Cannot resolve documented ventilation-range inputs for ",
                        "ROOM_RELATION ID(s): [%s]."
                    ),
                    fmt_integer_sample(rows$RELATION_ID)
                ))
            }

            needed_ids <- collapse::na_rm(unique(c(
                control$MIN_SCHEDULE_ID,
                control$MAX_SCHEDULE_ID[active],
                control$HEATING_SCHEDULE_ID[active],
                control$COOLING_SCHEDULE_ID[active]
            )))
            blobs <- DBI::dbGetQuery(
                dest,
                sprintf(
                    "SELECT SCHEDULE_ID, DATA FROM SCHEDULE_YEAR WHERE SCHEDULE_ID IN (%s)",
                    paste(needed_ids, collapse = ", ")
                )
            )
            blob_by_id <- stats::setNames(
                blobs$DATA,
                as.character(blobs$SCHEDULE_ID)
            )
            decoded <- new.env(parent = emptyenv())
            decode_schedule <- function(schedule_id, role) {
                key <- as.character(schedule_id)
                if (exists(key, envir = decoded, inherits = FALSE)) {
                    return(get(key, envir = decoded, inherits = FALSE))
                }
                value <- ventilation__schedule_values(
                    blob_by_id[[key]],
                    schedule_id,
                    role
                )
                assign(key, value, envir = decoded)
                value
            }

            pair_columns <- c(
                "MIN_SCHEDULE_ID",
                "MIN_SCHEDULE_NAME",
                "MAX_SCHEDULE_ID",
                "MAX_SCHEDULE_NAME"
            )
            pairs <- unique(
                control[active, pair_columns, with = FALSE],
                by = c(
                    "MIN_SCHEDULE_ID",
                    "MAX_SCHEDULE_ID"
                )
            )
            increment_fraction <- vector("list", nrow(pairs))
            increment_ach <- numeric(nrow(pairs))
            for (i in seq_len(nrow(pairs))) {
                minimum <- decode_schedule(
                    pairs$MIN_SCHEDULE_ID[[i]],
                    "Minimum ventilation"
                )
                maximum <- decode_schedule(
                    pairs$MAX_SCHEDULE_ID[[i]],
                    "Maximum ventilation"
                )
                negative <- which(minimum < 0 | maximum < 0)
                if (length(negative) > 0L) {
                    abort(sprintf(
                        paste0(
                            "Ventilation schedules %s/%s contain a negative ACH at ",
                            "DeST hour index %i."
                        ),
                        pairs$MIN_SCHEDULE_ID[[i]],
                        pairs$MAX_SCHEDULE_ID[[i]],
                        negative[[1L]] - 1L
                    ))
                }
                inverted <- which(maximum < minimum)
                if (length(inverted) > 0L) {
                    abort(sprintf(
                        paste0(
                            "Maximum ventilation schedule %s is below minimum ",
                            "schedule %s at DeST hour index %i."
                        ),
                        pairs$MAX_SCHEDULE_ID[[i]],
                        pairs$MIN_SCHEDULE_ID[[i]],
                        inverted[[1L]] - 1L
                    ))
                }
                delta <- maximum - minimum
                peak <- collapse::fmax(delta, na.rm = FALSE)
                increment_ach[[i]] <- peak
                increment_fraction[[i]] <- if (peak > 0) delta / peak else delta
            }

            existing_names <- DBI::dbGetQuery(
                dest,
                "SELECT NAME FROM SCHEDULE_YEAR"
            )$NAME
            candidates <- sprintf(
                "DeST Derived Ventilation Range %s Minus %s",
                pairs$MAX_SCHEDULE_ID,
                pairs$MIN_SCHEDULE_ID
            )
            data.table::set(
                pairs,
                NULL,
                "INCREMENT_SCHEDULE_NAME",
                ventilation__reserve_names(candidates, existing_names)
            )
            data.table::set(
                pairs,
                NULL,
                "INCREMENT_AIR_CHANGES_PER_HOUR",
                increment_ach
            )
            if (nrow(pairs)) {
                data.table::set(
                    pairs,
                    NULL,
                    "INCREMENT_FRACTION",
                    increment_fraction
                )
            }

            pair_key <- paste(pairs$MIN_SCHEDULE_ID, pairs$MAX_SCHEDULE_ID)
            control_key <- paste(
                control$MIN_SCHEDULE_ID,
                control$MAX_SCHEDULE_ID
            )
            pair_index <- match(control_key, pair_key)
            for (field in c(
                "INCREMENT_SCHEDULE_NAME",
                "INCREMENT_AIR_CHANGES_PER_HOUR",
                "INCREMENT_FRACTION"
            )) {
                if (field == "INCREMENT_FRACTION" && nrow(pairs) == 0L) {
                    # No fractional schedule is consumed when every room is non-AC.
                    # Passing an empty list to set() would request column removal.
                    next
                }
                data.table::set(
                    control,
                    NULL,
                    field,
                    pairs[[field]][pair_index]
                )
            }
            data.table::set(
                control,
                which(!active),
                "INCREMENT_AIR_CHANGES_PER_HOUR",
                0
            )

            # Validate distinct consumed minima even when no range supplement is
            # active, keeping the first ROOM_RELATION per schedule ID so errors
            # report the same deterministic relation ID.
            minimum_rows <- which(!active)
            if (length(minimum_rows) > 1L) {
                minimum_rows <- minimum_rows[
                    !collapse::fduplicated(control$MIN_SCHEDULE_ID[
                        minimum_rows
                    ])
                ]
            }
            for (i in minimum_rows) {
                minimum <- decode_schedule(
                    control$MIN_SCHEDULE_ID[[i]],
                    "Minimum ventilation"
                )
                negative <- which(minimum < 0)
                if (length(negative)) {
                    abort(sprintf(
                        "Minimum ventilation schedule %s contains a negative ACH at DeST hour index %i for ROOM_RELATION %s.",
                        control$MIN_SCHEDULE_ID[[i]],
                        negative[[1L]] - 1L,
                        control$RELATION_ID[[i]]
                    ))
                }
            }

            # The temperature pair can vary independently of the ACH schedule
            # pair. Deduplicate (heating, cooling) schedule pairs before
            # validating while keeping the first active ROOM_RELATION per pair.
            active_rows <- which(active)
            if (length(active_rows) > 1L) {
                active_rows <- active_rows[
                    !collapse::fduplicated(list(
                        control$HEATING_SCHEDULE_ID[active_rows],
                        control$COOLING_SCHEDULE_ID[active_rows]
                    ))
                ]
            }
            for (i in active_rows) {
                heating <- decode_schedule(
                    control$HEATING_SCHEDULE_ID[[i]],
                    "Heating setpoint"
                )
                cooling <- decode_schedule(
                    control$COOLING_SCHEDULE_ID[[i]],
                    "Cooling setpoint"
                )
                inverted <- which(heating > cooling)
                if (length(inverted) > 0L) {
                    abort(sprintf(
                        paste0(
                            "Heating setpoint schedule %s exceeds cooling schedule ",
                            "%s at DeST hour index %i for ROOM_RELATION %s."
                        ),
                        control$HEATING_SCHEDULE_ID[[i]],
                        control$COOLING_SCHEDULE_ID[[i]],
                        inverted[[1L]] - 1L,
                        control$RELATION_ID[[i]]
                    ))
                }
            }

            control
        }
    ))
}

# Expose the derived fractional schedules to the ordinary schedule conversion
# pipeline so the returned IDF remains self-contained and needs no sidecar CSV.
ventilation__range_schedule_rows <- function(dest) {
    control <- ventilation__range_controls(dest)
    if (nrow(control) == 0L) {
        return(data.table::data.table())
    }

    # Do not emit an unused derived schedule for a non-AC room; mixed groups
    # sharing the same min/max pair still retain the active room's schedule.
    keep <- control$IS_AC_ROOM != 0L &
        control$INCREMENT_AIR_CHANGES_PER_HOUR > 0
    pairs <- unique(
        control[keep],
        by = c(
            "MIN_SCHEDULE_ID",
            "MAX_SCHEDULE_ID"
        )
    )
    if (nrow(pairs) == 0L) {
        return(data.table::data.table())
    }

    source_ids <- DBI::dbGetQuery(
        dest,
        "SELECT SCHEDULE_ID FROM SCHEDULE_YEAR"
    )$SCHEDULE_ID
    first_id <- min(c(0, source_ids), na.rm = TRUE) - nrow(pairs)
    out <- data.table::data.table(
        SCHEDULE_ID = seq.int(first_id, length.out = nrow(pairs)),
        NAME = pairs$INCREMENT_SCHEDULE_NAME,
        TYPE = 1L
    )
    data.table::set(out, NULL, "DATA", pairs$INCREMENT_FRACTION)
    out
}

# Build stable EnergyPlus object names for ROOM_RELATION records whose DeST NAME
# is usually empty or a literal dot in observed models.
ventilation__names <- function(relation) {
    raw_name <- relation$NAME
    use_room_name <- is.na(raw_name) | raw_name == "." | !nzchar(raw_name)
    raw_name[use_room_name] <- paste(
        relation$ROOM_NAME[use_room_name],
        "Outdoor Ventilation"
    )
    raw_name[is.na(raw_name)] <- paste(
        "ROOM_RELATION",
        relation$ID[is.na(raw_name)]
    )

    make_unique_name(raw_name)
}

# Create the EnergyPlus ventilation object value list for one external
# ROOM_RELATION row.
ventilation__value <- function(ventilation, i, zone_field_name) {
    value <- list(
        name = ventilation$ENERGYPLUS_NAME[[i]],
        schedule_name = ventilation$SCHEDULE_NAME[[i]],
        design_flow_rate_calculation_method = "AirChanges/Hour",
        air_changes_per_hour = ventilation$AIR_CHANGES_PER_HOUR[[i]],
        ventilation_type = "Natural"
    )
    value[[zone_field_name]] <- ventilation$ROOM_NAME[[i]]
    value
}

# Create the supplemental EnergyPlus ventilation object whose fractional
# schedule supplies max-minus-min ACH only inside the documented outdoor band.
ventilation__range_value <- function(ventilation, i, zone_field_name) {
    value <- list(
        name = ventilation$RANGE_ENERGYPLUS_NAME[[i]],
        schedule_name = ventilation$INCREMENT_SCHEDULE_NAME[[i]],
        design_flow_rate_calculation_method = "AirChanges/Hour",
        air_changes_per_hour = ventilation$INCREMENT_AIR_CHANGES_PER_HOUR[[i]],
        ventilation_type = "Natural",
        fan_pressure_rise = 0,
        fan_total_efficiency = 1,
        constant_term_coefficient = 1,
        temperature_term_coefficient = 0,
        velocity_term_coefficient = 0,
        velocity_squared_term_coefficient = 0,
        minimum_indoor_temperature = -100,
        maximum_indoor_temperature = 100,
        delta_temperature = -100,
        minimum_outdoor_temperature_schedule_name = ventilation$HEATING_SCHEDULE_NAME[[
            i
        ]],
        maximum_outdoor_temperature_schedule_name = ventilation$COOLING_SCHEDULE_NAME[[
            i
        ]],
        maximum_wind_speed = 40
    )
    value[[zone_field_name]] <- ventilation$ROOM_NAME[[i]]
    value
}
