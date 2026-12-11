# ROOM_RELATION -> ZoneVentilation:DesignFlowRate (when RELA_ROOM_ID references
# OUTSIDE) and ZoneCrossMixing (when RELA_ROOM_ID references another ROOM with
# VENT_TYPE = 0).
# VENT_SCHEDULE_ID is a foreign key to SCHEDULE_YEAR. The Access field comment
# says that the referenced 8760-value schedule corresponds to air changes, so
# those hourly schedule values are treated as hourly ACH values relative to
# ROOM_ID. Native DeST bshell 0.2.230705 treats an interzone ROOM_RELATION row
# as symmetric bidirectional exchange at Q = ACH * V(ROOM_ID) in both
# directions, matching EnergyPlus ZoneCrossMixing with Zone = ROOM_ID and
# Source Zone = RELA_ROOM_ID. For outdoor VENT_TYPE=1, VENT_SET_MAX is a second
# SCHEDULE_YEAR foreign key containing the maximum ACH. The documented rule is
# represented by a base minimum object and a max-minus-min supplement gated by
# outdoor-temperature setpoint schedules. Native controlled runs also require
# ROOM_GROUP.IS_AC_ROOM to be nonzero; the AC availability schedule does not
# gate this ventilation increment.
ventilation__convert <- function(
    dest,
    ep,
    options = destep_opts(),
    compile = TRUE
) {
    options <- conv__resolve_options(options)
    checkmate::assert_flag(compile)
    if (!db_has_rows(dest, "ROOM_RELATION")) {
        return(NULL)
    }

    ventilation_control <- options$ventilation_control
    ventilation_density <- options$ventilation_density

    density_field <- if (ventilation_density == "standard") {
        "Standard"
    } else {
        "Outdoor"
    }
    emit_density_basis <- ventilation_density == "standard"
    if (
        emit_density_basis &&
            !ep$definition(
                "ZoneVentilation:DesignFlowRate"
            )$is_valid_field_name(
                "Density Basis"
            )
    ) {
        abort(
            "ventilation_density = 'standard' requires an EnergyPlus version supporting ZoneVentilation:DesignFlowRate Density Basis (26.1 or newer)."
        )
    }

    relation <- data.table::copy(ventilation__relation_table(dest))
    data.table::set(relation, NULL, "OUTSIDE_ID", NULL)
    # Resolve schedule names from the cached SCHEDULE_YEAR index instead of
    # joining SCHEDULE_YEAR repeatedly per ROOM_RELATION query.
    sched_index <- schedule_store__index(dest)
    data.table::set(
        relation,
        NULL,
        "SCHEDULE_NAME",
        sched_index$NAME[collapse::fmatch(
            relation$VENT_SCHEDULE_ID,
            sched_index$SCHEDULE_ID
        )]
    )
    data.table::set(
        relation,
        NULL,
        "MAX_SCHEDULE_NAME",
        data.table::fifelse(
            !is.na(relation$VENT_TYPE) &
                relation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE,
            sched_index$NAME[collapse::fmatch(
                relation$VENT_SET_MAX,
                sched_index$SCHEDULE_ID
            )],
            NA_character_
        )
    )
    data.table::set(
        relation,
        NULL,
        "IS_OUTDOOR_RELATION",
        !is.na(relation$OUTSIDE_NAME)
    )
    data.table::set(
        relation,
        NULL,
        "IS_INTERZONE_RELATION",
        !relation$IS_OUTDOOR_RELATION & !is.na(relation$RELA_ROOM_NAME)
    )
    data.table::set(
        relation,
        NULL,
        "RELATION_KIND",
        data.table::fcase(
            relation$IS_OUTDOOR_RELATION   ,
            "outdoor"                      ,
            relation$IS_INTERZONE_RELATION ,
            "interzone"                    ,
            default = NA_character_
        )
    )

    # Resolve and validate every documented range-control dependency before
    # building objects, so malformed ranges cannot silently fall back to their
    # minimum ACH schedule.
    selection <- ventilation__variant_selection(dest)
    range <- ventilation__range_controls(dest)
    range_index <- collapse::fmatch(relation$ID, range$RELATION_ID)
    range_numeric_fields <- c(
        "IS_AC_ROOM",
        "ROOM_VOLUME",
        "MIN_ACH_MIN",
        "MAX_ACH_MAX",
        "INCREMENT_AIR_CHANGES_PER_HOUR"
    )
    range_fields <- c(
        "IS_AC_ROOM",
        "ROOM_VOLUME",
        "MIN_ACH_MIN",
        "MAX_ACH_MAX",
        "INCREMENT_SCHEDULE_NAME",
        "INCREMENT_AIR_CHANGES_PER_HOUR",
        "HEATING_SCHEDULE_NAME",
        "COOLING_SCHEDULE_NAME"
    )
    for (field in range_fields) {
        value <- if (field %in% names(range)) {
            range[[field]][range_index]
        } else if (field %in% range_numeric_fields) {
            rep(NA_real_, nrow(relation))
        } else {
            rep(NA_character_, nrow(relation))
        }
        data.table::set(relation, NULL, field, value)
    }

    # OUTSIDE-linked rows map to ZoneVentilation:DesignFlowRate; ROOM-linked
    # rows with VENT_TYPE = 0 map to ZoneCrossMixing. Rows referencing missing
    # rooms, schedules, or unknown boundary targets are skipped with a warning.
    skip_reason <- rep(NA_character_, nrow(relation))
    skip_reason[
        !relation$IS_OUTDOOR_RELATION & !relation$IS_INTERZONE_RELATION
    ] <- "RELA_ROOM_ID does not reference OUTSIDE or ROOM"
    skip_reason[is.na(relation$ROOM_NAME)] <- "ROOM_ID does not reference ROOM"
    skip_reason[is.na(
        relation$SCHEDULE_NAME
    )] <- "VENT_SCHEDULE_ID does not reference SCHEDULE_YEAR"
    data.table::set(relation, NULL, "SKIP_REASON", skip_reason)
    data.table::set(relation, NULL, "CAN_CONVERT", is.na(skip_reason))

    # Reject invalid or unsupported interzone mixing explicitly rather than
    # silently dropping it. VENT_SET_MAX is documented only for room-to-outdoors
    # ventilation; only fixed ACH schedules (VENT_TYPE = 0) are verified for
    # interzone ZoneCrossMixing.
    interzone_convertible <- relation$CAN_CONVERT &
        relation$IS_INTERZONE_RELATION
    self_mix <- interzone_convertible &
        relation$ROOM_ID == relation$RELA_ROOM_ID
    if (any(self_mix)) {
        abort(
            sprintf(
                "Interzone ROOM_RELATION ID(s) [%s] cannot mix a room with itself (ROOM_ID == RELA_ROOM_ID).",
                fmt_integer_sample(relation$ID[self_mix])
            ),
            class = "destep_invalid_interzone_mixing"
        )
    }
    unsupported_interzone_type <- interzone_convertible &
        (is.na(relation$VENT_TYPE) | relation$VENT_TYPE != 0L)
    if (any(unsupported_interzone_type)) {
        rows <- which(unsupported_interzone_type)
        diagnostic <- data.frame(
            relation_id = relation$ID[rows],
            room_id = relation$ROOM_ID[rows],
            room_name = relation$ROOM_NAME[rows],
            rela_room_id = relation$RELA_ROOM_ID[rows],
            rela_room_name = relation$RELA_ROOM_NAME[rows],
            vent_type = relation$VENT_TYPE[rows]
        )
        abort(
            sprintf(
                paste0(
                    "Unsupported interzone ROOM_RELATION VENT_TYPE for ID(s) [%s] ",
                    "(VENT_TYPE=%s). Only fixed-schedule air-change mixing ",
                    "(VENT_TYPE = 0) is supported for interzone relations."
                ),
                fmt_integer_sample(diagnostic$relation_id),
                paste(unique(diagnostic$vent_type), collapse = ", ")
            ),
            class = "destep_unsupported_interzone_vent_type",
            relations = diagnostic
        )
    }
    interzone_sched_ids <- unique(relation$VENT_SCHEDULE_ID[
        interzone_convertible
    ])
    if (
        length(interzone_sched_ids) > 0L &&
            db_has_fields(dest, "SCHEDULE_YEAR", "DATA")
    ) {
        decoded_mix <- schedule_store__read_values(
            dest,
            interzone_sched_ids,
            context = "Interzone mixing"
        )
        for (sid in interzone_sched_ids) {
            vals <- decoded_mix[[as.character(sid)]]
            neg <- collapse::whichv(vals < 0, TRUE)
            if (length(neg) > 0L) {
                abort(sprintf(
                    "Interzone mixing schedule %s contains a negative ACH at DeST hour index %i.",
                    sid,
                    neg[[1L]] - 1L
                ))
            }
        }
    }

    data.table::set(
        relation,
        NULL,
        "RANGE_CONTROL_CONVERTED",
        relation$IS_INTERZONE_RELATION |
            relation$VENT_TYPE != DEST_VENT_TYPE_VARIABLE |
            !selection$enabled |
            !is.na(relation$INCREMENT_AIR_CHANGES_PER_HOUR)
    )

    active_range_method <- if (ventilation_control == "target_prediction") {
        "target_state_thirdorder_prediction"
    } else {
        "documented_outdoor_temperature_band"
    }
    active_range_fidelity <- if (ventilation_control == "target_prediction") {
        "one_zone_step_lag_target_approximation"
    } else {
        "documented_rule_not_solver_equivalent"
    }

    data.table::set(relation, NULL, "DENSITY_BASIS", ventilation_density)
    data.table::set(
        relation,
        NULL,
        "ENERGYPLUS_CLASS",
        data.table::fcase(
            relation$CAN_CONVERT & relation$IS_OUTDOOR_RELATION   ,
            "ZoneVentilation:DesignFlowRate"                      ,
            relation$CAN_CONVERT & relation$IS_INTERZONE_RELATION ,
            "ZoneCrossMixing"                                     ,
            default = NA_character_
        )
    )
    data.table::set(
        relation,
        NULL,
        "RANGE_CONTROL_METHOD",
        data.table::fcase(
            relation$IS_INTERZONE_RELATION                                            ,
            "interzone_fixed_schedule"                                                ,
            relation$VENT_TYPE != DEST_VENT_TYPE_VARIABLE                             ,
            "fixed_schedule"                                                          ,
            relation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE & !selection$enabled        ,
            "saved_switch_minimum_only"                                               ,
            relation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE & relation$IS_AC_ROOM == 0L ,
            "non_air_conditioned_minimum_only"                                        ,
            default = active_range_method
        )
    )
    data.table::set(
        relation,
        NULL,
        "RANGE_CONTROL_FIDELITY",
        data.table::fcase(
            relation$IS_INTERZONE_RELATION                                            ,
            "source_schedule"                                                         ,
            relation$VENT_TYPE != DEST_VENT_TYPE_VARIABLE                             ,
            "source_schedule"                                                         ,
            relation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE & !selection$enabled        ,
            "source_disabled_range"                                                   ,
            relation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE & relation$IS_AC_ROOM == 0L ,
            "source_non_ac_zone_minimum_only"                                         ,
            default = active_range_fidelity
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
        reserve_unique_names(
            supplement_candidates,
            existing = relation$ENERGYPLUS_NAME
        )
    )

    if (any(!relation$CAN_CONVERT)) {
        warn(
            sprintf(
                "Skipped %i ROOM_RELATION row(s) that do not describe supported outdoor ventilation or interzone mixing.",
                sum(!relation$CAN_CONVERT)
            ),
            class = "destep_skipped_source_rows"
        )
    }
    unresolved_range <- relation$CAN_CONVERT &
        relation$IS_OUTDOOR_RELATION &
        relation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE &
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
        relation$IS_OUTDOOR_RELATION &
        relation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE &
        !is.na(relation$IS_AC_ROOM) &
        relation$IS_AC_ROOM != 0L &
        relation$RANGE_CONTROL_CONVERTED
    if (any(range_converted) && ventilation_control == "outdoor_band") {
        warn(
            sprintf(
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
            ),
            class = "destep_outdoor_band_ventilation"
        )
    }

    ventilation <- relation[
        relation$CAN_CONVERT & relation$IS_OUTDOOR_RELATION
    ]
    mixing <- relation[
        relation$CAN_CONVERT & relation$IS_INTERZONE_RELATION
    ]
    if (nrow(ventilation) == 0L && nrow(mixing) == 0L) {
        return(NULL)
    }

    base_rec <- NULL
    range_rec <- NULL
    supplement <- ventilation[0L]
    if (nrow(ventilation) > 0L) {
        zone_field_name <- ventilation__zone_field_name(ep)
        base_fields <- list(
            name = ventilation$ENERGYPLUS_NAME,
            schedule_name = ventilation$SCHEDULE_NAME,
            design_flow_rate_calculation_method = "AirChanges/Hour",
            air_changes_per_hour = ventilation$AIR_CHANGES_PER_HOUR,
            ventilation_type = "Natural"
        )
        if (emit_density_basis) {
            base_fields$density_basis <- density_field
        }
        base_fields[[zone_field_name]] <- ventilation$ROOM_NAME
        base_rec <- conv__spec_records(
            ep,
            "ZoneVentilation:DesignFlowRate",
            base_fields
        )

        supplement <- ventilation[
            selection$enabled &
                ventilation$VENT_TYPE == DEST_VENT_TYPE_VARIABLE &
                !is.na(ventilation$IS_AC_ROOM) &
                ventilation$IS_AC_ROOM != 0L &
                ventilation$INCREMENT_AIR_CHANGES_PER_HOUR > 0
        ]
        if (nrow(supplement) > 0L) {
            range_fields <- list(
                name = supplement$RANGE_ENERGYPLUS_NAME,
                schedule_name = supplement$INCREMENT_SCHEDULE_NAME,
                design_flow_rate_calculation_method = "AirChanges/Hour",
                air_changes_per_hour = supplement$INCREMENT_AIR_CHANGES_PER_HOUR,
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
                minimum_outdoor_temperature_schedule_name = supplement$HEATING_SCHEDULE_NAME,
                maximum_outdoor_temperature_schedule_name = supplement$COOLING_SCHEDULE_NAME,
                maximum_wind_speed = 40
            )
            if (emit_density_basis) {
                range_fields$density_basis <- density_field
            }
            range_fields[[zone_field_name]] <- supplement$ROOM_NAME
            range_rec <- conv__spec_records(
                ep,
                "ZoneVentilation:DesignFlowRate",
                range_fields
            )
        }
    }

    mixing_rec <- NULL
    if (nrow(mixing) > 0L) {
        mixing_fields <- ventilation__mixing_field_names(ep)
        # Leaving Delta Temperature at its EnergyPlus default (0) applies
        # unconditional symmetric bidirectional interzone air exchange at
        # Q = ACH * V(ROOM_ID) in both directions (matching native DeST).
        mix_spec <- list(
            name = mixing$ENERGYPLUS_NAME,
            schedule_name = mixing$SCHEDULE_NAME,
            design_flow_rate_calculation_method = "AirChanges/Hour",
            air_changes_per_hour = mixing$AIR_CHANGES_PER_HOUR
        )
        mix_spec[[mixing_fields$zone]] <- mixing$ROOM_NAME
        mix_spec[[mixing_fields$source_zone]] <- mixing$RELA_ROOM_NAME
        mixing_rec <- conv__spec_records(ep, "ZoneCrossMixing", mix_spec)
    }

    record_list <- list(
        base = base_rec,
        range = range_rec,
        mixing = mixing_rec
    )

    base_records <- data.table::data.table(
        zone_name = ventilation$ROOM_NAME,
        object_name = ventilation$ENERGYPLUS_NAME,
        role = rep("base", nrow(ventilation)),
        design_flow_rate_calculation_method = rep(
            "AirChanges/Hour",
            nrow(ventilation)
        ),
        design_flow_rate = rep(NA_real_, nrow(ventilation)),
        schedule_name = ventilation$SCHEDULE_NAME,
        air_changes_per_hour = as.numeric(ventilation$AIR_CHANGES_PER_HOUR),
        min_outdoor_temp = rep(NA_character_, nrow(ventilation)),
        max_outdoor_temp = rep(NA_character_, nrow(ventilation)),
        delta_temp = rep(NA_real_, nrow(ventilation)),
        density_basis = rep(density_field, nrow(ventilation))
    )
    supplement_records <- if (nrow(supplement) > 0L) {
        data.table::data.table(
            zone_name = supplement$ROOM_NAME,
            object_name = supplement$RANGE_ENERGYPLUS_NAME,
            role = rep("range_supplement", nrow(supplement)),
            design_flow_rate_calculation_method = rep(
                "AirChanges/Hour",
                nrow(supplement)
            ),
            design_flow_rate = rep(NA_real_, nrow(supplement)),
            schedule_name = supplement$INCREMENT_SCHEDULE_NAME,
            air_changes_per_hour = as.numeric(
                supplement$INCREMENT_AIR_CHANGES_PER_HOUR
            ),
            min_outdoor_temp = supplement$HEATING_SCHEDULE_NAME,
            max_outdoor_temp = supplement$COOLING_SCHEDULE_NAME,
            delta_temp = rep(-100, nrow(supplement)),
            density_basis = rep(density_field, nrow(supplement))
        )
    } else {
        base_records[0L]
    }
    ventilation_records <- data.table::rbindlist(list(
        base_records,
        supplement_records
    ))
    mixing_records <- data.table::data.table(
        zone_name = mixing$ROOM_NAME,
        source_zone_name = mixing$RELA_ROOM_NAME,
        object_name = mixing$ENERGYPLUS_NAME,
        relation_id = as.integer(mixing$ID),
        schedule_name = mixing$SCHEDULE_NAME,
        air_changes_per_hour = as.numeric(mixing$AIR_CHANGES_PER_HOUR)
    )

    supp_heat_ids <- integer()
    supp_cool_ids <- integer()
    if (nrow(supplement) > 0L && nrow(range) > 0L) {
        supp_idx <- collapse::fmatch(supplement$ID, range$RELATION_ID)
        supp_heat_ids <- range$HEATING_SCHEDULE_ID[supp_idx]
        supp_cool_ids <- range$COOLING_SCHEDULE_ID[supp_idx]
    }
    # Report exact source SCHEDULE_YEAR IDs consumed by emitted outdoor base
    # ventilation, interzone mixing, and active outdoor-temperature gates.
    # Derived increment schedules are supplied via ventilation__range_schedule_rows().
    schedule_ids <- schedule_store__clean_ids(
        ventilation$VENT_SCHEDULE_ID,
        mixing$VENT_SCHEDULE_ID,
        supp_heat_ids,
        supp_cool_ids
    )

    facts <- list(
        table = relation,
        ventilation_records = ventilation_records,
        schedule_ids = schedule_ids
    )
    audit <- list(
        mixing_records = mixing_records
    )

    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = facts,
            audit = audit
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, record_list),
        facts = facts,
        audit = audit
    )
}

# Read and cache the ROOM_RELATION table joined against cached ROOM and OUTSIDE
# lookups once per conversion so ventilation__convert() and
# ventilation__range_controls() never query ROOM_RELATION twice.
ventilation__relation_table <- function(dest) {
    conv__cache_get(dest, "ventilation_relation_table", function() {
        empty <- data.table::data.table(
            ID = integer(),
            NAME = character(),
            OF_BUILDING = integer(),
            ROOM_ID = integer(),
            ROOM_NAME = character(),
            RELA_ROOM_ID = integer(),
            OUTSIDE_ID = integer(),
            OUTSIDE_NAME = character(),
            RELA_ROOM_NAME = character(),
            VENT_SCHEDULE_ID = integer(),
            VENT_SET_MAX = integer(),
            VENT_TYPE = integer(),
            START_POINT_ID = integer(),
            END_POINT_ID = integer(),
            EXT_PROPERTY = integer()
        )
        if (!db_has_rows(dest, "ROOM_RELATION")) {
            return(empty)
        }
        rr <- db__read_table_cached(dest, "ROOM_RELATION")
        if (nrow(rr) == 0L) {
            return(empty)
        }
        if (nrow(rr) > 1L) {
            ord <- collapse::radixorderv(rr$ID, na.last = FALSE)
            rr <- collapse::ss(rr, ord, check = FALSE)
        }
        n <- nrow(rr)
        room_dt <- db__read_table_cached(dest, "ROOM")
        outside_dt <- db__read_table_cached(dest, "OUTSIDE")
        has_room <- all(c("ID", "NAME") %in% names(room_dt))
        has_outside <- all(c("OUTSIDE_ID", "NAME") %in% names(outside_dt))
        room_idx <- if (has_room) {
            db__match_key(rr$ROOM_ID, room_dt$ID)
        } else {
            rep.int(NA_integer_, n)
        }
        rela_room_idx <- if (has_room) {
            db__match_key(rr$RELA_ROOM_ID, room_dt$ID)
        } else {
            rep.int(NA_integer_, n)
        }
        outside_idx <- if (has_outside) {
            db__match_key(rr$RELA_ROOM_ID, outside_dt$OUTSIDE_ID)
        } else {
            rep.int(NA_integer_, n)
        }
        opt_int <- function(col) {
            if (col %in% names(rr)) rr[[col]] else rep.int(NA_integer_, n)
        }
        data.table::data.table(
            ID = rr$ID,
            NAME = if ("NAME" %in% names(rr)) {
                rr$NAME
            } else {
                rep.int(NA_character_, n)
            },
            OF_BUILDING = opt_int("OF_BUILDING"),
            ROOM_ID = rr$ROOM_ID,
            ROOM_NAME = if (has_room) {
                room_dt$NAME[room_idx]
            } else {
                rep.int(NA_character_, n)
            },
            RELA_ROOM_ID = rr$RELA_ROOM_ID,
            OUTSIDE_ID = if (has_outside) {
                outside_dt$OUTSIDE_ID[outside_idx]
            } else {
                rep.int(NA_integer_, n)
            },
            OUTSIDE_NAME = if (has_outside) {
                outside_dt$NAME[outside_idx]
            } else {
                rep.int(NA_character_, n)
            },
            RELA_ROOM_NAME = if (has_room) {
                room_dt$NAME[rela_room_idx]
            } else {
                rep.int(NA_character_, n)
            },
            VENT_SCHEDULE_ID = rr$VENT_SCHEDULE_ID,
            VENT_SET_MAX = opt_int("VENT_SET_MAX"),
            VENT_TYPE = opt_int("VENT_TYPE"),
            START_POINT_ID = opt_int("START_POINT_ID"),
            END_POINT_ID = opt_int("END_POINT_ID"),
            EXT_PROPERTY = opt_int("EXT_PROPERTY")
        )
    })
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

            # Reuse the cached ROOM_RELATION table and resolve schedule names
            # from the cached SCHEDULE_YEAR index plus control__room_table() so
            # ROOM_RELATION, ROOM + ROOM_GROUP + ROOM_TYPE_DATA, and
            # SCHEDULE_YEAR are each read once per conversion.
            rel_all <- ventilation__relation_table(dest)
            keep_rel <- which(
                !is.na(rel_all$OUTSIDE_ID) &
                    !is.na(rel_all$VENT_TYPE) &
                    rel_all$VENT_TYPE == DEST_VENT_TYPE_VARIABLE
            )
            if (length(keep_rel) == 0L) {
                return(data.table::data.table(
                    RELATION_ID = integer(),
                    RELATION_NAME = character(),
                    ROOM_ID = integer(),
                    MIN_SCHEDULE_ID = integer(),
                    MAX_SCHEDULE_ID = integer()
                ))
            }
            rel <- data.table::data.table(
                RELATION_ID = rel_all$ID[keep_rel],
                RELATION_NAME = rel_all$NAME[keep_rel],
                ROOM_ID = rel_all$ROOM_ID[keep_rel],
                MIN_SCHEDULE_ID = rel_all$VENT_SCHEDULE_ID[keep_rel],
                MAX_SCHEDULE_ID = rel_all$VENT_SET_MAX[keep_rel]
            )

            sched_index <- schedule_store__index(dest)
            data.table::set(
                rel,
                NULL,
                "MIN_SCHEDULE_NAME",
                sched_index$NAME[collapse::fmatch(
                    rel$MIN_SCHEDULE_ID,
                    sched_index$SCHEDULE_ID
                )]
            )
            data.table::set(
                rel,
                NULL,
                "MAX_SCHEDULE_NAME",
                sched_index$NAME[collapse::fmatch(
                    rel$MAX_SCHEDULE_ID,
                    sched_index$SCHEDULE_ID
                )]
            )

            rooms <- control__room_table(dest)
            room_idx <- collapse::fmatch(rel$ROOM_ID, rooms$ROOM_ID)
            matched <- collapse::whichNA(room_idx, invert = TRUE)
            if (length(matched) == 0L) {
                return(data.table::data.table())
            }
            rel <- rel[matched]
            room_idx <- room_idx[matched]
            control <- data.table::data.table(
                RELATION_ID = rel$RELATION_ID,
                RELATION_NAME = rel$RELATION_NAME,
                ROOM_NAME = rooms$ROOM_NAME[room_idx],
                ROOM_VOLUME = rooms$ROOM_VOLUME[room_idx],
                IS_AC_ROOM = rooms$IS_AC_ROOM[room_idx],
                MIN_SCHEDULE_ID = rel$MIN_SCHEDULE_ID,
                MIN_SCHEDULE_NAME = rel$MIN_SCHEDULE_NAME,
                MAX_SCHEDULE_ID = rel$MAX_SCHEDULE_ID,
                MAX_SCHEDULE_NAME = rel$MAX_SCHEDULE_NAME,
                ROOM_TYPE_ID = rooms$ROOM_TYPE_ID[room_idx],
                ROOM_TYPE_DATA_ID = rooms$ROOM_TYPE_DATA_ID[room_idx],
                HEATING_SCHEDULE_ID = rooms$SET_T_MIN_SCHEDULE[room_idx],
                HEATING_SCHEDULE_NAME = rooms$HEATING_SCHEDULE_NAME[room_idx],
                COOLING_SCHEDULE_ID = rooms$SET_T_MAX_SCHEDULE[room_idx],
                COOLING_SCHEDULE_NAME = rooms$COOLING_SCHEDULE_NAME[room_idx]
            )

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
            decoded <- schedule_store__read_values(
                dest,
                needed_ids,
                context = "Ventilation"
            )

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
            min_ach_min <- numeric(nrow(pairs))
            max_ach_max <- numeric(nrow(pairs))
            for (i in seq_len(nrow(pairs))) {
                minimum <- decoded[[as.character(pairs$MIN_SCHEDULE_ID[[i]])]]
                maximum <- decoded[[as.character(pairs$MAX_SCHEDULE_ID[[i]])]]
                negative <- collapse::whichv(minimum < 0 | maximum < 0, TRUE)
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
                inverted <- collapse::whichv(maximum < minimum, TRUE)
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
                min_ach_min[[i]] <- collapse::fmin(minimum, na.rm = FALSE)
                max_ach_max[[i]] <- collapse::fmax(maximum, na.rm = FALSE)
                increment_ach[[i]] <- peak
                increment_fraction[[i]] <- if (peak > 0) delta / peak else delta
            }

            existing_names <- sched_index$NAME
            candidates <- sprintf(
                "DeST Derived Ventilation Range %s Minus %s",
                pairs$MAX_SCHEDULE_ID,
                pairs$MIN_SCHEDULE_ID
            )
            data.table::set(
                pairs,
                NULL,
                "INCREMENT_SCHEDULE_NAME",
                reserve_unique_names(
                    candidates,
                    existing = existing_names
                )
            )
            data.table::set(
                pairs,
                NULL,
                "INCREMENT_AIR_CHANGES_PER_HOUR",
                increment_ach
            )
            data.table::set(pairs, NULL, "MIN_ACH_MIN", min_ach_min)
            data.table::set(pairs, NULL, "MAX_ACH_MAX", max_ach_max)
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
            pair_index <- collapse::fmatch(control_key, pair_key)
            for (field in c(
                "INCREMENT_SCHEDULE_NAME",
                "INCREMENT_AIR_CHANGES_PER_HOUR",
                "MIN_ACH_MIN",
                "MAX_ACH_MAX",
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
                collapse::whichv(active, FALSE),
                "INCREMENT_AIR_CHANGES_PER_HOUR",
                0
            )

            # Validate distinct consumed minima even when no range supplement is
            # active, keeping the first ROOM_RELATION per schedule ID so errors
            # report the same deterministic relation ID.
            minimum_rows <- collapse::whichv(active, FALSE)
            if (length(minimum_rows) > 1L) {
                minimum_rows <- minimum_rows[
                    !collapse::fduplicated(control$MIN_SCHEDULE_ID[
                        minimum_rows
                    ])
                ]
            }
            for (i in minimum_rows) {
                minimum <- decoded[[as.character(control$MIN_SCHEDULE_ID[[i]])]]
                negative <- collapse::whichv(minimum < 0, TRUE)
                if (length(negative)) {
                    abort(sprintf(
                        "Minimum ventilation schedule %s contains a negative ACH at DeST hour index %i for ROOM_RELATION %s.",
                        control$MIN_SCHEDULE_ID[[i]],
                        negative[[1L]] - 1L,
                        control$RELATION_ID[[i]]
                    ))
                }
            }

            # Check heating > cooling only on hours where the ventilation range
            # supplement is actually active (increment fraction > 0), and issue
            # a structured warning consistent with control__warn_temperature_conflicts()
            # instead of aborting on off-hours inversions.
            active_rows <- collapse::whichv(active, TRUE)
            if (length(active_rows) > 1L) {
                active_rows <- active_rows[
                    !collapse::fduplicated(list(
                        control$HEATING_SCHEDULE_ID[active_rows],
                        control$COOLING_SCHEDULE_ID[active_rows],
                        control$MIN_SCHEDULE_ID[active_rows],
                        control$MAX_SCHEDULE_ID[active_rows]
                    ))
                ]
            }
            for (i in active_rows) {
                heating <- decoded[[as.character(control$HEATING_SCHEDULE_ID[[
                    i
                ]])]]
                cooling <- decoded[[as.character(control$COOLING_SCHEDULE_ID[[
                    i
                ]])]]
                inc_frac <- control$INCREMENT_FRACTION[[i]]
                inverted <- collapse::whichv(
                    inc_frac > 0 & heating > cooling,
                    TRUE
                )
                if (length(inverted) > 0L) {
                    warn(
                        sprintf(
                            paste0(
                                "Heating setpoint schedule %s exceeds cooling schedule ",
                                "%s at DeST hour index %i (%i active ventilation hour(s)) ",
                                "for ROOM_RELATION %s. Source values are preserved."
                            ),
                            control$HEATING_SCHEDULE_ID[[i]],
                            control$COOLING_SCHEDULE_ID[[i]],
                            inverted[[1L]] - 1L,
                            length(inverted),
                            control$RELATION_ID[[i]]
                        ),
                        class = "destep_ventilation_temperature_conflict"
                    )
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

    source_ids <- schedule_store__index(dest)$SCHEDULE_ID
    first_id <- min(c(0, source_ids), na.rm = TRUE) - nrow(pairs)
    out <- data.table::data.table(
        SCHEDULE_ID = seq.int(first_id, length.out = nrow(pairs)),
        NAME = pairs$INCREMENT_SCHEDULE_NAME,
        TYPE = 1L
    )
    data.table::set(out, NULL, "DATA", pairs$INCREMENT_FRACTION)
    out
}

# Resolve version-specific ZoneCrossMixing receiving and source zone field
# names at their stable IDD positions (2 and 9 across EnergyPlus 9.0 through
# 26.2).
ventilation__mixing_field_names <- function(ep) {
    fields <- conv__idd_field_names(ep, "ZoneCrossMixing", c(2L, 9L))
    list(zone = fields[[1L]], source_zone = fields[[2L]])
}

# Build stable EnergyPlus object names for ROOM_RELATION records whose DeST NAME
# is usually empty or a literal dot in observed models.
ventilation__names <- function(relation) {
    raw_name <- relation$NAME
    use_room_name <- is.na(raw_name) | raw_name == "." | !nzchar(raw_name)
    is_interzone <- if ("IS_INTERZONE_RELATION" %in% names(relation)) {
        !is.na(relation$IS_INTERZONE_RELATION) &
            relation$IS_INTERZONE_RELATION
    } else {
        rep(FALSE, nrow(relation))
    }
    outdoor_unnamed <- use_room_name & !is_interzone
    interzone_unnamed <- use_room_name & is_interzone
    raw_name[outdoor_unnamed] <- paste(
        relation$ROOM_NAME[outdoor_unnamed],
        "Outdoor Ventilation"
    )
    raw_name[interzone_unnamed] <- paste(
        relation$ROOM_NAME[interzone_unnamed],
        "from",
        relation$RELA_ROOM_NAME[interzone_unnamed],
        "Interzone Mixing"
    )
    raw_name[is.na(raw_name)] <- paste(
        "ROOM_RELATION",
        relation$ID[is.na(raw_name)]
    )

    make_unique_name(raw_name)
}
