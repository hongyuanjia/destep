# ROOM_TYPE_DATA air-conditioning controls -> ZoneHVAC:IdealLoadsAirSystem.
# This converter currently implements the load-system path. A separate physical
# air-system converter can use AC_SYS, AHU, and related equipment records without
# changing the established IdealLoads representation.
ideal_loads__convert <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (
        !db_has_rows(dest, "ROOM") ||
            !db_has_rows(dest, "ROOM_GROUP") ||
            !db_has_rows(dest, "ROOM_TYPE_DATA")
    ) {
        return(NULL)
    }

    ideal <- control__room_table(dest)
    ideal_loads__warn_physical_hvac(dest, ideal)
    # Reuse occupant-derived outdoor-air objects when they exist; rooms without
    # a positive people fresh-air requirement keep the IdealLoads field blank.
    outdoor_air <- outdoor_air__occupant_table(dest)
    data.table::set(
        ideal,
        NULL,
        "ENERGYPLUS_OUTDOOR_AIR_NAME",
        outdoor_air$ENERGYPLUS_OUTDOOR_AIR_NAME[
            collapse::fmatch(ideal$ROOM_ID, outdoor_air$ROOM_ID)
        ]
    )
    control__assert_schedules(ideal)
    control__assert_humidity_schedules(ideal)

    # Non-air-conditioned rooms stay in the diagnostic table but do not get
    # zone equipment. AC_T_* tolerance schedules are intentionally not used.
    skip_reason <- control__room_skip_reason(ideal, require_setpoints = FALSE)
    data.table::set(ideal, NULL, "SKIP_REASON", skip_reason)
    data.table::set(ideal, NULL, "CAN_CONVERT", is.na(skip_reason))
    data.table::set(
        ideal,
        NULL,
        "HUMIDITY_CONTROL",
        ideal$CAN_CONVERT & ideal_loads__has_humidity_setpoints(ideal)
    )
    ideal <- ideal_loads__add_names(ideal)

    warning_skip <- !is.na(ideal$SKIP_REASON) &
        ideal$SKIP_REASON != "ROOM_GROUP.IS_AC_ROOM is zero"
    if (any(warning_skip)) {
        warn(
            sprintf(
                "Skipped %i ROOM row(s) that do not describe supported ROOM_TYPE_DATA ideal loads.",
                sum(warning_skip)
            ),
            class = "destep_skipped_source_rows"
        )
    }

    if (!any(ideal$CAN_CONVERT)) {
        return(NULL)
    }
    data.table::set(
        ideal,
        NULL,
        "MINIMUM_COOLING_SUPPLY_AIR_TEMPERATURE",
        ideal_loads__min_cooling_supply_temp(dest, ideal)
    )
    converted <- ideal[ideal$CAN_CONVERT]
    # Handle optional equipment-list fields using the selected target IDD.
    use_sequential_fraction <-
        ideal_loads__supports_sequential_fraction(ep)

    humidistat_rows <- converted[converted$HUMIDITY_CONTROL]
    record_list <- list(
        humidistat = ideal_loads__humidistat_objects(
            ep,
            humidistat_rows,
            compile = FALSE
        ),
        ideal_loads = ideal_loads__objects(ep, converted, compile = FALSE),
        sequential_fraction = ideal_loads__sequential_fraction_schedule(
            ep,
            use_sequential_fraction,
            compile = FALSE
        ),
        equipment_list = ideal_loads__equipment_lists(
            ep,
            converted,
            use_sequential_fraction,
            compile = FALSE
        ),
        equipment_connections = ideal_loads__equipment_connections(
            ep,
            converted,
            compile = FALSE
        )
    )
    ideal_loads_records <- data.table::data.table(
        zone_name = converted$ROOM_NAME,
        object_name = converted$ENERGYPLUS_IDEAL_LOADS_NAME,
        availability_schedule = converted$AC_SCHEDULE_NAME
    )
    rh_schedule_ids <- schedule_store__clean_ids(
        humidistat_rows$SET_RH_MIN_SCHEDULE,
        humidistat_rows$SET_RH_MAX_SCHEDULE
    )
    schedule_ids <- schedule_store__clean_ids(
        converted$AC_SCHEDULE_ID,
        rh_schedule_ids
    )
    facts <- list(
        table = ideal,
        ideal_loads_records = ideal_loads_records,
        schedule_ids = schedule_ids,
        rh_schedule_ids = rh_schedule_ids
    )

    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = facts
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, record_list),
        facts = facts
    )
}

# Warn when a conditioned room references a DeST air-conditioning system that
# an explicitly requested IdealLoads analysis copy does not represent.
ideal_loads__warn_physical_hvac <- function(dest, ideal) {
    system_ids <- sort(unique(ideal$OF_AC_SYS[
        !is.na(ideal$IS_AC_ROOM) &
            ideal$IS_AC_ROOM != 0L &
            !is.na(ideal$OF_AC_SYS) &
            ideal$OF_AC_SYS > 0L
    ]))
    if (!length(system_ids)) {
        return(invisible(NULL))
    }

    # Retain unresolved identifiers and enrich only systems found in AC_SYS.
    details <- stats::setNames(as.character(system_ids), system_ids)
    if (
        db_has_rows(dest, "AC_SYS") &&
            db_has_fields(dest, "AC_SYS", "AC_SYS_ID")
    ) {
        systems <- data.table::setDT(DBI::dbReadTable(dest, "AC_SYS"))
        systems <- systems[systems$AC_SYS_ID %in% system_ids]
        if (nrow(systems)) {
            data.table::setorderv(systems, "AC_SYS_ID")
            detail_fields <- intersect(
                c(
                    "NAME",
                    "AC_SYS_TYPE",
                    "FRESH_AIR_TYPE",
                    "MIN_FRESH_AIR_RATIO",
                    "MAX_FRESH_AIR_RATIO",
                    "MIN_FRESH_AIR_VOLUME",
                    "MAX_FRESH_AIR_VOLUME"
                ),
                names(systems)
            )
            formatted <- vapply(
                seq_len(nrow(systems)),
                function(index) {
                    if (!length(detail_fields)) {
                        return(as.character(systems$AC_SYS_ID[[index]]))
                    }

                    # Report raw source values without inferring undocumented codes
                    # or assigning units that are not established by the schema.
                    values <- vapply(
                        detail_fields,
                        function(field) {
                            value <- systems[[field]][[index]]
                            if (is.na(value)) "NA" else as.character(value)
                        },
                        character(1L)
                    )
                    sprintf(
                        "%s (%s)",
                        systems$AC_SYS_ID[[index]],
                        paste(
                            sprintf("%s=%s", detail_fields, values),
                            collapse = ", "
                        )
                    )
                },
                character(1L)
            )
            details[as.character(systems$AC_SYS_ID)] <- formatted
        }
    }

    warn(
        paste0(
            "DeST air-conditioning system(s) referenced by ",
            "ROOM_GROUP.OF_AC_SYS are represented with ",
            "ZoneHVAC:IdealLoadsAirSystem only: ",
            paste(unname(details), collapse = "; "),
            ". Physical fans, coils, air loops, plant equipment, and their ",
            "system-level outputs are not yet converted by this path."
        ),
        class = "destep_unconverted_hvac_system"
    )
    invisible(NULL)
}

# Detect optional equipment-list fields from the selected EnergyPlus IDD so the
# converter can retain one code path across supported target versions.
ideal_loads__supports_sequential_fraction <- function(ep) {
    fields <- c(
        "Zone Equipment 1 Sequential Cooling Fraction Schedule Name",
        "Zone Equipment 1 Sequential Heating Fraction Schedule Name"
    )
    definition <- ep$definition("ZoneHVAC:EquipmentList")
    all(definition$is_valid_field_name(fields))
}

# A supported ROOM_TYPE_DATA humidity boundary needs both the lower and upper
# schedules; zero in both fields means no humidity control.
ideal_loads__has_humidity_setpoints <- function(ideal) {
    !is.na(ideal$SET_RH_MIN_SCHEDULE) &
        ideal$SET_RH_MIN_SCHEDULE != 0L &
        !is.na(ideal$SET_RH_MAX_SCHEDULE) &
        ideal$SET_RH_MAX_SCHEDULE != 0L
}

# Derive each humidity-controlled zone's static Minimum Cooling Supply Air
# Temperature (C) from active-hour cooling setpoint and upper RH dew point so
# sensible cooling does not incidentally over-dehumidify rooms with relaxed RH
# bounds. Clamps to [13.0, min(T_cool_active) - 3.0] C to guarantee at least
# 3 K sensible supply delta-T headroom while safely falling back to 13.0 C on
# dry, non-humidity-controlled, low-setpoint, always-off, or BLOB-less fixtures.
ideal_loads__min_cooling_supply_temp <- function(dest, ideal) {
    base_temp <- 13.0
    headroom_k <- 3.0
    delta_buf <- 1.0
    magnus_a <- 17.625
    magnus_b <- 243.04

    n <- if (is.null(ideal)) 0L else nrow(ideal)
    if (n == 0L) {
        return(numeric())
    }
    out <- rep(base_temp, n)

    if (
        is.null(dest) ||
            !"SCHEDULE_YEAR" %in% db_list_tables(dest) ||
            !db_has_fields(dest, "SCHEDULE_YEAR", c("SCHEDULE_ID", "DATA"))
    ) {
        return(out)
    }

    can_convert <- if ("CAN_CONVERT" %in% names(ideal)) {
        !is.na(ideal$CAN_CONVERT) & ideal$CAN_CONVERT
    } else {
        rep(TRUE, n)
    }
    has_hum <- !is.na(ideal$HUMIDITY_CONTROL) & ideal$HUMIDITY_CONTROL
    ac_id <- as.integer(ideal$AC_SCHEDULE_ID)
    t_max_id <- as.integer(ideal$SET_T_MAX_SCHEDULE)
    rh_max_id <- as.integer(ideal$SET_RH_MAX_SCHEDULE)

    avail_ids <- schedule_store__index(dest)$SCHEDULE_ID
    eligible <- can_convert &
        has_hum &
        !is.na(ac_id) &
        ac_id > 0L &
        !is.na(t_max_id) &
        t_max_id > 0L &
        !is.na(rh_max_id) &
        rh_max_id > 0L &
        !is.na(collapse::fmatch(ac_id, avail_ids)) &
        !is.na(collapse::fmatch(t_max_id, avail_ids)) &
        !is.na(collapse::fmatch(rh_max_id, avail_ids))

    eligible_idx <- collapse::whichv(eligible, TRUE)
    if (length(eligible_idx) == 0L) {
        return(out)
    }

    # Deduplicate eligible rooms by (AC_SCHEDULE_ID, SET_T_MAX_SCHEDULE,
    # SET_RH_MAX_SCHEDULE) so each unique tuple is evaluated once and each
    # schedule ID is decoded once via the per-conversion schedule cache.
    grp <- collapse::GRP(
        list(
            ac_id[eligible_idx],
            t_max_id[eligible_idx],
            rh_max_id[eligible_idx]
        ),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    tuple_ac <- grp$groups[[1L]]
    tuple_tmax <- grp$groups[[2L]]
    tuple_rhmax <- grp$groups[[3L]]
    n_tuples <- grp$N.groups

    needed_ids <- schedule_store__clean_ids(tuple_ac, tuple_tmax, tuple_rhmax)
    value_map <- schedule_store__read_values(
        dest,
        needed_ids,
        context = "IdealLoads cooling supply temperature"
    )

    tuple_temp <- rep(base_temp, n_tuples)
    for (i in seq_len(n_tuples)) {
        ac <- value_map[[as.character(tuple_ac[[i]])]]
        t_cool <- value_map[[as.character(tuple_tmax[[i]])]]
        rh_max <- value_map[[as.character(tuple_rhmax[[i]])]]
        if (is.null(ac) || is.null(t_cool) || is.null(rh_max)) {
            next
        }

        on <- ac > 0
        if (!any(on)) {
            next
        }
        t_ceil <- collapse::fmin(t_cool[on], na.rm = FALSE) - headroom_k
        if (!is.finite(t_ceil) || t_ceil <= base_temp) {
            next
        }

        # Prefer strictly dehumidification-bounded active hours (0 < RH < 1)
        # so unconstrained 100% RH off-season hours do not inflate the target;
        # fall back to 0 < RH <= 1 when every active hour is at 100% RH.
        sub <- on & (rh_max > 0) & (rh_max < 1)
        if (!any(sub)) {
            sub <- on & (rh_max > 0) & (rh_max <= 1)
            if (!any(sub)) {
                next
            }
        }

        t_sub <- t_cool[sub]
        gamma <- log(rh_max[sub]) + magnus_a * t_sub / (magnus_b + t_sub)
        t_dp <- magnus_b * gamma / (magnus_a - gamma)
        max_dp <- collapse::fmax(t_dp, na.rm = TRUE)
        if (!is.finite(max_dp)) {
            next
        }

        tuple_temp[[i]] <- round(
            min(max(max_dp + delta_buf, base_temp), t_ceil),
            2L
        )
    }

    out[eligible_idx] <- tuple_temp[grp$group.id]
    out
}

# Generate stable, per-room node and object names required by the EnergyPlus
# zone equipment loop objects.
ideal_loads__add_names <- function(ideal) {
    data.table::set(
        ideal,
        NULL,
        "ENERGYPLUS_IDEAL_LOADS_NAME",
        make_unique_name(paste(ideal$ROOM_NAME, "Ideal Loads"))
    )
    data.table::set(
        ideal,
        NULL,
        "ENERGYPLUS_EQUIPMENT_LIST_NAME",
        make_unique_name(paste(ideal$ROOM_NAME, "Equipment"))
    )
    data.table::set(
        ideal,
        NULL,
        "ENERGYPLUS_HUMIDISTAT_NAME",
        make_unique_name(paste(ideal$ROOM_NAME, "Humidistat"))
    )
    data.table::set(
        ideal,
        NULL,
        "ZONE_SUPPLY_AIR_NODE_NAME",
        make_unique_name(paste(ideal$ROOM_NAME, "Ideal Loads Supply Node"))
    )
    data.table::set(
        ideal,
        NULL,
        "ZONE_EXHAUST_AIR_NODE_NAME",
        make_unique_name(paste(ideal$ROOM_NAME, "Ideal Loads Exhaust Node"))
    )
    data.table::set(
        ideal,
        NULL,
        "ZONE_AIR_NODE_NAME",
        make_unique_name(paste(ideal$ROOM_NAME, "Zone Air Node"))
    )
    data.table::set(
        ideal,
        NULL,
        "ZONE_RETURN_AIR_NODE_NAME",
        make_unique_name(paste(ideal$ROOM_NAME, "Zone Return Air Node"))
    )
    ideal
}

# Create one ZoneControl:Humidistat for every supported room with a complete
# DeST room-type lower/upper relative-humidity schedule pair.
ideal_loads__humidistat_objects <- function(ep, ideal, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (nrow(ideal) == 0L) {
        return(NULL)
    }

    # EnergyPlus 26.2 renamed the humidifying/dehumidifying setpoint schedule
    # fields; resolve them from the target IDD by their stable positional indices.
    rh_fields <- conv__idd_field_names(
        ep,
        "ZoneControl:Humidistat",
        c(3L, 4L)
    )
    values <- list(
        name = ideal$ENERGYPLUS_HUMIDISTAT_NAME,
        zone_name = ideal$ROOM_NAME
    )
    values[[rh_fields[[1L]]]] <- ideal$HUMIDIFYING_SCHEDULE_NAME
    values[[rh_fields[[2L]]]] <- ideal$DEHUMIDIFYING_SCHEDULE_NAME

    conv__spec_records(
        ep,
        "ZoneControl:Humidistat",
        values,
        compile = compile
    )
}

# Create IdealLoads systems without imposing a practical latent-capacity limit
# on load-only Calload models. The low cooling supply humidity ratio lets the
# humidistat hold its lower-temperature RH bound; it is not inferred from DeST
# AC_T_* tolerance schedules, whose role is not a supply-air state definition.
ideal_loads__objects <- function(ep, ideal, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (nrow(ideal) == 0L) {
        return(NULL)
    }

    # Normalize missing outdoor-air names to empty strings so absent references
    # emit blank fields matching EnergyPlus defaults.
    outdoor_air_name <- data.table::fcoalesce(
        ideal$ENERGYPLUS_OUTDOOR_AIR_NAME,
        ""
    )
    humidity_control <- data.table::fifelse(
        !is.na(ideal$HUMIDITY_CONTROL) & ideal$HUMIDITY_CONTROL,
        "Humidistat",
        "None"
    )
    min_cool_temp <- if (
        "MINIMUM_COOLING_SUPPLY_AIR_TEMPERATURE" %in% names(ideal)
    ) {
        data.table::fcoalesce(
            as.numeric(ideal$MINIMUM_COOLING_SUPPLY_AIR_TEMPERATURE),
            13.0
        )
    } else {
        13.0
    }

    conv__spec_records(
        ep,
        "ZoneHVAC:IdealLoadsAirSystem",
        list(
            name = ideal$ENERGYPLUS_IDEAL_LOADS_NAME,
            availability_schedule_name = ideal$AC_SCHEDULE_NAME,
            zone_supply_air_node_name = ideal$ZONE_SUPPLY_AIR_NODE_NAME,
            zone_exhaust_air_node_name = ideal$ZONE_EXHAUST_AIR_NODE_NAME,
            system_inlet_air_node_name = NULL,
            maximum_heating_supply_air_temperature = 50,
            minimum_cooling_supply_air_temperature = min_cool_temp,
            maximum_heating_supply_air_humidity_ratio = 0.0156,
            minimum_cooling_supply_air_humidity_ratio = 0.001,
            heating_limit = "NoLimit",
            maximum_heating_air_flow_rate = NULL,
            maximum_sensible_heating_capacity = NULL,
            cooling_limit = "NoLimit",
            maximum_cooling_air_flow_rate = NULL,
            maximum_total_cooling_capacity = NULL,
            heating_availability_schedule_name = NULL,
            cooling_availability_schedule_name = NULL,
            dehumidification_control_type = humidity_control,
            cooling_sensible_heat_ratio = NULL,
            humidification_control_type = humidity_control,
            design_specification_outdoor_air_object_name = outdoor_air_name,
            outdoor_air_inlet_node_name = NULL,
            demand_controlled_ventilation_type = "None",
            outdoor_air_economizer_type = "NoEconomizer",
            heat_recovery_type = "None",
            sensible_heat_recovery_effectiveness = 0,
            latent_heat_recovery_effectiveness = 0
        ),
        compile = compile
    )
}

# The EquipmentList extensible group is complete only when the sequential load
# fraction schedule names are present, so a single constant-one schedule is
# shared by every generated IdealLoads equipment list.
ideal_loads__sequential_fraction_schedule <- function(
    ep,
    use_sequential_fraction,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    if (!use_sequential_fraction) {
        return(NULL)
    }

    conv__spec_records(
        ep,
        "Schedule:Constant",
        list(
            name = "DeST Ideal Loads Sequential Fraction",
            schedule_type_limits_name = NULL,
            hourly_value = 1
        ),
        compile = compile
    )
}

# Each conditioned zone gets a one-item equipment list that points to its own
# IdealLoads system.
ideal_loads__equipment_lists <- function(
    ep,
    ideal,
    use_sequential_fraction,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    if (nrow(ideal) == 0L) {
        return(NULL)
    }

    value <- list(
        name = ideal$ENERGYPLUS_EQUIPMENT_LIST_NAME,
        load_distribution_scheme = "SequentialLoad",
        zone_equipment_1_object_type = "ZoneHVAC:IdealLoadsAirSystem",
        zone_equipment_1_name = ideal$ENERGYPLUS_IDEAL_LOADS_NAME,
        zone_equipment_1_cooling_sequence = 1,
        zone_equipment_1_heating_or_no_load_sequence = 1
    )

    # EnergyPlus 9.0.1 ends each extensible equipment group at the heating
    # sequence; later IDDs add two optional sequential fraction schedules.
    if (use_sequential_fraction) {
        value$zone_equipment_1_sequential_cooling_fraction_schedule_name <-
            "DeST Ideal Loads Sequential Fraction"
        value$zone_equipment_1_sequential_heating_fraction_schedule_name <-
            "DeST Ideal Loads Sequential Fraction"
    }

    conv__spec_records(
        ep,
        "ZoneHVAC:EquipmentList",
        value,
        compile = compile
    )
}

# ZoneHVAC:EquipmentConnections closes the loop between a Zone, its equipment
# list, and the air nodes used by the IdealLoads system.
ideal_loads__equipment_connections <- function(ep, ideal, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (nrow(ideal) == 0L) {
        return(NULL)
    }

    conv__spec_records(
        ep,
        "ZoneHVAC:EquipmentConnections",
        list(
            zone_name = ideal$ROOM_NAME,
            zone_conditioning_equipment_list_name = ideal$ENERGYPLUS_EQUIPMENT_LIST_NAME,
            zone_air_inlet_node_or_nodelist_name = ideal$ZONE_SUPPLY_AIR_NODE_NAME,
            zone_air_exhaust_node_or_nodelist_name = ideal$ZONE_EXHAUST_AIR_NODE_NAME,
            zone_air_node_name = ideal$ZONE_AIR_NODE_NAME,
            zone_return_air_node_or_nodelist_name = ideal$ZONE_RETURN_AIR_NODE_NAME
        ),
        compile = compile
    )
}
