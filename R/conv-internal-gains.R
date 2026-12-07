# Declarative specification of the three ROOM_TYPE_DATA internal-gain families.
# Keeping SQL column mappings, EnergyPlus calculation methods, sensible-factor
# columns, and moisture-presence predicates in one table eliminates per-family
# cross-file indirection and keeps schema knowledge localized to this module.
INTERNAL_GAINS_FAMILIES <- list(
    people = list(
        key = "PEOPLE",
        prefix = "O",
        suffix = "People",
        label = "occupant",
        idf_class = "People",
        max_col = "O_MAXNUMBER",
        min_col = "O_MINNUMBER",
        sensible_factor_col = "O_HEAT_PER_PERSON",
        total_method = "People",
        per_area_method = "People/Area",
        total_col = "NUMBER_OF_PEOPLE",
        area_col = "PEOPLE_PER_AREA",
        min_total_col = "MIN_NUMBER_OF_PEOPLE",
        min_area_col = "MIN_PEOPLE_PER_AREA",
        active_extra = NULL,
        extra_select = c(
            "T.O_HEAT_PER_PERSON AS ACTIVITY_LEVEL",
            "T.O_DAMP_PER_PERSON AS MOISTURE_GRAMS_PER_HOUR",
            "1.0 AS SENSIBLE_HEAT_FRACTION"
        ),
        extra_numeric = c(
            "ACTIVITY_LEVEL",
            "MOISTURE_GRAMS_PER_HOUR",
            "SENSIBLE_HEAT_FRACTION"
        ),
        moisture_fields = c(
            "O_MAXNUMBER",
            "O_MINNUMBER",
            "O_DAMP_PER_PERSON"
        ),
        moisture_where = "(T.O_MAXNUMBER > 0 OR T.O_MINNUMBER > 0) AND T.O_DAMP_PER_PERSON > 0"
    ),
    lights = list(
        key = "LIGHTS",
        prefix = "L",
        suffix = "Lights",
        label = "lighting",
        idf_class = "Lights",
        max_col = "L_MAXPOWER",
        min_col = "L_MINPOWER",
        sensible_factor_col = "L_HEAT_RATE",
        total_method = "LightingLevel",
        per_area_method = "Watts/Area",
        total_col = "LIGHTING_LEVEL",
        area_col = "WATTS_PER_AREA",
        min_total_col = "MIN_LIGHTING_LEVEL",
        min_area_col = "MIN_WATTS_PER_AREA",
        active_extra = NULL,
        extra_select = c(
            "R.AREA AS ROOM_AREA",
            "T.L_HEAT_RATE AS HEAT_TO_ELECTRIC_RATIO"
        ),
        extra_numeric = c("ROOM_AREA", "HEAT_TO_ELECTRIC_RATIO"),
        moisture_fields = NULL,
        moisture_where = NULL
    ),
    equipment = list(
        key = "EQUIPMENT",
        prefix = "E",
        suffix = "Equipment",
        label = "equipment",
        idf_class = "ElectricEquipment",
        max_col = "E_MAXPOWER",
        min_col = "E_MINPOWER",
        sensible_factor_col = "",
        total_method = "EquipmentLevel",
        per_area_method = "Watts/Area",
        total_col = "DESIGN_LEVEL",
        area_col = "WATTS_PER_AREA",
        min_total_col = "MIN_DESIGN_LEVEL",
        min_area_col = "MIN_WATTS_PER_AREA",
        active_extra = "T.E_MAX_HUM != 0 OR T.E_MIN_HUM != 0",
        extra_select = c(
            "T.E_MAX_HUM AS MAX_HUM",
            "T.E_MIN_HUM AS MIN_HUM"
        ),
        extra_numeric = c("MAX_HUM", "MIN_HUM"),
        moisture_fields = c("E_MAX_HUM", "E_MIN_HUM"),
        moisture_where = "T.E_MAX_HUM > 0 OR T.E_MIN_HUM > 0"
    )
)

# Convert all ROOM_TYPE_DATA internal gains (People, Lights, ElectricEquipment),
# lighting heat-ratio corrections, prescribed moisture companions, and the
# single shared constant-1 minimum schedule when any family defines a positive
# minimum gain. Returns an explicit conv__result() bundling expanded objects,
# structured `table` and `people_records` facts, and `ems_provenance` audit so
# downstream state controls and audits avoid scraping the IDF.
internal_gains__convert <- function(
    dest,
    ep,
    options = destep_opts(),
    compile = TRUE
) {
    options <- conv__resolve_options(options)
    checkmate::assert_flag(compile)
    temperature_feedback <- identical(
        options$occupant_sensible,
        "temperature_feedback"
    )

    people <- internal_gains__convert_people(
        dest,
        ep,
        temperature_feedback,
        compile = FALSE
    )
    lights <- internal_gains__convert_lights(dest, ep, compile = FALSE)
    equipment <- internal_gains__convert_equipment(dest, ep, compile = FALSE)

    families <- Filter(
        Negate(is.null),
        list(
            PEOPLE = people,
            LIGHTS = lights,
            EQUIPMENT = equipment
        )
    )
    if (length(families) == 0L) {
        return(NULL)
    }

    has_min <- any(vapply(
        families,
        function(item) isTRUE(item$facts$has_minimum),
        logical(1L)
    ))
    record_list <- if (has_min) {
        c(
            list(
                MINIMUM_SCHEDULE = internal_gains__always_on(
                    ep,
                    compile = FALSE
                )
            ),
            lapply(families, .subset2, "records")
        )
    } else {
        lapply(families, .subset2, "records")
    }
    if (length(conv__flatten_record_entries(record_list)) == 0L) {
        return(NULL)
    }

    internal_gains__warn_surface_distribution(dest)

    # All three object families are projections of the same room-type record.
    source_table <- data.table::rbindlist(
        lapply(families, function(item) item$facts$table),
        fill = TRUE
    )
    data.table::set(source_table, NULL, "SOURCE_TABLE", "ROOM_TYPE_DATA")

    people_records <- if (!is.null(people)) {
        people$facts$people_records
    } else {
        internal_gains__empty_people_records()
    }
    ems_provenance <- ems__combine_provenance(
        if (!is.null(people)) people$audit$ems_provenance,
        if (!is.null(equipment)) equipment$audit$ems_provenance
    )
    schedule_ids <- schedule_store__clean_ids(
        lapply(families, function(item) item$facts$schedule_ids)
    )
    facts <- list(
        table = source_table,
        people_records = people_records,
        schedule_ids = schedule_ids
    )
    audit <- list(
        ems_provenance = ems_provenance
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

# Detect whether any room-referenced ROOM_TYPE_DATA record defines a nonzero
# moisture source before selecting EnergyPlus generation syntax. When `family`
# is NULL, returns TRUE if either people or equipment has nonzero moisture;
# otherwise checks only the requested family subset ("people", "equipment").
internal_gains__has_moisture <- function(dest, family = NULL) {
    if (!internal_gains__has_room_type_data(dest)) {
        return(FALSE)
    }

    moisture_specs <- INTERNAL_GAINS_FAMILIES[c("people", "equipment")]
    selected <- if (is.null(family)) {
        names(moisture_specs)
    } else {
        checkmate::assert_subset(
            family,
            names(moisture_specs),
            empty.ok = FALSE
        )
        unique(family)
    }

    clauses <- character(length(selected))
    for (i in seq_along(selected)) {
        spec <- moisture_specs[[selected[[i]]]]
        if (db_has_fields(dest, "ROOM_TYPE_DATA", spec$moisture_fields)) {
            clauses[[i]] <- paste0("(", spec$moisture_where, ")")
        }
    }
    clauses <- clauses[nzchar(clauses)]
    if (length(clauses) == 0L) {
        return(FALSE)
    }

    nrow(DBI::dbGetQuery(
        dest,
        paste(
            "SELECT 1 FROM ROOM R JOIN ROOM_TYPE_DATA T ON R.TYPE=T.ID",
            "WHERE",
            paste(clauses, collapse = " OR "),
            "LIMIT 1"
        )
    )) >
        0L
}

# Internal gains used by Calload exist only when rooms can select a room-type
# template; per-room drawing objects are not the authoritative numeric source.
internal_gains__has_room_type_data <- function(dest) {
    db_has_rows(dest, "ROOM") && db_has_rows(dest, "ROOM_TYPE_DATA")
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
    branches <- character(length(INTERNAL_GAINS_FAMILIES))
    for (i in seq_along(INTERNAL_GAINS_FAMILIES)) {
        spec <- INTERNAL_GAINS_FAMILIES[[i]]
        dist_col <- paste0(spec$prefix, "_DIST_MODE")
        fields <- c(dist_col, spec$min_col, spec$max_col)
        factor <- spec$sensible_factor_col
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
            spec$prefix,
            dist_col,
            spec$min_col,
            spec$max_col,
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

# Convert ROOM_TYPE_DATA occupant fields into People, constant activity
# schedules, and unmetered moisture companions. Outdoor air is owned separately
# by outdoor_air__convert() so People stays focused on internal sensible and
# latent heat gains. When temperature_feedback is enabled, bind per-(zone, level)
# feedback activity schedule names upfront so state controls never patch People
# after commit.
internal_gains__convert_people <- function(
    dest,
    ep,
    temperature_feedback,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    spec <- INTERNAL_GAINS_FAMILIES$people
    # O_DAMP_PER_PERSON is g/h/person in the serialized native inputs, despite
    # old Access comments saying kg/h. It is a nominal input: native bshell's
    # --const_occupant preserves it, while default occupant moisture varies
    # with temperature. Convert the nominal source without that algorithm.
    # A fixed 2500 kJ/kg conversion changes the effective water source in E+.
    people <- internal_gains__query_family(dest, spec)
    if (is.null(people)) {
        return(NULL)
    }

    always_on <- DEST_INTERNAL_GAIN_ALWAYS_ON
    expanded <- internal_gains__expand_rows(people, spec, always_on)
    # Group by calculation method so each homogeneous batch emits in a single
    # vectorized conv__spec_records() pass without NA-padded numeric columns.
    total_idx <- collapse::whichv(expanded$is_total, TRUE)
    area_idx <- collapse::whichv(expanded$is_total, FALSE)
    emit_order <- c(total_idx, area_idx)
    src_idx <- expanded$src_idx[emit_order]
    slot_names <- expanded$name[emit_order]
    slot_sched <- expanded$schedule[emit_order]
    slot_rooms <- people$ROOM_NAME[src_idx]
    slot_methods <- people$METHOD[src_idx]
    slot_radiant <- people$FRACTION_RADIANT[src_idx]
    slot_sensible <- people$SENSIBLE_HEAT_FRACTION[src_idx]
    slot_activity <- people$ACTIVITY_LEVEL[src_idx]
    slot_design <- expanded$design_val[emit_order]

    if (isTRUE(temperature_feedback)) {
        fb_key <- paste(
            slot_rooms,
            format(slot_activity, digits = 17),
            sep = "\r"
        )
        fb_group <- collapse::fmatch(fb_key, collapse::funique(fb_key))
        slot_activity_sched <- paste0(
            EP_EMS_PREFIXES$people_feedback,
            fb_group,
            "_Activity"
        )
        # Map room-level table to its assigned feedback schedule name.
        first_room_slot <- collapse::fmatch(seq_len(nrow(people)), src_idx)
        data.table::set(
            people,
            NULL,
            "ACTIVITY_SCHEDULE_NAME",
            slot_activity_sched[first_room_slot]
        )
    } else {
        data.table::set(
            people,
            NULL,
            "ACTIVITY_SCHEDULE_NAME",
            sprintf("People Sensible Heat %.17g W", people$ACTIVITY_LEVEL)
        )
        slot_activity_sched <- people$ACTIVITY_SCHEDULE_NAME[src_idx]
    }

    # Emit the final sensible-representation comment directly so downstream
    # state controls never scrape or rewrite People comments after commit.
    people_comment <- if (isTRUE(temperature_feedback)) {
        c(
            "People carries source sensible heat only; its activity is not a comfort-model metabolic input.",
            "Nominal O_DAMP_PER_PERSON is represented by the separate unmetered People Moisture source.",
            "Moisture follows the prescribed input (--const_occupant behavior); DeST's default temperature-dependent occupant moisture is not reproduced.",
            "Standalone EMS sensible feedback uses own previous-hour endpoint approximation; moisture remains nominal."
        )
    } else {
        c(
            "People sensible heat and moisture preserve nominal source inputs; DeST occupant temperature feedback is not reproduced.",
            "People carries source sensible heat only; its activity is not a comfort-model metabolic input.",
            "Nominal O_DAMP_PER_PERSON is represented by the separate unmetered People Moisture source.",
            "Moisture follows the prescribed input (--const_occupant behavior); DeST's default temperature-dependent occupant moisture is not reproduced."
        )
    }

    zone_field_name <- internal_gains__zone_field_name(ep, spec$idf_class)
    field_names <- internal_gains__people_field_names(ep)
    build_people_batch <- function(pos, use_total) {
        fields <- list(
            name = slot_names[pos],
            number_of_people_schedule_name = slot_sched[pos],
            number_of_people_calculation_method = slot_methods[pos],
            fraction_radiant = slot_radiant[pos],
            sensible_heat_fraction = slot_sensible[pos],
            activity_level_schedule_name = slot_activity_sched[pos]
        )
        fields[[zone_field_name]] <- slot_rooms[pos]
        fields[[field_names[["number"]]]] <- if (use_total) {
            slot_design[pos]
        } else {
            NULL
        }
        fields[[field_names[["per_area"]]]] <- if (use_total) {
            NULL
        } else {
            slot_design[pos]
        }
        fields[[field_names[["area_per_person"]]]] <- NULL
        conv__spec_records(
            ep,
            "People",
            fields,
            comments = rep(list(people_comment), length(pos))
        )
    }

    n_total <- length(total_idx)
    n_area <- length(area_idx)
    people_parts <- list(
        if (n_total > 0L) build_people_batch(seq_len(n_total), TRUE),
        if (n_area > 0L) {
            build_people_batch(
                seq.int(n_total + 1L, length.out = n_area),
                FALSE
            )
        }
    )

    # EnergyPlus People activity levels use schedules, whereas DeST stores a
    # fixed sensible heat per person. Create one constant schedule per distinct
    # nominal activity level when temperature feedback is not active; when
    # temperature feedback is enabled, state_controls__people() emits the
    # actuated per-(zone, level) Schedule:Constant objects directly.
    parts <- list()
    if (!isTRUE(temperature_feedback)) {
        # Preserve first-appearance order explicitly regardless of collapse sort.
        activity <- collapse::funique(
            collapse::get_vars(
                people,
                c("ACTIVITY_SCHEDULE_NAME", "ACTIVITY_LEVEL")
            ),
            sort = FALSE
        )
        parts$activity <- conv__spec_records(
            ep,
            # TODO: handle the case when a generated activity-level schedule
            #       name already exists in the converted model.
            "Schedule:Constant",
            list(
                name = activity$ACTIVITY_SCHEDULE_NAME,
                schedule_type_limits_name = NULL,
                hourly_value = activity$ACTIVITY_LEVEL
            )
        )
    }
    parts$people <- people_parts
    moisture_res <- internal_gains__people_moisture(
        ep,
        people,
        compile = FALSE
    )
    parts$moisture <- if (!is.null(moisture_res)) moisture_res$records

    people_records <- if (length(slot_names) == 0L) {
        internal_gains__empty_people_records()
    } else {
        data.table::data.table(
            zone_name = as.character(slot_rooms),
            people_name = as.character(slot_names),
            activity_schedule_name = as.character(slot_activity_sched),
            activity_level = as.numeric(slot_activity),
            sensible_heat_fraction = as.numeric(slot_sensible),
            temperature_feedback = rep.int(
                isTRUE(temperature_feedback),
                length(slot_names)
            )
        )
    }

    # Include schedules referenced by variable People slots as well as by
    # prescribed occupant moisture EMS sensors (which remain active even for
    # minimum-only occupancy when O_DAMP_PER_PERSON > 0).
    damp <- collapse::copyv(
        as.numeric(people$MOISTURE_GRAMS_PER_HOUR),
        NA_real_,
        0
    )
    max_people <- data.table::fifelse(
        people$CALCULATION_BASIS == 1L,
        people$PEOPLE_PER_AREA,
        people$NUMBER_OF_PEOPLE
    )
    schedule_ids <- schedule_store__clean_ids(
        people$SCHEDULE_ID[
            expanded$uses_source_schedule | (max_people * damp > 0)
        ]
    )
    facts <- list(
        table = people,
        has_minimum = expanded$has_min,
        people_records = people_records,
        schedule_ids = schedule_ids
    )
    audit <- list(
        ems_provenance = if (!is.null(moisture_res)) {
            moisture_res$audit$ems_provenance
        }
    )

    if (!compile) {
        return(conv__result(
            records = parts,
            facts = facts,
            audit = audit
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, parts),
        facts = facts,
        audit = audit
    )
}

# Convert ROOM_TYPE_DATA lighting fields into Lights objects plus signed
# OtherEquipment sensible corrections whenever L_HEAT_RATE differs from 1.
internal_gains__convert_lights <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    spec <- INTERNAL_GAINS_FAMILIES$lights
    lights <- internal_gains__query_family(dest, spec)
    if (is.null(lights)) {
        return(NULL)
    }

    watts_per_area_field <- conv__idd_field_name(ep, spec$idf_class, 6L)
    always_on <- DEST_INTERNAL_GAIN_ALWAYS_ON
    zone_field_name <- internal_gains__zone_field_name(ep, spec$idf_class)
    expanded <- internal_gains__expand_rows(lights, spec, always_on)

    total_idx <- collapse::whichv(expanded$is_total, TRUE)
    area_idx <- collapse::whichv(expanded$is_total, FALSE)
    build_lights_batch <- function(pos, use_total) {
        src <- expanded$src_idx[pos]
        fields <- list(
            name = expanded$name[pos],
            schedule_name = expanded$schedule[pos],
            design_level_calculation_method = lights$METHOD[src],
            lighting_level = if (use_total) expanded$design_val[pos] else NULL,
            watts_per_person = NULL,
            return_air_fraction = 0,
            fraction_radiant = lights$FRACTION_RADIANT[src],
            # DeST DIST_MODE already allocates the thermal lighting gain between
            # zone air and surfaces. A separate visible fraction would divert
            # heat into EnergyPlus' optical path and can lose it on
            # zero-absorptance surfaces, which is not part of DeST's definition.
            fraction_visible = 0,
            # DeST L_HEAT_RATE is a heat-to-electricity ratio. It does not
            # describe the fraction eligible for EnergyPlus daylighting control.
            fraction_replaceable = 0,
            end_use_subcategory = "General"
        )
        fields[[zone_field_name]] <- lights$ROOM_NAME[src]
        fields[[watts_per_area_field]] <- if (use_total) {
            NULL
        } else {
            expanded$design_val[pos]
        }
        conv__spec_records(ep, "Lights", fields)
    }

    lights_parts <- list(
        if (length(total_idx) > 0L) build_lights_batch(total_idx, TRUE),
        if (length(area_idx) > 0L) build_lights_batch(area_idx, FALSE)
    )

    parts <- list(
        lights = lights_parts,
        heat_ratio = internal_gains__lights_ratio_objects(
            ep,
            lights,
            expanded,
            compile = FALSE
        )
    )

    schedule_ids <- schedule_store__clean_ids(
        lights$SCHEDULE_ID[expanded$uses_source_schedule]
    )
    facts <- list(
        table = lights,
        has_minimum = expanded$has_min,
        schedule_ids = schedule_ids
    )
    if (!compile) {
        return(conv__result(
            records = parts,
            facts = facts
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, parts),
        facts = facts
    )
}

# Convert ROOM_TYPE_DATA equipment fields into sensible ElectricEquipment
# objects and independent unmetered moisture companions.
internal_gains__convert_equipment <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    spec <- INTERNAL_GAINS_FAMILIES$equipment
    equipment <- internal_gains__query_family(dest, spec)
    if (is.null(equipment)) {
        return(NULL)
    }

    # Validate moisture bounds before constructing target objects so invalid
    # humidity ranges fail with an actionable equipment diagnostic.
    internal_gains__assert_moisture_values(
        equipment$NAME,
        equipment$MAX_HUM,
        equipment$MIN_HUM,
        error_prefix = "Invalid ROOM_TYPE_DATA equipment moisture generation (require finite 0 <= MIN_HUM <= MAX_HUM)"
    )

    watts_per_area_field <- conv__idd_field_name(ep, spec$idf_class, 6L)
    always_on <- DEST_INTERNAL_GAIN_ALWAYS_ON
    zone_field_name <- internal_gains__zone_field_name(ep, spec$idf_class)
    expanded <- internal_gains__expand_rows(equipment, spec, always_on)

    total_idx <- collapse::whichv(expanded$is_total, TRUE)
    area_idx <- collapse::whichv(expanded$is_total, FALSE)
    build_equipment_batch <- function(pos, use_total) {
        src <- expanded$src_idx[pos]
        fields <- list(
            name = expanded$name[pos],
            schedule_name = expanded$schedule[pos],
            design_level_calculation_method = equipment$METHOD[src],
            design_level = if (use_total) expanded$design_val[pos] else NULL,
            watts_per_person = NULL,
            fraction_latent = 0,
            fraction_radiant = equipment$FRACTION_RADIANT[src],
            fraction_lost = 0,
            end_use_subcategory = "General"
        )
        fields[[zone_field_name]] <- equipment$ROOM_NAME[src]
        fields[[watts_per_area_field]] <- if (use_total) {
            NULL
        } else {
            expanded$design_val[pos]
        }
        conv__spec_records(ep, "ElectricEquipment", fields)
    }

    equip_parts <- list(
        if (length(total_idx) > 0L) build_equipment_batch(total_idx, TRUE),
        if (length(area_idx) > 0L) build_equipment_batch(area_idx, FALSE)
    )

    # Native source = MIN_HUM + (MAX_HUM - MIN_HUM) * E_SCHEDULE; multiply
    # by room floor area only for E_PER_AREA = 1. Sensible watts stay
    # independent.
    moisture_res <- moisture__objects(
        ep,
        equipment,
        EP_EMS_PREFIXES$moisture,
        "Equipment",
        compile = FALSE
    )
    parts <- list(
        equipment = equip_parts,
        moisture = if (!is.null(moisture_res)) moisture_res$records
    )

    # Include schedules referenced by variable ElectricEquipment slots as well
    # as equipment moisture EMS sensors (active whenever MAX_HUM > 0).
    max_hum <- collapse::copyv(as.numeric(equipment$MAX_HUM), NA_real_, 0)
    schedule_ids <- schedule_store__clean_ids(
        equipment$SCHEDULE_ID[
            expanded$uses_source_schedule | (max_hum > 0)
        ]
    )
    facts <- list(
        table = equipment,
        has_minimum = expanded$has_min,
        schedule_ids = schedule_ids
    )
    audit <- list(
        ems_provenance = if (!is.null(moisture_res)) {
            moisture_res$audit$ems_provenance
        }
    )
    if (!compile) {
        return(conv__result(
            records = parts,
            facts = facts,
            audit = audit
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, parts),
        facts = facts,
        audit = audit
    )
}

# Resolve the version-specific People design-level fields from the target IDD.
internal_gains__people_field_names <- function(ep) {
    stats::setNames(
        conv__idd_field_names(ep, "People", 5:7),
        c("number", "per_area", "area_per_person")
    )
}

# Convert nominal g/h/person and min/max occupant counts to kg/h or kg/h/m2.
# People carries sensible heat only; the unmetered latent companion therefore
# preserves prescribed water input without a second sensible or electric source.
# This is not a reproduction of DeST's temperature-dependent occupant model.
internal_gains__people_moisture <- function(ep, people, compile = TRUE) {
    checkmate::assert_flag(compile)
    damp <- internal_gains__assert_moisture_values(
        people$NAME,
        people$MOISTURE_GRAMS_PER_HOUR,
        error_prefix = "Invalid O_DAMP_PER_PERSON (require finite nonnegative g/h/person)"
    )
    per_area <- people$CALCULATION_BASIS == 1L
    maximum <- data.table::fifelse(
        per_area,
        people$PEOPLE_PER_AREA,
        people$NUMBER_OF_PEOPLE
    )
    minimum <- data.table::fifelse(
        per_area,
        people$MIN_PEOPLE_PER_AREA,
        people$MIN_NUMBER_OF_PEOPLE
    )
    source <- data.table::data.table(
        NAME = people$NAME,
        ROOM_NAME = people$ROOM_NAME,
        SCHEDULE_NAME = people$SCHEDULE_NAME,
        CALCULATION_BASIS = people$CALCULATION_BASIS,
        METHOD = data.table::fifelse(per_area, "Watts/Area", "EquipmentLevel"),
        MAX_HUM = maximum * damp / 1000,
        MIN_HUM = minimum * damp / 1000
    )
    moisture__objects(
        ep,
        source,
        EP_EMS_PREFIXES$people_moisture,
        "People",
        compile = compile
    )
}

# Typed empty schema for people_records facts when no People are emitted.
internal_gains__empty_people_records <- function() {
    data.table::data.table(
        zone_name = character(),
        people_name = character(),
        activity_schedule_name = character(),
        activity_level = numeric(),
        sensible_heat_fraction = numeric(),
        temperature_feedback = logical()
    )
}

# Correct only room sensible heat; OtherEquipment supports signed design
# levels, so a constant heat ratio needs no EMS or additional timestep delay.
# Native lighting heat equals scheduled electrical power times HEAT_RATE; keep
# Lights electricity unchanged and emit all non-unity corrections in a single
# vectorized conv__spec_records("OtherEquipment", ...) pass.
internal_gains__lights_ratio_objects <- function(
    ep,
    lights,
    expanded,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    ratios <- lights$HEAT_TO_ELECTRIC_RATIO
    bad_ratio <- which(!is.finite(ratios) | ratios < 0)
    if (length(bad_ratio) > 0L) {
        stop(
            sprintf(
                "Lighting heat-to-electricity ratio for '%s' must be finite and non-negative.",
                lights$NAME[[bad_ratio[[1L]]]]
            ),
            call. = FALSE
        )
    }

    slot_ratios <- ratios[expanded$src_idx]
    corr_pos <- which(slot_ratios != 1)
    if (length(corr_pos) == 0L) {
        return(NULL)
    }

    src <- expanded$src_idx[corr_pos]
    per_area <- !expanded$is_total[corr_pos]
    areas <- data.table::fifelse(per_area, lights$ROOM_AREA[src], 1)
    bad_area <- which(!is.finite(areas) | areas <= 0)
    if (length(bad_area) > 0L) {
        stop(
            sprintf(
                "Lighting heat correction for '%s' requires a positive finite room area.",
                lights$NAME[[src[[bad_area[[1L]]]]]]
            ),
            call. = FALSE
        )
    }

    # Sum of the Lights source and this correction is ratio * P, with
    # convective/radiant shares retained and zero change to electric power.
    # EnergyPlus accepts negative total design power, but rejects a negative
    # per-area input despite the IDD's general signed-input note. ROOM.AREA is
    # also copied without rounding to the EnergyPlus Zone.
    watts <- data.table::fifelse(
        per_area,
        expanded$design_val[corr_pos] * areas,
        expanded$design_val[corr_pos]
    )
    zone_field <- conv__idd_field_name(ep, "OtherEquipment", 3L)
    fields <- list(
        name = paste(expanded$name[corr_pos], "Heat Ratio Correction"),
        fuel_type = "None",
        schedule_name = expanded$schedule[corr_pos],
        design_level_calculation_method = "EquipmentLevel",
        design_level = (slot_ratios[corr_pos] - 1) * watts,
        fraction_latent = 0,
        fraction_radiant = lights$FRACTION_RADIANT[src],
        fraction_lost = 0,
        end_use_subcategory = "DeST Lighting Heat Ratio"
    )
    fields[[zone_field]] <- lights$ROOM_NAME[src]
    conv__spec_records(ep, "OtherEquipment", fields, compile = compile)
}

# Query, validate references, filter active rows, and coerce numeric columns for
# one ROOM_TYPE_DATA internal-gain family (occupants, lighting, or equipment).
# Reduced schemas that omit a family's min/max columns are skipped cleanly.
internal_gains__query_family <- function(dest, spec) {
    if (
        !internal_gains__has_room_type_data(dest) ||
            !db_has_fields(
                dest,
                "ROOM_TYPE_DATA",
                c(spec$max_col, spec$min_col)
            )
    ) {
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
            "LEFT JOIN DIST_MODE DM ON T.%s_DIST_MODE = DM.DIST_MODE_ID",
            "ORDER BY R.ID"
        ),
        paste(select_cols, collapse = ", "),
        spec$prefix
    )

    gain <- data.table::setDT(DBI::dbGetQuery(dest, sql))
    # Resolve schedule names from the cached SCHEDULE_YEAR index instead of
    # re-joining SCHEDULE_YEAR across all three internal-gain families.
    sched_index <- schedule_store__index(dest)
    data.table::set(
        gain,
        NULL,
        "SCHEDULE_NAME",
        sched_index$NAME[collapse::fmatch(
            gain$SCHEDULE_ID,
            sched_index$SCHEDULE_ID
        )]
    )
    internal_gains__assert_references(gain, spec$label)
    active_rows <- collapse::whichv(gain$ACTIVE, 1L)
    if (length(active_rows) == 0L) {
        return(NULL)
    }
    gain <- gain[active_rows]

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

# Vectorized validation and expansion of DeST internal-gain rows into scheduled
# (max - min) and optional always-on minimum slots, preserving exact room order.
internal_gains__expand_rows <- function(gain, spec, always_on) {
    is_total <- gain$METHOD == spec$total_method
    max_val <- data.table::fifelse(
        is_total,
        gain[[spec$total_col]],
        gain[[spec$area_col]]
    )
    min_val <- data.table::fifelse(
        is_total,
        gain[[spec$min_total_col]],
        gain[[spec$min_area_col]]
    )
    # Preserve the established zero convention for absent optional minima while
    # keeping IEEE NaN rejected by the finite check below.
    min_val[is.na(min_val) & !is.nan(min_val)] <- 0

    bad <- which(
        !is.finite(max_val) |
            !is.finite(min_val) |
            min_val < 0 |
            max_val < 0 |
            min_val > max_val
    )
    if (length(bad) > 0L) {
        i <- bad[[1L]]
        name <- gain$NAME[[i]]
        if (!is.finite(max_val[[i]]) || !is.finite(min_val[[i]])) {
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
        if (min_val[[i]] < 0 || max_val[[i]] < 0) {
            stop(
                sprintf(
                    "Internal gain '%s' requires nonnegative minimum and maximum values.",
                    name
                ),
                call. = FALSE
            )
        }
        stop(
            sprintf(
                "Internal gain '%s' minimum (%s) exceeds maximum (%s).",
                name,
                min_val[[i]],
                max_val[[i]]
            ),
            call. = FALSE
        )
    }

    var_val <- max_val - min_val
    emit_var <- var_val > 0 | min_val <= 0
    emit_min <- min_val > 0
    n_per_row <- as.integer(emit_var) + as.integer(emit_min)
    src_idx <- rep.int(seq_len(nrow(gain)), n_per_row)
    is_second <- sequence(n_per_row) == 2L
    is_min_slot <- emit_min[src_idx] & (!emit_var[src_idx] | is_second)

    list(
        has_min = any(emit_min),
        uses_source_schedule = emit_var,
        src_idx = src_idx,
        is_total = is_total[src_idx],
        name = data.table::fifelse(
            is_min_slot,
            paste(gain$NAME[src_idx], "Minimum"),
            gain$NAME[src_idx]
        ),
        schedule = data.table::fifelse(
            is_min_slot,
            always_on,
            gain$SCHEDULE_NAME[src_idx]
        ),
        design_val = data.table::fifelse(
            is_min_slot,
            min_val[src_idx],
            var_val[src_idx]
        )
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

# Resolve the version-specific zone-reference label shared by internal-gain
# objects from field 2 of the selected target IDD class.
internal_gains__zone_field_name <- function(ep, class) {
    conv__idd_field_name(ep, class, 2L)
}

# Create the constant-1 schedule shared by minimum gain components.
internal_gains__always_on <- function(
    ep,
    name = DEST_INTERNAL_GAIN_ALWAYS_ON,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    conv__spec_records(
        ep,
        "Schedule:Constant",
        list(
            name = name,
            schedule_type_limits_name = NULL,
            hourly_value = 1
        ),
        compile = compile
    )
}
