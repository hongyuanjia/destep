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
# minimum gain. Also attaches structured `people_records` and `ems_provenance`
# tables so downstream state controls and audits avoid scraping the IDF.
internal_gains__convert <- function(dest, ep, options = destep_opts()) {
    options <- conv__resolve_options(options)
    temperature_feedback <- identical(
        options$occupant_sensible,
        "temperature_feedback"
    )

    people <- internal_gains__convert_people(dest, ep, temperature_feedback)
    lights <- internal_gains__convert_lights(dest, ep)
    equipment <- internal_gains__convert_equipment(dest, ep)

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

    # Attach structured records for downstream state-control and EMS provenance
    # consumers while keeping emitted EnergyPlus objects unchanged.
    attr(out, "people_records") <- if (!is.null(people)) {
        attr(people, "people_records")
    } else {
        internal_gains__empty_people_records()
    }
    prov_list <- Filter(
        function(x) !is.null(x) && nrow(x) > 0L,
        list(
            if (!is.null(people)) attr(people, "ems_provenance"),
            if (!is.null(equipment)) attr(equipment, "ems_provenance")
        )
    )
    attr(out, "ems_provenance") <- if (length(prov_list) > 0L) {
        data.table::rbindlist(prov_list)
    } else {
        internal_gains__empty_ems_provenance()
    }
    out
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
# latent heat gains.
internal_gains__convert_people <- function(dest, ep, temperature_feedback) {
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

    data.table::set(
        people,
        NULL,
        "ACTIVITY_SCHEDULE_NAME",
        sprintf("People Sensible Heat %.17g W", people$ACTIVITY_LEVEL)
    )

    # Preserve first-appearance order explicitly regardless of collapse sort.
    activity <- collapse::funique(
        collapse::get_vars(
            people,
            c("ACTIVITY_SCHEDULE_NAME", "ACTIVITY_LEVEL")
        ),
        sort = FALSE
    )

    # In DeST, actual occupant count is min_val + sch_val * (max_val - min_val).
    # Represent a positive minimum with a constant minimum object plus a
    # scheduled (max - min) object referencing the shared always-on schedule.
    always_on <- DEST_INTERNAL_GAIN_ALWAYS_ON
    zone_field_name <- internal_gains__zone_field_name(ep, spec$idf_class)
    field_names <- internal_gains__people_field_names(ep)
    value_factory <- function(gain, row, name, schedule) {
        value <- list(
            name = name,
            number_of_people_schedule_name = schedule,
            number_of_people_calculation_method = gain$METHOD[[row]],
            fraction_radiant = gain$FRACTION_RADIANT[[row]],
            sensible_heat_fraction = gain$SENSIBLE_HEAT_FRACTION[[row]],
            activity_level_schedule_name = gain$ACTIVITY_SCHEDULE_NAME[[row]]
        )
        value[[zone_field_name]] <- gain$ROOM_NAME[[row]]
        for (field in field_names) {
            value[[field]] <- NULL
        }
        value
    }
    built <- internal_gains__build_family_values(
        people,
        c(spec$min_total_col, spec$min_area_col),
        function(gain, i) {
            internal_gains__family_row_values(
                gain,
                i,
                spec,
                field_names[["number"]],
                field_names[["per_area"]],
                always_on,
                value_factory
            )
        }
    )

    # EnergyPlus People activity levels use schedules, whereas DeST stores a
    # fixed sensible heat per person. Create one constant schedule per distinct
    # nominal activity level.
    parts <- list(
        activity = conv__add(
            dest,
            ep,
            # TODO: handle the case when a generated activity-level schedule
            #       name already exists in the converted model.
            "Schedule:Constant" := list(
                name = activity$ACTIVITY_SCHEDULE_NAME,
                schedule_type_limits_name = NULL,
                hourly_value = activity$ACTIVITY_LEVEL
            )
        )
    )

    parts$people <- conv__add_objects(dest, ep, "People", built$objects)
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
    data.table::set(
        parts$people$object,
        NULL,
        "comment",
        rep(list(people_comment), nrow(parts$people$object))
    )
    parts$moisture <- internal_gains__people_moisture(dest, ep, people)

    out <- conv__combine_outputs(parts, table = people)
    attr(out, "has_minimum") <- built$has_min
    attr(out, "people_records") <- internal_gains__people_records(
        people,
        built$by_room,
        built$objects,
        temperature_feedback
    )
    attr(out, "ems_provenance") <- attr(parts$moisture, "ems_provenance")
    out
}

# Convert ROOM_TYPE_DATA lighting fields into Lights objects plus signed
# OtherEquipment sensible corrections whenever L_HEAT_RATE differs from 1.
internal_gains__convert_lights <- function(dest, ep) {
    spec <- INTERNAL_GAINS_FAMILIES$lights
    lights <- internal_gains__query_family(dest, spec)
    if (is.null(lights)) {
        return(NULL)
    }

    watts_per_area_field <- conv__idd_field_name(ep, spec$idf_class, 6L)
    always_on <- DEST_INTERNAL_GAIN_ALWAYS_ON
    zone_field_name <- internal_gains__zone_field_name(ep, spec$idf_class)
    value_factory <- function(gain, row, name, schedule) {
        value <- list(
            name = name,
            schedule_name = schedule,
            design_level_calculation_method = gain$METHOD[[row]],
            lighting_level = NULL,
            watts_per_person = NULL,
            return_air_fraction = 0,
            fraction_radiant = gain$FRACTION_RADIANT[[row]],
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
        value[[zone_field_name]] <- gain$ROOM_NAME[[row]]
        value
    }

    # Retain each room's minimum/variable pair for its heat-ratio correction;
    # rebuilding those objects would repeat both validation and allocation.
    built <- internal_gains__build_family_values(
        lights,
        c(spec$min_total_col, spec$min_area_col),
        function(gain, i) {
            internal_gains__family_row_values(
                gain,
                i,
                spec,
                "lighting_level",
                watts_per_area_field,
                always_on,
                value_factory
            )
        }
    )

    parts <- list(
        lights = conv__add_objects(dest, ep, "Lights", built$objects)
    )

    # Native lighting heat equals scheduled electrical power times HEAT_RATE.
    # Keep Lights electricity unchanged and apply the thermal difference with
    # an unmetered source following the exact same minimum/variable schedules.
    # Leave the unity-ratio path free of the OtherEquipment IDD lookup while
    # still validating every ratio inside internal_gains__lights_ratio_values().
    correction_zone_field <- if (
        any(lights$HEAT_TO_ELECTRIC_RATIO != 1, na.rm = TRUE)
    ) {
        conv__idd_field_name(ep, "OtherEquipment", 3L)
    }
    heat_ratio_objects <- unlist(
        lapply(seq_len(nrow(lights)), function(i) {
            internal_gains__lights_ratio_values(
                lights,
                i,
                built$by_room[[i]],
                watts_per_area_field,
                correction_zone_field
            )
        }),
        recursive = FALSE
    )
    if (length(heat_ratio_objects)) {
        parts$heat_ratio <- conv__add_objects(
            dest,
            ep,
            "OtherEquipment",
            heat_ratio_objects
        )
    }

    out <- conv__combine_outputs(parts, table = lights)
    attr(out, "has_minimum") <- built$has_min
    out
}

# Convert ROOM_TYPE_DATA equipment fields into sensible ElectricEquipment
# objects and independent unmetered moisture companions.
internal_gains__convert_equipment <- function(dest, ep) {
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
    value_factory <- function(gain, row, name, schedule) {
        value <- list(
            name = name,
            schedule_name = schedule,
            design_level_calculation_method = gain$METHOD[[row]],
            design_level = NULL,
            watts_per_person = NULL,
            fraction_latent = 0,
            fraction_radiant = gain$FRACTION_RADIANT[[row]],
            fraction_lost = 0,
            end_use_subcategory = "General"
        )
        value[[zone_field_name]] <- gain$ROOM_NAME[[row]]
        value
    }

    built <- internal_gains__build_family_values(
        equipment,
        c(spec$min_total_col, spec$min_area_col),
        function(gain, i) {
            internal_gains__family_row_values(
                gain,
                i,
                spec,
                "design_level",
                watts_per_area_field,
                always_on,
                value_factory
            )
        }
    )

    parts <- list(
        equipment = conv__add_objects(
            dest,
            ep,
            "ElectricEquipment",
            built$objects
        ),
        # Native source = MIN_HUM + (MAX_HUM - MIN_HUM) * E_SCHEDULE; multiply
        # by room floor area only for E_PER_AREA = 1. Sensible watts stay
        # independent.
        moisture = moisture__objects(
            dest,
            ep,
            equipment,
            EP_EMS_PREFIXES$moisture,
            "Equipment"
        )
    )

    out <- conv__combine_outputs(parts, table = equipment)
    attr(out, "has_minimum") <- built$has_min
    attr(out, "ems_provenance") <- attr(parts$moisture, "ems_provenance")
    out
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
internal_gains__people_moisture <- function(dest, ep, people) {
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
        dest,
        ep,
        source,
        EP_EMS_PREFIXES$people_moisture,
        "People"
    )
}

# Build the structured per-object People metadata table exposed as
# attr(out, "people_records") for downstream state controls. Row order matches
# the emitted People IDF objects 1-to-1, including minimum companion objects.
internal_gains__people_records <- function(
    people,
    by_room,
    objects,
    temperature_feedback
) {
    n_total <- length(objects)
    if (n_total == 0L) {
        return(internal_gains__empty_people_records())
    }
    row_idx <- rep.int(seq_len(nrow(people)), lengths(by_room))
    data.table::data.table(
        zone_name = as.character(people$ROOM_NAME[row_idx]),
        people_name = vapply(objects, .subset2, character(1L), "name"),
        activity_schedule_name = as.character(
            people$ACTIVITY_SCHEDULE_NAME[row_idx]
        ),
        activity_level = as.numeric(people$ACTIVITY_LEVEL[row_idx]),
        sensible_heat_fraction = as.numeric(
            people$SENSIBLE_HEAT_FRACTION[row_idx]
        ),
        temperature_feedback = rep.int(isTRUE(temperature_feedback), n_total)
    )
}

# Typed empty schema for attr(out, "people_records") when no People are emitted.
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

# Typed empty schema for attr(out, "ems_provenance") when no moisture EMS is
# emitted by People or ElectricEquipment.
internal_gains__empty_ems_provenance <- function() {
    data.table::data.table(
        program = character(),
        purpose = character(),
        requirement = character(),
        zone_name = character(),
        object_name = character()
    )
}

# Correct only room sensible heat; OtherEquipment supports signed design
# levels, so a constant heat ratio needs no EMS or additional timestep delay.
internal_gains__lights_ratio_values <- function(
    lights,
    i,
    source,
    watts_per_area_field,
    zone_field
) {
    ratio <- lights$HEAT_TO_ELECTRIC_RATIO[[i]]
    if (!is.finite(ratio) || ratio < 0) {
        stop(
            sprintf(
                "Lighting heat-to-electricity ratio for '%s' must be finite and non-negative.",
                lights$NAME[[i]]
            ),
            call. = FALSE
        )
    }
    if (ratio == 1) {
        return(list())
    }
    if (!length(source)) {
        return(list())
    }
    # Both minimum and variable objects share the source basis and room area.
    per_area <- lights$METHOD[[i]] == "Watts/Area"
    area <- if (per_area) lights$ROOM_AREA[[i]] else 1
    if (!is.finite(area) || area <= 0) {
        stop(
            sprintf(
                "Lighting heat correction for '%s' requires a positive finite room area.",
                lights$NAME[[i]]
            ),
            call. = FALSE
        )
    }
    lapply(source, function(light) {
        value <- list(
            name = paste(light$name, "Heat Ratio Correction"),
            fuel_type = "None",
            schedule_name = light$schedule_name,
            design_level_calculation_method = "EquipmentLevel",
            fraction_latent = 0,
            fraction_radiant = light$fraction_radiant,
            fraction_lost = 0,
            end_use_subcategory = "DeST Lighting Heat Ratio"
        )
        value[[zone_field]] <- lights$ROOM_NAME[[i]]
        # Sum of the Lights source and this correction is ratio * P, with
        # convective/radiant shares retained and zero change to electric power.
        # EnergyPlus accepts negative total design power, but rejects a
        # negative per-area input despite the IDD's general signed-input note.
        # ROOM.AREA is also copied without rounding to the EnergyPlus Zone.
        watts <- if (per_area) {
            light[[watts_per_area_field]] * area
        } else {
            light$lighting_level
        }
        value$design_level <- (ratio - 1) * watts
        value
    })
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

# Select total vs per-area source bounds and EnergyPlus target field for one
# family row, then split into scheduled variable and constant minimum objects.
internal_gains__family_row_values <- function(
    gain,
    i,
    spec,
    total_field,
    area_field,
    always_on,
    value_factory
) {
    if (gain$METHOD[[i]] == spec$total_method) {
        max_value <- gain[[spec$total_col]][[i]]
        min_value <- gain[[spec$min_total_col]][[i]]
        field <- total_field
    } else {
        max_value <- gain[[spec$area_col]][[i]]
        min_value <- gain[[spec$min_area_col]][[i]]
        field <- area_field
    }
    internal_gains__split_minimum(
        gain,
        i,
        max_value,
        min_value,
        field,
        always_on,
        value_factory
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
