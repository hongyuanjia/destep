# Detect effective equipment moisture independently of its sensible power.
# Source validation remains in the converter; this only selects IDF syntax.
equipment__has_moisture <- function(dest) {
    internal_gains__has_moisture(dest, "T.E_MAX_HUM > 0 OR T.E_MIN_HUM > 0")
}

# ROOM.TYPE -> ROOM_TYPE_DATA equipment fields -> sensible and moisture sources.
equipment__convert <- function(dest, ep, emit_always_on = TRUE) {
    equipment <- internal_gains__query_family(
        dest,
        list(
            prefix = "E",
            suffix = "Equipment",
            label = "equipment",
            max_col = "E_MAXPOWER",
            min_col = "E_MINPOWER",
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
            extra_numeric = c("MAX_HUM", "MIN_HUM")
        )
    )
    if (is.null(equipment)) {
        return(NULL)
    }

    equipment__assert_moisture(equipment)
    watts_per_area_field <- conv__idd_field_name(ep, "ElectricEquipment", 6L)

    # DeST equipment gains also store MINPOWER/MAXPOWER. Use the same
    # minimum-plus-variable representation as people and lights.
    always_on <- DEST_INTERNAL_GAIN_ALWAYS_ON
    zone_field_name <- internal_gains__zone_field_name(
        ep,
        "ElectricEquipment"
    )
    built <- internal_gains__build_family_values(
        equipment,
        c("MIN_DESIGN_LEVEL", "MIN_WATTS_PER_AREA"),
        function(gain, i) {
            equipment__values(
                gain,
                i,
                watts_per_area_field,
                always_on,
                zone_field_name
            )
        }
    )

    parts <- list()
    if (emit_always_on && built$has_min) {
        parts$minimum_schedule <- internal_gains__always_on(
            dest,
            ep,
            always_on
        )
    }

    parts$equipment <- conv__add_objects(
        dest,
        ep,
        "ElectricEquipment",
        built$objects
    )
    parts$moisture <- equipment__moisture_objects(dest, ep, equipment)

    out <- conv__combine_outputs(parts, table = equipment)
    attr(out, "has_minimum") <- built$has_min
    out
}

# Moisture generation must define a finite, nonnegative minimum/maximum pair.
# Access NULL retains the established zero-source convention.
equipment__assert_moisture <- function(equipment) {
    internal_gains__assert_moisture_values(
        equipment$NAME,
        equipment$MAX_HUM,
        equipment$MIN_HUM,
        error_prefix = "Invalid ROOM_TYPE_DATA equipment moisture generation (require finite 0 <= MIN_HUM <= MAX_HUM)"
    )
    invisible(NULL)
}

# Equipment owns its kg/h source fields and validation. The target binding is
# shared with other prescribed mass sources without coupling their source data.
# Native source = MIN_HUM + (MAX_HUM - MIN_HUM) * E_SCHEDULE; multiply
# by room floor area only for E_PER_AREA = 1. Sensible watts stay independent.
equipment__moisture_objects <- function(dest, ep, equipment) {
    moisture__objects(
        dest,
        ep,
        equipment,
        EP_EMS_PREFIXES$moisture,
        "Equipment"
    )
}

# Split equipment power while retaining total or per-area source units.
equipment__values <- function(
    equipment,
    i,
    watts_per_area_field,
    always_on,
    zone_field_name = "Zone or ZoneList or Space or SpaceList Name"
) {
    if (equipment$METHOD[[i]] == "EquipmentLevel") {
        max_value <- equipment$DESIGN_LEVEL[[i]]
        min_value <- equipment$MIN_DESIGN_LEVEL[[i]]
        field <- "design_level"
    } else {
        max_value <- equipment$WATTS_PER_AREA[[i]]
        min_value <- equipment$MIN_WATTS_PER_AREA[[i]]
        field <- watts_per_area_field
    }

    value_factory <- function(gain, row, name, schedule) {
        equipment__value(
            gain,
            row,
            name,
            schedule,
            zone_field_name
        )
    }
    internal_gains__split_minimum(
        equipment,
        i,
        max_value,
        min_value,
        field,
        always_on,
        value_factory
    )
}

# Describe one sensible electric equipment object; moisture is separate.
equipment__value <- function(
    equipment,
    i,
    name,
    schedule,
    zone_field_name
) {
    value <- list(
        name = name,
        schedule_name = schedule,
        design_level_calculation_method = equipment$METHOD[[i]],
        design_level = NULL,
        watts_per_person = NULL,
        fraction_latent = 0,
        fraction_radiant = equipment$FRACTION_RADIANT[[i]],
        fraction_lost = 0,
        end_use_subcategory = "General"
    )
    value[[zone_field_name]] <- equipment$ROOM_NAME[[i]]
    value
}
