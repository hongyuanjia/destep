# ROOM.TYPE -> ROOM_TYPE_DATA minimum fresh-air requirement ->
# DesignSpecification:OutdoorAir. DeST stores the requirement as m3/h per
# person; EnergyPlus expects m3/s per person for the Flow/Person method, so
# values are converted once here and reused by IdealLoads.
outdoor_air__convert <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    outdoor_air <- outdoor_air__occupant_table(dest)
    if (nrow(outdoor_air) == 0L) {
        return(NULL)
    }

    # Flow/Person lets EnergyPlus multiply the per-person requirement by zone
    # occupancy without repeating per-room list construction.
    records <- conv__spec_records(
        ep,
        "DesignSpecification:OutdoorAir",
        list(
            name = outdoor_air$ENERGYPLUS_OUTDOOR_AIR_NAME,
            outdoor_air_method = "Flow/Person",
            outdoor_air_flow_per_person = outdoor_air$OUTDOOR_AIR_FLOW_PER_PERSON,
            outdoor_air_flow_per_zone_floor_area = 0,
            outdoor_air_flow_per_zone = 0,
            outdoor_air_flow_air_changes_per_hour = 0,
            outdoor_air_schedule_name = NULL
        )
    )
    if (!compile) {
        return(conv__result(
            records = records,
            facts = list(table = outdoor_air)
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, records),
        facts = list(table = outdoor_air)
    )
}

# Build one row per room for positive room-type outdoor-air requirements. The
# serialized Calload graph derives zone fresh air from the same room-type value,
# rather than from the per-room OCCUPANT_GAINS drawing marker.
outdoor_air__occupant_table <- function(dest) {
    data.table::copy(conv__cache_get(
        dest,
        "outdoor_air_occupant_table",
        function() {
            cols <- c(
                "ROOM_ID",
                "ROOM_NAME",
                "ROOM_TYPE_ID",
                "ROOM_TYPE_DATA_ID",
                "MIN_REQUIRE_FRESH_AIR",
                "OUTDOOR_AIR_FLOW_PER_PERSON",
                "ENERGYPLUS_OUTDOOR_AIR_NAME"
            )
            empty <- data.table::data.table(
                ROOM_ID = integer(),
                ROOM_NAME = character(),
                ROOM_TYPE_ID = integer(),
                ROOM_TYPE_DATA_ID = integer(),
                MIN_REQUIRE_FRESH_AIR = numeric(),
                OUTDOOR_AIR_FLOW_PER_PERSON = numeric(),
                ENERGYPLUS_OUTDOOR_AIR_NAME = character()
            )
            data.table::setcolorder(empty, cols)

            if (
                !db_has_rows(dest, "ROOM") ||
                    !db_has_rows(dest, "ROOM_TYPE_DATA")
            ) {
                return(empty)
            }

            room_dt <- db__read_table_cached(dest, "ROOM")
            if (nrow(room_dt) == 0L) {
                return(empty)
            }
            rtd_dt <- db__read_table_cached(dest, "ROOM_TYPE_DATA")
            if (nrow(room_dt) > 1L) {
                ord <- collapse::radixorderv(room_dt$ID, na.last = FALSE)
                room_dt <- collapse::ss(room_dt, ord, check = FALSE)
            }
            t_idx <- db__match_key(room_dt$TYPE, rtd_dt$ID)
            outdoor_air <- data.table::data.table(
                ROOM_ID = room_dt$ID,
                ROOM_NAME = room_dt$NAME,
                ROOM_TYPE_ID = room_dt$TYPE,
                ROOM_TYPE_DATA_ID = rtd_dt$ID[t_idx],
                MIN_REQUIRE_FRESH_AIR = rtd_dt$O_MIN_REQUIRE_FRESH_AIR[t_idx]
            )

            outdoor_air__assert_room_types(outdoor_air)
            outdoor_air <- outdoor_air[
                !is.na(outdoor_air$MIN_REQUIRE_FRESH_AIR) &
                    outdoor_air$MIN_REQUIRE_FRESH_AIR > 0
            ]
            if (nrow(outdoor_air) == 0L) {
                return(empty)
            }
            dt_force_numeric(outdoor_air, "MIN_REQUIRE_FRESH_AIR")

            # Convert from DeST's m3/h-person to EnergyPlus' m3/s-person.
            data.table::set(
                outdoor_air,
                NULL,
                "OUTDOOR_AIR_FLOW_PER_PERSON",
                outdoor_air$MIN_REQUIRE_FRESH_AIR / 3600
            )
            data.table::set(
                outdoor_air,
                NULL,
                "ENERGYPLUS_OUTDOOR_AIR_NAME",
                make_unique_name(paste(outdoor_air$ROOM_NAME, "Outdoor Air"))
            )
            data.table::setcolorder(outdoor_air, cols)

            outdoor_air
        }
    ))
}

# Every room must resolve its ROOM.TYPE reference before fresh air can be
# projected, because a missing template is different from an explicit zero.
outdoor_air__assert_room_types <- function(outdoor_air) {
    unresolved <- is.na(outdoor_air$ROOM_TYPE_DATA_ID)
    if (!any(unresolved)) {
        return(invisible(NULL))
    }

    detail <- paste(
        sprintf(
            "ROOM_ID=%s TYPE=%s",
            outdoor_air$ROOM_ID[unresolved],
            outdoor_air$ROOM_TYPE_ID[unresolved]
        ),
        collapse = "; "
    )

    stop(
        sprintf(
            "Cannot resolve ROOM.TYPE outdoor-air reference(s) in ROOM_TYPE_DATA: %s",
            detail
        ),
        call. = FALSE
    )
}
