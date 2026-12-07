# ROOM -> Zone
# ROOM$OF_STOREY -> STOREY$ID + MULTIPLE
# ROOM$OF_STORY -> ZoneList
zone__convert <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    # Floor area scales both sensible and moisture gains. Keep source precision
    # so small rooms do not acquire a systematic per-area source bias.
    room <- DBI::dbGetQuery(
        dest,
        "SELECT
            R.ID                 AS ID,
            R.NAME               AS NAME,
            ROUND(R.VOLUME, 3)   AS VOLUME,
            R.AREA               AS AREA,
            S.NAME               AS STOREY_NAME,
            S.MULTIPLE           AS STOREY_MULTIPLIER,
            ROUND(S.HEIGHT, 3)   AS HEIGHT
        FROM ROOM R
        INNER JOIN STOREY S
        ON R.OF_STOREY = S.ID
        "
    )
    assert_unique_name(room$NAME, "room")
    data.table::setDT(room)

    # Group rooms by storey in first-appearance order to preserve deterministic
    # ZoneList and ZoneGroup numbering.
    g_storey <- collapse::GRP(room$STOREY_NAME, sort = FALSE)
    storey_names <- g_storey$groups[[1L]]
    zone_by_storey <- collapse::gsplit(room$NAME, g_storey)
    zonelist_values <- Map(c, storey_names, zone_by_storey)
    zonelist_lengths <- lengths(zonelist_values)
    zonelist_records <- data.table::data.table(
        id = rep.int(seq_along(zonelist_values), zonelist_lengths),
        class = "ZoneList",
        index = sequence(zonelist_lengths),
        value = unlist(zonelist_values, use.names = FALSE)
    )

    # construct ZoneGroup input
    # STOREY$MULTIPLE -> ZoneGroup$'Zone List Multipler'
    # NOTE: here we use the same name for ZoneList and ZoneGroup the name field
    # in ZoneGroup does not have an \reference property and thus is not referred
    # by any other objects
    storey_multiplier <- collapse::ffirst(
        room$STOREY_MULTIPLIER,
        g_storey,
        na.rm = FALSE,
        use.g.names = FALSE
    )

    zone_records <- conv__spec_records(
        ep,
        "Zone",
        list(
            name = room$NAME,
            # All DeST POINT values already use the common drawing origin;
            # explicit zero transforms prevent accidental double translation.
            direction_of_relative_north = 0.0,
            x_origin = 0.0,
            y_origin = 0.0,
            z_origin = 0.0,
            # NOTE: DeST use room types to refer to default loads and etc.
            # However, 'type' field is not used by EnergyPlus and is always set
            # to 1.
            type = NULL,
            # NOTE: we did not set zone multiplier here, but instead follow DeST
            #       convention, i.e., setting the multiplier in ZoneGroup
            multiplier = NULL,
            # STOREY$HEIGHT
            ceiling_height = room$HEIGHT,
            volume = room$VOLUME,
            floor_area = room$AREA
        )
    )
    zonegroup_records <- conv__spec_records(
        ep,
        "ZoneGroup",
        list(
            name = storey_names,
            zone_list_name = storey_names,
            zone_list_multiplier = storey_multiplier
        )
    )
    record_list <- list(
        zone = zone_records,
        zonelist = zonelist_records,
        zonegroup = zonegroup_records
    )

    if (!compile) {
        return(conv__result(
            records = record_list,
            facts = list(table = room)
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, record_list),
        facts = list(table = room)
    )
}
