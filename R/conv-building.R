# Return the drawing-space south direction used to interpret DeST surface
# azimuths. Legacy databases without ENVIRONMENT use DeST's standard direction.
building__south_direction <- function(dest) {
    conv__cache_get(dest, "building_south_direction", function() {
        if (
            !"ENVIRONMENT" %in% db_list_tables(dest) ||
                !db_has_fields(dest, "ENVIRONMENT", "SOUTH_DIRECTION")
        ) {
            return(270.0)
        }

        direction <- DBI::dbGetQuery(
            dest,
            "SELECT DISTINCT SOUTH_DIRECTION FROM ENVIRONMENT WHERE SOUTH_DIRECTION IS NOT NULL"
        )$SOUTH_DIRECTION
        if (length(direction) == 0L) {
            return(270.0)
        }
        if (length(direction) > 1L) {
            # One EnergyPlus Building object cannot represent several drawing axes.
            stop(
                "Multiple DeST south directions cannot be represented in one EnergyPlus model."
            )
        }
        as.double(direction[[1L]]) %% 360.0
    })
}

# Translate the DeST south-vector angle to EnergyPlus's clockwise rotation from
# true north to the model's positive Y axis.
building__north_axis <- function(dest) {
    (building__south_direction(dest) + 90.0) %% 360.0
}

# Identify every thermal zone that receives exterior beam solar radiation
# directly (through an exterior window or GlassDoor) or indirectly (by
# propagating across interior windows or GlassDoors linked to another zone).
# EnergyPlus enforces zone convexity under FullInteriorAndExterior on these
# solar-receiving enclosures.
building__solar_receiving_zones <- function(
    surface_table,
    window_table,
    door_table = NULL
) {
    if (is.null(surface_table) || nrow(surface_table) == 0L) {
        return(character())
    }
    win_hosts <- if (!is.null(window_table) && nrow(window_table) > 0L) {
        as.character(window_table$SURFACE_NAME)
    } else {
        character()
    }
    glass_door_hosts <- if (
        !is.null(door_table) &&
            nrow(door_table) > 0L &&
            "SURFACE_TYPE" %in% names(door_table)
    ) {
        gd_idx <- which(door_table$SURFACE_TYPE == "GlassDoor")
        if (length(gd_idx) > 0L) {
            as.character(door_table$SURFACE_NAME[gd_idx])
        } else {
            character()
        }
    } else {
        character()
    }
    w_hosts <- collapse::funique(c(win_hosts, glass_door_hosts))
    w_hosts <- w_hosts[!is.na(w_hosts) & nzchar(w_hosts)]
    if (length(w_hosts) == 0L) {
        return(character())
    }

    ht_idx <- which(
        surface_table$TYPE %in% c("Wall", "Floor", "Ceiling", "Roof")
    )
    if (length(ht_idx) == 0L) {
        return(character())
    }
    ht <- collapse::ss(
        surface_table,
        ht_idx,
        c("OUTPUT_ID", "NAME", "ROOM", "BOUNDARY", "BOUNDARY_OBJECT")
    )
    g_surf <- collapse::GRP(ht$OUTPUT_ID, sort = FALSE)
    hosts <- collapse::ss(ht, g_surf$group.starts)

    h_idx <- collapse::fmatch(w_hosts, hosts$NAME)
    valid <- collapse::whichNA(h_idx, invert = TRUE)
    if (length(valid) == 0L) {
        return(character())
    }
    matched <- collapse::ss(hosts, h_idx[valid])

    seed_zones <- collapse::funique(as.character(
        matched$ROOM[matched$BOUNDARY == "Outdoors"]
    ))
    seed_zones <- seed_zones[!is.na(seed_zones) & nzchar(seed_zones)]
    if (length(seed_zones) == 0L) {
        return(character())
    }

    # Propagate through interior-window / interior-GlassDoor links with a
    # preallocated boolean mask (no dynamic vector growth inside the loop).
    int_idx <- which(
        matched$BOUNDARY == "Surface" &
            !is.na(matched$BOUNDARY_OBJECT) &
            nzchar(matched$BOUNDARY_OBJECT)
    )
    if (length(int_idx) == 0L) {
        return(sort(seed_zones))
    }
    int_matched <- collapse::ss(matched, int_idx)
    peer_idx <- collapse::fmatch(int_matched$BOUNDARY_OBJECT, hosts$NAME)
    peer_ok <- collapse::whichNA(peer_idx, invert = TRUE)
    if (length(peer_ok) == 0L) {
        return(sort(seed_zones))
    }
    edge_from <- as.character(int_matched$ROOM[peer_ok])
    edge_to <- as.character(hosts$ROOM[peer_idx[peer_ok]])
    keep_edge <- !is.na(edge_from) & !is.na(edge_to) & edge_from != edge_to
    if (!any(keep_edge)) {
        return(sort(seed_zones))
    }
    edge_from <- edge_from[keep_edge]
    edge_to <- edge_to[keep_edge]

    all_zones <- collapse::funique(c(seed_zones, edge_from, edge_to))
    from_id <- collapse::fmatch(edge_from, all_zones)
    to_id <- collapse::fmatch(edge_to, all_zones)
    visited <- logical(length(all_zones))
    visited[collapse::fmatch(seed_zones, all_zones)] <- TRUE

    repeat {
        newly_reached <- unique(c(
            to_id[visited[from_id] & !visited[to_id]],
            from_id[visited[to_id] & !visited[from_id]]
        ))
        if (length(newly_reached) == 0L) {
            break
        }
        visited[newly_reached] <- TRUE
    }
    sort(all_zones[visited])
}

# Resolve target EnergyPlus Building Solar Distribution from the requested
# destep_opts(solar_distribution = ...) setting and final zone geometry.
building__resolve_solar_distribution <- function(
    requested,
    surface_table,
    window_table,
    door_table = NULL,
    profile = eplus_geom__profile()
) {
    requested <- match.arg(
        requested,
        c("auto", "full_exterior", "full_interior_and_exterior")
    )
    solar_zones <- building__solar_receiving_zones(
        surface_table,
        window_table,
        door_table = door_table
    )
    # Run the exact EnergyPlus 1 cm shell-closure diagnostic on the final
    # solar-receiving surfaces sorted by (ROOM, OUTPUT_ID, POINT_NO) so both
    # source-open rooms, 1 cm tolerance failures (engine_open), missing opposing
    # walls, and storey-expanded ::L<k> copies are evaluated directly on their
    # ordered emitted geometry.
    detected_unclosed <- if (
        length(solar_zones) > 0L &&
            !is.null(surface_table) &&
            nrow(surface_table) > 0L
    ) {
        solar_rows <- which(surface_table$ROOM %in% solar_zones)
        if (length(solar_rows) > 0L) {
            solar_surf <- collapse::ss(surface_table, solar_rows)
            ord <- collapse::radixorderv(list(
                solar_surf$ROOM,
                solar_surf$OUTPUT_ID,
                solar_surf$POINT_NO
            ))
            surface__energyplus_unclosed_rooms(
                collapse::ss(solar_surf, ord),
                profile = profile
            )
        } else {
            character()
        }
    } else {
        character()
    }
    zones_dt <- geom__zone_convexity(
        surface_table = surface_table,
        zones = solar_zones,
        unclosed_rooms = detected_unclosed,
        profile = profile
    )
    n_solar <- nrow(zones_dt)
    nonconvex_idx <- which(!zones_dt$CONVEX)
    n_nonconvex <- length(nonconvex_idx)

    if (identical(requested, "auto")) {
        if (n_solar == 0L) {
            effective <- "FullExterior"
            selection <- "auto_no_exterior_glazing"
        } else if (n_nonconvex == 0L) {
            effective <- "FullInteriorAndExterior"
            selection <- "auto_convex"
        } else {
            effective <- "FullExterior"
            selection <- "auto_nonconvex_fallback"
        }
    } else if (identical(requested, "full_exterior")) {
        effective <- "FullExterior"
        selection <- "explicit_option"
    } else {
        effective <- "FullInteriorAndExterior"
        selection <- "explicit_option"
        if (n_nonconvex > 0L) {
            bad_dt <- collapse::ss(zones_dt, nonconvex_idx)
            warn(
                sprintf(
                    paste(
                        "solar_distribution = 'full_interior_and_exterior' was",
                        "explicitly requested, but %d solar-receiving zone(s)",
                        "failed 3-D convexity/closure checks (%s); EnergyPlus",
                        "may emit CHKBKS warnings or fall back to FullExterior."
                    ),
                    n_nonconvex,
                    paste(utils::head(bad_dt$ZONE, 10L), collapse = ", ")
                ),
                class = "destep_nonconvex_solar_distribution",
                zones = data.table::copy(bad_dt)
            )
        }
    }

    solar__distribution_record(
        requested = requested,
        effective = effective,
        selection = selection,
        n_solar_zones = n_solar,
        n_nonconvex_zones = n_nonconvex,
        zones = zones_dt
    )
}

# BUILDING -> Building
# TODO: one IDF per BUILDING?
building__convert <- function(
    dest,
    ep,
    which = NULL,
    solar_distribution = NULL,
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    if (!is.null(solar_distribution)) {
        checkmate::assert_choice(
            solar_distribution,
            c("FullExterior", "FullInteriorAndExterior")
        )
    }
    bld <- DBI::dbGetQuery(dest, "SELECT BUILDING_ID AS ID, NAME FROM BUILDING")
    assert_unique_name(bld$NAME, "building")
    data.table::setDT(bld)

    if (!is.null(which)) {
        if (length(which) == 0L) {
            stop("'which' should be a non-empty integer or character vector.")
        } else if (is_integerish(which)) {
            # check if any index is out of bound
            out_of_bound <- which[which < 1L | which > nrow(bld)]
            if (length(out_of_bound) > 0L) {
                stop(sprintf(
                    "'which' out of bound. Should be in [1, %i], but found: %s.",
                    nrow(bld),
                    paste(unique(out_of_bound), collapse = ", ")
                ))
            }
            bld <- bld[unique(which)]
        } else if (is_character(which)) {
            # check if all requested building names exist
            invalid <- setdiff(which, bld$NAME)
            if (length(invalid) > 0L) {
                stop(sprintf(
                    "Invalid building name(s) in current DeST model: %s. Available names: %s",
                    paste(sprintf("'%s'", invalid), collapse = ", "),
                    paste(unique(bld$NAME), collapse = ", ")
                ))
            }
            bld <- collapse::ss(bld, collapse::fmatch(unique(which), bld$NAME))
        } else {
            stop("'which' should be an integer or character vector.")
        }
    }

    if (nrow(bld) > 1L) {
        abort(
            sprintf(
                paste(
                    "Multiple BUILDING records (%i: %s) cannot be represented in one",
                    "EnergyPlus Building object. Filter the source database to one",
                    "building or pass a single building to building__convert(which = ...)."
                ),
                nrow(bld),
                paste(bld$NAME, collapse = ", ")
            ),
            class = "destep_multiple_buildings"
        )
    }

    # EnergyPlus measures Building North Axis clockwise from true north to the
    # model +Y axis. DeST stores the drawing-space south-vector angle from +X,
    # which gives the equivalent rotation after a 90-degree offset.
    north_axis <- building__north_axis(dest)
    spec <- list(
        name = bld$NAME,
        north_axis = north_axis,
        # Keep the maintained 9.0.1 generation baseline's six-day warmup
        # minimum when selected features require a newer generation IDD.
        minimum_number_of_warmup_days = 6L
    )
    if (!is.null(solar_distribution)) {
        spec$solar_distribution <- solar_distribution
    }
    records <- conv__spec_records(
        ep,
        "Building",
        spec
    )

    if (!compile) {
        return(conv__result(
            records = records,
            facts = list(table = bld)
        ))
    }
    conv__result(
        objects = conv__compile_records(ep, records),
        facts = list(table = bld)
    )
}
