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
# propagating across paired interior windows or GlassDoors linked to another
# zone via opening BOUNDARY_OBJECT). EnergyPlus enforces zone convexity under
# FullInteriorAndExterior on these solar-receiving enclosures.
building__solar_receiving_zones <- function(
    surface_table,
    window_table,
    door_table = NULL
) {
    if (is.null(surface_table) || nrow(surface_table) == 0L) {
        return(character())
    }
    # Extract unique (NAME, SURFACE_NAME, BOUNDARY_OBJECT) glazing opening rows
    # from a window or door table so multi-vertex rows collapse to one record.
    extract_openings <- function(tbl, filter_glass_door = FALSE) {
        if (
            is.null(tbl) || nrow(tbl) == 0L || !"SURFACE_NAME" %in% names(tbl)
        ) {
            return(NULL)
        }
        keep <- seq_len(nrow(tbl))
        if (isTRUE(filter_glass_door)) {
            if (!"SURFACE_TYPE" %in% names(tbl)) {
                return(NULL)
            }
            keep <- which(tbl$SURFACE_TYPE == "GlassDoor")
            if (length(keep) == 0L) {
                return(NULL)
            }
        }
        surf_name <- as.character(tbl$SURFACE_NAME[keep])
        open_name <- if ("NAME" %in% names(tbl)) {
            as.character(tbl$NAME[keep])
        } else {
            rep.int(NA_character_, length(keep))
        }
        peer_name <- if ("BOUNDARY_OBJECT" %in% names(tbl)) {
            as.character(tbl$BOUNDARY_OBJECT[keep])
        } else {
            rep.int(NA_character_, length(keep))
        }
        valid <- !is.na(surf_name) & nzchar(surf_name)
        if (!any(valid)) {
            return(NULL)
        }
        out <- data.table::data.table(
            NAME = open_name[valid],
            SURFACE_NAME = surf_name[valid],
            BOUNDARY_OBJECT = peer_name[valid]
        )
        # Deduplicate multi-vertex rows per opening while preserving distinct
        # opening NAME / SURFACE_NAME / BOUNDARY_OBJECT tuples.
        collapse::funique(out)
    }

    glazing_list <- Filter(
        Negate(is.null),
        list(
            extract_openings(window_table, filter_glass_door = FALSE),
            extract_openings(door_table, filter_glass_door = TRUE)
        )
    )
    if (length(glazing_list) == 0L) {
        return(character())
    }
    glazing <- data.table::rbindlist(glazing_list)

    ht_idx <- which(
        surface_table$TYPE %in% EP_HEAT_TRANSFER_SURFACE_TYPES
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

    h_idx <- collapse::fmatch(glazing$SURFACE_NAME, hosts$NAME)
    valid <- collapse::whichNA(h_idx, invert = TRUE)
    if (length(valid) == 0L) {
        return(character())
    }
    matched_open <- collapse::ss(glazing, valid)
    matched_host <- collapse::ss(hosts, h_idx[valid])

    seed_zones <- collapse::funique(as.character(
        matched_host$ROOM[matched_host$BOUNDARY == "Outdoors"]
    ))
    seed_zones <- seed_zones[!is.na(seed_zones) & nzchar(seed_zones)]
    if (length(seed_zones) == 0L) {
        return(character())
    }

    # Propagate only through reciprocally paired interior-window / GlassDoor
    # links. Matching on the composite key (NAME, SURFACE_NAME) avoids name
    # collisions across window/door tables and enforces host-wall reciprocity.
    int_idx <- which(
        matched_host$BOUNDARY == "Surface" &
            !is.na(matched_open$NAME) &
            nzchar(matched_open$NAME) &
            !is.na(matched_open$BOUNDARY_OBJECT) &
            nzchar(matched_open$BOUNDARY_OBJECT) &
            !is.na(matched_host$BOUNDARY_OBJECT) &
            nzchar(matched_host$BOUNDARY_OBJECT)
    )
    if (length(int_idx) == 0L) {
        return(sort(seed_zones))
    }
    named_idx <- which(!is.na(matched_open$NAME) & nzchar(matched_open$NAME))
    src_key <- paste0(
        matched_open$BOUNDARY_OBJECT[int_idx],
        "\r",
        matched_host$BOUNDARY_OBJECT[int_idx]
    )
    dst_key <- paste0(
        matched_open$NAME[named_idx],
        "\r",
        matched_open$SURFACE_NAME[named_idx]
    )
    # Reject ambiguous duplicate (NAME, SURFACE_NAME) keys rather than silently
    # matching the first row.
    if (collapse::any_duplicated(dst_key)) {
        dup_mask <- collapse::fduplicated(dst_key, all = TRUE)
        named_idx <- named_idx[!dup_mask]
        dst_key <- dst_key[!dup_mask]
    }
    if (length(dst_key) == 0L) {
        return(sort(seed_zones))
    }
    peer_rel <- collapse::fmatch(src_key, dst_key)
    peer_ok <- collapse::whichNA(peer_rel, invert = TRUE)
    if (length(peer_ok) == 0L) {
        return(sort(seed_zones))
    }
    src_rows <- int_idx[peer_ok]
    dst_rows <- named_idx[peer_rel[peer_ok]]
    edge_from <- as.character(matched_host$ROOM[src_rows])
    edge_to <- as.character(matched_host$ROOM[dst_rows])
    # Require strict opening- and host-surface reciprocity (A -> B and B -> A).
    reciprocal <- !is.na(matched_open$BOUNDARY_OBJECT[dst_rows]) &
        matched_open$BOUNDARY_OBJECT[dst_rows] == matched_open$NAME[src_rows] &
        !is.na(matched_host$BOUNDARY_OBJECT[dst_rows]) &
        matched_host$BOUNDARY_OBJECT[dst_rows] ==
            matched_open$SURFACE_NAME[src_rows]
    keep_edge <- reciprocal &
        !is.na(edge_from) &
        !is.na(edge_to) &
        edge_from != edge_to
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

    # Expand frontier across paired interior glazing links until no new zone is
    # reached; terminates in at most length(all_zones) iterations because each
    # step strictly increases sum(visited) on a finite zone graph.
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
# destep_opts(solar_distribution = ...) setting, final zone geometry, and
# active exterior shading provenance (evaluated after optional storey
# expansion so MinimalShadowing warns on the exact final shading set).
building__resolve_solar_distribution <- function(
    requested,
    surface_table,
    window_table,
    door_table = NULL,
    shading_table = NULL,
    profile = eplus_geom__profile()
) {
    requested <- match.arg(requested, DEST_SOLAR_DISTRIBUTION_MODES)
    solar_zones <- building__solar_receiving_zones(
        surface_table,
        window_table,
        door_table = door_table
    )
    # Pass all window and door coordinates (when present) into convexity checks
    # so EnergyPlus CHKBKS checks on back-surface opening vertices are enforced.
    coord_cols <- c("SURFACE_NAME", "POINT_X", "POINT_Y", "POINT_Z")
    # Return the four coordinate columns when a subsurface table carries them.
    extract_coords <- function(tbl) {
        if (
            !is.null(tbl) &&
                nrow(tbl) > 0L &&
                all(coord_cols %in% names(tbl))
        ) {
            collapse::get_vars(tbl, coord_cols)
        }
    }
    opening_parts <- Filter(
        Negate(is.null),
        list(extract_coords(window_table), extract_coords(door_table))
    )
    opening_table <- if (length(opening_parts) > 0L) {
        data.table::rbindlist(opening_parts)
    }
    zones_dt <- geom__zone_convexity(
        surface_table = surface_table,
        zones = solar_zones,
        opening_table = opening_table,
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
    } else if (identical(requested, "minimal_shadowing")) {
        effective <- "MinimalShadowing"
        selection <- "explicit_option"
        # MinimalShadowing disables exterior attached/detached shading polygons
        # in EnergyPlus; warn explicitly whenever active exterior shading exists.
        if (!is.null(shading_table) && nrow(shading_table) > 0L) {
            n_shading <- nrow(shading_table)
            shading_names <- if ("SHADING_NAME" %in% names(shading_table)) {
                paste0(
                    " (",
                    paste(
                        utils::head(shading_table$SHADING_NAME, 10L),
                        collapse = ", "
                    ),
                    if (n_shading > 10L) ", ..." else "",
                    ")"
                )
            } else {
                ""
            }
            warn(
                sprintf(
                    paste(
                        "solar_distribution = 'minimal_shadowing' was",
                        "explicitly requested, but the model contains %d",
                        "active exterior shading surface(s)",
                        "(Shading:Zone:Detailed / Shading:Building:Detailed)%s",
                        "that EnergyPlus MinimalShadowing will ignore."
                    ),
                    n_shading,
                    shading_names
                ),
                class = "destep_minimal_shadowing_with_exterior_shading",
                shading = data.table::copy(shading_table)
            )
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
                        "may emit Severe CHKBKS errors during interior solar",
                        "distribution."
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
            c("MinimalShadowing", "FullExterior", "FullInteriorAndExterior")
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
        # minimum and raise the upper cap from EnergyPlus's 25-day default so
        # ground-contact zones coupled to DeST's 1200 mm automatic soil layer
        # reach strict warmup convergence without loosening tolerances.
        minimum_number_of_warmup_days = 6L,
        maximum_number_of_warmup_days = 50L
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
