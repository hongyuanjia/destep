# Retain saved solar-mode bindings and weights without injecting extra heat or
# normalizing incomplete budgets. Missing references remain visible even though
# the target deliberately uses its own solar-distribution algorithm.
solar__source_audit <- function(dest) {
    conv__cache_get(dest, "solar_source_audit", function() {
        bindings <- data.table::data.table(
            WINDOW_ID = integer(),
            MODE_ID = integer(),
            DIST_AIR = double(),
            DIST_ROOF = double(),
            DIST_FLOOR = double(),
            DIST_AROUND = double(),
            SOURCE_STATUS = character(),
            SURFACE_WEIGHT_SUM = double()
        )
        receivers <- data.table::data.table(
            GROUP_ID = integer(),
            ROOM_ID = integer(),
            SURFACE_ID = integer(),
            RAW_AREA = double(),
            AZIMUTH = double(),
            ROOM_COUNT = integer(),
            FAMILY = character(),
            SCOPE = character()
        )
        target <- "EnergyPlus building-level solar algorithm"
        limits <- c(
            "Saved weights and raw receiver metadata are retained, not applied as target heat sources.",
            "Weights are not normalized to one; a non-unit sum is not evidence of whole-model energy loss.",
            "Native absorption node placement, glass capacity and shared-group dynamics are not reproduced."
        )
        if (!db_has_rows(dest, "WINDOW")) {
            return(list(
                bindings = bindings,
                receivers = receivers,
                target = target,
                limits = limits
            ))
        }
        has_binding <- db_has_fields(
            dest,
            "WINDOW",
            c("ID", "SUN_TRANS_DIST_MODE")
        )
        source <- DBI::dbGetQuery(
            dest,
            if (has_binding) {
                "SELECT ID AS WINDOW_ID, SUN_TRANS_DIST_MODE AS MODE_ID FROM WINDOW ORDER BY ID"
            } else {
                "SELECT ID AS WINDOW_ID, NULL AS MODE_ID FROM WINDOW ORDER BY ID"
            }
        )
        bindings <- data.table::setDT(source)
        fields <- c("DIST_AIR", "DIST_ROOF", "DIST_FLOOR", "DIST_AROUND")
        for (name in fields) {
            data.table::set(bindings, NULL, name, rep(NA_real_, nrow(bindings)))
        }
        data.table::set(
            bindings,
            NULL,
            "SOURCE_STATUS",
            if (has_binding) "unresolved_mode" else "missing_binding_field"
        )
        if (db_has_schema(dest, list(DIST_MODE = c("DIST_MODE_ID", fields)))) {
            modes_all <- db__read_table_cached(dest, "DIST_MODE")
            keep_modes <- !is.na(modes_all$DIST_MODE_ID) &
                modes_all$DIST_MODE_ID %in% bindings$MODE_ID
            modes <- collapse::ss(
                modes_all,
                which(keep_modes),
                c("DIST_MODE_ID", fields)
            )
            if (collapse::any_duplicated(modes$DIST_MODE_ID)) {
                abort(
                    "Ambiguous DIST_MODE_ID in window solar input.",
                    class = "destep_invalid_solar_distribution"
                )
            }
            index <- collapse::fmatch(bindings$MODE_ID, modes$DIST_MODE_ID)
            for (name in fields) {
                data.table::set(
                    bindings,
                    NULL,
                    name,
                    as.double(modes[[name]][index])
                )
            }
            data.table::set(
                bindings,
                collapse::whichNA(index, invert = TRUE),
                "SOURCE_STATUS",
                "saved_mode_retained_for_audit"
            )
            weights <- as.matrix(bindings[, .SD, .SDcols = fields])
            invalid <- which(
                !is.na(index) & rowSums(!is.finite(weights) | weights < 0) > 0
            )
            data.table::set(
                bindings,
                invalid,
                "SOURCE_STATUS",
                "invalid_source_weights"
            )
        }
        data.table::set(
            bindings,
            NULL,
            "SURFACE_WEIGHT_SUM",
            bindings$DIST_ROOF + bindings$DIST_FLOOR + bindings$DIST_AROUND
        )
        # Raw saved receiver metadata is not a target flux matrix. Its area/ownership
        # is useful for auditing; multi-room group dynamics remain unverified.
        required <- list(
            SURFACE = c("SURFACE_ID", "OF_ROOM", "TYPE", "AREA", "AZIMUTH"),
            ROOM = c("ID", "OF_ROOM_GROUP"),
            MAIN_ENCLOSURE = c("SIDE1", "SIDE2"),
            WINDOW = c("SIDE1", "SIDE2")
        )
        complete <- db_has_schema(dest, required)
        if (complete) {
            receivers <- data.table::setDT(DBI::dbGetQuery(
                dest,
                sprintf(
                    "WITH COUNTS AS (SELECT OF_ROOM_GROUP, COUNT(*) AS ROOM_COUNT FROM ROOM GROUP BY OF_ROOM_GROUP)
                SELECT DISTINCT
                R.OF_ROOM_GROUP AS GROUP_ID, R.ID AS ROOM_ID, S.SURFACE_ID, S.AREA AS RAW_AREA, S.AZIMUTH,
                C.ROOM_COUNT
                FROM SURFACE S JOIN ROOM R ON S.OF_ROOM=R.ID
                JOIN COUNTS C ON C.OF_ROOM_GROUP=R.OF_ROOM_GROUP
                WHERE S.TYPE IN (%s) AND (S.SURFACE_ID IN (SELECT SIDE1 FROM MAIN_ENCLOSURE UNION SELECT SIDE2 FROM MAIN_ENCLOSURE)
                    OR S.SURFACE_ID IN (SELECT SIDE1 FROM WINDOW UNION SELECT SIDE2 FROM WINDOW))
                ORDER BY R.OF_ROOM_GROUP, R.ID, S.SURFACE_ID",
                    paste(DEST_SURFACE_TYPE$room_all, collapse = ",")
                )
            ))
            data.table::set(
                receivers,
                NULL,
                "FAMILY",
                data.table::fcase(
                    receivers$AZIMUTH == DEST_AZIMUTH_SENTINEL$floor_down , "floor" ,
                    receivers$AZIMUTH == DEST_AZIMUTH_SENTINEL$roof_up    , "roof"  ,
                    default = "around"
                )
            )
            data.table::set(
                receivers,
                NULL,
                "SCOPE",
                data.table::fifelse(
                    receivers$ROOM_COUNT == 1,
                    "single_room_group_saved_receivers",
                    "shared_room_group_unverified"
                )
            )
        }
        list(
            bindings = bindings,
            receivers = receivers,
            target = target,
            limits = limits
        )
    })
}

# Construct the canonical 6-field target Building Solar Distribution audit
# record shared by building__resolve_solar_distribution() and audit builders.
# Unevaluated audits use typed NA values rather than fabricating a verified
# windowless or FullExterior result.
solar__distribution_record <- function(
    requested = NA_character_,
    effective = NA_character_,
    selection = NA_character_,
    n_solar_zones = NA_integer_,
    n_nonconvex_zones = NA_integer_,
    zones = geom__zone_convexity_table()
) {
    # Coerce scalar audit fields to typed NA when omitted or empty.
    scalar_chr <- function(x) {
        if (is.null(x) || length(x) == 0L) NA_character_ else as.character(x)
    }
    # Coerce integer audit counts to typed NA when omitted or empty.
    scalar_int <- function(x) {
        if (is.null(x) || length(x) == 0L) NA_integer_ else as.integer(x)
    }
    list(
        requested = scalar_chr(requested),
        effective = scalar_chr(effective),
        selection = scalar_chr(selection),
        n_solar_zones = scalar_int(n_solar_zones),
        n_nonconvex_zones = scalar_int(n_nonconvex_zones),
        zones = zones
    )
}

# Normalize an optional solar-distribution audit slot into the canonical record.
solar__coerce_distribution <- function(distribution) {
    if (is.null(distribution) || !is.list(distribution)) {
        return(solar__distribution_record())
    }
    # data.table::as.data.table() already copies data.table inputs.
    zones <- if (
        is.data.frame(distribution$zones) && nrow(distribution$zones) > 0L
    ) {
        data.table::as.data.table(distribution$zones)
    } else {
        geom__zone_convexity_table()
    }
    solar__distribution_record(
        requested = distribution$requested,
        effective = distribution$effective,
        selection = distribution$selection,
        n_solar_zones = distribution$n_solar_zones,
        n_nonconvex_zones = distribution$n_nonconvex_zones,
        zones = zones
    )
}

# Combine source DeST solar-mode audit metadata with the target Building Solar
# Distribution resolution so all solar diagnostics live under audit$solar.
solar__audit <- function(dest, distribution = NULL) {
    audit <- solar__source_audit(dest)
    if (!is.null(distribution)) {
        audit$target <- sprintf(
            "EnergyPlus building-level solar algorithm (%s)",
            distribution$effective
        )
        audit$distribution <- distribution
    }
    audit
}

# Keep solar approximation identity readable after the R attribute is lost on
# IDF save/reload. Source weights are labelled as weights, never percentages.
solar__comments <- function(audit) {
    dist_line <- if (
        !is.null(audit$distribution) &&
            length(audit$distribution$effective) == 1L &&
            !is.na(audit$distribution$effective)
    ) {
        sd <- audit$distribution
        sprintf(
            "destep solar distribution: requested=%s; effective=%s; selection=%s; solar_zones=%d; nonconvex_zones=%d.",
            sd$requested,
            sd$effective,
            sd$selection,
            sd$n_solar_zones,
            sd$n_nonconvex_zones
        )
    }
    if (!nrow(audit$bindings)) {
        return(if (is.null(dist_line)) character() else dist_line)
    }
    bindings <- audit$bindings
    c(
        dist_line,
        "destep solar approximation: target uses EnergyPlus solar distribution; saved DeST weights are audit-only.",
        sprintf(
            "WINDOW.ID=%s mode=%s status=%s; saved air/roof/floor/around weights=%s/%s/%s/%s; surface sum=%s.",
            bindings$WINDOW_ID,
            bindings$MODE_ID,
            bindings$SOURCE_STATUS,
            bindings$DIST_AIR,
            bindings$DIST_ROOF,
            bindings$DIST_FLOOR,
            bindings$DIST_AROUND,
            bindings$SURFACE_WEIGHT_SUM
        ),
        audit$limits
    )
}
