# Unified surface and subsurface thermal/solar absorptance construction-variant
# assignment and fixed convection-coefficient object builders.

# Validate one coefficient per exported opaque surface and reduce duplicated
# vertex rows to the object-level property records used by downstream steps.
surface_property__object_table <- function(surface) {
    fields <- c(
        "OUTPUT_ID",
        "NAME",
        "KIND_ENCLOSURE",
        "CONSTRUCTION",
        "BOUNDARY",
        "BOUNDARY_OBJECT",
        "INSIDE_SOLAR_ABSORPTANCE",
        "INSIDE_THERMAL_ABSORPTANCE",
        "INSIDE_CONVECTION_COEFFICIENT",
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE",
        "OUTSIDE_CONVECTION_COEFFICIENT"
    )
    missing <- setdiff(fields, names(surface))
    if (length(missing) > 0L) {
        abort(sprintf(
            "Surface property fields are missing: %s.",
            paste(missing, collapse = ", ")
        ))
    }

    object <- unique(surface[, fields, with = FALSE])
    if (collapse::any_duplicated(object$OUTPUT_ID)) {
        duplicate <- collapse::funique(
            object$OUTPUT_ID[collapse::fduplicated(
                object$OUTPUT_ID,
                all = TRUE
            )]
        )
        abort(sprintf(
            "Exported DeST surface(s) have inconsistent properties: %s.",
            paste(utils::head(duplicate, 10L), collapse = ", ")
        ))
    }

    numeric_fields <- setdiff(
        fields,
        c(
            "OUTPUT_ID",
            "NAME",
            "KIND_ENCLOSURE",
            "CONSTRUCTION",
            "BOUNDARY",
            "BOUNDARY_OBJECT"
        )
    )
    dt_force_numeric(object, numeric_fields)
    object
}

# Clamp finite thermal absorptance columns in place to EnergyPlus's strict
# representable bounds (0, 0.99999].
surface_property__clamp_thermal_absorptance <- function(dt, fields) {
    for (field in fields) {
        finite_idx <- which(is.finite(dt[[field]]))
        if (length(finite_idx) > 0L) {
            data.table::set(
                dt,
                finite_idx,
                field,
                pmin(
                    pmax(
                        dt[[field]][finite_idx],
                        EP_SURFACE_PROP$thermal_abs_min
                    ),
                    EP_SURFACE_PROP$thermal_abs_max
                )
            )
        }
    }
    invisible(dt)
}

# Format deterministic construction variant names from exposed-face absorptance
# tuples, reverting rows that match EnergyPlus defaults back to BASE_CONSTRUCTION.
surface_property__format_construction_names <- function(dt, has_outside) {
    data.table::set(dt, NULL, "BASE_CONSTRUCTION", dt$CONSTRUCTION)
    outside_suffix <- data.table::fifelse(
        has_outside,
        sprintf(
            " o-a%.15g-e%.15g",
            dt$OUTSIDE_SOLAR_ABSORPTANCE,
            dt$OUTSIDE_THERMAL_ABSORPTANCE
        ),
        ""
    )
    data.table::set(
        dt,
        NULL,
        "CONSTRUCTION",
        sprintf(
            "%s [DeST i-a%.15g-e%.15g%s]",
            dt$BASE_CONSTRUCTION,
            dt$INSIDE_SOLAR_ABSORPTANCE,
            dt$INSIDE_THERMAL_ABSORPTANCE,
            outside_suffix
        )
    )

    # Reuse the original construction only when DeST requests the exact
    # EnergyPlus defaults on every exposed face.
    default_rows <- which(
        dt$INSIDE_SOLAR_ABSORPTANCE == EP_SURFACE_PROP$default_solar_abs &
            dt$INSIDE_THERMAL_ABSORPTANCE ==
                EP_SURFACE_PROP$default_thermal_abs &
            (!has_outside |
                (dt$OUTSIDE_SOLAR_ABSORPTANCE ==
                    EP_SURFACE_PROP$default_solar_abs &
                    dt$OUTSIDE_THERMAL_ABSORPTANCE ==
                        EP_SURFACE_PROP$default_thermal_abs))
    )
    if (length(default_rows) > 0L) {
        data.table::set(
            dt,
            default_rows,
            "CONSTRUCTION",
            dt$BASE_CONSTRUCTION[default_rows]
        )
    }
    invisible(dt)
}

# Give each distinct exposed-face absorptance tuple on opaque surfaces a
# deterministic construction name. Matching material and Construction clones
# are created later by the construction converter after all layers are resolved.
surface_property__assign_constructions <- function(surface) {
    surface <- data.table::copy(surface)
    object <- surface_property__object_table(surface)

    outside_fields <- c(
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE"
    )
    # Zero on an exposed-floor outside face is a literal source coefficient.
    # Native ground-reflection checks distinguish alpha=0 from alpha=0.6;
    # borrowing a wall's properties would introduce an absent solar gain.
    # Apply only the EnergyPlus thermal-absorptance limit below.
    invalid_inside <- object$OUTPUT_ID[
        !is.finite(object$INSIDE_SOLAR_ABSORPTANCE) |
            object$INSIDE_SOLAR_ABSORPTANCE < 0.0 |
            object$INSIDE_SOLAR_ABSORPTANCE > 1.0 |
            !is.finite(object$INSIDE_THERMAL_ABSORPTANCE) |
            object$INSIDE_THERMAL_ABSORPTANCE < 0.0 |
            object$INSIDE_THERMAL_ABSORPTANCE > 1.0
    ]
    invalid_outside <- object$OUTPUT_ID[
        object$BOUNDARY == "Outdoors" &
            (!is.finite(object$OUTSIDE_SOLAR_ABSORPTANCE) |
                object$OUTSIDE_SOLAR_ABSORPTANCE < 0.0 |
                object$OUTSIDE_SOLAR_ABSORPTANCE > 1.0 |
                !is.finite(object$OUTSIDE_THERMAL_ABSORPTANCE) |
                object$OUTSIDE_THERMAL_ABSORPTANCE < 0.0 |
                object$OUTSIDE_THERMAL_ABSORPTANCE > 1.0)
    ]
    invalid <- collapse::funique(c(invalid_inside, invalid_outside))
    if (length(invalid) > 0L) {
        abort(sprintf(
            "Invalid DeST surface absorptance or blackness for surface(s): %s.",
            paste(utils::head(invalid, 10L), collapse = ", ")
        ))
    }

    surface_property__clamp_thermal_absorptance(
        object,
        c("INSIDE_THERMAL_ABSORPTANCE", "OUTSIDE_THERMAL_ABSORPTANCE")
    )

    # An interzone construction must remain the exact reverse of its peer.
    # Populate its outside material face from the peer's room-side properties;
    # ground is the only boundary without a radiatively exposed second face.
    peer_index <- collapse::fmatch(object$BOUNDARY_OBJECT, object$NAME)
    interzone <- object$BOUNDARY == "Surface" &
        object$NAME != object$BOUNDARY_OBJECT
    if (any(interzone & is.na(peer_index))) {
        abort("Could not resolve an interzone surface property peer.")
    }
    interzone_rows <- collapse::whichv(interzone, TRUE)
    if (length(interzone_rows) > 0L) {
        peer_rows <- peer_index[interzone_rows]
        data.table::set(
            object,
            interzone_rows,
            "OUTSIDE_SOLAR_ABSORPTANCE",
            object$INSIDE_SOLAR_ABSORPTANCE[peer_rows]
        )
        data.table::set(
            object,
            interzone_rows,
            "OUTSIDE_THERMAL_ABSORPTANCE",
            object$INSIDE_THERMAL_ABSORPTANCE[peer_rows]
        )
    }
    self_rows <- collapse::whichv(
        object$BOUNDARY == "Surface" & object$NAME == object$BOUNDARY_OBJECT,
        TRUE
    )
    if (length(self_rows) > 0L) {
        data.table::set(
            object,
            self_rows,
            "OUTSIDE_SOLAR_ABSORPTANCE",
            object$INSIDE_SOLAR_ABSORPTANCE[self_rows]
        )
        data.table::set(
            object,
            self_rows,
            "OUTSIDE_THERMAL_ABSORPTANCE",
            object$INSIDE_THERMAL_ABSORPTANCE[self_rows]
        )
    }
    ground_rows <- collapse::whichv(object$BOUNDARY, "Ground")
    if (length(ground_rows) > 0L) {
        for (field in outside_fields) {
            data.table::set(object, ground_rows, field, NA_real_)
        }
    }
    has_outside <- is.finite(object$OUTSIDE_SOLAR_ABSORPTANCE) &
        is.finite(object$OUTSIDE_THERMAL_ABSORPTANCE)
    surface_property__format_construction_names(object, has_outside)

    match_idx <- collapse::fmatch(surface$OUTPUT_ID, object$OUTPUT_ID)
    for (field in c(
        "BASE_CONSTRUCTION",
        "CONSTRUCTION",
        "INSIDE_SOLAR_ABSORPTANCE",
        "INSIDE_THERMAL_ABSORPTANCE",
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE"
    )) {
        data.table::set(surface, NULL, field, object[[field]][match_idx])
    }
    surface
}

# Assign deterministic construction variants for opaque subsurface faces (doors)
# using the same thermal clamping and construction-name formatting rules.
surface_property__assign_subsurface_constructions <- function(subsurface) {
    property_fields <- c(
        "SIDE1_SOLAR_ABSORPTANCE",
        "SIDE1_THERMAL_ABSORPTANCE",
        "SIDE2_SOLAR_ABSORPTANCE",
        "SIDE2_THERMAL_ABSORPTANCE"
    )
    if (!all(property_fields %in% names(subsurface))) {
        return(subsurface)
    }

    subsurface <- data.table::copy(subsurface)
    dt_force_numeric(subsurface, property_fields)
    side1 <- subsurface$SIDE == 1L
    data.table::set(
        subsurface,
        NULL,
        "INSIDE_SOLAR_ABSORPTANCE",
        data.table::fifelse(
            side1,
            subsurface$SIDE1_SOLAR_ABSORPTANCE,
            subsurface$SIDE2_SOLAR_ABSORPTANCE
        )
    )
    data.table::set(
        subsurface,
        NULL,
        "INSIDE_THERMAL_ABSORPTANCE",
        data.table::fifelse(
            side1,
            subsurface$SIDE1_THERMAL_ABSORPTANCE,
            subsurface$SIDE2_THERMAL_ABSORPTANCE
        )
    )
    data.table::set(
        subsurface,
        NULL,
        "OUTSIDE_SOLAR_ABSORPTANCE",
        data.table::fifelse(
            side1,
            subsurface$SIDE2_SOLAR_ABSORPTANCE,
            subsurface$SIDE1_SOLAR_ABSORPTANCE
        )
    )
    data.table::set(
        subsurface,
        NULL,
        "OUTSIDE_THERMAL_ABSORPTANCE",
        data.table::fifelse(
            side1,
            subsurface$SIDE2_THERMAL_ABSORPTANCE,
            subsurface$SIDE1_THERMAL_ABSORPTANCE
        )
    )

    values <- c(
        subsurface$INSIDE_SOLAR_ABSORPTANCE,
        subsurface$INSIDE_THERMAL_ABSORPTANCE,
        subsurface$OUTSIDE_SOLAR_ABSORPTANCE,
        subsurface$OUTSIDE_THERMAL_ABSORPTANCE
    )
    if (any(!is.finite(values) | values < 0.0 | values > 1.0)) {
        abort("Invalid DeST subsurface absorptance or blackness.")
    }

    surface_property__clamp_thermal_absorptance(
        subsurface,
        c("INSIDE_THERMAL_ABSORPTANCE", "OUTSIDE_THERMAL_ABSORPTANCE")
    )
    surface_property__format_construction_names(
        subsurface,
        rep(TRUE, nrow(subsurface))
    )
    subsurface
}

# Validate fixed film coefficients on every exported opaque surface or final
# subsurface piece before emitting SurfaceProperty:ConvectionCoefficients.
surface_property__convection_table <- function(
    dt,
    kind = c("surface", "subsurface")
) {
    kind <- match.arg(kind)
    if (kind == "surface") {
        object <- surface_property__object_table(dt)
        id_col <- "OUTPUT_ID"
        is_outside <- object$BOUNDARY == "Outdoors"
    } else {
        fields <- c(
            "OUTPUT_PART_ID",
            "NAME",
            "INTERZONE",
            "INSIDE_CONVECTION_COEFFICIENT",
            "OUTSIDE_CONVECTION_COEFFICIENT"
        )
        checkmate::assert_subset(fields, names(dt))
        object <- unique(dt[, fields, with = FALSE])
        id_col <- "OUTPUT_PART_ID"
        if (collapse::any_duplicated(object[[id_col]])) {
            duplicate <- collapse::funique(
                object[[id_col]][collapse::fduplicated(
                    object[[id_col]],
                    all = TRUE
                )]
            )
            abort(sprintf(
                "Exported DeST subsurface(s) have inconsistent convection coefficients: %s.",
                paste(utils::head(duplicate, 10L), collapse = ", ")
            ))
        }
        dt_force_numeric(
            object,
            c(
                "INSIDE_CONVECTION_COEFFICIENT",
                "OUTSIDE_CONVECTION_COEFFICIENT"
            )
        )
        is_outside <- !object$INTERZONE
    }

    min_coef <- EP_SURFACE_PROP$convection_min
    invalid_inside <- object[[id_col]][
        !is.finite(object$INSIDE_CONVECTION_COEFFICIENT) |
            object$INSIDE_CONVECTION_COEFFICIENT < min_coef
    ]
    invalid_outside <- object[[id_col]][
        is_outside &
            (!is.finite(object$OUTSIDE_CONVECTION_COEFFICIENT) |
                object$OUTSIDE_CONVECTION_COEFFICIENT < min_coef)
    ]
    invalid <- collapse::funique(c(invalid_inside, invalid_outside))
    if (length(invalid) > 0L) {
        abort(sprintf(
            "Invalid DeST %s convection coefficients for %s(s): %s.",
            kind,
            kind,
            paste(utils::head(invalid, 10L), collapse = ", ")
        ))
    }

    list(object = object, is_outside = is_outside)
}

# Convert DeST fixed room-side and outdoor-side film coefficients into one
# SurfaceProperty:ConvectionCoefficients value list per exported surface/piece.
surface_property__convection_values <- function(
    dt,
    kind = c("surface", "subsurface")
) {
    checked <- surface_property__convection_table(dt, kind = kind)
    object <- checked$object
    is_outside <- checked$is_outside
    surf_names <- object$NAME
    inside <- object$INSIDE_CONVECTION_COEFFICIENT
    outside <- object$OUTSIDE_CONVECTION_COEFFICIENT

    lapply(seq_len(nrow(object)), function(index) {
        value <- list(
            surface_name = surf_names[[index]],
            convection_coefficient_1_location = "Inside",
            convection_coefficient_1_type = "Value",
            convection_coefficient_1 = inside[[index]]
        )
        # Each interzone copy already represents its own room-facing film. An
        # exterior coefficient is required only for an outdoor-facing face.
        if (is_outside[[index]]) {
            value <- c(
                value,
                list(
                    convection_coefficient_2_location = "Outside",
                    convection_coefficient_2_type = "Value",
                    convection_coefficient_2 = outside[[index]]
                )
            )
        }
        value
    })
}

# Build the long field table expected by conv__load() for all opaque-surface or
# subsurface SurfaceProperty:ConvectionCoefficients objects in one vectorized pass.
surface_property__convection_records <- function(
    dt,
    kind = c("surface", "subsurface")
) {
    checked <- surface_property__convection_table(dt, kind = kind)
    object <- checked$object
    n_obj <- nrow(object)
    if (n_obj == 0L) {
        return(data.table::data.table())
    }
    ids <- seq_len(n_obj)
    out_idx <- collapse::whichv(checked$is_outside, TRUE)
    n_out <- length(out_idx)

    records <- data.table::data.table(
        id = c(rep.int(ids, 4L), rep.int(out_idx, 3L)),
        class = "SurfaceProperty:ConvectionCoefficients",
        index = c(
            rep(c(1L, 2L, 3L, 4L), each = n_obj),
            rep(c(7L, 8L, 9L), each = n_out)
        ),
        value = c(
            as.character(object$NAME),
            rep.int("Inside", n_obj),
            rep.int("Value", n_obj),
            as.character(object$INSIDE_CONVECTION_COEFFICIENT),
            rep.int("Outside", n_out),
            rep.int("Value", n_out),
            as.character(object$OUTSIDE_CONVECTION_COEFFICIENT[out_idx])
        )
    )
    data.table::setorderv(records, c("id", "index"))
    records
}
