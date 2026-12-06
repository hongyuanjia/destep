# Unified surface and subsurface thermal/solar absorptance construction-variant
# assignment, exposed-layer cloning, and fixed convection-coefficient builders.

# Append EnergyPlus's reverse-construction suffix for faces whose layer order
# runs opposite to the DeST source stack, preserving NA names unchanged.
surface_property__reverse_construction_name <- function(
    name,
    is_reversed = TRUE
) {
    if (length(name) == 0L) {
        return(character())
    }
    if (length(is_reversed) == 1L) {
        is_reversed <- rep_len(is_reversed, length(name))
    }
    out <- as.character(name)
    idx <- which(!is.na(out) & !is.na(is_reversed) & is_reversed)
    if (length(idx) > 0L) {
        out[idx] <- paste0(out[idx], EP_SURFACE_PROP$reverse_suffix)
    }
    out
}

# Return the minimal schema identifying an exposed-face construction variant.
surface_property__spec_columns <- function() {
    c(
        "BASE_CONSTRUCTION",
        "CONSTRUCTION",
        "INSIDE_SOLAR_ABSORPTANCE",
        "INSIDE_THERMAL_ABSORPTANCE",
        "OUTSIDE_SOLAR_ABSORPTANCE",
        "OUTSIDE_THERMAL_ABSORPTANCE"
    )
}

# Extract the minimal deduplicated exposed-face property specification table
# from converted surface and door geometry tables (or an existing spec table).
# Filtering and projecting before binding avoids copying vertex columns.
surface_property__extract_specs <- function(
    surface_table = NULL,
    door_table = NULL
) {
    cols <- surface_property__spec_columns()
    empty_spec <- function() {
        data.table::data.table(
            BASE_CONSTRUCTION = character(),
            CONSTRUCTION = character(),
            INSIDE_SOLAR_ABSORPTANCE = double(),
            INSIDE_THERMAL_ABSORPTANCE = double(),
            OUTSIDE_SOLAR_ABSORPTANCE = double(),
            OUTSIDE_THERMAL_ABSORPTANCE = double()
        )
    }
    extract_one <- function(tbl) {
        if (
            is.null(tbl) ||
                nrow(tbl) == 0L ||
                !"BASE_CONSTRUCTION" %in% names(tbl)
        ) {
            return(NULL)
        }
        missing <- setdiff(cols, names(tbl))
        if (length(missing) > 0L) {
            abort(sprintf(
                "Surface property specification fields are missing: %s.",
                paste(missing, collapse = ", ")
            ))
        }
        changed <- which(tbl$CONSTRUCTION != tbl$BASE_CONSTRUCTION)
        if (length(changed) == 0L) {
            return(NULL)
        }
        unique(collapse::ss(tbl, changed, cols))
    }

    parts <- Filter(
        Negate(is.null),
        list(extract_one(surface_table), extract_one(door_table))
    )
    if (length(parts) == 0L) {
        return(empty_spec())
    }
    if (length(parts) == 1L) {
        return(parts[[1L]])
    }
    unique(data.table::rbindlist(parts, use.names = TRUE))
}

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

# Clone only the exposed layers needed by distinct DeST surface properties.
# Original materials and constructions remain available to windows, doors, or
# other surfaces that do not request the same absorptance tuple.
surface_property__apply_constructions <- function(object, specs) {
    variant <- surface_property__extract_specs(specs)
    n_var <- nrow(variant)
    if (n_var == 0L) {
        return(object)
    }

    material <- data.table::copy(object$material)
    construction <- data.table::copy(object$construction)
    n_orig_mat <- nrow(material)
    n_orig_const <- nrow(construction)

    # Pre-index base construction and material names in O(N) hash environments
    # (-1L marks duplicates) so cloning V variants runs in O(V) with one final
    # rbindlist() per table instead of quadratic repeated scans and copies.
    const_map <- new.env(hash = TRUE, parent = emptyenv())
    const_names <- construction$name
    for (k in seq_len(n_orig_const)) {
        nm <- const_names[[k]]
        if (!is.na(nm) && nzchar(nm)) {
            const_map[[nm]] <- if (
                exists(nm, envir = const_map, inherits = FALSE)
            ) {
                -1L
            } else {
                k
            }
        }
    }
    mat_map <- new.env(hash = TRUE, parent = emptyenv())
    mat_names <- material$MATERIAL_NAME
    for (k in seq_len(n_orig_mat)) {
        nm <- mat_names[[k]]
        if (!is.na(nm) && nzchar(nm)) {
            mat_map[[nm]] <- if (
                exists(nm, envir = mat_map, inherits = FALSE)
            ) {
                -1L
            } else {
                k
            }
        }
    }

    # Preallocate append buffers: each variant adds 1 construction and <= 2 materials.
    max_new_mat <- 2L * n_var
    mat_src_idx <- integer(max_new_mat)
    mat_new_name <- character(max_new_mat)
    mat_new_len <- numeric(max_new_mat)
    mat_new_solar <- numeric(max_new_mat)
    mat_new_thermal <- numeric(max_new_mat)
    n_new_mat <- 0L

    const_src_idx <- integer(n_var)
    const_new_name <- character(n_var)
    const_new_value <- vector("list", n_var)

    v_base <- variant$BASE_CONSTRUCTION
    v_const <- variant$CONSTRUCTION
    v_in_s <- variant$INSIDE_SOLAR_ABSORPTANCE
    v_in_t <- variant$INSIDE_THERMAL_ABSORPTANCE
    v_out_s <- variant$OUTSIDE_SOLAR_ABSORPTANCE
    v_out_t <- variant$OUTSIDE_THERMAL_ABSORPTANCE
    orig_const_values <- construction$value
    orig_mat_lengths <- material$LENGTH

    lookup_map <- function(env, nm) {
        if (is.na(nm) || !nzchar(nm)) {
            return(NULL)
        }
        if (exists(nm, envir = env, inherits = FALSE)) {
            get(nm, envir = env, inherits = FALSE)
        } else {
            NULL
        }
    }

    for (index in seq_len(n_var)) {
        base_const <- v_base[[index]]
        source_index <- lookup_map(const_map, base_const)
        if (is.null(source_index) || source_index < 0L) {
            stop(
                sprintf(
                    "Could not resolve one base construction named '%s'.",
                    base_const
                ),
                call. = FALSE
            )
        }

        source_val <- if (source_index <= n_orig_const) {
            orig_const_values[[source_index]]
        } else {
            const_new_value[[source_index - n_orig_const]]
        }
        layer <- source_val[-1L]
        source_layer <- layer
        in_solar <- v_in_s[[index]]
        in_thermal <- v_in_t[[index]]
        out_solar <- v_out_s[[index]]
        out_thermal <- v_out_t[[index]]
        has_outside <- is.finite(out_solar) && is.finite(out_thermal)
        split_single_layer <- length(layer) == 1L &&
            has_outside &&
            (out_solar != in_solar || out_thermal != in_thermal)
        if (split_single_layer) {
            # Two half-thickness clones preserve total resistance and heat
            # capacity while exposing independent material properties.
            base_name <- source_layer[[1L]]
            material_index <- lookup_map(mat_map, base_name)
            if (is.null(material_index) || material_index < 0L) {
                stop(
                    sprintf(
                        "Could not resolve one base material named '%s'.",
                        base_name
                    ),
                    call. = FALSE
                )
            }
            base_src <- if (material_index <= n_orig_mat) {
                material_index
            } else {
                mat_src_idx[[material_index - n_orig_mat]]
            }
            base_len <- if (material_index <= n_orig_mat) {
                orig_mat_lengths[[material_index]]
            } else {
                mat_new_len[[material_index - n_orig_mat]]
            }
            face_labels <- c("Outside", "Inside")
            face_solar <- c(out_solar, in_solar)
            face_thermal <- c(out_thermal, in_thermal)
            layer <- character(2L)
            for (face_index in 1:2) {
                clone_name <- sprintf(
                    "%s [DeST %s a%.15g-e%.15g]",
                    base_name,
                    face_labels[[face_index]],
                    face_solar[[face_index]],
                    face_thermal[[face_index]]
                )
                if (is.null(lookup_map(mat_map, clone_name))) {
                    n_new_mat <- n_new_mat + 1L
                    mat_src_idx[[n_new_mat]] <- base_src
                    mat_new_name[[n_new_mat]] <- clone_name
                    mat_new_len[[n_new_mat]] <- base_len / 2.0
                    mat_new_solar[[n_new_mat]] <- face_solar[[face_index]]
                    mat_new_thermal[[n_new_mat]] <- face_thermal[[face_index]]
                    mat_map[[clone_name]] <- n_orig_mat + n_new_mat
                }
                layer[[face_index]] <- clone_name
            }
            exposed_pos <- integer()
        } else if (has_outside) {
            exposed_pos <- c(1L, length(layer))
            exposed_solar <- c(out_solar, in_solar)
            exposed_thermal <- c(out_thermal, in_thermal)
        } else {
            exposed_pos <- length(layer)
            exposed_solar <- in_solar
            exposed_thermal <- in_thermal
        }

        for (f_i in seq_along(exposed_pos)) {
            # Read from the immutable source stack because a one-layer
            # construction can expose the same material on both faces.
            pos <- exposed_pos[[f_i]]
            base_name <- source_layer[[pos]]
            material_index <- lookup_map(mat_map, base_name)
            if (is.null(material_index) || material_index < 0L) {
                stop(
                    sprintf(
                        "Could not resolve one base material named '%s'.",
                        base_name
                    ),
                    call. = FALSE
                )
            }
            clone_name <- sprintf(
                "%s [DeST a%.15g-e%.15g]",
                base_name,
                exposed_solar[[f_i]],
                exposed_thermal[[f_i]]
            )
            existing <- lookup_map(mat_map, clone_name)
            if (is.null(existing)) {
                base_src <- if (material_index <= n_orig_mat) {
                    material_index
                } else {
                    mat_src_idx[[material_index - n_orig_mat]]
                }
                base_len <- if (material_index <= n_orig_mat) {
                    orig_mat_lengths[[material_index]]
                } else {
                    mat_new_len[[material_index - n_orig_mat]]
                }
                n_new_mat <- n_new_mat + 1L
                mat_src_idx[[n_new_mat]] <- base_src
                mat_new_name[[n_new_mat]] <- clone_name
                mat_new_len[[n_new_mat]] <- base_len
                mat_new_solar[[n_new_mat]] <- exposed_solar[[f_i]]
                mat_new_thermal[[n_new_mat]] <- exposed_thermal[[f_i]]
                mat_map[[clone_name]] <- n_orig_mat + n_new_mat
            } else if (existing < 0L) {
                stop(
                    sprintf(
                        "Duplicated cloned material name '%s'.",
                        clone_name
                    ),
                    call. = FALSE
                )
            }
            layer[[pos]] <- clone_name
        }

        const_name <- v_const[[index]]
        const_src_idx[[index]] <- if (source_index <= n_orig_const) {
            source_index
        } else {
            const_src_idx[[source_index - n_orig_const]]
        }
        const_new_name[[index]] <- const_name
        const_new_value[[index]] <- c(const_name, layer)
        if (!is.na(const_name) && nzchar(const_name)) {
            const_map[[const_name]] <- if (
                exists(const_name, envir = const_map, inherits = FALSE)
            ) {
                -1L
            } else {
                n_orig_const + index
            }
        }
    }

    if (n_new_mat > 0L) {
        m_seq <- seq_len(n_new_mat)
        added_mat <- collapse::ss(material, mat_src_idx[m_seq])
        data.table::set(added_mat, NULL, "LENGTH", mat_new_len[m_seq])
        data.table::set(added_mat, NULL, "MATERIAL_NAME", mat_new_name[m_seq])
        data.table::set(
            added_mat,
            NULL,
            "SOLAR_ABSORPTANCE",
            mat_new_solar[m_seq]
        )
        data.table::set(
            added_mat,
            NULL,
            "THERMAL_ABSORPTANCE",
            mat_new_thermal[m_seq]
        )
        material <- data.table::rbindlist(
            list(material, added_mat),
            use.names = TRUE,
            fill = TRUE
        )
    }

    added_const <- collapse::ss(construction, const_src_idx)
    data.table::set(added_const, NULL, "name", const_new_name)
    data.table::set(added_const, NULL, "value", const_new_value)
    construction <- data.table::rbindlist(
        list(construction, added_const),
        use.names = TRUE,
        fill = TRUE
    )

    object$material <- material
    object$construction <- construction
    object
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
