# Read active DeST window-shading parameters with their library dimensions.
# Rows with SC == 0 are inactive even when stale SHADING records remain linked.
shading__source_table <- function(dest) {
    required <- list(
        WINDOW = c("ID", "NAME", "SC", "SHADINGID"),
        SHADING = c("ID", "TAO", "ROU", "LIB_SHADING_ID"),
        LIB_SHADING = c(
            "ID",
            "B0",
            "B1",
            "B2",
            "DEG",
            "DIST",
            "W",
            "N",
            "HF",
            "HL",
            "WL",
            "DEGL",
            "HR",
            "WR",
            "DEGR"
        )
    )
    if (!db_has_schema(dest, required)) {
        return(data.table::data.table())
    }

    # Missing type metadata is unknown, never an implicit ordinary overhang.
    # Keep inactive legacy databases readable without inventing a type.
    group_column <- if (db_has_fields(dest, "LIB_SHADING", "GROUP")) {
        "L.[GROUP]"
    } else {
        "NULL"
    }
    shading <- data.table::setDT(DBI::dbGetQuery(
        dest,
        sprintf(
            "
        SELECT
            W.ID AS WINDOW_ID,
            W.NAME AS WINDOW_NAME,
            W.SC,
            W.SHADINGID,
            S.TAO,
            S.ROU,
            S.LIB_SHADING_ID,
            %s AS SHADING_GROUP,
            L.B0,
            L.B1,
            L.B2,
            L.DEG,
            L.DIST,
            L.W,
            L.N,
            L.HF,
            L.HL,
            L.WL,
            L.DEGL,
            L.HR,
            L.WR,
            L.DEGR
        FROM WINDOW W
        LEFT JOIN SHADING S ON W.SHADINGID = S.ID
        LEFT JOIN LIB_SHADING L ON S.LIB_SHADING_ID = L.ID
        WHERE W.SC > 0
        ORDER BY W.ID
    ",
            group_column
        )
    ))
    if (nrow(shading) == 0L) {
        return(shading)
    }

    if (collapse::any_duplicated(shading$WINDOW_ID)) {
        stop(
            "A DeST window must resolve to exactly one active shading definition."
        )
    }
    numeric_fields <- setdiff(names(shading), c("WINDOW_NAME"))
    dt_force_numeric(shading, numeric_fields)
    if (
        anyNA(shading[, setdiff(names(shading), "SHADING_GROUP"), with = FALSE])
    ) {
        stop("An active DeST window shading definition is incomplete.")
    }
    shading
}

# Enforce the limited DeST shading family covered by the current validation
# evidence. Unsupported shapes fail explicitly so conversion cannot silently
# invent them.
shading__validate_parameters <- function(shading, tolerance = 1e-7) {
    if (nrow(shading) == 0L) {
        return(invisible(shading))
    }
    # DIST and N remain stored on ordinary definitions too. Only GROUP
    # identifies the family; louver geometry needs its own conversion rules.
    unsupported_type <- !is.finite(shading$SHADING_GROUP) |
        shading$SHADING_GROUP != DEST_SHADING_GROUP$overhang
    if (any(unsupported_type)) {
        rows <- which(unsupported_type)
        group <- shading$SHADING_GROUP[rows]
        type <- rep("unknown shading type", length(rows))
        type[collapse::whichv(
            group,
            DEST_SHADING_GROUP$fin
        )] <- "horizontal louvers"
        type[collapse::whichv(
            group,
            DEST_SHADING_GROUP$louver
        )] <- "vertical louvers"
        diagnostic <- data.frame(
            window_id = shading$WINDOW_ID[rows],
            window_name = shading$WINDOW_NAME[rows],
            shading_id = shading$SHADINGID[rows],
            library_id = shading$LIB_SHADING_ID[rows],
            group = group,
            type = type
        )
        abort(
            paste0(
                "Unsupported DeST shading type: ",
                paste(
                    sprintf(
                        "%s (window %s '%s', library %s, GROUP=%s)",
                        type,
                        diagnostic$window_id,
                        diagnostic$window_name,
                        diagnostic$library_id,
                        group
                    ),
                    collapse = "; "
                ),
                ". Only ordinary shading (GROUP=0) is currently supported; ",
                "louver conversion is not implemented."
            ),
            class = "destep_unsupported_shading_type",
            shading = diagnostic
        )
    }
    # The opaque-panel reflectance is a bounded fraction. Reject invalid source
    # values instead of silently replacing them with EnergyPlus's default.
    invalid_reflectance <- !is.finite(shading$ROU) |
        shading$ROU < 0 |
        shading$ROU > 1
    if (any(invalid_reflectance)) {
        stop(
            sprintf(
                "Invalid DeST shading reflectance ROU for window(s): %s. Expected a finite value from 0 to 1.",
                paste(shading$WINDOW_NAME[invalid_reflectance], collapse = ", ")
            ),
            call. = FALSE
        )
    }
    unsupported_angle <- rowSums(
        abs(collapse::qM(shading[, c("DEG", "DEGL", "DEGR"), with = FALSE])) >
            tolerance
    ) >
        0L
    non_opaque <- abs(shading$TAO) > tolerance
    nonzero_header_fin <- abs(shading$HF) > tolerance
    asymmetric <- abs(shading$B1 - shading$B2) > tolerance |
        abs(shading$HL - shading$HR) > tolerance |
        abs(shading$WL - shading$WR) > tolerance
    dimensions <- c(
        "B0",
        "B1",
        "B2",
        "DIST",
        "W",
        "N",
        "HF",
        "HL",
        "WL",
        "HR",
        "WR"
    )
    negative <- rowSums(
        collapse::qM(shading[, dimensions, with = FALSE]) < -tolerance
    ) >
        0L
    inconsistent_fin <- xor(
        shading$HL > tolerance,
        shading$WL > tolerance
    ) |
        xor(shading$HR > tolerance, shading$WR > tolerance)
    empty <- shading$W <= tolerance &
        shading$WL <= tolerance &
        shading$WR <= tolerance
    unsupported <- unsupported_angle |
        non_opaque |
        nonzero_header_fin |
        asymmetric |
        negative |
        inconsistent_fin |
        empty
    if (any(unsupported)) {
        stop(
            sprintf(
                paste(
                    "Unsupported DeST window shading geometry for window(s): %s.",
                    "Only opaque, symmetric, zero-rotation overhangs and side fins",
                    "on one axis-aligned window are currently validated."
                ),
                paste(shading$WINDOW_NAME[unsupported], collapse = ", ")
            ),
            call. = FALSE
        )
    }
    invisible(shading)
}

# Pack an N x 3 vertex matrix into EnergyPlus extensible vertex_*_coordinate
# fields on an existing object value list.
shading__pack_vertices <- function(value, vertices) {
    n_verts <- nrow(vertices)
    axes <- c("x", "y", "z")
    for (vertex in seq_len(n_verts)) {
        for (axis in seq_len(3L)) {
            value[[paste0(
                "vertex_",
                vertex,
                "_",
                axes[[axis]],
                "_coordinate"
            )]] <- vertices[vertex, axis]
        }
    }
    value
}

# Package one four-vertex shading polygon as EnergyPlus extensible fields.
shading__object_values <- function(name, base_surface, vertices) {
    shading__pack_vertices(
        list(
            name = name,
            base_surface_name = base_surface,
            transmittance_schedule_name = "",
            number_of_vertices = 4L
        ),
        vertices
    )
}

# Build the validated EnergyPlus overhang and symmetric side-fin polygons for
# one final, unsplit exterior window.
shading__window_objects <- function(window, parameter, profile) {
    tolerance <- profile$intersection
    coordinates <- collapse::qM(
        window[, c("POINT_X", "POINT_Y", "POINT_Z"), with = FALSE]
    )
    spreads <- apply(coordinates[, 1:2, drop = FALSE], 2L, function(x) {
        diff(range(x))
    })
    plane_axis <- which(spreads <= tolerance)
    frame <- geom__polygon_frame(window, profile$normal_magnitude)
    vertical <- frame$valid && abs(frame$normal[[3L]]) <= profile$angle
    if (length(plane_axis) != 1L || !vertical) {
        stop(
            sprintf(
                "DeST shading for window '%s' requires one axis-aligned vertical polygon.",
                parameter$WINDOW_NAME
            ),
            call. = FALSE
        )
    }

    span_axis <- setdiff(1:2, plane_axis)
    outward <- sign(frame$normal[[plane_axis]])
    if (outward == 0.0) {
        stop(
            "Could not determine the outward direction of a shaded DeST window."
        )
    }
    plane <- coordinates[1L, plane_axis]
    span <- range(coordinates[, span_axis])
    top <- max(coordinates[, 3L]) + parameter$B0
    objects <- list()
    panels <- list()
    provenance <- list()

    # The overhang spans the window plus equal side extensions and projects W.
    if (parameter$W > tolerance) {
        low <- span[[1L]] - parameter$B1
        high <- span[[2L]] + parameter$B2
        wall_low <- wall_high <- outside_low <- outside_high <- c(0, 0, top)
        wall_low[[plane_axis]] <- wall_high[[plane_axis]] <- plane
        outside_low[[plane_axis]] <- outside_high[[plane_axis]] <-
            plane + outward * parameter$W
        wall_low[[span_axis]] <- outside_low[[span_axis]] <- low
        wall_high[[span_axis]] <- outside_high[[span_axis]] <- high
        vertices <- rbind(outside_low, wall_low, wall_high, outside_high)
        name <- paste(window$NAME[[1L]], "DeST Overhang")
        base_surface <- window$SURFACE_NAME[[1L]]
        objects[[length(objects) + 1L]] <- shading__object_values(
            name,
            base_surface,
            vertices
        )
        panels[[length(panels) + 1L]] <- list(
            name = name,
            base_surface = base_surface,
            vertices = vertices
        )
        provenance[[length(provenance) + 1L]] <- data.table::data.table(
            WINDOW_ID = parameter$WINDOW_ID,
            WINDOW_NAME = window$NAME[[1L]],
            SHADING_NAME = name,
            KIND = "overhang"
        )
    }

    # Equal DeST left/right fin dimensions are emitted on both span boundaries.
    for (side in c("low", "high")) {
        depth <- if (side == "low") parameter$WL else parameter$WR
        height <- if (side == "low") parameter$HL else parameter$HR
        if (depth <= tolerance || height <= tolerance) {
            next
        }
        span_value <- if (side == "low") span[[1L]] else span[[2L]]
        bottom <- top - height
        wall_top <- wall_bottom <- outside_top <- outside_bottom <- c(0, 0, 0)
        wall_top[[plane_axis]] <- wall_bottom[[plane_axis]] <- plane
        outside_top[[plane_axis]] <- outside_bottom[[plane_axis]] <-
            plane + outward * depth
        wall_top[[span_axis]] <- wall_bottom[[span_axis]] <- span_value
        outside_top[[span_axis]] <- outside_bottom[[span_axis]] <- span_value
        wall_top[[3L]] <- outside_top[[3L]] <- top
        wall_bottom[[3L]] <- outside_bottom[[3L]] <- bottom
        vertices <- rbind(outside_top, outside_bottom, wall_bottom, wall_top)
        label <- if (side == "low") "Low Fin" else "High Fin"
        name <- paste(window$NAME[[1L]], "DeST", label)
        base_surface <- window$SURFACE_NAME[[1L]]
        objects[[length(objects) + 1L]] <- shading__object_values(
            name,
            base_surface,
            vertices
        )
        panels[[length(panels) + 1L]] <- list(
            name = name,
            base_surface = base_surface,
            vertices = vertices
        )
        provenance[[length(provenance) + 1L]] <- data.table::data.table(
            WINDOW_ID = parameter$WINDOW_ID,
            WINDOW_NAME = window$NAME[[1L]],
            SHADING_NAME = name,
            KIND = paste0(side, "_fin")
        )
    }
    list(objects = objects, panels = panels, provenance = provenance)
}

# Expand a batch of shading polygons (Shading:Zone:Detailed when base_surfaces
# is supplied, Shading:Building:Detailed otherwise) through one conv__load()
# long-table pass, avoiding per-object extensible field expansion overhead.
shading__load_polygons <- function(
    dest,
    ep,
    class,
    names,
    coords_list,
    base_surfaces = NULL
) {
    n_obj <- length(names)
    if (n_obj == 0L) {
        return(NULL)
    }
    n_verts <- vapply(coords_list, nrow, integer(1L))
    has_base <- !is.null(base_surfaces)
    n_header <- if (has_base) 4L else 3L
    field_counts <- n_header + 3L * n_verts

    all_coords <- do.call(rbind, coords_list)
    coord_str <- sprintf("%.17g", as.vector(t(all_coords)))

    total_fields <- sum(field_counts)
    offsets <- cumsum(c(0L, field_counts[-n_obj]))
    values <- character(total_fields)
    values[offsets + 1L] <- names
    if (has_base) {
        values[offsets + 2L] <- base_surfaces
        values[offsets + 3L] <- ""
        values[offsets + 4L] <- as.character(n_verts)
    } else {
        values[offsets + 2L] <- ""
        values[offsets + 3L] <- as.character(n_verts)
    }
    vert_slots <- rep.int(offsets + n_header, 3L * n_verts) +
        sequence(3L * n_verts)
    values[vert_slots] <- coord_str

    records <- data.table::data.table(
        id = rep.int(seq_len(n_obj), field_counts),
        class = rep.int(class, total_fields),
        name = rep.int(names, field_counts),
        index = sequence(field_counts),
        value = values
    )
    conv__load(dest, ep, records)
}

# Read standalone/neighbor shading polygons (SURFACE.TYPE = 3) whose OF_SHADING
# is not referenced by any WINDOW.SHADINGID (including inactive windows so stale
# window-attached shades are never double-counted as standalone building shades).
shading__standalone_source_table <- function(dest) {
    empty <- list(
        data = data.table::data.table(),
        has_shading_tbl = FALSE,
        has_shading_tao = FALSE,
        has_shading_rou = FALSE
    )
    if (!db_has_schema(dest, list(SURFACE = c("SURFACE_ID", "TYPE")))) {
        return(empty)
    }

    has_of_shading <- db_has_fields(dest, "SURFACE", "OF_SHADING")
    has_window_shading <- db_has_schema(dest, list(WINDOW = "SHADINGID"))
    exclude_window_sql <- if (has_of_shading && has_window_shading) {
        paste(
            "AND (S.OF_SHADING IS NULL OR S.OF_SHADING = 0",
            "OR S.OF_SHADING NOT IN (",
            "SELECT SHADINGID FROM WINDOW",
            "WHERE SHADINGID IS NOT NULL AND SHADINGID != 0",
            "))"
        )
    } else {
        ""
    }

    probe <- DBI::dbGetQuery(
        dest,
        sprintf(
            "SELECT S.SURFACE_ID FROM SURFACE S WHERE S.TYPE = %d %s LIMIT 1",
            DEST_SURFACE_TYPE$shading,
            exclude_window_sql
        )
    )
    if (nrow(probe) == 0L) {
        return(empty)
    }

    db_assert_schema(
        dest,
        list(
            SURFACE = c("SURFACE_ID", "TYPE", "GEOMETRY"),
            GEOMETRY = c("GEOMETRY_ID", "BOUNDARY_LOOP_ID"),
            LOOP_POINT = c("LOOP_ID", "POINT_NO", "POINT"),
            POINT = c("POINT_ID", "X", "Y", "Z")
        ),
        context = "Standalone DeST shading requires stored shading geometry"
    )

    surf_name_expr <- if (db_has_fields(dest, "SURFACE", "NAME")) {
        "S.NAME"
    } else {
        "NULL"
    }
    of_shading_expr <- if (has_of_shading) "S.OF_SHADING" else "0"
    has_shading_tbl <- db_has_schema(dest, list(SHADING = "ID"))
    has_shading_tao <- has_shading_tbl && db_has_fields(dest, "SHADING", "TAO")
    has_shading_rou <- has_shading_tbl && db_has_fields(dest, "SHADING", "ROU")
    if (has_shading_tbl && has_of_shading) {
        sh_id_expr <- "SH.ID"
        sh_name_expr <- if (db_has_fields(dest, "SHADING", "NAME")) {
            "SH.NAME"
        } else {
            "NULL"
        }
        sh_tao_expr <- if (has_shading_tao) "SH.TAO" else "NULL"
        sh_rou_expr <- if (has_shading_rou) "SH.ROU" else "NULL"
        sh_join <- "LEFT JOIN SHADING SH ON S.OF_SHADING = SH.ID"
    } else {
        sh_id_expr <- "NULL"
        sh_name_expr <- "NULL"
        sh_tao_expr <- "NULL"
        sh_rou_expr <- "NULL"
        sh_join <- ""
    }

    standalone <- data.table::setDT(DBI::dbGetQuery(
        dest,
        sprintf(
            "
        SELECT
            S.SURFACE_ID,
            %s AS SURFACE_NAME,
            %s AS OF_SHADING,
            %s AS SHADING_ROW_ID,
            %s AS SHADING_RECORD_NAME,
            %s AS TAO,
            %s AS ROU,
            L.POINT_NO,
            P.X AS POINT_X,
            P.Y AS POINT_Y,
            P.Z AS POINT_Z
        FROM SURFACE S
        %s
        %s
        WHERE S.TYPE = %d
        %s
        ORDER BY S.SURFACE_ID, L.POINT_NO
    ",
            surf_name_expr,
            of_shading_expr,
            sh_id_expr,
            sh_name_expr,
            sh_tao_expr,
            sh_rou_expr,
            sh_join,
            sql__plane_loop_points_joins(
                geom_col = "S.GEOMETRY",
                join = "LEFT"
            ),
            DEST_SURFACE_TYPE$shading,
            exclude_window_sql
        )
    ))
    if (nrow(standalone) == 0L) {
        return(empty)
    }

    dt_force_numeric(
        standalone,
        c(
            "SURFACE_ID",
            "OF_SHADING",
            "SHADING_ROW_ID",
            "TAO",
            "ROU",
            "POINT_NO",
            "POINT_X",
            "POINT_Y",
            "POINT_Z"
        )
    )
    data.table::set(
        standalone,
        NULL,
        "SURFACE_ID",
        as.integer(standalone$SURFACE_ID)
    )
    data.table::set(
        standalone,
        NULL,
        "OF_SHADING",
        as.integer(standalone$OF_SHADING)
    )
    data.table::set(
        standalone,
        NULL,
        "SURFACE_NAME",
        as.character(standalone$SURFACE_NAME)
    )
    data.table::set(
        standalone,
        NULL,
        "SHADING_RECORD_NAME",
        as.character(standalone$SHADING_RECORD_NAME)
    )
    list(
        data = standalone,
        has_shading_tbl = has_shading_tbl && has_of_shading,
        has_shading_tao = has_shading_tao && has_of_shading,
        has_shading_rou = has_shading_rou && has_of_shading
    )
}

# Build deterministic, unique Shading:Building:Detailed names for standalone
# shading polygons while avoiding collisions with window-attached shades.
shading__standalone_names <- function(meta, existing = character()) {
    surf_name <- meta$SURFACE_NAME
    shad_name <- meta$SHADING_RECORD_NAME
    surf_valid <- !is.na(surf_name) & nzchar(surf_name) & surf_name != "."
    shad_valid <- !is.na(shad_name) & nzchar(shad_name) & shad_name != "."
    surf_generic <- surf_valid & grepl("^Surface( [0-9]+)?$", surf_name)

    candidates <- sprintf("Standalone Shading %d", meta$SURFACE_ID)
    use_surf <- surf_valid & !(shad_valid & surf_generic)
    candidates[use_surf] <- surf_name[use_surf]
    use_shad <- shad_valid & (!surf_valid | surf_generic)
    candidates[use_shad] <- shad_name[use_shad]

    reserve_unique_names(candidates, existing = existing)
}

# Validate standalone shading metadata (dangling SHADING links, opaque-only TAO,
# bounded ROU) and emit Shading:Building:Detailed objects from validated planar
# polygons.
shading__standalone_convert <- function(
    dest,
    ep,
    standalone_source,
    profile,
    existing_names = character(),
    tolerance = 1e-7
) {
    standalone <- standalone_source$data
    if (nrow(standalone) == 0L) {
        return(NULL)
    }

    g <- collapse::GRP(standalone$SURFACE_ID, sort = FALSE)
    starts <- g$group.starts
    meta <- collapse::ss(
        standalone,
        starts,
        c(
            "SURFACE_ID",
            "SURFACE_NAME",
            "OF_SHADING",
            "SHADING_ROW_ID",
            "SHADING_RECORD_NAME",
            "TAO",
            "ROU"
        )
    )

    has_shading_tbl <- isTRUE(standalone_source$has_shading_tbl)
    has_shading_tao <- isTRUE(standalone_source$has_shading_tao)
    has_shading_rou <- isTRUE(standalone_source$has_shading_rou)

    if (has_shading_tbl) {
        missing_link <- !is.na(meta$OF_SHADING) &
            meta$OF_SHADING != 0L &
            is.na(meta$SHADING_ROW_ID)
        if (any(missing_link)) {
            rows <- which(missing_link)
            diagnostic <- data.frame(
                surface_id = meta$SURFACE_ID[rows],
                surface_name = meta$SURFACE_NAME[rows],
                shading_id = meta$OF_SHADING[rows]
            )
            abort(
                sprintf(
                    "Standalone DeST shading surface(s) reference missing SHADING record(s): %s.",
                    paste(
                        sprintf(
                            "surface %s (OF_SHADING=%s)",
                            diagnostic$surface_id,
                            diagnostic$shading_id
                        ),
                        collapse = "; "
                    )
                ),
                class = "destep_invalid_standalone_shading",
                shading = diagnostic
            )
        }
    }

    linked <- !is.na(meta$SHADING_ROW_ID)
    non_opaque <- if (has_shading_tao) {
        linked & (!is.finite(meta$TAO) | abs(meta$TAO) > tolerance)
    } else {
        !is.na(meta$TAO) & (!is.finite(meta$TAO) | abs(meta$TAO) > tolerance)
    }
    if (any(non_opaque)) {
        rows <- which(non_opaque)
        diagnostic <- data.frame(
            surface_id = meta$SURFACE_ID[rows],
            surface_name = meta$SURFACE_NAME[rows],
            shading_id = meta$OF_SHADING[rows],
            tao = meta$TAO[rows]
        )
        abort(
            paste0(
                "Unsupported translucent standalone DeST shading: ",
                paste(
                    sprintf(
                        "surface %s (OF_SHADING=%s, TAO=%s)",
                        diagnostic$surface_id,
                        diagnostic$shading_id,
                        diagnostic$tao
                    ),
                    collapse = "; "
                ),
                ". Only opaque standalone shading (TAO=0) is currently supported."
            ),
            class = "destep_unsupported_standalone_shading",
            shading = diagnostic
        )
    }

    if (has_shading_rou) {
        invalid_rou <- linked &
            (!is.finite(meta$ROU) | meta$ROU < 0 | meta$ROU > 1)
        if (any(invalid_rou)) {
            rows <- which(invalid_rou)
            stop(
                sprintf(
                    "Invalid DeST shading reflectance ROU for standalone shading surface(s): %s. Expected a finite value from 0 to 1.",
                    paste(meta$SURFACE_ID[rows], collapse = ", ")
                ),
                call. = FALSE
            )
        }
    }

    shading_names <- shading__standalone_names(meta, existing = existing_names)
    row_groups <- collapse::gsplit(seq_len(nrow(standalone)), g)
    n_surfaces <- nrow(meta)
    coords_list <- vector("list", n_surfaces)

    for (i in seq_len(n_surfaces)) {
        idx <- row_groups[[i]]
        pts <- collapse::ss(
            standalone,
            idx,
            c("POINT_NO", "POINT_X", "POINT_Y", "POINT_Z")
        )
        surface_id <- meta$SURFACE_ID[[i]]
        label <- shading_names[[i]]
        invalid_geom <- nrow(pts) < 3L ||
            anyNA(pts) ||
            collapse::any_duplicated(pts$POINT_NO)
        coords <- if (!invalid_geom) {
            collapse::qM(pts[,
                c("POINT_X", "POINT_Y", "POINT_Z"),
                with = FALSE
            ])
        }
        if (!invalid_geom && !all(is.finite(coords))) {
            invalid_geom <- TRUE
        }
        if (!invalid_geom) {
            frame <- geom__polygon_frame(coords, profile$normal_magnitude)
            if (
                !frame$valid ||
                    !is.finite(frame$area) ||
                    frame$area <= profile$area ||
                    !is.finite(frame$planarity_error) ||
                    frame$planarity_error > profile$planarity_distance
            ) {
                invalid_geom <- TRUE
            }
        }
        if (invalid_geom) {
            abort(
                sprintf(
                    "Invalid standalone DeST shading polygon for surface %d ('%s'): expected a finite, non-degenerate planar polygon with at least 3 distinct vertices.",
                    surface_id,
                    label
                ),
                class = "destep_invalid_standalone_shading_geometry",
                surface_id = surface_id
            )
        }
        coords_list[[i]] <- coords
    }

    reflectance <- rep(NA_real_, n_surfaces)
    if (has_shading_rou) {
        reflectance[linked] <- meta$ROU[linked]
    }
    provenance <- data.table::data.table(
        WINDOW_ID = rep(NA_integer_, n_surfaces),
        WINDOW_NAME = rep(NA_character_, n_surfaces),
        SURFACE_ID = meta$SURFACE_ID,
        SHADING_ID = meta$OF_SHADING,
        SHADING_NAME = shading_names,
        KIND = rep("standalone", n_surfaces),
        SOLAR_REFLECTANCE = reflectance
    )
    list(
        geometry = shading__load_polygons(
            dest,
            ep,
            "Shading:Building:Detailed",
            shading_names,
            coords_list
        ),
        provenance = provenance
    )
}

# Preserve the scalar reflectance of validated opaque panels as diffuse solar
# reflectance. No glazed/specular fraction or visible reflectance is inferred;
# reflection calculations are still selected by the Building solar method.
shading__reflectance_objects <- function(dest, ep, provenance) {
    if (nrow(provenance) == 0L) {
        return(NULL)
    }
    has_refl <- which(is.finite(provenance$SOLAR_REFLECTANCE))
    if (length(has_refl) == 0L) {
        return(NULL)
    }
    conv__add(
        dest,
        ep,
        "ShadingProperty:Reflectance" := list(
            shading_surface_name = provenance$SHADING_NAME[has_refl],
            diffuse_solar_reflectance_of_unglazed_part_of_shading_surface = provenance$SOLAR_REFLECTANCE[
                has_refl
            ],
            fraction_of_shading_surface_that_is_glazed = 0.0
        )
    )
}

# Convert both the validated active WINDOW -> SHADING -> LIB_SHADING chain
# (Shading:Zone:Detailed) and standalone opaque shading polygons
# (SURFACE.TYPE = 3 not attached to WINDOW.SHADINGID -> Shading:Building:Detailed).
shading__convert <- function(
    dest,
    ep,
    window = NULL,
    geometry_profile = eplus_geom__profile(ep$version()),
    existing_names = character()
) {
    shading <- shading__source_table(dest)
    standalone_source <- shading__standalone_source_table(dest)
    if (nrow(shading) == 0L && nrow(standalone_source$data) == 0L) {
        return(NULL)
    }

    zone_geometry <- NULL
    window_provenance <- data.table::data.table()
    if (nrow(shading) > 0L) {
        shading__validate_parameters(shading)
        if (is.null(window) || nrow(window) == 0L) {
            stop(
                "Active DeST window shading could not resolve a converted window."
            )
        }

        mapped <- window[
            shading,
            on = c("ID" = "WINDOW_ID"),
            nomatch = 0L,
            allow.cartesian = TRUE
        ]
        resolved <- collapse::funique(mapped$ID)
        missing <- shading$WINDOW_NAME[!shading$WINDOW_ID %in% resolved]
        if (length(missing) > 0L) {
            stop(
                sprintf(
                    "Active DeST shading could not resolve exterior window(s): %s.",
                    paste(missing, collapse = ", ")
                ),
                call. = FALSE
            )
        }
        invalid_window <- collapse::funique(
            mapped$WINDOW_NAME[mapped$INTERZONE | mapped$PART_COUNT != 1L]
        )
        if (length(invalid_window) > 0L) {
            stop(
                sprintf(
                    paste(
                        "Unsupported DeST shading host for window(s): %s.",
                        "Only one-piece exterior windows are currently validated."
                    ),
                    paste(invalid_window, collapse = ", ")
                ),
                call. = FALSE
            )
        }

        stored_geometry <- shading__index_stored_geometry(
            shading__stored_geometry(dest)
        )
        built <- mapped[,
            {
                parameter <- collapse::ss(
                    shading,
                    collapse::fmatch(.SD$ID[[1L]], shading$WINDOW_ID)
                )
                objects <- shading__window_objects(
                    .SD,
                    parameter,
                    geometry_profile
                )
                shading__check_stored_geometry(
                    .SD,
                    parameter,
                    objects$objects,
                    stored_geometry,
                    geometry_profile
                )
                list(result = list(objects))
            },
            by = "OUTPUT_PART_ID"
        ]$result
        panels <- unlist(lapply(built, `[[`, "panels"), recursive = FALSE)
        window_provenance <- data.table::rbindlist(
            unlist(lapply(built, `[[`, "provenance"), recursive = FALSE),
            fill = TRUE
        )
        assert_unique_name(window_provenance$SHADING_NAME, "window shading")
        win_idx <- collapse::fmatch(
            window_provenance$WINDOW_ID,
            shading$WINDOW_ID
        )
        data.table::set(
            window_provenance,
            NULL,
            "SURFACE_ID",
            rep(NA_integer_, nrow(window_provenance))
        )
        data.table::set(
            window_provenance,
            NULL,
            "SHADING_ID",
            as.integer(shading$SHADINGID[win_idx])
        )
        # Emit the property on every generated piece, including both side fins.
        # It remains an ordinary input object in either conversion preset.
        data.table::set(
            window_provenance,
            NULL,
            "SOLAR_REFLECTANCE",
            shading$ROU[win_idx]
        )
        zone_geometry <- shading__load_polygons(
            dest,
            ep,
            "Shading:Zone:Detailed",
            names = vapply(panels, .subset2, character(1L), "name"),
            coords_list = lapply(panels, .subset2, "vertices"),
            base_surfaces = vapply(
                panels,
                .subset2,
                character(1L),
                "base_surface"
            )
        )
    }

    # Reserve against the full EnergyPlus AllShadingAndHTSurfNames namespace:
    # caller-provided surface/subsurface names, already-loaded IDF surfaces, and
    # window-attached shades emitted above.
    idf_surface_classes <- intersect(
        c(
            "BuildingSurface:Detailed",
            "FenestrationSurface:Detailed",
            "Shading:Zone:Detailed",
            "Shading:Building:Detailed"
        ),
        ep$class_name()
    )
    idf_existing <- if (length(idf_surface_classes) > 0L) {
        un_list(ep$object_name(class = idf_surface_classes), recursive = TRUE)
    } else {
        character()
    }
    reserved_names <- unique(c(
        existing_names,
        idf_existing,
        if (!is.null(window) && "NAME" %in% names(window)) {
            unique(window$NAME)
        },
        if (nrow(window_provenance) > 0L) {
            window_provenance$SHADING_NAME
        }
    ))
    standalone <- shading__standalone_convert(
        dest,
        ep,
        standalone_source,
        geometry_profile,
        existing_names = reserved_names
    )

    provenance <- data.table::rbindlist(
        Filter(
            function(dt) !is.null(dt) && nrow(dt) > 0L,
            list(
                window_provenance,
                if (!is.null(standalone)) standalone$provenance
            )
        ),
        use.names = TRUE,
        fill = TRUE
    )
    assert_unique_name(provenance$SHADING_NAME, "shading")

    out <- conv__combine_outputs(
        list(
            geometry = zone_geometry,
            building_geometry = if (!is.null(standalone)) standalone$geometry,
            reflectance = shading__reflectance_objects(
                dest,
                ep,
                provenance
            )
        )
    )
    conv__result(
        objects = out,
        facts = list(table = provenance)
    )
}
