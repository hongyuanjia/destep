# Read active window faces and their stored shade polygons in one query. The
# library dimensions alone do not establish that DeST rebuilt these polygons.
shading__stored_geometry <- function(dest) {
    required <- list(
        WINDOW = c("ID", "SIDE1", "SIDE2", "SC", "SHADINGID"),
        SURFACE = c("SURFACE_ID", "TYPE", "OF_SHADING", "GEOMETRY"),
        GEOMETRY = c("GEOMETRY_ID", "BOUNDARY_LOOP_ID"),
        LOOP_POINT = c("LOOP_ID", "POINT_NO", "POINT"),
        POINT = c("POINT_ID", "X", "Y", "Z")
    )
    db_assert_schema(
        dest,
        required,
        context = "Active DeST shading requires stored window and shading geometry"
    )
    DBI::dbGetQuery(
        dest,
        sprintf(
            "
        WITH FACES AS (
            SELECT W.ID AS WINDOW_ID, S.SURFACE_ID, S.GEOMETRY,
                   'window' AS KIND
            FROM WINDOW W JOIN SURFACE S
            ON S.SURFACE_ID IN (W.SIDE1, W.SIDE2) AND S.TYPE = %d
            WHERE W.SC > 0
            UNION ALL
            SELECT W.ID AS WINDOW_ID, S.SURFACE_ID, S.GEOMETRY,
                   'shade' AS KIND
            FROM WINDOW W JOIN SURFACE S ON S.OF_SHADING = W.SHADINGID
            WHERE W.SC > 0
        )
        SELECT F.WINDOW_ID, F.SURFACE_ID, F.KIND, L.POINT_NO,
               P.X AS POINT_X, P.Y AS POINT_Y, P.Z AS POINT_Z
        FROM FACES F
        %s
        ORDER BY F.WINDOW_ID, F.KIND, F.SURFACE_ID, L.POINT_NO
    ",
            DEST_SURFACE_TYPE$outdoors,
            sql__plane_loop_points_joins(geom_col = "F.GEOMETRY", join = "LEFT")
        )
    )
}

# Pre-split stored window and shading geometry rows by WINDOW_ID once so
# per-window verification looks up its slice in O(1) instead of scanning the
# full table for every shaded window.
shading__index_stored_geometry <- function(stored_geometry) {
    if (nrow(stored_geometry) == 0L) {
        return(list(
            data = stored_geometry,
            window_ids = numeric(),
            row_groups = list(),
            has_na_window_id = FALSE
        ))
    }
    g <- collapse::GRP(stored_geometry$WINDOW_ID, sort = FALSE)
    list(
        data = stored_geometry,
        window_ids = stored_geometry$WINDOW_ID[g$group.starts],
        row_groups = collapse::gsplit(seq_len(nrow(stored_geometry)), g),
        has_na_window_id = anyNA(stored_geometry$WINDOW_ID)
    )
}

# Extract an N x 3 numeric vertex matrix from a Shading:Zone:Detailed value
# list by explicit EnergyPlus vertex field names instead of positional slicing.
shading__object_vertices <- function(object) {
    n_verts <- as.integer(object[["number_of_vertices"]])
    if (length(n_verts) != 1L || is.na(n_verts) || n_verts < 3L) {
        abort("Shading object must specify at least three vertices.")
    }
    fields <- sprintf(
        "vertex_%d_%s_coordinate",
        rep(seq_len(n_verts), each = 3L),
        rep(c("x", "y", "z"), times = n_verts)
    )
    missing <- setdiff(fields, names(object))
    if (length(missing) > 0L) {
        abort(sprintf(
            "Shading object is missing required vertex field(s): %s.",
            paste(missing, collapse = ", ")
        ))
    }
    matrix(
        as.double(unlist(object[fields], use.names = FALSE)),
        ncol = 3L,
        byrow = TRUE
    )
}

# Require a one-to-one match after moving the source exterior window frame to
# the target middle-plane frame. This tests relative shade geometry; it does
# not assert that moving the whole window frame preserves solar response.
shading__check_stored_geometry <- function(
    window,
    parameter,
    objects,
    source,
    profile
) {
    # All missing or inconsistent source polygons stop conversion with the
    # affected window name and the same required source-rebuild action.
    fail <- function() {
        stop(
            sprintf(
                paste(
                    "Stored DeST shading geometry does not match the active",
                    "library parameters for window '%s'. Rebuild the source",
                    "shading geometry in DeST and verify it before conversion."
                ),
                parameter$WINDOW_NAME
            ),
            call. = FALSE
        )
    }
    if (is.data.frame(source)) {
        if (anyNA(source$WINDOW_ID)) {
            fail()
        }
        source <- collapse::ss(
            source,
            collapse::whichv(source$WINDOW_ID, parameter$WINDOW_ID)
        )
    } else {
        if (isTRUE(source$has_na_window_id)) {
            fail()
        }
        slot <- collapse::fmatch(parameter$WINDOW_ID, source$window_ids)
        if (is.na(slot)) {
            fail()
        }
        source <- collapse::ss(source$data, source$row_groups[[slot]])
    }
    if (nrow(source) == 0L || anyNA(source)) {
        fail()
    }
    coordinate_names <- c("POINT_X", "POINT_Y", "POINT_Z")
    if (
        !all(is.finite(collapse::qM(collapse::get_vars(
            source,
            coordinate_names
        ))))
    ) {
        fail()
    }
    source_window <- collapse::ss(
        source,
        collapse::whichv(source$KIND, "window")
    )
    if (
        collapse::fnunique(source_window$SURFACE_ID) != 1L ||
            collapse::any_duplicated(source_window$POINT_NO)
    ) {
        fail()
    }
    original <- collapse::qM(collapse::get_vars(
        source_window,
        coordinate_names
    ))
    converted <- geom__coordinates(window)
    if (nrow(original) != nrow(converted) || nrow(original) != 4L) {
        fail()
    }
    shift <- colMeans(converted) - colMeans(original)

    # Window coordinates are rounded to 1 mm upstream. Comparing relative
    # vertices can accumulate at most 1 mm from two independently rounded
    # coordinates; the geometric intersection tolerance covers floating error.
    tolerance <- 0.001 + profile$intersection
    # Vertex order can differ between source and target. Require one match
    # per row and column so coincident or ambiguously close vertices fail.
    same_vertices <- function(left, right) {
        if (nrow(left) != nrow(right)) {
            return(FALSE)
        }
        distance <- pmax(
            abs(outer(left[, 1L], right[, 1L], "-")),
            abs(outer(left[, 2L], right[, 2L], "-")),
            abs(outer(left[, 3L], right[, 3L], "-"))
        )
        near <- distance <= tolerance
        all(rowSums(near) == 1L) && all(colSums(near) == 1L)
    }
    if (!same_vertices(sweep(original, 2L, shift, "+"), converted)) {
        fail()
    }
    shades <- collapse::ss(source, collapse::whichv(source$KIND, "shade"))
    ids <- collapse::funique(shades$SURFACE_ID)
    if (length(ids) != length(objects) || length(ids) == 0L) {
        fail()
    }
    used <- rep(FALSE, length(objects))
    target <- lapply(objects, shading__object_vertices)
    # The supported family contains at most three panels per window. Keeping
    # each polygon intact avoids introducing any subdivision or new surfaces.
    for (id in ids) {
        rows <- collapse::ss(shades, collapse::whichv(shades$SURFACE_ID, id))
        if (collapse::any_duplicated(rows$POINT_NO) || nrow(rows) != 4L) {
            fail()
        }
        points <- sweep(
            collapse::qM(collapse::get_vars(rows, coordinate_names)),
            2L,
            shift,
            "+"
        )
        frame <- geom__polygon_frame(points, profile$normal_magnitude)
        if (!frame$valid) {
            fail()
        }
        matched <- which(vapply(
            target,
            function(candidate) {
                same_vertices(points, candidate)
            },
            logical(1L)
        ))
        if (length(matched) != 1L || used[[matched]]) {
            fail()
        }
        used[[matched]] <- TRUE
    }
    if (!all(used)) {
        fail()
    }
    invisible(NULL)
}
