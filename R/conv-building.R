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

# BUILDING -> Building
# TODO: one IDF per BUILDING?
building__convert <- function(dest, ep, which = NULL, compile = TRUE) {
    checkmate::assert_flag(compile)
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
    records <- conv__spec_records(
        ep,
        "Building",
        list(
            name = bld$NAME,
            north_axis = north_axis,
            # Keep the maintained 9.0.1 generation baseline's six-day warmup
            # minimum when selected features require a newer generation IDD.
            minimum_number_of_warmup_days = 6L
        )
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
