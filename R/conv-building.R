# BUILDING -> Building
# TODO: one IDF per BUILDING?
building__convert <- function(dest, ep, which = NULL) {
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
            bld <- bld[J(unique(which)), on = "NAME"]
        } else {
            stop("'which' should be an integer or character vector.")
        }
    }

    # EnergyPlus measures Building North Axis clockwise from true north to the
    # model +Y axis. DeST stores the drawing-space south-vector angle from +X,
    # which gives the equivalent rotation after a 90-degree offset.
    north_axis <- geom__north_axis(dest)
    out <- conv__add(
        dest,
        ep,
        "Building" := list(
            name = bld$NAME,
            north_axis = north_axis,
            # Keep the maintained 9.0.1 generation baseline's six-day warmup
            # minimum when selected features require a newer generation IDD.
            minimum_number_of_warmup_days = 6L
        )
    )

    # always attach the table to the output in case it is useful later
    attr(out, "table") <- bld

    out
}
