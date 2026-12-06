# ENVIRONMENT -> Site:Location
# When keep_site_location is TRUE (target_prediction), emit EnergyPlus's
# Keep Site Location Information = "Yes" directly so reference density stays
# bound to the source elevation without post-commit IDF mutation.
location__convert <- function(dest, ep, keep_site_location = FALSE) {
    checkmate::assert_flag(keep_site_location)
    loc <- DBI::dbGetQuery(
        dest,
        "SELECT
            ENVIRONMENT_ID       AS ID,
            NAME,
            LATITUDE,
            LONGITUDE,
            ELEVATION,
            PROPERTY
        FROM ENVIRONMENT"
    )
    assert_unique_name(loc$NAME, "environment")
    if (nrow(loc) > 1L) {
        abort(
            sprintf(
                "Multiple ENVIRONMENT records (%i: %s) cannot be represented in one EnergyPlus Site:Location object.",
                nrow(loc),
                paste(loc$NAME, collapse = ", ")
            ),
            class = "destep_multiple_environments"
        )
    }
    data.table::setDT(loc)
    dt_force_numeric(
        loc,
        c("LATITUDE", "LONGITUDE", "ELEVATION", "PROPERTY")
    )

    # PROPERTY stores the standard meridian used by DeST weather calculations.
    time_zone <- epw__time_zone(loc)

    fields <- list(
        name = loc$NAME,
        latitude = loc$LATITUDE,
        longitude = loc$LONGITUDE,
        time_zone = time_zone,
        elevation = loc$ELEVATION
    )
    if (isTRUE(keep_site_location)) {
        fields$keep_site_location_information <- "Yes"
    }

    out <- conv__add(
        dest,
        ep,
        "Site:Location" := fields
    )

    # Attach structured elevation/pressure facts for downstream state controls
    # alongside the full ENVIRONMENT snapshot.
    if (nrow(loc) > 0L) {
        elevation <- loc$ELEVATION[[1L]]
        attr(out, "location") <- list(
            name = loc$NAME[[1L]],
            elevation = elevation,
            standard_pressure = 101325 * (1 - 2.25577e-5 * elevation)^5.2559,
            keep_site_location = isTRUE(keep_site_location)
        )
    }

    # always attach the table to the output in case it is useful later
    attr(out, "table") <- loc

    out
}
