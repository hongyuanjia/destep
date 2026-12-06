# Read the unambiguous constant sensible-recovery subset. Current DeST labels
# describe seasonal maximum coefficients, not separate sensible/latent values.
# Equal seasonal values avoid inventing a season-selection algorithm.
hvac__heat_recovery_source <- function(dest, handler) {
    code <- handler$HEAT_RECOVER[[1L]]
    checkmate::assert_choice(
        as.character(code),
        as.character(c(
            DEST_AHU_HEAT_RECOVER$none,
            1L,
            DEST_AHU_HEAT_RECOVER$sensible
        ))
    )
    result <- list(type = "None", status = "absent")
    if (code == DEST_AHU_HEAT_RECOVER$none) {
        return(result)
    }
    coefficients <- unlist(
        handler[c(
            "MIN_T_EX_COEF",
            "MAX_T_EX_COEF",
            "MIN_D_EX_COEF",
            "MAX_D_EX_COEF"
        )],
        use.names = FALSE
    )
    checkmate::assert_numeric(
        coefficients,
        len = 4L,
        finite = TRUE,
        any.missing = FALSE,
        lower = 0,
        upper = 1
    )
    if (
        code != DEST_AHU_HEAT_RECOVER$sensible ||
            coefficients[[1L]] != 0 ||
            coefficients[[3L]] != 0 ||
            coefficients[[2L]] != coefficients[[4L]]
    ) {
        abort(
            sprintf(
                paste(
                    "AHU %s has unsupported heat recovery (HEAT_RECOVER=%s).",
                    "Only sensible recovery with equal seasonal maxima and zero",
                    "minima is mapped; total-heat coefficients cannot be used as latent effectiveness."
                ),
                handler$AHU_ID[[1L]],
                code
            ),
            class = "destep_unsupported_hvac_heat_recovery"
        )
    }
    properties <- hvac__read_ahu_properties(dest, handler$AHU_ID[[1L]])
    resistance <- properties[properties$name == "AHU_HEAT_RECOVER_RESISTANCE"]
    checkmate::assert_integerish(
        handler$AHURES,
        len = 1L,
        lower = 0,
        any.missing = FALSE
    )
    # A specified resistance must not vanish into the existing generic fan
    # defaults. Duct-network ownership and pressure/power mapping need their
    # own implementation; do not claim support for those source inputs here.
    if (
        hvac__has_duct_network(handler$AHURES[[1L]]) ||
            nrow(resistance) > 0L &&
                (anyNA(resistance$data_double) ||
                    anyNA(resistance$data_long) ||
                    any(resistance$data_double != 0) ||
                    any(resistance$data_long != 0))
    ) {
        abort(
            "Heat recovery with a source duct network or nonzero pressure loss is not yet mapped.",
            class = "destep_unsupported_hvac_heat_recovery"
        )
    }
    list(
        type = "Sensible",
        status = "constant_sensible",
        sensible_effectiveness = coefficients[[2L]],
        latent_effectiveness = 0,
        effectiveness_origin = "equal DeST seasonal maxima; no flow-dependence data",
        target_assumptions = paste(
            "Plate exchanger; same effectiveness at 75 and 100 percent flow;",
            "native economizer lockout; no added outlet temperature limit, frost protection or auxiliary power;",
            "heat-recovery pressure loss is not separately mapped; existing target fan defaults are used"
        )
    )
}
