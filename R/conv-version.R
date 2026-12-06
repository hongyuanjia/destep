# Normalize a two-part EnergyPlus version ("26.1") to three-part ("26.1.0") so
# direct generation versions match eplusr's canonical Idf$version() format.
conv__normalize_version <- function(version) {
    v <- numeric_version(as.character(version))
    parts <- unclass(v)[[1L]]
    if (length(parts) == 2L) {
        v <- numeric_version(sprintf("%d.%d.0", parts[[1L]], parts[[2L]]))
    }
    v
}

# Select the EnergyPlus IDD version used to build objects. Every minimum-version
# feature gate is validated against the requested target first (transition can
# never downgrade an unsupported feature). All HVAC modes (none, ideal_loads,
# and pure-R native direct physical HVAC) emit directly at the requested target
# version with zero eplusr::transition() hops.
conv__generation_version <- function(
    dest,
    target,
    options = destep_opts()
) {
    target <- conv__normalize_version(target)
    legacy_base <- numeric_version(EP_VERSIONS$legacy_base)
    min_transition <- numeric_version(EP_VERSIONS$min_transition_check)
    window_angle_min <- numeric_version(EP_VERSIONS$window_angle_min)
    state_control_min <- numeric_version(EP_VERSIONS$state_control_min)

    if (target < legacy_base) {
        abort(
            "destep uses EnergyPlus 9.0.1 as its minimum maintained generation baseline.",
            class = "destep_unsupported_target_version"
        )
    }
    if (internal_gains__has_moisture(dest) && target < min_transition) {
        abort(
            paste(
                "Nonzero people or equipment moisture requires EnergyPlus 9.1.0",
                "or newer for BeginZoneTimestepBeforeInitHeatBalance;",
                "transition cannot downgrade this source feature."
            ),
            class = "destep_unsupported_moisture_target"
        )
    }
    window__angle_generation_version(dest, target)
    # Explicit standalone state controls and density syntax need their minimum
    # supported EnergyPlus version. Never silently drop a selected feature.
    if (
        options$occupant_sensible == "temperature_feedback" &&
            target < window_angle_min
    ) {
        abort(
            "Selected density/state controls require EnergyPlus 9.2 or newer."
        )
    }
    if (
        (options$ventilation_density == "standard" ||
            options$ventilation_control == "target_prediction") &&
            target < state_control_min
    ) {
        abort(
            "Standard-density ventilation and target_prediction currently require EnergyPlus 26.1 or newer."
        )
    }
    target
}
