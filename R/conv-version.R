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
# never downgrade an unsupported feature). Non-physical HVAC paths (ideal_loads
# and none) emit directly at the target version with zero transition hops;
# physical HVAC retains the maintained feature baseline and transitions upward.
conv__generation_version <- function(
    dest,
    target,
    options = destep_opts(),
    hvac = options$hvac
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
    moisture <- internal_gains__has_moisture(dest)
    if (moisture && target < min_transition) {
        abort(
            paste(
                "Nonzero people or equipment moisture requires EnergyPlus 9.1.0",
                "or newer for BeginZoneTimestepBeforeInitHeatBalance;",
                "transition cannot downgrade this source feature."
            ),
            class = "destep_unsupported_moisture_target"
        )
    }
    baseline <- if (moisture) {
        min_transition
    } else {
        legacy_base
    }
    angle <- window__angle_generation_version(dest, target)
    if (!is.null(angle) && angle > baseline) {
        baseline <- angle
    }
    # Explicit standalone state controls and density syntax need a maintained
    # common baseline. Never silently drop a selected feature on an old target.
    state <- options$occupant_sensible == "temperature_feedback"
    if (state) {
        if (target < window_angle_min) {
            abort(
                "Selected density/state controls require EnergyPlus 9.2 or newer."
            )
        }
        baseline <- max(baseline, window_angle_min)
    }
    if (options$ventilation_density == "standard") {
        if (target < state_control_min) {
            abort(
                "Standard-density ventilation and target_prediction currently require EnergyPlus 26.1 or newer."
            )
        }
        baseline <- max(baseline, state_control_min)
    }
    if (identical(hvac, "physical")) {
        return(baseline)
    }
    target
}

# Delegate release-specific object/field changes to eplusr. Its updater needs
# a saved input; use a disposable file without copying schedule CSVs. Detach
# its backing path afterwards without serializing the entire model again.
conv__transition <- function(model, target, verbose = FALSE) {
    if (model$version() == target) {
        return(model)
    }
    metadata <- attributes(model)
    metadata$class <- NULL
    path <- tempfile("destep-transition-", fileext = ".idf")
    on.exit(unlink(path), add = TRUE)
    model$save(path, overwrite = TRUE, copy_external = FALSE)
    transitioned <- if (verbose) {
        eplusr::transition(model, target)
    } else {
        eplusr::with_silent(eplusr::transition(model, target))
    }
    checkmate::assert_true(
        transitioned$version() == target,
        .var.name = "eplusr transition reached the requested version"
    )
    # Materialize documented constant-one defaults for blank optional
    # sequential-fraction fields before strict dependency validation.
    transitioned <- conv__complete_equipment_lists(transitioned)
    checkmate::assert_true(
        transitioned$is_valid(),
        .var.name = "transitioned EnergyPlus model"
    )
    result <- conv__detach_temporary_path(transitioned)
    for (name in names(metadata)) {
        attr(result, name) <- metadata[[name]]
    }
    result
}

# EnergyPlus defines blank optional sequential-fraction fields in
# ZoneHVAC:EquipmentList as constant 1.0, while stricter eplusr validation
# rejects empty extensible fields after version transitions. Make only that
# documented default explicit; never replace a saved schedule or repair
# objects with incomplete required inputs.
conv__complete_equipment_lists <- function(model) {
    if (!"ZoneHVAC:EquipmentList" %in% model$class_name()) {
        return(model)
    }

    pattern <- "^Zone Equipment [0-9]+ Sequential (Cooling|Heating) Fraction Schedule Name$"
    fields <- model$to_table(class = "ZoneHVAC:EquipmentList")
    is_blank <- is.na(fields$value) | !nzchar(fields$value)
    if (!any(is_blank)) {
        return(model)
    }
    # Inspect blank extensible fields directly instead of running a full-IDF
    # model$validate() ahead of the caller's single validation check. Skip if
    # any required equipment-list slot is missing so validation catches it.
    blank_fields <- fields$field[is_blank]
    allowed_blank <- grepl(pattern, blank_fields) |
        blank_fields == "Load Distribution Scheme"
    if (!all(allowed_blank)) {
        return(model)
    }
    rows <- which(grepl(pattern, fields$field) & is_blank)
    if (length(rows) == 0L) {
        return(model)
    }

    # Reserve a name across all existing objects case-insensitively so source
    # schedules or other objects using the same stem are never collided with.
    existing <- tolower(model$object_name(simplify = TRUE))
    base <- "destep Sequential Fraction One"
    name <- base
    suffix <- 0L
    while (tolower(name) %in% existing) {
        suffix <- suffix + 1L
        name <- paste(base, suffix)
    }

    model$add(`Schedule:Constant` = list(name = name, hourly_value = 1))
    data.table::set(fields, i = rows, j = "value", value = name)
    model$update(fields[fields$id %in% fields$id[rows]])
    model$Version$comment(
        paste0(
            "destep transition: blank optional ZoneHVAC equipment sequential fractions made explicit as ",
            name,
            "=1.0; existing schedules and equipment sequences retained."
        ),
        append = TRUE
    )
    model
}
