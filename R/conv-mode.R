#' Configure DeST-to-EnergyPlus conversion
#'
#' Build a reusable options object for [to_idf()]. Explicitly named settings
#' configure schedule formatting, run period, HVAC representation, and
#' standalone target-state options. The constructor checks option values and
#' static dependencies; conversion checks model and target version
#' requirements. Windows use a documented equivalent-glazing or SimpleGlazing
#' approximation and do not promise full DeST solver equivalence.
#'
#' @param ... Must be empty in [destep_opts()]; supply settings by their full
#'       names. Unused in [print()].
#' @param schedule_format \[string\] `"compact"` (default) writes date-based
#'       Schedule:Compact objects, losslessly merging consecutive identical
#'       days and equal hourly values. `"file"` writes all 8760 hourly values
#'       to a CSV referenced by Schedule:File objects. Neither uses weekdays
#'       to select source values. Both preserve the required unit conversions.
#' @param schedule_directory \[string or NULL\] Persistent output directory,
#'       required with `schedule_format = "file"`. Each conversion writes a
#'       unique CSV and returns absolute references; keep this file with the IDF.
#'       This directory is independent of the source weather file.
#' @param run_period \[integer vector\] Inclusive, one-based simulation start
#'       and end days, from 1 to 365. Defaults to `c(1L, 365L)` because a saved
#'       DeST simulation range has not been established in the supported schema.
#'       Supply the days used for the source simulation when known. Dates are
#'       mapped to a non-leap calendar with daylight saving disabled. Schedules
#'       always cover the full year, including for a partial run period.
#'       Conversion guarantees the initial correspondence only; later user
#'       edits to the IDF, files or calendar are not monitored.
#' @param hvac \[string\] HVAC representation. `"auto"` (default) reads effective
#'       room and system references: unconditioned rooms receive no air system,
#'       source load-only controls use IdealLoads, and supported actual systems
#'       select physical conversion. Incomplete or mixed source definitions stop
#'       rather than silently dropping equipment. Explicit `"ideal_loads"`
#'       produces a load-analysis copy even when the source contains a real
#'       system; its conversion audit records that simplification. `"physical"` groups
#'       conditioned rooms by their referenced `AC_SYS` and generates each
#'       supported air loop independently. A one-room `AC_SYS_TYPE = 0` system
#'       uses a dedicated constant-volume graph. Type-0 systems with multiple
#'       rooms use constant-volume fans and fix every terminal minimum flow to
#'       its maximum flow. Type-1 systems with one or more rooms retain
#'       variable-volume fans and source terminal bounds. Multiple referenced
#'       systems may be generated in one model when each has exactly one `AHU`
#'       and satisfies the same documented constraints. All paths accept verified
#'       `FRESH_AIR_TYPE` values 1, 5, or 6. Outdoor-air type 1 uses the DeST
#'       minimum as a fixed flow and retains the maximum as a source capacity
#'       boundary. Types 5 and 6 map the source minimum and maximum flows to
#'       differential dry-bulb and differential enthalpy economizers. The type-1
#'       path proportionally reconciles terminal minimum flows when their sum
#'       falls below the system minimum outdoor-air flow by no more than 0.01%,
#'       with a warning; larger conflicts stop conversion. Multizone paths require
#'       one shared availability schedule per system and map matching
#'       `AC_SYS.SUPPLY_T_MIN/MAX` schedules to the cooling-coil setpoint and use
#'       their minimum value for cooling sizing; distinct minimum and maximum
#'       trajectories remain unsupported. Physical paths emit native direct
#'       EnergyPlus HVAC objects directly at the requested target version in
#'       pure R without external `ExpandObjects` binaries or
#'       [eplusr::transition()] hops. Necessary classes, emitted fields and
#'       the resulting object graph are validated against the target IDD.
#'       Minimum supported syntax is 9.0.1, raised to 9.1 for effective
#'       moisture sources; targets older than 9.0.1 are not maintained. Tested
#'       target versions are evidence, not a whitelist.
#'       Supported models with a selected main water coil and no selected plant
#'       use source AHU two/four-pipe water temperature schedules without
#'       required `hvac_options`. Independent heating and cooling water stages
#'       are a target equivalent; their autosized performance is approximate.
#'       Selected plants and conflicting AHU water-loop ownership currently stop
#'       until their mappings are supported. Automatic and
#'       physical conversion reject effective `AC_SYS_TYPE` values other than 0
#'       and 1. Unreferenced system records do not define converted equipment.
#'       Populated `LIB_*` tables are catalogues; they do not establish that a
#'       source model selected a chiller, boiler, or cooling tower.
#'       Nonzero people or equipment moisture requires the target calling point
#'       `BeginZoneTimestepBeforeInitHeatBalance`, introduced in 9.1.0. Joint
#'       physical-system and moisture runs emit directly at 9.1.0 and newer
#'       versions. 9.0.1 lacks that calling point and rejects nonzero sources.
#'
#' @param hvac_options \[destep_hvac_options, list, or NULL\] Optional target
#'       equipment overrides, created with [destep_hvac_opts()] or supplied as a
#'       named list. Empty lists are normalized to `NULL`.
#'       When `AHU.AHURES = 0` and source `AHU_POWER_OF_SUPPLY_FAN` or
#'       `AHU_POWER_OF_RETURN_FAN` extended properties are present, each fan
#'       side is mapped independently to its exact EnergyPlus design pressure
#'       rise with `motor_efficiency = 1`, `motor_in_air_fraction = 0`, and
#'       constant VAV part-load curve `[1, 0, 0, 0, 0]` (recorded with origin
#'       `"source_ahu_fan_power"`). When a fan's source power is absent (or
#'       guarded against zero return airflow on 100% outdoor-air systems),
#'       target representation defaults apply: total efficiency 0.7, motor
#'       efficiency 0.9, motor-in-air fraction 1; CAV supply/return pressure
#'       600/300 Pa, VAV pressure 1000/500 Pa, and standard cubic VFD part-load
#'       coefficients `[0, 0, 0, 1, 0]` for both VAV supply and return fans.
#'       Accepted names are `supply_fan_total_efficiency`,
#'       `supply_fan_delta_pressure_pa`, `supply_fan_motor_efficiency`,
#'       `supply_fan_motor_in_air_fraction`, five VAV-only
#'       `supply_fan_power_coefficient_1` through `_5` fields, the
#'       corresponding four `return_fan_*` fields, five VAV-only
#'       `return_fan_power_coefficient_1` through `_5` fields (all ten VAV
#'       curve fields are rejected on CAV-only models),
#'       `zone_exhaust_fan_total_efficiency`, `zone_exhaust_fan_pressure_rise_pa`,
#'       and `heating_coil_rated_air_water_convection_ratio` (native default 0.5).
#'       Flow-balancing exhaust and water-loop pumps default to zero pressure
#'       head, adding no assumed electricity. Equivalent coil water design
#'       temperatures of 7/60 C are sizing assumptions; full source schedules
#'       determine operational supply temperatures. Main coil technology,
#'       water schedules and plant choices cannot be overridden with this list.
#'       Two-pipe equivalent stages use native coil/loop availability derived
#'       from source temperatures: water must be strictly below the minimum
#'       or above the maximum supply-air bound at each hour. Intermediate or
#'       equal temperatures remain unsupported; shared loops require identical
#'       stage availability. No calendar-based season rule is inferred.
#'       Single-zone constant source supply-air bounds constrain native feedback
#'       managers; varying bounds currently stop conversion.
#'       Zone outdoor-air design allocation preserves source room minima and
#'       system total. `zone_outdoor_air_flow_m3_s` is an optional named ROOM.ID
#'       override, subject to the same total and terminal flow bounds.
#'       Effective values and origins are recorded per system in
#'       `destep_audit(model)$hvac$effective_options` and IDF comments.
#'
#' @section HVAC support and equivalent representations:
#'       Room terminal reheat retains `ROOM.SET_TERMINAL_MAX` in total W and
#'       explicit ROOM `ROOM_REHEATER_TYPE`; positive capacity with an absent
#'       type uses a disclosed converter electric default. Single-zone CAV and
#'       multizone paths place electric reheat at the room terminal, with the
#'       source capacity ceiling and native target zone-demand control.
#'       Hot-water terminals
#'       and central AHU reheat remain unsupported. No fictitious electric
#'       preheat, chiller, boiler or cooling tower is generated for a source
#'       that only specifies its water boundary. The existing physical path
#'       supports single-zone electric steam humidification with source room-RH
#'       schedules and target autosizing. Source humidifiers with zero room and
#'       supply minimum RH are recorded as inactive. Single-zone and multizone CAV room-RH
#'       upper bounds use native temperature/humidity control on the existing
#'       cooling coil, independently of humidifier presence. Source temperature
#'       targets remain, but native humidity control can supersede them; unmet
#'       temperature/RH requirements are possible. DeST AHU optimization is not
#'       reproduced and no reheat is added for humidity control. Single-zone
#'       electric humidification also retains a source supply-RH lower bound:
#'       necessary EMS converts it using current supply-fan outlet temperature
#'       and barometric pressure, taking the larger of the room and supply
#'       minimum humidity-ratio targets without changing equipment capacity.
#'       Supply-RH upper bounds remain unsupported.
#'       An absent source humidifier stays absent; positive
#'       room lower RH then produces a warning and an audit record, without
#'       inventing equipment. Active external-steam or spray humidifiers
#'       remain unsupported. Multizone CAV/VAV electric
#'       humidification preserves a humidistat per source room and uses native
#'       critical-zone control on the shared air loop. Its target numerical
#'       humidity-ratio guards are 1e-9 and 1 kg/kg, not DeST input limits;
#'       demands outside this interval are not represented. Native low-load
#'       behavior, capacity and saturation can leave room targets unmet.
#'       Multizone CAV room upper RH uses the native critical-zone maximum humidity
#'       manager on the existing cooling coil with the same numerical guards.
#'       VAV room lower RH uses the same native minimum manager and preserves
#'       source terminal flow bounds. Active VAV dehumidification remains
#'       unsupported because native humidity override probes failed to converge.
#'       Multizone supply-RH bounds remain unsupported.
#'       Single-zone sensible heat recovery retains equal seasonal maximum
#'       coefficients when minima are zero and no source duct network or
#'       nonzero recovery pressure loss is specified. A native plate exchanger
#'       uses constant effectiveness, zero auxiliary power, and native economizer
#'       lockout. No HX outlet temperature limit or frost protection is inferred;
#'       these target assumptions and unmapped pressure loss are audited.
#'       The recovery exhaust equals the zone outdoor-air supply; this balanced
#'       exhaust topology is an equivalent assumption, not a detailed source
#'       duct-network mapping. Equal seasonal maxima do not establish constant
#'       DeST operating effectiveness.
#'       Total-heat, unequal-seasonal, and multizone recovery remain unsupported.
#'       Unsupported inputs are diagnosed rather than silently disabled.
#'       Selected positive AHU duct-network references remain unsupported,
#'       even when rated fan parameters can be read. Diagnostics identify the
#'       system, AHU and duct network; unused AHUs do not block conversion.
#'       Detailed coil performance, selected central plants, independent water
#'       loops and unresolved room-group terminal inheritance remain outside
#'       the supported subsets. Target defaults never override selected source
#'       equipment that has no implemented mapping.
#'
#' @param storey_multiplier \[string\] How `STOREY.MULTIPLE` is represented in
#'       the EnergyPlus model. `"group"` (default) keeps one representative zone
#'       per room and maps `STOREY.MULTIPLE` to `ZoneGroup`, matching native DeST
#'       `bshell` coupling; unequal multipliers across interzone boundaries
#'       retain their `destep_unequal_storey_multipliers` audit warning.
#'       `"expand"` physically stacks each storey with `STOREY.MULTIPLE > 1`
#'       along the Z axis by `STOREY.HEIGHT` into `MULTIPLE` independent zones
#'       with deterministic `::L<k>` suffixes, clones surfaces, openings,
#'       attached shading, internal mass, internal gains, moisture EMS,
#'       ventilation, same-storey `ZoneCrossMixing`, thermostats, `IdealLoads`, and
#'       state-control EMS, sets all `ZoneGroup` multipliers to `1`, and
#'       rewires internal `k <-> k+1` horizontal interfaces across Topologies
#'       A, B, and C. Non-prismatic rooms (`|fl_area - cl_area| > 0.01 m2`),
#'       multi-storey voids, repeated ground contacts, and multiplied physical
#'       HVAC loops fail closed with `destep_storey_expand_unsupported`.
#' @param surface_convection \[string\] `"dest"` (default)
#'       retains fixed source coefficients on walls, floors, roofs, windows and
#'       doors using ordinary EnergyPlus surface-property objects. `"energyplus"`
#'       omits these overrides so EnergyPlus selects its own coefficients.
#'       Furniture's internal-mass exchange definition is retained separately.
#' @param solar_distribution \[string\] Target EnergyPlus `Building`
#'       `Solar Distribution` selection. `"auto"` (default) evaluates 3-D zone
#'       convexity and shell closure across all solar-receiving zones (zones
#'       with exterior windows or `GlassDoor`s plus any zones linked through
#'       interior windows or `GlassDoor`s, evaluated on the final expanded
#'       geometry when `storey_multiplier = "expand"`): when at least one
#'       exterior window or `GlassDoor` exists and every solar-receiving zone
#'       is closed and convex, conversion selects `"FullInteriorAndExterior"`;
#'       otherwise it safely retains `"FullExterior"`. `"minimal_shadowing"`
#'       explicitly writes `"MinimalShadowing"` (for example, when pairing
#'       EnergyPlus runtime settings with DeST `bshell` runs executed without
#'       `BShadows.exe`) and emits a
#'       `destep_minimal_shadowing_with_exterior_shading` warning carrying the
#'       active shading table (`shading`) whenever the final model contains
#'       active exterior `Shading:Zone:Detailed` or `Shading:Building:Detailed`
#'       surfaces (evaluated after optional `storey_multiplier = "expand"`).
#'       `"full_exterior"` always writes `"FullExterior"`.
#'       `"full_interior_and_exterior"` always writes
#'       `"FullInteriorAndExterior"` and emits a
#'       `destep_nonconvex_solar_distribution` warning when any solar-receiving
#'       zone fails the convexity or closure check. The effective setting is
#'       recorded in `destep_audit(idf)$simulation$effective$solar_distribution`,
#'       and the selection provenance and per-zone diagnostics are recorded in
#'       `destep_audit(idf)$solar$distribution`.
#' @param ventilation_density \[string\] `"outdoor"` retains EnergyPlus's
#'       outdoor-density convention; `"standard"` uses its site standard
#'       density, closer to the audited DeST fixed-density air exchange.
#'       Standard density currently requires EnergyPlus 26.1 or newer. Humid-air specific
#'       heat and site-reference density remain target-engine approximations.
#' @param occupant_sensible \[string\] `"nominal"` preserves prescribed
#'       sensible watts/person. `"temperature_feedback"` emits standalone EMS
#'       for max(0, nominal + 5.536 * (26 - previous-hour temperature)), using
#'       the target's last completed zone-step mean as its hourly endpoint.
#'       Moisture remains nominal. The source execution switch is not inferred.
#' @param ventilation_control \[string\] `"outdoor_band"` retains the
#'       documented temperature-band approximation. `"target_prediction"`
#'       emits standalone EMS using the target's own ThirdOrder air history
#'       and one-zone-step-lagged non-air coefficients to select bounded,
#'       possibly intermediate natural ventilation, including below the heating
#'       lower bound. It requires IdealLoads, standard density and EnergyPlus
#'       26.1 or newer. This is an explicit control approximation; it does not
#'       reproduce the DeST coupled solver or guarantee improved annual loads.
#'       This option retains Site:Location (including elevation) when weather
#'       headers differ, keeping the predictor and standard-density flow on
#'       the same site reference. It does not read external simulation results.
#' @param thermostat_tolerance \[string\] `"none"` (default) ignores DeST
#'       `ROOM_TYPE_DATA.AC_T_MIN_SCHEDULE` and `AC_T_MAX_SCHEDULE`, matching
#'       default `bshell.exe` without `-ea`. `"dest_startup"` emits standalone
#'       EMS per controlled zone reproducing DeST `-ea` startup-tolerance latch
#'       control: a single cooling/heating boolean latch (`P_AcOn`, initialized
#'       to `1`) resets to `0` only when `AC_SCHEDULE == 0`, triggers back to `1`
#'       when the predicted free-floating zone temperature `tbz(t)` exits
#'       `[AC_T_MIN, AC_T_MAX]`, and gates IdealLoads availability while keeping
#'       `[SET_T_MIN, SET_T_MAX]` regulation. It requires `hvac = "ideal_loads"`
#'       (or `"auto"` resolving to `"ideal_loads"`) and EnergyPlus 26.1 or
#'       newer. Zones whose active `AC_T` bounds match or are non-widening
#'       relative to `SET_T` are skipped and recorded in [destep_audit()].
#'
#' @return An object of class `destep_options`, accepted by `to_idf(options = )`.
#' @seealso [to_idf()], [destep_hvac_opts()], [destep_audit()]
#' @section People inputs and interzone surfaces:
#' Conversion retains nominal `O_DAMP_PER_PERSON`. Sensible heat uses the
#' selected nominal or target-temperature-feedback representation. Nonzero people moisture
#' requires EnergyPlus 9.1 or newer. An unmetered OtherEquipment companion uses
#' target vapor enthalpy to express nominal g/h/person as latent watts. Rapid
#' temperature changes can leave a one-zone-step mass residual. People carries
#' sensible heat only: its activity is not a comfort-model metabolic input and
#' its latent-gain reports exclude the independent moisture source.
#' Interzone surfaces retain their paired surface references and constructions;
#' no neighbor-air equivalent-temperature boundary is generated.
#'
#' @section Window and radiation representation:
#' Windows use one direct equivalent representation; no optical prepass or
#' weather-bound window-source schedules are generated. Supported positive-type
#' N2 windows retain SC-derived angular optics, effective resistance and ordered
#' emissivities. Other supported windows use the declared SimpleGlazing
#' approximation. EnergyPlus allocates indoor solar and radiant internal gains;
#' DeST receiving-surface weights are retained for audit, not applied by the
#' target solver. Native window absorption nodes and glass heat capacity remain
#' unrepresented. See [to_idf()] for the saved input diagnostics.
#'
#' @examples
#' destep_opts()
#' # File schedules remain annual even when simulating days 59 through 61.
#' destep_opts(schedule_format = "file", schedule_directory = "schedules",
#'     run_period = c(59L, 61L))
#' opts <- destep_opts(
#'     surface_convection = "energyplus",
#'     hvac_options = destep_hvac_opts(supply_fan_delta_pressure_pa = 800)
#' )
#' # to_idf(dest, "23.1", options = opts)
#' @export
destep_opts <- function(
    ...,
    schedule_format = "compact",
    schedule_directory = NULL,
    run_period = c(1L, 365L),
    hvac = "auto",
    hvac_options = NULL,
    storey_multiplier = "group",
    surface_convection = "dest",
    solar_distribution = "auto",
    ventilation_density = "outdoor",
    occupant_sensible = "nominal",
    ventilation_control = "outdoor_band",
    thermostat_tolerance = "none"
) {
    if (length(list(...))) {
        abort(
            "Unknown or unnamed options. Use full argument names in destep_opts().",
            class = "destep_invalid_options"
        )
    }
    assert_option(
        checkmate::check_choice(schedule_format, c("compact", "file")),
        "schedule_format"
    )
    assert_option(
        checkmate::check_string(
            schedule_directory,
            min.chars = 1L,
            null.ok = schedule_format == "compact"
        ),
        "schedule_directory"
    )
    if (schedule_format == "compact" && !is.null(schedule_directory)) {
        abort(
            "schedule_directory requires schedule_format = 'file'.",
            class = "destep_invalid_options"
        )
    }
    if (
        !is.null(schedule_directory) &&
            grepl("[,;!\\r\\n]", schedule_directory, perl = TRUE)
    ) {
        abort(
            "schedule_directory contains IDF delimiters.",
            class = c(
                "destep_invalid_schedule_directory",
                "destep_invalid_options"
            )
        )
    }
    assert_option(
        checkmate::check_integerish(
            run_period,
            len = 2L,
            lower = 1L,
            upper = 365L,
            any.missing = FALSE
        ),
        "run_period"
    )
    if (run_period[[1L]] > run_period[[2L]]) {
        abort(
            "run_period start day must not exceed its end day.",
            class = "destep_invalid_options"
        )
    }
    run_period <- as.integer(run_period)
    assert_option(
        checkmate::check_choice(hvac, c("auto", "ideal_loads", "physical")),
        "hvac"
    )
    assert_option(
        checkmate::check_choice(storey_multiplier, c("group", "expand")),
        "storey_multiplier"
    )
    assert_option(
        checkmate::check_choice(surface_convection, c("dest", "energyplus")),
        "surface_convection"
    )
    assert_option(
        checkmate::check_choice(
            solar_distribution,
            DEST_SOLAR_DISTRIBUTION_MODES
        ),
        "solar_distribution"
    )
    assert_option(
        checkmate::check_choice(ventilation_density, c("outdoor", "standard")),
        "ventilation_density"
    )
    assert_option(
        checkmate::check_choice(
            occupant_sensible,
            c("nominal", "temperature_feedback")
        ),
        "occupant_sensible"
    )
    assert_option(
        checkmate::check_choice(
            ventilation_control,
            c("outdoor_band", "target_prediction")
        ),
        "ventilation_control"
    )
    assert_option(
        checkmate::check_choice(
            thermostat_tolerance,
            c("none", "dest_startup")
        ),
        "thermostat_tolerance"
    )
    if (
        ventilation_control == "target_prediction" &&
            ventilation_density != "standard"
    ) {
        abort(
            "target_prediction requires ventilation_density = 'standard'.",
            class = "destep_invalid_options"
        )
    }
    if (
        ventilation_control == "target_prediction" &&
            !hvac %in% c("auto", "ideal_loads")
    ) {
        abort(
            "target_prediction requires hvac = 'ideal_loads' (or 'auto' resolving to 'ideal_loads').",
            class = "destep_invalid_options"
        )
    }
    if (
        thermostat_tolerance == "dest_startup" &&
            !hvac %in% c("auto", "ideal_loads")
    ) {
        abort(
            "dest_startup thermostat tolerance requires hvac = 'ideal_loads' (or 'auto' resolving to 'ideal_loads').",
            class = "destep_invalid_options"
        )
    }
    # Normalize empty list() / empty destep_hvac_options() to NULL so non-physical
    # models never treat empty override containers as unused HVAC options.
    if (
        is.list(hvac_options) &&
            !is.data.frame(hvac_options) &&
            length(hvac_options) == 0L
    ) {
        hvac_options <- NULL
    }
    if (hvac == "ideal_loads" && !is.null(hvac_options)) {
        abort(
            "'hvac_options' can only be supplied when hvac = 'auto' or 'physical'.",
            class = "destep_invalid_options"
        )
    }
    if (!is.null(hvac_options)) {
        hvac__validate_option_overrides(hvac_options)
        hvac_options <- structure(
            unclass(hvac_options),
            class = "destep_hvac_options"
        )
    }

    structure(
        list(
            schedule_format = schedule_format,
            schedule_directory = schedule_directory,
            run_period = run_period,
            hvac = hvac,
            hvac_options = hvac_options,
            storey_multiplier = storey_multiplier,
            surface_convection = surface_convection,
            solar_distribution = solar_distribution,
            ventilation_density = ventilation_density,
            occupant_sensible = occupant_sensible,
            ventilation_control = ventilation_control,
            thermostat_tolerance = thermostat_tolerance
        ),
        class = "destep_options"
    )
}

#' @rdname destep_opts
#' @param x A `destep_options` object returned by [destep_opts()].
#' @export
print.destep_options <- function(x, ...) {
    cat("<destep_options>\n")
    cat(sprintf(
        "  schedule: %s%s\n",
        x$schedule_format,
        if (!is.null(x$schedule_directory)) {
            sprintf(" (directory: %s)", x$schedule_directory)
        } else {
            ""
        }
    ))
    cat(sprintf(
        "  run_period: day %d to %d\n",
        x$run_period[[1L]],
        x$run_period[[2L]]
    ))
    cat(sprintf(
        "  hvac: %s%s\n",
        x$hvac,
        if (is.null(x$hvac_options) || length(x$hvac_options) == 0L) {
            ""
        } else {
            sprintf(
                " (%d %s: %s)",
                length(x$hvac_options),
                if (length(x$hvac_options) == 1L) "override" else "overrides",
                paste(names(x$hvac_options), collapse = ", ")
            )
        }
    ))
    cat(sprintf("  storey_multiplier: %s\n", x$storey_multiplier))
    cat(sprintf("  surface_convection: %s\n", x$surface_convection))
    cat(sprintf("  solar_distribution: %s\n", x$solar_distribution))
    cat(sprintf(
        "  ventilation: density=%s, control=%s\n",
        x$ventilation_density,
        x$ventilation_control
    ))
    cat(sprintf("  occupant_sensible: %s\n", x$occupant_sensible))
    cat(sprintf("  thermostat_tolerance: %s\n", x$thermostat_tolerance))
    invisible(x)
}

# Revalidate reusable objects at the conversion boundary, including objects edited
# after construction. Arbitrary lists, bare strings, and partial/unknown fields
# are not accepted.
conv__resolve_options <- function(options) {
    if (!inherits(options, "destep_options") || !is.list(options)) {
        abort(
            "'options' must be an object created by destep_opts().",
            class = "destep_invalid_options"
        )
    }
    fields <- setdiff(names(formals(destep_opts)), "...")
    if (
        is.null(names(options)) ||
            collapse::any_duplicated(names(options)) ||
            !setequal(names(options), fields)
    ) {
        abort(
            "Invalid destep_options fields; recreate the object with destep_opts().",
            class = "destep_invalid_options"
        )
    }
    do.call(destep_opts, unclass(options))
}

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

# Validate the requested target EnergyPlus version against destep's maintained
# baseline, source moisture requirement, optional window-angle check callback,
# and explicit standalone option gates. Keeping version thresholds beside
# destep_opts() avoids drift between option definitions and minimum versions
# while keeping R/conv-mode.R acyclic with respect to feature converters.
conv__validate_target_version <- function(
    target,
    options = destep_opts(),
    has_moisture = FALSE,
    check_window_angles = NULL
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
    if (isTRUE(has_moisture) && target < min_transition) {
        abort(
            paste(
                "Nonzero people or equipment moisture requires EnergyPlus 9.1.0",
                "or newer for BeginZoneTimestepBeforeInitHeatBalance;",
                "transition cannot downgrade this source feature."
            ),
            class = "destep_unsupported_moisture_target"
        )
    }
    if (is.function(check_window_angles)) {
        check_window_angles(target)
    }
    # Explicit standalone state controls and density syntax need their minimum
    # supported EnergyPlus version. Never silently drop a selected feature.
    if (
        options$occupant_sensible == "temperature_feedback" &&
            target < window_angle_min
    ) {
        abort(
            "Selected density/state controls require EnergyPlus 9.2 or newer.",
            class = "destep_unsupported_target_version"
        )
    }
    if (
        (options$ventilation_density == "standard" ||
            options$ventilation_control == "target_prediction" ||
            options$thermostat_tolerance == "dest_startup") &&
            target < state_control_min
    ) {
        abort(
            "Standard-density ventilation, target_prediction, and dest_startup thermostat tolerance currently require EnergyPlus 26.1 or newer.",
            class = "destep_unsupported_target_version"
        )
    }
    target
}
