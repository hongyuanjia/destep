# TODO: functions to export LIB_* tables from DeST models

#' Convert a DeST model to EnergyPlus model
#'
#' @param dest \[string or DBIConnection\] A DBI connection, a path to a SQLite
#'        database produced by [read_dest()], or a path to a DeST Access
#'        `.accdb`/`.mdb` file.
#'
#' @param ver \[string\] A character string specifying the EnergyPlus version.
#'        It can be `"latest"`, which is the default, to indicate using the
#'        latest EnergyPlus version supported by the
#'        \{[eplusr](https://cran.r-project.org/package=eplusr)\} package.
#'        Targets earlier than 9.0.1 are not maintained. Effective moisture
#'        requires 9.1 or newer, effective detailed N2 source angle tables and
#'        standalone occupant temperature feedback require 9.2 or newer, and
#'        standard-density ventilation or target prediction require 26.1 or
#'        newer. All HVAC modes (`none`, `ideal_loads`, and native direct
#'        `physical` HVAC) emit objects directly at the requested target
#'        version without [eplusr::transition()] hops or external
#'        `ExpandObjects` binaries. The generation/target versions and
#'        transition status are recorded in the conversion audit.
#'        Geometry compatibility has been validated against EnergyPlus 23.1,
#'        26.1, and 26.2; other versions reuse that profile with an explicit
#'        warning.
#'
#' @param copy \[logical\] Whether to copy the input DeST database to a
#'        temporary SQLite database. Note that if `FALSE`, the input database
#'        will be modified during the conversion. Default is `TRUE`.
#'
#' @param verbose \[logical\] Whether to show verbose messages. Default is
#'       `FALSE`.
#'
#' @param options \[destep_options\] Conversion configuration created by
#'       [destep_opts()]. Defaults to `destep_opts()`.
#'
#' @details Outdoor ventilation retains the source minimum ACH time table.
#'       A saved `OPTION.VARIANT_VENT = 0` disables the range supplement.
#'       When the saved switch is absent, conversion retains its legacy
#'       documented outdoor-temperature-band rule and warns about the assumed
#'       enabled setting. The `ventilation` field of [destep_audit()] records
#'       this selection.
#'       A room group with `IS_AC_ROOM = 0` retains minimum ventilation only;
#'       unused maximum and temperature-range references are not consumed.
#'       In the default outdoor-band rule, the AC availability time table does
#'       not gate the range increment. Explicit target prediction uses that
#'       schedule in its own-state selection and supports intermediate flow.
#'       The rule preserves the remaining range inputs
#'       but does not reproduce DeST's internal ventilation control algorithm.
#'       See [destep_opts()] for standalone target-state controls, their version
#'       requirements and approximations; none consumes source simulation results.
#'
#' Window-side surfaces stored with `OF_ROOM = -1` are restored from the
#' same side of their explicit `WINDOW.OF_ENCLOSURE` host. Restoration
#' requires unique references, an existing room/outdoor/ground owner and
#' no conflicting binding on the other side. Ambiguous or incomplete
#' relationships stop conversion. Only `OF_ROOM` and `TYPE` are restored;
#' geometry and thermal properties are retained. The default `copy = TRUE`
#' leaves the input database unchanged. A
#' `destep_restored_window_bindings` warning carries the affected records
#' in its `bindings` field. This restores redundant input relationships,
#' not missing geometry or DeST solver behavior.
#'
#' Storey multipliers default (`"group"`) maps `STOREY.MULTIPLE` to `ZoneGroup`
#' independently of source surface boundaries, matching native DeST `bshell`
#' behavior. Outdoor, ground and interzone relationships are retained.
#' Interzone pairs with unequal multipliers produce a warning and are listed in
#' `destep_audit(idf)$surface_boundaries`: weighted outputs must not be
#' interpreted as a physically balanced whole-building model. Setting
#' `storey_multiplier = "expand"` in [destep_opts()] physically stacks
#' `STOREY.MULTIPLE > 1` storeys along Z, clones zones and dependent objects,
#' and rewires internal `k <-> k+1` interfaces so all `ZoneGroup` multipliers
#' become `1`. Successful conversion does not establish DeST thermal
#' equivalence.
#' Missing enclosure-side or middle-plane references produce a
#' `destep_invalid_surface_references` error whose `references` table identifies
#' the source enclosure, field and saved reference.
#'
#' @return \[eplusr::Idf\] The converted EnergyPlus model. Use [destep_audit()]
#'       to read the attached conversion audit; Version comments also record the
#'       selected options, resolved HVAC representation, source component record
#'       counts, and necessary EMS programs.
#'       Its `ventilation` table records the converted and skipped
#'       `ROOM_RELATION` rows, range-control selection, density basis, and
#'       mapped EnergyPlus ventilation or mixing object names.
#'       Its `window_bindings` table records the window, side, source surface,
#'       host enclosure/surface and original/restored ownership and type for
#'       each restored face. Restoration is also recorded in saved IDF comments.
#'       Its `windows` table records the
#'       type K/SC, row K, effective glass resistance, face blackness, chosen
#'       target representation and unresolved properties for each window.
#'       Supported positive-type two-layer windows use equivalent ordinary
#'       glazing with SC-derived source angle solar/grey-visible tables and ordered
#'       emissivities. Visible reflectance uses the recovered optical stack as
#'       a grey symmetric equivalent. Saved visible fields are audit metadata
#'       on this verified source branch; they do not control qualification.
#'       Other windows retain the nominal SimpleGlazing approximation. Angular
#'       interpolation and target diffuse integration remain approximations;
#'       native absorption node placement and glass heat capacity are not
#'       reproduced. Conversion does not run an optical preparation simulation.
#'       Its `solar` list records saved mode bindings/weights, unresolved
#'       references and raw receiver metadata. Saved source surface-family
#'       weights are audit information, not applied target distributions.
#'       EnergyPlus retains its own indoor solar and radiant-gain allocation.
#'       These assumptions also appear in saved IDF comments and do not
#'       establish whole-building equivalence.
#'       Its `simulation$response` records the actual target zone timestep and
#'       the verified native hourly-response/reporting boundary. Native hourly
#'       control loads and target system-step or averaged hourly loads need not
#'       share their peak value or hour. These notes do not alter target solver
#'       settings, shift the time axis or fit output loads.
#'
#' @seealso [to_epw()], [destep_opts()], [destep_hvac_opts()], [destep_audit()] for supported inputs,
#'       audit fields, and HVAC limitations.
#' @section Conversion scope:
#' Source inputs are mapped to EnergyPlus objects with documented equivalent
#' representations where needed. Conversion does not reproduce DeST solver
#' algorithms or guarantee matching annual loads. Unsupported selected HVAC
#' equipment stops automatic/physical conversion with a diagnostic; it is not
#' replaced silently by IdealLoads. See [destep_opts()] for supported subsets.
#' Internal gains retain the source air and total radiant fractions. Separate
#' surrounding-surface, floor and roof fractions are not mapped to EnergyPlus;
#' effective sensible sources using these fractions produce a
#' `destep_unsupported_gain_distribution` warning. The warning's `distributions`
#' field records the affected gain types and source modes. Receiving-surface
#' allocation and the resulting transient loads are not guaranteed equivalent.
#' Heating setpoints above cooling setpoints on active conditioned rooms are
#' diagnosed across all 8,760 hours (recording both total inverted hours and
#' hours when the room-type AC availability schedule is greater than zero).
#' Because native DeST enforces cooling precedence while EnergyPlus
#' `ThermostatSetpoint:DualSetpoint` aborts whenever `T_heat > T_cool`,
#' conflicting heating hours are clamped non-silently (`T_heat <- min(T_heat,
#' T_cool)`) in a dedicated derived schedule copy without mutating the source
#' database or unrelated consumers of the original schedule. A
#' `destep_thermostat_conflict` warning identifies the heating, cooling and
#' availability schedule IDs, rooms, clamped hours and derived schedule name;
#' the same table is retained in
#' `destep_audit(idf)$schedules$temperature_conflicts`.
#' Terrain and shading-update settings retain EnergyPlus defaults. Building
#' `Solar Distribution` defaults to `solar_distribution = "auto"` in
#' [destep_opts()], automatically selecting `"FullInteriorAndExterior"` when
#' at least one exterior window exists and every solar-receiving zone is closed
#' and 3-D convex, or safely retaining `"FullExterior"` otherwise. Edit the
#' returned [eplusr::Idf] to customize other target simulation settings.
#'
#' @examples
#' \dontrun{
#' to_idf(dest, "23.1")
#' opts <- destep_opts(run_period = c(1L, 31L))
#' to_idf(dest, "23.1", options = opts)
#' }
#'
#' @export
to_idf <- function(
    dest,
    ver = "latest",
    copy = TRUE,
    verbose = FALSE,
    options = destep_opts()
) {
    # Resolve one configuration before reading or copying the source database.
    options <- conv__resolve_options(options)
    requested_hvac <- options$hvac
    hvac_options <- options$hvac_options
    surface_convection <- options$surface_convection

    if (!is_flag(copy)) {
        abort(
            "'copy' should be a single logical value of 'TRUE' or 'FALSE'",
            class = "destep_invalid_argument"
        )
    }
    if (!is_flag(verbose)) {
        abort(
            "'verbose' should be a single logical value of 'TRUE' or 'FALSE'",
            class = "destep_invalid_argument"
        )
    }

    # Create the single target IDF upfront so invalid versions fail before
    # opening or exporting the database, and reuse it directly throughout.
    ep <- if (verbose) {
        eplusr::with_verbose(eplusr::empty_idf(ver))
    } else {
        eplusr::empty_idf(ver)
    }
    target_version <- ep$version()

    source <- db_open_source(
        dest,
        tables = conv__source_tables(hvac = requested_hvac),
        verbose = verbose
    )
    dest <- source$conn
    if (isTRUE(source$own)) {
        on.exit(DBI::dbDisconnect(dest), add = TRUE)
    }

    # Prepare an isolated working copy for window-binding restoration and name
    # normalization: Access sources reuse their ephemeral :memory: DB with zero
    # copy, while file-backed SQLite sources use read-only ATTACH + TEMP tables
    # only for mutated tables (omitting SCHEDULE_YEAR BLOBs when already clean).
    # On EnergyPlus <= 9.0.1 targets, sanitize non-ASCII source names upfront in
    # tmpdb so all downstream converters and EMS sensors emit deterministic
    # pure-ASCII names from birth without post-commit renaming or remapping.
    ascii_only <- as.numeric_version(target_version) <=
        as.numeric_version(EP_VERSIONS$legacy_base)
    mutable_tables <- conv__mutable_tables(dest, ascii_only = ascii_only)
    work <- db__prepare_working_copy(
        source,
        copy = copy,
        mutable_tables = mutable_tables
    )
    tmpdb <- work$conn
    if (isTRUE(work$own)) {
        on.exit(DBI::dbDisconnect(tmpdb), add = TRUE)
    }

    # Restore only explicit, uniquely hosted window-side ownership before names
    # or surface geometry are derived. The input connection is copied by default.
    window_bindings <- window__restore_bindings(tmpdb)

    # Normalize only the DeST tables consumed by to_idf() (and already
    # materialized as mutable) so read-only attached tables stay untouched.
    name_tables <- intersect(
        c(
            conv__used_name_tables(),
            if (ascii_only) "ROOM_RELATION"
        ),
        mutable_tables
    )
    conv__update_names(
        tmpdb,
        tables = name_tables,
        ascii_only = ascii_only
    )

    # tmpdb is read-only after window binding restoration and name updates.
    # Initialize the per-conversion cache BEFORE hvac__source_inventory() so
    # HVAC inventory, version checks, and all downstream converters share one
    # set of cached table/schema/room-control queries.
    conv__cache_init(tmpdb)
    on.exit(conv__cache_clear(tmpdb), add = TRUE, after = FALSE)

    # Resolve HVAC from effective room ownership before generating objects.
    # Only an explicit load-analysis request may omit a source system.
    hvac_inventory <- hvac__source_inventory(tmpdb)
    if (requested_hvac != "ideal_loads") {
        hvac__assert_supported_system_types(tmpdb, hvac_inventory)
    }
    hvac <- hvac__resolve_representation(requested_hvac, hvac_inventory)
    if (
        options$ventilation_control == "target_prediction" &&
            !identical(hvac, "ideal_loads")
    ) {
        abort(
            "target_prediction currently requires hvac = 'ideal_loads'.",
            class = "destep_unsupported_state_control"
        )
    }
    if (
        options$thermostat_tolerance == "dest_startup" &&
            !identical(hvac, "ideal_loads")
    ) {
        abort(
            "dest_startup thermostat tolerance currently requires hvac = 'ideal_loads'.",
            class = "destep_unsupported_state_control"
        )
    }
    if (hvac != "physical" && !is.null(hvac_options)) {
        abort(
            "hvac_options were supplied but the source has no physical HVAC path.",
            class = "destep_unused_hvac_equipment_options"
        )
    }
    if (
        identical(options$storey_multiplier, "expand") &&
            identical(hvac, "physical")
    ) {
        st_chk <- db__read_table_cached(tmpdb, "STOREY")
        if (
            !is.null(st_chk) &&
                any(
                    suppressWarnings(as.numeric(st_chk$MULTIPLE)) > 1,
                    na.rm = TRUE
                )
        ) {
            storey_expand__abort(
                paste(
                    "storey_multiplier = 'expand' does not currently support physical",
                    "HVAC air-loop models when STOREY.MULTIPLE > 1."
                )
            )
        }
    }

    # Emit directly at the requested target version for all HVAC modes after
    # validating feature minimum-version gates.
    generation_version <- conv__generation_version(
        tmpdb,
        target_version,
        options
    )

    # Build GlobalGeometryRules, Timestep, and RunPeriod as deferred records
    # compiled alongside all other sections in one batched conv__load() pass.
    # Use a five-minute solver step so IdealLoads humidity control converges
    # within the converted hourly DeST control bounds. This is explicit for
    # reproducibility instead of relying on EnergyPlus's four-step default.
    simulation_control <- conv__records_from_specs(
        ep,
        list(
            GlobalGeometryRules = list(
                starting_vertex_position = "UpperLeftCorner",
                vertex_entry_direction = "Counterclockwise",
                # DeST POINT coordinates share one building-wide drawing origin. Keep
                # every EnergyPlus Zone origin at zero and use relative coordinates so
                # Building North Axis can rotate that drawing to true north.
                coordinate_system = "Relative",
                daylighting_reference_point_coordinate_system = "Relative"
            ),
            Timestep = list(
                number_of_timesteps_per_hour = 12L
            )
        )
    )
    # Use calendar dates so both schedule formats retain source hour positions.
    run_period <- schedule__run_period(ep, options$run_period, compile = FALSE)

    # update Version comments when VERSION_CONTROL is present
    ver <- conv__version_comment(tmpdb, ep)
    if (!is.null(ver)) {
        ep$Version$comment(un_list(ver$object$comment))
    }

    # Surface part geometry must be available when an opening crosses a topology
    # split, because each clipped piece references exactly one host part.
    # Defer long-table record compilation so geometry, schedules, state
    # controls, and HVAC EMS expand in a single batched conv__load() pass.
    geometry_profile <- eplus_geom__profile(target_version)
    surface <- if (identical(options$storey_multiplier, "expand")) {
        withCallingHandlers(
            surface__convert(
                tmpdb,
                ep,
                geometry_profile,
                surface_convection,
                compile = FALSE
            ),
            destep_unequal_storey_multipliers = function(w) {
                invokeRestart("muffleWarning")
            }
        )
    } else {
        surface__convert(
            tmpdb,
            ep,
            geometry_profile,
            surface_convection,
            compile = FALSE
        )
    }
    surface_table <- if (!is.null(surface)) surface$facts$table
    window <- window__convert(
        tmpdb,
        ep,
        surface_table,
        geometry_profile,
        surface_convection = surface_convection,
        compile = FALSE
    )
    window_table <- if (!is.null(window)) window$facts$table
    door <- door__convert(
        tmpdb,
        ep,
        surface_table,
        geometry_profile,
        surface_convection = surface_convection,
        compile = FALSE
    )
    door_table <- if (!is.null(door)) door$facts$table
    shading <- shading__convert(
        tmpdb,
        ep,
        window_table,
        geometry_profile,
        existing_names = unique(c(
            if (!is.null(surface_table)) surface_table$NAME,
            if (!is.null(window_table)) window_table$NAME,
            if (!is.null(door_table)) door_table$NAME
        )),
        compile = FALSE
    )

    # Run all schedule consumers before schedule__convert() so schedule
    # compilation is strictly demand-driven from active consumer references.
    ventilation <- ventilation__convert(
        tmpdb,
        ep,
        options = options,
        compile = FALSE
    )
    vent_records <- if (!is.null(ventilation)) {
        ventilation$facts$ventilation_records
    }
    keep_site_location <- identical(
        options$ventilation_control,
        "target_prediction"
    ) &&
        !is.null(vent_records) &&
        any(vent_records$role == "range_supplement")

    location <- site__convert_location(
        tmpdb,
        ep,
        keep_site_location = keep_site_location,
        compile = FALSE
    )
    ground_reflectance <- site__convert_ground_reflectance(
        tmpdb,
        ep,
        compile = FALSE
    )
    ground_temperature <- site__convert_ground_temperature(
        tmpdb,
        ep,
        compile = FALSE
    )
    zone <- zone__convert(tmpdb, ep, compile = FALSE)
    furniture <- furniture__convert(tmpdb, ep, compile = FALSE)
    thermostat <- if (hvac == "ideal_loads") {
        thermostat__convert(tmpdb, ep, options = options, compile = FALSE)
    }
    outdoor_air <- outdoor_air__convert(tmpdb, ep, compile = FALSE)
    ideal_loads <- if (hvac == "ideal_loads") {
        ideal_loads__convert(tmpdb, ep, compile = FALSE)
    }
    internal_gains <- if (internal_gains__has_room_type_data(tmpdb)) {
        internal_gains__convert(
            tmpdb,
            ep,
            options = options,
            compile = FALSE
        )
    }
    storey_expansion_audit <- NULL
    if (identical(options$storey_multiplier, "expand")) {
        expanded <- storey_expand__apply(
            dest = tmpdb,
            ep = ep,
            zone = zone,
            surface = surface,
            window = window,
            door = door,
            shading = shading,
            furniture = furniture,
            ventilation = ventilation,
            thermostat = thermostat,
            outdoor_air = outdoor_air,
            ideal_loads = ideal_loads,
            internal_gains = internal_gains,
            hvac = hvac,
            surface_convection = surface_convection,
            options = options
        )
        zone <- expanded$zone
        surface <- expanded$surface
        surface_table <- expanded$surface_table
        window <- expanded$window
        window_table <- expanded$window_table
        door <- expanded$door
        door_table <- expanded$door_table
        shading <- expanded$shading
        furniture <- expanded$furniture
        ventilation <- expanded$ventilation
        vent_records <- if (!is.null(ventilation)) {
            ventilation$facts$ventilation_records
        }
        thermostat <- expanded$thermostat
        outdoor_air <- expanded$outdoor_air
        ideal_loads <- expanded$ideal_loads
        internal_gains <- expanded$internal_gains
        storey_expansion_audit <- expanded$audit
    }
    unclosed_source_rooms <- if (
        !is.null(surface) &&
            !is.null(surface$audit$geometry_repairs$unclosed_source_rooms)
    ) {
        surface$audit$geometry_repairs$unclosed_source_rooms$room
    } else {
        character()
    }
    solar_distribution_res <- building__resolve_solar_distribution(
        requested = options$solar_distribution,
        surface_table = surface_table,
        window_table = window_table,
        unclosed_rooms = unclosed_source_rooms,
        profile = geometry_profile
    )
    # Omit Building Solar Distribution when auto retains EnergyPlus's default
    # FullExterior so simulation__audit(ep) accurately distinguishes retained
    # IDD defaults from upgraded or explicitly requested settings.
    emit_solar_dist <- if (
        identical(solar_distribution_res$requested, "auto") &&
            identical(solar_distribution_res$effective, "FullExterior")
    ) {
        NULL
    } else {
        solar_distribution_res$effective
    }
    building <- building__convert(
        tmpdb,
        ep,
        solar_distribution = emit_solar_dist,
        compile = FALSE
    )
    const <- const__convert(
        tmpdb,
        ep,
        surface_properties = surface_property__extract_specs(
            surface_table,
            door_table
        ),
        compile = FALSE
    )

    # Build physical HVAC upfront as deferred records on every target version
    # (including <= 9.0.1, whose source names were already normalized to pure
    # ASCII in tmpdb) so all HVAC objects and EMS records join the single
    # unified batch commit with zero in-place mutation of `ep`.
    hvac_conv <- NULL
    hvac_simulation_control <- NULL
    hvac_schedule_ids <- integer()
    hvac_rh_schedule_ids <- integer()
    if (hvac == "physical") {
        # Emit physical HVAC SimulationControl sizing flags from to_idf() so
        # hvac__convert() never mutates an existing SimulationControl in place.
        hvac_simulation_control <- conv__spec_records(
            ep,
            "SimulationControl",
            list(
                do_zone_sizing_calculation = "Yes",
                do_system_sizing_calculation = "Yes",
                do_plant_sizing_calculation = "Yes",
                run_simulation_for_sizing_periods = "Yes",
                run_simulation_for_weather_file_run_periods = "Yes"
            )
        )
        hvac_conv <- hvac__convert(
            tmpdb,
            ep,
            hvac_options,
            include_simulation_control = FALSE,
            compile = FALSE
        )
        hvac_schedule_ids <- hvac_conv$facts$schedule_ids
        hvac_rh_schedule_ids <- hvac_conv$facts$rh_schedule_ids
    }

    # Compile only the exact union of SCHEDULE_YEAR IDs consumed by active
    # converters (plus any derived variable-ventilation increment schedules and
    # clamped thermostat heating schedules), scaling to 0-100 percent only IDs
    # explicitly consumed as room RH limits.
    required_schedule_ids <- schedule_store__clean_ids(
        if (!is.null(thermostat)) thermostat$facts$schedule_ids,
        if (!is.null(ideal_loads)) ideal_loads$facts$schedule_ids,
        if (!is.null(ventilation)) ventilation$facts$schedule_ids,
        if (!is.null(internal_gains)) internal_gains$facts$schedule_ids,
        hvac_schedule_ids
    )
    required_rh_ids <- schedule_store__clean_ids(
        if (!is.null(ideal_loads)) ideal_loads$facts$rh_schedule_ids,
        hvac_rh_schedule_ids
    )
    has_thermostats <- hvac %in% c("ideal_loads", "physical")
    thermostat_derived <- if (has_thermostats) {
        control__thermostat_repair_plan(tmpdb)$derived
    }
    schedule <- schedule__convert(
        tmpdb,
        ep,
        options$schedule_format,
        options$schedule_directory,
        derived = control__combine_derived_schedules(
            tmpdb,
            ventilation__range_schedule_rows(tmpdb),
            thermostat_derived
        ),
        required_ids = required_schedule_ids,
        rh_ids = required_rh_ids,
        include_rh = FALSE,
        check_temperature_conflicts = has_thermostats,
        compile = FALSE
    )

    # Assemble standalone state-control EMS objects from structured conversion
    # facts and commit all sections together in one unified batch.
    state_facts <- list(
        zones = if (!is.null(zone)) zone$facts$table,
        people = if (!is.null(internal_gains)) {
            internal_gains$facts$people_records
        },
        ventilation = vent_records,
        thermostats = if (!is.null(thermostat)) {
            thermostat$facts$thermostat_records
        },
        thermostat_tolerance = if (!is.null(thermostat)) {
            thermostat$facts$thermostat_tolerance_records
        },
        ideal_loads = if (!is.null(ideal_loads)) {
            ideal_loads$facts$ideal_loads_records
        },
        location = if (!is.null(location)) location$facts$location,
        hvac = list(
            requested = requested_hvac,
            resolved = hvac,
            source = hvac_inventory
        )
    )
    state_controls <- state_controls__apply(
        ep,
        options,
        state_facts,
        compile = FALSE
    )
    ideal_loads <- state_controls__patch_ideal_loads(
        ideal_loads,
        state_controls,
        ep = ep
    )
    state_control_audit <- state_controls$audit

    conv <- list(
        simulation_control = simulation_control,
        run_period = run_period,
        location = location,
        ground_reflectance = ground_reflectance,
        ground_temperature = ground_temperature,
        building = building,
        zone = zone,
        furniture = furniture,
        surface = surface,
        window = window,
        door = door,
        shading = shading,
        const = const,
        schedule = schedule,
        thermostat = thermostat,
        outdoor_air = outdoor_air,
        ideal_loads = ideal_loads,
        ventilation = ventilation,
        internal_gains = internal_gains,
        state_controls = state_controls,
        hvac_simulation_control = hvac_simulation_control,
        hvac = hvac_conv
    )

    combined <- conv__combine_outputs(conv, ep = ep)
    conv__commit_outputs(ep, combined)

    # Ordinary target windows preserve selected effective inputs, while their
    # diffuse integration, absorption placement and glass dynamics differ.
    window_diagnostics <- if (!is.null(conv$const)) conv$const$audit$windows
    window__warn_approximate(window_diagnostics)
    hvac_audit <- if (!is.null(hvac_conv)) hvac_conv$audit

    # Combine typed EMS provenance from internal gains, state controls, and HVAC.
    ems_provenance <- ems__combine_provenance(
        if (!is.null(conv$internal_gains)) {
            conv$internal_gains$audit$ems_provenance
        },
        state_control_audit$ems_provenance,
        if (!is.null(hvac_audit)) {
            hvac_audit$ems_provenance
        }
    )
    auxiliary_energy <- audit__auxiliary_energy(tmpdb)
    heating_system <- audit__heating_system(tmpdb, warn_unconverted = TRUE)
    audit <- conv__build_idf_audit(
        options = options,
        versions = list(
            generation = as.character(generation_version),
            target = as.character(target_version),
            transition = "none"
        ),
        ems_provenance = ems_provenance,
        state_controls = state_control_audit,
        window_bindings = window_bindings,
        surface_boundaries = if (!is.null(conv$surface)) {
            conv$surface$audit$boundary_diagnostics
        },
        surface_geometry = surface__geometry_audit(surface_table),
        surface_geometry_repairs = if (!is.null(conv$surface)) {
            conv$surface$audit$geometry_repairs
        },
        hvac = list(
            requested = requested_hvac,
            resolved = hvac,
            source = hvac_inventory,
            audit = hvac_audit
        ),
        windows = window_diagnostics,
        opening_schedules = if (!is.null(conv$const)) {
            conv$const$audit$opening_schedules
        },
        ventilation = if (!is.null(conv$ventilation)) {
            conv$ventilation$facts$table
        },
        interzone_mixing = if (!is.null(conv$ventilation)) {
            conv$ventilation$audit$mixing_records
        },
        schedules = if (!is.null(conv$schedule)) {
            conv$schedule$audit
        },
        simulation = simulation__audit(ep),
        solar = solar__audit(tmpdb, distribution = solar_distribution_res),
        auxiliary_energy = auxiliary_energy,
        heating_system = heating_system,
        storey_expansion = storey_expansion_audit
    )
    attr(ep, "destep_audit") <- audit
    ep$Version$comment(
        c(
            un_list(ver$object$comment),
            sprintf(
                "destep IDF syntax: generated with %s; requested %s; transition=%s",
                audit$versions$generation,
                audit$versions$target,
                audit$versions$transition
            ),
            conv__mode_comments(audit),
            surface__geometry_repair_comments(audit$surface_geometry_repairs),
            window__binding_comments(audit$window_bindings),
            hvac__air_treatment_comments(audit$hvac$air_treatment),
            hvac__terminal_comments(audit$hvac$terminals),
            hvac__water_comments(
                audit$hvac$water,
                audit$hvac$effective_options
            ),
            simulation__comments(audit$simulation),
            solar__comments(audit$solar),
            storey_expand__comments(audit$storey_expansion)
        ),
        append = NULL
    )
    ep
}

# Declarative manifest of every DeST table queried (required or optional) during
# to_idf() conversion, scoped by `hvac` mode so Access (.accdb/.mdb) exports
# skip unrelated catalog/solver tables and avoid exporting plant/equipment
# tables when not needed ("ideal_loads" omits plant/fan/catalogue tables while
# keeping AC_SYS/AHU for hvac__source_inventory(); "none" omits all 12 HVAC
# tables).
conv__source_tables <- function(
    hvac = c("auto", "ideal_loads", "physical", "none")
) {
    hvac <- match.arg(hvac)
    base_tables <- c(
        # Model, site, environment, and shared metadata
        "VERSION_CONTROL",
        "BUILDING",
        "ENVIRONMENT",
        "SYS_CITY",
        "GROUND_DATA",
        "OPTION",
        "DEFAULT_SETTING",
        "EXT_PROPERTY",
        # Zones, room controls, internal gains, ventilation, and schedules
        "STOREY",
        "ROOM",
        "ROOM_GROUP",
        "ROOM_TYPE_DATA",
        "ROOM_RELATION",
        "DIST_MODE",
        "SCHEDULE_YEAR",
        # Geometry, surfaces, openings, and shading
        "OUTSIDE",
        "GROUND",
        "MAIN_ENCLOSURE",
        "SURFACE",
        "WINDOW",
        "WINDOW_TYPE_DATA",
        "DOOR",
        "SHADING",
        "LIB_SHADING",
        "PLANE",
        "GEOMETRY",
        "LOOP_POINT",
        "POINT",
        # Materials and constructions
        "SYS_MATERIAL",
        "SYS_APP_MATERIAL",
        "SYS_OUTWALL",
        "SYS_OUTWALL_MATERIAL",
        "SYS_INWALL",
        "SYS_INWALL_MATERIAL",
        "SYS_ROOF",
        "SYS_ROOF_MATERIAL",
        "SYS_GROUNDFLOOR",
        "SYS_GROUNDFLOOR_MATERIAL",
        "SYS_MIDDLEFLOOR",
        "SYS_MIDDLEFLOOR_MATERIAL",
        "SYS_AIRFLOOR",
        "SYS_AIRFLOOR_MATERIAL",
        "SYS_WINDOW",
        "SYS_DOOR",
        # Auxiliary non-heat-balance electricity and radiator-template audit tables
        "ENERGY_LIFT_ESCALATOR",
        "ENERGY_PUMP_FAN",
        "ENERGY_PUMP_GROUP",
        "HEATING_SYSTEM",
        "HEATING_PIPE"
    )
    if (hvac == "none") {
        return(base_tables)
    }
    airside_tables <- c("AC_SYS", "AHU")
    if (hvac == "ideal_loads") {
        return(c(base_tables, airside_tables))
    }
    c(
        base_tables,
        airside_tables,
        # HVAC plant, fan/duct, and equipment library component inventory
        "CHILLER",
        "BOILER",
        "COOLINGTOWER",
        "CPS",
        "WATER_SYSTEM",
        "FAN",
        "DUCTNET",
        "LIB_CHILLER",
        "LIB_BOILER",
        "LIB_COOLINGTOWER"
    )
}

# Check whether ROOM_RELATION contains non-ASCII NAME values requiring upfront
# ASCII sanitization on <= 9.0.1 targets. NULL and '.' rows are intentionally
# ignored because ventilation__names() derives ASCII names from ROOM.NAME.
conv__room_relation_needs_ascii_update <- function(dest) {
    if (
        !db__table_exists(dest, "ROOM_RELATION") ||
            !db_has_fields(dest, "ROOM_RELATION", c("ID", "NAME"))
    ) {
        return(FALSE)
    }
    names_col <- DBI::dbGetQuery(
        dest,
        "SELECT NAME FROM ROOM_RELATION"
    )$NAME
    conv__has_non_ascii(names_col)
}

# Return the exact set of DeST tables that to_idf() mutates during window-side
# binding restoration (SURFACE) and name normalization. When `dest` is supplied,
# precheck SCHEDULE_YEAR and static SYS_* catalog tables by reading only their
# name columns so clean unprefixed (or empty) tables stay read-only on disk in
# attach_temp working copies without TEMP materialization or ROW_NUMBER() sorts.
conv__mutable_tables <- function(dest = NULL, ascii_only = FALSE) {
    checkmate::assert_flag(ascii_only)
    tables <- union("SURFACE", conv__used_name_tables())
    if (!is.null(dest)) {
        precheck <- conv__precheck_name_tables()
        skip <- precheck[
            !vapply(
                precheck,
                function(tbl) {
                    conv__table_needs_name_update(
                        dest,
                        tbl,
                        ascii_only = ascii_only
                    )
                },
                logical(1L)
            )
        ]
        if (length(skip) > 0L) {
            tables <- setdiff(tables, skip)
        }
    }
    if (
        ascii_only &&
            (is.null(dest) || conv__room_relation_needs_ascii_update(dest))
    ) {
        tables <- union(tables, "ROOM_RELATION")
    }
    tables
}

# Select the EnergyPlus IDD version used to build objects. Validates all
# minimum-version feature gates (source moisture, N2 window angles, and
# standalone options) against the normalized requested target version so all
# HVAC modes emit directly with zero eplusr::transition() hops.
conv__generation_version <- function(
    dest,
    target,
    options = destep_opts()
) {
    conv__validate_target_version(
        target = target,
        options = options,
        has_moisture = internal_gains__has_moisture(dest),
        check_window_angles = function(ver) {
            window__angle_generation_version(dest, ver)
        }
    )
}
