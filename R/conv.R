# TODO: functions to export LIB_* tables from DeST models

#' Convert a DeST model to EnergyPlus model
#'
#' @param dest A \[string or DBIConnection\] path to a DeST model file or a
#'        DBIConnection object.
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
#' @param options \[string or destep_options\] Conversion configuration.
#'       Use `"objects"` (default) or [destep_opts()] to configure source
#'       inputs, time tables and HVAC representation.
#'
#' @details Outdoor ventilation retains the source minimum ACH time table.
#'       A saved `OPTION.VARIANT_VENT = 0` disables the range supplement.
#'       When the saved switch is absent, conversion retains its legacy
#'       documented outdoor-temperature-band rule and warns about the assumed
#'       enabled setting. The `ventilation` attribute records this selection.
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
#' Storey multipliers are mapped to ZoneGroup independently of source
#' surface boundaries. Outdoor, ground and interzone relationships are
#' retained. Interzone pairs with unequal multipliers produce a warning
#' and are listed in `conversion$surface_boundaries`: weighted outputs
#' must not be interpreted as a physically balanced whole-building model.
#' Successful conversion does not establish DeST thermal equivalence.
#' Missing enclosure-side or middle-plane references produce a
#' `destep_invalid_surface_references` error whose `references` table identifies
#' the source enclosure, field and saved reference.
#'
#' @return \[eplusr::Idf\] The converted EnergyPlus model. The
#'       `conversion` attribute and Version comments record the selected
#'       options, resolved HVAC representation, source component record counts,
#'       and necessary EMS programs.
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
#' @seealso [to_epw()], [destep_opts()] for supported inputs and HVAC limitations.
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
#' Heating setpoints above cooling setpoints are diagnosed only during hours
#' when the effective room-type AC availability schedule is greater than zero.
#' A `destep_thermostat_conflict` warning identifies the heating, cooling and
#' availability schedule IDs, rooms and conflicting hours. The same table is
#' retained in `conversion$schedules$temperature_conflicts`. Original schedules
#' are preserved, including inactive inverted values; this diagnostic does not
#' guarantee that EnergyPlus accepts the controls during a simulation.
#' Terrain, solar distribution and shading-update settings retain EnergyPlus
#' defaults. Edit the returned [eplusr::Idf] to change target simulation settings.
#'
#' @examples
#' \dontrun{
#' to_idf(dest, "23.1", options = "objects")
#' opts <- destep_opts("objects", run_period = c(1L, 31L))
#' to_idf(dest, "23.1", options = opts)
#' }
#'
#' @export
to_idf <- function(
    dest,
    ver = "latest",
    copy = TRUE,
    verbose = FALSE,
    options = "objects"
) {
    # Resolve one configuration before reading or copying the source database.
    options <- conv__resolve_options(options)
    conversion <- conv__conversion_options(options)
    requested_hvac <- options$hvac
    hvac_options <- options$hvac_options
    surface_convection <- conversion$surface_convection

    if (!is_flag(copy)) {
        stop("'copy' should be a single logical value of 'TRUE' or 'FALSE'")
    }
    if (!is_flag(verbose)) {
        stop("'verbose' should be a single logical value of 'TRUE' or 'FALSE'")
    }

    source <- db_open_source(dest, allow_access = TRUE, allow_sqlite = TRUE)
    dest <- source$conn
    if (isTRUE(source$own)) {
        on.exit(DBI::dbDisconnect(dest), add = TRUE)
    }

    # Resolve HVAC from effective room ownership before copying or generating
    # objects. Only an explicit load-analysis request may omit a source system.
    hvac_inventory <- hvac__source_inventory(dest)
    if (requested_hvac != "ideal_loads") {
        hvac__assert_supported_system_types(dest, hvac_inventory)
    }
    hvac <- hvac__resolve_representation(requested_hvac, hvac_inventory)
    if (hvac != "physical" && !is.null(hvac_options)) {
        abort(
            "hvac_options were supplied but the source has no physical HVAC path.",
            class = "destep_unused_hvac_equipment_options"
        )
    }

    # Create the single target IDF upfront so invalid versions fail before
    # copying the database, and reuse it directly after feature-gate checks.
    ep <- if (verbose) {
        eplusr::with_verbose(eplusr::empty_idf(ver))
    } else {
        eplusr::empty_idf(ver)
    }
    target_version <- ep$version()

    # Copy the DeST database into an in-memory SQLite connection because
    # binding restoration and name normalization mutate the working copy.
    if (!copy) {
        tmpdb <- dest
    } else {
        tmpdb <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
        RSQLite::sqliteCopyDatabase(dest, tmpdb)
        on.exit(DBI::dbDisconnect(tmpdb), add = TRUE)
    }

    # Restore only explicit, uniquely hosted window-side ownership before names
    # or surface geometry are derived. The input connection is copied by default.
    window_bindings <- window__restore_bindings(tmpdb)

    # Normalize only the DeST tables consumed by to_idf() so unused tables in
    # full project databases do not add unnecessary SQLite write overhead.
    conv__update_names(tmpdb, tables = conv__used_name_tables())

    # tmpdb is read-only after window binding restoration and name updates.
    # Initialize the per-conversion cache BEFORE conv__generation_version() so
    # repeated queries such as window__type_performance() execute only once.
    conv__cache_init(tmpdb)
    on.exit(conv__cache_clear(tmpdb), add = TRUE, after = FALSE)

    # Emit directly at the requested target version for all HVAC modes after
    # validating feature minimum-version gates.
    generation_version <- conv__generation_version(
        tmpdb,
        target_version,
        options
    )

    # Build GlobalGeometryRules, Timestep, and RunPeriod as pure object tables
    # committed alongside all other sections through conv__commit_outputs().
    # Use a five-minute solver step so IdealLoads humidity control converges
    # within the converted hourly DeST control bounds. This is explicit for
    # reproducibility instead of relying on EnergyPlus's four-step default.
    simulation_control <- conv__add(
        tmpdb,
        ep,
        "GlobalGeometryRules" := list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            # DeST POINT coordinates share one building-wide drawing origin. Keep
            # every EnergyPlus Zone origin at zero and use relative coordinates so
            # Building North Axis can rotate that drawing to true north.
            coordinate_system = "Relative",
            daylighting_reference_point_coordinate_system = "Relative"
        ),
        "Timestep" := list(
            number_of_timesteps_per_hour = 12L
        )
    )
    # Use calendar dates so both schedule formats retain source hour positions.
    run_period <- schedule__run_period(ep, options$run_period)

    # update Version comments when VERSION_CONTROL is present
    ver <- conv__version_comment(tmpdb, ep)
    if (!is.null(ver)) {
        ep$Version$comment(un_list(ver$object$comment))
    }

    # Surface part geometry must be available when an opening crosses a topology
    # split, because each clipped piece references exactly one host part.
    geometry_profile <- eplus_geom__profile(target_version)
    surface <- surface__convert(tmpdb, ep, geometry_profile, surface_convection)
    surface_table <- if (!is.null(surface)) surface$facts$table
    window <- window__convert(
        tmpdb,
        ep,
        surface_table,
        geometry_profile,
        surface_convection = surface_convection
    )
    window_table <- if (!is.null(window)) window$facts$table
    door <- door__convert(
        tmpdb,
        ep,
        surface_table,
        geometry_profile,
        surface_convection = surface_convection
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
        ))
    )

    # Convert ventilation before Site:Location so target_prediction with active
    # range supplements sets Keep Site Location Information = "Yes" upfront
    # without mutating the committed IDF, while preserving IDF object order.
    ventilation <- ventilation__convert(tmpdb, ep, options = options)
    vent_records <- if (!is.null(ventilation)) {
        ventilation$facts$ventilation_records
    }
    keep_site_location <- identical(
        options$ventilation_control,
        "target_prediction"
    ) &&
        !is.null(vent_records) &&
        any(vent_records$role == "range_supplement")

    conv <- list(
        simulation_control = simulation_control,
        run_period = run_period,
        location = site__convert_location(
            tmpdb,
            ep,
            keep_site_location = keep_site_location
        ),
        ground_reflectance = site__convert_ground_reflectance(tmpdb, ep),
        ground_temperature = site__convert_ground_temperature(tmpdb, ep),
        building = building__convert(tmpdb, ep),
        zone = zone__convert(tmpdb, ep),
        furniture = furniture__convert(tmpdb, ep),
        surface = surface,
        window = window,
        door = door,
        shading = shading,
        const = const__convert(
            tmpdb,
            ep,
            surface_properties = surface_property__extract_specs(
                surface_table,
                door_table
            )
        ),
        schedule = schedule__convert(
            tmpdb,
            ep,
            options$schedule_format,
            options$schedule_directory,
            # Linked water/RH properties store references in DATA_LONG rather
            # than schedule-named columns, so the generic scan cannot see them.
            extra_ids = if (hvac == "physical") {
                hvac__required_schedule_ids(
                    tmpdb,
                    hvac_inventory$systems$AC_SYS_ID
                )
            } else {
                integer()
            },
            derived = ventilation__range_schedule_rows(tmpdb)
        ),
        thermostat = if (hvac == "ideal_loads") {
            thermostat__convert(tmpdb, ep)
        },
        outdoor_air = outdoor_air__convert(tmpdb, ep),
        ideal_loads = if (hvac == "ideal_loads") {
            ideal_loads__convert(tmpdb, ep)
        },
        ventilation = ventilation
    )

    if (internal_gains__has_room_type_data(tmpdb)) {
        conv$internal_gains <- internal_gains__convert(
            tmpdb,
            ep,
            options = options
        )
    }

    # Assemble standalone state-control EMS objects from structured conversion
    # facts and commit all sections together in one unified batch.
    state_facts <- list(
        zones = if (!is.null(conv$zone)) conv$zone$facts$table,
        people = if (!is.null(conv$internal_gains)) {
            conv$internal_gains$facts$people_records
        },
        ventilation = vent_records,
        range_controls = if (!is.null(ventilation)) {
            ventilation$facts$range_controls
        },
        thermostats = if (!is.null(conv$thermostat)) {
            conv$thermostat$facts$thermostat_records
        },
        ideal_loads = if (!is.null(conv$ideal_loads)) {
            conv$ideal_loads$facts$ideal_loads_records
        },
        location = if (!is.null(conv$location)) conv$location$facts$location,
        hvac = list(
            requested = requested_hvac,
            resolved = hvac,
            source = hvac_inventory
        )
    )
    state_controls <- state_controls__apply(ep, options, state_facts)
    state_control_audit <- state_controls$audit
    conv$state_controls <- state_controls

    combined <- conv__combine_outputs(conv)
    conv__commit_outputs(ep, combined)

    # Ordinary target windows preserve selected effective inputs, while their
    # diffuse integration, absorption placement and glass dynamics differ.
    window_diagnostics <- if (!is.null(conv$const)) conv$const$audit$windows
    window__warn_approximate(window_diagnostics)

    hvac_result <- NULL
    if (hvac == "physical") {
        hvac_out <- hvac__convert(tmpdb, ep, hvac_options)
        ep <- hvac_out$model
        hvac_result <- hvac_out$result
    } else {
        # EnergyPlus 9.0.1 rejects non-ASCII object names even when the IDF
        # passes schema validation. Normalize only when the target version
        # requires ASCII, so newer targets consistently preserve UTF-8 names.
        conv__normalize_object_names(ep, target_version = target_version)
    }

    # Keep the selected saved/fallback ventilation state visible.
    if (!is.null(conv$ventilation)) {
        attr(ep, "ventilation") <- conv$ventilation$facts$table
    }
    # Combine typed EMS provenance from internal gains, state controls, and HVAC.
    ems_provenance <- ems__combine_provenance(
        if (!is.null(conv$internal_gains)) {
            conv$internal_gains$audit$ems_provenance
        },
        state_control_audit$ems_provenance,
        if (!is.null(hvac_result)) {
            hvac_result$ems_provenance
        }
    )
    audit <- conv__mode_audit(
        conversion,
        ems_provenance = ems_provenance
    )
    audit$versions <- list(
        generation = as.character(generation_version),
        target = as.character(target_version),
        transition = "none"
    )
    audit$options <- options
    audit$state_controls <- state_control_audit
    audit$window_bindings <- window_bindings
    audit$surface_boundaries <- if (!is.null(conv$surface)) {
        data.table::copy(conv$surface$audit$boundary_diagnostics)
    }
    audit$surface_geometry <- surface__geometry_audit(surface_table)
    audit$hvac <- list(
        requested = requested_hvac,
        resolved = hvac,
        source = hvac_inventory,
        terminals = if (!is.null(hvac_result)) hvac_result$terminals,
        water = if (!is.null(hvac_result)) hvac_result$water,
        air_treatment = if (!is.null(hvac_result)) hvac_result$air_treatment,
        effective_options = if (!is.null(hvac_result)) {
            hvac_result$effective_options
        }
    )
    audit$windows <- if (is.null(window_diagnostics)) {
        data.table::data.table()
    } else {
        data.table::copy(window_diagnostics)
    }
    audit$opening_schedules <- if (!is.null(conv$const)) {
        conv$const$audit$opening_schedules
    }
    audit$interzone_mixing <- if (!is.null(conv$ventilation)) {
        conv$ventilation$audit$mixing_records
    }
    audit$schedules <- list(
        format = options$schedule_format,
        files = if (!is.null(conv$schedule)) conv$schedule$audit$files,
        temperature_conflicts = if (!is.null(conv$schedule)) {
            data.table::copy(conv$schedule$audit$temperature_conflicts)
        },
        run_period = options$run_period,
        calendar = "365 days; no daylight saving; date-based values"
    )
    audit$simulation <- simulation__audit(ep)
    audit$solar <- solar__source_audit(tmpdb)
    attr(ep, "conversion") <- audit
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
            window__binding_comments(audit$window_bindings),
            hvac__air_treatment_comments(audit$hvac$air_treatment),
            hvac__terminal_comments(audit$hvac$terminals),
            hvac__water_comments(
                audit$hvac$water,
                audit$hvac$effective_options
            ),
            simulation__comments(audit$simulation),
            solar__comments(audit$solar)
        ),
        append = NULL
    )
    ep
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
