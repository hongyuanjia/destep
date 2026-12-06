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
#'        Objects are generated using the project's EnergyPlus 9.0.1 baseline.
#'        Earlier targets are not maintained. Effective moisture raises the generation
#'        baseline to 9.1. Effective detailed N2 source angle tables require 9.2.
#'        Targets must support all effective features. Higher targets
#'        are produced with [eplusr::transition()], not separate object writers.
#'        Physical HVAC requires the generation version's local ExpandObjects;
#'        target and intermediate IDDs are resolved by eplusr for transition.
#'        The generation/target versions are recorded in the conversion audit.
#'        Geometry compatibility has been validated against EnergyPlus 23.1;
#'        other versions currently reuse that profile with an explicit warning.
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

    # copy the DeST database to a temporary SQLite database since we need to
    # update the database
    if (!copy) {
        tmpdb <- dest
    } else {
        path_tmpdb <- tempfile("destep-tmp-", fileext = ".sql")
        tmpdb <- DBI::dbConnect(RSQLite::SQLite(), path_tmpdb)
        # tmpdb is a disposable scratch copy removed on exit; disable disk
        # fsync waits and keep transient CTE/sort tables in memory.
        DBI::dbExecute(tmpdb, "PRAGMA synchronous = OFF")
        DBI::dbExecute(tmpdb, "PRAGMA temp_store = MEMORY")
        RSQLite::sqliteCopyDatabase(dest, tmpdb)
        on.exit(
            {
                DBI::dbDisconnect(tmpdb)
                unlink(path_tmpdb)
            },
            add = TRUE
        )
    }

    # Resolve the requested output version, then generate common old syntax.
    # eplusr owns the upward release transitions after all objects are built.
    target_version <- eplusr::empty_idf(ver)$version()
    generation_version <- conv__generation_version(
        tmpdb,
        target_version,
        options
    )
    if (verbose) {
        ep <- eplusr::with_verbose(eplusr::empty_idf(generation_version))
    } else {
        ep <- eplusr::empty_idf(generation_version)
    }

    # Add GlobalGeometryRules and Timestep together in one eplusr mutation.
    # Use a five-minute solver step so IdealLoads humidity control converges
    # within the converted hourly DeST control bounds. This is explicit for
    # reproducibility instead of relying on EnergyPlus's four-step default.
    ep$add(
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
    schedule__run_period(ep, options$run_period)

    # Restore only explicit, uniquely hosted window-side ownership before names
    # or surface geometry are derived. The input connection is copied by default.
    window_bindings <- window__restore_bindings(tmpdb)

    # update object names and make sure all names are unique
    conv__update_names(tmpdb)

    # tmpdb is read-only after window binding restoration and name updates.
    # Cache schema metadata and repeated source queries for this conversion,
    # clearing before tmpdb is disconnected on exit.
    conv__cache_init(tmpdb)
    on.exit(conv__cache_clear(tmpdb), add = TRUE, after = FALSE)

    # update Version comments
    ver <- conv__version_comment(tmpdb, ep)
    ep$Version$comment(un_list(ver$object$comment))

    # Surface part geometry must be available when an opening crosses a topology
    # split, because each clipped piece references exactly one host part.
    geometry_profile <- eplus_geom__profile(target_version)
    surface <- surface__convert(tmpdb, ep, geometry_profile, surface_convection)
    window <- window__convert(
        tmpdb,
        ep,
        attr(surface, "table"),
        geometry_profile,
        surface_convection = surface_convection
    )
    door <- door__convert(
        tmpdb,
        ep,
        attr(surface, "table"),
        geometry_profile,
        surface_convection = surface_convection
    )
    shading <- shading__convert(
        tmpdb,
        ep,
        attr(window, "table"),
        geometry_profile
    )

    # Convert ventilation before Site:Location so target_prediction with active
    # range supplements sets Keep Site Location Information = "Yes" upfront
    # without mutating the committed IDF, while preserving IDF object order.
    ventilation <- ventilation__convert(tmpdb, ep, options = options)
    vent_records <- if (!is.null(ventilation)) {
        attr(ventilation, "ventilation_records")
    }
    keep_site_location <- identical(
        options$ventilation_control,
        "target_prediction"
    ) &&
        !is.null(vent_records) &&
        any(vent_records$role == "range_supplement")

    # TODO: is it possible to have multiple locations in tmpdb?
    conv <- list(
        location = location__convert(
            tmpdb,
            ep,
            keep_site_location = keep_site_location
        ),
        ground_reflectance = ground_reflectance__convert(tmpdb, ep),
        ground_temperature = ground_temperature__convert(tmpdb, ep),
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
                attr(surface, "table"),
                attr(door, "table")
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
    combined <- conv__combine_outputs(conv, attach_table = FALSE)
    obj <- combined$object
    val <- combined$value

    add <- eplusr::add_idf_object(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        obj,
        val,
        default = TRUE,
        unique = FALSE,
        empty = TRUE,
        level = "draft"
    )

    if (length(add$changed)) {
        # log
        eplusr::get_priv_env(ep)$log_new_order(add$changed)
        eplusr::get_priv_env(ep)$log_unsaved()
        eplusr::get_priv_env(ep)$log_new_uuid()
        eplusr::get_priv_env(ep)$update_idf_env(add)
    }

    # Standalone EMS is assembled only after all normal objects exist, consuming
    # structured conversion facts directly without post-commit IDF scraping.
    state_facts <- list(
        zones = attr(conv$zone, "table"),
        people = if (!is.null(conv$internal_gains)) {
            attr(conv$internal_gains, "people_records")
        },
        ventilation = vent_records,
        range_controls = if (!is.null(ventilation)) {
            attr(ventilation, "range_controls")
        },
        thermostats = if (!is.null(conv$thermostat)) {
            attr(conv$thermostat, "thermostat_records")
        },
        ideal_loads = if (!is.null(conv$ideal_loads)) {
            attr(conv$ideal_loads, "ideal_loads_records")
        },
        location = attr(conv$location, "location"),
        hvac = list(
            requested = requested_hvac,
            resolved = hvac,
            source = hvac_inventory
        )
    )
    state_control_audit <- state_controls__apply(ep, options, state_facts)

    # Ordinary target windows preserve selected effective inputs, while their
    # diffuse integration, absorption placement and glass dynamics differ.
    window_diagnostics <- attr(conv$const, "windows")
    window__warn_approximate(window_diagnostics)

    if (hvac == "physical") {
        ep <- hvac__convert(tmpdb, ep, hvac_options)
    } else {
        # EnergyPlus 9.0.1 rejects non-ASCII object names even when the IDF
        # passes schema validation. Rename objects and references only after
        # the complete selected HVAC graph has been assembled.
        conv__normalize_object_names(ep)
    }

    # Keep the selected saved/fallback ventilation state visible.
    if (!is.null(conv$ventilation)) {
        attr(ep, "ventilation") <- attr(conv$ventilation, "table")
    }
    # Audit the actual returned schema. Transition can rename default choices
    # (for example the ShadowCalculation method) and add or remove objects.
    ep <- conv__transition(ep, target_version, verbose)
    hvac_result <- attr(ep, "hvac_result")
    # Combine typed EMS provenance from internal gains, state controls, and HVAC.
    ems_provenance <- ems__combine_provenance(
        if (!is.null(conv$internal_gains)) {
            attr(conv$internal_gains, "ems_provenance")
        },
        state_control_audit$ems_provenance,
        if (!is.null(hvac_result)) {
            hvac_result$ems_provenance
        }
    )
    audit <- conv__mode_audit(
        conversion,
        ems_provenance = ems_provenance,
        hvac_result = hvac_result
    )
    audit$versions <- list(
        generation = as.character(generation_version),
        target = as.character(target_version),
        transition = if (generation_version == target_version) {
            "none"
        } else {
            "eplusr"
        }
    )
    audit$options <- options
    audit$state_controls <- state_control_audit
    audit$window_bindings <- window_bindings
    audit$surface_boundaries <- data.table::copy(attr(
        conv$surface,
        "boundary_diagnostics"
    ))
    audit$surface_geometry <- surface__geometry_audit(attr(
        conv$surface,
        "table"
    ))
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
    audit$schedules <- list(
        format = options$schedule_format,
        files = attr(conv$schedule, "files"),
        temperature_conflicts = data.table::copy(attr(
            conv$schedule,
            "temperature_conflicts"
        )),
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
