# TODO: functions to export LIB_* tables from DeST models

MAP_ID_NAME <- list(
    AC_SYS = c(id = "AC_SYS_ID", name = "NAME", prefix = "AC Sys"),
    AHU = c(id = "AHU_ID", name = "NAME", prefix = "AHU"),
    AIR_SUPPLY_PORT = c(id = "ID", name = "NAME", prefix = "Air Supply Port"),
    BOILER = c(id = "BOILER_ID", name = "NAME", prefix = "Boiler"),
    BUILDING = c(id = "BUILDING_ID", name = "NAME", prefix = "Building"),
    CHILLER = c(id = "CHILLER_ID", name = "NAME", prefix = "Chiller"),
    COOLINGTOWER = c(
        id = "COOLINGTOWER_ID",
        name = "NAME",
        prefix = "Cooling Tower"
    ),
    DEFAULT_COEF = c(
        id = "DEFAULT_COEF_ID",
        name = "COEF_NAME",
        prefix = "Coef"
    ),
    DIST_MODE = c(id = "DIST_MODE_ID", name = "NAME", prefix = "Dist Mode"),
    DOOR = c(id = "ID", name = "NAME", prefix = "Door"),
    DUCT = c(id = "ID", name = "NAME", prefix = "Duct"),
    DUCTNET = c(id = "ID", name = "NAME", prefix = "Duct Net"),
    DUCT_JOINT = c(id = "ID", name = "NAME", prefix = "Duct Joint"),
    DUCT_TERMINAL = c(id = "ID", name = "NAME", prefix = "Duct Terminal"),
    ENERGY_DEVICE = c(id = "ID", name = "NAME", prefix = "Energy Device"),
    ENERGY_HOTWATER = c(id = "ID", name = "NAME", prefix = "Energy Hot Water"),
    ENERGY_LIFT_ESCALATOR = c(
        id = "ID",
        name = "NAME",
        prefix = "Energy Lift Escalator"
    ),
    ENERGY_PUMP_FAN = c(id = "ID", name = "NAME", prefix = "Energy Pump Fan"),
    ENERGY_PUMP_GROUP = c(
        id = "ID",
        name = "NAME",
        prefix = "Energy Pump Group"
    ),
    ENVIRONMENT = c(
        id = "ENVIRONMENT_ID",
        name = "NAME",
        prefix = "Environment"
    ),
    EQUIPMENT_GAINS = c(
        id = "GAIN_ID",
        name = "NAME",
        prefix = "Equipment Gains"
    ),
    EQUIPMENT_TEMP = c(id = "ID", name = "NAME", prefix = "Equipment Temp"),
    FAN_COIL = c(id = "ID", name = "NAME", prefix = "Fan Coil"),
    GROUND = c(id = "GROUND_ID", name = "NAME", prefix = "Ground"),
    HACNET_BRANCH = c(id = "BRANCH_ID", name = "NAME", prefix = "Branch"),
    HACNET_NODE = c(id = "NODE_ID", name = "NAME", prefix = "Node"),
    HACNET_PUMP = c(id = "PUMP_ID", name = "NAME", prefix = "Pump"),
    HACNET_SUBNET = c(id = "SUBNET_ID", name = "NAME", prefix = "Subnet"),
    HACNET_TERMINAL = c(id = "TERMINAL_ID", name = "NAME", prefix = "Terminal"),
    HACNET_VALVE = c(id = "VALVE_ID", name = "NAME", prefix = "Valve"),
    HEATEXCHANGER = c(
        id = "HEATEXCHANGER_ID",
        name = "NAME",
        prefix = "Heat Exchanger"
    ),
    HEATING_PIPE = c(
        id = "HEATING_PIPE_ID",
        name = "NAME",
        prefix = "Heating Pipe"
    ),
    HEATING_SYSTEM = c(
        id = "HEATING_SYSTEM_ID",
        name = "NAME",
        prefix = "Heating System"
    ),
    LIB_BOILER = c(id = "LIB_BOILER_ID", name = "NAME", prefix = "Lib Boiler"),
    LIB_CHILLER = c(
        id = "LIB_CHILLER_ID",
        name = "NAME",
        prefix = "Lib Chiller"
    ),
    LIB_COOLINGTOWER = c(
        id = "LIB_COOLINGTOWER_ID",
        name = "NAME",
        prefix = "Lib Cooling Tower"
    ),
    LIB_CURVE = c(id = "LIB_CURVE_ID", name = "NAME", prefix = "Lib Curve"),
    LIB_HEATEXCHANGER = c(
        id = "LIB_HEATEXCHANGER_ID",
        name = "NAME",
        prefix = "Lib Heat Exchanger"
    ),
    LIB_PHASE_CHANGE_MAT = c(
        id = "LIB_PHASE_CHANGE_MAT_ID",
        name = "NAME",
        prefix = "Lib Phase Change Mat"
    ),
    LIB_PRODUCT = c(id = "PRODUCT_ID", name = "NAME", prefix = "Lib Product"),
    LIB_PUMP = c(id = "LIB_PUMP_ID", name = "NAME", prefix = "Lib Pump"),
    LIB_ROOFUNIT_DEVICE = c(
        id = "ID",
        name = "NAME",
        prefix = "Lib Roof Unit Device"
    ),
    LIB_SHADING = c(id = "ID", name = "NAME", prefix = "Lib Shading"),
    LIB_SOLAR_ENERGY_COLLECTOR = c(
        id = "LIB_SOLAR_ENERGY_COLLECTOR_ID",
        name = "NAME",
        prefix = "Lib Solar Energy Collector"
    ),
    LIB_VRV_SOURCE = c(id = "ID", name = "NAME", prefix = "Lib VRV Source"),
    LIB_VRV_TERMINAL = c(id = "ID", name = "NAME", prefix = "Lib VRV Terminal"),
    LIB_WIND_RATIO_MODEL = c(
        id = "ID",
        name = "NAME",
        prefix = "Lib Wind Ratio Model"
    ),
    LIB_WIND_RATIO_TYPE = c(
        id = "ID",
        name = "NAME",
        prefix = "Lib Wind Ratio Type"
    ),
    LIGHT_GAINS = c(id = "GAIN_ID", name = "NAME", prefix = "Light"),
    OCCUPANT_GAINS = c(id = "GAIN_ID", name = "NAME", prefix = "Occupant"),
    OUTSIDE = c(id = "OUTSIDE_ID", name = "NAME", prefix = "Outside"),
    PUMP = c(id = "PUMP_ID", name = "NAME", prefix = "Pump"),
    ROOM = c(id = "ID", name = "NAME", prefix = "Room"),
    ROOM_GROUP = c(id = "ROOM_GROUP_ID", name = "NAME", prefix = "Room Group"),
    SCHEDULE_YEAR = c(
        id = "SCHEDULE_ID",
        name = "NAME",
        prefix = "Schedule Year"
    ),
    SHADING = c(id = "ID", name = "NAME", prefix = "Shading"),
    SKY = c(id = "SKY_ID", name = "NAME", prefix = "Sky"),
    STOREY = c(id = "ID", name = "NAME", prefix = "Storey"),
    SURFACE = c(id = "SURFACE_ID", name = "NAME", prefix = "Surface"),
    SYS_AIRFLOOR = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Airfloor"),
    SYS_APP_MATERIAL = c(
        id = "APP_MATERIAL_ID",
        name = "CNAME",
        prefix = "Sys App Material"
    ),
    SYS_CITY = c(id = "CITY_ID", name = "CNAME", prefix = "Sys City"),
    SYS_CURTAIN = c(id = "CURTAIN_ID", name = "CNAME", prefix = "Sys Curtain"),
    SYS_DOOR = c(id = "DOOR_ID", name = "CNAME", prefix = "Sys Door"),
    SYS_GROUNDFLOOR = c(
        id = "STRUCT_ID",
        name = "CNAME",
        prefix = "Sys Groundfloor"
    ),
    SYS_GROUPS = c(id = "TYPE", name = "CNAME", prefix = "Sys Groups"),
    SYS_INWALL = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Inwall"),
    SYS_MATERIAL = c(
        id = "MATERIAL_ID",
        name = "CNAME",
        prefix = "Sys Material"
    ),
    SYS_MIDDLEFLOOR = c(
        id = "STRUCT_ID",
        name = "CNAME",
        prefix = "Sys Middlefloor"
    ),
    SYS_OUTWALL = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Outwall"),
    SYS_ROOF = c(id = "STRUCT_ID", name = "CNAME", prefix = "Sys Roof"),
    SYS_SHADING = c(id = "SHIELD_ID", name = "CNAME", prefix = "Sys Shading"),
    SYS_WINDOW = c(id = "WINDOW_ID", name = "CNAME", prefix = "Sys Window"),
    VRV_SOURCE = c(id = "ID", name = "NAME", prefix = "VRV Source"),
    VRV_TERMINAL = c(id = "ID", name = "NAME", prefix = "VRV Terminal"),
    WATER_SYS = c(id = "WATER_SYS_ID", name = "NAME", prefix = "Water Sys"),
    WATER_SYSTEM = c(
        id = "WATER_SYSTEM_ID",
        name = "NAME",
        prefix = "Water System"
    ),
    WINDOW = c(id = "ID", name = "NAME", prefix = "Window"),
    WINDOW_TYPE_DATA = c(id = "ID", name = "NAME", prefix = "Window Type Data")
)

# Package-private registry mapping active DBIConnection pointer identities to
# per-conversion cache environments. Keeping state keyed by external pointer
# avoids mutating S4 connection objects while isolating concurrent or repeated
# conversions.
.conv_cache_registry <- new.env(parent = emptyenv())

# Return a stable registry key for an S4 database connection with an external
# pointer slot, or NULL when caching cannot be keyed safely.
conv__cache_key <- function(dest) {
    if (isS4(dest)) {
        ptr <- attr(dest, "ptr", exact = TRUE)
        if (typeof(ptr) == "externalptr") {
            return(format(ptr))
        }
    }
    NULL
}

# Return the active per-conversion cache environment for a connection, or NULL
# when called outside a managed to_idf() run (e.g., standalone unit tests).
conv__cache_env <- function(dest) {
    key <- conv__cache_key(dest)
    if (is.null(key)) {
        return(NULL)
    }
    .conv_cache_registry[[key]]
}

# Initialize a fresh per-conversion cache environment for a read-only database
# snapshot. Must be called only after tmpdb mutations have completed.
conv__cache_init <- function(dest) {
    key <- conv__cache_key(dest)
    if (is.null(key)) {
        return(invisible(NULL))
    }
    cache <- new.env(parent = emptyenv())
    cache$db_tables <- DBI::dbListTables(dest)
    cache$db_fields <- new.env(parent = emptyenv())
    cache$db_has_rows <- new.env(parent = emptyenv())
    .conv_cache_registry[[key]] <- cache
    invisible(cache)
}

# Remove the per-conversion cache associated with a database connection.
conv__cache_clear <- function(dest) {
    key <- conv__cache_key(dest)
    if (
        !is.null(key) &&
            exists(key, envir = .conv_cache_registry, inherits = FALSE)
    ) {
        rm(list = key, envir = .conv_cache_registry)
    }
    invisible(NULL)
}

# Retrieve or compute a cached value for the active conversion. Falls back to
# calling compute() directly when no conversion cache is active so standalone
# unit tests work without signature changes.
conv__cache_get <- function(dest, key, compute) {
    cache <- conv__cache_env(dest)
    if (is.null(cache)) {
        return(compute())
    }
    if (exists(key, envir = cache, inherits = FALSE)) {
        return(get(key, envir = cache, inherits = FALSE))
    }
    value <- compute()
    assign(key, value, envir = cache)
    value
}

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

    if (is_string(dest) && file.exists(dest)) {
        dest <- read_dest(dest, verbose = verbose)
        on.exit(DBI::dbDisconnect(dest), add = TRUE)
    } else if (!inherits(dest, "DBIConnection")) {
        stop(
            "'dest' should be a path to a DeST model file or a DBIConnection object."
        )
    }

    if (!is_flag(copy)) {
        stop("'copy' should be a single logical value of 'TRUE' or 'FALSE'")
    }
    if (!is_flag(verbose)) {
        stop("'verbose' should be a single logical value of 'TRUE' or 'FALSE'")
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

    # add GlobalGeometryRules
    ep$add(
        "GlobalGeometryRules" := list(
            starting_vertex_position = "UpperLeftCorner",
            vertex_entry_direction = "Counterclockwise",
            # DeST POINT coordinates share one building-wide drawing origin. Keep
            # every EnergyPlus Zone origin at zero and use relative coordinates so
            # Building North Axis can rotate that drawing to true north.
            coordinate_system = "Relative",
            daylighting_reference_point_coordinate_system = "Relative"
        )
    )

    # Use a five-minute solver step so IdealLoads humidity control converges
    # within the converted hourly DeST control bounds. This is explicit for
    # reproducibility instead of relying on EnergyPlus's four-step default.
    ep$add(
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

    # TODO: is it possible to have multiple locations in tmpdb?
    conv <- list(
        location = location__convert(tmpdb, ep),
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
            attr(surface, "table"),
            attr(door, "table")
        ),
        schedule = schedule__convert(
            tmpdb,
            ep,
            options$schedule_format,
            options$schedule_directory,
            # Linked water/RH properties store references in DATA_LONG rather
            # than schedule-named columns, so the generic scan cannot see them.
            extra_ids = if (hvac == "physical") {
                handlers <- DBI::dbReadTable(tmpdb, "AHU")
                ids <- handlers$AHU_ID[
                    handlers$OF_AC_SYS %in%
                        hvac_inventory$systems$AC_SYS_ID
                ]
                properties <- hvac__read_ahu_properties(tmpdb, ids)
                unique(c(
                    collapse::na_rm(properties$schedule_id),
                    hvac__supply_rh_schedule_ids(
                        tmpdb,
                        hvac_inventory$systems$AC_SYS_ID
                    )
                ))
            } else {
                integer()
            }
        ),
        thermostat = if (hvac == "ideal_loads") {
            thermostat__convert(tmpdb, ep)
        },
        outdoor_air = outdoor_air__convert(tmpdb, ep),
        ideal_loads = if (hvac == "ideal_loads") {
            ideal_loads__convert(tmpdb, ep)
        },
        ventilation = ventilation__convert(
            tmpdb,
            ep,
            options$ventilation_control
        )
    )

    if (internal_gains__has_room_type_data(tmpdb)) {
        conv$internal_gains <- internal_gains__convert(tmpdb, ep)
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

    # Standalone EMS is assembled only after all normal objects exist, so its
    # sensors and actuators bind to the same emitted gains and ventilation.
    state_control_audit <- state_controls__apply(ep, options, hvac)
    if (!is.null(conv$ventilation)) {
        diagnostics <- attr(conv$ventilation, "table")
        data.table::set(
            diagnostics,
            NULL,
            "DENSITY_BASIS",
            options$ventilation_density
        )
        if (options$ventilation_control == "target_prediction") {
            selected <- collapse::whichv(
                diagnostics$RANGE_CONTROL_METHOD,
                "documented_outdoor_temperature_band"
            )
            data.table::set(
                diagnostics,
                selected,
                "RANGE_CONTROL_METHOD",
                "target_state_thirdorder_prediction"
            )
            data.table::set(
                diagnostics,
                selected,
                "RANGE_CONTROL_FIDELITY",
                "one_zone_step_lag_target_approximation"
            )
        }
    }

    # Ordinary target windows preserve selected effective inputs, while their
    # diffuse integration, absorption placement and glass dynamics differ.
    window_diagnostics <- attr(conv$const, "windows")
    if (!is.null(window_diagnostics) && nrow(window_diagnostics) > 0L) {
        warn(
            paste(
                "DeST windows use SC-derived source angle tables where supported,",
                "and nominal SimpleGlazing K/SC approximation otherwise.",
                "Grey symmetric visible reflection does not reproduce native daylighting room reflection.",
                "One-degree angular interpolation, grey spectra and EnergyPlus diffuse integration are approximations.",
                "Native absorption node placement and glass heat capacity are not reproduced.",
                "See attr(idf, 'conversion')$windows and IDF glazing comments."
            ),
            class = "destep_approximate_windows",
            windows = data.table::copy(window_diagnostics)
        )
    }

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
    # Record necessary moisture EMS from the emitted model.
    audit <- conv__mode_audit(ep, conversion)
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
        terminals = attr(ep, "hvac_terminals"),
        water = attr(ep, "hvac_water"),
        air_treatment = attr(ep, "hvac_air_treatment"),
        effective_options = attr(ep, "hvac_effective_options")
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

# Give non-ASCII objects stable names accepted by the EnergyPlus 9.0.1 parser.
conv__normalize_object_names <- function(ep) {
    if (
        as.numeric_version(ep$version()) >
            as.numeric_version(EP_VERSIONS$legacy_base)
    ) {
        return(invisible(ep))
    }

    # Read object identifiers and names directly from eplusr's object table
    # instead of expanding every field across the entire IDF via ep$to_table().
    objects <- eplusr::get_priv_env(ep)$idf_env()$object
    non_ascii <- which(
        !is.na(objects$object_name) &
            grepl("[^\\x01-\\x7f]", objects$object_name, perl = TRUE)
    )
    if (length(non_ascii) == 0L) {
        return(invisible(ep))
    }

    # Object ids are deterministic within one converted model, remain short,
    # and avoid collisions between distinct source names after normalization.
    ids <- objects$object_id[non_ascii]
    replacements <- sprintf("DeST Object %d", ids)
    arguments <- as.list(stats::setNames(ids, replacements))
    invisible(do.call(ep$rename, arguments))
    invisible(ep)
}

conv__comment <- function(dest, ep, class = NULL, object = NULL, comment) {
    obj <- eplusr::get_idf_object(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        class,
        object
    )
    val <- eplusr::get_idf_value(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        class,
        object
    )

    if (length(comment) != nrow(obj)) {
        stop(sprintf(
            "The length of 'comment' (%i) did not match the number of objects (%i).",
            length(comment),
            nrow(obj)
        ))
    }

    # make sure there are no line breaks in the comment
    if (any(grepl("\n", comment, fixed = TRUE))) {
        stop("Comments should not contain line breaks.")
    }

    if (is.character(comment)) {
        comment <- as.list(comment)
    }

    if (length(comment) == 1L) {
        comment <- list(comment)
    }
    data.table::set(obj, NULL, "comment", comment)

    list(object = obj, value = val)
}

conv__add <- function(dest, ep, ..., .env = parent.frame()) {
    .env <- force(.env)
    eplusr::expand_idf_dots_value(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        ...,
        .type = "class",
        .complete = TRUE,
        .default = TRUE,
        .scalar = FALSE,
        .pair = TRUE,
        .ref_assign = TRUE,
        .unique = FALSE,
        .empty = TRUE,
        .env = .env
    )
}

# Expand a list of value records into objects of one EnergyPlus class. This is
# the shared boundary for converters that previously rebuilt the same NSE call.
conv__add_objects <- function(dest, ep, class, values) {
    if (!is_string(class)) {
        stop("'class' should be a single character string.", call. = FALSE)
    }
    if (!is.list(values)) {
        stop(
            "'values' should be a list of EnergyPlus value records.",
            call. = FALSE
        )
    }
    if (length(values) == 0L) {
        return(NULL)
    }

    # expand_idf_dots_value() accepts repeated class names as ordinary named
    # arguments, which avoids evaluating dynamically constructed `:=` calls.
    objects <- stats::setNames(values, rep(class, length(values)))
    do.call(conv__add, c(list(dest, ep), objects))
}

# Combine partial EnergyPlus expansion results and rebase their object ids so
# independently generated sections can be appended without collisions.
conv__combine_outputs <- function(outputs, table = NULL, attach_table = TRUE) {
    outputs <- Filter(Negate(is.null), outputs)
    if (length(outputs) == 0L) {
        return(NULL)
    }

    num_obj <- 0L
    for (i in seq_along(outputs)) {
        data.table::set(
            outputs[[i]]$object,
            NULL,
            "rleid",
            outputs[[i]]$object$rleid + num_obj
        )
        data.table::set(
            outputs[[i]]$value,
            NULL,
            "rleid",
            outputs[[i]]$value$rleid + num_obj
        )
        num_obj <- max(outputs[[i]]$object$rleid)
    }

    out <- list(
        object = data.table::rbindlist(lapply(outputs, .subset2, "object")),
        value = data.table::rbindlist(lapply(outputs, .subset2, "value"))
    )

    if (isTRUE(attach_table)) {
        if (is.null(table)) {
            table <- data.table::rbindlist(
                lapply(names(outputs), function(name) {
                    tbl <- attr(outputs[[name]], "table")
                    if (is.null(tbl)) {
                        return(NULL)
                    }
                    data.table::set(
                        data.table::copy(tbl),
                        NULL,
                        "SOURCE_TABLE",
                        name
                    )
                }),
                fill = TRUE
            )
        }
        # Preserve the source snapshot for diagnostics and downstream converters.
        attr(out, "table") <- table
    }
    out
}

conv__load <- function(dest, ep, ..., .env = parent.frame()) {
    .env <- force(.env)
    eplusr::expand_idf_dots_literal(
        eplusr::get_priv_env(ep)$idd_env(),
        eplusr::get_priv_env(ep)$idf_env(),
        ...,
        .default = TRUE,
        .exact = FALSE
    )
}

conv__idd_field_name <- function(ep, class, field) {
    fields <- utils::getFromNamespace("get_idd_field", "eplusr")(
        eplusr::get_priv_env(ep)$idd_env(),
        class = class,
        field = field,
        complete = FALSE
    )

    fields$field_name[[1L]]
}

# Resolve a vector of positional IDD field names for one class in a single
# lookup to avoid per-field IDD queries when assembling many objects.
conv__idd_field_names <- function(ep, class, fields) {
    utils::getFromNamespace("get_idd_field", "eplusr")(
        eplusr::get_priv_env(ep)$idd_env(),
        class = class,
        field = fields,
        complete = FALSE
    )$field_name
}

# Check whether the bundled SQLite engine supports UPDATE ... FROM (3.33+).
conv__sqlite_supports_update_from <- function() {
    numeric_version(RSQLite::rsqliteVersion()[["library"]]) >=
        numeric_version("3.33.0")
}

# Resolve requested DeST name-bearing tables and enforce the dependency order
# required by room and surface prefixes.
conv__resolve_name_tables <- function(dest, tables, existing_tables = NULL) {
    if (is.null(tables)) {
        if (is.null(existing_tables)) {
            existing_tables <- DBI::dbListTables(dest)
        }
        # It is possible that some supported tables are absent from a model.
        tables <- MAP_ID_NAME[names(MAP_ID_NAME) %in% existing_tables]
    } else {
        if (!is_character(tables)) {
            stop(sprintf(
                "'tables' should be NULL or a character vector but found '%s'",
                class(tables)[1L]
            ))
        }

        tables <- unique(tables)
        matched <- match(tables, names(MAP_ID_NAME), 0L)
        if (any(matched == 0L)) {
            warning(sprintf(
                "Ignore table(s) that do not have name or currently not supported: %s",
                paste(tables[matched == 0L], collapse = ", ")
            ))
        }
        tables <- MAP_ID_NAME[matched]
    }

    if (length(tables) == 0L) {
        return(tables)
    }

    dependencies <- intersect(
        c("OUTSIDE", "GROUND", "ROOM", "SURFACE"),
        names(tables)
    )
    c(tables[dependencies], tables[setdiff(names(tables), dependencies)])
}

# Replace NULL or '.' placeholder names in one DeST table with its prefix.
conv__fill_default_names <- function(dest, table, name_col, prefix) {
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, name_col))
    q_prefix <- as.character(DBI::dbQuoteString(dest, prefix))
    DBI::dbExecute(
        dest,
        sprintf(
            "UPDATE %s SET %s = CASE WHEN %s IS NULL OR %s = '.' THEN %s ELSE %s END",
            q_table,
            q_name,
            q_name,
            q_name,
            q_prefix,
            q_name
        )
    )
    invisible(NULL)
}

# Fill missing DeST names with table-specific defaults while preserving the
# special storey numbering convention for above- and below-ground levels.
conv__fill_missing_names <- function(dest, table, input) {
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    missing <- DBI::dbGetQuery(
        dest,
        sprintf(
            "SELECT COUNT(*) AS N FROM %s WHERE %s = '.' OR %s IS NULL",
            q_table,
            q_name,
            q_name
        )
    )$N
    if (missing == 0L) {
        return(invisible(NULL))
    }

    if (table == "STOREY") {
        q_prefix <- as.character(DBI::dbQuoteString(
            dest,
            paste0(input[["prefix"]], " ")
        ))
        DBI::dbExecute(
            dest,
            sprintf(
                "
            UPDATE %s
            SET %s = CASE
                WHEN %s IS NULL OR %s = '.'
                THEN
                    %s || CASE
                    WHEN NO >= 0 THEN CAST(NO + 1 AS TEXT)
                    ELSE 'B' || CAST(NO AS TEXT)
                    END
                ELSE %s
                END
            ",
                q_table,
                q_name,
                q_name,
                q_name,
                q_prefix,
                q_name
            )
        )
    } else {
        conv__fill_default_names(
            dest,
            table,
            input[["name"]],
            input[["prefix"]]
        )
    }

    invisible(NULL)
}

# Prefix room names with their owning building when DeST contains more than one
# building and bare room names would otherwise collide across the model.
conv__prefix_room_names <- function(dest, input) {
    q_id <- as.character(DBI::dbQuoteIdentifier(dest, input[["id"]]))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_bldg_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$BUILDING[["name"]]
    ))
    q_storey_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$STOREY[["id"]]
    ))
    q_bldg_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$BUILDING[["id"]]
    ))

    if (conv__sqlite_supports_update_from()) {
        DBI::dbExecute(
            dest,
            sprintf(
                "
            WITH TMP AS (
                SELECT ROOM.%s AS _ROOM_ID, BUILDING.%s AS _BLDG_NAME
                FROM ROOM
                LEFT JOIN STOREY ON ROOM.OF_STOREY = STOREY.%s
                LEFT JOIN BUILDING ON STOREY.OF_BUILDING = BUILDING.%s
            )
            UPDATE ROOM
            SET %s = TMP._BLDG_NAME || ' ' || ROOM.%s
            FROM TMP
            WHERE TMP._ROOM_ID = ROOM.%s
            ",
                q_id,
                q_bldg_name,
                q_storey_id,
                q_bldg_id,
                q_name,
                q_name,
                q_id
            )
        )
        return(invisible(NULL))
    }

    DBI::dbExecute(
        dest,
        sprintf(
            "
        WITH TMP AS (
            SELECT ROOM.%s, BUILDING.%s FROM ROOM
            LEFT JOIN STOREY ON ROOM.OF_STOREY = STOREY.%s
            LEFT JOIN BUILDING ON STOREY.OF_BUILDING = BUILDING.%s
        )
        UPDATE ROOM
        SET %s = (
            SELECT TMP.%s FROM TMP WHERE TMP.%s = ROOM.%s
        ) || ' ' || %s
        ",
            q_id,
            q_bldg_name,
            q_storey_id,
            q_bldg_id,
            q_name,
            q_bldg_name,
            q_id,
            q_id,
            q_name
        )
    )
}

# Prefix storey names with their owning building in multi-building models.
conv__prefix_storey_names <- function(dest, input) {
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_bldg_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$BUILDING[["id"]]
    ))
    DBI::dbExecute(
        dest,
        sprintf(
            "
        UPDATE STOREY
        SET %s = (
            SELECT NAME FROM BUILDING
            WHERE STOREY.OF_BUILDING = BUILDING.%s
        ) || ' ' || %s
        ",
            q_name,
            q_bldg_id,
            q_name
        )
    )
}

# Derive surface names from the adjacent room or boundary plus the DeST
# enclosure kind, then fall back to the generic surface prefix.
conv__prefix_surface_names <- function(dest, table, input) {
    q_id <- as.character(DBI::dbQuoteIdentifier(dest, input[["id"]]))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_prefix <- as.character(DBI::dbQuoteString(dest, input[["prefix"]]))
    q_room_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$ROOM[["name"]]
    ))
    q_out_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$OUTSIDE[["name"]]
    ))
    q_gnd_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$GROUND[["name"]]
    ))
    q_shd_name <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$SHADING[["name"]]
    ))
    q_room_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$ROOM[["id"]]
    ))
    q_out_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$OUTSIDE[["id"]]
    ))
    q_gnd_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$GROUND[["id"]]
    ))
    q_shd_id <- as.character(DBI::dbQuoteIdentifier(
        dest,
        MAP_ID_NAME$SHADING[["id"]]
    ))

    kind_case <- sprintf(
        "CASE
            WHEN E.KIND = %d OR E.KIND = %d THEN 'Wall'
            WHEN E.KIND = %d OR E.KIND = %d THEN 'Roof'
            WHEN E.KIND = %d THEN 'Floor'
            WHEN E.KIND = %d THEN 'Ceiling'
        END",
        DEST_ENCLOSURE_KIND$outwall,
        DEST_ENCLOSURE_KIND$inwall,
        DEST_ENCLOSURE_KIND$roof,
        DEST_ENCLOSURE_KIND$air_floor,
        DEST_ENCLOSURE_KIND$floor,
        DEST_ENCLOSURE_KIND$ground_floor
    )
    owner_joins <- sprintf(
        "LEFT JOIN (
            SELECT SIDE1 AS SIDE, KIND FROM MAIN_ENCLOSURE
            UNION
            SELECT SIDE2 AS SIDE, KIND FROM MAIN_ENCLOSURE
        ) E
        ON S.SURFACE_ID = E.SIDE
        LEFT JOIN ROOM
        ON S.OF_ROOM = ROOM.%s
        LEFT JOIN OUTSIDE
        ON S.TYPE = %d AND S.OF_ROOM = OUTSIDE.%s
        LEFT JOIN GROUND
        ON S.TYPE = %d AND S.OF_ROOM = GROUND.%s
        LEFT JOIN SHADING
        ON S.TYPE = %d AND S.OF_ROOM = SHADING.%s",
        q_room_id,
        DEST_SURFACE_TYPE$outdoors,
        q_out_id,
        DEST_SURFACE_TYPE$ground,
        q_gnd_id,
        DEST_SURFACE_TYPE$shading,
        q_shd_id
    )

    if (conv__sqlite_supports_update_from()) {
        # Use UPDATE ... FROM to join the derived names in one pass instead of
        # an O(N^2) correlated CTE lookup followed by a second fallback scan.
        DBI::dbExecute(
            dest,
            sprintf(
                "
            WITH TMP AS (
                SELECT
                    S.%s AS _SURF_ID,
                    COALESCE(
                        ROOM.%s, OUTSIDE.%s, GROUND.%s, SHADING.%s
                    ) || ' ' ||
                    %s AS _NEW_NAME
                FROM SURFACE S
                %s
            )
            UPDATE SURFACE
            SET %s = CASE
                WHEN TMP._NEW_NAME IS NULL OR TMP._NEW_NAME = '.' THEN %s
                ELSE TMP._NEW_NAME
            END
            FROM TMP
            WHERE SURFACE.%s = TMP._SURF_ID
            ",
                q_id,
                q_room_name,
                q_out_name,
                q_gnd_name,
                q_shd_name,
                kind_case,
                owner_joins,
                q_name,
                q_prefix,
                q_id
            )
        )
        return(invisible(NULL))
    }

    DBI::dbExecute(
        dest,
        sprintf(
            "
        WITH TMP AS (
            SELECT
                %s,
                COALESCE(
                    ROOM.%s, OUTSIDE.%s, GROUND.%s, SHADING.%s
                ) AS ROOM_NAME,
                %s AS SURFACE_KIND
            FROM SURFACE S
            %s
        )
        UPDATE SURFACE
        SET %s = (
            SELECT TMP.ROOM_NAME || ' ' || TMP.SURFACE_KIND
            FROM TMP
            WHERE SURFACE.%s = TMP.%s
        )
        ",
            q_id,
            q_room_name,
            q_out_name,
            q_gnd_name,
            q_shd_name,
            kind_case,
            owner_joins,
            q_name,
            q_id,
            q_id
        )
    )

    conv__fill_default_names(dest, table, input[["name"]], input[["prefix"]])
}

# Add the enclosure kind to construction-library names because one DeST
# construction identifier can occur in several EnergyPlus construction scopes.
conv__prefix_construction_names <- function(dest, table, input) {
    prefixes <- c(
        SYS_OUTWALL = "ExtWall",
        SYS_INWALL = "IntWall",
        SYS_ROOF = "Roof",
        SYS_GROUNDFLOOR = "GroundFloor",
        SYS_MIDDLEFLOOR = "Ceiling",
        SYS_AIRFLOOR = "Airfloor"
    )
    prefix <- unname(prefixes[table])
    if (length(prefix) == 0L || is.na(prefix)) {
        return(invisible(NULL))
    }

    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))
    q_prefix <- as.character(DBI::dbQuoteString(dest, paste0(prefix, " - ")))
    DBI::dbExecute(
        dest,
        sprintf(
            "UPDATE %s SET %s = %s || %s",
            q_table,
            q_name,
            q_prefix,
            q_name
        )
    )
    invisible(NULL)
}

# Apply table-specific contextual prefixes after empty names have been filled.
conv__prefix_contextual_names <- function(dest, table, input) {
    if (
        table == "ROOM" &&
            DBI::dbGetQuery(dest, "SELECT COUNT(*) AS N FROM BUILDING")$N > 1L
    ) {
        conv__prefix_room_names(dest, input)
    } else if (
        table == "STOREY" &&
            DBI::dbGetQuery(dest, "SELECT COUNT(*) AS N FROM BUILDING")$N > 1L
    ) {
        conv__prefix_storey_names(dest, input)
    } else if (
        table == "SURFACE" &&
            DBI::dbGetQuery(dest, "SELECT COUNT(*) AS N FROM ROOM")$N > 1L
    ) {
        conv__prefix_surface_names(dest, table, input)
    } else {
        conv__prefix_construction_names(dest, table, input)
    }
    invisible(NULL)
}

# Add stable numeric suffixes to duplicate names using each table's primary key
# as the deterministic ordering column.
conv__deduplicate_names <- function(dest, table, input) {
    q_table <- as.character(DBI::dbQuoteIdentifier(dest, table))
    q_id <- as.character(DBI::dbQuoteIdentifier(dest, input[["id"]]))
    q_name <- as.character(DBI::dbQuoteIdentifier(dest, input[["name"]]))

    if (conv__sqlite_supports_update_from()) {
        # Update only duplicated rows via UPDATE ... FROM to avoid an O(N^2)
        # correlated CTE scan across every row in large tables such as SURFACE.
        DBI::dbExecute(
            dest,
            sprintf(
                "WITH TMP AS (
                SELECT
                    %s AS _ROW_ID,
                    ' ' || CAST(SUFFIX - 1 AS TEXT) AS SUFFIX
                FROM (
                    SELECT
                        %s,
                        ROW_NUMBER() OVER (PARTITION BY %s ORDER BY %s) AS SUFFIX
                    FROM %s
                )
                WHERE SUFFIX > 1
            )
            UPDATE %s
            SET %s = %s || TMP.SUFFIX
            FROM TMP
            WHERE %s.%s = TMP._ROW_ID",
                q_id,
                q_id,
                q_name,
                q_id,
                q_table,
                q_table,
                q_name,
                q_name,
                q_table,
                q_id
            )
        )
        return(invisible(NULL))
    }

    DBI::dbExecute(
        dest,
        sprintf(
            "-- create a temporary table to store the name suffix for duplicated names
        WITH TMP AS (
            SELECT
                %s,
                CASE WHEN SUFFIX = 1 THEN '' ELSE ' ' || CAST(SUFFIX - 1 AS TEXT) END AS SUFFIX
            FROM
            (
                SELECT
                    %s,
                    ROW_NUMBER() OVER (PARTITION BY %s ORDER BY %s) AS SUFFIX
                FROM %s
            )
        )

        -- add suffix to the names
        UPDATE %s
        SET %s = %s || (SELECT SUFFIX FROM TMP WHERE %s.%s = TMP.%s)",
            q_id,
            q_id,
            q_name,
            q_id,
            q_table,
            q_table,
            q_name,
            q_name,
            q_table,
            q_id,
            q_id
        )
    )
}

#' Update NAME column in DeST tables
#'
#' @details
#' In EnergyPlus, object names have to be unique in the scope of their belonging
#' class. However, in DeST, 'NAME' column is likely empty or '.' for most table.
#' This function can be called before actual conversion starts to update the
#' values in 'NAME' column and make sure they follow EnergyPlus requirements.
#'
#' The updating process consists of three steps:
#'
#' 1. Fill empty name column with a prefix if the name is empty or '.'. The
#'    prefix is based on the table name.
#' 2. Add contextual parent prefixes for dependent tables (such as storey
#'    prefixes on rooms and room prefixes on surfaces).
#' 3. Add suffix to the names if there are duplicated names.
#'
#' @param dest \[DBIConnection\] A SQLite database connection to the DeST model.
#'
#' @param tables \[character\] Vector of table names to update. If `NULL`, which
#'       is the default, all tables will be updated.
#'
#' @return \[DBIConnection\] The same database connection object.
#'
#' @keywords internal
conv__update_names <- function(dest, tables = NULL) {
    existing_tables <- DBI::dbListTables(dest)
    tables <- conv__resolve_name_tables(dest, tables, existing_tables)
    if (length(tables) == 0L) {
        message("No matched table name found. Skip.")
        return(dest)
    }

    # Wrap all name updates in a single transaction instead of one commit per
    # table, and reuse existing_tables to avoid per-table dbListTables() calls.
    DBI::dbWithTransaction(dest, {
        for (i in seq_along(tables)) {
            table <- names(tables)[[i]]
            input <- tables[[i]]

            if (!table %in% existing_tables) {
                next
            }
            quoted <- as.character(DBI::dbQuoteIdentifier(dest, table))
            has_rows <- nrow(DBI::dbGetQuery(
                dest,
                paste0("SELECT 1 FROM ", quoted, " LIMIT 1")
            )) >
                0L
            if (!has_rows) {
                next
            }

            conv__fill_missing_names(dest, table, input)

            conv__prefix_contextual_names(dest, table, input)

            conv__deduplicate_names(dest, table, input)
        }
    })

    dest
}

# add comment about the DeST version to be converted
conv__version_comment <- function(dest, ep) {
    ver <- DBI::dbGetQuery(dest, "SELECT MAJOR, MINOR FROM VERSION_CONTROL")
    conv__comment(
        dest,
        ep,
        "Version",
        comment = sprintf("Converted from DeST v%i.%i", ver$MAJOR, ver$MINOR)
    )
}
