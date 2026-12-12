#' Inspect conversion audit metadata
#'
#' Read the structured audit metadata attached by [to_idf()] or [to_epw()].
#' Always returns a defensive deep copy of nested `data.table` objects so
#' external in-place modifications (`data.table::set()` or `:=`) never corrupt
#' the metadata stored on `x`.
#'
#' @param x An [eplusr::Idf] returned by [to_idf()], an [eplusr::Epw] returned
#'   by [to_epw()], or (for `print()` methods) an audit or summary object.
#' @param object A `destep_audit` object returned by [destep_audit()].
#' @param ... Additional arguments (currently unused).
#'
#' @return A classed list inheriting from `"destep_audit"`:
#'   - For [to_idf()] models, an object of class
#'     `c("destep_idf_audit", "destep_audit")` with invariant table slots
#'     (typed 0-row `data.table`s when empty) and the following top-level fields:
#'     \describe{
#'       \item{`versions`}{Named list with `generation`, `target`, and
#'         `transition` strings.}
#'       \item{`options`}{Validated `destep_options` object recording all
#'         effective conversion options.}
#'       \item{`ems`}{Typed `data.table` (`program`, `purpose`, `requirement`,
#'         `zone_name`, `object_name`) of all converter-owned EMS programs.}
#'       \item{`equipment_moisture_policy`}{Character scalar describing how
#'         source equipment moisture inputs are handled.}
#'       \item{`state_controls`}{Named list with `people` and `ventilation`
#'         register lists, `thermostat_tolerance` (typed `data.table` of
#'         per-zone startup-tolerance status/reason/schedule/EMS metadata),
#'         `source_results_consumed`, `prediction_site_policy`, and
#'         `limitations`.}
#'       \item{`window_bindings`}{Typed `data.table` of restored unbound
#'         window-side surface bindings (`window_id`, `side`, `surface_id`,
#'         `enclosure_id`, `host_surface_id`, `original_of_room`,
#'         `original_type`, `restored_of_room`, `restored_type`).}
#'       \item{`surface_boundaries`}{Typed `data.table` of unequal-multiplier
#'         interzone surface pairs (`source_surface`, `peer_source_surface`,
#'         `room`, `peer_room`, `storey`, `peer_storey`, `multiplier`,
#'         `peer_multiplier`).}
#'       \item{`surface_geometry`}{Typed `data.table` of exported surface
#'         geometry (`output_id`, `source_surface`, `source_plane`,
#'         `target_name`, `room`, `type`, `construction`, `boundary`, `peer`,
#'         `area`, `vertices`).}
#'       \item{`surface_geometry_repairs`}{Named list containing three typed
#'         `data.table`s: `structural_holes` (`source_plane`, `hole_count`,
#'         `outer_area`, `hole_area`, `net_area`, `part_count`), `omitted_slivers`
#'         (`source_plane`, `enclosure_ids`, `rooms`, `kind_enclosure`,
#'         `part_index`, `raw_area`, `sliver_width`, `reason`), and
#'         `simplified_notches` (`source_plane`, `raw_area`, `kept_area`,
#'         `area_delta`, `relative_delta`), and `unclosed_source_rooms` (`room`,
#'         `defects_source`, `defects_engine`).}
#'       \item{`hvac`}{Named list with `requested`, `resolved`, `source`
#'         (source inventory), `terminals` (typed `data.table`), `water`
#'         (typed `data.table`), `air_treatment` (list), and
#'         `effective_options` (list).}
#'       \item{`windows`}{Typed `data.table` of per-window glazing performance
#'         diagnostics and unrepresented physical features.}
#'       \item{`opening_schedules`}{Typed `data.table` (`OBJECT_TYPE`,
#'         `OBJECT_ID`, `OBJECT_NAME`, `SCHEDULE_ID`, `SCHEDULE_NAME`) of
#'         unconverted non-zero window/door opening schedules.}
#'       \item{`ventilation`}{Curated typed `data.table` of `ROOM_RELATION`
#'         ventilation diagnostics (`relation_id`, `room_id`, `room_name`,
#'         `relation_kind`, `vent_type`, `status`, `skip_reason`,
#'         `energyplus_class`, `energyplus_name`, `schedule_name`,
#'         `max_schedule_name`, `air_changes_per_hour`, `density_basis`,
#'         `range_control_method`, `range_control_fidelity`,
#'         `range_control_converted`, `variant_vent_enabled`,
#'         `variant_vent_selection`, `increment_ach`).}
#'       \item{`interzone_mixing`}{Typed `data.table` of emitted `ZoneCrossMixing`
#'         records (`zone_name`, `source_zone_name`, `object_name`,
#'         `relation_id`, `schedule_name`, `air_changes_per_hour`).}
#'       \item{`schedules`}{Named list with `format`, `files` (character
#'         vector), `temperature_conflicts` (typed `data.table`), `run_period`,
#'         and `calendar`.}
#'       \item{`simulation`}{Named list with `effective`, `selection`, and
#'         `response` singleton simulation settings and boundaries.}
#'       \item{`solar`}{Named list always containing `bindings` (typed
#'         `data.table`), `receivers` (typed `data.table`), `target` (character
#'         scalar), `distribution` (requested/effective Building Solar
#'         Distribution, selection provenance, zone counts, and typed per-zone
#'         3-D convexity `data.table`), and `limits` (character vector).}
#'       \item{`auxiliary_energy`}{Named list recording non-heat-balance
#'         auxiliary electricity tables (`ENERGY_LIFT_ESCALATOR`,
#'         `ENERGY_PUMP_FAN`, `ENERGY_PUMP_GROUP`) with `records` (typed
#'         `data.table`), `heat_balance_policy`, and `limits`. Never converted to
#'         zone internal gains.}
#'       \item{`heating_system`}{Named list recording `HEATING_SYSTEM` /
#'         `HEATING_PIPE` / `ROOM.RADIATOR_AREA` / `ROOM.SET_FCU_MAX_*` template
#'         status (`absent`, `inert_template_placeholder`, or
#'         `unconverted_active_heating`), `active_heating_pipe_rooms` count,
#'         `rooms` (typed `data.table` populated only when
#'         `ROOM.OF_HEATING_PIPE > 0`), and `limits`.}
#'       \item{`storey_expansion`}{Named list with `mode` (`"group"` or
#'         `"expand"`), `storeys` (typed per-storey expansion `data.table`), and
#'         `totals` (zone count, floor area, and volume verification list).}
#'     }
#'   - For [to_epw()] weather objects, an object of class
#'     `c("destep_epw_audit", "destep_audit")` with fields covering weather
#'     identification (`climate_id`, `hour_count`, `hour_minimum`,
#'     `hour_maximum`, `epw_year`, `epw_start_day_of_week`, `epw_minute`,
#'     `time_zone`), wind-fill repairs (`wind_speed_filled_hours`,
#'     `wind_direction_filled_hours`, `wind_fill_method`), supersaturation
#'     adjustments (`supersaturation_hours`,
#'     `maximum_raw_relative_humidity_percent`, `maximum_dew_point_excess_c`,
#'     `maximum_humidity_ratio_adjustment_g_kg`), and radiation-time selection
#'     and diagnostics (`weather_repair`, `dhi_above_ghi_rounding_hours`,
#'     `maximum_dhi_above_ghi_w_m2`, `dhi_clamped_to_ghi_hours`,
#'     `dhi_clamped_to_ghi_hour_sample`, `maximum_dhi_clamped_w_m2`,
#'     `positive_beam_horizontal_at_nonpositive_solar_altitude_hours`,
#'     `maximum_discarded_beam_horizontal_w_m2`, `night_beam_zeroed_hours`,
#'     `night_beam_zeroed_hour_sample`, `discarded_night_beam_wh_m2`,
#'     `dni_capped_hours`, `dni_capped_hour_sample`, `maximum_uncapped_dni_w_m2`,
#'     `maximum_derived_dni_w_m2`,
#'     `radiation_time`, `radiation_time_requested`,
#'     `radiation_time_selection_reason`, `radiation_time_candidates`,
#'     `solar_interval_start_offset_hours`, `solar_interval_end_offset_hours`,
#'     `solar_representative_time`, `solar_interval_samples`,
#'     `partial_sunlight_hours`, `ghi_solar_noon_offset_minutes`,
#'     `cma_001mj_quantized_fraction`).
#'
#' @seealso [to_idf()], [to_epw()], [destep_opts()], [destep_schema_coverage()]
#' @examples
#' \dontrun{
#' idf <- to_idf(dest, "23.1")
#' destep_audit(idf)
#' summary(destep_audit(idf))
#' destep_audit(idf)$ventilation
#'
#' epw <- to_epw(dest)
#' destep_audit(epw)
#' destep_audit(epw)$radiation_time
#' }
#' @export
destep_audit <- function(x) {
    if (!inherits(x, c("Idf", "Epw"))) {
        abort(
            "`x` must be an eplusr Idf or Epw object returned by to_idf() or to_epw().",
            class = "destep_invalid_audit_target"
        )
    }
    audit <- attr(x, "destep_audit", exact = TRUE)
    if (is.null(audit) || !is.list(audit)) {
        abort(
            "`x` does not carry destep audit metadata. Pass an object returned by to_idf() or to_epw().",
            class = "destep_invalid_audit_target"
        )
    }
    audit__copy(audit)
}

#' @rdname destep_audit
#' @export
print.destep_idf_audit <- function(x, ...) {
    n_surf <- if (is.data.frame(x$surface_geometry)) {
        nrow(x$surface_geometry)
    } else {
        0L
    }
    n_bound <- if (is.data.frame(x$surface_boundaries)) {
        nrow(x$surface_boundaries)
    } else {
        0L
    }
    n_holes <- if (
        is.list(x$surface_geometry_repairs) &&
            is.data.frame(x$surface_geometry_repairs$structural_holes)
    ) {
        sum(x$surface_geometry_repairs$structural_holes$hole_count)
    } else {
        0L
    }
    n_slivers <- if (
        is.list(x$surface_geometry_repairs) &&
            is.data.frame(x$surface_geometry_repairs$omitted_slivers)
    ) {
        nrow(x$surface_geometry_repairs$omitted_slivers)
    } else {
        0L
    }
    n_notches <- if (
        is.list(x$surface_geometry_repairs) &&
            is.data.frame(x$surface_geometry_repairs$simplified_notches)
    ) {
        nrow(x$surface_geometry_repairs$simplified_notches)
    } else {
        0L
    }
    n_src_unclosed <- if (
        is.list(x$surface_geometry_repairs) &&
            is.data.frame(x$surface_geometry_repairs$unclosed_source_rooms)
    ) {
        nrow(x$surface_geometry_repairs$unclosed_source_rooms)
    } else {
        0L
    }
    geom_extra <- if (
        n_holes > 0L || n_slivers > 0L || n_notches > 0L || n_src_unclosed > 0L
    ) {
        sprintf(
            ", %d holes, %d omitted slivers, %d notches, %d source-open rooms",
            as.integer(n_holes),
            as.integer(n_slivers),
            as.integer(n_notches),
            as.integer(n_src_unclosed)
        )
    } else {
        ""
    }
    n_win <- if (is.data.frame(x$windows)) nrow(x$windows) else 0L
    n_wbind <- if (is.data.frame(x$window_bindings)) {
        nrow(x$window_bindings)
    } else {
        0L
    }
    n_open <- if (is.data.frame(x$opening_schedules)) {
        nrow(x$opening_schedules)
    } else {
        0L
    }
    n_vent <- if (is.data.frame(x$ventilation)) nrow(x$ventilation) else 0L
    n_vent_conv <- if (n_vent > 0L) {
        sum(x$ventilation$status == "converted", na.rm = TRUE)
    } else {
        0L
    }
    n_vent_skip <- n_vent - n_vent_conv
    n_mix <- if (is.data.frame(x$interzone_mixing)) {
        nrow(x$interzone_mixing)
    } else {
        0L
    }
    n_sched_files <- length(x$schedules$files)
    n_temp_conf <- if (is.data.frame(x$schedules$temperature_conflicts)) {
        nrow(x$schedules$temperature_conflicts)
    } else {
        0L
    }
    n_ems <- if (is.data.frame(x$ems)) nrow(x$ems) else 0L
    ems_desc <- if (n_ems > 0L) {
        sprintf(
            "%d program(s) (%s)",
            n_ems,
            paste(unique(x$ems$purpose), collapse = ", ")
        )
    } else {
        "0 programs"
    }
    n_solar_bind <- if (is.data.frame(x$solar$bindings)) {
        nrow(x$solar$bindings)
    } else {
        0L
    }
    n_solar_recv <- if (is.data.frame(x$solar$receivers)) {
        nrow(x$solar$receivers)
    } else {
        0L
    }
    n_sc_people <- length(x$state_controls$people)
    n_sc_vent <- length(x$state_controls$ventilation)
    n_sc_tol <- if (is.data.frame(x$state_controls$thermostat_tolerance)) {
        sum(
            x$state_controls$thermostat_tolerance$status == "active",
            na.rm = TRUE
        )
    } else {
        0L
    }
    n_term <- if (is.data.frame(x$hvac$terminals)) {
        nrow(x$hvac$terminals)
    } else {
        0L
    }
    n_water <- if (is.data.frame(x$hvac$water)) nrow(x$hvac$water) else 0L
    hvac_state <- if (!is.null(x$hvac$source$state)) {
        x$hvac$source$state
    } else {
        "unknown"
    }
    n_aux <- if (
        is.list(x$auxiliary_energy) && is.data.frame(x$auxiliary_energy$records)
    ) {
        nrow(x$auxiliary_energy$records)
    } else {
        0L
    }
    n_heat_rooms <- if (
        is.list(x$heating_system) &&
            !is.null(x$heating_system$active_heating_pipe_rooms)
    ) {
        as.integer(x$heating_system$active_heating_pipe_rooms)
    } else {
        0L
    }

    lines <- c(
        "<destep_idf_audit>",
        sprintf(
            "  Versions:     target %s (generated %s; transition: %s)",
            x$versions$target,
            x$versions$generation,
            x$versions$transition
        ),
        sprintf(
            "  Options:      storey=%s | convection=%s | solar=%s | vent_density=%s | vent_control=%s | occupant_sensible=%s | thermostat_tol=%s",
            x$options$storey_multiplier,
            x$options$surface_convection,
            x$options$solar_distribution,
            x$options$ventilation_density,
            x$options$ventilation_control,
            x$options$occupant_sensible,
            x$options$thermostat_tolerance
        ),
        sprintf(
            "  HVAC:         requested=%s, resolved=%s, source=%s (%d terminals, %d water loops)",
            x$hvac$requested,
            x$hvac$resolved,
            hvac_state,
            n_term,
            n_water
        ),
        sprintf(
            "  Geometry:     %d surfaces (%d unequal-multiplier boundary pairs%s)",
            n_surf,
            n_bound,
            geom_extra
        ),
        sprintf(
            "  Windows:      %d windows (%d restored bindings, %d unconverted opening schedules)",
            n_win,
            n_wbind,
            n_open
        ),
        sprintf(
            "  Ventilation:  %d relations (%d converted, %d skipped), %d interzone mixing",
            n_vent,
            n_vent_conv,
            n_vent_skip,
            n_mix
        ),
        sprintf(
            "  Schedules:    format=%s, %d files, %d temperature conflicts",
            x$schedules$format,
            n_sched_files,
            n_temp_conf
        ),
        sprintf("  EMS:          %s", ems_desc),
        sprintf(
            "  Solar:        %d bindings, %d receivers (audit-only)",
            n_solar_bind,
            n_solar_recv
        ),
        sprintf(
            "  State ctrl:   %d people, %d ventilation, %d active tolerance zones",
            n_sc_people,
            n_sc_vent,
            as.integer(n_sc_tol)
        ),
        sprintf(
            "  Aux/Heat:     %d auxiliary electricity record(s) (non-heat-balance); %d active heating-pipe room(s)",
            n_aux,
            n_heat_rooms
        )
    )
    cat(paste(lines, collapse = "\n"), "\n", sep = "")
    invisible(x)
}

#' @rdname destep_audit
#' @export
print.destep_epw_audit <- function(x, ...) {
    tz_label <- if (is.numeric(x$time_zone) && length(x$time_zone) == 1L) {
        sprintf("%+g", x$time_zone)
    } else {
        as.character(x$time_zone)
    }
    lines <- c(
        "<destep_epw_audit>",
        sprintf(
            "  Climate:      ID %s (%d hours, %g..%g, TZ %s, EPW year %d)",
            x$climate_id,
            as.integer(x$hour_count),
            x$hour_minimum,
            x$hour_maximum,
            tz_label,
            as.integer(x$epw_year)
        ),
        sprintf(
            "  Radiation:    %s (requested: %s; reason: %s)",
            x$radiation_time,
            x$radiation_time_requested,
            x$radiation_time_selection_reason
        ),
        sprintf(
            "  Solar checks: max DNI %.1f W/m2 | DHI>GHI rounding: %d h | partial sunlight: %d h",
            x$maximum_derived_dni_w_m2,
            as.integer(x$dhi_above_ghi_rounding_hours),
            as.integer(x$partial_sunlight_hours)
        ),
        sprintf(
            "  Repairs:      mode=%s | wind (WS=%d h, WD=%d h) | supersat=%d h | dhi_clamp=%d h | night_beam=%d h | dni_cap=%d h",
            as.character(x$weather_repair),
            as.integer(x$wind_speed_filled_hours),
            as.integer(x$wind_direction_filled_hours),
            as.integer(x$supersaturation_hours),
            as.integer(x$dhi_clamped_to_ghi_hours),
            as.integer(x$night_beam_zeroed_hours),
            as.integer(x$dni_capped_hours)
        )
    )
    cat(paste(lines, collapse = "\n"), "\n", sep = "")
    invisible(x)
}

#' @rdname destep_audit
#' @export
summary.destep_audit <- function(object, ...) {
    if (inherits(object, "destep_idf_audit")) {
        n_vent <- nrow(object$ventilation)
        n_vent_conv <- if (n_vent > 0L) {
            sum(object$ventilation$status == "converted", na.rm = TRUE)
        } else {
            0L
        }
        n_vent_skip <- as.integer(n_vent - n_vent_conv)
        n_holes <- if (
            is.list(object$surface_geometry_repairs) &&
                is.data.frame(object$surface_geometry_repairs$structural_holes)
        ) {
            as.integer(sum(
                object$surface_geometry_repairs$structural_holes$hole_count
            ))
        } else {
            0L
        }
        n_slivers <- if (
            is.list(object$surface_geometry_repairs) &&
                is.data.frame(object$surface_geometry_repairs$omitted_slivers)
        ) {
            nrow(object$surface_geometry_repairs$omitted_slivers)
        } else {
            0L
        }
        n_notches <- if (
            is.list(object$surface_geometry_repairs) &&
                is.data.frame(
                    object$surface_geometry_repairs$simplified_notches
                )
        ) {
            nrow(object$surface_geometry_repairs$simplified_notches)
        } else {
            0L
        }
        n_src_unclosed <- if (
            is.list(object$surface_geometry_repairs) &&
                is.data.frame(
                    object$surface_geometry_repairs$unclosed_source_rooms
                )
        ) {
            nrow(object$surface_geometry_repairs$unclosed_source_rooms)
        } else {
            0L
        }
        n_aux <- if (
            is.list(object$auxiliary_energy) &&
                is.data.frame(object$auxiliary_energy$records)
        ) {
            nrow(object$auxiliary_energy$records)
        } else {
            0L
        }
        n_heat_rooms <- if (
            is.list(object$heating_system) &&
                !is.null(object$heating_system$active_heating_pipe_rooms)
        ) {
            as.integer(object$heating_system$active_heating_pipe_rooms)
        } else {
            0L
        }
        counts <- c(
            surfaces = nrow(object$surface_geometry),
            surface_boundaries = nrow(object$surface_boundaries),
            expanded_zones = as.integer(
                object$storey_expansion$totals$expanded_zones
            ),
            structural_holes = n_holes,
            omitted_slivers = n_slivers,
            simplified_notches = n_notches,
            unclosed_source_rooms = n_src_unclosed,
            windows = nrow(object$windows),
            window_bindings = nrow(object$window_bindings),
            opening_schedules = nrow(object$opening_schedules),
            ventilation_total = n_vent,
            ventilation_converted = as.integer(n_vent_conv),
            ventilation_skipped = n_vent_skip,
            interzone_mixing = nrow(object$interzone_mixing),
            schedule_files = length(object$schedules$files),
            temperature_conflicts = nrow(
                object$schedules$temperature_conflicts
            ),
            ems_programs = nrow(object$ems),
            solar_bindings = nrow(object$solar$bindings),
            solar_receivers = nrow(object$solar$receivers),
            hvac_terminals = nrow(object$hvac$terminals),
            hvac_water = nrow(object$hvac$water),
            hvac_air_treatment = length(object$hvac$air_treatment),
            state_control_people = length(object$state_controls$people),
            state_control_ventilation = length(
                object$state_controls$ventilation
            ),
            auxiliary_energy_records = n_aux,
            active_heating_pipe_rooms = n_heat_rooms,
            state_control_thermostat_tolerance = if (
                is.data.frame(object$state_controls$thermostat_tolerance)
            ) {
                as.integer(sum(
                    object$state_controls$thermostat_tolerance$status ==
                        "active",
                    na.rm = TRUE
                ))
            } else {
                0L
            }
        )
        ems_purposes <- if (nrow(object$ems) > 0L) {
            unique(object$ems$purpose)
        } else {
            character()
        }
        flags <- c(
            has_ems = nrow(object$ems) > 0L,
            has_storey_expansion = identical(
                object$options$storey_multiplier,
                "expand"
            ),
            has_unequal_multipliers = nrow(object$surface_boundaries) > 0L,
            has_structural_holes = n_holes > 0L,
            has_omitted_slivers = n_slivers > 0L,
            has_simplified_notches = n_notches > 0L,
            has_unclosed_source_rooms = n_src_unclosed > 0L,
            has_restored_window_bindings = nrow(object$window_bindings) > 0L,
            has_unconverted_opening_schedules = nrow(object$opening_schedules) >
                0L,
            has_skipped_ventilation = n_vent_skip > 0L,
            has_temperature_conflicts = nrow(
                object$schedules$temperature_conflicts
            ) >
                0L,
            has_auxiliary_energy = n_aux > 0L,
            has_active_heating_pipes = n_heat_rooms > 0L
        )
        return(structure(
            list(
                type = "idf",
                versions = object$versions,
                modes = list(
                    hvac_requested = object$hvac$requested,
                    hvac_resolved = object$hvac$resolved,
                    hvac_source_state = object$hvac$source$state,
                    schedule_format = object$schedules$format,
                    storey_multiplier = object$options$storey_multiplier,
                    surface_convection = object$options$surface_convection,
                    solar_distribution = object$options$solar_distribution,
                    ventilation_density = object$options$ventilation_density,
                    ventilation_control = object$options$ventilation_control,
                    occupant_sensible = object$options$occupant_sensible,
                    thermostat_tolerance = object$options$thermostat_tolerance
                ),
                counts = counts,
                ems_purposes = ems_purposes,
                flags = flags
            ),
            class = "summary_destep_audit"
        ))
    }

    if (inherits(object, "destep_epw_audit")) {
        n_dhi_clamp <- if (is.null(object$dhi_clamped_to_ghi_hours)) {
            0L
        } else {
            as.integer(object$dhi_clamped_to_ghi_hours)
        }
        n_night_zero <- if (is.null(object$night_beam_zeroed_hours)) {
            0L
        } else {
            as.integer(object$night_beam_zeroed_hours)
        }
        n_dni_cap <- if (is.null(object$dni_capped_hours)) {
            0L
        } else {
            as.integer(object$dni_capped_hours)
        }
        counts <- c(
            hours = as.integer(object$hour_count),
            wind_speed_filled_hours = as.integer(
                object$wind_speed_filled_hours
            ),
            wind_direction_filled_hours = as.integer(
                object$wind_direction_filled_hours
            ),
            supersaturation_hours = as.integer(object$supersaturation_hours),
            dhi_above_ghi_rounding_hours = as.integer(
                object$dhi_above_ghi_rounding_hours
            ),
            dhi_clamped_to_ghi_hours = n_dhi_clamp,
            night_beam_zeroed_hours = n_night_zero,
            dni_capped_hours = n_dni_cap,
            partial_sunlight_hours = as.integer(object$partial_sunlight_hours)
        )
        flags <- c(
            has_wind_repairs = (object$wind_speed_filled_hours +
                object$wind_direction_filled_hours) >
                0L,
            has_supersaturation_repairs = object$supersaturation_hours > 0L,
            has_dhi_rounding = object$dhi_above_ghi_rounding_hours > 0L,
            has_weather_repairs = (n_dhi_clamp + n_night_zero + n_dni_cap) > 0L
        )
        return(structure(
            list(
                type = "epw",
                climate_id = object$climate_id,
                time_zone = object$time_zone,
                radiation_time = object$radiation_time,
                radiation_time_requested = object$radiation_time_requested,
                radiation_time_selection_reason = object$radiation_time_selection_reason,
                maximum_derived_dni_w_m2 = object$maximum_derived_dni_w_m2,
                counts = counts,
                flags = flags
            ),
            class = "summary_destep_audit"
        ))
    }

    abort(
        "`object` must inherit from 'destep_idf_audit' or 'destep_epw_audit'.",
        class = "destep_invalid_audit_target"
    )
}

#' @rdname destep_audit
#' @export
print.summary_destep_audit <- function(x, ...) {
    active_flags <- names(x$flags)[x$flags]
    flag_text <- if (length(active_flags) > 0L) {
        paste(active_flags, collapse = ", ")
    } else {
        "none"
    }
    if (identical(x$type, "idf")) {
        lines <- c(
            "<summary_destep_audit (idf)>",
            sprintf(
                "  Versions:  target=%s, generation=%s, transition=%s",
                x$versions$target,
                x$versions$generation,
                x$versions$transition
            ),
            sprintf(
                "  Modes:     hvac=%s->%s | schedules=%s | storey=%s | convection=%s | solar=%s | vent=%s/%s | occupant=%s | tol=%s",
                x$modes$hvac_requested,
                x$modes$hvac_resolved,
                x$modes$schedule_format,
                x$modes$storey_multiplier,
                x$modes$surface_convection,
                x$modes$solar_distribution,
                x$modes$ventilation_density,
                x$modes$ventilation_control,
                x$modes$occupant_sensible,
                x$modes$thermostat_tolerance
            ),
            sprintf(
                "  Counts:    surfaces=%d, windows=%d, ventilation=%d (%d skipped), mixing=%d, ems=%d",
                x$counts[["surfaces"]],
                x$counts[["windows"]],
                x$counts[["ventilation_total"]],
                x$counts[["ventilation_skipped"]],
                x$counts[["interzone_mixing"]],
                x$counts[["ems_programs"]]
            ),
            sprintf("  Flags:     %s", flag_text)
        )
    } else {
        lines <- c(
            "<summary_destep_audit (epw)>",
            sprintf(
                "  Climate:   ID=%s, hours=%d, TZ=%+g",
                x$climate_id,
                x$counts[["hours"]],
                x$time_zone
            ),
            sprintf(
                "  Radiation: %s (requested=%s, max DNI=%.1f W/m2)",
                x$radiation_time,
                x$radiation_time_requested,
                x$maximum_derived_dni_w_m2
            ),
            sprintf("  Flags:     %s", flag_text)
        )
    }
    cat(paste(lines, collapse = "\n"), "\n", sep = "")
    invisible(x)
}

# Recursively copy nested data.table objects while preserving list structure,
# names, and S3 classes so callers cannot mutate cached audit tables in place.
audit__copy <- function(x) {
    if (data.table::is.data.table(x)) {
        return(data.table::copy(x))
    }
    if (is.data.frame(x)) {
        return(x)
    }
    if (is.list(x)) {
        attrs <- attributes(x)
        out <- lapply(x, audit__copy)
        attributes(out) <- attrs
        return(out)
    }
    x
}

# Return a defensive copy of a non-empty data.table, or the canonical typed
# 0-row fallback table when NULL or empty.
audit__or_empty <- function(x, empty_fn) {
    if (is.null(x) || !is.data.frame(x) || nrow(x) == 0L) {
        return(empty_fn())
    }
    if (data.table::is.data.table(x)) {
        return(data.table::copy(x))
    }
    data.table::as.data.table(x)
}

# Canonical 0-row typed table constructors ensuring every table slot in
# destep_idf_audit keeps stable column names and types on empty models.
audit__empty_window_bindings <- function() {
    data.table::data.table(
        window_id = integer(),
        side = integer(),
        surface_id = integer(),
        enclosure_id = integer(),
        host_surface_id = integer(),
        original_of_room = integer(),
        original_type = integer(),
        restored_of_room = integer(),
        restored_type = integer()
    )
}

audit__empty_surface_boundaries <- function() {
    data.table::data.table(
        source_surface = integer(),
        peer_source_surface = integer(),
        room = character(),
        peer_room = character(),
        storey = integer(),
        peer_storey = integer(),
        multiplier = numeric(),
        peer_multiplier = numeric()
    )
}

audit__empty_surface_geometry <- function() {
    data.table::data.table(
        output_id = character(),
        source_surface = integer(),
        source_plane = integer(),
        target_name = character(),
        room = character(),
        type = character(),
        construction = character(),
        boundary = character(),
        peer = character(),
        area = numeric(),
        vertices = integer()
    )
}

audit__empty_surface_geometry_repairs <- function() {
    list(
        structural_holes = data.table::data.table(
            source_plane = integer(),
            hole_count = integer(),
            outer_area = numeric(),
            hole_area = numeric(),
            net_area = numeric(),
            part_count = integer()
        ),
        omitted_slivers = data.table::data.table(
            source_plane = integer(),
            enclosure_ids = character(),
            rooms = character(),
            kind_enclosure = integer(),
            part_index = integer(),
            raw_area = numeric(),
            sliver_width = numeric(),
            reason = character()
        ),
        simplified_notches = data.table::data.table(
            source_plane = integer(),
            raw_area = numeric(),
            kept_area = numeric(),
            area_delta = numeric(),
            relative_delta = numeric()
        ),
        unclosed_source_rooms = data.table::data.table(
            room = character(),
            defects_source = integer(),
            defects_engine = integer()
        )
    )
}

audit__empty_hvac_terminals <- function() {
    data.table::data.table(
        room_id = integer(),
        zone_name = character(),
        availability_schedule = character(),
        heating_schedule = character(),
        cooling_schedule = character(),
        volume_m3 = numeric(),
        terminal_capacity_w = numeric(),
        terminal_type = integer(),
        terminal_type_origin = character(),
        terminal_has_reheat = logical(),
        minimum_supply_flow_m3_s = numeric(),
        maximum_supply_flow_m3_s = numeric(),
        outdoor_air_flow_m3_s = numeric(),
        outdoor_air_allocation_origin = character(),
        ac_system_id = integer()
    )
}

audit__empty_hvac_water <- function() {
    data.table::data.table(
        ahu_id = integer(),
        water_type = integer(),
        role = character(),
        schedule_id = integer(),
        schedule_name = character(),
        minimum_c = numeric(),
        maximum_c = numeric()
    )
}

audit__empty_windows <- function() {
    data.table::data.table(
        WINDOW_ID = integer(),
        TYPE_ID = integer(),
        TYPE_NAME = character(),
        SIMPLE_GLAZING_NAME = character(),
        K = numeric(),
        SC = numeric(),
        NOMINAL_SHGC = numeric(),
        SIDE1_BLACKNESS = numeric(),
        SIDE2_BLACKNESS = numeric(),
        REPRESENTATION = character(),
        UNREPRESENTED = character(),
        ROW_K = numeric(),
        SOURCE_ROW_K_PRESENT = logical(),
        LAYER_NUM = integer(),
        DETAILED_EQUIVALENT = logical(),
        GLASS_RESISTANCE = numeric(),
        NORMAL_SOLAR_TAU = numeric(),
        NORMAL_SOLAR_RHO = numeric(),
        SOURCE_LIGHT_TRANS_RATIO = numeric(),
        SOURCE_LIGHT_REFLECT_RATIO = numeric(),
        SOURCE_VISIBLE_USAGE = character(),
        NORMAL_VISIBLE_TAU = numeric(),
        NORMAL_VISIBLE_RHO = numeric(),
        NATIVE_DIFFUSE_TAU = numeric(),
        NATIVE_DIFFUSE_ALPHA = numeric(),
        TYPE_CONSTRUCTION_NAME = character()
    )
}

audit__empty_opening_schedules <- function() {
    data.table::data.table(
        OBJECT_TYPE = character(),
        OBJECT_ID = integer(),
        OBJECT_NAME = character(),
        SCHEDULE_ID = integer(),
        SCHEDULE_NAME = character()
    )
}

audit__empty_ventilation <- function() {
    data.table::data.table(
        relation_id = integer(),
        room_id = integer(),
        room_name = character(),
        relation_kind = character(),
        vent_type = integer(),
        status = character(),
        skip_reason = character(),
        energyplus_class = character(),
        energyplus_name = character(),
        schedule_name = character(),
        max_schedule_name = character(),
        air_changes_per_hour = numeric(),
        density_basis = character(),
        range_control_method = character(),
        range_control_fidelity = character(),
        range_control_converted = logical(),
        variant_vent_enabled = logical(),
        variant_vent_selection = character(),
        increment_ach = numeric()
    )
}

audit__empty_interzone_mixing <- function() {
    data.table::data.table(
        zone_name = character(),
        source_zone_name = character(),
        object_name = character(),
        relation_id = integer(),
        schedule_name = character(),
        air_changes_per_hour = numeric()
    )
}

audit__empty_temperature_conflicts <- function() {
    data.table::data.table(
        HEATING_ID = integer(),
        COOLING_ID = integer(),
        AC_SCHEDULE_ID = integer(),
        ROOM_IDS = list(),
        ROOM_NAMES = list(),
        HOURS = integer(),
        ACTIVE_HOURS = integer(),
        FIRST_HOUR_INDEX = integer(),
        HEATING_C = double(),
        COOLING_C = double(),
        REPAIRED_SCHEDULE_NAME = character()
    )
}

audit__empty_solar <- function() {
    list(
        bindings = data.table::data.table(
            WINDOW_ID = integer(),
            MODE_ID = integer(),
            DIST_AIR = double(),
            DIST_ROOF = double(),
            DIST_FLOOR = double(),
            DIST_AROUND = double(),
            SOURCE_STATUS = character(),
            SURFACE_WEIGHT_SUM = double()
        ),
        receivers = data.table::data.table(
            GROUP_ID = integer(),
            ROOM_ID = integer(),
            SURFACE_ID = integer(),
            RAW_AREA = double(),
            AZIMUTH = double(),
            ROOM_COUNT = integer(),
            FAMILY = character(),
            SCOPE = character()
        ),
        target = "EnergyPlus building-level solar algorithm",
        distribution = list(
            requested = "auto",
            effective = "FullExterior",
            selection = "auto_no_exterior_windows",
            n_solar_zones = 0L,
            n_nonconvex_zones = 0L,
            zones = data.table::data.table(
                ZONE = character(),
                CONVEX = logical(),
                REASON = character(),
                MAX_OUTSIDE_DIST_M = numeric()
            )
        ),
        limits = c(
            "Saved weights and raw receiver metadata are retained, not applied as target heat sources.",
            "Weights are not normalized to one; a non-unit sum is not evidence of whole-model energy loss.",
            "Native absorption node placement, glass capacity and shared-group dynamics are not reproduced."
        )
    )
}

audit__empty_storey_expansion <- function(mode = "group") {
    list(
        mode = as.character(mode),
        storeys = data.table::data.table(
            storey_id = integer(),
            storey_name = character(),
            multiplier = integer(),
            height_m = numeric(),
            z_min_m = numeric(),
            z_max_m = numeric(),
            delta_z_base_m = numeric(),
            topology = character(),
            rooms = integer(),
            expanded_zones = integer(),
            converted_internal_roofs = integer(),
            converted_internal_airfloors = integer(),
            synthesized_internal_interfaces = integer()
        ),
        totals = list(
            source_zones = 0L,
            expanded_zones = 0L,
            expected_floor_area_m2 = 0,
            expanded_floor_area_m2 = 0,
            expected_volume_m3 = 0,
            expanded_volume_m3 = 0
        )
    )
}

audit__clean_storey_expansion <- function(storey_expansion, mode = "group") {
    empty <- audit__empty_storey_expansion(mode = mode)
    if (is.null(storey_expansion) || !is.list(storey_expansion)) {
        return(empty)
    }
    totals <- if (is.list(storey_expansion$totals)) {
        list(
            source_zones = as.integer(
                if (is.null(storey_expansion$totals$source_zones)) {
                    0L
                } else {
                    storey_expansion$totals$source_zones
                }
            ),
            expanded_zones = as.integer(
                if (is.null(storey_expansion$totals$expanded_zones)) {
                    0L
                } else {
                    storey_expansion$totals$expanded_zones
                }
            ),
            expected_floor_area_m2 = as.numeric(
                if (is.null(storey_expansion$totals$expected_floor_area_m2)) {
                    0
                } else {
                    storey_expansion$totals$expected_floor_area_m2
                }
            ),
            expanded_floor_area_m2 = as.numeric(
                if (is.null(storey_expansion$totals$expanded_floor_area_m2)) {
                    0
                } else {
                    storey_expansion$totals$expanded_floor_area_m2
                }
            ),
            expected_volume_m3 = as.numeric(
                if (is.null(storey_expansion$totals$expected_volume_m3)) {
                    0
                } else {
                    storey_expansion$totals$expected_volume_m3
                }
            ),
            expanded_volume_m3 = as.numeric(
                if (is.null(storey_expansion$totals$expanded_volume_m3)) {
                    0
                } else {
                    storey_expansion$totals$expanded_volume_m3
                }
            )
        )
    } else {
        empty$totals
    }
    list(
        mode = if (is.null(storey_expansion$mode)) {
            as.character(mode)
        } else {
            as.character(storey_expansion$mode)
        },
        storeys = audit__or_empty(
            storey_expansion$storeys,
            function() empty$storeys
        ),
        totals = totals
    )
}

# Project the internal 35+-column ROOM_RELATION working table into a curated,
# stable snake_case ventilation audit table without leaking raw SQL columns
# (START_POINT_ID, END_POINT_ID, EXT_PROPERTY, CAN_CONVERT, OF_BUILDING, etc.).
audit__ventilation_table <- function(relation) {
    if (is.null(relation) || !is.data.frame(relation) || nrow(relation) == 0L) {
        return(audit__empty_ventilation())
    }
    converted <- is.na(relation$SKIP_REASON)
    data.table::data.table(
        relation_id = as.integer(relation$ID),
        room_id = as.integer(relation$ROOM_ID),
        room_name = as.character(relation$ROOM_NAME),
        relation_kind = as.character(relation$RELATION_KIND),
        vent_type = as.integer(relation$VENT_TYPE),
        status = data.table::fifelse(converted, "converted", "skipped"),
        skip_reason = as.character(relation$SKIP_REASON),
        energyplus_class = as.character(relation$ENERGYPLUS_CLASS),
        energyplus_name = data.table::fifelse(
            converted,
            as.character(relation$ENERGYPLUS_NAME),
            NA_character_
        ),
        schedule_name = as.character(relation$SCHEDULE_NAME),
        max_schedule_name = as.character(relation$MAX_SCHEDULE_NAME),
        air_changes_per_hour = as.numeric(relation$AIR_CHANGES_PER_HOUR),
        density_basis = as.character(relation$DENSITY_BASIS),
        range_control_method = as.character(relation$RANGE_CONTROL_METHOD),
        range_control_fidelity = as.character(relation$RANGE_CONTROL_FIDELITY),
        range_control_converted = as.logical(relation$RANGE_CONTROL_CONVERTED),
        variant_vent_enabled = as.logical(relation$VARIANT_VENT_ENABLED),
        variant_vent_selection = as.character(relation$VARIANT_VENT_SELECTION),
        increment_ach = as.numeric(relation$INCREMENT_AIR_CHANGES_PER_HOUR)
    )
}

# Deduplicate option and EMS fields already represented at the top level of
# destep_idf_audit so state_controls retains only its own registers and policy.
audit__clean_state_controls <- function(state_controls) {
    if (is.null(state_controls) || !is.list(state_controls)) {
        return(list(
            people = list(),
            ventilation = list(),
            thermostat_tolerance = state_controls__empty_tolerance_audit(),
            source_results_consumed = FALSE,
            prediction_site_policy = "EnergyPlus_location_policy",
            limitations = character()
        ))
    }
    list(
        people = if (is.null(state_controls$people)) {
            list()
        } else {
            state_controls$people
        },
        ventilation = if (is.null(state_controls$ventilation)) {
            list()
        } else {
            state_controls$ventilation
        },
        thermostat_tolerance = audit__or_empty(
            state_controls$thermostat_tolerance,
            state_controls__empty_tolerance_audit
        ),
        source_results_consumed = isTRUE(
            state_controls$source_results_consumed
        ),
        prediction_site_policy = if (
            is.null(state_controls$prediction_site_policy)
        ) {
            "EnergyPlus_location_policy"
        } else {
            as.character(state_controls$prediction_site_policy)
        },
        limitations = if (is.null(state_controls$limitations)) {
            character()
        } else {
            as.character(state_controls$limitations)
        }
    )
}

# Return an empty typed auxiliary_energy audit container.
audit__empty_auxiliary_energy <- function() {
    list(
        records = data.table::data.table(
            source_table = character(),
            id = integer(),
            name = character(),
            schedule_id = integer(),
            heat_balance_impact = character(),
            status = character(),
            reason = character()
        ),
        heat_balance_policy = "never_convert_to_internal_gains",
        limits = paste0(
            "ENERGY_LIFT_ESCALATOR, ENERGY_PUMP_FAN, and ENERGY_PUMP_GROUP ",
            "are non-heat-balance building auxiliary electricity inputs; they ",
            "are excluded from DeST bshell zone heat balance and are never ",
            "converted to room internal gains."
        )
    )
}

# Return an empty typed heating_system audit container.
audit__empty_heating_system <- function() {
    list(
        heating_system_rows = 0L,
        heating_pipe_rows = 0L,
        active_heating_pipe_rooms = 0L,
        radiator_area_default_rooms = 0L,
        fcu_max_fields_present = FALSE,
        status = "absent",
        rooms = data.table::data.table(
            room_id = integer(),
            room_name = character(),
            of_heating_pipe = integer(),
            radiator_area = numeric(),
            radiator_flow_schedule = integer(),
            status = character()
        ),
        limits = paste0(
            "HEATING_SYSTEM, ROOM.RADIATOR_AREA, and ROOM.SET_FCU_MAX_* ",
            "are inert DeST template defaults when ROOM.OF_HEATING_PIPE <= 0; ",
            "unconverted radiator warnings are emitted only when ",
            "ROOM.OF_HEATING_PIPE > 0."
        )
    )
}

# Audit non-heat-balance building auxiliary electricity tables without ever
# projecting them into room internal gains.
audit__auxiliary_energy <- function(dest) {
    empty_aux <- audit__empty_auxiliary_energy()
    aux_tables <- c(
        "ENERGY_LIFT_ESCALATOR",
        "ENERGY_PUMP_FAN",
        "ENERGY_PUMP_GROUP"
    )
    present_tables <- intersect(aux_tables, db_list_tables(dest))
    if (length(present_tables) == 0L) {
        return(empty_aux)
    }

    reason_text <- paste0(
        "Non-heat-balance auxiliary electricity; excluded from zone internal ",
        "gains and thermal balance per DeST bshell/dbporter."
    )
    chunks <- vector("list", length(present_tables))
    n_chunks <- 0L
    for (tbl in present_tables) {
        if (!db_has_rows(dest, tbl)) {
            next
        }
        dt <- db__read_table_cached(dest, tbl)
        if (nrow(dt) == 0L) {
            next
        }
        n <- nrow(dt)
        n_chunks <- n_chunks + 1L
        chunks[[n_chunks]] <- data.table::data.table(
            source_table = rep(tbl, n),
            id = if ("ID" %in% names(dt)) {
                as.integer(dt$ID)
            } else {
                rep(NA_integer_, n)
            },
            name = if ("NAME" %in% names(dt)) {
                as.character(dt$NAME)
            } else {
                rep(NA_character_, n)
            },
            schedule_id = if ("SCHEDULE" %in% names(dt)) {
                as.integer(dt$SCHEDULE)
            } else {
                rep(NA_integer_, n)
            },
            heat_balance_impact = rep("none", n),
            status = rep("audited_not_converted", n),
            reason = rep(reason_text, n)
        )
    }
    if (n_chunks == 0L) {
        return(empty_aux)
    }
    list(
        records = data.table::rbindlist(
            chunks[seq_len(n_chunks)],
            use.names = TRUE
        ),
        heat_balance_policy = empty_aux$heat_balance_policy,
        limits = empty_aux$limits
    )
}

# Audit HEATING_SYSTEM, ROOM.RADIATOR_AREA, and ROOM.SET_FCU_MAX_* template
# defaults. Native dbporter/bshell evidence shows these remain inert whenever
# ROOM.OF_HEATING_PIPE <= 0; warn only when ROOM.OF_HEATING_PIPE > 0.
audit__heating_system <- function(dest, warn_unconverted = TRUE) {
    checkmate::assert_flag(warn_unconverted)
    empty_heat <- audit__empty_heating_system()
    tables <- db_list_tables(dest)

    heating_system_rows <- if ("HEATING_SYSTEM" %in% tables) {
        nrow(db__read_table_cached(dest, "HEATING_SYSTEM"))
    } else {
        0L
    }
    heating_pipe_rows <- if ("HEATING_PIPE" %in% tables) {
        nrow(db__read_table_cached(dest, "HEATING_PIPE"))
    } else {
        0L
    }
    rooms_dt <- if ("ROOM" %in% tables) {
        db__read_table_cached(dest, "ROOM")
    } else {
        data.table::data.table()
    }

    fcu_max_fields_present <- all(
        c("SET_FCU_MAX_COOL", "SET_FCU_MAX_HEAT") %in% names(rooms_dt)
    )
    radiator_area_default_rooms <- if ("RADIATOR_AREA" %in% names(rooms_dt)) {
        rad_vals <- suppressWarnings(as.numeric(rooms_dt$RADIATOR_AREA))
        sum(!is.na(rad_vals) & rad_vals > 0)
    } else {
        0L
    }

    active_idx <- if ("OF_HEATING_PIPE" %in% names(rooms_dt)) {
        pipe_vals <- suppressWarnings(as.integer(rooms_dt$OF_HEATING_PIPE))
        which(!is.na(pipe_vals) & pipe_vals > 0L)
    } else {
        integer()
    }

    if (length(active_idx) > 0L) {
        sub_rooms <- collapse::ss(rooms_dt, active_idx)
        active_table <- data.table::data.table(
            room_id = if ("ID" %in% names(sub_rooms)) {
                as.integer(sub_rooms$ID)
            } else {
                rep(NA_integer_, length(active_idx))
            },
            room_name = if ("NAME" %in% names(sub_rooms)) {
                as.character(sub_rooms$NAME)
            } else {
                rep(NA_character_, length(active_idx))
            },
            of_heating_pipe = as.integer(sub_rooms$OF_HEATING_PIPE),
            radiator_area = if ("RADIATOR_AREA" %in% names(sub_rooms)) {
                as.numeric(sub_rooms$RADIATOR_AREA)
            } else {
                rep(NA_real_, length(active_idx))
            },
            radiator_flow_schedule = if (
                "RADIATOR_FLOW_SCHEDULE" %in% names(sub_rooms)
            ) {
                as.integer(sub_rooms$RADIATOR_FLOW_SCHEDULE)
            } else {
                rep(NA_integer_, length(active_idx))
            },
            status = rep("unconverted_active_heating", length(active_idx))
        )
        if (isTRUE(warn_unconverted)) {
            sample_ids <- fmt_integer_sample(
                active_table$room_id[!is.na(active_table$room_id)]
            )
            warn(
                sprintf(
                    paste0(
                        "Found %d room(s) with active radiator heating-pipe ",
                        "reference ROOM.OF_HEATING_PIPE > 0 (ROOM.ID: %s). ",
                        "Physical radiator heating systems (HEATING_SYSTEM / ",
                        "HEATING_PIPE / ROOM.RADIATOR_AREA) are not converted ",
                        "by destep; see destep_audit(idf)$heating_system."
                    ),
                    nrow(active_table),
                    sample_ids
                ),
                class = "destep_unconverted_heating_system"
            )
        }
        return(list(
            heating_system_rows = as.integer(heating_system_rows),
            heating_pipe_rows = as.integer(heating_pipe_rows),
            active_heating_pipe_rooms = as.integer(nrow(active_table)),
            radiator_area_default_rooms = as.integer(
                radiator_area_default_rooms
            ),
            fcu_max_fields_present = fcu_max_fields_present,
            status = "unconverted_active_heating",
            rooms = active_table,
            limits = empty_heat$limits
        ))
    }

    status <- if (
        heating_system_rows > 0L ||
            heating_pipe_rows > 0L ||
            radiator_area_default_rooms > 0L ||
            fcu_max_fields_present
    ) {
        "inert_template_placeholder"
    } else {
        "absent"
    }
    list(
        heating_system_rows = as.integer(heating_system_rows),
        heating_pipe_rows = as.integer(heating_pipe_rows),
        active_heating_pipe_rooms = 0L,
        radiator_area_default_rooms = as.integer(radiator_area_default_rooms),
        fcu_max_fields_present = fcu_max_fields_present,
        status = status,
        rooms = empty_heat$rooms,
        limits = empty_heat$limits
    )
}

# Construct the canonical typed IDF conversion audit attached by to_idf().
# Enforces invariant schema across empty and populated models, deduplicates
# top-level options/EMS metadata, and projects curated ventilation diagnostics.
conv__build_idf_audit <- function(
    options,
    versions,
    ems_provenance = NULL,
    state_controls = NULL,
    window_bindings = NULL,
    surface_boundaries = NULL,
    surface_geometry = NULL,
    surface_geometry_repairs = NULL,
    hvac = NULL,
    windows = NULL,
    opening_schedules = NULL,
    ventilation = NULL,
    interzone_mixing = NULL,
    schedules = NULL,
    simulation = NULL,
    solar = NULL,
    auxiliary_energy = NULL,
    heating_system = NULL,
    storey_expansion = NULL
) {
    options <- conv__resolve_options(options)
    ems <- ems__combine_provenance(ems_provenance)

    hvac_audit <- if (is.list(hvac)) hvac$audit
    hvac_slot <- list(
        requested = if (is.list(hvac)) hvac$requested else options$hvac,
        resolved = if (is.list(hvac)) hvac$resolved else options$hvac,
        source = if (is.list(hvac)) hvac$source else NULL,
        terminals = audit__or_empty(
            if (!is.null(hvac_audit)) hvac_audit$terminals,
            audit__empty_hvac_terminals
        ),
        water = audit__or_empty(
            if (!is.null(hvac_audit)) hvac_audit$water,
            audit__empty_hvac_water
        ),
        air_treatment = if (
            !is.null(hvac_audit) && !is.null(hvac_audit$air_treatment)
        ) {
            hvac_audit$air_treatment
        } else {
            list()
        },
        effective_options = if (
            !is.null(hvac_audit) && !is.null(hvac_audit$effective_options)
        ) {
            hvac_audit$effective_options
        } else {
            list()
        }
    )

    sched_files <- if (is.list(schedules) && !is.null(schedules$files)) {
        as.character(schedules$files)
    } else {
        character()
    }
    schedules_slot <- list(
        format = options$schedule_format,
        files = sched_files,
        temperature_conflicts = audit__or_empty(
            if (is.list(schedules)) schedules$temperature_conflicts,
            audit__empty_temperature_conflicts
        ),
        run_period = options$run_period,
        calendar = "365 days; no daylight saving; date-based values"
    )

    solar_slot <- if (is.null(solar) || !is.list(solar)) {
        audit__empty_solar()
    } else {
        empty_solar <- audit__empty_solar()
        list(
            bindings = audit__or_empty(
                solar$bindings,
                function() empty_solar$bindings
            ),
            receivers = audit__or_empty(
                solar$receivers,
                function() empty_solar$receivers
            ),
            target = if (is.null(solar$target)) {
                empty_solar$target
            } else {
                as.character(solar$target)
            },
            distribution = if (
                is.null(solar$distribution) || !is.list(solar$distribution)
            ) {
                empty_solar$distribution
            } else {
                list(
                    requested = as.character(solar$distribution$requested),
                    effective = as.character(solar$distribution$effective),
                    selection = as.character(solar$distribution$selection),
                    n_solar_zones = as.integer(
                        solar$distribution$n_solar_zones
                    ),
                    n_nonconvex_zones = as.integer(
                        solar$distribution$n_nonconvex_zones
                    ),
                    zones = audit__or_empty(
                        solar$distribution$zones,
                        function() empty_solar$distribution$zones
                    )
                )
            },
            limits = if (is.null(solar$limits)) {
                empty_solar$limits
            } else {
                as.character(solar$limits)
            }
        )
    }

    empty_repairs <- audit__empty_surface_geometry_repairs()
    geom_repairs_slot <- list(
        structural_holes = audit__or_empty(
            if (is.list(surface_geometry_repairs)) {
                surface_geometry_repairs$structural_holes
            },
            function() empty_repairs$structural_holes
        ),
        omitted_slivers = audit__or_empty(
            if (is.list(surface_geometry_repairs)) {
                surface_geometry_repairs$omitted_slivers
            },
            function() empty_repairs$omitted_slivers
        ),
        simplified_notches = audit__or_empty(
            if (is.list(surface_geometry_repairs)) {
                surface_geometry_repairs$simplified_notches
            },
            function() empty_repairs$simplified_notches
        ),
        unclosed_source_rooms = audit__or_empty(
            if (is.list(surface_geometry_repairs)) {
                surface_geometry_repairs$unclosed_source_rooms
            },
            function() empty_repairs$unclosed_source_rooms
        )
    )

    empty_aux <- audit__empty_auxiliary_energy()
    aux_slot <- if (is.null(auxiliary_energy) || !is.list(auxiliary_energy)) {
        empty_aux
    } else {
        list(
            records = audit__or_empty(
                auxiliary_energy$records,
                function() empty_aux$records
            ),
            heat_balance_policy = if (
                is.null(auxiliary_energy$heat_balance_policy)
            ) {
                empty_aux$heat_balance_policy
            } else {
                as.character(auxiliary_energy$heat_balance_policy)
            },
            limits = if (is.null(auxiliary_energy$limits)) {
                empty_aux$limits
            } else {
                as.character(auxiliary_energy$limits)
            }
        )
    }

    empty_heat <- audit__empty_heating_system()
    heating_slot <- if (is.null(heating_system) || !is.list(heating_system)) {
        empty_heat
    } else {
        list(
            heating_system_rows = if (
                is.null(heating_system$heating_system_rows)
            ) {
                0L
            } else {
                as.integer(heating_system$heating_system_rows)
            },
            heating_pipe_rows = if (is.null(heating_system$heating_pipe_rows)) {
                0L
            } else {
                as.integer(heating_system$heating_pipe_rows)
            },
            active_heating_pipe_rooms = if (
                is.null(heating_system$active_heating_pipe_rooms)
            ) {
                0L
            } else {
                as.integer(heating_system$active_heating_pipe_rooms)
            },
            radiator_area_default_rooms = if (
                is.null(heating_system$radiator_area_default_rooms)
            ) {
                0L
            } else {
                as.integer(heating_system$radiator_area_default_rooms)
            },
            fcu_max_fields_present = isTRUE(
                heating_system$fcu_max_fields_present
            ),
            status = if (is.null(heating_system$status)) {
                empty_heat$status
            } else {
                as.character(heating_system$status)
            },
            rooms = audit__or_empty(
                heating_system$rooms,
                function() empty_heat$rooms
            ),
            limits = if (is.null(heating_system$limits)) {
                empty_heat$limits
            } else {
                as.character(heating_system$limits)
            }
        )
    }

    structure(
        list(
            versions = list(
                generation = as.character(versions$generation),
                target = as.character(versions$target),
                transition = as.character(versions$transition)
            ),
            options = options,
            ems = ems,
            equipment_moisture_policy = "preserve_source_input",
            state_controls = audit__clean_state_controls(state_controls),
            window_bindings = audit__or_empty(
                window_bindings,
                audit__empty_window_bindings
            ),
            surface_boundaries = audit__or_empty(
                surface_boundaries,
                audit__empty_surface_boundaries
            ),
            surface_geometry = audit__or_empty(
                surface_geometry,
                audit__empty_surface_geometry
            ),
            surface_geometry_repairs = geom_repairs_slot,
            hvac = hvac_slot,
            windows = audit__or_empty(windows, audit__empty_windows),
            opening_schedules = audit__or_empty(
                opening_schedules,
                audit__empty_opening_schedules
            ),
            ventilation = audit__ventilation_table(ventilation),
            interzone_mixing = audit__or_empty(
                interzone_mixing,
                audit__empty_interzone_mixing
            ),
            schedules = schedules_slot,
            simulation = simulation,
            solar = solar_slot,
            auxiliary_energy = aux_slot,
            heating_system = heating_slot,
            storey_expansion = audit__clean_storey_expansion(
                storey_expansion,
                mode = options$storey_multiplier
            )
        ),
        class = c("destep_idf_audit", "destep_audit")
    )
}

# Construct the canonical typed EPW conversion audit attached by to_epw().
epw__build_audit <- function(audit) {
    if (is.null(audit) || !is.list(audit)) {
        abort(
            "`audit` must be a named list of EPW conversion diagnostics.",
            class = "destep_invalid_audit_target"
        )
    }
    structure(
        audit__copy(unclass(audit)),
        class = c("destep_epw_audit", "destep_audit")
    )
}

# Inventory converter-owned EMS programs from structured provenance for
# standalone mode/EMS diagnostics and comment generation.
conv__mode_audit <- function(
    options,
    ems_provenance = NULL
) {
    options <- conv__resolve_options(options)
    effective <- unclass(options[c(
        "storey_multiplier",
        "surface_convection",
        "solar_distribution",
        "ventilation_density",
        "occupant_sensible",
        "ventilation_control",
        "thermostat_tolerance"
    )])
    prov <- ems__combine_provenance(ems_provenance)
    list(
        effective = effective,
        ems = prov,
        equipment_moisture_policy = "preserve_source_input"
    )
}

# Keep the chosen behavior visible in a saved IDF as well as the R attributes.
# Supports both full destep_idf_audit objects (reading audit$options) and
# lightweight conv__mode_audit() lists (reading audit$effective).
conv__mode_comments <- function(audit) {
    effective <- if (!is.null(audit$effective)) {
        audit$effective
    } else if (!is.null(audit$options)) {
        unclass(audit$options[c(
            "storey_multiplier",
            "surface_convection",
            "solar_distribution",
            "ventilation_density",
            "occupant_sensible",
            "ventilation_control",
            "thermostat_tolerance"
        )])
    } else {
        list()
    }
    settings <- paste(
        names(effective),
        unlist(effective),
        sep = "=",
        collapse = "; "
    )
    uses <- if (!is.null(audit$ems) && nrow(audit$ems)) {
        paste(
            unique(paste(audit$ems$purpose, audit$ems$requirement, sep = ":")),
            collapse = "; "
        )
    } else {
        "none generated"
    }
    hvac <- if (!is.null(audit$hvac) && !is.null(audit$hvac$source)) {
        paste0(
            "destep HVAC: requested=",
            audit$hvac$requested,
            "; resolved=",
            audit$hvac$resolved,
            "; source=",
            audit$hvac$source$state
        )
    }
    equipment <- if (!is.null(audit$hvac) && !is.null(audit$hvac$source)) {
        paste0(
            "destep model-local plant records: ",
            hvac__plant_record_summary(audit$hvac$source),
            "; LIB_* rows are catalogue entries"
        )
    }
    aux_comment <- if (
        is.list(audit$auxiliary_energy) &&
            is.data.frame(audit$auxiliary_energy$records) &&
            nrow(audit$auxiliary_energy$records) > 0L
    ) {
        tbl_counts <- table(audit$auxiliary_energy$records$source_table)
        paste0(
            "destep auxiliary energy (non-heat-balance, not converted to zone gains): ",
            paste(
                sprintf("%s=%d", names(tbl_counts), as.integer(tbl_counts)),
                collapse = "; "
            )
        )
    }
    heat_comment <- if (
        is.list(audit$heating_system) &&
            isTRUE(audit$heating_system$active_heating_pipe_rooms > 0L)
    ) {
        sprintf(
            "destep active heating pipes (unconverted): %d room(s) with ROOM.OF_HEATING_PIPE > 0",
            as.integer(audit$heating_system$active_heating_pipe_rooms)
        )
    }
    c(
        paste0("destep effective options: ", settings),
        hvac,
        equipment,
        aux_comment,
        heat_comment,
        paste0("destep EMS purposes: ", uses)
    )
}
