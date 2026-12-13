# Inspect conversion audit metadata

Read the structured audit metadata attached by [`to_idf()`](to_idf.md)
or [`to_epw()`](to_epw.md). Always returns a defensive deep copy of
nested `data.table` objects so external in-place modifications
([`data.table::set()`](https://rdrr.io/pkg/data.table/man/assign.html)
or `:=`) never corrupt the metadata stored on `x`.

## Usage

``` r
destep_audit(x)

# S3 method for class 'destep_idf_audit'
print(x, ...)

# S3 method for class 'destep_epw_audit'
print(x, ...)

# S3 method for class 'destep_audit'
summary(object, ...)

# S3 method for class 'summary_destep_audit'
print(x, ...)
```

## Arguments

- x:

  An
  [eplusr::Idf](https://hongyuanjia.github.io/eplusr/reference/Idf.html)
  returned by [`to_idf()`](to_idf.md), an
  [eplusr::Epw](https://hongyuanjia.github.io/eplusr/reference/Epw.html)
  returned by [`to_epw()`](to_epw.md), or (for
  [`print()`](https://rdrr.io/r/base/print.html) methods) an audit or
  summary object.

- ...:

  Additional arguments (currently unused).

- object:

  A `destep_audit` object returned by `destep_audit()`.

## Value

A classed list inheriting from `"destep_audit"`:

- For [`to_idf()`](to_idf.md) models, an object of class
  `c("destep_idf_audit", "destep_audit")` with invariant table slots
  (typed 0-row `data.table`s when empty) and the following top-level
  fields:

  - `versions`:

    Named list with `generation`, `target`, and `transition` strings.

  - `options`:

    Validated `destep_options` object recording all effective conversion
    options.

  - `ems`:

    Typed `data.table` (`program`, `purpose`, `requirement`,
    `zone_name`, `object_name`) of all converter-owned EMS programs.

  - `equipment_moisture_policy`:

    Character scalar describing how source equipment moisture inputs are
    handled.

  - `state_controls`:

    Named list with `people` and `ventilation` register lists,
    `thermostat_tolerance` (typed `data.table` of per-zone
    startup-tolerance status/reason/schedule/EMS metadata),
    `source_results_consumed`, `prediction_site_policy`, and
    `limitations`.

  - `window_bindings`:

    Typed `data.table` of restored unbound window-side surface bindings
    (`window_id`, `side`, `surface_id`, `enclosure_id`,
    `host_surface_id`, `original_of_room`, `original_type`,
    `restored_of_room`, `restored_type`).

  - `surface_boundaries`:

    Typed `data.table` of unequal-multiplier interzone surface pairs
    (`source_surface`, `peer_source_surface`, `room`, `peer_room`,
    `storey`, `peer_storey`, `multiplier`, `peer_multiplier`).

  - `surface_geometry`:

    Typed `data.table` of exported surface geometry (`output_id`,
    `source_surface`, `source_plane`, `target_name`, `room`, `type`,
    `construction`, `boundary`, `peer`, `area`, `vertices`).

  - `surface_geometry_repairs`:

    Named list containing three typed `data.table`s: `structural_holes`
    (`source_plane`, `hole_count`, `outer_area`, `hole_area`,
    `net_area`, `part_count`), `omitted_slivers` (`source_plane`,
    `enclosure_ids`, `rooms`, `kind_enclosure`, `part_index`,
    `raw_area`, `sliver_width`, `reason`), and `simplified_notches`
    (`source_plane`, `raw_area`, `kept_area`, `area_delta`,
    `relative_delta`), and `unclosed_source_rooms` (`room`,
    `defects_source`, `defects_engine`).

  - `hvac`:

    Named list with `requested`, `resolved`, `source` (source
    inventory), `terminals` (typed `data.table`), `water` (typed
    `data.table`), `air_treatment` (list), and `effective_options`
    (list).

  - `windows`:

    Typed `data.table` of per-window glazing performance diagnostics and
    unrepresented physical features.

  - `opening_schedules`:

    Typed `data.table` (`OBJECT_TYPE`, `OBJECT_ID`, `OBJECT_NAME`,
    `SCHEDULE_ID`, `SCHEDULE_NAME`) of unconverted non-zero window/door
    opening schedules.

  - `ventilation`:

    Curated typed `data.table` of `ROOM_RELATION` ventilation
    diagnostics (`relation_id`, `room_id`, `room_name`, `relation_kind`,
    `vent_type`, `status`, `skip_reason`, `energyplus_class`,
    `energyplus_name`, `schedule_name`, `max_schedule_name`,
    `air_changes_per_hour`, `density_basis`, `range_control_method`,
    `range_control_fidelity`, `range_control_converted`,
    `variant_vent_enabled`, `variant_vent_selection`, `increment_ach`).

  - `interzone_mixing`:

    Typed `data.table` of emitted `ZoneCrossMixing` records
    (`zone_name`, `source_zone_name`, `object_name`, `relation_id`,
    `schedule_name`, `air_changes_per_hour`).

  - `schedules`:

    Named list with `format`, `files` (character vector),
    `temperature_conflicts` (typed `data.table`), `run_period`, and
    `calendar`.

  - `simulation`:

    Named list with `effective`, `selection`, and `response` singleton
    simulation settings and boundaries.

  - `solar`:

    Named list always containing `bindings` (typed `data.table`),
    `receivers` (typed `data.table`), `target` (character scalar),
    `distribution` (requested/effective Building Solar Distribution,
    selection provenance, zone counts, and typed per-zone 3-D convexity
    `data.table`), and `limits` (character vector).

  - `auxiliary_energy`:

    Named list recording non-heat-balance auxiliary electricity tables
    (`ENERGY_LIFT_ESCALATOR`, `ENERGY_PUMP_FAN`, `ENERGY_PUMP_GROUP`)
    with `records` (typed `data.table`), `heat_balance_policy`, and
    `limits`. Never converted to zone internal gains.

  - `heating_system`:

    Named list recording `HEATING_SYSTEM` / `HEATING_PIPE` /
    `ROOM.RADIATOR_AREA` / `ROOM.SET_FCU_MAX_*` template status
    (`absent`, `inert_template_placeholder`, or
    `unconverted_active_heating`), `active_heating_pipe_rooms` count,
    `rooms` (typed `data.table` populated only when
    `ROOM.OF_HEATING_PIPE > 0`), and `limits`.

  - `storey_expansion`:

    Named list with `mode` (`"group"` or `"expand"`), `storeys` (typed
    per-storey expansion `data.table`), and `totals` (zone count, floor
    area, and volume verification list).

- For [`to_epw()`](to_epw.md) weather objects, an object of class
  `c("destep_epw_audit", "destep_audit")` with fields covering weather
  identification (`climate_id`, `hour_count`, `hour_minimum`,
  `hour_maximum`, `epw_year`, `epw_start_day_of_week`, `epw_minute`,
  `time_zone`), wind-fill repairs (`wind_speed_filled_hours`,
  `wind_direction_filled_hours`, `wind_fill_method`), supersaturation
  adjustments (`supersaturation_hours`,
  `maximum_raw_relative_humidity_percent`, `maximum_dew_point_excess_c`,
  `maximum_humidity_ratio_adjustment_g_kg`), and radiation-time
  selection and diagnostics (`weather_repair`,
  `dhi_above_ghi_rounding_hours`, `maximum_dhi_above_ghi_w_m2`,
  `dhi_clamped_to_ghi_hours`, `dhi_clamped_to_ghi_hour_sample`,
  `maximum_dhi_clamped_w_m2`,
  `positive_beam_horizontal_at_nonpositive_solar_altitude_hours`,
  `maximum_discarded_beam_horizontal_w_m2`, `night_beam_zeroed_hours`,
  `night_beam_zeroed_hour_sample`, `discarded_night_beam_wh_m2`,
  `dni_capped_hours`, `dni_capped_hour_sample`,
  `maximum_uncapped_dni_w_m2`, `maximum_derived_dni_w_m2`,
  `radiation_time`, `radiation_time_requested`,
  `radiation_time_selection_reason`, `radiation_time_candidates`,
  `solar_interval_start_offset_hours`,
  `solar_interval_end_offset_hours`, `solar_representative_time`,
  `solar_interval_samples`, `partial_sunlight_hours`,
  `ghi_solar_noon_offset_minutes`, `cma_001mj_quantized_fraction`).

## See also

[`to_idf()`](to_idf.md), [`to_epw()`](to_epw.md),
[`destep_opts()`](destep_opts.md),
[`destep_schema_coverage()`](destep_schema_coverage.md)

## Examples

``` r
if (FALSE) { # \dontrun{
idf <- to_idf(dest, "23.1")
destep_audit(idf)
summary(destep_audit(idf))
destep_audit(idf)$ventilation

epw <- to_epw(dest)
destep_audit(epw)
destep_audit(epw)$radiation_time
} # }
```
