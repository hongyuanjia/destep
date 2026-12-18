# Changelog

## destep 0.0.0.9000

### API & Options

- Exported [`to_idf()`](../reference/to_idf.md) paired with
  [`to_epw()`](../reference/to_epw.md), with unified conversion settings
  in [`destep_opts()`](../reference/destep_opts.md). Retained EnergyPlus
  defaults for terrain and shadow-update settings while adding
  `solar_distribution = c("auto", "full_exterior", "full_interior_and_exterior", "minimal_shadowing")`
  (default `"auto"`), which automatically upgrades `Building`
  `Solar Distribution` to `"FullInteriorAndExterior"` when at least one
  exterior window or `GlassDoor` exists and all solar-receiving zones
  (including paired interior glazing links and
  `storey_multiplier = "expand"` geometry) pass 3-D convexity,
  EnergyPlus `CHKBKS`, and shell-closure checks, emits
  `destep_minimal_shadowing_with_exterior_shading` when
  `"minimal_shadowing"` is requested on models with active exterior
  shading surfaces, and records per-zone diagnostics in
  `destep_audit(idf)$solar$distribution`
  ([\#42](https://github.com/hongyuanjia/destep/issues/42),
  [\#78](https://github.com/hongyuanjia/destep/issues/78),
  [\#85](https://github.com/hongyuanjia/destep/issues/85)).
- Added opt-in `storey_multiplier = c("group", "expand")` (default
  `"group"`, matching native DeST `bshell` storey handling, with
  `"expand"` physically stacking representative storeys and rewiring
  inter-storey interfaces) and
  `thermostat_tolerance = c("none", "dest_startup")` (pure-IDF EMS
  `P_AcOn` latch matching DeST `bshell -ea` startup tolerance against
  `ROOM_TYPE_DATA.AC_T_MIN/MAX_SCHEDULE` for `hvac = "ideal_loads"` on
  EnergyPlus \>= 26.1) in
  [`destep_opts()`](../reference/destep_opts.md).
- Generated IDF objects against the supported baseline IDD and
  transitioned them to the requested EnergyPlus version via `eplusr`
  (supporting both `eplusr` `$modified` and `$changed` commit-tracking
  fields), building conversion audit metadata and saved `Version`
  comments after transition so reported settings match the target
  version ([\#39](https://github.com/hongyuanjia/destep/issues/39),
  [\#85](https://github.com/hongyuanjia/destep/issues/85)).
- Added opt-in state-control options in
  [`destep_opts()`](../reference/destep_opts.md) — standalone occupant
  sensible-gain feedback (`occupant_sensible = "temperature_feedback"`),
  standard-density natural ventilation
  (`ventilation_density = "standard"`), and target-state ventilation
  prediction (`ventilation_control = "target_prediction"`) — while
  keeping existing defaults and documenting version requirements and
  control approximations
  ([\#53](https://github.com/hongyuanjia/destep/issues/53)).
- Preserved blank optional `ZoneHVAC:EquipmentList` sequential load
  fractions across supported EnergyPlus versions, including constant-one
  defaults when upgrading from EnergyPlus 9.0.1 with released `eplusr`
  0.17.0 ([\#48](https://github.com/hongyuanjia/destep/issues/48),
  [\#51](https://github.com/hongyuanjia/destep/issues/51)).
- Made DeST name normalization dependency-aware and prefixed storeys and
  rooms with their owning building in multi-building models so converted
  EnergyPlus references remain unique and resolvable
  ([\#32](https://github.com/hongyuanjia/destep/issues/32)).
- Simplified `README.md` to project overview, features, installation,
  and a runnable IDF/EPW conversion example, and excluded local
  development validation records from distributed package files
  ([\#34](https://github.com/hongyuanjia/destep/issues/34),
  [\#37](https://github.com/hongyuanjia/destep/issues/37)).

### Geometry & Shading

- Preserved complete source surfaces where possible. When an orthogonal
  concave surface needs splitting, [`to_idf()`](../reference/to_idf.md)
  now prefers rectangles aligned with its edges and keeps shared edges
  consistent across rooms. Diagonal, opening-aware and center-fan
  partitions remain available when no safe rectangular cut exists.
  Retained shared-wall ownership and coordinates, normalized surface and
  window vertex starts to EnergyPlus’s upper-left corner, rejected
  opening-area loss, and reported source-shell tolerance limits
  ([\#24](https://github.com/hongyuanjia/destep/issues/24),
  [\#32](https://github.com/hongyuanjia/destep/issues/32),
  [\#47](https://github.com/hongyuanjia/destep/issues/47),
  [\#49](https://github.com/hongyuanjia/destep/issues/49),
  [\#83](https://github.com/hongyuanjia/destep/issues/83)).
- Retained full double-precision `POINT` coordinates (removing SQL
  `ROUND(..., 3)` truncation), supported non-window structural slab
  inner holes (`LOOP_POINT.OF_GEOMETRY`) with synchronized net area,
  decomposed concave L-ribbons with bounded `< 1 cm` degenerate-sliver
  omission (`destep_omitted_degenerate_sliver`), and separated
  source-open rooms from target closure diagnostics in
  `destep_audit(idf)$surface_geometry_repairs`
  ([\#68](https://github.com/hongyuanjia/destep/issues/68)).
- Preserved source outdoor, ground, and interzone boundaries
  independently of storey multipliers (replacing cyclic floor/ceiling
  rewiring), emitting warnings and an explicit conversion audit table
  for unequal-multiplier interzone pairs
  ([\#47](https://github.com/hongyuanjia/destep/issues/47)).
- Restored window-side ownership stored as `OF_ROOM = -1` from unique,
  valid explicit host sides during conversion (stopping on ambiguous or
  conflicting bindings) with warnings, conversion audits, and IDF
  comments ([\#45](https://github.com/hongyuanjia/destep/issues/45)),
  and reported missing enclosure-side or middle-plane references with
  source enclosure IDs before geometry processing
  ([\#47](https://github.com/hongyuanjia/destep/issues/47)).
- Preserved full `ROOM.AREA` precision in `Zone` floor area to avoid
  rounding bias in per-area sensible and moisture gains
  ([\#33](https://github.com/hongyuanjia/destep/issues/33)).
- Converted supported exterior window overhangs and side fins to
  `Shading:Zone:Detailed` polygons, preserved opaque `SHADING.ROU`
  reflectance properties, and rejected unsupported louver types, missing
  active shading types, and stale shading geometry with source-object
  diagnostics before conversion
  ([\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#37](https://github.com/hongyuanjia/destep/issues/37),
  [\#50](https://github.com/hongyuanjia/destep/issues/50)).

### Windows & Constructions

- Consolidated direct window conversion into one equivalent path that
  retains effective row `K`, ordered inside/outside emissivities, and
  SC-derived 0–90° source solar/visible angle optics for verified
  two-pane positive-`TYPE` windows (requiring EnergyPlus \>= 9.2), while
  falling back to `WindowMaterial:SimpleGlazingSystem` (or
  `WindowMaterial:Glazing:RefractionExtinctionMethod` for `SYS_WINDOW`
  ordinary-glass fallbacks) with explicit diagnostics for unsupported or
  invalid inputs and EnergyPlus 9.0–9.3 angular-reflectance caveats;
  audited source radiation weights and documented native allocation,
  absorption-node, and heat-capacity limits without optical prepasses or
  result replay
  ([\#28](https://github.com/hongyuanjia/destep/issues/28),
  [\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#37](https://github.com/hongyuanjia/destep/issues/37),
  [\#52](https://github.com/hongyuanjia/destep/issues/52)).
- Extended verified equivalent angular optics (`DETAILED_EQUIVALENT`,
  `WindowMaterial:Glazing` `SpectralAndAngle` + `Table:Lookup`) to
  single-pane (`LAYER_NUM = 1`) positive-`TYPE` windows
  (`R_glass = max(1/K - 0.157864, 1e-6) / ROW_K` with
  `K in [1e-6, 6.33456]` and center-node vs two-surface boundary notes),
  while keeping unverified triple-pane (`LAYER_NUM = 3`) windows on
  `WindowMaterial:SimpleGlazingSystem`.
- Converted doors as opaque or transparent subsurfaces with
  thickness-dependent material identities, reciprocal construction
  order, and inherited owning-enclosure surface properties and
  convection coefficients
  ([\#32](https://github.com/hongyuanjia/destep/issues/32),
  [\#33](https://github.com/hongyuanjia/destep/issues/33)).
- Preserved exterior-wall and roof outside-to-inside layer order while
  emitting reversed constructions for room-to-ground and reciprocal
  interzone faces; restored the 1.2 m automatic soil layer for
  ground-floor constructions and rejected unverified non-floor
  ground-contact stacks
  ([\#32](https://github.com/hongyuanjia/destep/issues/32),
  [\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#37](https://github.com/hongyuanjia/destep/issues/37)).
- Converted thermally massless sentinels and zero/near-zero
  specific-heat encodings to `Material:NoMass`, preserved literal zero
  exposed-floor outside absorptances and missing-absorptance sentinels
  without substituting unrelated material properties, and preserved
  per-surface and per-window convection coefficients, solar absorptance,
  and blackness via deduplicated exposed-layer construction clones
  ([\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#36](https://github.com/hongyuanjia/destep/issues/36)).
- Converted effective `ROOM_TYPE_DATA.FURNITURE_COEF` (\> 1) to a
  two-sided `InternalMass` storage slab using the verified
  area-dependent rule
  ([\#34](https://github.com/hongyuanjia/destep/issues/34)).

### Schedules & Internal Gains

- Replaced weekday-dependent source schedules with date-based
  `Schedule:Compact` or `Schedule:File` objects preserving all 8760
  hourly values, unit conversions, and explicit non-leap-year simulation
  day ranges, while ignoring missing/zero reserved schedule references
  and generating separate percent-valued copies for schedules shared
  between humidity and non-humidity fields
  ([\#22](https://github.com/hongyuanjia/destep/issues/22),
  [\#26](https://github.com/hongyuanjia/destep/issues/26),
  [\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#37](https://github.com/hongyuanjia/destep/issues/37)).
- Split people, lighting, electric equipment, and prescribed moisture
  conversion into dedicated modules; preserved positive minimum gains as
  always-on objects, rejected negative counts/power bounds or inverted
  min/max ranges, retained radiant-fraction precision, and warned when
  source gains use separate surrounding-surface, floor, and roof radiant
  fractions not projected to EnergyPlus
  ([\#32](https://github.com/hongyuanjia/destep/issues/32),
  [\#37](https://github.com/hongyuanjia/destep/issues/37),
  [\#44](https://github.com/hongyuanjia/destep/issues/44),
  [\#48](https://github.com/hongyuanjia/destep/issues/48)).
- Applied `ROOM_TYPE_DATA.L_HEAT_RATE` to room lighting sensible heat
  via an unmetered companion source without altering lighting
  electricity consumption, and avoided mapping lighting distribution or
  heat-to-electricity ratios to unrelated visible-light or daylighting
  fields ([\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#34](https://github.com/hongyuanjia/destep/issues/34)).
- Converted nominal occupant moisture and nonzero
  `ROOM_TYPE_DATA.E_MIN_HUM`/`E_MAX_HUM` equipment moisture into
  independent unmetered latent `OtherEquipment` sources with EMS
  vapor-enthalpy correction (requiring EnergyPlus \>= 9.1), and resolved
  version-specific `People` design-level field names from the target IDD
  ([\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#34](https://github.com/hongyuanjia/destep/issues/34),
  [\#37](https://github.com/hongyuanjia/destep/issues/37)).

### Ventilation & Controls

- Converted `ROOM_RELATION` outdoor ventilation to
  `ZoneVentilation:DesignFlowRate` (minimum ACH plus normalized variable
  supplement under `outdoor_band` or opt-in `target_prediction` control,
  using `min(SET_T_MIN, AC_T_MIN)` for coupled nighttime
  variable-ventilation gating under
  `thermostat_tolerance = "dest_startup"`), honoring `VARIANT_VENT = 0`
  and keeping minimum-only outdoor ventilation for unconditioned rooms
  (`ROOM_GROUP.IS_AC_ROOM = 0`) with explicit audit diagnostics
  ([\#14](https://github.com/hongyuanjia/destep/issues/14),
  [\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#37](https://github.com/hongyuanjia/destep/issues/37),
  [\#48](https://github.com/hongyuanjia/destep/issues/48),
  [\#53](https://github.com/hongyuanjia/destep/issues/53),
  [\#85](https://github.com/hongyuanjia/destep/issues/85)).
- Mapped `ROOM_GROUP` conditioning eligibility (`IS_AC_ROOM`) and
  `ROOM_TYPE_DATA` availability, heating/cooling temperature setpoints,
  and relative-humidity schedules (selected only from effective
  conditioned room types) to `ThermostatSetpoint:DualSetpoint`,
  `ZoneControl:Thermostat`, and `ZoneControl:Humidistat`
  ([\#17](https://github.com/hongyuanjia/destep/issues/17),
  [\#32](https://github.com/hongyuanjia/destep/issues/32),
  [\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#37](https://github.com/hongyuanjia/destep/issues/37)).
- Warned before simulation when conditioned-room heating setpoints
  exceed cooling setpoints during positive AC availability hours,
  recording affected rooms, schedules, and conflicting-hour counts in
  `conversion$schedules$temperature_conflicts` without altering schedule
  values ([\#48](https://github.com/hongyuanjia/destep/issues/48)).
- Converted `OCCUPANT_GAINS.MIN_REQUIRE_FRESH_AIR` to
  `DesignSpecification:OutdoorAir` linked to zone ideal-loads systems
  ([\#19](https://github.com/hongyuanjia/destep/issues/19)), and set an
  explicit 12-timestep-per-hour resolution for reproducible hourly
  humidity-bound convergence
  ([\#33](https://github.com/hongyuanjia/destep/issues/33)).

### HVAC

- Added `ROOM_GROUP` ideal-loads conversion
  (`ZoneHVAC:IdealLoadsAirSystem`) using DeST AC availability schedules
  without artificial supply-humidity limits and deriving per-zone
  `Minimum Cooling Supply Air Temperature` psychrometrically across
  active hours, while warning (`destep_unconverted_hvac_system`) when
  `ROOM_GROUP.OF_AC_SYS` references an omitted or incomplete physical
  DeST system (such as FCU or unitary AC prototypes) under
  `hvac = "ideal_loads"`
  ([\#18](https://github.com/hongyuanjia/destep/issues/18),
  [\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#85](https://github.com/hongyuanjia/destep/issues/85)).
- Audited inert radiator-heating template placeholders
  (`HEATING_SYSTEM`, `ROOM.RADIATOR_AREA`, `ROOM.SET_FCU_MAX_COOL/HEAT`)
  in `destep_audit(idf)$heating_system`, emitting
  `destep_unconverted_heating_system` warnings only when
  `ROOM.OF_HEATING_PIPE > 0` (zero false warnings when
  `OF_HEATING_PIPE = 0`).
- Implemented `hvac = "physical"` conversion for supported `AC_SYS_TYPE`
  0 (single-zone and multizone CAV terminal reheat) and `AC_SYS_TYPE` 1
  (multizone VAV terminal reheat) air loops across multiple systems,
  preserving terminal airflow bounds, `FRESH_AIR_TYPE` 1/5/6 outdoor-air
  and economizer controls, sensible heat recovery without artificial 5
  °C outlet limits, source AHU fan-power mapping (with
  `source_ahu_fan_power` provenance), symmetric supply/return VAV
  fan-curve options, single-zone CAV `Fan:ConstantVolume` return fans,
  aligned airside cooling/heating coil autosizing (`11 K` hot-water loop
  delta-T, `1.25` heating sizing factor, full-OA sizing flags, and
  fan-heat-adjusted cooling sizing temperature), selected equipment
  capacities, and prescribed water boundaries while stopping explicitly
  on unsupported `AC_SYS_TYPE` values, duct networks, or divergent
  supply-temperature trajectories
  ([\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#34](https://github.com/hongyuanjia/destep/issues/34),
  [\#38](https://github.com/hongyuanjia/destep/issues/38),
  [\#41](https://github.com/hongyuanjia/destep/issues/41),
  [\#85](https://github.com/hongyuanjia/destep/issues/85)).
- Added native room humidity upper-bound dehumidification (single-zone
  and multizone CAV) and electric humidification (single-zone CAV with
  linked supply minimum-RH EMS, multizone CAV, and multizone VAV) with
  explicit `1e-9` to `1 kg/kg` humidity-ratio guards, while keeping
  unsupported active VAV dehumidification and multizone supply-RH bounds
  explicitly diagnosed
  ([\#41](https://github.com/hongyuanjia/destep/issues/41)).
- Corrected the single-zone supply humidity fixture to use
  `ROOM_TYPE_DATA.L_SCHEDULE` for a schedule shared with lighting
  ([\#82](https://github.com/hongyuanjia/destep/issues/82)).
- Reconciled tiny (\< 0.01%) type-1 terminal minimum-flow shortfalls
  against system minimum outdoor-air flow with a warning while rejecting
  larger air-balance conflicts, and validated integer system/water
  schedule references and annual water-temperature payloads in batches
  ([\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#38](https://github.com/hongyuanjia/destep/issues/38),
  [\#41](https://github.com/hongyuanjia/destep/issues/41),
  [\#44](https://github.com/hongyuanjia/destep/issues/44)).

### Weather/EPW

- Added [`to_epw()`](../reference/to_epw.md) to convert a uniquely
  selected, complete DeST `CLIMATE_DATA` year into an EnergyPlus EPW
  object, including relative-humidity and direct-normal solar-radiation
  derivations, batch-generated EPW source flags, and preserved site
  coordinates, standard-meridian time zone, ground reflectance
  (`Site:GroundReflectance`), and monthly average ground temperatures
  (`Site:GroundTemperature:BuildingSurface`)
  ([\#20](https://github.com/hongyuanjia/destep/issues/20),
  [\#32](https://github.com/hongyuanjia/destep/issues/32),
  [\#33](https://github.com/hongyuanjia/destep/issues/33),
  [\#44](https://github.com/hongyuanjia/destep/issues/44)).
- Added `radiation_time = "hour_start"`, `"hour_end"`, and `"auto"`
  options alongside the default `"centered"` approximation, plus
  explicit `weather_repair = c("strict", "dest_compat")` (non-silent
  night-beam zeroing, extreme DNI capping, `DHI <- min(DHI, GHI)`
  clamping, and `0.0055 g/kg` low-temperature quantization guard),
  recording all repairs and diagnostics in `destep_audit(epw)`
  ([\#43](https://github.com/hongyuanjia/destep/issues/43),
  [\#54](https://github.com/hongyuanjia/destep/issues/54),
  [\#68](https://github.com/hongyuanjia/destep/issues/68)).

### Schema & IO

- Added normalized DeST schema catalog TSV assets (`fields_cn.tsv` and
  English field semantics derived from Access field descriptions,
  including `ROOM_TYPE_DATA`, `ROOM_RELATION`, and corrected `AHU.FAN`
  rated-airflow semantics) and schema coverage diagnostics
  ([\#10](https://github.com/hongyuanjia/destep/issues/10),
  [\#11](https://github.com/hongyuanjia/destep/issues/11),
  [\#12](https://github.com/hongyuanjia/destep/issues/12),
  [\#13](https://github.com/hongyuanjia/destep/issues/13),
  [\#33](https://github.com/hongyuanjia/destep/issues/33)).
- Cataloged all 35 previously uncataloged non-empty DeST tables and
  their 465 fields across `inst/schema/tables.tsv` and
  `inst/schema/fields.tsv` (bringing uncataloged non-empty tables to 0
  across the 163-model prototype corpus), and explicitly audited
  `ENERGY_LIFT_ESCALATOR`, `ENERGY_PUMP_FAN`, and `ENERGY_PUMP_GROUP` in
  `destep_audit(idf)$auxiliary_energy` and `Version` comments as
  non-heat-balance auxiliary electricity never converted to room
  internal gains.
- Hardened Access-to-SQLite failure cleanup so failed ODBC or MDBTools
  attempts close partially created SQLite targets before fallback or
  error propagation
  ([\#32](https://github.com/hongyuanjia/destep/issues/32)), and passed
  `table_type = "TABLE"` with `check.names = FALSE` on ODBC imports so
  Access saved queries are excluded and verbatim space-containing column
  names match MDBTools outputs across platforms.
- Added CI coverage for real DeST ACCDB-to-SQLite-to-IDF conversion
  using a cached GitHub release fixture, fixed Homebrew Actions pinning,
  and configured EnergyPlus 23.1 and 26.1 validation in CI
  ([\#16](https://github.com/hongyuanjia/destep/issues/16),
  [\#34](https://github.com/hongyuanjia/destep/issues/34),
  [\#36](https://github.com/hongyuanjia/destep/issues/36)).
