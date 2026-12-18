# Convert a DeST model to EnergyPlus model

Convert a DeST model to EnergyPlus model

## Usage

``` r
to_idf(
  dest,
  ver = "latest",
  copy = TRUE,
  verbose = FALSE,
  options = destep_opts()
)
```

## Arguments

- dest:

  \[string or DBIConnection\] A DBI connection, a path to a SQLite
  database produced by [`read_dest()`](read_dest.md), or a path to a
  DeST Access `.accdb`/`.mdb` file.

- ver:

  \[string\] A character string specifying the EnergyPlus version. It
  can be `"latest"`, which is the default, to indicate using the latest
  EnergyPlus version supported by the
  {[eplusr](https://cran.r-project.org/package=eplusr)} package. Targets
  earlier than 9.0.1 are not maintained. Effective moisture requires 9.1
  or newer, effective detailed N2 source angle tables and standalone
  occupant temperature feedback require 9.2 or newer, and
  standard-density ventilation or target prediction require 26.1 or
  newer. All HVAC modes (`none`, `ideal_loads`, and native direct
  `physical` HVAC) emit objects directly at the requested target version
  without
  [`eplusr::transition()`](https://hongyuanjia.github.io/eplusr/reference/transition.html)
  hops or external `ExpandObjects` binaries. The generation/target
  versions and transition status are recorded in the conversion audit.
  Geometry compatibility has been validated against EnergyPlus 23.1,
  26.1, and 26.2; other versions reuse that profile with an explicit
  warning.

- copy:

  \[logical\] Whether to copy the input DeST database to a temporary
  SQLite database. Note that if `FALSE`, the input database will be
  modified during the conversion. Default is `TRUE`.

- verbose:

  \[logical\] Whether to show verbose messages. Default is `FALSE`.

- options:

  \[destep_options\] Conversion configuration created by
  [`destep_opts()`](destep_opts.md). Defaults to
  [`destep_opts()`](destep_opts.md).

## Value

\[eplusr::Idf\] The converted EnergyPlus model. Use
[`destep_audit()`](destep_audit.md) to read the attached conversion
audit; Version comments also record the selected options, resolved HVAC
representation, source component record counts, and necessary EMS
programs. Its `ventilation` table records the converted and skipped
`ROOM_RELATION` rows, range-control selection, density basis, and mapped
EnergyPlus ventilation or mixing object names. Its `window_bindings`
table records the window, side, source surface, host enclosure/surface
and original/restored ownership and type for each restored face.
Restoration is also recorded in saved IDF comments. Its `windows` table
records the type K/SC, row K, effective glass resistance, face
blackness, chosen target representation and unresolved properties for
each window. Supported positive-type two-layer windows use equivalent
ordinary glazing with SC-derived source angle solar/grey-visible tables
and ordered emissivities. Visible reflectance uses the recovered optical
stack as a grey symmetric equivalent. Saved visible fields are audit
metadata on this verified source branch; they do not control
qualification. Other windows retain the nominal SimpleGlazing
approximation. Angular interpolation and target diffuse integration
remain approximations; native absorption node placement and glass heat
capacity are not reproduced. Conversion does not run an optical
preparation simulation. Its `solar` list records saved mode
bindings/weights, unresolved references and raw receiver metadata. Saved
source surface-family weights are audit information, not applied target
distributions. EnergyPlus retains its own indoor solar and radiant-gain
allocation. These assumptions also appear in saved IDF comments and do
not establish whole-building equivalence. Its `simulation$response`
records the actual target zone timestep and the verified native
hourly-response/reporting boundary. Native hourly control loads and
target system-step or averaged hourly loads need not share their peak
value or hour. These notes do not alter target solver settings, shift
the time axis or fit output loads.

## Details

Outdoor ventilation retains the source minimum ACH time table. A saved
`OPTION.VARIANT_VENT = 0` disables the range supplement. When the saved
switch is absent, conversion retains its legacy documented
outdoor-temperature-band rule and warns about the assumed enabled
setting. The `ventilation` field of [`destep_audit()`](destep_audit.md)
records this selection. A room group with `IS_AC_ROOM = 0` retains
minimum ventilation only; unused maximum and temperature-range
references are not consumed. In the default outdoor-band rule, the AC
availability time table does not gate the range increment. Explicit
target prediction uses that schedule in its own-state selection and
supports intermediate flow. The rule preserves the remaining range
inputs but does not reproduce DeST's internal ventilation control
algorithm. See [`destep_opts()`](destep_opts.md) for standalone
target-state controls, their version requirements and approximations;
none consumes source simulation results.

Window-side surfaces stored with `OF_ROOM = -1` are restored from the
same side of their explicit `WINDOW.OF_ENCLOSURE` host. Restoration
requires unique references, an existing room/outdoor/ground owner and no
conflicting binding on the other side. Ambiguous or incomplete
relationships stop conversion. Only `OF_ROOM` and `TYPE` are restored;
geometry and thermal properties are retained. The default `copy = TRUE`
leaves the input database unchanged. A `destep_restored_window_bindings`
warning carries the affected records in its `bindings` field. This
restores redundant input relationships, not missing geometry or DeST
solver behavior.

Storey multipliers default (`"group"`) maps `STOREY.MULTIPLE` to
`ZoneGroup` independently of source surface boundaries, matching native
DeST `bshell` behavior. Outdoor, ground and interzone relationships are
retained. Interzone pairs with unequal multipliers produce a warning and
are listed in `destep_audit(idf)$surface_boundaries`: weighted outputs
must not be interpreted as a physically balanced whole-building model.
Setting `storey_multiplier = "expand"` in
[`destep_opts()`](destep_opts.md) physically stacks
`STOREY.MULTIPLE > 1` storeys along Z, clones zones and dependent
objects, and rewires internal `k <-> k+1` interfaces so all `ZoneGroup`
multipliers become `1`. Successful conversion does not establish DeST
thermal equivalence. Missing enclosure-side or middle-plane references
produce a `destep_invalid_surface_references` error whose `references`
table identifies the source enclosure, field and saved reference.

## Conversion scope

Source inputs are mapped to EnergyPlus objects with documented
equivalent representations where needed. Conversion does not reproduce
DeST solver algorithms or guarantee matching annual loads. Unsupported
selected HVAC equipment stops automatic/physical conversion with a
diagnostic; it is not replaced silently by IdealLoads. See
[`destep_opts()`](destep_opts.md) for supported subsets. Internal gains
retain the source air and total radiant fractions. Separate
surrounding-surface, floor and roof fractions are not mapped to
EnergyPlus; effective sensible sources using these fractions produce a
`destep_unsupported_gain_distribution` warning. The warning's
`distributions` field records the affected gain types and source modes.
Receiving-surface allocation and the resulting transient loads are not
guaranteed equivalent. Heating setpoints above cooling setpoints on
active conditioned rooms are diagnosed across all 8,760 hours (recording
both total inverted hours and hours when the room-type AC availability
schedule is greater than zero). Because native DeST enforces cooling
precedence while EnergyPlus `ThermostatSetpoint:DualSetpoint` aborts
whenever `T_heat > T_cool`, conflicting heating hours are clamped
non-silently (`T_heat <- min(T_heat, T_cool)`) in a dedicated derived
schedule copy without mutating the source database or unrelated
consumers of the original schedule. A `destep_thermostat_conflict`
warning identifies the heating, cooling and availability schedule IDs,
rooms, clamped hours and derived schedule name; the same table is
retained in `destep_audit(idf)$schedules$temperature_conflicts`. Terrain
and shading-update settings retain EnergyPlus defaults. Building
`Solar Distribution` defaults to `solar_distribution = "auto"` in
[`destep_opts()`](destep_opts.md), automatically selecting
`"FullInteriorAndExterior"` when at least one exterior window or
`GlassDoor` exists and every solar-receiving zone is closed and 3-D
convex, or safely retaining `"FullExterior"` otherwise. Passing
`solar_distribution = "minimal_shadowing"` explicitly writes
`"MinimalShadowing"` and emits a
`destep_minimal_shadowing_with_exterior_shading` warning if the final
model contains active exterior shading surfaces. Edit the returned
[eplusr::Idf](https://hongyuanjia.github.io/eplusr/reference/Idf.html)
to customize other target simulation settings.

## See also

[`to_epw()`](to_epw.md), [`destep_opts()`](destep_opts.md),
[`destep_hvac_opts()`](destep_hvac_opts.md),
[`destep_audit()`](destep_audit.md) for supported inputs, audit fields,
and HVAC limitations.

## Examples

``` r
if (FALSE) { # \dontrun{
to_idf(dest, "23.1")
opts <- destep_opts(run_period = c(1L, 31L))
to_idf(dest, "23.1", options = opts)
} # }
```
