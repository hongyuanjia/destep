# Convert DeST climate data to an EnergyPlus weather object

`to_epw()` converts the selected `CLIMATE_DATA` hourly series in a DeST
model to an eplusr `Epw` object. The returned object stays in memory;
call its `$save()` method to write an EPW file.

## Usage

``` r
to_epw(
  dest,
  radiation_time = c("centered", "hour_start", "hour_end", "auto"),
  weather_repair = c("dest_compat", "strict")
)
```

## Arguments

- dest:

  A DBI connection, a path to a SQLite database produced by
  [`read_dest()`](read_dest.md), or a path to a DeST Access
  `.accdb`/`.mdb` file.

- radiation_time:

  Solar interval represented by each source radiation record.
  `"centered"` (the existing default approximation) uses
  `[HOUR - 0.5, HOUR + 0.5]`. `"hour_start"` uses `[HOUR, HOUR + 1]`,
  for hourly interval data imported with zero-based hour indices, such
  as the ASHRAE 140 TF models prepared from TMY3. `"hour_end"` uses
  `[HOUR - 1, HOUR]`, matching CMA/CSWD hour-ending observations.
  `"auto"` evaluates `"centered"` and `"hour_start"` and selects one
  only when it alone passes the sunlight and DNI checks. If both pass or
  both fail, conversion stops with both diagnostics. Explicit choices
  should follow source provenance.

- weather_repair:

  Error handling mode for inconsistent source radiation. `"dest_compat"`
  (default) reproduces verified native DeST (`bshell.exe`) behavior
  non-silently: clamping `DHI <- min(DHI, GHI)`, zeroing non-daylight
  horizontal beam (`DNI = 0`, `GHI = DHI`), and capping
  `DNI <= 1500 W/m2` while issuing structured warnings and recording all
  repaired hours in [`destep_audit()`](destep_audit.md). `"strict"`
  enables fail-closed validation and stops on `DHI > GHI + 1`, positive
  horizontal beam without sunlight, or derived `DNI > 1500 W/m2`.

## Value

An
[`eplusr::Epw`](https://hongyuanjia.github.io/eplusr/reference/Epw.html)
object. Use [`destep_audit()`](destep_audit.md) to read the attached
input repairs and radiation diagnostics.

## Details

DNI is estimated from horizontal beam radiation and the mean positive
sine of solar altitude over the selected interval. GHI and DHI alone do
not uniquely recover measured hourly DNI; the estimate assumes constant
DNI during the sunlit part of the interval. No radiation values are
shifted or interpolated, and output rows retain the EPW hours 1 through
24. The centered convention retains the existing conversion
approximation; its solar support is half an hour earlier than the EPW
record interval. Under the default `weather_repair = "dest_compat"`,
inconsistent `DHI > GHI + 1`, positive horizontal beam without sunlight,
and derived `DNI > 1500 W/m2` are repaired non-silently with structured
warnings and audit records; pass `weather_repair = "strict"` to reject
such records instead.

Automatic selection is an inference from physical consistency, not proof
of the source timestamp definition. It never selects the smaller DNI or
the candidate with fewer failures. With no discriminating radiation
(including an all-zero year), both candidates can pass and an explicit
choice is needed. The audit records the requested and selected
conventions, selection reason, and candidate diagnostics.
Automatic-selection errors inherit from `destep_radiation_time_error`
and expose these diagnostics as `$candidates`.

## See also

[`destep_audit()`](destep_audit.md), [`to_idf()`](to_idf.md)
