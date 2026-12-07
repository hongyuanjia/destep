# Inspect conversion audit metadata

Read the structured audit metadata attached by [`to_idf()`](to_idf.md)
or [`to_epw()`](to_epw.md).

## Usage

``` r
destep_audit(x)
```

## Arguments

- x:

  An
  [eplusr::Idf](https://hongyuanjia.github.io/eplusr/reference/Idf.html)
  returned by [`to_idf()`](to_idf.md) or an
  [eplusr::Epw](https://hongyuanjia.github.io/eplusr/reference/Epw.html)
  returned by [`to_epw()`](to_epw.md).

## Value

A named list recording conversion options, provenance, diagnostics, and
source-to-target metadata:

- For [`to_idf()`](to_idf.md) models, top-level fields include `preset`,
  `effective`, `ems`, `equipment_moisture_policy`, `versions`,
  `options`, `state_controls`, `window_bindings`, `surface_boundaries`,
  `surface_geometry`, `hvac`, `windows`, `opening_schedules`,
  `ventilation`, `interzone_mixing`, `schedules`, `simulation`, and
  `solar`.

- For [`to_epw()`](to_epw.md) weather objects, top-level fields include
  weather identification, wind-fill counts, supersaturation adjustments,
  radiation-time selection, and candidate diagnostics.

## See also

[`to_idf()`](to_idf.md), [`to_epw()`](to_epw.md),
[`destep_opts()`](destep_opts.md)

## Examples

``` r
if (FALSE) { # \dontrun{
idf <- to_idf(dest, "23.1")
destep_audit(idf)$versions
destep_audit(idf)$ventilation

epw <- to_epw(dest)
destep_audit(epw)$radiation_time
} # }
```
