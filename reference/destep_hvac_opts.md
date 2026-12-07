# Configure physical HVAC equipment overrides

Build a validated target-equipment override object for
`destep_opts(hvac_options = ...)`. Only explicitly supplied (non-`NULL`)
parameters override the disclosed EnergyPlus target representation
defaults; omitted parameters remain at their path-specific defaults.
Source HVAC topology, coil technologies, water schedules, and plant
selections cannot be overridden here.

## Usage

``` r
destep_hvac_opts(
  ...,
  supply_fan_total_efficiency = NULL,
  supply_fan_delta_pressure_pa = NULL,
  supply_fan_motor_efficiency = NULL,
  supply_fan_motor_in_air_fraction = NULL,
  return_fan_total_efficiency = NULL,
  return_fan_delta_pressure_pa = NULL,
  return_fan_motor_efficiency = NULL,
  return_fan_motor_in_air_fraction = NULL,
  return_fan_power_coefficient_1 = NULL,
  return_fan_power_coefficient_2 = NULL,
  return_fan_power_coefficient_3 = NULL,
  return_fan_power_coefficient_4 = NULL,
  return_fan_power_coefficient_5 = NULL,
  zone_exhaust_fan_total_efficiency = NULL,
  zone_exhaust_fan_pressure_rise_pa = NULL,
  heating_coil_rated_air_water_convection_ratio = NULL,
  zone_outdoor_air_flow_m3_s = NULL
)

# S3 method for class 'destep_hvac_options'
print(x, ...)
```

## Arguments

- ...:

  Must be empty in `destep_hvac_opts()`; supply overrides by their full
  names. Unused in [`print()`](https://rdrr.io/r/base/print.html).

- supply_fan_total_efficiency:

  \[number or NULL\] Supply fan total efficiency in `(0, 1]` (default
  `0.7`).

- supply_fan_delta_pressure_pa:

  \[number or NULL\] Supply fan pressure rise in Pa, `>= 0` (default
  `600` for CAV, `1000` for VAV).

- supply_fan_motor_efficiency:

  \[number or NULL\] Supply fan motor efficiency in `(0, 1]` (default
  `0.9`).

- supply_fan_motor_in_air_fraction:

  \[number or NULL\] Supply fan motor heat fraction in airstream in
  `[0, 1]` (default `1`).

- return_fan_total_efficiency:

  \[number or NULL\] Return fan total efficiency in `(0, 1]` (default
  `0.7`).

- return_fan_delta_pressure_pa:

  \[number or NULL\] Return fan pressure rise in Pa, `>= 0` (default
  `300` for CAV, `500` for VAV).

- return_fan_motor_efficiency:

  \[number or NULL\] Return fan motor efficiency in `(0, 1]` (default
  `0.9`).

- return_fan_motor_in_air_fraction:

  \[number or NULL\] Return fan motor heat fraction in airstream in
  `[0, 1]` (default `1`).

- return_fan_power_coefficient_1:

  \[number or NULL\] Finite VAV return fan part-load power coefficient 1
  (default `0.35071223`). Applies only to multizone VAV systems;
  rejected on CAV-only models.

- return_fan_power_coefficient_2:

  \[number or NULL\] Finite VAV return fan part-load power coefficient 2
  (default `0.30850535`). Applies only to multizone VAV systems;
  rejected on CAV-only models.

- return_fan_power_coefficient_3:

  \[number or NULL\] Finite VAV return fan part-load power coefficient 3
  (default `-0.54137364`). Applies only to multizone VAV systems;
  rejected on CAV-only models.

- return_fan_power_coefficient_4:

  \[number or NULL\] Finite VAV return fan part-load power coefficient 4
  (default `0.87198823`). Applies only to multizone VAV systems;
  rejected on CAV-only models.

- return_fan_power_coefficient_5:

  \[number or NULL\] Finite VAV return fan part-load power coefficient 5
  (default `0`). Applies only to multizone VAV systems; rejected on
  CAV-only models.

- zone_exhaust_fan_total_efficiency:

  \[number or NULL\] Zone exhaust fan total efficiency in `(0, 1]`
  (default `0.7`).

- zone_exhaust_fan_pressure_rise_pa:

  \[number or NULL\] Zone exhaust fan pressure rise in Pa, `>= 0`
  (default `0`).

- heating_coil_rated_air_water_convection_ratio:

  \[number or NULL\] Positive finite rated ratio for air and water
  convection on `Coil:Heating:Water` (default `0.5`).

- zone_outdoor_air_flow_m3_s:

  \[named numeric vector or NULL\] Optional multizone outdoor-air design
  allocation in `m3/s`, named by conditioned DeST `ROOM.ID` values
  (`>= 0`, finite). Rejected on single-zone-only models.

- x:

  A `destep_hvac_options` object returned by `destep_hvac_opts()`.

## Value

An object of class `destep_hvac_options`, accepted by
`destep_opts(hvac_options = )`.

## See also

[`destep_opts()`](destep_opts.md), [`to_idf()`](to_idf.md),
[`destep_audit()`](destep_audit.md)

## Examples

``` r
destep_hvac_opts()
#> <destep_hvac_options>
#>   (no overrides; target representation defaults apply)
destep_hvac_opts(
    supply_fan_delta_pressure_pa = 800,
    return_fan_delta_pressure_pa = 400
)
#> <destep_hvac_options>
#>   supply_fan_delta_pressure_pa: 800
#>   return_fan_delta_pressure_pa: 400
```
