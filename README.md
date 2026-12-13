
<!-- README.md is generated from README.Rmd. Please edit that file -->

# destep <img src="man/figures/logo.svg" align="right" height="192" alt="destep logo" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/hongyuanjia/destep/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/hongyuanjia/destep/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`destep` is an R package for converting [DeST](https://www.dest.net.cn/)
building models to [EnergyPlus](https://energyplus.net/). It helps reuse
existing DeST models without rebuilding their inputs manually. Converted
models can be inspected, edited, and simulated with
[eplusr](https://cran.r-project.org/package=eplusr).

<img src="https://raw.githubusercontent.com/hongyuanjia/destep/main/man/figures/README-overview.png" width="100%" alt="Side-by-side comparison of the DeST Commercial office A (Chongqing, 2015) building model in AutoCAD/DeST and its converted EnergyPlus 3D geometry rendered with eplusr" />

*Conversion of the DeST “Commercial office A” (Chongqing, 2015)
prototype model from AutoCAD/DeST to an EnergyPlus 3D model rendered
with `eplusr`.*

## Features

- Convert building geometry, materials, constructions, windows, doors,
  and exterior shading.
- Transfer schedules, internal heat and moisture gains, furniture heat
  storage, ventilation, and temperature and humidity controls.
- Generate load-calculation models and selected physical HVAC
  configurations.
- Convert DeST climate data to EnergyPlus EPW weather files.

`destep` is under active development. See `?to_idf` for supported model
features, conversion options, and EnergyPlus version requirements, and
[NEWS](NEWS.md) for recent changes.

## Installation

You can install the development version of destep like so:

``` r
install.packages("destep",
    repos = c(
        hongyuanjia = "https://hongyuanjia.r-universe.dev",
        cran = "https://cran.r-project.org"
    )
)
```

## Get started

``` r
library(destep)

# Download a DeST prototype model and load the target EnergyPlus dictionary
path <- download_dest_model("Commercial office A", "Chongqin", 2015, tempdir())
eplusr::use_idd("23.1", download = "auto")
```

``` r
# Convert the model and its weather data
dest <- read_dest(path)
idf <- to_idf(dest, "23.1")
idf
#> ── EnergPlus Input Data File ───────────────────────────────────────────────────
#>  • Path: NOT LOCAL
#>  • Version: '23.1.0'
#>
#> Group: <Simulation Parameters>
#> ├─ [001<O>] Class: <Version>
#> │─ [001<O>] Class: <Building>
#> └─ [001<O>] Class: <Timestep>
#>
#> Group: <Location and Climate>
#> ├─ [001<O>] Class: <Site:Location>
#> │─ [001<O>] Class: <RunPeriod>
#> │─ [001<O>] Class: <Site:GroundTemperature:BuildingSurface>
#> └─ [001<O>] Class: <Site:GroundReflectance>
#>
#> Group: <Schedules>
#> ├─ [003<O>] Class: <ScheduleTypeLimits>
#> │─ [013<O>] Class: <Schedule:Compact>
#> └─ [005<O>] Class: <Schedule:Constant>
#>
#> Group: <Surface Construction Elements>
#> ├─ [021<O>] Class: <Material>
#> │─ [002<O>] Class: <WindowMaterial:Glazing>
#> └─ [023<O>] Class: <Construction>
#>
#> Group: <Thermal Zones and Surfaces>
#> ├─ [001<O>] Class: <GlobalGeometryRules>
#> │─ [036<O>] Class: <Zone>
#> │─ [003<O>] Class: <ZoneList>
#> │─ [003<O>] Class: <ZoneGroup>
#> │─ [378<O>] Class: <BuildingSurface:Detailed>
#> │─ [045<O>] Class: <FenestrationSurface:Detailed>
#> └─ [032<O>] Class: <InternalMass>
#>
#> Group: <Advanced Construction, Surface, Zone Concepts>
#> └─ [455<O>] Class: <SurfaceProperty:ConvectionCoefficients>
#>
#> Group: <Internal Gains>
#> ├─ [027<O>] Class: <People>
#> │─ [027<O>] Class: <Lights>
#> │─ [021<O>] Class: <ElectricEquipment>
#> └─ [054<O>] Class: <OtherEquipment>
#>
#> Group: <Zone Airflow>
#> └─ [051<O>] Class: <ZoneVentilation:DesignFlowRate>
#>
#> Group: <HVAC Design Objects>
#> └─ [027<O>] Class: <DesignSpecification:OutdoorAir>
#>
#> Group: <Zone HVAC Controls and Thermostats>
#> ├─ [027<O>] Class: <ZoneControl:Humidistat>
#> │─ [027<O>] Class: <ZoneControl:Thermostat>
#> └─ [001<O>] Class: <ThermostatSetpoint:DualSetpoint>
#>
#> Group: <Zone HVAC Forced Air Units>
#> └─ [027<O>] Class: <ZoneHVAC:IdealLoadsAirSystem>
#>
#> Group: <Zone HVAC Equipment Connections>
#> ├─ [027<O>] Class: <ZoneHVAC:EquipmentList>
#> └─ [027<O>] Class: <ZoneHVAC:EquipmentConnections>
#>
#> Group: <Energy Management System (EMS)>
#> ├─ [054<O>] Class: <EnergyManagementSystem:Sensor>
#> │─ [027<O>] Class: <EnergyManagementSystem:Actuator>
#> │─ [027<O>] Class: <EnergyManagementSystem:ProgramCallingManager>
#> │─ [027<O>] Class: <EnergyManagementSystem:Program>
#> └─ [027<O>] Class: <EnergyManagementSystem:InternalVariable>
#>
#> Group: <Performance Tables>
#> ├─ [002<O>] Class: <Table:IndependentVariable>
#> │─ [001<O>] Class: <Table:IndependentVariableList>
#> └─ [003<O>] Class: <Table:Lookup>

epw <- to_epw(dest)
epw
#> ══ EnergyPlus Weather File ═════════════════════════════════════════════════════
#> [Location ]: Chongqin, Chongqing, P.R.China
#>              {N 29°34'}, {E 106°28'}, {UTC+08:00}
#> [Elevation]: 259m above see level
#> [Data Src ]: DeST CLIMATE_DATA
#> [WMO Stat ]: 57516
#> [Leap Year]: No
#> [Interval ]: 60 mins
#>
#> ── Data Periods ────────────────────────────────────────────────────────────────
#>    Name StartDayOfWeek StartDay EndDay
#> 1: Data         Monday     1/ 1  12/31
#>
#> ────────────────────────────────────────────────────────────────────────────────

DBI::dbDisconnect(dest)

# Save the EnergyPlus input and weather files
idf$save(file.path(tempdir(), "model.idf"))
epw$save(file.path(tempdir(), "weather.epw"))
```

``` r
# Inspect the converted 3D geometry interactively with eplusr
idf$view()
```
