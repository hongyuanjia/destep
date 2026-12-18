# Shared DeST database codes and EnergyPlus conversion constants used across
# converter modules so magic numbers and cross-module naming contracts live in
# one place.

# DeST SURFACE.TYPE ownership codes. Room-owned faces use 0 (and extended room
# codes 4 and 5 in legacy/auxiliary records); 1, 2, and 3 represent outdoors,
# ground, and shading pseudo-surfaces.
DEST_SURFACE_TYPE <- list(
    room = 0L,
    outdoors = 1L,
    ground = 2L,
    shading = 3L,
    room_ext_4 = 4L,
    room_ext_5 = 5L,
    room_all = c(0L, 4L, 5L),
    exterior_exposed = c(1L, 2L)
)

# DeST MAIN_ENCLOSURE.KIND construction-table selectors and internal negative
# sentinels for fenestration/door constructions. In DeST schema tables:
# 1 = SYS_OUTWALL, 2 = SYS_INWALL, 3 = SYS_ROOF, 4 = SYS_GROUNDFLOOR,
# 5 = SYS_MIDDLEFLOOR, 6 = SYS_AIRFLOOR.
DEST_ENCLOSURE_KIND <- list(
    outwall = 1L,
    inwall = 2L,
    roof = 3L,
    floor = 4L,
    ground_floor = 5L,
    air_floor = 6L,
    window = -1L,
    door = -2L,
    interior_door = -3L
)

# DeST SURFACE.AZIMUTH sentinels for horizontal faces (downward floor / upward
# roof or ceiling).
DEST_AZIMUTH_SENTINEL <- list(
    floor_down = 999,
    roof_up = -999
)

# Sentinel value stored in SURFACE.OF_ROOM when a surface is unbound.
DEST_UNBOUND_ROOM_ID <- -1L

# DeST DEFAULT_SETTING.TYPE value identifying model-level default entries.
DEST_DEFAULT_SETTING_TYPE <- 2L

# DeST LIB_SHADING.GROUP codes identifying shading geometry families.
DEST_SHADING_GROUP <- list(
    overhang = 0L,
    fin = 1L,
    louver = 2L
)

# DeST AC_SYS.AC_SYS_TYPE codes for supported air-side system families.
DEST_AC_SYS_TYPE <- list(
    cav = 0L,
    vav = 1L,
    supported = c(0L, 1L)
)

# DeST AHU.FRESH_AIR_TYPE codes for outdoor-air and economizer control modes.
DEST_FRESH_AIR_TYPE <- list(
    fixed = 1L,
    econ_temp = 5L,
    econ_enthalpy = 6L,
    supported = c(1L, 5L, 6L)
)

# DeST AHU.HUMIDIFIER codes for supported air-handler humidification equipment.
DEST_AHU_HUMIDIFIER <- list(
    none = 0L,
    electric = 2L
)

# DeST AHU.HEAT_RECOVER codes for supported heat-recovery equipment.
DEST_AHU_HEAT_RECOVER <- list(
    none = 0L,
    sensible = 2L
)

# DeST AHU water-pipe configuration codes (two-pipe vs four-pipe).
DEST_AHU_WATER_TYPE <- list(
    two_pipe = 1L,
    four_pipe = 2L
)

# DeST ROOM.ROOM_REHEATER_TYPE codes for terminal reheat equipment.
DEST_ROOM_REHEATER_TYPE <- list(
    none = 0L,
    electric = 1L,
    hot_water = 2L
)

# DeST OPTION.VARIANT_VENT flag value enabling variable ventilation range.
DEST_VENT_TYPE_VARIABLE <- 1L

# Standard non-leap annual hour count and reference calendar constants used by
# weather, schedule, and ground-temperature converters.
DEST_HOURS_PER_YEAR <- 8760L
DEST_REF_YEAR_START <- as.Date("2001-01-01")
DEST_MONTH_HOURS <- c(
    31L,
    28L,
    31L,
    30L,
    31L,
    30L,
    31L,
    31L,
    30L,
    31L,
    30L,
    31L
) *
    24L

# EnergyPlus surface thermal/solar absorptance defaults, representable bounds,
# minimum fixed film coefficient, and reverse-construction naming suffix.
EP_SURFACE_PROP <- list(
    default_solar_abs = 0.7,
    default_thermal_abs = 0.9,
    thermal_abs_min = 1e-6,
    thermal_abs_max = 0.99999,
    convection_min = 0.1,
    reverse_suffix = " [Reverse]"
)

# Shared window optical/thermal conversion constants (SC-to-SHGC ratio, DeST
# standard combined surface film resistance, and equivalent glazing thickness).
EP_WINDOW_OPTICS <- list(
    sc_to_shgc = 0.87,
    dest_film_r = 1 / 8.7 + 1 / 23.3,
    equiv_thickness_m = 0.006
)

# EnergyPlus version thresholds governing generation baselines, feature gates,
# and validated geometry compatibility profiles.
EP_VERSIONS <- list(
    legacy_base = "9.0.1",
    min_transition_check = "9.1.0",
    window_angle_min = "9.2.0",
    state_control_min = "26.1.0",
    geom_default = "23.1",
    geom_validated = c("23.1", "26.1", "26.2")
)

# Canonical EnergyManagementSystem:Program name prefixes audited by
# conv__mode_audit() and emitted by moisture, HVAC, and state-control modules.
EP_EMS_PREFIXES <- list(
    moisture = "DeST_Moisture_",
    people_moisture = "DeST_People_Moisture_",
    supply_rh = "DeST_Supply_RH_",
    people_feedback = "DeST_People_Feedback_",
    vent_predict = "DeST_Vent_Predict_"
)

# EnergyPlus heat-transfer surface types participating in zone shell closure
# and 3-D solar convexity diagnostics.
EP_HEAT_TRANSFER_SURFACE_TYPES <- c("Wall", "Floor", "Ceiling", "Roof")

# Supported values for destep_opts(solar_distribution = ...).
DEST_SOLAR_DISTRIBUTION_MODES <- c(
    "auto",
    "minimal_shadowing",
    "full_exterior",
    "full_interior_and_exterior"
)

# Shared Schedule:Constant name used for constant-1 minimum internal gains.
DEST_INTERNAL_GAIN_ALWAYS_ON <- "Always On - DeST Minimum Internal Gains"
