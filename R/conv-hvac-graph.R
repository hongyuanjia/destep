# Format the stable ASCII EnergyPlus air-loop name for a DeST AC_SYS ID.
hvac__system_name <- function(system_id) {
    paste0("DeST AC_SYS ", system_id)
}

# Format an air-loop component or node name belonging to one EnergyPlus system.
hvac__component_name <- function(system_name, role) {
    paste(system_name, role)
}

# Format base or full plant loop names for the shared cooling/heating water
# boundary loops.
hvac__plant_loop_name <- function(
    role = c("cooling", "heating"),
    expanded = TRUE
) {
    role <- match.arg(role)
    base <- if (role == "cooling") {
        "DeST Chilled Water Loop"
    } else {
        "DeST Hot Water Loop"
    }
    if (!expanded) {
        return(base)
    }
    suffix <- if (role == "cooling") {
        "Chilled Water Loop"
    } else {
        "Hot Water Loop"
    }
    paste(base, suffix)
}

# Format the setpoint manager name for a shared boundary water loop.
hvac__plant_temp_manager_name <- function(role = c("cooling", "heating")) {
    role <- match.arg(role)
    paste(
        hvac__plant_loop_name(role, expanded = FALSE),
        if (role == "cooling") "ChW Temp Manager" else "HW Temp Manager"
    )
}

# Extract the 1-row system-level source table from a canonical HVAC descriptor
# (shared uniformly across single-zone CAV and multizone CAV/VAV).
hvac__descriptor_system <- function(descriptor) {
    checkmate::assert_list(descriptor, names = "unique")
    checkmate::assert_data_table(descriptor$system, nrows = 1L)
    descriptor$system
}

# Extract the zone-level source table (1 row for single-zone CAV, n rows for
# multizone CAV/VAV) from a canonical HVAC descriptor.
hvac__descriptor_zones <- function(descriptor) {
    checkmate::assert_list(descriptor, names = "unique")
    checkmate::assert_data_table(descriptor$zones, min.rows = 1L)
    descriptor$zones
}

# Extract the character vector of EnergyPlus zone names owned by a descriptor.
hvac__descriptor_zone_names <- function(descriptor) {
    hvac__descriptor_zones(descriptor)$zone_name
}

# Read Zone object ids and names directly without expanding all Zone fields
# into a wide table on every HVAC system pass.
hvac__zone_lookup <- function(model) {
    ids <- model$object_id(class = "Zone", simplify = TRUE)
    list(
        id = as.integer(unname(ids)),
        name = as.character(unname(model$object_name(
            class = "Zone",
            simplify = TRUE
        )))
    )
}

# Resolve stable Zone object identifiers before 9.0.1 name normalization.
hvac__zone_object_ids <- function(model, zone_names, zones = NULL) {
    checkmate::assert_class(model, "Idf")
    checkmate::assert_character(
        zone_names,
        min.len = 1L,
        min.chars = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    if (is.null(zones)) {
        zones <- hvac__zone_lookup(model)
    }
    zone_ids <- zones$id[collapse::fmatch(zone_names, zones$name)]
    checkmate::assert_integerish(
        zone_ids,
        len = length(zone_names),
        lower = 1L,
        any.missing = FALSE,
        unique = TRUE,
        .var.name = "physical-HVAC Zone object identifiers"
    )
    as.integer(zone_ids)
}

# Refresh zone names on a canonical HVAC system descriptor after the
# model-wide ASCII normalization pass.
hvac__refresh_system_zone_names <- function(
    model,
    descriptor,
    zone_ids,
    zones = NULL
) {
    checkmate::assert_class(model, "Idf")
    zone_table <- hvac__descriptor_zones(descriptor)
    checkmate::assert_integerish(
        zone_ids,
        len = nrow(zone_table),
        lower = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    if (is.null(zones)) {
        zones <- hvac__zone_lookup(model)
    }
    normalized_names <- zones$name[collapse::fmatch(zone_ids, zones$id)]
    checkmate::assert_character(
        normalized_names,
        len = length(zone_ids),
        min.chars = 1L,
        any.missing = FALSE,
        unique = TRUE,
        .var.name = "normalized physical-HVAC zone names"
    )
    data.table::set(zone_table, NULL, "zone_name", normalized_names)
    descriptor
}

# Look up ZoneHVAC:EquipmentConnections aligned 1-to-1 with zone_names.
hvac__zone_equipment_lookup <- function(model, zone_names) {
    checkmate::assert_class(model, "Idf")
    checkmate::assert_character(
        zone_names,
        min.len = 1L,
        min.chars = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    n_zones <- length(zone_names)
    connections <- model$to_table(
        class = "ZoneHVAC:EquipmentConnections",
        wide = TRUE
    )
    selected <- connections[connections[["Zone Name"]] %in% zone_names]
    checkmate::assert_data_table(
        selected,
        nrows = n_zones,
        .var.name = "zone equipment connections"
    )
    conn_rows <- collapse::fmatch(zone_names, selected[["Zone Name"]])
    checkmate::assert_integerish(
        conn_rows,
        len = n_zones,
        lower = 1L,
        any.missing = FALSE,
        unique = TRUE,
        .var.name = "zone equipment connections"
    )
    data.table::data.table(
        zone_name = zone_names,
        connection_id = selected$id[conn_rows],
        zone_air_node_name = selected[["Zone Air Node Name"]][conn_rows],
        equipment_list_name = selected[[
            "Zone Conditioning Equipment List Name"
        ]][conn_rows]
    )
}
