# Bind an already normalized prescribed kg/h source to EnergyPlus latent gains.
# Owner modules select source fields, validate inputs and convert units. This
# helper only emits target objects; it does not infer people/equipment inputs.
# EnergyPlus divides latent watts by Hg(T) in its zone moisture balance.
# The EMS calling point uses the latest available temperature; rapid changes
# can still leave a one-zone-step residual, rather than fixed-enthalpy bias.
# People passes nominal occupant moisture; equipment passes its mass source.
# Neither source is adjusted to reproduce DeST's humidity cap or human model.
moisture__objects <- function(
    ep,
    source,
    prefix_base,
    label,
    purpose = paste0(tolower(label), "_moisture"),
    compile = TRUE
) {
    checkmate::assert_flag(compile)
    max_hum <- collapse::copyv(as.numeric(source$MAX_HUM), NA_real_, 0)
    min_hum <- collapse::copyv(as.numeric(source$MIN_HUM), NA_real_, 0)
    rows <- which(max_hum > 0)
    if (!length(rows)) {
        return(NULL)
    }

    # The target must offer the pre-initialization calling point introduced in
    # 9.1. Check its actual IDD choices rather than inferring them from a number.
    calling_points <- unlist(
        ep$definition(
            "EnergyManagementSystem:ProgramCallingManager"
        )$field_choice("energyplus_model_calling_point"),
        use.names = FALSE
    )
    if (!"BeginZoneTimestepBeforeInitHeatBalance" %in% calling_points) {
        stop(
            paste(
                sprintf(
                    "Nonzero %s moisture requires EnergyPlus 9.1.0 or newer",
                    tolower(label)
                ),
                "for BeginZoneTimestepBeforeInitHeatBalance.",
                "Select a supported target version; moisture is never silently discarded."
            ),
            call. = FALSE
        )
    }

    classes <- c(
        "OtherEquipment",
        "EnergyManagementSystem:Sensor",
        "EnergyManagementSystem:InternalVariable",
        "EnergyManagementSystem:Actuator",
        "EnergyManagementSystem:Program",
        "EnergyManagementSystem:ProgramCallingManager"
    )

    # Collect per-room specs once and compile into one flat long table via
    # ems__compile_records() in deterministic class and row order, deferring
    # conv__load() until compile = TRUE or final batched model assembly.
    bundles <- lapply(rows, function(i) {
        prefix <- paste0(prefix_base, i)
        name <- paste(source$NAME[[i]], "Moisture")
        per_area <- source$CALCULATION_BASIS[[i]] == 1L
        other_equipment <- list(
            name = name,
            fuel_type = "None",
            zone_name = source$ROOM_NAME[[i]],
            schedule_name = source$SCHEDULE_NAME[[i]],
            design_level_calculation_method = source$METHOD[[i]],
            fraction_latent = 1,
            fraction_radiant = 0,
            fraction_lost = 0,
            end_use_subcategory = paste("DeST", label, "Moisture")
        )
        # Nominal watts document the source size; EMS supplies actual power,
        # including nonzero minimum moisture when the source schedule is zero.
        other_equipment[[
            if (per_area) "power_per_floor_area" else "design_level"
        ]] <- max_hum[[i]] * 2500000 / 3600

        # Use a local program variable for kg/s; no zone multiplier is applied
        # here because EnergyPlus applies it in the zone demand calculation.
        lines <- c(
            sprintf(
                "SET MassRate = %.17g + %.17g * %s_Schedule",
                min_hum[[i]] / 3600,
                (max_hum[[i]] - min_hum[[i]]) / 3600,
                prefix
            ),
            if (per_area) sprintf("SET MassRate = MassRate * %s_Area", prefix),
            sprintf(
                "SET VaporEnthalpy = @HgAirFnWTdb 0 %s_Temperature",
                prefix
            ),
            sprintf("SET %s_Power = MassRate * VaporEnthalpy", prefix)
        )

        # Internal gains are evaluated during heat-balance initialization.
        # The latest available zone temperature removes fixed-enthalpy bias;
        # abrupt temperature changes can still cause a one-zone-step residual.
        list(
            OtherEquipment = other_equipment,
            `EnergyManagementSystem:Sensor` = list(
                name = paste0(prefix, "_Temperature"),
                output_variable_or_output_meter_index_key_name = source$ROOM_NAME[[
                    i
                ]],
                output_variable_or_output_meter_name = "Zone Air Temperature"
            ),
            `EnergyManagementSystem:Sensor` = list(
                name = paste0(prefix, "_Schedule"),
                output_variable_or_output_meter_index_key_name = source$SCHEDULE_NAME[[
                    i
                ]],
                output_variable_or_output_meter_name = "Schedule Value"
            ),
            `EnergyManagementSystem:InternalVariable` = if (per_area) {
                list(
                    name = paste0(prefix, "_Area"),
                    internal_data_index_key_name = source$ROOM_NAME[[i]],
                    internal_data_type = "Zone Floor Area"
                )
            },
            `EnergyManagementSystem:Actuator` = list(
                name = paste0(prefix, "_Power"),
                actuated_component_unique_name = name,
                actuated_component_type = "OtherEquipment",
                actuated_component_control_type = "Power Level"
            ),
            `EnergyManagementSystem:Program` = list(
                name = paste0(prefix, "_Control"),
                lines = lines
            ),
            `EnergyManagementSystem:ProgramCallingManager` = list(
                name = paste0(prefix, "_Manager"),
                energyplus_model_calling_point = "BeginZoneTimestepBeforeInitHeatBalance",
                programs = paste0(prefix, "_Control")
            )
        )
    })

    specs <- unlist(bundles, recursive = FALSE)
    records <- ems__compile_records(specs, class_order = classes)
    if (nrow(records) == 0L) {
        return(NULL)
    }
    # Return emitted moisture EMS provenance explicitly so callers and audits
    # read structured program identities without hidden object attributes.
    ems_provenance <- data.table::data.table(
        program = paste0(prefix_base, rows, "_Control"),
        purpose = rep.int(purpose, length(rows)),
        requirement = rep.int("source_input", length(rows)),
        zone_name = as.character(source$ROOM_NAME[rows]),
        object_name = paste(source$NAME[rows], "Moisture")
    )
    if (!compile) {
        return(conv__result(
            records = records,
            audit = list(ems_provenance = ems_provenance)
        ))
    }
    conv__result(
        objects = conv__load(ep, records),
        audit = list(ems_provenance = ems_provenance)
    )
}
