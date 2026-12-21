# Helper building a minimal multi-storey DeST SQLite fixture with full
# envelope, window, shading, furniture, internal gains + moisture, ventilation,
# ZoneCrossMixing, thermostat, and IdealLoads tables for storey expansion tests.
storey_expand_test__build_db <- function(
    multiples = c(1L, 3L, 1L),
    heights = c(3.0, 3.0, 3.0),
    z_offsets = c(0.0, 3.0, 6.0),
    include_window = TRUE,
    include_shading = TRUE,
    include_furniture = TRUE,
    include_moisture = TRUE,
    include_mixing = TRUE,
    subdivide_middle_floor = FALSE,
    top_setback_roof = FALSE,
    bottom_airfloor = FALSE,
    skew_middle_ceiling_x = 0.0,
    ground_on_middle = FALSE,
    void_across_middle = FALSE
) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    n_s <- length(multiples)
    stopifnot(n_s == 3L, length(heights) == 3L, length(z_offsets) == 3L)

    DBI::dbWriteTable(
        con,
        "VERSION_CONTROL",
        data.frame(MAJOR = 2023L, MINOR = 713L)
    )
    DBI::dbWriteTable(
        con,
        "BUILDING",
        data.frame(BUILDING_ID = 1L, NAME = "Bldg")
    )
    DBI::dbWriteTable(
        con,
        "ENVIRONMENT",
        data.frame(
            ENVIRONMENT_ID = 1L,
            NAME = "Env1",
            # The wall labelled South at Y = 0 faces local negative Y.
            SOUTH_DIRECTION = 90,
            CITY_ID = 1L,
            CITY_NAME = "Test City",
            PROVINCE = "P",
            COUNTRY = "C",
            LATITUDE = 40,
            LONGITUDE = 116,
            ELEVATION = 43.5,
            PROPERTY = 12000L
        )
    )
    DBI::dbWriteTable(
        con,
        "SYS_CITY",
        data.frame(CITY_ID = 1L, CNAME = "Test City", T_MIN = -10, T_MAX = 35)
    )
    DBI::dbWriteTable(
        con,
        "GROUND_DATA",
        data.frame(ID = integer(), HOUR = integer(), T = numeric())
    )
    DBI::dbWriteTable(
        con,
        "OPTION",
        data.frame(KEYWORD = "VARIANT_VENT", OPTION_STRING = "1")
    )
    DBI::dbWriteTable(
        con,
        "DEFAULT_SETTING",
        data.frame(
            TABLE_NAME = character(),
            FIELD_NAME = character(),
            TYPE = integer(),
            KIND = integer(),
            LONG = integer()
        )
    )
    DBI::dbWriteTable(
        con,
        "OUTSIDE",
        data.frame(OUTSIDE_ID = 0L, NAME = "Outside")
    )
    DBI::dbWriteTable(
        con,
        "GROUND",
        data.frame(GROUND_ID = 0L, NAME = "Ground")
    )

    # Schedules (8760 floats encoded as 8-byte little-endian IEEE doubles).
    write_blob <- function(vals) {
        buf <- raw(length(vals) * 8L)
        con_raw <- rawConnection(buf, "wb")
        on.exit(close(con_raw), add = TRUE)
        writeBin(as.numeric(vals), con_raw, size = 8L, endian = "little")
        rawConnectionValue(con_raw)
    }
    sched_df <- data.frame(
        SCHEDULE_ID = c(1L, 2L, 3L, 4L, 5L),
        NAME = c(
            "Sch_One",
            "Sch_Heat",
            "Sch_Cool",
            "Sch_VentMin",
            "Sch_VentMax"
        ),
        # The 20 and 26 degree setpoints exceed the 0–1 limits of fractions.
        TYPE = c(2L, 4L, 4L, 3L, 3L),
        stringsAsFactors = FALSE
    )
    sched_df$DATA <- I(list(
        write_blob(rep(1.0, 8760L)),
        write_blob(rep(20.0, 8760L)),
        write_blob(rep(26.0, 8760L)),
        write_blob(rep(0.5, 8760L)),
        write_blob(rep(2.0, 8760L))
    ))
    DBI::dbWriteTable(con, "SCHEDULE_YEAR", sched_df)

    # Materials & constructions.
    DBI::dbWriteTable(
        con,
        "SYS_MATERIAL",
        data.frame(
            MATERIAL_ID = 1L,
            CNAME = "Concrete",
            CONDUCTIVITY = 1.74,
            DENSITY = 2500,
            SPECIFIC_HEAT = 920
        )
    )
    for (tbl in c(
        "SYS_OUTWALL",
        "SYS_INWALL",
        "SYS_ROOF",
        "SYS_GROUNDFLOOR",
        "SYS_MIDDLEFLOOR",
        "SYS_AIRFLOOR"
    )) {
        DBI::dbWriteTable(
            con,
            tbl,
            data.frame(STRUCT_ID = 1L, CNAME = paste0("C_", tbl))
        )
        DBI::dbWriteTable(
            con,
            paste0(tbl, "_MATERIAL"),
            data.frame(
                STRUCT_ID = 1L,
                LAYER_NO = 1L,
                LENGTH = 200,
                MATERIAL_ID = 1L
            )
        )
    }
    DBI::dbWriteTable(
        con,
        "SYS_DOOR",
        data.frame(
            DOOR_ID = integer(),
            CNAME = character(),
            MATERIAL_ID = integer(),
            GAP_LENGTH = numeric(),
            APP_FLAG = integer(),
            APP_ID = integer(),
            GLASS_RAT = numeric()
        )
    )
    DBI::dbWriteTable(
        con,
        "DOOR",
        data.frame(
            ID = integer(),
            NAME = character(),
            DOOR_CONSTRUCTION = integer(),
            OF_ENCLOSURE = integer(),
            SIDE1 = integer(),
            SIDE2 = integer(),
            MIDDLE_PLANE = integer()
        )
    )
    if (!include_window) {
        DBI::dbWriteTable(
            con,
            "WINDOW",
            data.frame(
                ID = integer(),
                NAME = character(),
                TYPE = integer(),
                WINDOW_CONSTRUCTION = integer(),
                OF_ENCLOSURE = integer(),
                SIDE1 = integer(),
                SIDE2 = integer(),
                MIDDLE_PLANE = integer(),
                SC = numeric(),
                SHADINGID = integer()
            )
        )
    }
    if (!include_shading || !include_window) {
        DBI::dbWriteTable(
            con,
            "SHADING",
            data.frame(
                ID = integer(),
                NAME = character(),
                TAO = numeric(),
                ROU = numeric(),
                LIB_SHADING_ID = integer()
            )
        )
    }
    DBI::dbWriteTable(
        con,
        "SYS_APP_MATERIAL",
        data.frame(
            APP_MATERIAL_ID = 1L,
            CNAME = "Glass",
            THICK = 6,
            CONDUCTIVITY = 0.9,
            DENSITY = 2500,
            SPECIFIC_HEAT = 840,
            GROUP_ID = 1L,
            EX_COEF = 0.02,
            RF_COEF = 1.526,
            EMISSIVITY = 0.84
        )
    )
    DBI::dbWriteTable(
        con,
        "SYS_WINDOW",
        data.frame(
            WINDOW_ID = 1L,
            CNAME = "WinConst",
            CONDUCTIVITY = 2.8,
            SHADING_COEF = 0.7
        )
    )
    DBI::dbWriteTable(
        con,
        "WINDOW_TYPE_DATA",
        data.frame(
            ID = 1L,
            NAME = "WinType",
            LAYER_NUM = 2L,
            K = 2.8,
            SC = 0.7,
            ENERGY_TRANS_RATIO = 0.6,
            ENERGY_REFLECT_RATIO_OUT = 0.1,
            ENERGY_REFLECT_RATIO_IN = 0.1,
            LIGHT_TRANS_RATIO = 0.7,
            LIGHT_REFLECT_RATIO = 0.1
        )
    )
    DBI::dbWriteTable(
        con,
        "DIST_MODE",
        data.frame(DIST_MODE_ID = 1L, NAME = "DefaultDist", DIST_AIR = 0.5)
    )
    DBI::dbWriteTable(
        con,
        "ROOM_TYPE_DATA",
        data.frame(
            ID = 1L,
            NAME = "OfficeType",
            FURNITURE_COEF = if (include_furniture) 2.5 else 1.0,
            O_MAXNUMBER = 4.0,
            O_MINNUMBER = 1.0,
            O_PER_AREA = 0L,
            O_SCHEDULE = 1L,
            O_DIST_MODE = 1L,
            O_HEAT_PER_PERSON = 120.0,
            O_DAMP_PER_PERSON = if (include_moisture) 60.0 else 0.0,
            L_MAXPOWER = 10.0,
            L_MINPOWER = 0.0,
            L_PER_AREA = 1L,
            L_SCHEDULE = 1L,
            L_DIST_MODE = 1L,
            L_HEAT_RATE = 0.9,
            E_MAXPOWER = 15.0,
            E_MINPOWER = 0.0,
            E_PER_AREA = 1L,
            E_SCHEDULE = 1L,
            E_DIST_MODE = 1L,
            E_MAX_HUM = if (include_moisture) 0.5 else 0.0,
            E_MIN_HUM = 0.0,
            O_MIN_REQUIRE_FRESH_AIR = 30.0,
            AC_SCHEDULE_ID = 1L,
            SET_T_MIN_SCHEDULE = 2L,
            SET_T_MAX_SCHEDULE = 3L,
            SET_RH_MIN_SCHEDULE = 0L,
            SET_RH_MAX_SCHEDULE = 0L,
            AC_T_MIN_SCHEDULE = 2L,
            AC_T_MAX_SCHEDULE = 3L
        )
    )
    DBI::dbWriteTable(
        con,
        "ROOM_GROUP",
        data.frame(
            ROOM_GROUP_ID = 1L,
            NAME = "AllRooms",
            OF_AC_SYS = 0L,
            IS_AC_ROOM = 1L
        )
    )

    DBI::dbWriteTable(
        con,
        "STOREY",
        data.frame(
            ID = c(1L, 2L, 3L),
            NAME = c("F1", "F2", "F3"),
            MULTIPLE = as.integer(multiples),
            HEIGHT = as.numeric(heights),
            NO = c(0L, 1L, 2L),
            OF_BUILDING = c(1L, 1L, 1L)
        )
    )

    # 2 rooms per storey side-by-side: Room A [0..5, 0..4], Room B [5..10, 0..4].
    # Area of each room = 20 m2, Volume = 20 * height.
    rooms <- data.frame(
        ID = 1:6,
        NAME = c("R1A", "R1B", "R2A", "R2B", "R3A", "R3B"),
        OF_STOREY = c(1L, 1L, 2L, 2L, 3L, 3L),
        TYPE = rep(1L, 6L),
        OF_ROOM_GROUP = rep(1L, 6L),
        AREA = rep(20.0, 6L),
        VOLUME = 20.0 * heights[c(1L, 1L, 2L, 2L, 3L, 3L)]
    )
    DBI::dbWriteTable(con, "ROOM", rooms)

    # Geometry builder helpers.
    pts_list <- list()
    lp_list <- list()
    geom_list <- list()
    plane_list <- list()
    surf_list <- list()
    encl_list <- list()
    pt_id <- 0L
    lp_id <- 0L
    g_id <- 0L
    pl_id <- 0L
    sf_id <- 0L
    en_id <- 0L

    add_poly <- function(coords_mat) {
        g_id <<- g_id + 1L
        lp_id <<- lp_id + 1L
        pl_id <<- pl_id + 1L
        n <- nrow(coords_mat)
        for (i in seq_len(n)) {
            pt_id <<- pt_id + 1L
            pts_list[[pt_id]] <<- data.frame(
                POINT_ID = pt_id,
                X = coords_mat[i, 1L],
                Y = coords_mat[i, 2L],
                Z = coords_mat[i, 3L]
            )
            lp_list[[length(lp_list) + 1L]] <<- data.frame(
                LOOP_ID = lp_id,
                POINT = pt_id,
                POINT_NO = i - 1L,
                OF_GEOMETRY = g_id
            )
        }
        geom_list[[g_id]] <<- data.frame(
            GEOMETRY_ID = g_id,
            BOUNDARY_LOOP_ID = lp_id
        )
        plane_list[[pl_id]] <<- data.frame(
            PLANE_ID = pl_id,
            GEOMETRY = g_id
        )
        pl_id
    }

    add_surf <- function(name, type, of_room, az, tilt, vc = 8.7) {
        sf_id <<- sf_id + 1L
        surf_list[[sf_id]] <<- data.frame(
            SURFACE_ID = sf_id,
            NAME = name,
            TYPE = as.integer(type),
            OF_ROOM = as.integer(of_room),
            AZIMUTH = as.numeric(az),
            TILT = as.numeric(tilt),
            ABSORB_COEF = 0.7,
            BLACKNESS = 0.9,
            VENTILATION_COEF = vc,
            GEOMETRY = 0L,
            OF_SHADING = 0L
        )
        sf_id
    }

    add_encl <- function(coords, kind, s1_args, s2_args) {
        pl <- add_poly(coords)
        s1 <- do.call(add_surf, s1_args)
        s2 <- do.call(add_surf, s2_args)
        en_id <<- en_id + 1L
        encl_list[[en_id]] <<- data.frame(
            ID = en_id,
            KIND = as.integer(kind),
            SIDE1 = s1,
            SIDE2 = s2,
            MIDDLE_PLANE = pl,
            CONSTRUCTION = 1L
        )
        list(encl = en_id, plane = pl, s1 = s1, s2 = s2)
    }

    # Build vertical walls for each storey s = 1..3.
    win_south_f2 <- NULL
    for (s in 1:3) {
        z0 <- z_offsets[[s]]
        z1 <- z0 + heights[[s]]
        rA <- (s - 1L) * 2L + 1L
        rB <- rA + 1L
        # Void case: stretch R1A walls across storey 2 (from 0 to 6).
        z1_A <- if (void_across_middle && s == 1L) {
            z_offsets[[2L]] + heights[[2L]]
        } else {
            z1
        }

        # R_A exterior South (y=0, x: 0->5), West (x=0, y: 0->4), North (y=4, x: 0->5)
        e_south_A <- add_encl(
            rbind(c(0, 0, z0), c(5, 0, z0), c(5, 0, z1_A), c(0, 0, z1_A)),
            1L,
            list(paste0("S", s, "A_South"), 0L, rA, 0, 90),
            list(paste0("Out_S", s, "A_S"), 1L, 0L, 180, 90, 23.3)
        )
        if (s == 2L) {
            win_south_f2 <- e_south_A
        }
        add_encl(
            rbind(c(0, 0, z0), c(0, 4, z0), c(0, 4, z1_A), c(0, 0, z1_A)),
            1L,
            list(paste0("S", s, "A_West"), 0L, rA, 90, 90),
            list(paste0("Out_S", s, "A_W"), 1L, 0L, -90, 90, 23.3)
        )
        add_encl(
            rbind(c(0, 4, z0), c(5, 4, z0), c(5, 4, z1_A), c(0, 4, z1_A)),
            1L,
            list(paste0("S", s, "A_North"), 0L, rA, 180, 90),
            list(paste0("Out_S", s, "A_N"), 1L, 0L, 0, 90, 23.3)
        )

        # Shared partition wall between A and B at x = 5, y: 0..4
        add_encl(
            rbind(c(5, 0, z0), c(5, 4, z0), c(5, 4, z1), c(5, 0, z1)),
            2L,
            list(paste0("S", s, "AB_1"), 0L, rA, -90, 90),
            list(paste0("S", s, "AB_2"), 0L, rB, 90, 90)
        )

        # R_B exterior South, East, North
        add_encl(
            rbind(c(5, 0, z0), c(10, 0, z0), c(10, 0, z1), c(5, 0, z1)),
            1L,
            list(paste0("S", s, "B_South"), 0L, rB, 0, 90),
            list(paste0("Out_S", s, "B_S"), 1L, 0L, 180, 90, 23.3)
        )
        add_encl(
            rbind(c(10, 0, z0), c(10, 4, z0), c(10, 4, z1), c(10, 0, z1)),
            1L,
            list(paste0("S", s, "B_East"), 0L, rB, -90, 90),
            list(paste0("Out_S", s, "B_E"), 1L, 0L, 90, 90, 23.3)
        )
        add_encl(
            rbind(c(5, 4, z0), c(10, 4, z0), c(10, 4, z1), c(5, 4, z1)),
            1L,
            list(paste0("S", s, "B_North"), 0L, rB, 180, 90),
            list(paste0("Out_S", s, "B_N"), 1L, 0L, 0, 90, 23.3)
        )
    }

    # Horizontal slabs: ground floor at z=z_offsets[1], F1<->F2 at z=z_offsets[2],
    # F2<->F3 at z=z_offsets[3], roof at z_offsets[3]+heights[3].
    # Ground floor (F1).
    for (idx in 1:2) {
        x0 <- if (idx == 1L) 0 else 5
        x1 <- x0 + 5
        z0 <- z_offsets[[1L]]
        add_encl(
            rbind(c(x0, 0, z0), c(x1, 0, z0), c(x1, 4, z0), c(x0, 4, z0)),
            4L,
            list(paste0("F1_Gnd_", idx), 0L, idx, 999, 180),
            list(paste0("Gnd_F1_", idx), 2L, 0L, -999, 0, 23.3)
        )
    }

    # F1 <-> F2 interface at z = z_offsets[2].
    z12 <- z_offsets[[2L]]
    if (ground_on_middle) {
        # Connect F2A floor to Ground (illegal for M > 1) and F1A ceiling to Outdoors.
        add_encl(
            rbind(c(0, 0, z12), c(5, 0, z12), c(5, 4, z12), c(0, 4, z12)),
            3L,
            list("F1_Roof_A", 0L, 1L, -999, 0),
            list("Out_F1_A", 1L, 0L, 999, 180, 23.3)
        )
        add_encl(
            rbind(c(0, 0, z12), c(5, 0, z12), c(5, 4, z12), c(0, 4, z12)),
            4L,
            list("F2_Gnd_A", 0L, 3L, 999, 180),
            list("Gnd_F2_A", 2L, 0L, -999, 0, 23.3)
        )
        add_encl(
            rbind(c(5, 0, z12), c(10, 0, z12), c(10, 4, z12), c(5, 4, z12)),
            5L,
            list("F2_Flr_B", 0L, 4L, 999, 180),
            list("F1_Clg_B", 0L, 2L, -999, 0)
        )
    } else if (bottom_airfloor) {
        # F2A bottom is airfloor (Outdoors), F1A top is roof (Outdoors), F2B bottom connects to F1B.
        add_encl(
            rbind(c(0, 0, z12), c(5, 0, z12), c(5, 4, z12), c(0, 4, z12)),
            3L,
            list("F1_Roof_A", 0L, 1L, -999, 0),
            list("Out_F1_A", 1L, 0L, 999, 180, 23.3)
        )
        add_encl(
            rbind(c(0, 0, z12), c(5, 0, z12), c(5, 4, z12), c(0, 4, z12)),
            6L,
            list("F2_Air_A", 0L, 3L, 999, 180),
            list("Out_F2_AirA", 1L, 0L, -999, 0, 23.3)
        )
        add_encl(
            rbind(c(5, 0, z12), c(10, 0, z12), c(10, 4, z12), c(5, 4, z12)),
            5L,
            list("F2_Flr_B", 0L, 4L, 999, 180),
            list("F1_Clg_B", 0L, 2L, -999, 0)
        )
    } else if (subdivide_middle_floor) {
        # Split F2A floor into two [0..2.5] and [2.5..5] slabs while keeping F1A
        # and F2A ceiling unsplit? Actually for F1<->F2 to match on F1 side,
        # F1A ceiling is also split into two [0..2.5] and [2.5..5] slabs, while
        # F2A ceiling remains 1 unsplit slab -> Topology B!
        add_encl(
            rbind(c(0, 0, z12), c(2.5, 0, z12), c(2.5, 4, z12), c(0, 4, z12)),
            5L,
            list("F2_Flr_A1", 0L, 3L, 999, 180),
            list("F1_Clg_A1", 0L, 1L, -999, 0)
        )
        add_encl(
            rbind(c(2.5, 0, z12), c(5, 0, z12), c(5, 4, z12), c(2.5, 4, z12)),
            5L,
            list("F2_Flr_A2", 0L, 3L, 999, 180),
            list("F1_Clg_A2", 0L, 1L, -999, 0)
        )
        add_encl(
            rbind(c(5, 0, z12), c(10, 0, z12), c(10, 4, z12), c(5, 4, z12)),
            5L,
            list("F2_Flr_B", 0L, 4L, 999, 180),
            list("F1_Clg_B", 0L, 2L, -999, 0)
        )
    } else {
        add_encl(
            rbind(c(0, 0, z12), c(5, 0, z12), c(5, 4, z12), c(0, 4, z12)),
            5L,
            list("F2_Flr_A", 0L, 3L, 999, 180),
            list("F1_Clg_A", 0L, 1L, -999, 0)
        )
        add_encl(
            rbind(c(5, 0, z12), c(10, 0, z12), c(10, 4, z12), c(5, 4, z12)),
            5L,
            list("F2_Flr_B", 0L, 4L, 999, 180),
            list("F1_Clg_B", 0L, 2L, -999, 0)
        )
    }

    # F2 <-> F3 interface at z = z_offsets[3].
    z23 <- z_offsets[[3L]]
    if (top_setback_roof) {
        # F2A top is Roof (Outdoors), F3A bottom is Airfloor (Outdoors).
        add_encl(
            rbind(c(0, 0, z23), c(5, 0, z23), c(5, 4, z23), c(0, 4, z23)),
            3L,
            list("F2_Roof_A", 0L, 3L, -999, 0),
            list("Out_F2_RoofA", 1L, 0L, 999, 180, 23.3)
        )
        add_encl(
            rbind(c(0, 0, z23), c(5, 0, z23), c(5, 4, z23), c(0, 4, z23)),
            6L,
            list("F3_Air_A", 0L, 5L, 999, 180),
            list("Out_F3_AirA", 1L, 0L, -999, 0, 23.3)
        )
    } else {
        # Optionally skew F2A ceiling / F3A floor x1 by skew_middle_ceiling_x to test non-prismatic failure.
        x1_a <- 5 + skew_middle_ceiling_x
        add_encl(
            rbind(c(0, 0, z23), c(x1_a, 0, z23), c(x1_a, 4, z23), c(0, 4, z23)),
            5L,
            list("F3_Flr_A", 0L, 5L, 999, 180),
            list("F2_Clg_A", 0L, 3L, -999, 0)
        )
    }
    add_encl(
        rbind(c(5, 0, z23), c(10, 0, z23), c(10, 4, z23), c(5, 4, z23)),
        5L,
        list("F3_Flr_B", 0L, 6L, 999, 180),
        list("F2_Clg_B", 0L, 4L, -999, 0)
    )

    # F3 Roof at z = z_offsets[3] + heights[3].
    ztop <- z_offsets[[3L]] + heights[[3L]]
    add_encl(
        rbind(c(0, 0, ztop), c(5, 0, ztop), c(5, 4, ztop), c(0, 4, ztop)),
        3L,
        list("F3_Roof_A", 0L, 5L, -999, 0),
        list("Out_F3_A", 1L, 0L, 999, 180, 23.3)
    )
    add_encl(
        rbind(c(5, 0, ztop), c(10, 0, ztop), c(10, 4, ztop), c(5, 4, ztop)),
        3L,
        list("F3_Roof_B", 0L, 6L, -999, 0),
        list("Out_F3_B", 1L, 0L, 999, 180, 23.3)
    )

    # Optional exterior window + overhang shading on F2A South wall.
    if (include_window) {
        zw0 <- z_offsets[[2L]] + 0.8
        zw1 <- z_offsets[[2L]] + 2.2
        w_pl <- add_poly(rbind(
            c(1, 0, zw0),
            c(4, 0, zw0),
            c(4, 0, zw1),
            c(1, 0, zw1)
        ))
        w_geom_id <- g_id
        # Match each side of the south window to its own host orientation.
        w_s1 <- add_surf("Win_F2A_S1", 0L, 3L, 0, 90)
        w_s2 <- add_surf("Win_F2A_Out", 1L, 0L, 180, 90, 23.3)
        surf_list[[w_s2]]$GEOMETRY <- w_geom_id
        DBI::dbWriteTable(
            con,
            "WINDOW",
            data.frame(
                ID = 1L,
                NAME = "Win_F2A",
                TYPE = 1L,
                WINDOW_CONSTRUCTION = 1L,
                OF_ENCLOSURE = win_south_f2$encl,
                SIDE1 = w_s1,
                SIDE2 = w_s2,
                MIDDLE_PLANE = w_pl,
                SC = if (include_shading) 0.8 else 0.0,
                SHADINGID = if (include_shading) 1L else 0L
            )
        )
        if (include_shading) {
            DBI::dbWriteTable(
                con,
                "LIB_SHADING",
                data.frame(
                    ID = 1L,
                    NAME = "OverhangLib",
                    GROUP = 0L,
                    B0 = 0.2,
                    B1 = 0.1,
                    B2 = 0.1,
                    DEG = 0,
                    DIST = 0,
                    W = 0.6,
                    N = 1,
                    HF = 0,
                    HL = 0,
                    WL = 0,
                    DEGL = 0,
                    HR = 0,
                    WR = 0,
                    DEGR = 0
                )
            )
            DBI::dbWriteTable(
                con,
                "SHADING",
                data.frame(
                    ID = 1L,
                    NAME = "Overhang1",
                    TAO = 0,
                    ROU = 0.3,
                    LIB_SHADING_ID = 1L
                )
            )
            # Stored overhang polygon matching LIB_SHADING (B0=0.2, B1=B2=0.1, W=0.6)
            # on South window (y=0, outward=(0,-1,0), x=[1..4], z_top=zw1).
            z_ov <- zw1 + 0.2
            ov_coords <- rbind(
                c(0.9, -0.6, z_ov),
                c(0.9, 0.0, z_ov),
                c(4.1, 0.0, z_ov),
                c(4.1, -0.6, z_ov)
            )
            add_poly(ov_coords)
            ov_geom_id <- g_id
            sf_id <- sf_id + 1L
            surf_list[[sf_id]] <- data.frame(
                SURFACE_ID = sf_id,
                NAME = "Overhang1_Geom",
                TYPE = 3L,
                OF_ROOM = 1L,
                AZIMUTH = 0,
                TILT = 0,
                ABSORB_COEF = 0.7,
                BLACKNESS = 0.9,
                VENTILATION_COEF = 23.3,
                GEOMETRY = ov_geom_id,
                OF_SHADING = 1L
            )
        }
    }

    # Outdoor ventilation (R2A) + same-storey ZoneCrossMixing (R2A <-> R2B).
    rel_rows <- list(
        data.frame(
            ID = 1L,
            NAME = "Vent_R2A",
            OF_BUILDING = 1L,
            ROOM_ID = 3L,
            RELA_ROOM_ID = 0L,
            VENT_SCHEDULE_ID = 4L,
            VENT_SET_MAX = 5L,
            VENT_TYPE = 1L
        )
    )
    if (include_mixing) {
        rel_rows[[2L]] <- data.frame(
            ID = 2L,
            NAME = "Mix_R2_AB",
            OF_BUILDING = 1L,
            ROOM_ID = 3L,
            RELA_ROOM_ID = 4L,
            VENT_SCHEDULE_ID = 4L,
            VENT_SET_MAX = 0L,
            VENT_TYPE = 0L
        )
    }
    DBI::dbWriteTable(con, "ROOM_RELATION", do.call(rbind, rel_rows))

    DBI::dbWriteTable(con, "POINT", do.call(rbind, pts_list))
    DBI::dbWriteTable(con, "LOOP_POINT", do.call(rbind, lp_list))
    DBI::dbWriteTable(con, "GEOMETRY", do.call(rbind, geom_list))
    DBI::dbWriteTable(con, "PLANE", do.call(rbind, plane_list))
    DBI::dbWriteTable(con, "SURFACE", do.call(rbind, surf_list))
    DBI::dbWriteTable(con, "MAIN_ENCLOSURE", do.call(rbind, encl_list))
    con
}

test_that("storey_multiplier = 'expand' handles MULTIPLE = 1 without Z-shift or ::L suffixes", {
    con <- storey_expand_test__build_db(multiples = c(1L, 1L, 1L))
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    idf_grp <- suppressWarnings(to_idf(con, "26.1", options = destep_opts()))
    idf_exp <- suppressWarnings(to_idf(
        con,
        "26.1",
        options = destep_opts(storey_multiplier = "expand")
    ))

    expect_true(idf_exp$is_valid())
    expect_equal(
        idf_exp$object_name("Zone"),
        idf_grp$object_name("Zone")
    )
    zg <- idf_exp$to_table(class = "ZoneGroup")
    expect_true(all(
        as.numeric(zg$value[zg$field == "Zone List Multiplier"]) == 1
    ))
    aud <- destep_audit(idf_exp)
    expect_identical(aud$options$storey_multiplier, "expand")
    expect_identical(aud$storey_expansion$mode, "expand")
    expect_equal(aud$storey_expansion$totals$source_zones, 6L)
    expect_equal(aud$storey_expansion$totals$expanded_zones, 6L)
    expect_equal(nrow(aud$surface_boundaries), 0L)
})

test_that("storey_multiplier = 'expand' stacks Topology A (1/3/1), clones all subsystems, and eliminates unequal warnings", {
    con <- storey_expand_test__build_db(multiples = c(1L, 3L, 1L))
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    warns <- character()
    opts <- destep_opts(
        storey_multiplier = "expand",
        ventilation_density = "standard",
        occupant_sensible = "temperature_feedback",
        ventilation_control = "target_prediction"
    )
    idf <- withCallingHandlers(
        to_idf(con, "26.1", options = opts),
        warning = function(w) {
            warns <<- c(warns, class(w)[[1L]])
            invokeRestart("muffleWarning")
        }
    )

    expect_true(idf$is_valid())
    expect_false("destep_unequal_storey_multipliers" %in% warns)

    aud <- destep_audit(idf)
    expect_equal(nrow(aud$surface_boundaries), 0L)
    expect_equal(aud$storey_expansion$totals$source_zones, 6L)
    expect_equal(aud$storey_expansion$totals$expanded_zones, 10L)
    expect_equal(
        aud$storey_expansion$totals$expanded_floor_area_m2,
        aud$storey_expansion$totals$expected_floor_area_m2
    )
    expect_equal(
        aud$storey_expansion$totals$expanded_volume_m3,
        aud$storey_expansion$totals$expected_volume_m3
    )

    # Exact Zone names and ZoneGroup multipliers = 1.
    expect_setequal(
        unlist(idf$object_name("Zone"), use.names = FALSE),
        c(
            "R1A",
            "R1B",
            "R2A::L1",
            "R2B::L1",
            "R2A::L2",
            "R2B::L2",
            "R2A::L3",
            "R2B::L3",
            "R3A",
            "R3B"
        )
    )
    zg <- idf$to_table(class = "ZoneGroup")
    expect_true(all(
        as.numeric(zg$value[zg$field == "Zone List Multiplier"]) == 1
    ))

    # Top storey F3 shifted by (3 - 1) * 3.0 = +6.0 m -> Z in [12.0, 15.0].
    sg <- aud$surface_geometry
    f3_roof_name <- sg$target_name[sg$room == "R3A" & sg$type == "Roof"][[1L]]
    surf_tbl <- idf$to_table(class = "BuildingSurface:Detailed")
    f3_z <- as.numeric(surf_tbl$value[
        surf_tbl$name == f3_roof_name & grepl("Z-coordinate", surf_tbl$field)
    ])
    expect_equal(f3_z, rep(15.0, 4L))

    # Subsystems cloned across all 3 expanded copies of R2A / R2B.
    expect_equal(
        length(idf$object_name("FenestrationSurface:Detailed")[[1L]]),
        3L
    )
    expect_equal(length(idf$object_name("Shading:Zone:Detailed")[[1L]]), 3L)
    expect_equal(
        length(idf$object_name("ShadingProperty:Reflectance")[[1L]]),
        3L
    )
    expect_equal(length(idf$object_name("InternalMass")[[1L]]), 10L)
    expect_equal(length(idf$object_name("ZoneControl:Thermostat")[[1L]]), 10L)
    expect_equal(
        length(idf$object_name("ZoneHVAC:IdealLoadsAirSystem")[[1L]]),
        10L
    )
    expect_equal(length(idf$object_name("ZoneCrossMixing")[[1L]]), 3L)
    expect_equal(idf$object_num("ZoneMixing"), 0L)
    expect_equal(
        length(idf$object_name("ZoneVentilation:DesignFlowRate")[[1L]]),
        6L
    )
    # Moisture EMS (People + Equipment on 10 zones = 20 programs) + People feedback
    # (3 * 10 = 30 programs) + Vent prediction (4 * 3 copies of R2A = 12 programs).
    expect_equal(sum(aud$ems$purpose == "equipment_moisture"), 10L)
    expect_equal(sum(aud$ems$purpose == "people_moisture"), 10L)
    expect_equal(
        sum(aud$ems$purpose == "people_sensible_temperature_feedback"),
        30L
    )
    expect_equal(
        sum(aud$ems$purpose == "natural_ventilation_target_prediction"),
        12L
    )
    expect_equal(length(aud$state_controls$people), 10L)
    expect_equal(length(aud$state_controls$ventilation), 3L)
    expect_equal(nrow(aud$interzone_mixing), 3L)
})

test_that("storey_multiplier = 'expand' rewires Topology B and Topology C cleanly", {
    # Topology B: subdivided F2A floor, unsplit F2A ceiling.
    con_b <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        subdivide_middle_floor = TRUE,
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con_b), add = TRUE)
    idf_b <- suppressWarnings(to_idf(
        con_b,
        "26.1",
        options = destep_opts(storey_multiplier = "expand")
    ))
    expect_true(idf_b$is_valid())
    aud_b <- destep_audit(idf_b)
    expect_identical(
        aud_b$storey_expansion$storeys$topology,
        c("single", "B", "single")
    )
    # Internal k <-> k+1 interface uses unsplit template (R2A::L1::IC1 <-> R2A::L2::IF1).
    sg_b <- aud_b$surface_geometry
    expect_true("R2A::L1::IC1" %in% sg_b$target_name)
    expect_true("R2A::L2::IF1" %in% sg_b$target_name)
    expect_identical(
        sg_b$peer[sg_b$target_name == "R2A::L1::IC1"],
        "R2A::L2::IF1"
    )

    # Topology C: F2A bottom Airfloor (KIND=6) + top setback Roof (KIND=3).
    con_c <- storey_expand_test__build_db(
        multiples = c(1L, 4L, 1L),
        bottom_airfloor = TRUE,
        top_setback_roof = TRUE,
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con_c), add = TRUE)
    idf_c <- suppressWarnings(to_idf(
        con_c,
        "26.1",
        options = destep_opts(storey_multiplier = "expand")
    ))
    expect_true(idf_c$is_valid())
    aud_c <- destep_audit(idf_c)
    expect_identical(
        aud_c$storey_expansion$storeys$topology,
        c("single", "C", "single")
    )
    expect_equal(
        aud_c$storey_expansion$storeys$converted_internal_roofs[[2L]],
        3L
    )
    expect_equal(
        aud_c$storey_expansion$storeys$converted_internal_airfloors[[2L]],
        3L
    )
    sg_c <- aud_c$surface_geometry
    # k=1 retains Outdoors airfloor; k=4 retains Outdoors roof; internal k<->k+1 are Surface.
    expect_identical(
        sg_c$boundary[sg_c$room == "R2A::L1" & sg_c$type == "Floor"],
        "Outdoors"
    )
    expect_identical(
        sg_c$boundary[sg_c$room == "R2A::L4" & sg_c$type == "Roof"],
        "Outdoors"
    )
    expect_identical(
        sg_c$boundary[sg_c$target_name == "R2A::L1::IC1"],
        "Surface"
    )
    expect_identical(
        sg_c$boundary[sg_c$target_name == "R2A::L2::IF1"],
        "Surface"
    )
})

test_that("storey_multiplier = 'expand' fails closed on unsupported geometries and limits", {
    opts <- destep_opts(storey_multiplier = "expand")

    # 1. Non-prismatic room (|fl_area - cl_area| > 0.01 m2).
    con_np <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        skew_middle_ceiling_x = 0.5,
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con_np), add = TRUE)
    expect_error(
        suppressWarnings(to_idf(con_np, "26.1", options = opts)),
        class = "destep_storey_expand_unsupported"
    )

    # 2. Repeated ground contact on M > 1 storey.
    con_gnd <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        ground_on_middle = TRUE,
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con_gnd), add = TRUE)
    expect_error(
        suppressWarnings(to_idf(con_gnd, "26.1", options = opts)),
        class = "destep_storey_expand_unsupported"
    )

    # 3. Multi-storey void spanning across M > 1 storey.
    con_void <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        void_across_middle = TRUE,
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con_void), add = TRUE)
    expect_error(
        suppressWarnings(to_idf(con_void, "26.1", options = opts)),
        class = "destep_storey_expand_unsupported"
    )

    # 4. Non-adjacent cross-storey ZoneCrossMixing across M > 1 storey.
    con_mix <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE,
        include_mixing = FALSE
    )
    on.exit(DBI::dbDisconnect(con_mix), add = TRUE)
    DBI::dbExecute(
        con_mix,
        "INSERT INTO ROOM_RELATION (ID, NAME, OF_BUILDING, ROOM_ID, RELA_ROOM_ID, VENT_SCHEDULE_ID, VENT_SET_MAX, VENT_TYPE) VALUES (10, 'BadMix', 1, 1, 5, 4, 0, 0)"
    )
    expect_error(
        suppressWarnings(to_idf(con_mix, "26.1", options = opts)),
        class = "destep_storey_expand_unsupported"
    )

    # 5. Name exceeding 100-character EnergyPlus IDD limit.
    con_nm <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con_nm), add = TRUE)
    long_name <- paste(rep("A", 97L), collapse = "")
    DBI::dbExecute(
        con_nm,
        "UPDATE ROOM SET NAME = ? WHERE ID = 3",
        params = list(long_name)
    )
    expect_error(
        suppressWarnings(to_idf(con_nm, "26.1", options = opts)),
        class = "destep_storey_expand_unsupported"
    )

    # 6. Physical HVAC with STOREY.MULTIPLE > 1 fails closed.
    con_phys <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con_phys), add = TRUE)
    DBI::dbExecute(con_phys, "UPDATE ROOM_GROUP SET OF_AC_SYS = 1")
    DBI::dbWriteTable(
        con_phys,
        "AC_SYS",
        data.frame(
            AC_SYS_ID = 1L,
            NAME = "Sys1",
            AC_SYS_TYPE = 0L,
            FRESH_AIR_TYPE = 1L,
            MIN_FRESH_AIR_RATIO = 0.2,
            MAX_FRESH_AIR_RATIO = 0.2,
            MIN_FRESH_AIR_VOLUME = 0.1,
            MAX_FRESH_AIR_VOLUME = 0.1,
            SUPPLY_T_MIN = 1L,
            SUPPLY_T_MAX = 1L
        )
    )
    DBI::dbWriteTable(
        con_phys,
        "AHU",
        data.frame(
            AHU_ID = 1L,
            NAME = "AHU1",
            OF_AC_SYS = 1L,
            COIL_TYPE = 0L,
            COOLING_COIL = 0L,
            FAN = 0L,
            AHURES = 0L
        )
    )
    expect_error(
        suppressWarnings(to_idf(
            con_phys,
            "26.1",
            options = destep_opts(
                hvac = "physical",
                storey_multiplier = "expand"
            )
        )),
        class = "destep_storey_expand_unsupported"
    )
})

test_that("storey_multiplier = 'expand' works on real DeST fixture without unequal multiplier warnings", {
    skip_on_cran()
    src <- destep_test__memory_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    warns <- character()
    idf <- withCallingHandlers(
        to_idf(
            src,
            "26.1",
            options = destep_opts(
                run_period = c(1L, 1L),
                storey_multiplier = "expand"
            )
        ),
        warning = function(w) {
            warns <<- c(warns, class(w)[[1L]])
            invokeRestart("muffleWarning")
        }
    )

    expect_true(idf$is_valid())
    expect_false("destep_unequal_storey_multipliers" %in% warns)
    aud <- destep_audit(idf)
    expect_equal(nrow(aud$surface_boundaries), 0L)
    expect_equal(aud$storey_expansion$totals$source_zones, 36L)
    expect_equal(aud$storey_expansion$totals$expanded_zones, 96L)
    expect_equal(
        aud$storey_expansion$totals$expanded_floor_area_m2,
        aud$storey_expansion$totals$expected_floor_area_m2,
        tolerance = 1e-6
    )
    expect_equal(
        aud$storey_expansion$totals$expanded_volume_m3,
        aud$storey_expansion$totals$expected_volume_m3,
        tolerance = 1e-6
    )
})

test_that("storey_multiplier = 'expand' composes cleanly with dest_startup thermostat tolerance and target_prediction", {
    skip_on_cran()
    src <- destep_test__memory_fixture()
    on.exit(DBI::dbDisconnect(src), add = TRUE)

    # Enable a widening heating startup tolerance (18 C min vs 22 C setpoint) on
    # ROOM_TYPE_DATA so all 75 expanded conditioned zones (incl. 5x ::L1..::L5)
    # activate tolerance EMS alongside target_prediction & temperature_feedback.
    DBI::dbExecute(
        src,
        "UPDATE ROOM_TYPE_DATA SET AC_T_MIN_SCHEDULE = 4629 WHERE AC_SCHEDULE_ID > 0"
    )

    idf <- suppressWarnings(to_idf(
        src,
        "26.1",
        options = destep_opts(
            run_period = c(1L, 1L),
            hvac = "ideal_loads",
            storey_multiplier = "expand",
            ventilation_density = "standard",
            occupant_sensible = "temperature_feedback",
            ventilation_control = "target_prediction",
            thermostat_tolerance = "dest_startup"
        )
    ))

    expect_true(idf$is_valid())
    aud <- destep_audit(idf)
    tol <- aud$state_controls$thermostat_tolerance
    expect_equal(nrow(tol), 75L)
    expect_true(all(tol$status == "active"))
    expect_true(any(grepl("::L5$", tol$zone_name)))
    expect_true(any(tol$coupled_ventilation))
    expect_true(all(nzchar(unlist(
        idf$object_name("ZoneHVAC:IdealLoadsAirSystem")
    ))))

    # Every active startup-tolerance zone must keep its IdealLoads Availability
    # Schedule Name as its source AC_SCHEDULE (preserving unconditioned OA flow
    # during standby) while wiring both Heating and Cooling Availability
    # Schedule Name to its EMS-actuated DeST_AC_Startup_*_Avail schedule.
    il_tbl <- idf$to_table(class = "ZoneHVAC:IdealLoadsAirSystem")
    il_name_by_id <- stats::setNames(
        il_tbl[index == 1L]$value,
        il_tbl[index == 1L]$id
    )
    il_zone_for <- function(sub_dt) {
        sub(
            " Ideal Loads(::L[0-9]+)?$",
            "\\1",
            unname(il_name_by_id[as.character(sub_dt$id)])
        )
    }
    il_avail <- il_tbl[index == 2L]
    il_avail_by_zone <- stats::setNames(il_avail$value, il_zone_for(il_avail))
    expect_identical(
        unname(il_avail_by_zone[tol$zone_name]),
        tol$ac_schedule
    )
    il_heat_avail <- il_tbl[index == 16L]
    il_heat_by_zone <- stats::setNames(
        il_heat_avail$value,
        il_zone_for(il_heat_avail)
    )
    expect_identical(
        unname(il_heat_by_zone[tol$zone_name]),
        tol$availability_schedule
    )
    il_cool_avail <- il_tbl[index == 17L]
    il_cool_by_zone <- stats::setNames(
        il_cool_avail$value,
        il_zone_for(il_cool_avail)
    )
    expect_identical(
        unname(il_cool_by_zone[tol$zone_name]),
        tol$availability_schedule
    )
})

test_that("storey_multiplier = 'expand' preserves IdealLoads availability, ZoneCrossMixing, and state-control invariants jointly", {
    con <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        include_window = TRUE,
        include_shading = TRUE,
        include_furniture = TRUE,
        include_moisture = TRUE,
        include_mixing = TRUE
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    # Add a widening heating startup tolerance schedule (18 C vs 20 C setpoint)
    # so dest_startup activates on all 10 expanded conditioned zones alongside
    # replicated outdoor ventilation, target_prediction, and ZoneCrossMixing.
    buf <- raw(8760L * 8L)
    con_raw <- rawConnection(buf, "wb")
    on.exit(close(con_raw), add = TRUE)
    writeBin(rep(18.0, 8760L), con_raw, size = 8L, endian = "little")
    start_heat_blob <- rawConnectionValue(con_raw)
    DBI::dbExecute(
        con,
        "INSERT INTO SCHEDULE_YEAR (SCHEDULE_ID, NAME, TYPE, DATA) VALUES (6, 'Sch_StartHeat', 1, ?)",
        params = list(list(start_heat_blob))
    )
    DBI::dbExecute(con, "UPDATE ROOM_TYPE_DATA SET AC_T_MIN_SCHEDULE = 6")

    idf <- suppressWarnings(to_idf(
        con,
        "26.1",
        options = destep_opts(
            run_period = c(1L, 1L),
            hvac = "ideal_loads",
            storey_multiplier = "expand",
            ventilation_density = "standard",
            occupant_sensible = "temperature_feedback",
            ventilation_control = "target_prediction",
            thermostat_tolerance = "dest_startup"
        )
    ))

    expect_true(idf$is_valid())
    expected_zones <- c(
        "R1A",
        "R1B",
        "R2A::L1",
        "R2A::L2",
        "R2A::L3",
        "R2B::L1",
        "R2B::L2",
        "R2B::L3",
        "R3A",
        "R3B"
    )
    expect_setequal(unlist(idf$object_name("Zone")), expected_zones)

    # 1. Startup tolerance active on all 10 expanded zones with coupled
    #    ventilation on replicated R2A::L1..L3.
    aud <- destep_audit(idf)
    tol <- aud$state_controls$thermostat_tolerance
    expect_setequal(tol$zone_name, expected_zones)
    expect_true(all(tol$status == "active"))
    expect_setequal(
        tol$zone_name[tol$coupled_ventilation],
        c("R2A::L1", "R2A::L2", "R2A::L3")
    )

    # 2. IdealLoads availability invariant: field 2 stays source AC_SCHEDULE
    #    while fields 16 & 17 bind to EMS-actuated DeST_AC_Startup_*_Avail.
    il_tbl <- idf$to_table(class = "ZoneHVAC:IdealLoadsAirSystem")
    il_name_by_id <- stats::setNames(
        il_tbl[index == 1L]$value,
        il_tbl[index == 1L]$id
    )
    il_zone_for <- function(sub_dt) {
        sub(
            " Ideal Loads(::L[0-9]+)?$",
            "\\1",
            unname(il_name_by_id[as.character(sub_dt$id)])
        )
    }
    il_avail <- il_tbl[index == 2L]
    il_heat <- il_tbl[index == 16L]
    il_cool <- il_tbl[index == 17L]
    expect_identical(
        unname(stats::setNames(il_avail$value, il_zone_for(il_avail))[
            tol$zone_name
        ]),
        tol$ac_schedule
    )
    expect_identical(
        unname(stats::setNames(il_heat$value, il_zone_for(il_heat))[
            tol$zone_name
        ]),
        tol$availability_schedule
    )
    expect_identical(
        unname(stats::setNames(il_cool$value, il_zone_for(il_cool))[
            tol$zone_name
        ]),
        tol$availability_schedule
    )

    # 3. Interzone ROOM_RELATION emits symmetric ZoneCrossMixing on every
    #    replicated level and never emits legacy one-way ZoneMixing.
    expect_false("ZoneMixing" %in% idf$class_name())
    expect_true("ZoneCrossMixing" %in% idf$class_name())
    cm_tbl <- idf$to_table(class = "ZoneCrossMixing")
    cm_zones <- cm_tbl[index == 2L]$value
    cm_sources <- cm_tbl[index == 9L]$value
    expect_setequal(
        paste(cm_zones, cm_sources, sep = " <-> "),
        c("R2A::L1 <-> R2B::L1", "R2A::L2 <-> R2B::L2", "R2A::L3 <-> R2B::L3")
    )

    # 4. Replicated outdoor ventilation uses standard density and every
    #    expanded startup-tolerance schedule has an EMS Actuator.
    vent_tbl <- idf$to_table(class = "ZoneVentilation:DesignFlowRate")
    expect_setequal(
        unique(vent_tbl[index == 2L]$value),
        c("R2A::L1", "R2A::L2", "R2A::L3")
    )
    expect_true(all(vent_tbl[field == "Density Basis"]$value == "Standard"))
    act_tbl <- idf$to_table(class = "EnergyManagementSystem:Actuator")
    expect_true(all(tol$availability_schedule %in% act_tbl[index == 2L]$value))
})

test_that("storey_multiplier = 'expand' preserves per-zone derived IdealLoads Minimum Cooling Supply Air Temperature across ::L clones", {
    con <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE,
        include_mixing = FALSE
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    # Add lower/upper RH schedules (30%, 80%, 60%) so Room A types derive
    # 23.0 C (26 C / 80% RH, 3 K headroom cap) and Room B types derive
    # 18.64 C (26 C / 60% RH, dew point + 1 K buffer).
    DBI::dbExecute(
        con,
        "INSERT INTO SCHEDULE_YEAR (SCHEDULE_ID, NAME, TYPE, DATA) VALUES (6, 'Sch_RH_Min', 1, ?)",
        params = list(list(destep_test_schedule_blob(rep(0.30, 8760L))))
    )
    DBI::dbExecute(
        con,
        "INSERT INTO SCHEDULE_YEAR (SCHEDULE_ID, NAME, TYPE, DATA) VALUES (7, 'Sch_RH_Max80', 1, ?)",
        params = list(list(destep_test_schedule_blob(rep(0.80, 8760L))))
    )
    DBI::dbExecute(
        con,
        "INSERT INTO SCHEDULE_YEAR (SCHEDULE_ID, NAME, TYPE, DATA) VALUES (8, 'Sch_RH_Max60', 1, ?)",
        params = list(list(destep_test_schedule_blob(rep(0.60, 8760L))))
    )
    DBI::dbExecute(
        con,
        "UPDATE ROOM_TYPE_DATA SET SET_RH_MIN_SCHEDULE = 6, SET_RH_MAX_SCHEDULE = 7 WHERE ID = 1"
    )
    rtd2 <- DBI::dbGetQuery(con, "SELECT * FROM ROOM_TYPE_DATA WHERE ID = 1")
    rtd2$ID <- 2L
    rtd2$NAME <- "OfficeModRH"
    rtd2$SET_RH_MAX_SCHEDULE <- 8L
    DBI::dbAppendTable(con, "ROOM_TYPE_DATA", rtd2)
    DBI::dbExecute(con, "UPDATE ROOM SET TYPE = 2 WHERE ID IN (2, 4, 6)")

    idf <- suppressWarnings(to_idf(
        con,
        "26.1",
        options = destep_opts(
            run_period = c(1L, 1L),
            hvac = "ideal_loads",
            storey_multiplier = "expand"
        )
    ))

    expect_true(idf$is_valid())
    il_tbl <- idf$to_table(class = "ZoneHVAC:IdealLoadsAirSystem")
    il_name_by_id <- stats::setNames(
        il_tbl[field == "Name"]$value,
        as.character(il_tbl[field == "Name"]$id)
    )
    tmin_rows <- il_tbl[field == "Minimum Cooling Supply Air Temperature"]
    tmin_by_obj <- stats::setNames(
        as.numeric(tmin_rows$value),
        unname(il_name_by_id[as.character(tmin_rows$id)])
    )

    high_rh_objs <- c(
        "R1A Ideal Loads",
        "R2A Ideal Loads::L1",
        "R2A Ideal Loads::L2",
        "R2A Ideal Loads::L3",
        "R3A Ideal Loads"
    )
    mod_rh_objs <- c(
        "R1B Ideal Loads",
        "R2B Ideal Loads::L1",
        "R2B Ideal Loads::L2",
        "R2B Ideal Loads::L3",
        "R3B Ideal Loads"
    )
    expect_setequal(names(tmin_by_obj), c(high_rh_objs, mod_rh_objs))
    expect_equal(unname(tmin_by_obj[high_rh_objs]), rep(23.0, 5L))
    expect_equal(unname(tmin_by_obj[mod_rh_objs]), rep(18.64, 5L))

    expect_true(all(
        as.numeric(
            il_tbl[
                field == "Minimum Cooling Supply Air Humidity Ratio"
            ]$value
        ) ==
            0.001
    ))
    expect_true(all(
        il_tbl[field == "Dehumidification Control Type"]$value == "Humidistat"
    ))
})

test_that("storey_multiplier = 'expand' preserves minimal_shadowing warning behavior on active vs absent shading", {
    # Capture destep_minimal_shadowing_with_exterior_shading while muffling
    # unrelated conversion warnings.
    run_capture <- function(con, opts) {
        caught <- NULL
        idf <- withCallingHandlers(
            to_idf(con, ver = "23.1", options = opts),
            warning = function(w) {
                if (
                    inherits(
                        w,
                        "destep_minimal_shadowing_with_exterior_shading"
                    )
                ) {
                    caught <<- w
                }
                invokeRestart("muffleWarning")
            }
        )
        list(idf = idf, warning = caught)
    }

    con_none <- storey_expand_test__build_db(include_shading = FALSE)
    on.exit(DBI::dbDisconnect(con_none), add = TRUE)
    res_none <- run_capture(
        con_none,
        destep_opts(solar_distribution = "minimal_shadowing")
    )
    expect_null(res_none$warning)
    expect_true(res_none$idf$is_valid("final"))
    expect_identical(
        res_none$idf$Building$Solar_Distribution,
        "MinimalShadowing"
    )
    expect_identical(
        destep_audit(res_none$idf)$solar$distribution$selection,
        "explicit_option"
    )

    con_shad <- storey_expand_test__build_db(include_shading = TRUE)
    on.exit(DBI::dbDisconnect(con_shad), add = TRUE)
    res_exp <- run_capture(
        con_shad,
        destep_opts(
            storey_multiplier = "expand",
            solar_distribution = "minimal_shadowing"
        )
    )
    expect_s3_class(
        res_exp$warning,
        "destep_minimal_shadowing_with_exterior_shading"
    )
    expect_true(res_exp$idf$is_valid("final"))
    expect_identical(
        res_exp$idf$Building$Solar_Distribution,
        "MinimalShadowing"
    )
    expect_identical(nrow(res_exp$warning$shading), 3L)
    expect_identical(
        sum(grepl("::L[1-3]$", res_exp$warning$shading$SHADING_NAME)),
        3L
    )
})

test_that("storey_multiplier = 'expand' offsets bounded audited horizontal geometry repairs and prefers unrepaired templates", {
    # Build a closed 3-storey model (M = 1, 3, 1), then shrink R2A's converted
    # ceiling x-extent by 0.0075 m (-0.03 m2, 0.15% of 20 m2) to simulate an
    # audited sub-cm repair on F2_Clg_A.
    con <- storey_expand_test__build_db(
        multiples = c(1L, 3L, 1L),
        include_window = FALSE,
        include_shading = FALSE,
        include_moisture = FALSE
    )
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    ep <- eplusr::empty_idf(26.1)
    geom_prof <- eplus_geom__profile(ep$version())
    zones <- zone__convert(con, ep)
    const__convert(con, ep)
    surfs <- surface__convert(
        con,
        ep,
        geometry_profile = geom_prof,
        surface_convection = "dest",
        compile = FALSE,
        expand_storeys = TRUE
    )
    st <- data.table::copy(surfs$facts$table)
    cl_rows <- which(st$ROOM == "R2A" & st$TYPE == "Ceiling" & st$POINT_X > 4)
    data.table::set(st, cl_rows, "POINT_X", st$POINT_X[cl_rows] - 0.0075)
    cl_plane <- unique(st$PLANE[st$ROOM == "R2A" & st$TYPE == "Ceiling"])
    expect_length(cl_plane, 1L)

    # Without audited geometry repairs, the 0.03 m2 mismatch still fails closed.
    expect_error(
        storey_expand__validate_and_plan(
            dest = con,
            zone_table = zones$facts$table,
            surface_table = st,
            hvac_mode = "ideal_loads",
            geometry_repairs = NULL
        ),
        class = "destep_storey_expand_unsupported"
    )

    # With a matching bounded simplified_notches repair (0.03 m2), validation
    # restores the exact 20.0 m2 source balance and selects the unrepaired
    # floor (20.0 m2) as the internal k <-> k+1 interface template.
    repairs_ok <- audit__empty_surface_geometry_repairs()
    repairs_ok$simplified_notches <- data.table::data.table(
        source_plane = as.integer(cl_plane),
        raw_area = 20.0,
        kept_area = 19.97,
        area_delta = 0.03,
        relative_delta = 0.0015
    )
    plan <- storey_expand__validate_and_plan(
        dest = con,
        zone_table = zones$facts$table,
        surface_table = st,
        hvac_mode = "ideal_loads",
        geometry_repairs = repairs_ok
    )
    expect_true(plan$has_multi)
    expect_identical(plan$storeys$topology[plan$storeys$storey_id == 2L], "B")
    r2a_rep <- plan$room_repairs[room == "R2A"]
    expect_equal(r2a_rep$fl_repair_abs, 0)
    expect_equal(r2a_rep$cl_repair_abs, 0.03, tolerance = 1e-6)

    exp_res <- storey_expand__surfaces(
        dest = con,
        ep = ep,
        surface_table = st,
        plan = plan,
        geometry_profile = geom_prof,
        surface_convection = "dest"
    )
    ic_rows <- exp_res$surface_table[NAME == "R2A::L1::IC1"]
    expect_gt(nrow(ic_rows), 0L)
    ic_area <- geom__newell_by_group(
        ic_rows$POINT_X,
        ic_rows$POINT_Y,
        ic_rows$POINT_Z,
        collapse::GRP(ic_rows$OUTPUT_ID, sort = FALSE)
    )$area
    expect_equal(ic_area, 20.0, tolerance = 1e-6)

    # Oversized repairs (> 0.5% or > 0.10 m2) still fail closed.
    st_big <- data.table::copy(surfs$facts$table)
    cl_rows_big <- which(
        st_big$ROOM == "R2A" & st_big$TYPE == "Ceiling" & st_big$POINT_X > 4
    )
    data.table::set(
        st_big,
        cl_rows_big,
        "POINT_X",
        st_big$POINT_X[cl_rows_big] - 0.05
    )
    repairs_big <- audit__empty_surface_geometry_repairs()
    repairs_big$omitted_slivers <- data.table::data.table(
        source_plane = as.integer(cl_plane),
        enclosure_ids = "1",
        rooms = "R2A",
        kind_enclosure = 5L,
        part_index = 1L,
        raw_area = 0.20,
        sliver_width = 0.005,
        reason = "sub_cm_sliver_collapsed"
    )
    expect_error(
        storey_expand__validate_and_plan(
            dest = con,
            zone_table = zones$facts$table,
            surface_table = st_big,
            hvac_mode = "ideal_loads",
            geometry_repairs = repairs_big
        ),
        class = "destep_storey_expand_unsupported"
    )

    # Literal " [Reverse]" suffix must never double-append in middlefloor_spec.
    rev_st <- data.table::data.table(
        STOREY_ID = c(2L, 2L),
        KIND_ENCLOSURE = c(5L, 5L),
        TYPE = c("Ceiling", "Floor"),
        BASE_CONSTRUCTION = c("Slab200 [Reverse]", "Slab200"),
        CONSTRUCTION = c("Slab200 [Reverse]", "Slab200"),
        SIDE = c(1L, 2L),
        INSIDE_SOLAR_ABSORPTANCE = c(0.7, 0.7),
        INSIDE_THERMAL_ABSORPTANCE = c(0.9, 0.9),
        INSIDE_CONVECTION_COEFFICIENT = c(3.5, 3.5)
    )
    ms <- storey_expand__middlefloor_spec(rev_st, 2L)
    expect_identical(ms$ceiling_base_const, "Slab200 [Reverse]")
    expect_identical(ms$floor_base_const, "Slab200")

    # Topology A must fall back to Topology B synthesis when floor and ceiling
    # have identical area but different vertex counts (e.g. T-junction node).
    st_vtx <- data.table::copy(surfs$facts$table)
    r2a_cl_rows <- which(st_vtx$ROOM == "R2A" & st_vtx$TYPE == "Ceiling")
    extra_pt <- data.table::copy(st_vtx[r2a_cl_rows[[1L]]])
    data.table::set(
        extra_pt,
        1L,
        "POINT_X",
        0.5 *
            (st_vtx$POINT_X[r2a_cl_rows[[1L]]] +
                st_vtx$POINT_X[r2a_cl_rows[[2L]]])
    )
    data.table::set(
        extra_pt,
        1L,
        "POINT_Y",
        0.5 *
            (st_vtx$POINT_Y[r2a_cl_rows[[1L]]] +
                st_vtx$POINT_Y[r2a_cl_rows[[2L]]])
    )
    st_vtx <- data.table::rbindlist(list(
        st_vtx[seq_len(r2a_cl_rows[[1L]])],
        extra_pt,
        st_vtx[seq.int(r2a_cl_rows[[2L]], nrow(st_vtx))]
    ))
    plan_vtx <- storey_expand__validate_and_plan(
        dest = con,
        zone_table = zones$facts$table,
        surface_table = st_vtx,
        hvac_mode = "ideal_loads"
    )
    exp_vtx <- storey_expand__surfaces(
        dest = con,
        ep = ep,
        surface_table = st_vtx,
        plan = plan_vtx,
        geometry_profile = geom_prof,
        surface_convection = "dest"
    )
    ic_vtx <- exp_vtx$surface_table[NAME == "R2A::L1::IC1"]
    if_vtx <- exp_vtx$surface_table[NAME == "R2A::L2::IF1"]
    expect_gt(nrow(ic_vtx), 0L)
    expect_identical(nrow(ic_vtx), nrow(if_vtx))
})
