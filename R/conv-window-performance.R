# Resolve one incident angle of the recovered positive-TYPE N1/N2 optical stack.
# Angles are radians; the native grazing branch has no absorbed solar energy.
window__layer_angle <- function(parameter, layer_num, angle = 0) {
    if (abs(angle) >= pi / 2 - 1e-6) {
        return(c(tau = 0, rho = 1))
    }
    if (
        !is.numeric(layer_num) ||
            length(layer_num) != 1L ||
            !(layer_num %in% c(1, 2))
    ) {
        abort(
            sprintf("Unsupported verified window layer count: %s.", layer_num)
        )
    }
    layer_num <- as.integer(layer_num)
    if (layer_num == 1L) {
        index <- c(1, 1.526, parameter, 1)
        kl <- c(0, .0588, 0, 0)
    } else {
        index <- c(1, 1.526, 1, parameter, 1.526, 1)
        kl <- c(0, .0588, 0, 0, .0588, 0)
    }
    n_medium <- length(index)
    n_iface <- n_medium - 1L
    theta <- asin(sin(angle) / index)
    attenuation <- exp(-kl / cos(theta))
    # DeST uses normal Fresnel reflection below 30 degrees, while retaining
    # the refracted angle in attenuation. Do not replace this with EP's fit.
    reflection <- if (abs(angle) < pi / 6) {
        ((index[-n_medium] - index[-1L]) / (index[-n_medium] + index[-1L]))^2
    } else {
        difference <- theta[-n_medium] - theta[-1L]
        total <- theta[-n_medium] + theta[-1L]
        .5 *
            ((sin(difference) / sin(total))^2 +
                (tan(difference) / tan(total))^2)
    }
    effective <- numeric(n_medium)
    transmission <- numeric(n_iface)
    # Multiple reflections require a backward recurrence over all interfaces.
    for (i in rev(seq_len(n_iface))) {
        tail <- attenuation[i + 1L]^2 * effective[i + 1L]
        transmission[i] <- (1 - reflection[i]) / (1 - reflection[i] * tail)
        effective[i] <- 1 - (1 - tail) * transmission[i]
    }
    c(tau = prod(transmission * attenuation[-1L]), rho = effective[1L])
}

# Package-private memoization cache for pure (layer_num, SC) -> optics solves.
.window_optics_cache <- new.env(parent = emptyenv())

# Reconstruct the positive-TYPE single- or two-layer optical subroutine
# recovered from the native binary. These are effective solar properties, not a
# SYS_WINDOW stack.
window__layer_optics <- function(sc, layer_num) {
    layer_num <- as.integer(layer_num)
    cacheable <- is.numeric(sc) &&
        length(sc) == 1L &&
        is.finite(sc) &&
        length(layer_num) == 1L &&
        layer_num %in% c(1L, 2L)
    if (cacheable) {
        key <- sprintf("N%d|%.17g", layer_num, sc)
        if (exists(key, envir = .window_optics_cache, inherits = FALSE)) {
            return(get(key, envir = .window_optics_cache, inherits = FALSE))
        }
    }
    solve <- function(parameter, angle = 0) {
        window__layer_angle(parameter, layer_num, angle)
    }
    # Match the native search bounds, initial trials and stopping rule. A target
    # above achievable transmission is retained as a bounded-fit diagnostic.
    target <- EP_WINDOW_OPTICS$sc_to_shgc * sc
    low <- 1.526
    high <- 20
    left <- 8.58244006874
    right <- 12.943559931260001
    error_left <- abs(solve(left)[[1L]] - target)
    error_right <- abs(solve(right)[[1L]] - target)
    for (iteration in seq_len(100L)) {
        if (abs(left - right) <= .001) {
            break
        }
        if (error_right > error_left) {
            high <- right
            right <- left
            error_right <- error_left
            left <- low + (high - low) * .38196601
            error_left <- abs(solve(left)[[1L]] - target)
        } else {
            low <- left
            left <- right
            error_left <- error_right
            right <- low + (high - low) * .61803399
            error_right <- abs(solve(right)[[1L]] - target)
        }
    }
    parameter <- (left + right) / 2
    normal <- solve(parameter)
    diffuse <- solve(parameter, pi / 3)
    out <- c(
        tau = unname(normal[1L]),
        rho = unname(normal[2L]),
        diffuse_tau = unname(diffuse[1L]),
        diffuse_alpha = 1 - sum(diffuse),
        parameter = parameter,
        nominal_tau = target
    )
    if (cacheable && length(.window_optics_cache) < 1024L) {
        assign(key, out, envir = .window_optics_cache)
    }
    out
}

# Source angle tables use the maintained Table:Lookup schema introduced in 9.2.
# Only an actually emitted detailed N1/N2 window raises the generation baseline;
# unused catalogue types and explicit aggregate fallbacks do not require it.
window__angle_generation_version <- function(dest, target) {
    if (!"WINDOW" %in% db_list_tables(dest)) {
        return(NULL)
    }
    windows <- window__type_performance(dest)
    if (!any(windows$DETAILED_EQUIVALENT)) {
        return(NULL)
    }
    minimum <- numeric_version(EP_VERSIONS$window_angle_min)
    if (numeric_version(as.character(target)) < minimum) {
        abort(
            paste(
                "SC-derived positive-TYPE N1/N2 angle optics require EnergyPlus",
                "9.2.0 or newer for Table:Lookup; normal-only fallback would",
                "discard verified source angular inputs."
            ),
            class = "destep_unsupported_window_angle_target"
        )
    }
    minimum
}

# Build 91-angle grey equivalent long-table records at two wavelengths for one
# or more distinct (layer_num, SC) pairs, expanding via conv__load() only when
# compile = TRUE.
# EnergyPlus table ordering makes the last dimension vary fastest, so every
# angle repeats at .1 and 4 um. The source is not spectral: the wavelength
# copies and reciprocal back curve are declared approximations, independent of
# native fixed-60-degree diffuse.
window__angle_objects <- function(ep, name, sc, layer_num, compile = TRUE) {
    checkmate::assert_flag(compile)
    n_sc <- length(sc)
    if (n_sc == 0L) {
        return(list(output = NULL, names = character()))
    }
    if (length(layer_num) != n_sc) {
        abort("`layer_num` must match the length of `sc`.")
    }
    angles_rad <- (0:90) * pi / 180
    angle_str <- as.character(0:90)
    wave_str <- c("0.1", "4")

    # Each distinct (layer_num, SC) emits 6 objects:
    #   1: Table:IndependentVariable (Angle, 101 fields)
    #   2: Table:IndependentVariable (Grey Wavelength, 12 fields)
    #   3: Table:IndependentVariableList (Axes, 3 fields)
    #   4: Table:Lookup (Tau, 192 fields)
    #   5: Table:Lookup (Front Rho, 192 fields)
    #   6: Table:Lookup (Back Rho, 192 fields)
    # Total = 692 fields per unique (layer_num, SC).
    obj_classes <- rep(
        c(
            "Table:IndependentVariable",
            "Table:IndependentVariable",
            "Table:IndependentVariableList",
            "Table:Lookup",
            "Table:Lookup",
            "Table:Lookup"
        ),
        times = n_sc
    )
    field_counts <- rep(c(101L, 12L, 3L, 192L, 192L, 192L), times = n_sc)
    n_obj <- 6L * n_sc
    obj_names <- character(n_obj)
    values_chunks <- vector("list", n_sc)
    lookup_names <- matrix(character(3L * n_sc), nrow = n_sc, ncol = 3L)

    for (k in seq_len(n_sc)) {
        ln <- as.integer(layer_num[[k]])
        optics <- window__layer_optics(sc[[k]], ln)
        curve <- vapply(
            angles_rad,
            function(angle) {
                window__layer_angle(optics[["parameter"]], ln, angle)
            },
            numeric(2L)
        )
        if (
            any(!is.finite(curve)) ||
                any(curve < 0) ||
                any(curve > 1) ||
                any(colSums(curve) > 1 + 1e-12)
        ) {
            abort(
                sprintf(
                    "Recovered N%d angle optics violate the optical energy budget.",
                    ln
                )
            )
        }

        stem <- name[[k]]
        angle_nm <- paste0(stem, " Angle")
        wave_nm <- paste0(stem, " Grey Wavelength")
        axes_nm <- paste0(stem, " Axes")
        tbl_nms <- paste0(stem, c(" Tau", " Front Rho", " Back Rho"))
        lookup_names[k, ] <- tbl_nms

        base_obj <- 6L * (k - 1L)
        obj_names[base_obj + 1:6] <- c(angle_nm, wave_nm, axes_nm, tbl_nms)

        tau_str <- sprintf("%.17g", rep(curve[1L, ], each = 2L))
        rho_str <- sprintf("%.17g", rep(curve[2L, ], each = 2L))

        # Older maintained engines validate this metadata using output unit
        # names and reject Angle despite accepting it in the IDD. WindowManager
        # supplies degrees directly; no unit conversion occurs in CurveManager,
        # so Dimensionless retains 0:90 degrees.
        values_chunks[[k]] <- c(
            # Table:IndependentVariable (incidence angle axis, 0..90 deg)
            c(
                # 1: Name
                angle_nm,
                # 2: Interpolation Method
                "Linear",
                # 3: Extrapolation Method
                "Constant",
                # 4: Minimum Value
                "0",
                # 5: Maximum Value
                "90",
                # 6: Normalization Reference Value
                "",
                # 7: Unit Type
                "Dimensionless",
                # 8: External File Name
                "",
                # 9: External File Column Number
                "",
                # 10: External File Starting Row Number
                "",
                # 11..101: Value 1..91
                angle_str
            ),
            # Table:IndependentVariable (grey wavelength axis, 0.1..4 um)
            c(
                # 1: Name
                wave_nm,
                # 2: Interpolation Method
                "Linear",
                # 3: Extrapolation Method
                "Constant",
                # 4: Minimum Value
                "0.1",
                # 5: Maximum Value
                "4",
                # 6: Normalization Reference Value
                "",
                # 7: Unit Type
                "Dimensionless",
                # 8: External File Name
                "",
                # 9: External File Column Number
                "",
                # 10: External File Starting Row Number
                "",
                # 11..12: Value 1..2
                wave_str
            ),
            # Table:IndependentVariableList
            c(
                # 1: Name
                axes_nm,
                # 2: Independent Variable 1 Name
                angle_nm,
                # 3: Independent Variable 2 Name
                wave_nm
            ),
            # Table:Lookup (Transmittance)
            c(
                # 1: Name
                tbl_nms[[1L]],
                # 2: Independent Variable List Name
                axes_nm,
                # 3: Normalization Method
                "None",
                # 4: Normalization Divisor
                "1",
                # 5: Minimum Output
                "0",
                # 6: Maximum Output
                "1",
                # 7: Output Unit Type
                "Dimensionless",
                # 8: External File Name
                "",
                # 9: External File Column Number
                "",
                # 10: External File Starting Row Number
                "",
                # 11..192: Output Value 1..182
                tau_str
            ),
            # Table:Lookup (Front Reflectance)
            c(
                # 1: Name
                tbl_nms[[2L]],
                # 2: Independent Variable List Name
                axes_nm,
                # 3: Normalization Method
                "None",
                # 4: Normalization Divisor
                "1",
                # 5: Minimum Output
                "0",
                # 6: Maximum Output
                "1",
                # 7: Output Unit Type
                "Dimensionless",
                # 8: External File Name
                "",
                # 9: External File Column Number
                "",
                # 10: External File Starting Row Number
                "",
                # 11..192: Output Value 1..182
                rho_str
            ),
            # Table:Lookup (Back Reflectance)
            c(
                # 1: Name
                tbl_nms[[3L]],
                # 2: Independent Variable List Name
                axes_nm,
                # 3: Normalization Method
                "None",
                # 4: Normalization Divisor
                "1",
                # 5: Minimum Output
                "0",
                # 6: Maximum Output
                "1",
                # 7: Output Unit Type
                "Dimensionless",
                # 8: External File Name
                "",
                # 9: External File Column Number
                "",
                # 10: External File Starting Row Number
                "",
                # 11..192: Output Value 1..182
                rho_str
            )
        )
    }

    records <- data.table::data.table(
        id = rep.int(seq_len(n_obj), field_counts),
        class = rep.int(obj_classes, field_counts),
        name = rep.int(obj_names, field_counts),
        index = sequence(field_counts),
        value = unlist(values_chunks, use.names = FALSE)
    )
    output <- if (compile) conv__load(ep, records) else records
    list(
        output = output,
        names = if (n_sc == 1L) lookup_names[1L, ] else lookup_names
    )
}

# Resolve the aggregate thermal and optical properties of every DeST window.
# The returned table is shared by construction and fenestration conversion so
# both paths apply exactly the same validity checks.
window__type_performance <- function(dest) {
    data.table::copy(conv__cache_get(
        dest,
        "window_type_performance",
        function() {
            window_fields <- db_list_fields(dest, "WINDOW")
            has_row_k <- "K" %in% window_fields
            has_face_blackness <- all(c("SIDE1", "SIDE2") %in% window_fields) &&
                db_has_schema(
                    dest,
                    list(SURFACE = c("SURFACE_ID", "BLACKNESS"))
                )
            # Load optional row-K and face-emissivity columns in one WINDOW
            # query so effective performance and diagnostics never re-query
            # WINDOW or SURFACE during the same conversion.
            window_sql <- paste0(
                "SELECT W.ID AS WINDOW_ID, W.TYPE AS TYPE_ID, ",
                "W.WINDOW_CONSTRUCTION AS DETAILED_CONSTRUCTION_ID",
                if (has_row_k) ", W.K AS ROW_K" else "",
                if (has_face_blackness) {
                    ", S1.BLACKNESS AS SIDE1_BLACKNESS, S2.BLACKNESS AS SIDE2_BLACKNESS"
                } else {
                    ""
                },
                " FROM WINDOW W",
                if (has_face_blackness) {
                    paste0(
                        " LEFT JOIN SURFACE S1 ON W.SIDE1 = S1.SURFACE_ID",
                        " LEFT JOIN SURFACE S2 ON W.SIDE2 = S2.SURFACE_ID"
                    )
                } else {
                    ""
                }
            )
            window <- DBI::dbGetQuery(dest, window_sql)
            data.table::setDT(window)
            if (nrow(window) == 0L) {
                # Preserve a stable schema so models without windows can pass through
                # the same downstream construction code without special-case branches.
                empty_cols <- list(
                    TYPE_NAME = character(),
                    K = double(),
                    SC = double(),
                    LIGHT_TRANS_RATIO = double(),
                    SOURCE_LIGHT_TRANS_RATIO = double(),
                    TYPE_RECORD_FOUND = logical(),
                    SHGC = double(),
                    TYPE_DATA_VALID = logical(),
                    SIMPLE_GLAZING_NAME = character(),
                    TYPE_CONSTRUCTION_NAME = character(),
                    FALLBACK_REASON = character()
                )
                for (col in names(empty_cols)) {
                    data.table::set(window, NULL, col, empty_cols[[col]])
                }
                return(window__effective_performance(
                    window,
                    preloaded = list(
                        row_k = has_row_k,
                        face_blackness = has_face_blackness,
                        type_extra = FALSE
                    )
                ))
            }

            # A zero construction reference means DeST expects the matching default.
            # Resolve it here because invalid type records must fall back to the same
            # detailed construction that the original window would have used.
            if (
                db_has_schema(
                    dest,
                    list(
                        DEFAULT_SETTING = c(
                            "TABLE_NAME",
                            "FIELD_NAME",
                            "TYPE",
                            "LONG"
                        )
                    )
                )
            ) {
                default <- DBI::dbGetQuery(
                    dest,
                    sprintf(
                        "SELECT DISTINCT LONG
                         FROM DEFAULT_SETTING
                         WHERE %s
                           AND LONG IS NOT NULL",
                        sql__default_setting_on(
                            "WINDOW",
                            "WINDOW_CONSTRUCTION",
                            alias = NULL
                        )
                    )
                )$LONG
                if (length(default) > 1L) {
                    stop(
                        "Multiple default DeST window constructions were found."
                    )
                }
                if (length(default) == 1L) {
                    zero_rows <- collapse::whichv(
                        window$DETAILED_CONSTRUCTION_ID,
                        0L
                    )
                    if (length(zero_rows) > 0L) {
                        data.table::set(
                            window,
                            zero_rows,
                            "DETAILED_CONSTRUCTION_ID",
                            default[[1L]]
                        )
                    }
                }
            }

            # The verified positive TYPE N2 consumers use SC rather than the stored
            # visible fields. Their absence must not make an otherwise complete type
            # disappear; unsupported branches retain their explicit VT approximation.
            required <- c("ID", "NAME", "K", "SC")
            has_type_data <- db_has_schema(
                dest,
                list(WINDOW_TYPE_DATA = required)
            )
            if (has_type_data) {
                type_fields <- db_list_fields(dest, "WINDOW_TYPE_DATA")
                optional_cols <- c(
                    "LIGHT_TRANS_RATIO",
                    "LAYER_NUM",
                    "LIGHT_REFLECT_RATIO"
                )
                optional_sql <- vapply(
                    optional_cols,
                    function(col) {
                        if (col %in% type_fields) {
                            col
                        } else {
                            paste0("NULL AS ", col)
                        }
                    },
                    character(1L)
                )
                type <- DBI::dbGetQuery(
                    dest,
                    paste0(
                        "SELECT ID AS TYPE_ID, NAME AS TYPE_NAME, K, SC, ",
                        paste(optional_sql, collapse = ", "),
                        " FROM WINDOW_TYPE_DATA"
                    )
                )
                data.table::setDT(type)
                if (collapse::any_duplicated(type$TYPE_ID)) {
                    dup_ids <- collapse::funique(
                        type$TYPE_ID[collapse::fduplicated(
                            type$TYPE_ID,
                            all = TRUE
                        )]
                    )
                    stop(
                        sprintf(
                            "Duplicate WINDOW_TYPE_DATA.ID reference(s): %s.",
                            paste(dup_ids, collapse = ", ")
                        ),
                        call. = FALSE
                    )
                }
                type_match <- collapse::fmatch(window$TYPE_ID, type$TYPE_ID)
                data.table::set(
                    window,
                    NULL,
                    "TYPE_NAME",
                    type$TYPE_NAME[type_match]
                )
                data.table::set(window, NULL, "K", type$K[type_match])
                data.table::set(window, NULL, "SC", type$SC[type_match])
                data.table::set(
                    window,
                    NULL,
                    "LIGHT_TRANS_RATIO",
                    type$LIGHT_TRANS_RATIO[type_match]
                )
                data.table::set(
                    window,
                    NULL,
                    "LAYER_NUM",
                    as.double(type$LAYER_NUM[type_match])
                )
                data.table::set(
                    window,
                    NULL,
                    "LIGHT_REFLECT_RATIO",
                    as.double(type$LIGHT_REFLECT_RATIO[type_match])
                )
                data.table::set(
                    window,
                    NULL,
                    "TYPE_RECORD_FOUND",
                    !is.na(type_match)
                )
            } else {
                data.table::set(window, NULL, "TYPE_NAME", NA_character_)
                data.table::set(window, NULL, "K", NA_real_)
                data.table::set(window, NULL, "SC", NA_real_)
                data.table::set(window, NULL, "LIGHT_TRANS_RATIO", NA_real_)
                data.table::set(window, NULL, "LAYER_NUM", NA_real_)
                data.table::set(window, NULL, "LIGHT_REFLECT_RATIO", NA_real_)
                data.table::set(window, NULL, "TYPE_RECORD_FOUND", FALSE)
            }

            # SQLite/Access drivers can expose numeric columns using different R
            # storage modes, so normalize them before applying physical bounds.
            for (column in c("K", "SC", "LIGHT_TRANS_RATIO")) {
                data.table::set(
                    window,
                    NULL,
                    column,
                    as.double(window[[column]])
                )
            }
            # Keep the original placeholder, including invalid or absent values, before
            # sanitizing the legacy fallback VT. Effective SC-derived VT is separate.
            data.table::set(
                window,
                NULL,
                "SOURCE_LIGHT_TRANS_RATIO",
                window$LIGHT_TRANS_RATIO
            )
            shgc <- EP_WINDOW_OPTICS$sc_to_shgc * window$SC
            data.table::set(window, NULL, "SHGC", shgc)
            # Native bshell enforces K in [1e-6, 6.33456] for positive-TYPE N1.
            n1_selected <- !is.na(window$TYPE_ID) &
                window$TYPE_ID > 0 &
                is.finite(window$LAYER_NUM) &
                window$LAYER_NUM == 1
            k_valid <- is.finite(window$K) &
                data.table::fifelse(
                    n1_selected,
                    window$K >= 1e-6 & window$K <= 6.33456,
                    window$K > 0.0
                )
            data.table::set(
                window,
                NULL,
                "TYPE_DATA_VALID",
                k_valid &
                    is.finite(shgc) &
                    shgc > 0.0 &
                    shgc <= 1.0
            )
            bad_vt <- which(
                !is.finite(window$LIGHT_TRANS_RATIO) |
                    window$LIGHT_TRANS_RATIO <= 0.0 |
                    window$LIGHT_TRANS_RATIO > 1.0
            )
            if (length(bad_vt) > 0L) {
                data.table::set(window, bad_vt, "LIGHT_TRANS_RATIO", NA_real_)
            }

            # EnergyPlus object names are derived from the stable, normalized DeST
            # type name. The suffixes also keep them distinct from SYS_WINDOW objects.
            missing_name <- which(
                is.na(window$TYPE_NAME) | !nzchar(window$TYPE_NAME)
            )
            if (length(missing_name) > 0L) {
                data.table::set(
                    window,
                    missing_name,
                    "TYPE_NAME",
                    sprintf("Window Type Data %s", window$TYPE_ID[missing_name])
                )
            }
            data.table::set(
                window,
                NULL,
                "SIMPLE_GLAZING_NAME",
                sprintf("%s Simple Glazing", window$TYPE_NAME)
            )
            data.table::set(
                window,
                NULL,
                "TYPE_CONSTRUCTION_NAME",
                sprintf("%s Simple Glazing Construction", window$TYPE_NAME)
            )
            if (!has_type_data) {
                data.table::set(
                    window,
                    NULL,
                    "FALLBACK_REASON",
                    "missing WINDOW_TYPE_DATA table or required fields"
                )
            } else {
                data.table::set(
                    window,
                    NULL,
                    "FALLBACK_REASON",
                    data.table::fcase(
                        !window$TYPE_RECORD_FOUND                                     ,
                        "missing WINDOW_TYPE_DATA record"                             ,
                        n1_selected & !k_valid                                        ,
                        "invalid K value (single-layer K must be in [1e-6, 6.33456])" ,
                        !k_valid                                                      ,
                        "invalid K value"                                             ,
                        !is.finite(shgc) | shgc <= 0.0 | shgc > 1.0                   ,
                        "invalid SC value"                                            ,
                        default = NA_character_
                    )
                )
            }
            # A missing or invalid active type cannot be repaired with an unverified
            # SYS_WINDOW stack. Report the source window and type before object creation.
            invalid <- collapse::ss(
                window,
                collapse::whichv(window$TYPE_DATA_VALID, FALSE)
            )
            if (nrow(invalid)) {
                stop(
                    sprintf(
                        "Cannot convert DeST window type input: %s.",
                        paste(
                            sprintf(
                                "WINDOW.ID=%s TYPE=%s (%s)",
                                invalid$WINDOW_ID,
                                invalid$TYPE_ID,
                                invalid$FALLBACK_REASON
                            ),
                            collapse = "; "
                        )
                    ),
                    call. = FALSE
                )
            }
            window__effective_performance(
                window,
                preloaded = list(
                    row_k = has_row_k,
                    face_blackness = has_face_blackness,
                    type_extra = has_type_data
                )
            )
        }
    ))
}

# Resolve per-window effective properties from columns preloaded by
# window__type_performance(). Missing optional schema remains an explicit
# aggregate approximation; invalid saved K or N2 emissivity values abort.
window__effective_performance <- function(value, preloaded) {
    value <- data.table::copy(value)
    count <- nrow(value)
    has_preloaded_row_k <- isTRUE(preloaded$row_k)
    has_preloaded_type <- isTRUE(preloaded$type_extra)
    has_preloaded_face <- isTRUE(preloaded$face_blackness)

    if (has_preloaded_row_k) {
        data.table::set(value, NULL, "ROW_K", as.double(value$ROW_K))
        data.table::set(value, NULL, "SOURCE_ROW_K_PRESENT", rep(TRUE, count))
    } else {
        data.table::set(value, NULL, "ROW_K", rep(1, count))
        data.table::set(value, NULL, "SOURCE_ROW_K_PRESENT", rep(FALSE, count))
    }
    if (!has_preloaded_type) {
        data.table::set(value, NULL, "LAYER_NUM", rep(NA_real_, count))
        data.table::set(
            value,
            NULL,
            "LIGHT_REFLECT_RATIO",
            rep(NA_real_, count)
        )
    }
    if (has_preloaded_face) {
        data.table::set(
            value,
            NULL,
            "SIDE1_BLACKNESS",
            as.double(value$SIDE1_BLACKNESS)
        )
        data.table::set(
            value,
            NULL,
            "SIDE2_BLACKNESS",
            as.double(value$SIDE2_BLACKNESS)
        )
    } else {
        data.table::set(value, NULL, "SIDE1_BLACKNESS", rep(NA_real_, count))
        data.table::set(value, NULL, "SIDE2_BLACKNESS", rep(NA_real_, count))
    }

    if (count) {
        if (has_preloaded_row_k && collapse::any_duplicated(value$WINDOW_ID)) {
            abort(
                if (has_preloaded_face) {
                    "Ambiguous window face emissivity references."
                } else {
                    "Ambiguous WINDOW.ID while resolving window K."
                }
            )
        }
        invalid <- which(!is.finite(value$ROW_K) | value$ROW_K <= 0)
        if (length(invalid)) {
            abort(
                sprintf(
                    "Invalid WINDOW.K for WINDOW.ID=%s; expected finite positive factors.",
                    paste(value$WINDOW_ID[invalid], collapse = ",")
                ),
                class = "destep_invalid_window_factor"
            )
        }
        if (has_preloaded_face) {
            if (collapse::any_duplicated(value$WINDOW_ID)) {
                abort("Ambiguous window face emissivity references.")
            }
            native_supported_check <- is.finite(value$LAYER_NUM) &
                value$LAYER_NUM %in% c(1, 2) &
                value$TYPE_ID > 0
            invalid <- which(
                native_supported_check &
                    (!is.finite(value$SIDE1_BLACKNESS) |
                        value$SIDE1_BLACKNESS < 0 |
                        value$SIDE1_BLACKNESS > 1 |
                        !is.finite(value$SIDE2_BLACKNESS) |
                        value$SIDE2_BLACKNESS < 0 |
                        value$SIDE2_BLACKNESS > 1)
            )
            if (length(invalid)) {
                abort(
                    sprintf(
                        "Invalid or unresolved window BLACKNESS for WINDOW.ID=%s.",
                        paste(value$WINDOW_ID[invalid], collapse = ",")
                    ),
                    class = "destep_invalid_window_emissivity"
                )
            }
        }
    }
    native_n1 <- value$TYPE_ID > 0 &
        is.finite(value$LAYER_NUM) &
        value$LAYER_NUM == 1
    native_n2 <- value$TYPE_ID > 0 &
        is.finite(value$LAYER_NUM) &
        value$LAYER_NUM == 2
    native_supported <- native_n1 | native_n2
    # Saved visible tau/rho are not consumed by the verified positive N1/N2
    # thermal/solar/GUI daylighting paths. They are retained without imposing
    # a target optical budget on dormant source metadata.
    data.table::set(
        value,
        NULL,
        "SOURCE_LIGHT_REFLECT_RATIO",
        value$LIGHT_REFLECT_RATIO
    )
    data.table::set(
        value,
        NULL,
        "SOURCE_VISIBLE_USAGE",
        data.table::fcase(
            native_n1                                 ,
            "not_used_in_verified_positive_N1_branch" ,
            native_n2                                 ,
            "not_used_in_verified_positive_N2_branch" ,
            default = "unverified_native_visible_path"
        )
    )
    detailed <- native_supported &
        is.finite(value$SIDE1_BLACKNESS) &
        value$SIDE1_BLACKNESS > 0 &
        value$SIDE1_BLACKNESS <= 1 &
        is.finite(value$SIDE2_BLACKNESS) &
        value$SIDE2_BLACKNESS > 0 &
        value$SIDE2_BLACKNESS <= 1
    data.table::set(
        value,
        NULL,
        "REPRESENTATION",
        data.table::fcase(
            detailed & native_n1                                                      ,
            "EquivalentGlazing: SC-derived N1 source angle solar/grey-visible optics" ,
            detailed & native_n2                                                      ,
            "EquivalentGlazing: SC-derived N2 source angle solar/grey-visible optics" ,
            default = "SimpleGlazing: nominal SHGC = 0.87 * SC"
        )
    )
    data.table::set(value, NULL, "DETAILED_EQUIVALENT", detailed)
    # For recovered N1/N2 branches, G/A = row_K / max(1/type_U - film_r, 1e-6),
    # with native film constants 0.157864 (N1) and 0.157861 (N2).
    # This alters conductivity, never fenestration geometry or multiplier.
    # The same native resistance applies when missing target emissivity support
    # requires SimpleGlazing; target representation cannot choose source films.
    resistance <- data.table::fcase(
        native_n1                                       ,
        pmax(1 / value$K - .157864, 1e-6) / value$ROW_K ,
        native_n2                                       ,
        pmax(1 / value$K - .157861, 1e-6) / value$ROW_K ,
        default = (1 / value$K - EP_WINDOW_OPTICS$dest_film_r) / value$ROW_K
    )
    data.table::set(value, NULL, "GLASS_RESISTANCE", resistance)
    for (name in c(
        "NORMAL_SOLAR_TAU",
        "NORMAL_SOLAR_RHO",
        "NORMAL_VISIBLE_TAU",
        "NORMAL_VISIBLE_RHO",
        "NATIVE_DIFFUSE_TAU",
        "NATIVE_DIFFUSE_ALPHA"
    )) {
        data.table::set(value, NULL, name, rep(NA_real_, count))
    }
    # Map each unique supported (LAYER_NUM, SC) once via collapse::fmatch()
    # instead of scanning all window rows inside a per-type loop.
    sup_rows <- collapse::whichv(native_supported, TRUE)
    if (length(sup_rows) > 0L) {
        sup_keys <- sprintf(
            "N%d|%.17g",
            as.integer(value$LAYER_NUM[sup_rows]),
            value$SC[sup_rows]
        )
        unique_keys <- collapse::funique(sup_keys)
        first_idx <- collapse::fmatch(unique_keys, sup_keys)
        type_pos <- collapse::fmatch(sup_keys, unique_keys)
        optics_mat <- vapply(
            sup_rows[first_idx],
            function(row) {
                window__layer_optics(value$SC[[row]], value$LAYER_NUM[[row]])
            },
            numeric(6L)
        )
        # The GUI daylighting path shares the SC optical stack. Also use its
        # normal VT if thermal constraints retain SimpleGlazing for this N1/N2
        # type, so a dormant saved VT cannot gain new target meaning.
        tau_vec <- optics_mat[1L, type_pos]
        rho_vec <- optics_mat[2L, type_pos]
        data.table::set(value, sup_rows, "NORMAL_VISIBLE_TAU", tau_vec)
        data.table::set(value, sup_rows, "NORMAL_VISIBLE_RHO", rho_vec)
        data.table::set(value, sup_rows, "LIGHT_TRANS_RATIO", tau_vec)

        det_mask <- detailed[sup_rows]
        if (any(det_mask)) {
            det_rows <- sup_rows[det_mask]
            det_pos <- type_pos[det_mask]
            data.table::set(
                value,
                det_rows,
                "NORMAL_SOLAR_TAU",
                optics_mat[1L, det_pos]
            )
            data.table::set(
                value,
                det_rows,
                "NORMAL_SOLAR_RHO",
                optics_mat[2L, det_pos]
            )
            data.table::set(
                value,
                det_rows,
                "NATIVE_DIFFUSE_TAU",
                optics_mat[3L, det_pos]
            )
            data.table::set(
                value,
                det_rows,
                "NATIVE_DIFFUSE_ALPHA",
                optics_mat[4L, det_pos]
            )
        }
    }
    if (any(detailed)) {
        rows <- collapse::whichv(detailed, TRUE)
        # Share objects only when type, material-area factor and both ordered
        # emissivities agree; identical TYPE alone cannot merge different windows.
        signature <- sprintf(
            "%s|%.17g|%.17g|%.17g",
            value$TYPE_ID[rows],
            value$ROW_K[rows],
            value$SIDE1_BLACKNESS[rows],
            value$SIDE2_BLACKNESS[rows]
        )
        variant <- collapse::fmatch(
            signature,
            sort(collapse::funique(signature))
        )
        stem <- sprintf(
            "%s Equivalent Glazing %d",
            value$TYPE_NAME[rows],
            variant
        )
        data.table::set(value, rows, "SIMPLE_GLAZING_NAME", stem)
        data.table::set(
            value,
            rows,
            "TYPE_CONSTRUCTION_NAME",
            paste0(stem, " Construction")
        )
    }
    rows <- which(!detailed & value$ROW_K != 1)
    if (length(rows)) {
        for (column in c("SIMPLE_GLAZING_NAME", "TYPE_CONSTRUCTION_NAME")) {
            data.table::set(
                value,
                rows,
                column,
                sprintf(
                    "%s [row K=%.17g]",
                    value[[column]][rows],
                    value$ROW_K[rows]
                )
            )
        }
    }
    value
}

# Emit source-angle and reciprocal single-layer equivalent glass. Reverse objects
# swap the ordered IR emissivities; solar back reflection uses an explicit
# symmetric assumption. Ordinary EP glazing does not represent native glass C.
# Variants sharing the same SC share one deduplicated set of 91-point angular
# tables while retaining distinct WindowMaterial:Glazing objects for distinct
# conductivity or ordered emissivities.
window__equivalent_objects <- function(ep, windows, compile = TRUE) {
    checkmate::assert_flag(compile)
    n_win <- nrow(windows)
    if (!n_win) {
        return(NULL)
    }
    if (
        numeric_version(as.character(ep$version())) <
            numeric_version(EP_VERSIONS$window_angle_min)
    ) {
        abort(
            "SC-derived N1/N2 angle optics require EnergyPlus 9.2.0 or newer.",
            class = "destep_unsupported_window_angle_target"
        )
    }

    # Deduplicate 91-point angular optics tables by exact (layer_num, SC) so
    # variants with different row K or face emissivities share Table:Lookup
    # objects without colliding between N=1 and N=2 stacks of equal SC.
    sc_keys <- sprintf("N%d|%.17g", as.integer(windows$LAYER_NUM), windows$SC)
    unique_keys <- collapse::funique(sc_keys)
    first_idx <- collapse::fmatch(unique_keys, sc_keys)
    sc_group <- collapse::fmatch(sc_keys, unique_keys)
    optical <- window__angle_objects(
        ep,
        paste0(windows$SIMPLE_GLAZING_NAME[first_idx], " Source Optics"),
        windows$SC[first_idx],
        windows$LAYER_NUM[first_idx],
        compile = FALSE
    )
    table_names <- if (length(first_idx) == 1L) {
        matrix(optical$names, nrow = 1L, ncol = 3L)
    } else {
        optical$names
    }

    # Emit all normal and reciprocal WindowMaterial:Glazing objects together in
    # a single deferred spec pass while preserving exact pair order and comments.
    base_names <- windows$SIMPLE_GLAZING_NAME
    rev_names <- surface_property__reverse_construction_name(base_names)
    side1 <- windows$SIDE1_BLACKNESS
    side2 <- windows$SIDE2_BLACKNESS
    pair_idx <- rep.int(seq_len(n_win), rep.int(2L, n_win))
    sc_pair <- sc_group[pair_idx]
    glazing_names <- as.vector(rbind(base_names, rev_names))
    front_emiss <- as.vector(rbind(side1, side2))
    back_emiss <- as.vector(rbind(side2, side1))
    conductivity <- EP_WINDOW_OPTICS$equiv_thickness_m /
        windows$GLASS_RESISTANCE[pair_idx]

    comments <- vector("list", 2L * n_win)
    for (i in seq_len(n_win)) {
        glazing_comment <- c(
            sprintf(
                "Equivalent positive-TYPE N%d glass; not the SYS_WINDOW physical stack.",
                windows$LAYER_NUM[[i]]
            ),
            sprintf(
                "DeST TYPE=%s; row K=%.9g; glass R=%.12g m2 K/W; source side1/side2 BLACKNESS=%.9g/%.9g.",
                windows$TYPE_ID[[i]],
                windows$ROW_K[[i]],
                windows$GLASS_RESISTANCE[[i]],
                side1[[i]],
                side2[[i]]
            ),
            "Native 0-90 degree solar angle curves reconstructed from SC at 1-degree intervals; nominal 0.87*SC is the source index-search target, not an SHGC mapping.",
            sprintf(
                "Saved LIGHT_TRANS_RATIO=%.12g and LIGHT_REFLECT_RATIO=%.12g are not used in the verified positive TYPE N%d branch; retained as source metadata.",
                windows$SOURCE_LIGHT_TRANS_RATIO[[i]],
                windows$SOURCE_LIGHT_REFLECT_RATIO[[i]],
                windows$LAYER_NUM[[i]]
            ),
            "Visible reflectance uses the recovered stack as a declared grey equivalent; native daylighting room reflection uses separate area weights.",
            "Two-wavelength grey spectral equivalent; EP angular polynomial fit and hemispherical diffuse integration remain, rather than DeST fixed-60-degree diffuse values. Back reflectance assumed equal to front.",
            if (windows$LAYER_NUM[[i]] == 1L) {
                "Native N1 single center-node thermal/absorption boundary (inside LW and solar absorption attach directly to center node, bypassing inner 0.5*R_g) and glass heat capacity are not represented."
            } else {
                "Native solar absorption node placement and glass heat capacity are not represented."
            }
        )
        comments[[2L * i - 1L]] <- glazing_comment
        comments[[2L * i]] <- glazing_comment
    }

    glazing_records <- conv__spec_records(
        ep,
        "WindowMaterial:Glazing",
        list(
            name = glazing_names,
            optical_data_type = "SpectralAndAngle",
            thickness = EP_WINDOW_OPTICS$equiv_thickness_m,
            solar_transmittance_at_normal_incidence = windows$NORMAL_SOLAR_TAU[
                pair_idx
            ],
            front_side_solar_reflectance_at_normal_incidence = windows$NORMAL_SOLAR_RHO[
                pair_idx
            ],
            back_side_solar_reflectance_at_normal_incidence = windows$NORMAL_SOLAR_RHO[
                pair_idx
            ],
            visible_transmittance_at_normal_incidence = windows$NORMAL_VISIBLE_TAU[
                pair_idx
            ],
            front_side_visible_reflectance_at_normal_incidence = windows$NORMAL_VISIBLE_RHO[
                pair_idx
            ],
            back_side_visible_reflectance_at_normal_incidence = windows$NORMAL_VISIBLE_RHO[
                pair_idx
            ],
            infrared_transmittance_at_normal_incidence = 0,
            front_side_infrared_hemispherical_emissivity = front_emiss,
            back_side_infrared_hemispherical_emissivity = back_emiss,
            conductivity = conductivity,
            dirt_correction_factor_for_solar_and_visible_transmittance = 1,
            solar_diffusing = "No",
            window_glass_spectral_and_incident_angle_transmittance_data_set_table_name = table_names[
                sc_pair,
                1L
            ],
            window_glass_spectral_and_incident_angle_front_reflectance_data_set_table_name = table_names[
                sc_pair,
                2L
            ],
            window_glass_spectral_and_incident_angle_back_reflectance_data_set_table_name = table_names[
                sc_pair,
                3L
            ]
        ),
        comments = comments
    )

    record_list <- list(optical = optical$output, glazing = glazing_records)
    if (!compile) {
        return(record_list)
    }
    conv__compile_records(ep, record_list)
}

# Convert the DeST whole-window K value to an EnergyPlus simple-glazing U value
# with the same glass-to-glass thermal resistance. DeST removes nominal films
# of 1/8.7 + 1/23.3 m2 K/W; EnergyPlus uses U-dependent winter-film correlations
# (Engineering Reference, Simple Window Model, step 1). Copying K directly
# therefore changes material resistance even when actual surface films match.
window__simple_glazing_u_factor <- function(k, resistance = NULL) {
    # These are the correlations used by MaterialGlass in EnergyPlus, before
    # the separate user-supplied surface convection coefficients are applied.
    glass_resistance <- function(u) {
        inside <- data.table::fifelse(
            u < 5.85,
            1 / (0.359073 * log(u) + 6.949915),
            1 / (1.788041 * u - 2.886625)
        )
        1 / u - inside - 1 / (0.025342 * u + 29.163853)
    }
    target <- if (is.null(resistance)) {
        1 / k - EP_WINDOW_OPTICS$dest_film_r
    } else {
        resistance
    }
    # The winter-film fit changes branches at U=5.85 and is not globally
    # monotonic. Prefer the lower-U root; use the second branch only for the
    # small resistance interval below the first branch's minimum.
    lower <- 1e-6
    first_upper <- 5.85 - 1e-10
    second_lower <- 5.85
    second_upper <- 6.4
    valid <- is.finite(k) &
        k > 0 &
        is.finite(target) &
        target >= glass_resistance(second_lower) &
        target <= glass_resistance(lower)
    if (any(!valid)) {
        stop(
            sprintf(
                paste(
                    "DeST window K value(s) cannot preserve glass thermal",
                    "resistance in EnergyPlus SimpleGlazingSystem: %s.",
                    "Provide a supported detailed glazing construction."
                ),
                paste(k[!valid], collapse = ", ")
            ),
            call. = FALSE
        )
    }
    vapply(
        target,
        function(resistance) {
            interval <- if (resistance >= glass_resistance(first_upper)) {
                c(lower, first_upper)
            } else {
                c(second_lower, second_upper)
            }
            stats::uniroot(
                function(u) glass_resistance(u) - resistance,
                interval,
                tol = 1e-12
            )$root
        },
        numeric(1L),
        USE.NAMES = FALSE
    )
}

# Warn when SimpleGlazingSystem will be simulated by EnergyPlus releases that
# predate the angular-reflectance correction introduced in version 9.4.
window__warn_simple_glazing_version <- function(ep, glazing_count) {
    if (glazing_count == 0L) {
        return(invisible(NULL))
    }

    version <- numeric_version(as.character(ep$version()))
    if (
        version >= numeric_version("9.0.0") &&
            version < numeric_version("9.4.0")
    ) {
        warn(
            paste(
                "EnergyPlus 9.0-9.3 contain a known",
                "WindowMaterial:SimpleGlazingSystem angular-reflectance",
                "defect that was corrected in EnergyPlus 9.4.",
                "Transition the converted IDF to EnergyPlus 9.4 or later",
                "before using its simulation results."
            ),
            class = "destep_legacy_simple_glazing_defect"
        )
    }
    invisible(NULL)
}

# Build one construction per effective window property variant; ordered side
# emissivities and row K must not be discarded by deduplicating solely by TYPE.
window__type_objects <- function(window_type) {
    window_type <- data.table::copy(window_type)
    if (!"DETAILED_EQUIVALENT" %in% names(window_type)) {
        data.table::set(
            window_type,
            NULL,
            "DETAILED_EQUIVALENT",
            rep(FALSE, nrow(window_type))
        )
    }
    glazing <- unique(
        collapse::ss(
            window_type,
            collapse::whichv(window_type$TYPE_DATA_VALID, TRUE)
        ),
        by = "TYPE_CONSTRUCTION_NAME"
    )
    if (nrow(glazing) == 0L) {
        return(list(
            construction = data.table::data.table(),
            glazing = glazing
        ))
    }

    # Validate one thermal mapping per distinct source type before generating
    # objects, retaining the window IDs in errors from target U-factor bounds.
    target_u <- vapply(
        seq_len(nrow(glazing)),
        function(index) {
            if (glazing$DETAILED_EQUIVALENT[[index]]) {
                return(NA_real_)
            }
            tryCatch(
                window__simple_glazing_u_factor(
                    glazing$K[[index]],
                    if ("GLASS_RESISTANCE" %in% names(glazing)) {
                        glazing$GLASS_RESISTANCE[[index]]
                    }
                ),
                error = function(condition) {
                    type_id <- glazing$TYPE_ID[[index]]
                    stop(
                        sprintf(
                            "WINDOW_TYPE_DATA.ID=%s (WINDOW.ID=%s): %s",
                            type_id,
                            paste(
                                window_type$WINDOW_ID[collapse::whichv(
                                    window_type$TYPE_ID,
                                    type_id
                                )],
                                collapse = ","
                            ),
                            conditionMessage(condition)
                        ),
                        call. = FALSE
                    )
                }
            )
        },
        numeric(1L)
    )
    data.table::set(glazing, NULL, "TARGET_U_FACTOR", target_u)

    assert_unique_name(
        glazing$TYPE_CONSTRUCTION_NAME,
        "window type construction"
    )
    assert_unique_name(
        glazing$SIMPLE_GLAZING_NAME,
        "simple glazing material"
    )
    normal <- data.table::data.table(
        ID = glazing$TYPE_ID,
        KIND = -3L,
        name = glazing$TYPE_CONSTRUCTION_NAME,
        value = Map(
            c,
            glazing$TYPE_CONSTRUCTION_NAME,
            glazing$SIMPLE_GLAZING_NAME
        )
    )
    # Reciprocal detailed windows need a material with swapped emissivities;
    # the aggregate simple model remains direction-independent.
    reverse_material <- surface_property__reverse_construction_name(
        glazing$SIMPLE_GLAZING_NAME,
        glazing$DETAILED_EQUIVALENT
    )
    reverse_name <- surface_property__reverse_construction_name(
        glazing$TYPE_CONSTRUCTION_NAME
    )
    reverse <- data.table::data.table(
        ID = glazing$TYPE_ID,
        KIND = -3L,
        name = reverse_name,
        value = Map(c, reverse_name, reverse_material)
    )

    list(
        construction = data.table::rbindlist(list(normal, reverse)),
        glazing = glazing
    )
}

# Preserve the physical window-face inputs that SimpleGlazing cannot express,
# alongside the aggregate K/SC values preloaded by window__type_performance().
window__diagnostics <- function(window_type) {
    if (nrow(window_type) == 0L) {
        return(data.table::data.table())
    }
    if (
        !all(
            c("SIDE1_BLACKNESS", "SIDE2_BLACKNESS") %in% names(window_type)
        ) ||
            collapse::any_duplicated(window_type$WINDOW_ID)
    ) {
        stop(
            "Could not resolve one source face pair per WINDOW.ID.",
            call. = FALSE
        )
    }
    side1_blackness <- as.double(window_type$SIDE1_BLACKNESS)
    side2_blackness <- as.double(window_type$SIDE2_BLACKNESS)
    output <- data.table::data.table(
        WINDOW_ID = window_type$WINDOW_ID,
        TYPE_ID = window_type$TYPE_ID,
        TYPE_NAME = window_type$TYPE_NAME,
        SIMPLE_GLAZING_NAME = window_type$SIMPLE_GLAZING_NAME,
        K = window_type$K,
        SC = window_type$SC,
        NOMINAL_SHGC = window_type$SHGC,
        SIDE1_BLACKNESS = side1_blackness,
        SIDE2_BLACKNESS = side2_blackness,
        REPRESENTATION = window_type$REPRESENTATION,
        UNREPRESENTED = data.table::fcase(
            window_type$DETAILED_EQUIVALENT & window_type$LAYER_NUM == 1                                                                                                                                ,
            "physical panes; angular interpolation; grey spectra; diffuse integration; center-node LW/solar placement; glass heat capacity; asymmetric back optics; native daylighting room reflection" ,
            window_type$DETAILED_EQUIVALENT                                                                                                                                                             ,
            "physical panes; angular interpolation; grey spectra; diffuse integration; absorption location; glass heat capacity; asymmetric back optics; native daylighting room reflection"            ,
            default = "physical panes; angular/diffuse optics; absorption location; glass heat capacity; two face BLACKNESS values"
        )
    )
    for (name in c(
        "ROW_K",
        "SOURCE_ROW_K_PRESENT",
        "LAYER_NUM",
        "DETAILED_EQUIVALENT",
        "GLASS_RESISTANCE",
        "NORMAL_SOLAR_TAU",
        "NORMAL_SOLAR_RHO",
        "SOURCE_LIGHT_TRANS_RATIO",
        "SOURCE_LIGHT_REFLECT_RATIO",
        "SOURCE_VISIBLE_USAGE",
        "NORMAL_VISIBLE_TAU",
        "NORMAL_VISIBLE_RHO",
        "NATIVE_DIFFUSE_TAU",
        "NATIVE_DIFFUSE_ALPHA",
        "TYPE_CONSTRUCTION_NAME"
    )) {
        data.table::set(output, NULL, name, window_type[[name]])
    }
    output
}

# Build per-object IDF comments for emitted WindowMaterial:SimpleGlazingSystem
# objects so the chosen equivalence and unrepresented face emissivities persist
# inside the saved IDF rather than only in R attributes.
window__glazing_comments <- function(simple_glazing, windows) {
    if (nrow(simple_glazing) == 0L) {
        return(list())
    }
    by_type <- if (nrow(windows) > 0L) {
        g <- collapse::GRP(
            windows,
            c("TYPE_ID", "SIMPLE_GLAZING_NAME", "K", "SC", "NOMINAL_SHGC"),
            sort = FALSE
        )
        rows <- collapse::gsplit(seq_len(nrow(windows)), g)
        win_id <- windows$WINDOW_ID
        s1 <- windows$SIDE1_BLACKNESS
        s2 <- windows$SIDE2_BLACKNESS
        out <- collapse::qDT(g$groups)
        data.table::set(
            out,
            NULL,
            "WINDOW_IDS",
            vapply(
                rows,
                function(idx) paste(win_id[idx], collapse = ","),
                character(1L)
            )
        )
        data.table::set(
            out,
            NULL,
            "SOURCE_BLACKNESS",
            vapply(
                rows,
                function(idx) {
                    paste(
                        sprintf("%s:%s/%s", win_id[idx], s1[idx], s2[idx]),
                        collapse = "; "
                    )
                },
                character(1L)
            )
        )
        out
    } else {
        data.table::data.table()
    }

    type_index <- collapse::fmatch(
        simple_glazing$SIMPLE_GLAZING_NAME,
        by_type$SIMPLE_GLAZING_NAME
    )
    if (anyNA(type_index)) {
        stop(
            "SimpleGlazing object cannot be matched to a source window type."
        )
    }
    bt_type_id <- by_type$TYPE_ID
    bt_win_ids <- by_type$WINDOW_IDS
    bt_k <- by_type$K
    bt_sc <- by_type$SC
    bt_shgc <- by_type$NOMINAL_SHGC
    bt_black <- by_type$SOURCE_BLACKNESS
    lapply(type_index, function(index) {
        c(
            sprintf(
                "DeST WINDOW_TYPE_DATA.ID=%s; WINDOW.ID=%s; K=%.9g W/(m2 K); SC=%.9g; nominal SHGC=%.9g.",
                bt_type_id[[index]],
                bt_win_ids[[index]],
                bt_k[[index]],
                bt_sc[[index]],
                bt_shgc[[index]]
            ),
            "Equivalent glazing from active WINDOW.TYPE -> WINDOW_TYPE_DATA K/SC.",
            "Positive TYPE N1 glass resistance is max(1/type_U - .157864, 1e-6)/row_K; N2 is max(1/type_U - .157861, 1e-6)/row_K; other branches use (1/type_U - 1/8.7 - 1/23.3)/row_K.",
            "SHGC = 0.87 * SC is an assumed aggregate mapping; it is not verified native solar transmittance.",
            "Physical panes, angular/diffuse response and absorption location are not recovered from K/SC.",
            "Verified positive TYPE N1/N2 use SC-derived visible transmittance even when SimpleGlazing remains necessary; other native visible branches are unverified.",
            paste0(
                "Source WINDOW face BLACKNESS (WINDOW.ID:side1/side2) = ",
                bt_black[[index]],
                "; neither value is expressed by SimpleGlazing."
            )
        )
    })
}

# Warn when converted windows rely on equivalent or SimpleGlazing target
# representations whose diffuse integration, absorption placement and glass
# heat capacity remain documented approximations.
window__warn_approximate <- function(windows) {
    if (is.null(windows) || nrow(windows) == 0L) {
        return(invisible(FALSE))
    }
    warn(
        paste(
            "DeST windows use SC-derived source angle tables where supported,",
            "and nominal SimpleGlazing K/SC approximation otherwise.",
            "Grey symmetric visible reflection does not reproduce native daylighting room reflection.",
            "One-degree angular interpolation, grey spectra and EnergyPlus diffuse integration are approximations.",
            "Native absorption node placement and glass heat capacity are not reproduced.",
            "See destep_audit(idf)$windows and IDF glazing comments."
        ),
        class = "destep_approximate_windows",
        windows = data.table::copy(windows)
    )
    invisible(TRUE)
}

# Convert all active DeST window types into EnergyPlus glazing material objects
# (SimpleGlazingSystem or EquivalentGlazing + source-angle Lookup tables),
# reciprocal construction definitions, per-window diagnostics, and IDF comments.
window__convert_constructions <- function(dest, ep, compile = TRUE) {
    checkmate::assert_flag(compile)
    if (!"WINDOW" %in% db_list_tables(dest)) {
        empty <- data.table::data.table()
        return(list(
            glazing = NULL,
            construction = empty,
            simple_glazing = empty,
            effective_glazing = empty,
            diagnostics = empty,
            comments = list()
        ))
    }

    window_type <- window__type_performance(dest)
    type_objects <- window__type_objects(window_type)
    glazing <- type_objects$glazing
    simple_glazing <- glazing[!glazing$DETAILED_EQUIVALENT]
    effective_glazing <- glazing[glazing$DETAILED_EQUIVALENT]

    window__warn_simple_glazing_version(ep, nrow(simple_glazing))
    diagnostics <- window__diagnostics(window_type)
    comments <- window__glazing_comments(simple_glazing, diagnostics)

    # WINDOW_TYPE_DATA describes whole-window performance rather than
    # individual panes. Emit one equivalent simple glazing system per type.
    simple_glazing_records <- if (nrow(simple_glazing) > 0L) {
        if (nrow(simple_glazing) != length(comments)) {
            stop(
                "SimpleGlazing object count differs from source window types."
            )
        }
        sg_vt <- simple_glazing$LIGHT_TRANS_RATIO
        has_vt <- collapse::whichNA(sg_vt, invert = TRUE)
        no_vt <- collapse::whichNA(sg_vt)
        build_sg_batch <- function(pos, include_vt) {
            fields <- list(
                name = simple_glazing$SIMPLE_GLAZING_NAME[pos],
                u_factor = simple_glazing$TARGET_U_FACTOR[pos],
                solar_heat_gain_coefficient = simple_glazing$SHGC[pos]
            )
            if (include_vt) {
                fields$visible_transmittance <- sg_vt[pos]
            }
            conv__spec_records(
                ep,
                "WindowMaterial:SimpleGlazingSystem",
                fields,
                comments = comments[pos]
            )
        }
        if (length(has_vt) > 0L && length(no_vt) > 0L) {
            order_idx <- c(has_vt, no_vt)
            out <- list(
                build_sg_batch(has_vt, TRUE),
                build_sg_batch(no_vt, FALSE)
            )
            comments <- comments[order_idx]
            out
        } else if (length(has_vt) > 0L) {
            build_sg_batch(has_vt, TRUE)
        } else {
            build_sg_batch(no_vt, FALSE)
        }
    }

    equivalent_records <- window__equivalent_objects(
        ep,
        effective_glazing,
        compile = FALSE
    )
    glazing_records <- list(
        simple_glazing = simple_glazing_records,
        equivalent = equivalent_records
    )
    glazing_output <- if (compile) {
        conv__compile_records(ep, glazing_records)
    } else {
        glazing_records
    }

    list(
        glazing = glazing_output,
        construction = type_objects$construction,
        simple_glazing = simple_glazing,
        effective_glazing = effective_glazing,
        diagnostics = diagnostics,
        comments = comments
    )
}
