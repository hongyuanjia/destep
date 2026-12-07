# Bottom-layer DeST schedule-store module.
# Depends only on utils.R, dest-constants.R, and dest-db.R so schedule decoding,
# per-conversion BLOB caching, name reservation, and RH reference-unit mapping
# sit cleanly below conv-control.R, conv-schedule.R, conv-room-relation.R, and
# conv-hvac*.R without introducing circular dependencies.

# Cache the lightweight SCHEDULE_YEAR metadata index (SCHEDULE_ID, NAME, and
# TYPE when present) once per active conversion so schedule name lookups and
# metadata checks avoid repeating SQLite scans of SCHEDULE_YEAR. Returns a
# read-only cached data.table snapshot; callers must NOT mutate it in place
# without calling data.table::copy() first.
schedule_store__index <- function(dest) {
    checkmate::assert_class(dest, "DBIConnection")
    conv__cache_get(dest, "schedule_store_index", function() {
        if (
            !"SCHEDULE_YEAR" %in% db_list_tables(dest) ||
                !db_has_fields(dest, "SCHEDULE_YEAR", c("SCHEDULE_ID", "NAME"))
        ) {
            return(data.table::data.table(
                SCHEDULE_ID = integer(),
                NAME = character(),
                TYPE = integer()
            ))
        }
        sql <- if (db_has_fields(dest, "SCHEDULE_YEAR", "TYPE")) {
            "SELECT SCHEDULE_ID, NAME, TYPE FROM SCHEDULE_YEAR ORDER BY SCHEDULE_ID"
        } else {
            "SELECT SCHEDULE_ID, NAME, NULL AS TYPE FROM SCHEDULE_YEAR ORDER BY SCHEDULE_ID"
        }
        out <- data.table::setDT(DBI::dbGetQuery(dest, sql))
        data.table::set(out, NULL, "TYPE", as.integer(out$TYPE))
        out
    })
}

# Decode one DeST SCHEDULE_YEAR binary BLOB of 8,760 little-endian IEEE doubles.
# Reject truncated or extra bytes rather than silently reading only a prefix.
schedule_store__decode <- function(blob, id = NULL) {
    label <- if (is.null(id) || !nzchar(as.character(id)[[1L]])) {
        "Schedule"
    } else {
        paste0("Schedule '", id, "'")
    }
    if (!is.raw(blob) || length(blob) != DEST_HOURS_PER_YEAR * 8L) {
        stop(
            label,
            " must contain exactly ",
            DEST_HOURS_PER_YEAR,
            " binary doubles.",
            call. = FALSE
        )
    }
    readBin(
        blob,
        what = "double",
        n = DEST_HOURS_PER_YEAR,
        size = 8L,
        endian = "little"
    )
}

# Load and decode SCHEDULE_YEAR hourly values for a vector of schedule IDs,
# caching decoded finite length-8,760 numeric vectors per active conversion.
# Returns a named list keyed by as.character(id) in unique first-appearance order.
schedule_store__read_values <- function(dest, ids, context = NULL) {
    if (length(ids) == 0L) {
        return(stats::setNames(list(), character()))
    }
    checkmate::assert_integerish(ids, any.missing = FALSE)
    unique_ids <- unique(as.integer(ids))
    keys <- as.character(unique_ids)

    cache <- conv__cache_get(
        dest,
        "schedule_store_decoded",
        function() new.env(parent = emptyenv())
    )
    missing_mask <- !vapply(
        keys,
        exists,
        logical(1L),
        envir = cache,
        inherits = FALSE
    )
    missing_ids <- unique_ids[missing_mask]

    if (length(missing_ids) > 0L) {
        rows <- data.table::setDT(DBI::dbGetQuery(
            dest,
            sprintf(
                paste(
                    "SELECT SCHEDULE_ID, NAME, DATA FROM SCHEDULE_YEAR",
                    "WHERE SCHEDULE_ID IN (%s) ORDER BY SCHEDULE_ID"
                ),
                paste(missing_ids, collapse = ", ")
            )
        ))
        if (collapse::any_duplicated(rows$SCHEDULE_ID)) {
            stop("Duplicate SCHEDULE_YEAR IDs.", call. = FALSE)
        }
        unresolved <- setdiff(missing_ids, rows$SCHEDULE_ID)
        if (length(unresolved) > 0L) {
            prefix <- if (is.null(context) || !nzchar(context)) {
                "Cannot resolve SCHEDULE_YEAR ID(s)"
            } else {
                sprintf("Cannot resolve %s schedule ID(s)", context)
            }
            abort(sprintf(
                "%s: [%s].",
                prefix,
                fmt_integer_sample(unresolved)
            ))
        }

        for (i in seq_len(nrow(rows))) {
            row_id <- rows$SCHEDULE_ID[[i]]
            row_key <- as.character(row_id)
            label <- if (is.null(context) || !nzchar(context)) {
                name <- rows$NAME[[i]]
                if (!is.na(name) && nzchar(name)) name else row_key
            } else {
                sprintf("%s schedule %s", context, row_id)
            }
            values <- schedule_store__decode(rows$DATA[[i]], id = label)
            invalid <- collapse::whichv(is.finite(values), FALSE)
            if (length(invalid) > 0L) {
                abort(sprintf(
                    "Schedule '%s' requires %i finite hourly values (non-finite at DeST hour index %i).",
                    label,
                    DEST_HOURS_PER_YEAR,
                    invalid[[1L]] - 1L
                ))
            }
            assign(row_key, values, envir = cache)
        }
    }

    out <- lapply(keys, get, envir = cache, inherits = FALSE)
    names(out) <- keys
    out
}

# Extract unique positive integer SCHEDULE_YEAR IDs from one or more inputs,
# dropping NA, zero, and synthetic negative IDs without extra SQL queries.
# Always returns an integer vector (never NULL) in sorted deterministic order.
schedule_store__clean_ids <- function(...) {
    raw <- unlist(list(...), recursive = TRUE, use.names = FALSE)
    if (length(raw) == 0L) {
        return(integer())
    }
    ids <- as.integer(collapse::na_rm(raw))
    pos <- ids[ids > 0L]
    if (length(pos) == 0L) {
        return(integer())
    }
    collapse::funique(pos, sort = TRUE)
}

# Resolve the positive SCHEDULE_YEAR IDs to compile for a conversion:
# - Demand-driven mode (`required_ids` non-NULL, possibly empty `integer()`):
#   return only the requested consumer IDs unioned with `extra_ids` (plus
#   effective room RH IDs only when `include_rh = TRUE`), avoiding broad scans
#   of unused ROOM_TYPE_DATA template rows. Callers assembling IDs from optional
#   converters should wrap them with `schedule_store__clean_ids(...)` (or
#   `c(integer(), ...)`) so an all-NULL consumer set passes `integer()`, not
#   `NULL`.
# - Fallback mode (`required_ids` is NULL, used by standalone schedule tests and
#   legacy callers): union the consumed-table scan with `extra_ids` and
#   effective room RH IDs.
schedule_store__required_ids <- function(
    dest,
    required_ids = NULL,
    extra_ids = integer(),
    include_rh = FALSE
) {
    checkmate::assert_class(dest, "DBIConnection")
    if (!is.null(required_ids)) {
        checkmate::assert_integerish(required_ids)
    }
    if (!is.null(extra_ids)) {
        checkmate::assert_integerish(extra_ids)
    }
    checkmate::assert_flag(include_rh)

    if (!is.null(required_ids)) {
        return(schedule_store__clean_ids(
            required_ids,
            extra_ids,
            if (isTRUE(include_rh)) schedule_store__rh_ids(dest)
        ))
    }

    schedule_store__clean_ids(
        schedule_store__nonhumidity_reference_ids(dest),
        extra_ids,
        schedule_store__rh_ids(dest)
    )
}

# List every source field that references SCHEDULE_YEAR, including AC_SYS
# supply-temperature fields whose legacy names omit the word SCHEDULE.
schedule_store__reference_fields <- function(dest, table) {
    checkmate::assert_class(dest, "DBIConnection")
    checkmate::assert_string(table, min.chars = 1L)

    fields <- db_list_fields(dest, table)
    references <- grep("SCHEDULE", fields, value = TRUE)
    if (identical(table, "AC_SYS")) {
        references <- union(
            references,
            intersect(c("SUPPLY_T_MIN", "SUPPLY_T_MAX"), fields)
        )
    }
    references
}

# Return the DeST tables whose schedule columns are actually consumed by the
# converter (plus SCHEDULE_USAGE for synthetic schedule unit tests). Restricting
# the scan prevents corrupted or stale schedule references in unconverted tables
# (such as ENERGY_HOTWATER or HEATING_SYSTEM) from failing conversion.
schedule_store__reference_tables <- function() {
    c(
        "ROOM_TYPE_DATA",
        "ROOM_GROUP",
        "ROOM_RELATION",
        "AC_SYS",
        "AHU",
        "SCHEDULE_USAGE"
    )
}

# Collect every schedule reference except the two room humidity-limit fields,
# caching the table scan once per active conversion and reusing cached core
# tables (ROOM_TYPE_DATA, ROOM_GROUP, ROOM_RELATION) in memory.
schedule_store__nonhumidity_reference_ids <- function(dest) {
    conv__cache_get(dest, "schedule_nonhumidity_reference_ids", function() {
        tables <- intersect(
            db_list_tables(dest),
            schedule_store__reference_tables()
        )
        cached_core <- c("ROOM_TYPE_DATA", "ROOM_GROUP", "ROOM_RELATION")
        ids <- un_list(
            recursive = TRUE,
            lapply(
                tables,
                function(table) {
                    fields <- schedule_store__reference_fields(dest, table)
                    fields <- setdiff(
                        fields,
                        c("SET_RH_MIN_SCHEDULE", "SET_RH_MAX_SCHEDULE")
                    )
                    if (length(fields) == 0L) {
                        return(NULL)
                    }
                    if (table %in% cached_core) {
                        dt <- db__read_table_cached(dest, table)
                        if (nrow(dt) == 0L) {
                            return(NULL)
                        }
                        return(lapply(fields, function(col) dt[[col]]))
                    }
                    if (!db_has_rows(dest, table)) {
                        return(NULL)
                    }
                    quoted_table <- as.character(DBI::dbQuoteIdentifier(
                        dest,
                        table
                    ))
                    DBI::dbGetQuery(
                        dest,
                        sprintf(
                            "SELECT DISTINCT %s FROM %s",
                            paste(sprintf("`%s`", fields), collapse = ", "),
                            quoted_table
                        )
                    )
                }
            )
        )

        unique(ids[!is.na(ids) & ids != 0L])
    })
}

# Resolve humidity boundary pairs used by effective conditioned rooms directly
# from cached ROOM, ROOM_GROUP, and ROOM_TYPE_DATA without calling into
# conv-control.R or repeating a three-table SQL join.
schedule_store__rh_pairs <- function(dest) {
    data.table::copy(conv__cache_get(
        dest,
        "schedule_store_rh_pairs",
        function() {
            empty <- data.table::data.table(
                MIN_ID = integer(),
                MAX_ID = integer()
            )
            required <- list(
                ROOM = c("TYPE", "OF_ROOM_GROUP"),
                ROOM_GROUP = c("ROOM_GROUP_ID", "IS_AC_ROOM"),
                ROOM_TYPE_DATA = c(
                    "ID",
                    "AC_SCHEDULE_ID",
                    "SET_RH_MIN_SCHEDULE",
                    "SET_RH_MAX_SCHEDULE"
                )
            )
            if (!db_has_schema(dest, required)) {
                return(empty)
            }
            room_dt <- db__read_table_cached(dest, "ROOM")
            group_dt <- db__read_table_cached(dest, "ROOM_GROUP")
            type_dt <- db__read_table_cached(dest, "ROOM_TYPE_DATA")
            if (
                nrow(room_dt) == 0L ||
                    nrow(group_dt) == 0L ||
                    nrow(type_dt) == 0L
            ) {
                return(empty)
            }
            dup_keys <- collapse::any_duplicated(collapse::na_rm(
                group_dt$ROOM_GROUP_ID
            )) ||
                collapse::any_duplicated(collapse::na_rm(type_dt$ID))
            if (dup_keys) {
                return(data.table::setDT(DBI::dbGetQuery(
                    dest,
                    paste(
                        "SELECT DISTINCT T.SET_RH_MIN_SCHEDULE AS MIN_ID,",
                        "T.SET_RH_MAX_SCHEDULE AS MAX_ID FROM ROOM R",
                        "INNER JOIN ROOM_GROUP G ON R.OF_ROOM_GROUP = G.ROOM_GROUP_ID",
                        "INNER JOIN ROOM_TYPE_DATA T ON R.TYPE = T.ID",
                        "WHERE G.IS_AC_ROOM <> 0 AND T.AC_SCHEDULE_ID <> 0"
                    )
                )))
            }
            g_idx <- db__match_key(
                room_dt$OF_ROOM_GROUP,
                group_dt$ROOM_GROUP_ID
            )
            t_idx <- db__match_key(room_dt$TYPE, type_dt$ID)
            matched <- !is.na(g_idx) & !is.na(t_idx)
            if (!any(matched)) {
                return(empty)
            }
            is_ac <- group_dt$IS_AC_ROOM[g_idx]
            ac_sched <- type_dt$AC_SCHEDULE_ID[t_idx]
            keep <- which(
                matched &
                    !is.na(is_ac) &
                    is_ac != 0L &
                    !is.na(ac_sched) &
                    ac_sched != 0L
            )
            if (length(keep) == 0L) {
                return(empty)
            }
            collapse::funique(
                data.table::data.table(
                    MIN_ID = as.integer(
                        type_dt$SET_RH_MIN_SCHEDULE[t_idx[keep]]
                    ),
                    MAX_ID = as.integer(
                        type_dt$SET_RH_MAX_SCHEDULE[t_idx[keep]]
                    )
                ),
                sort = FALSE
            )
        }
    ))
}

# Share one effective-source selection for scaling, name mapping, and bounds.
schedule_store__rh_ids <- function(dest) {
    ids <- unlist(schedule_store__rh_pairs(dest), use.names = FALSE)
    unique(ids[!is.na(ids) & ids != 0L])
}

# Return humidity schedule IDs that are also referenced by non-humidity fields
# and therefore require a separate percent-scaled copy for EnergyPlus.
schedule_store__shared_rh_ids <- function(dest) {
    rh_ids <- schedule_store__rh_ids(dest)
    if (length(rh_ids) == 0L) {
        return(integer())
    }
    intersect(
        rh_ids,
        schedule_store__nonhumidity_reference_ids(dest)
    )
}

# Build deterministic names for percent copies of shared humidity schedules.
schedule_store__rh_name_map <- function(dest) {
    data.table::copy(conv__cache_get(
        dest,
        "schedule_store_rh_name_map",
        function() {
            shared_ids <- schedule_store__shared_rh_ids(dest)
            if (length(shared_ids) == 0L) {
                return(data.table::data.table())
            }

            index <- schedule_store__index(dest)
            source <- collapse::ss(
                index,
                collapse::whichv(index$SCHEDULE_ID %in% shared_ids, TRUE),
                c("SCHEDULE_ID", "NAME")
            )
            unresolved <- setdiff(shared_ids, source$SCHEDULE_ID)
            if (length(unresolved) > 0L) {
                stop(
                    sprintf(
                        "Cannot resolve relative-humidity schedule ID(s): [%s].",
                        paste(unresolved, collapse = ", ")
                    ),
                    call. = FALSE
                )
            }

            existing_names <- index$NAME
            candidates <- paste(source$NAME, "[Relative Humidity Percent]")
            data.table::set(
                source,
                NULL,
                "NAME",
                reserve_unique_names(candidates, existing_names)
            )
            source
        }
    ))
}

# Substitute derived percent-copy names only for shared humidity references.
schedule_store__rh_reference_names <- function(dest, ids, names) {
    mapping <- schedule_store__rh_name_map(dest)
    if (nrow(mapping) == 0L) {
        return(names)
    }

    index <- collapse::fmatch(ids, mapping$SCHEDULE_ID)
    replace <- !is.na(index)
    names[replace] <- mapping$NAME[index[replace]]
    names
}
