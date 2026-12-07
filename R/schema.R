#' Summarize DeST schema coverage for a DeST model
#'
#' `destep_schema_coverage()` compares the tables and fields in a DeST database
#' against the schema catalog shipped with destep. It is intended as a
#' development diagnostic for tracking which DeST tables are cataloged, which
#' non-empty tables are not cataloged yet, and whether cataloged fields drift
#' from real models.
#'
#' @param dest A DBI connection, a path to a SQLite database produced by
#'   [read_dest()], or a path to a DeST Access `.accdb`/`.mdb` file.
#'
#' @param x A `destep_schema_coverage` object returned by
#'   [destep_schema_coverage()].
#' @param ... Additional arguments (currently unused).
#'
#' @return An object of class `"destep_schema_coverage"` (a named list with
#'   two data frames):
#' \describe{
#'   \item{`tables`}{Table-level coverage (`table`, `in_database`, `rows`,
#'     `is_non_empty`, `in_catalog`, `status`, `category`, `converter`,
#'     `used_by`, `energyplus_classes`, `is_converted`, `notes`), with one row
#'     for each table in the database or `tables.tsv`.}
#'   \item{`fields`}{Field-level coverage (`table`, `field`, `ordinal`,
#'     `in_database`, `in_catalog`, `role`, `semantics`, `notes`), with one row
#'     for each field in the database or `fields.tsv`.}
#' }
#' @seealso [destep_audit()], [to_idf()], [to_epw()]
#' @export
destep_schema_coverage <- function(dest) {
    source <- db_open_source(dest)
    con <- source$conn
    if (isTRUE(source$own)) {
        on.exit(DBI::dbDisconnect(con), add = TRUE)
    }

    structure(
        list(
            tables = schema__coverage_tables(con),
            fields = schema__coverage_fields(con)
        ),
        class = "destep_schema_coverage"
    )
}

schema__path <- function(file = NULL) {
    if (is.null(file)) {
        return(system.file("schema", package = "destep", mustWork = TRUE))
    }

    system.file("schema", file, package = "destep", mustWork = TRUE)
}

schema__catalog <- function() {
    list(
        tables = schema__tables(),
        fields = schema__fields(),
        observations = schema__observations()
    )
}

schema__tables <- function() {
    schema__read_tsv("tables.tsv")
}

schema__fields <- function() {
    schema__read_tsv("fields.tsv")
}

schema__observations <- function() {
    schema__read_tsv("observations.tsv")
}

schema__read_tsv <- function(file) {
    tsv <- utils::read.delim(
        schema__path(file),
        sep = "\t",
        quote = "",
        comment.char = "",
        na.strings = character(),
        colClasses = "character",
        stringsAsFactors = FALSE,
        check.names = FALSE
    )

    tsv[] <- lapply(tsv, function(column) {
        column[column == "\"\""] <- ""
        column
    })
    tsv
}

schema__coverage_tables <- function(con) {
    catalog_tables <- schema__tables()
    db_tables <- sort(db_list_tables(con))
    db_rows <- vapply(
        db_tables,
        function(table) schema__count_rows(con, table),
        integer(1)
    )

    table_key <- data.frame(
        table = sort(unique(c(catalog_tables$table, db_tables))),
        stringsAsFactors = FALSE
    )
    db_info <- data.frame(
        table = db_tables,
        in_database = rep(TRUE, length(db_tables)),
        rows = unname(db_rows),
        stringsAsFactors = FALSE
    )

    coverage <- collapse::join(
        table_key,
        db_info,
        on = "table",
        how = "left",
        verbose = 0L
    )
    coverage <- collapse::join(
        coverage,
        catalog_tables,
        on = "table",
        how = "left",
        verbose = 0L
    )

    coverage$in_database[is.na(coverage$in_database)] <- FALSE
    coverage$in_catalog <- coverage$table %in% catalog_tables$table
    coverage$is_non_empty <- !is.na(coverage$rows) & coverage$rows > 0L
    coverage$is_converted <- !is.na(coverage$status) &
        coverage$status == "converted"

    coverage <- coverage[
        order(coverage$table),
        c(
            "table",
            "in_database",
            "rows",
            "is_non_empty",
            "in_catalog",
            "status",
            "category",
            "converter",
            "used_by",
            "energyplus_classes",
            "is_converted",
            "notes"
        )
    ]
    row.names(coverage) <- NULL
    coverage
}

schema__coverage_fields <- function(con) {
    catalog_fields <- schema__fields()
    catalog_fields$ordinal <- as.integer(catalog_fields$ordinal)

    db_fields <- schema__database_fields(con)
    field_key <- unique(rbind(
        catalog_fields[c("table", "field")],
        db_fields[c("table", "field")]
    ))

    coverage <- collapse::join(
        field_key,
        db_fields,
        on = c("table", "field"),
        how = "left",
        verbose = 0L
    )
    coverage <- collapse::join(
        coverage,
        catalog_fields,
        on = c("table", "field"),
        how = "left",
        verbose = 0L
    )

    coverage$in_database <- schema__field_key(coverage) %in%
        schema__field_key(db_fields)
    coverage$in_catalog <- schema__field_key(coverage) %in%
        schema__field_key(catalog_fields)
    coverage$ordinal <- data.table::fcoalesce(
        as.integer(coverage$ordinal),
        as.integer(coverage$db_ordinal)
    )

    coverage <- coverage[
        order(
            coverage$table,
            is.na(coverage$ordinal),
            coverage$ordinal,
            coverage$field
        ),
        c(
            "table",
            "field",
            "ordinal",
            "in_database",
            "in_catalog",
            "role",
            "semantics",
            "notes"
        )
    ]
    row.names(coverage) <- NULL
    coverage
}

schema__count_rows <- function(con, table) {
    table <- as.character(DBI::dbQuoteIdentifier(con, table))
    as.integer(DBI::dbGetQuery(
        con,
        paste0(
            "SELECT COUNT(*) AS N FROM ",
            table
        )
    )$N[[1L]])
}

schema__database_fields <- function(con) {
    db_tables <- sort(db_list_tables(con))
    fields <- lapply(db_tables, function(table) {
        names <- DBI::dbListFields(con, table)
        if (!length(names)) {
            return(NULL)
        }

        list(
            table = rep(table, length(names)),
            field = names,
            db_ordinal = seq_along(names)
        )
    })

    fields <- Filter(Negate(is.null), fields)
    if (!length(fields)) {
        return(data.frame(
            table = character(),
            field = character(),
            db_ordinal = integer(),
            stringsAsFactors = FALSE
        ))
    }

    out <- data.table::rbindlist(fields)
    data.table::setDF(out)
    out
}

schema__field_key <- function(x) {
    paste(x$table, x$field, sep = "\r")
}

#' @rdname destep_schema_coverage
#' @export
print.destep_schema_coverage <- function(x, ...) {
    tables <- x$tables
    fields <- x$fields

    in_db_t <- !is.na(tables$in_database) & tables$in_database
    in_cat_t <- !is.na(tables$in_catalog) & tables$in_catalog
    non_empty_t <- !is.na(tables$is_non_empty) & tables$is_non_empty
    converted_t <- !is.na(tables$is_converted) & tables$is_converted
    supporting_t <- !is.na(tables$status) & tables$status == "supporting"

    n_db_tables <- sum(in_db_t)
    n_non_empty <- sum(in_db_t & non_empty_t)
    n_cat_db <- sum(in_db_t & in_cat_t)
    n_converted <- sum(in_db_t & converted_t)
    n_supporting <- sum(in_db_t & supporting_t)
    n_unsupported <- sum(in_db_t & in_cat_t & !converted_t & !supporting_t)
    n_uncat_tables <- sum(in_db_t & !in_cat_t)
    n_uncat_non_empty <- sum(in_db_t & non_empty_t & !in_cat_t)
    n_cat_only_tables <- sum(!in_db_t & in_cat_t)

    in_db_f <- !is.na(fields$in_database) & fields$in_database
    in_cat_f <- !is.na(fields$in_catalog) & fields$in_catalog
    n_db_fields <- sum(in_db_f)
    n_cat_fields <- sum(in_db_f & in_cat_f)
    n_uncat_fields <- sum(in_db_f & !in_cat_f)
    n_cat_only_fields <- sum(!in_db_f & in_cat_f)

    lines <- c(
        "<destep_schema_coverage>",
        sprintf(
            "  Tables:  %d in database (%d non-empty) | %d cataloged (%d converted, %d supporting, %d unsupported)",
            n_db_tables,
            n_non_empty,
            n_cat_db,
            n_converted,
            n_supporting,
            n_unsupported
        ),
        sprintf(
            "           %d uncataloged tables (%d non-empty); %d catalog-only tables",
            n_uncat_tables,
            n_uncat_non_empty,
            n_cat_only_tables
        ),
        sprintf(
            "  Fields:  %d in database | %d cataloged, %d uncataloged, %d catalog-only",
            n_db_fields,
            n_cat_fields,
            n_uncat_fields,
            n_cat_only_fields
        ),
        "  Use `$tables` and `$fields` for full row-level coverage details."
    )
    cat(paste(lines, collapse = "\n"), "\n", sep = "")
    invisible(x)
}
