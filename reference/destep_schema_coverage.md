# Summarize DeST schema coverage for a DeST model

`destep_schema_coverage()` compares the tables and fields in a DeST
database against the schema catalog shipped with destep. It is intended
as a development diagnostic for tracking which DeST tables are
cataloged, which non-empty tables are not cataloged yet, and whether
cataloged fields drift from real models.

## Usage

``` r
destep_schema_coverage(dest)

# S3 method for class 'destep_schema_coverage'
print(x, ...)
```

## Arguments

- dest:

  A DBI connection, a path to a SQLite database produced by
  [`read_dest()`](read_dest.md), or a path to a DeST Access
  `.accdb`/`.mdb` file.

- x:

  A `destep_schema_coverage` object returned by
  `destep_schema_coverage()`.

- ...:

  Additional arguments (currently unused).

## Value

An object of class `"destep_schema_coverage"` (a named list with two
data frames):

- `tables`:

  Table-level coverage (`table`, `in_database`, `rows`, `is_non_empty`,
  `in_catalog`, `status`, `category`, `converter`, `used_by`,
  `energyplus_classes`, `is_converted`, `notes`), with one row for each
  table in the database or `tables.tsv`.

- `fields`:

  Field-level coverage (`table`, `field`, `ordinal`, `in_database`,
  `in_catalog`, `role`, `semantics`, `notes`), with one row for each
  field in the database or `fields.tsv`.

## See also

[`destep_audit()`](destep_audit.md), [`to_idf()`](to_idf.md),
[`to_epw()`](to_epw.md)
