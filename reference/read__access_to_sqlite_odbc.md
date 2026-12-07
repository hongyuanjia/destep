# Connect to Microsoft Access database using ODBC

Connect to Microsoft Access database using ODBC

## Usage

``` r
read__access_to_sqlite_odbc(
  accdb,
  sqlite = ":memory:",
  tables = NULL,
  drop = TRUE,
  verbose = FALSE,
  allow_missing = FALSE
)
```

## Arguments

- accdb:

  \[string\] Path to the DeST model file. Usually a Microsoft Access
  database file with `.accdb` extension.

- sqlite:

  \[string\] Path to the SQLite database file. If `:memory:`, which is
  the default, a temporary in-memory database will be created.

- tables:

  \[character\] Vector of table names to read from the DeST model. If
  `NULL`, which is the default, all tables will be read.

- drop:

  \[logical\] Whether to drop tables in the SQLite database if they
  already exist. Default is `TRUE`.

- verbose:

  \[logical\] Whether to print information about the conversion process.
  Default is `FALSE`.

- allow_missing:

  If `TRUE`, silently omit requested `tables` that do not exist in the
  Access source rather than erroring.
