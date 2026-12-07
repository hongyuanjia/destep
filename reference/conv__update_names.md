# Update NAME column in DeST tables

Update NAME column in DeST tables

## Usage

``` r
conv__update_names(dest, tables = NULL, ascii_only = FALSE)
```

## Arguments

- dest:

  \[DBIConnection\] A SQLite database connection to the DeST model.

- tables:

  \[character\] Vector of table names to update. If `NULL`, which is the
  default, all tables will be updated.

- ascii_only:

  \[logical\] When `TRUE`, replace non-ASCII names in source tables with
  deterministic pure-ASCII identifiers for EnergyPlus \<= 9.0.1 targets.
  Default is `FALSE`.

## Value

\[DBIConnection\] The same database connection object.

## Details

In EnergyPlus, object names have to be unique in the scope of their
belonging class. However, in DeST, 'NAME' column is likely empty or '.'
for most table. This function can be called before actual conversion
starts to update the values in 'NAME' column and make sure they follow
EnergyPlus requirements.

The updating process consists of three steps (plus optional ASCII
sanitization for EnergyPlus \<= 9.0.1 targets):

1.  Fill empty name column with a prefix if the name is empty or '.'.
    The prefix is based on the table name.

2.  When `ascii_only = TRUE`, replace non-ASCII names with deterministic
    pure-ASCII identifiers (`DeST <prefix> <id>`) so all downstream
    converters and EMS references emit consistent ASCII names without
    post-commit renaming.

3.  Add contextual parent prefixes for dependent tables (such as
    building prefixes on rooms/storeys and room prefixes on surfaces).

4.  Add suffix to the names if there are duplicated names.
