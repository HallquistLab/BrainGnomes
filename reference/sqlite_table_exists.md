# helper function to check if a table exists in a SQLite database

helper function to check if a table exists in a SQLite database

## Usage

``` r
sqlite_table_exists(sqlite_db, table_name, busy_timeout = 10)
```

## Arguments

- sqlite_db:

  Path to SQLite database file

- table_name:

  Name of the table to check for

- busy_timeout:

  Maximum SQLite lock wait in seconds.

## Value

Logical indicating whether the table exists
