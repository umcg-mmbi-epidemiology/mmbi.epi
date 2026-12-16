# GLIMS Database Access

Establishes a connection to the GLIMS database using environment
variables for all configuration parameters. This function is designed
for use in secure environments such as Posit Workbench, where
credentials and driver paths are stored outside the source code.

## Usage

``` r
connect_db(db = "Progress", skip_connections_pane = FALSE, timeout = 10)

disconnect_db(con)

run_query(sql, con)

glims_all_tbls(con)

get_glims_data(
  ...,
  date_range = NULL,
  additional_columns = character(0),
  convert_julian = TRUE,
  convert_logicals = TRUE,
  convert_column_names = TRUE,
  limit = Inf,
  qry_type = c("results", "orders"),
  db = "Progress",
  only_include_labs = "Medische Microbiologie",
  ab_type = c("reported_sir", "raw_sir", "raw_mic", "raw_disk", "raw_etest"),
  review_qry = interactive()
)

db

oracle_julian_to_datetime(x, tz = "Europe/Amsterdam")

datetime_to_oracle_julian(x)

build_query(
  con,
  ...,
  qry_type = "results",
  additional_columns = character(0),
  only_include_labs = "Medische Microbiologie"
)

preview(qry, n = 100)

retrieve(
  qry,
  limit = Inf,
  convert_julian = TRUE,
  convert_logicals = TRUE,
  convert_column_names = TRUE,
  message_text = "Collecting data"
)

retrieve_query(x)

convert_glims_ordernumber(glims_order_number)

person_id_from_ordernumber(glims_order_number, convert = TRUE, db = "Progress")
```

## Format

An object of class `list` of length 985.

## Arguments

- db:

  Database to connect to.

- skip_connections_pane:

  If `TRUE`, don't register the connection with the Connections pane of
  Positron or RStudio. Useful when the IDE takes long to explore a large
  database after connecting.

- con:

  Connection object.

- date_range:

  Date range, can be length 1 or 2 (or more to use the min/max) to
  filter the `ORD_RECEIPTTIME` column. Supports date/time, date, and
  years. Use `NULL` to set no date filter.

- additional_columns:

  Character vector of additional column names to return.

- convert_julian:

  Logical, whether to convert Oracle Julian date fields to Date or
  POSIXct.

- convert_logicals:

  Logical, whether to convert binary numeric fields (0/1) to logicals.

- convert_column_names:

  Logical, whether to rename column names using a lookup table from the
  package.

- limit:

  Maximum number of rows to return. The end result will probably have
  fewer results due to post-process data cleaning; the `limit` setting
  only applies to the original database query.

- qry_type:

  Type of query, see `Query Types` below.

- only_include_labs:

  Laboratories to include, defaults to only `"Medische Microbiologie"`.
  This sets a `WHERE` on `DEPARTMENT.DEPTNAME`.

- ab_type:

  Type of AMR results to return. Defaults to `"reported_sir"` to reflect
  the final lab result. Can also be `"raw_sir"`, `"raw_mic"`,
  `"raw_disk"`, or `"raw_etest"`.

- review_qry:

  Logical to indicate whether the query must be reviewed before running.

- x:

  Numeric vector or data.frame, to convert Oracle Julian days to common
  dates. In case of data frames, only columns with numeric values that
  have Julian days between 1900-01-01 and 2100-01-01 will be converted.

- tz:

  Target time zone.

- n:

  Number of rows to collect.

- message_text:

  Text to show in the console while retrieving data.

- glims_order_number:

  A GLIMS order number. The `convert_glims_ordernumber()` function will
  append this with "961" and keeps a total of 12 numbers.

- convert:

  A logical to use `convert_glims_ordernumber()` before using
  `person_id_from_ordernumber()`

## Value

Returns a live `DBIConnection` object that can be used with `DBI`,
`dplyr`, or `dbplyr` for querying and manipulating data.

## Environment Variables

When `db` is set to `"Progress"`, the following environment variables
must be defined before using this function:

- **`MMBI_EPIDS_DRIVER`** - Full path to, or name of, the ODBC driver
  shared library

- **`MMBI_EPIDS_HOST`** - Hostname or IP address of the database server

- **`MMBI_EPIDS_PORT`** - Port number for the service (typically `1521`
  for Oracle, `15003` for Progress)

- **`MMBI_EPIDS_DB`** - Database name, in case of Oracle: the Oracle
  Service Name (SVC)

- **`MMBI_EPIDS_USER`** - Database username

- **`MMBI_EPIDS_PASS`** - Database password

The environment variables are read at runtime using
[`Sys.getenv()`](https://rdrr.io/r/base/Sys.getenv.html) and passed to
[`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html).
This approach ensures credentials are never exposed in the source code
or logs.

## Picking Columns with `db$`

Preferably use the `db` object (a
[list](https://rdrr.io/r/base/list.html)) to pick database columns for
filtering. It contains all GLIMS column names. For example:

    get_glims_data(db$specimen_name == "Sputum")   # writing `db$` will bring up all columns

    get_glims_data(db$ORDER.ORD_ID == 461098)
    get_glims_data(ORD_ID == 461098)               # Also works

To use precalculated values, such as using `convert_glims_ordernumber()`
to convert order numbers from the GLIMS UI, use `!!` (called
'bang-bang'):

    get_glims_data(db$order_number == !!convert_glims_ordernumber(25461123456))

## Query Types

Various query types have been defined:

- `"orders"` (always included): 1 row per order (which can contain
  multiple specimens): info about request (department, ward, room, etc.)

  - `"stays"`: 1 row per patient movement with admissions dates: info
    about every ward admission and room, can be multiple in an order

  - `"results"`: 1 row per result, can be multiple in an order

    - `"isolates"`: 1 row per isolate, can be multiple in a result

      - `"carriers"`: 1 row per carrier (such as an agar plate), can be
        multiple of an isolate

    - `"microscopy"`: 1 row per microscopy result, can be multiple in a
      result

These types can be combined.

## See also

[`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html),
[`odbc::odbc()`](https://odbc.r-dbi.org/reference/dbConnect-OdbcDriver-method.html)

## Examples

``` r
if (FALSE) { # \dontrun{

# Opening Connection ---------------------------------------------------

# open connection and save as object
conn <- connect_db()

# connect to a table
conn |>
  tbl("ANTIBIOTICRESULT")


# Running Queries ------------------------------------------------------

library(dplyr)

# download first 500 rows
first_500 <- conn |>
  tbl("ANTIBIOTICRESULT") |>
  retrieve(500)

# dplyr functions are automatically translated into SQL
conn |>
  tbl("ANTIBIOTICRESULT") |>
  filter(ABRS_RISRAWVALUE == 3) |>
  show_query() # use collect() or retrieve() instead to download

# more advanced queries can still run server-side
my_count <- conn |>
  tbl("ANTIBIOTICRESULT") |>
  filter(ABRS_RISRAWVALUE == 3) |>
  count(ABRS_RISREPORTVALUECHANGED) |>
  show_query() |> # first show query
  collect()       # then immediately run and download data

# join to other columns server-side
conn |>
  tbl("ANTIBIOTICRESULT") |>
  dplyr::left_join("ANOTHER_TABLE", by = "SOME_COLUMN") |>
  show_query()


# Closing Connection ---------------------------------------------------

disconnect_db(conn)

} # }


# Other ----------------------------------------------------------------

datetime_to_oracle_julian(Sys.Date())
#> [1] 2461391

Sys.Date()
#> [1] "2026-12-16"
Sys.Date() |> datetime_to_oracle_julian() |> oracle_julian_to_datetime()
#> [1] "2026-12-16"

Sys.time()
#> [1] "2026-12-16 15:06:19 UTC"
Sys.time() |> datetime_to_oracle_julian() |> oracle_julian_to_datetime()
#> [1] "2026-12-16 16:06:19 CET"
Sys.time() |> datetime_to_oracle_julian() |> oracle_julian_to_datetime(tz = "UTC")
#> [1] "2026-12-16 15:06:19 UTC"
```
