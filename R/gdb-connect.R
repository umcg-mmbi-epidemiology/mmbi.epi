# ===================================================================== #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at University Medical Center Groningen (UMCG),             #
#  department of Medical Microbiology & Infection Prevention (MMBI),    #
#  unit Epidemiology & Data Science:                                    #
#  https://github.com/umcg-mmbi-epidemiology                            #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

#' Generic database access
#'
#' `connect_db()` opens a connection with settings taken from environment
#' variables, so credentials and driver paths never appear in source code or
#' logs. The other functions work on that connection. Nothing here depends on
#' the structure of a particular database: the settings for one database
#' (such as GLIMS, see [glims]) are options, which this package sets when it
#' is loaded (see the section *Options*).
#'
#' @param db Type of database: `"progress"` (Progress OpenEdge over ODBC),
#'   `"progress_jdbc"` (Progress OpenEdge over JDBC, also `"progressj"`),
#'   `"oracle"` (Oracle over ODBC) or `"demo"` (the SQLite demo database of a
#'   library, see [gdb_demo()]). Case is ignored. Defaults to the option
#'   `gdb.db`, or `"progress"`.
#' @param skip_connections_pane If `TRUE`, don't register the connection
#'   with the Connections pane of Positron or RStudio. Useful when the IDE
#'   takes long to explore a large database after connecting.
#' @param timeout Time in seconds to wait for the ODBC connection.
#'
#' @section Environment variables:
#' All types except `"demo"` need these variables, where `<PREFIX>` is the
#' option `gdb.env_prefix` (`"MMBI_EPIDS"` in this package, see *Options*).
#' `connect_db()`, [gdb_run()] and [gdb_session()] stop with an error when
#' one is not set (`<PREFIX>_PASS` may be empty):
#'
#' - **`<PREFIX>_DRIVER`**: name of, or full path to, the ODBC driver
#' - **`<PREFIX>_HOST`**: host name or IP address of the database server
#' - **`<PREFIX>_PORT`**: port of the database service (typically `1521` for
#'   Oracle; for Progress: the SQL broker)
#' - **`<PREFIX>_DB`**: database name (Progress) or service name (Oracle)
#' - **`<PREFIX>_USER`**, **`<PREFIX>_PASS`**: user name and password
#'
#' `"progress_jdbc"` also reads **`PROGRESS_JAR`** (path to the JDBC driver)
#' and **`JAVA_HOME`**. `"demo"` reads none of these; it opens the file of
#' [gdb_demo()] (option `gdb.demo_path` or variable **`GDB_DEMO_PATH`**)
#' and creates it when it does not exist yet.
#'
#' The variables are read at runtime with [Sys.getenv()], so credentials are
#' never exposed in source code or logs. Set them in `~/.Renviron`.
#'
#' @section Options:
#' The generic functions read everything that is specific to one database
#' from these options. When this package is loaded, it sets those that are
#' not set yet to the values for GLIMS (between brackets); the generic
#' default applies when an option is removed with `options(name = NULL)`.
#'
#' | Option | Meaning | Generic default (GLIMS) |
#' |---|---|---|
#' | `gdb.db` | type of database of `connect_db()` | `"progress"` (`"progress"`) |
#' | `gdb.env_prefix` | prefix of the environment variables | `"GDB"` (`"MMBI_EPIDS"`) |
#' | `gdb.schema` | schema of the tables, see [gdb_tbl()] | `"PUB"` (`"PUB"`) |
#' | `gdb.encoding` | text encoding of the database | `"windows-1252"` (`"windows-1252"`) |
#' | `gdb.julian_epoch` | Julian day number of 1970-01-01 | `2440588` (`2440589`) |
#' | `gdb.julian_tz` | time zone of times stored as Julian days | `"UTC"` (`"Europe/Amsterdam"`) |
#'
#' Other options: `gdb.quote_tables` (see [gdb_tbl()]), `gdb.demo_path`,
#' `gdb.cache_dir`, `gdb.pkg_path` and `gdb.ld_paths` (see [gdb_run()]).
#' All `gdb.*` options of the calling R session also apply in the separate
#' process of [gdb_run()] and [gdb_session()].
#'
#' @section Text encoding:
#' Progress databases usually store text as Windows-1252 (Latin-1 with a few
#' extra characters), and the ODBC driver passes it on unchanged: without
#' conversion R shows `"caf\xe9"` instead of `"café"`. For
#' `"progress"`, `connect_db()` therefore lets odbc convert text from the
#' encoding in the option `gdb.encoding` (default `"windows-1252"`) to
#' UTF-8, and text in queries back. Set the option to another encoding known
#' to `iconv` (such as `"latin1"` or `"UTF-8"`), or to `""` for no
#' conversion, for example when the driver itself already converts to UTF-8
#' (text then shows as `"cafÃ©"`). Restart a running session after changing
#' it ([gdb_session_stop()]).
#'
#' @section Julian days:
#' Dates and times stored as Julian days are numbers of days, with the time
#' of day as a fraction. Where the count starts differs between systems:
#' Oracle's `J` format gives 1970-01-01 the number 2440588, while Progress
#' databases have been seen to give it 2440589, one day later (as GLIMS
#' does). `oracle_julian_to_datetime()` and `datetime_to_oracle_julian()`,
#' the date filters ([gdb_dates()]) and the date display of [gdb_explore()]
#' use the number in `epoch`, which defaults to the option
#' `gdb.julian_epoch`.
#'
#' The fraction is a clock time in the time zone `tz` (option
#' `gdb.julian_tz`): `oracle_julian_to_datetime()` returns that clock time
#' in `tz`, and `datetime_to_oracle_julian()` first takes the clock time of
#' a date-time in `tz`. Times are rounded to whole seconds, since databases
#' store the fraction with few decimals.
#'
#' To check: take a record whose date and time you know from the
#' application, and compare it with `oracle_julian_to_datetime()` of the
#' stored number. A difference of whole days means `epoch` is off; a
#' difference of whole hours means `tz` is.
#'
#' @section Picking columns:
#' [gdb_columns()] returns a nested list of all tables and columns, so that
#' typing `cols$TABLE$` brings up the column names:
#'
#' ```r
#' cols <- gdb_columns()
#' sel <- unlist(cols$BOOK[c("book_Title", "book_Year")], use.names = FALSE)
#' ```
#'
#' To use values computed earlier inside a query, use `!!` ("bang-bang"):
#'
#' ```r
#' my_ids <- c(12345, 67890)
#' conn |> gdb_tbl("BOOK") |> dplyr::filter(book_Id %in% !!my_ids)
#' ```
#' @return `connect_db()` returns a `DBIConnection`, to use with `DBI`,
#'   `dplyr` or `dbplyr`.
#' @seealso [gdb_run()] to run database code in a separate R process,
#'   [gdb_explore()] to explore a database in an app.
#' @rdname gdb
#' @name gdb
#' @export
#' @examples
#' \dontrun{
#' library(dplyr)
#'
#' conn <- connect_db()
#'
#' # first 500 rows
#' conn |> gdb_tbl("LOAN") |> head(500) |> collect()
#'
#' # dplyr is translated into SQL
#' conn |>
#'   gdb_tbl("LOAN") |>
#'   filter(loan_Branch == 3) |>
#'   count(loan_Member) |>
#'   show_query()
#'
#' # join to another table in the database
#' conn |>
#'   gdb_tbl("LOAN") |>
#'   gdb_join_tbl("BOOK", by = c("loan_Book" = "book_Id")) |>
#'   show_query()
#'
#' disconnect_db(conn)
#' }
#'
#' datetime_to_oracle_julian(Sys.Date())
#' Sys.time() |> datetime_to_oracle_julian() |> oracle_julian_to_datetime()
connect_db <- function(db = getOption("gdb.db", "progress"),
                       skip_connections_pane = FALSE, timeout = 10) {
  db <- tolower(db)
  if (db == "progressj") db <- "progress_jdbc"
  check_db_env(db)
  if (skip_connections_pane) {
    op <- options(connectionObserver = NULL)
    on.exit(options(op), add = TRUE)
  }
  if (db == "demo") {
    rlang::check_installed("RSQLite", "to use the demo database")
    path <- gdb_demo(demo_path())  # creates it if needed
    conn <- DBI::dbConnect(RSQLite::SQLite(), path, extended_types = TRUE)
  } else if (db == "oracle") {
    with_cli_status(time = FALSE, paste("Connecting to", db, "database"), {
      conn <- DBI::dbConnect(
        odbc::odbc(),
        Driver = env_value("DRIVER"),
        Host   = env_value("HOST"),
        Port   = env_value("PORT"),
        SVC    = env_value("DB"),
        UID    = env_value("USER"),
        PWD    = env_value("PASS")
      )
    })
  } else if (db == "progress") {
    with_cli_status(time = FALSE, paste("Connecting to", db, "database"), {
      conn <- do.call(DBI::dbConnect,
                      c(list(odbc::odbc()), progress_odbc_args(timeout)))
      schema <- getOption("gdb.schema", "PUB")
      if (!is.null(schema) && nzchar(schema)) {
        DBI::dbExecute(conn, paste0("SET SCHEMA '", unquote(schema), "'"))
      }
      conn <- dbplyr::with_dialect(conn, dialect_openedge())
    })
  } else if (db == "progress_jdbc") {
    rlang::check_installed(c("rJava", "RJDBC"))
    with_cli_status(time = FALSE, paste("Connecting to", db, "database"), {
      if (!"libjvm" %in% names(getLoadedDLLs())) {
        dyn.load(file.path(Sys.getenv("JAVA_HOME"), "lib/server/libjvm.so"))
      }
      drv <- RJDBC::JDBC(
        driverClass = "com.ddtek.jdbc.openedge.OpenEdgeDriver",
        classPath   = Sys.getenv("PROGRESS_JAR")
      )
      conn <- DBI::dbConnect(
        drv,
        sprintf("jdbc:datadirect:openedge://%s:%s;databaseName=%s",
                env_value("HOST"), env_value("PORT"), env_value("DB")),
        env_value("USER"),
        env_value("PASS")
      )
      # reading never locks records for users of the application;
      # 1 = java.sql.Connection.TRANSACTION_READ_UNCOMMITTED
      rJava::.jcall(conn@jc, "V", "setTransactionIsolation", 1L)
      conn <- dbplyr::with_dialect(conn, dialect_openedge())
    })
  } else {
    cli::cli_abort("Database type not supported: {.val {db}}.")
  }
  conn
}

# The arguments of DBI::dbConnect() for Progress over ODBC.
progress_odbc_args <- function(timeout = 10) {
  list(
    Driver                = env_value("DRIVER"),
    HostName              = env_value("HOST"),
    PortNumber            = env_value("PORT"),
    DatabaseName          = env_value("DB"),
    LogonID               = env_value("USER"),
    Password              = env_value("PASS"),
    # reading never locks records for users of the application
    DefaultIsolationLevel = "READ UNCOMMITTED",
    timeout               = timeout,
    # odbc converts text from this encoding to UTF-8 (and back, for text in
    # queries)
    encoding              = db_encoding()
  )
}

# The text encoding of the database, for odbc.
db_encoding <- function() {
  enc <- getOption("gdb.encoding", "windows-1252")
  if (is.null(enc) || is.na(enc)) "" else enc
}

#' @param con Connection object.
#' @rdname gdb
#' @export
disconnect_db <- function(con) {
  con_name <- tryCatch(DBI::dbGetInfo(con)$dbms.name, error = function(e) NULL)
  with_cli_status(
    time = FALSE,
    paste0("Disconnecting from", if (!is.null(con_name)) paste0(" ", con_name), " database"),
    DBI::dbDisconnect(con)
  )
}

#' @param table_name Name of the table.
#' @param schema Database schema (owner) of `table_name`. Defaults to the
#'   option `gdb.schema`, or `"PUB"` (the default schema in Progress).
#'   Use `NULL` for databases without schemas. Ignored for the SQLite demo
#'   database.
#'
#'   `gdb_tbl()` lets the SQL dialect of the connection quote the schema and
#'   table names, as dbplyr does for column names: `"PUB"."Order-Line"` for
#'   Progress. A name given in double quotes, such as `'"Order"'`, is not
#'   quoted twice. With `options(gdb.quote_tables = "auto")` only names
#'   that are not plain identifiers (letters, digits and `_`) are quoted, with
#'   `"never"` no name is. When the database refuses the table, the error
#'   shows the SQL.
#'
#'   The options `gdb.*` of the calling R session, such as
#'   `gdb.schema` and `gdb.quote_tables`, also apply in the separate
#'   process of [gdb_run()].
#' @rdname gdb
#' @export
gdb_tbl <- function(con, table_name, schema = getOption("gdb.schema", "PUB")) {
  src <- table_source(con, table_name, schema)
  from <- src$from
  sql_from <- src$sql
  # dbplyr asks the database for the columns right away; show that query
  # when it fails, such as for a table name that needs quoting
  tryCatch(dplyr::tbl(con, from), error = function(e) {
    sql_abort(
      paste0("Could not read table ", table_name, "."),
      paste0("SELECT * FROM ", sql_from, " WHERE (0 = 1)"), e
    )
  })
}


# What to pass to dplyr::tbl() for a table, and how it is written in SQL.
table_source <- function(con, table_name, schema) {
  if (is.null(schema) || !nzchar(schema) || inherits(con, "SQLiteConnection")) {
    schema <- NULL
  }
  mode <- quote_mode()
  if (mode == "always" || is.null(schema)) {
    # the dialect of the connection quotes the names (double quotes for
    # Progress), as in every other place dbplyr writes an identifier
    names <- unquote(c(schema, table_name))
    from <- if (is.null(schema)) names else dbplyr::in_schema(names[1], names[2])
    sql_from <- as.character(dbplyr::escape(dbplyr::ident(names),
                                            collapse = ".", con = con))
  } else {
    sql_from <- table_sql(table_name, schema)
    from <- I(sql_from)
  }
  list(from = from, sql = sql_from)
}

#' @param qry A lazy table (`tbl_dbi`), such as the result of `gdb_tbl()`.
#' @param by Column to join by. A named vector joins columns with different
#'   names: `by = c("col_in_qry" = "col_in_table")`. Names are matched
#'   case-insensitively.
#' @param select Optional character vector of columns of `table_name` to add;
#'   the key column is always used. `NULL` adds all columns.
#' @param exclude Optional character vector of columns of `table_name` not to
#'   add.
#' @param filter Optional filter on `table_name` before the join, as a string
#'   with a 'dplyr' expression such as `"book_Year >= 2000"`.
#' @param dates Optional date filter on `table_name` before the join, see
#'   [gdb_dates()].
#' @param first Optional column of `table_name`: per value of the key, only
#'   the row with the smallest value of `first` is joined, such as the first
#'   loan of each book with `first = "loan_Id"`. Rows with the same smallest
#'   value are all kept. It applies after `filter` and `dates`, and needs no
#'   window functions in the database (a `GROUP BY` with `MIN()`).
#' @param ... Passed on to the join function.
#' @param type Type of join: `"left"` (default), `"inner"`, `"right"` or
#'   `"full"`.
#' @details `gdb_join_tbl()` renames added columns whose names are already in
#'   `qry` by appending `_<table_name>` (and a number if needed), the same way
#'   as [gdb_add_table()] does for local data frames.
#' @rdname gdb
#' @export
gdb_join_tbl <- function(qry, table_name, by = NULL, select = NULL,
                         exclude = NULL, filter = NULL, dates = NULL,
                         first = NULL, ...,
                         type = c("left", "inner", "right", "full"),
                         schema = getOption("gdb.schema", "PUB")) {
  type <- match.arg(type)
  table_y <- gdb_tbl(dbplyr::remote_con(qry), table_name, schema = schema)
  x_names <- colnames(qry)
  y_names <- colnames(table_y)
  by <- normalize_by(by)
  x_key <- match_names(names(by), x_names, "the query")
  y_key <- match_names(unname(by), y_names, table_name)
  table_y <- filter_tbl(table_y, filter, dates, table_name)
  first <- check_first(first)
  if (!is.null(first)) {
    table_y <- first_rows_tbl(table_y, y_key, first, table_name)
  }
  keep <- keep_columns(y_names, select, exclude, table = table_name)
  others <- setdiff(keep, y_key)
  new <- dedupe_names(others, x_names, paste0("_", table_name))
  table_y <- dplyr::select(table_y, dplyr::all_of(
    c(stats::setNames(y_key, y_key), stats::setNames(others, new))
  ))
  join <- switch(type,
                 left  = dplyr::left_join,
                 inner = dplyr::inner_join,
                 right = dplyr::right_join,
                 full  = dplyr::full_join)
  join(qry, table_y, by = stats::setNames(y_key, x_key), ...)
}

#' @param x Numeric vector or data frame. For a data frame, only numeric
#'   columns whose values all lie between 1900-01-01 and 2100-01-01 as Julian
#'   days are converted.
#' @param tz Time zone of the clock times stored as Julian days, and of the
#'   result. Defaults to the option `gdb.julian_tz`, or `"UTC"`. See the
#'   section *Julian days*.
#' @param epoch Julian day number of 1970-01-01 in the database. Defaults to
#'   the option `gdb.julian_epoch`, or 2440588. See the section *Julian
#'   days*.
#' @rdname gdb
#' @export
oracle_julian_to_datetime <- function(x, tz = julian_tz(), epoch = julian_epoch()) {
  if (is.list(x)) {
    for (i in seq_along(x)) {
      col <- x[[i]]
      if (is.numeric(col)) {
        values <- col[!is.na(col)]
        if (length(values) > 0) {
          sample_vals <- utils::head(values, 1e5)
          if (in_julian_range(sample_vals, epoch)) {
            x[[i]] <- oracle_julian_to_datetime(col, tz = tz, epoch = epoch)
          }
        }
      }
    }
    return(x)
  }
  x <- as.numeric(x)
  if (all(x == floor(x), na.rm = TRUE)) {
    return(as.Date(x - epoch, origin = "1970-01-01"))
  }
  # rounded to whole seconds: databases store the fraction of a day with
  # few decimals, often cut off (04:09:00 stored as 0.172916 is
  # 04:08:59.94); 6 decimals are about 0.09 seconds
  clock <- as.POSIXct(round((x - epoch) * 86400), origin = "1970-01-01", tz = "UTC")
  if (identical(tz, "UTC")) {
    return(clock)
  }
  # the same clock time in `tz`
  as.POSIXct(format(clock, "%Y-%m-%d %H:%M:%S"), tz = tz,
             format = "%Y-%m-%d %H:%M:%S")
}

#' @rdname gdb
#' @export
datetime_to_oracle_julian <- function(x, tz = julian_tz(), epoch = julian_epoch()) {
  if (inherits(x, "Date")) {
    x_num <- as.numeric(x)
  } else if (inherits(x, "POSIXct")) {
    secs <- as.numeric(x)
    if (!identical(tz, "UTC")) {
      # the clock time of `x` in `tz`, counted as if it were UTC
      whole <- floor(secs)
      clock <- as.POSIXct(format(x, "%Y-%m-%d %H:%M:%S", tz = tz), tz = "UTC",
                          format = "%Y-%m-%d %H:%M:%S")
      secs <- as.numeric(clock) + (secs - whole)
    }
    x_num <- secs / 86400
  } else {
    cli::cli_abort("Only {.cls Date} and {.cls POSIXct} are supported.")
  }
  x_num + epoch
}

# The Julian day number of 1970-01-01 in the database.
julian_epoch <- function() {
  epoch <- getOption("gdb.julian_epoch", 2440588)
  if (!is.numeric(epoch) || length(epoch) != 1 || is.na(epoch)) {
    cli::cli_abort("Option {.code gdb.julian_epoch} must be one number, such as 2440589.")
  }
  epoch
}

# The time zone of the clock times stored as Julian days.
julian_tz <- function() {
  tz <- getOption("gdb.julian_tz", "UTC")
  if (!is.character(tz) || length(tz) != 1 || is.na(tz) || !nzchar(tz)) {
    cli::cli_abort("Option {.code gdb.julian_tz} must be one time zone, such as {.val Europe/Amsterdam}.")
  }
  tz
}

# TRUE when all values lie between 1900-01-01 and 2100-01-01 as Julian days.
in_julian_range <- function(v, epoch = julian_epoch()) {
  length(v) > 0 &&
    min(v) >= as.numeric(as.Date("1900-01-01")) + epoch &&
    max(v) <= as.numeric(as.Date("2100-01-01")) + epoch
}
