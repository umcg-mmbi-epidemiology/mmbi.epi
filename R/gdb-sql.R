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

#' Collect a query and keep its SQL
#'
#' `gdb_collect()` is [dplyr::collect()] that remembers the SQL statement
#' sent to the database: the result gets it in the attribute `"gdb_sql"`.
#' When the database refuses the query, the error shows the SQL too (and
#' keeps it in the field `sql` of the error), so it can be debugged.
#' [gdb_explore()] shows the SQL of every step in the *Steps* tab.
#'
#' `gdb_sql()` returns the SQL stored with a result, or in an error.
#'
#' @param qry A lazy table, such as the result of [gdb_tbl()].
#' @return `gdb_collect()` returns a data frame with attribute `"gdb_sql"`.
#'   `gdb_sql()` returns a character vector (more than one statement when the
#'   rows were fetched in chunks, as by [gdb_fetch_by_ids()]), or `NULL`.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("RSQLite", quietly = TRUE)) {
#'   gdb_demo(file.path(tempdir(), "gdb_demo_library.sqlite"))
#'   res <- gdb_run(function(conn) {
#'     conn |> gdb_tbl("BOOK") |> utils::head(5) |> gdb_collect()
#'   }, db = "demo")
#'   cat(gdb_sql(res), "\n")
#'
#'   err <- tryCatch(
#'     gdb_run(function(conn) {
#'       # SQL that the database refuses
#'       conn |> gdb_tbl("BOOK") |> dplyr::filter(dplyr::sql("no_such_column = 1")) |>
#'         gdb_collect()
#'     }, db = "demo"),
#'     error = function(e) e
#'   )
#'   cat(gdb_sql(err))
#' }
#' }
gdb_collect <- function(qry) {
  sql <- paste(as.character(dbplyr::sql_render(qry)), collapse = "\n")
  res <- tryCatch(dplyr::collect(qry), error = function(e) {
    sql_abort("The database could not run the query.", sql, e)
  })
  attr(res, "gdb_sql") <- sql
  res
}

#' @param x A result of `gdb_collect()`, [gdb_add_table()] or
#'   [gdb_run_steps()], or an error.
#' @rdname gdb_collect
#' @export
gdb_sql <- function(x) {
  if (inherits(x, "condition")) {
    while (!is.null(x)) {
      if (!is.null(x$sql)) return(x$sql)
      x <- x$parent
    }
    return(NULL)
  }
  attr(x, "gdb_sql", exact = TRUE)
}

# Stop with an error that shows the SQL and keeps it in the field `sql`.
# The message of the database is part of the message (not only of the
# parent), so it survives the way back from a separate process.
sql_abort <- function(msg, sql, error) {
  db_msg <- error_message(error)
  shown <- if (nchar(sql) > 2000) paste0(substr(sql, 1, 2000), "\n...") else sql
  cli::cli_abort(
    c(msg, x = "{db_msg}", i = "SQL sent to the database:", " " = "{shown}"),
    sql = sql, class = "gdb_sql_error", call = NULL
  )
}

# How table names are quoted: "always" (default) by the dialect of the
# connection, "auto" only when needed, "never".
quote_mode <- function() {
  match.arg(getOption("gdb.quote_tables", "always"),
            c("always", "auto", "never"))
}

# A name without the double quotes around it, if any.
unquote <- function(x) {
  ifelse(grepl('^".+"$', x),
         gsub('""', '"', substr(x, 2, nchar(x) - 1), fixed = TRUE), x)
}

# How a table is written in SQL: `schema.table`, with double quotes around a
# name that is not a plain identifier (such as `Order-Line` or a name with a
# space), or around every name with options(gdb.quote_tables =
# "always"). "never" never quotes. A name that is already in double quotes,
# such as '"Order"', is kept as it is.
table_sql <- function(table_name, schema) {
  mode <- quote_mode()
  quote <- function(x) {
    plain <- grepl("^[A-Za-z_][A-Za-z0-9_]*$", x)
    done <- grepl('^".+"$', x)
    quoted <- paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\"")
    out <- if (mode == "always") quoted
           else if (mode == "never") x
           else ifelse(plain, x, quoted)
    ifelse(done, x, out)
  }
  paste(quote(c(schema, table_name)), collapse = ".")
}
