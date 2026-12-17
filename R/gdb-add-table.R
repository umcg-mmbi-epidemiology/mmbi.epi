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

#' Add the matching rows of a database table to a data frame
#'
#' `gdb_add_table()` takes the ids in the key column of a local data frame,
#' fetches only the matching rows of `table` with [gdb_fetch_by_ids()] and
#' joins them to `x` locally. Call it again on the result to add the next
#' table: any column of the result, also one added by an earlier step, can be
#' the key. The same table can be added more than once (for example `BRANCH`
#' via `loan_Branch` and via `mem_Branch`).
#'
#' Added columns whose names are already in `x` get the suffix
#' `_<table>` (and a number if that is taken too). A message reports how
#' many rows of `x` found a match (the match rate); the same numbers are
#' stored in the attribute `"gdb_match"` of the result.
#'
#' @param x A data frame.
#' @param table Name of the table to add.
#' @param by The key: `c(x_column = "table_column")`, or one name that is the
#'   same in both. The name in `table` is matched case-insensitively.
#' @param select Optional character vector of columns of `table` to add. `NULL`
#'   adds all columns.
#' @param exclude Optional character vector of columns of `table` not to add.
#' @param filter Optional filter on `table` before the join, as a string with
#'   a 'dplyr' expression such as `"book_Year >= 2000"`. With a left join,
#'   rows of `x` whose match is filtered out get `NA`.
#' @param dates Optional date filter on `table` before the join, see
#'   [gdb_dates()].
#' @param first Optional column of `table`: per key, only the row with the
#'   smallest value of `first`, as in [gdb_join_tbl()].
#' @param type Type of join: `"left"` keeps all rows of `x`, `"inner"` only
#'   the rows with a match.
#' @param chunk_size,schema As in [gdb_fetch_by_ids()].
#' @param ... Passed on to [gdb_run()], such as `db`.
#' @return The joined data frame, with attribute `"gdb_match"`: a list with
#'   `table`, `by`, `type`, `matched` (rows of `x` with a match), `total`
#'   (rows of `x`), `rate` and `rows` (rows of the result).
#' @seealso [gdb_suggest_keys()] to find the key, [steps_to_code()] to write
#'   a series of steps as code, [gdb_explore()] to do it in an app.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("RSQLite", quietly = TRUE)) {
#'   gdb_demo(file.path(tempdir(), "gdb_demo_library.sqlite"))
#'   loans <- gdb_run(function(conn) {
#'     conn |> gdb_tbl("LOAN") |> utils::head(200) |> dplyr::collect()
#'   }, db = "demo")
#'   res <- loans |>
#'     gdb_add_table("BOOK", by = c(loan_Book = "book_Id"), db = "demo") |>
#'     gdb_add_table("AUTHOR", by = c(book_Author = "auth_Id"), db = "demo")
#'   attr(res, "gdb_match")
#' }
#' }
gdb_add_table <- function(x, table, by, select = NULL, exclude = NULL,
                          filter = NULL, dates = NULL, first = NULL,
                          type = c("left", "inner"),
                          chunk_size = 1000,
                          schema = getOption("gdb.schema", "PUB"),
                          ...) {
  type <- match.arg(type)
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be a data frame.")
  }
  by <- normalize_by(by)
  x_key <- names(by)
  if (!x_key %in% names(x)) {
    cli::cli_abort("Column {.val {x_key}} is not in {.arg x}.")
  }

  y <- gdb_fetch_by_ids(table, unname(by), ids = x[[x_key]], select = select,
                        exclude = exclude, filter = filter, dates = dates,
                        first = first, chunk_size = chunk_size,
                        schema = schema, ...)
  y_key <- match_names(unname(by), names(y), table)

  keys <- align_keys(x[[x_key]], y[[y_key]])
  x[[x_key]] <- keys$x
  y[[y_key]] <- keys$y

  others <- setdiff(names(y), y_key)
  names(y)[match(others, names(y))] <- dedupe_names(others, names(x),
                                                     paste0("_", table))

  join <- switch(type, left = dplyr::left_join, inner = dplyr::inner_join)
  res <- join(x, y, by = stats::setNames(y_key, x_key),
              relationship = "many-to-many")

  matched <- sum(!is.na(keys$x) & keys$x %in% keys$y)
  total <- nrow(x)
  info <- list(table = table, by = stats::setNames(y_key, x_key), type = type,
               matched = matched, total = total,
               rate = if (total > 0) matched / total else NA_real_,
               rows = nrow(res))
  attr(res, "gdb_match") <- info
  attr(res, "gdb_sql") <- gdb_sql(y)
  cli::cli_inform(match_text(info))
  res
}

# One line about a join, for messages and the app.
match_text <- function(info) {
  if (is.null(info)) {
    return("")
  }
  if (is.na(info$matched)) {
    return(sprintf("%s (%s join in the database): %s rows.",
                   info$table, info$type, format(info$rows, big.mark = ",")))
  }
  sprintf("%s: %s of %s rows matched (%s); %s join gave %s rows.",
          info$table,
          format(info$matched, big.mark = ","),
          format(info$total, big.mark = ","),
          if (is.na(info$rate)) "-" else sprintf("%.1f%%", 100 * info$rate),
          info$type, format(info$rows, big.mark = ","))
}

# Give two key columns types that can be joined: integer64 becomes double,
# and a character key turns the other one into character too.
align_keys <- function(x, y) {
  fix64 <- function(v) {
    if (inherits(v, "integer64")) {
      rlang::check_installed("bit64")
      v <- as.numeric(v)
    }
    v
  }
  x <- fix64(x)
  y <- fix64(y)
  if (is.factor(x)) x <- as.character(x)
  if (is.factor(y)) y <- as.character(y)
  if (is.character(x) != is.character(y)) {
    x <- as.character(x)
    y <- as.character(y)
  }
  list(x = x, y = y)
}
