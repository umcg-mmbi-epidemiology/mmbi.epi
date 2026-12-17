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

#' Fetch only the rows of a table that match given ids
#'
#' Use this to build an analysis step by step with local data frames: fetch
#' table 1 first and inspect it, then fetch only the matching rows of table 2
#' and join locally with [dplyr::left_join()].
#'
#' The ids are sent as `WHERE <column> IN (...)`, in chunks of `chunk_size`
#' values, so long id lists do not create one huge statement. Column names
#' are matched case-insensitively against their spelling in the database
#' (so `"BOOK_ID"` also finds `book_Id`); the result uses the spelling in the
#' database, so join keys line up. Data are collected as they are, without
#' conversions.
#'
#' With hundreds of thousands of ids the many `IN` queries get slow; then
#' join inside the database instead, in one [gdb_run()] (see the examples).
#'
#' @param table Table name, as in [gdb_tbl()].
#' @param column Column in `table` to match the ids against.
#' @param ids Vector of ids. `NA` and duplicates are removed. Without any
#'   ids left, an empty data frame with the columns of the table is returned.
#' @param select Optional character vector of columns to return; `column` is
#'   always included.
#' @param exclude Optional character vector of columns not to return.
#' @param filter Optional filter on the table, as a string with a 'dplyr'
#'   expression such as `"book_Year >= 2000"`.
#' @param dates Optional date filter on the table, see [gdb_dates()].
#' @param first Optional column: per id, only the row with the smallest value
#'   of `first`, as in [gdb_join_tbl()]. Each query does this for its own
#'   ids, in the database.
#' @param chunk_size Maximum number of ids per query.
#' @param schema Database schema, as in [gdb_tbl()].
#' @param ... Passed on to [gdb_run()], such as `db`.
#' @return A data frame.
#' @importFrom rlang .data !!
#' @export
#' @examples
#' \dontrun{
#' loans <- gdb_run(function(conn, from) {
#'   conn |>
#'     gdb_tbl("LOAN") |>
#'     dplyr::filter(loan_OutTime >= !!from) |>
#'     dplyr::select(loan_Id, loan_Book, loan_OutTime) |>
#'     dplyr::collect()
#' }, from = as.POSIXct("2025-01-01"))
#'
#' books <- gdb_fetch_by_ids("BOOK", "BOOK_ID", ids = loans$loan_Book,
#'                           select = c("book_Title", "book_Author"))
#'
#' result <- loans |>
#'   dplyr::left_join(books, by = c("loan_Book" = "book_Id"))
#'
#' # large tables: write the steps as functions and join in the database
#' q_loans <- function(conn) conn |> gdb_tbl("LOAN") |>
#'   dplyr::select(loan_Id, loan_Book)
#' q_books <- function(conn) conn |> gdb_tbl("BOOK") |>
#'   dplyr::select(book_Id, book_Title)
#'
#' result <- gdb_run(function(conn, q1, q2) {
#'   dplyr::left_join(q1(conn), q2(conn), by = c("loan_Book" = "book_Id")) |>
#'     dplyr::collect()
#' }, q1 = q_loans, q2 = q_books)
#' }
gdb_fetch_by_ids <- function(table, column, ids, select = NULL,
                             exclude = NULL, filter = NULL, dates = NULL,
                             first = NULL, chunk_size = 1000,
                             schema = getOption("gdb.schema", "PUB"),
                             ...) {
  ids <- unique(ids[!is.na(ids)])
  if (inherits(ids, "integer64")) {
    # integer64 is not translated reliably to SQL; exact up to 2^53
    ids <- as.numeric(ids)
  }
  if (length(ids) == 0) {
    cli::cli_warn("No ids to look up (empty, or only {.val NA}): fetching no rows.")
  }
  chunks <- unname(split(ids, ceiling(seq_along(ids) / chunk_size)))

  parts <- gdb_run(child_fn(function(conn, ...) mmbi.epi::gdb_fetch_chunks(conn, ...)),
                   table = table, column = column, chunks = chunks,
                   select = select, exclude = exclude, filter = filter,
                   dates = dates, first = check_first(first), schema = schema,
                   ...)

  sql <- unlist(lapply(parts, gdb_sql))
  out <- dplyr::bind_rows(parts)
  attr(out, "gdb_sql") <- sql
  cli::cli_inform("Fetched {nrow(out)} row{?s} from {table} for {length(ids)} id{?s} in {length(chunks)} quer{?y/ies}.")
  out
}

#' Fetch chunks of ids (internal)
#'
#' The part of [gdb_fetch_by_ids()] that runs in the separate process.
#'
#' @param conn Connection.
#' @param table,column,select,exclude,filter,dates,first,schema As in
#'   [gdb_fetch_by_ids()].
#' @param chunks List of id vectors. An empty list fetches no rows, but
#'   returns the columns.
#' @return A list of data frames, one per chunk.
#' @keywords internal
#' @export
gdb_fetch_chunks <- function(conn, table, column, chunks, select = NULL,
                             exclude = NULL, filter = NULL, dates = NULL,
                             first = NULL,
                             schema = getOption("gdb.schema", "PUB")) {
  tbl0 <- gdb_tbl(conn, table, schema = schema)
  column <- match_names(column, colnames(tbl0), table)
  tbl0 <- filter_tbl(tbl0, filter, dates, table)
  if (!is.null(first)) {
    first <- match_names(first, colnames(tbl0), table)
  }
  query <- function(q) {
    if (!is.null(first)) {
      q <- first_rows_tbl(q, column, first, table)
    }
    select_tbl(q, select, exclude, always = column, table = table)
  }
  if (length(chunks) == 0) {
    return(list(gdb_collect(query(dplyr::filter(tbl0, 0L == 1L)))))
  }
  lapply(chunks, function(x) {
    # the ids first, so the GROUP BY of `first` only sees these rows
    tbl0 |>
      dplyr::filter(.data[[column]] %in% !!x) |>
      query() |>
      gdb_collect()
  })
}
