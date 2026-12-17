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

#' Filter a table on a date range
#'
#' `gdb_dates()` describes a date filter: rows with `column >= from` and
#' `column < to` (so `to` itself is not included). Many databases store dates
#' and times as Julian days (numbers, see [datetime_to_oracle_julian()]);
#' with `julian = TRUE` the dates are converted to Julian days first, as in
#'
#' ```r
#' dplyr::filter(
#'   loan_OutTime >= !!datetime_to_oracle_julian(as.Date(from)),
#'   loan_OutTime < !!datetime_to_oracle_julian(as.Date(to))
#' )
#' ```
#'
#' With `julian = FALSE` the column is compared with the dates themselves
#' (for columns of a date or timestamp type).
#'
#' Use the result as the `dates` argument of [gdb_add_table()],
#' [gdb_join_tbl()], [gdb_fetch_by_ids()] and the `gdb_step_*()` functions.
#'
#' @param column Name of the date column (matched case-insensitively).
#' @param from First date to include, or `NULL` for no lower bound. Anything
#'   [as.Date()] understands, such as `"2023-01-01"`.
#' @param to First date *not* to include, or `NULL` for no upper bound.
#' @param julian Is the column stored as Julian days?
#' @return A `gdb_dates` object.
#' @export
#' @examples
#' gdb_dates("loan_OutTime", from = "2023-01-01", to = "2023-02-01")
gdb_dates <- function(column, from = NULL, to = NULL, julian = TRUE) {
  if (!is.character(column) || length(column) != 1 || !nzchar(column)) {
    cli::cli_abort("{.arg column} must be one column name.")
  }
  as_day <- function(x) {
    if (is.null(x) || length(x) == 0 || is.na(x) || identical(x, "")) {
      return(NULL)
    }
    format(as.Date(x))
  }
  from <- as_day(from)
  to <- as_day(to)
  if (is.null(from) && is.null(to)) {
    cli::cli_abort("Give {.arg from}, {.arg to} or both.")
  }
  structure(list(column = column, from = from, to = to,
                 julian = isTRUE(julian)),
            class = "gdb_dates")
}

#' @export
format.gdb_dates <- function(x, ...) {
  paste0(
    x$column,
    if (!is.null(x$from)) paste0(" >= ", x$from),
    if (!is.null(x$from) && !is.null(x$to)) " and",
    if (!is.null(x$to)) paste0(" < ", x$to),
    if (x$julian) " (Julian days)"
  )
}

#' @export
print.gdb_dates <- function(x, ...) {
  cat("<gdb_dates> ", format(x), "\n", sep = "")
  invisible(x)
}

# The value a date is compared with.
date_bound <- function(x, julian) {
  d <- as.Date(x)
  if (julian) datetime_to_oracle_julian(d) else d
}

# Apply a date filter and a filter expression (a string) to a lazy table
# or a data frame.
filter_tbl <- function(tbl, filter = NULL, dates = NULL, table = "the table") {
  if (!is.null(dates)) {
    col <- rlang::sym(match_names(dates$column, colnames(tbl), table))
    conds <- list()
    if (!is.null(dates$from)) {
      conds <- c(conds, rlang::expr(!!col >= !!date_bound(dates$from, dates$julian)))
    }
    if (!is.null(dates$to)) {
      conds <- c(conds, rlang::expr(!!col < !!date_bound(dates$to, dates$julian)))
    }
    tbl <- dplyr::filter(tbl, !!!conds)
  }
  if (!is.null(filter) && nzchar(trimws(filter))) {
    tbl <- dplyr::filter(tbl, !!rlang::parse_expr(filter))
  }
  tbl
}

# The columns to keep of `available`, from `select` (columns to keep, in
# that order) or `exclude` (columns to drop); the columns in `always` are
# kept too, in front.
keep_columns <- function(available, select = NULL, exclude = NULL,
                         always = character(), table = "the table") {
  keep <- available
  if (!is.null(select)) {
    keep <- match_names(select, available, table)
  }
  if (!is.null(exclude)) {
    keep <- setdiff(keep, match_names(exclude, available, table))
  }
  unique(c(setdiff(always, keep), keep))
}

# Keep only some columns of a lazy table or a data frame.
select_tbl <- function(tbl, select = NULL, exclude = NULL,
                       always = character(), table = "the table") {
  if (is.null(select) && is.null(exclude)) {
    return(tbl)
  }
  keep <- keep_columns(colnames(tbl), select, exclude, always, table)
  dplyr::select(tbl, dplyr::all_of(keep))
}

# Columns of a table whose values are probably Julian days: numeric columns
# with a date-like name and all values between 1900 and 2100.
julian_columns <- function(x, pattern = getOption("gdb.date_pattern",
                                                   "(time|date)")) {
  names(x)[vapply(names(x), function(nm) {
    v <- x[[nm]]
    if (!is.numeric(v) || !grepl(pattern, nm, ignore.case = TRUE)) {
      return(FALSE)
    }
    in_julian_range(v[!is.na(v)])
  }, logical(1))]
}

# Keep, for each value of `key`, only the rows with the smallest value of
# column `first` (all of them on a tie; rows where `first` is NA never). On
# a lazy table this is a GROUP BY with MIN() joined back to the table, so the
# database needs no window functions.
first_rows_tbl <- function(tbl, key, first, table = "the table") {
  first <- match_names(first, colnames(tbl), table)
  mins <- tbl |>
    dplyr::group_by(.data[[key]]) |>
    dplyr::summarise(gdb_first_ = min(.data[[first]], na.rm = TRUE),
                     .groups = "drop")
  dplyr::inner_join(tbl, mins,
                    by = stats::setNames(c(key, "gdb_first_"), c(key, first)))
}

check_first <- function(first) {
  # "" is the choice "(all rows)" of the app
  if (is.character(first) && length(first) == 1 && !is.na(first) &&
      !nzchar(first)) {
    return(NULL)
  }
  first <- empty_null(first)
  if (!is.null(first) && (!is.character(first) || length(first) != 1 ||
                          is.na(first))) {
    cli::cli_abort("{.arg first} must be one column name.")
  }
  first
}
