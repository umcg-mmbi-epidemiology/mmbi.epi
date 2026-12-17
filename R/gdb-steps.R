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

#' Steps of an exploration, and their R code
#'
#' The state of an exploration is a list of steps: a start (a table in the
#' database, or a data frame from the R session) followed by joins. Create
#' steps with `gdb_step_start_table()`, `gdb_step_start_data()` and
#' `gdb_step_join()`; run them with `gdb_run_steps()`, or turn them into
#' reproducible R code with `steps_to_code()`. Running that code gives the
#' same result as `gdb_run_steps()`.
#'
#' Every step can keep only some columns (`select`, or `exclude` to drop
#' some) and every database table can be filtered: on a date range
#' (`dates`, see [gdb_dates()]), with a 'dplyr' expression (`filter`) or
#' both. For a join, the filters apply to the added table, before the join.
#'
#' A join has one of two methods:
#'
#' - `"ids"` (in R, via an id list): [gdb_add_table()] fetches the rows that
#'   match the ids of the current result and joins in R. Works after any
#'   step.
#' - `"database"`: the join runs inside the database as part of one 'dbplyr'
#'   query, so large tables never travel as id lists. Only possible when the
#'   start is a database table and all joins before it are in the database
#'   too; that part of the steps is then run as one query in one [gdb_run()].
#'
#' @param table Name of a table in the database.
#' @param select Optional character vector of columns to keep; `NULL` means
#'   all columns. For a join, the key column of `table` is always used.
#' @param exclude Optional character vector of columns to drop.
#' @param filter Optional filter, as a string with a 'dplyr' expression such
#'   as `"loan_Branch == 3"`. It is parsed with [rlang::parse_expr()] and
#'   translated to SQL.
#' @param dates Optional date filter, see [gdb_dates()].
#' @param n Optional maximum number of rows of the start table.
#' @param name Name of the data frame in the R session, used in the code.
#' @param by The key, as in [gdb_add_table()].
#' @param first Optional column of `table`: per key, only the row with the
#'   smallest value of `first` is joined, as in [gdb_join_tbl()].
#' @param type Type of join: `"left"` or `"inner"`.
#' @param method `"ids"` or `"database"`, see above.
#' @return The `gdb_step_*()` functions return a step (a list of class
#'   `gdb_step`).
#' @export
#' @examples
#' steps <- list(
#'   gdb_step_start_table("LOAN", n = 500,
#'                        dates = gdb_dates("loan_OutTime", "2023-03-01", "2023-07-01")),
#'   gdb_step_join("BOOK", by = c(loan_Book = "book_Id"), method = "database",
#'                 exclude = "book_Genre"),
#'   gdb_step_join("AUTHOR", by = c(book_Author = "auth_Id"),
#'                 select = c("auth_Name", "auth_Country")),
#'   gdb_step_join("MEMBER", by = c(loan_Member = "mem_Id"), type = "inner",
#'                 dates = gdb_dates("mem_JoinDate", from = "2020-01-01"))
#' )
#' cat(steps_to_code(steps, db = "demo"))
#'
#' \donttest{
#' if (requireNamespace("RSQLite", quietly = TRUE)) {
#'   gdb_demo(file.path(tempdir(), "gdb_demo_library.sqlite"))
#'   res <- gdb_run_steps(steps, db = "demo")
#'   res2 <- eval(parse(text = steps_to_code(steps, db = "demo")))
#'   identical(as.data.frame(res), as.data.frame(res2))
#' }
#' }
gdb_step_start_table <- function(table, select = NULL, exclude = NULL,
                                 filter = NULL, dates = NULL, n = NULL) {
  if (!is.null(n) && (is.na(n) || n <= 0)) n <- NULL
  structure(list(kind = "start", source = "database", table = table,
                 select = empty_null(select), exclude = empty_null(exclude),
                 filter = check_filter(filter), dates = check_dates(dates),
                 n = if (is.null(n)) NULL else as.integer(n)),
            class = "gdb_step")
}

#' @rdname gdb_step_start_table
#' @export
gdb_step_start_data <- function(name = "x", select = NULL, exclude = NULL) {
  structure(list(kind = "start", source = "data", name = name,
                 select = empty_null(select), exclude = empty_null(exclude)),
            class = "gdb_step")
}

#' @rdname gdb_step_start_table
#' @export
gdb_step_join <- function(table, by, select = NULL, exclude = NULL,
                          filter = NULL, dates = NULL, first = NULL,
                          type = c("left", "inner"),
                          method = c("ids", "database")) {
  structure(list(kind = "join", table = table, by = normalize_by(by),
                 select = empty_null(select), exclude = empty_null(exclude),
                 filter = check_filter(filter), dates = check_dates(dates),
                 first = check_first(first),
                 type = match.arg(type), method = match.arg(method)),
            class = "gdb_step")
}

empty_null <- function(x) if (length(x) == 0) NULL else x

check_filter <- function(filter) {
  if (is.null(filter) || !nzchar(trimws(filter))) {
    return(NULL)
  }
  rlang::parse_expr(filter)  # fail early on bad syntax
  trimws(filter)
}

check_dates <- function(dates) {
  if (!is.null(dates) && !inherits(dates, "gdb_dates")) {
    cli::cli_abort("{.arg dates} must be made with {.fn gdb_dates}.")
  }
  dates
}

#' @export
format.gdb_step <- function(x, ...) {
  cols <- if (!is.null(x$select)) {
    sprintf(", %d column%s", length(x$select), if (length(x$select) == 1) "" else "s")
  } else if (!is.null(x$exclude)) {
    paste0(", without ", paste(x$exclude, collapse = ", "))
  } else {
    ""
  }
  filters <- paste0(
    "",
    if (!is.null(x$dates)) paste0(", ", format(x$dates)),
    if (!is.null(x$filter)) paste0(", filter ", x$filter)
  )
  if (x$kind == "start" && x$source == "data") {
    return(paste0("Start: data frame ", x$name, cols))
  }
  if (x$kind == "start") {
    return(paste0("Start: ", x$table, cols, filters,
                  if (!is.null(x$n)) paste0(", max ", x$n, " rows")))
  }
  if (!is.null(x$first)) {
    filters <- paste0(filters, ", first row per key by ", x$first)
  }
  sprintf("%s join %s by %s = %s%s%s, %s",
          tools::toTitleCase(x$type), x$table, names(x$by), unname(x$by),
          cols, filters,
          if (x$method == "database") "in the database" else "in R (id list)")
}

#' @export
print.gdb_step <- function(x, ...) {
  cat(format(x), "\n", sep = "")
  invisible(x)
}

#' @param steps A list of steps; the first must be a start.
#' @param data The data frame of a `gdb_step_start_data()` start.
#' @param ... Passed on to [gdb_run()] and [gdb_add_table()], such as `db`.
#' @return `gdb_run_steps()` returns the resulting data frame.
#' @rdname gdb_step_start_table
#' @export
gdb_run_steps <- function(steps, data = NULL, ...) {
  res <- gdb_run_steps_all(steps, data = data, ...)
  res[[length(res)]]
}

# Run the steps; returns a list with the result after each step. Steps that
# run as one database query get NULL, except the last of them.
gdb_run_steps_all <- function(steps, data = NULL, ...) {
  k <- check_steps(steps)
  out <- vector("list", length(steps))
  if (steps[[1]]$source == "data") {
    if (is.null(data)) {
      cli::cli_abort("The steps start with a data frame: pass it as {.arg data}.")
    }
    start <- steps[[1]]
    res <- select_tbl(data, start$select, start$exclude, table = start$name)
    out[[1]] <- res
    k <- 1L
  } else {
    res <- gdb_run(child_fn(function(conn, steps) {
      mmbi.epi::gdb_collect(mmbi.epi::gdb_query_steps(conn, steps))
    }), steps = steps[seq_len(k)], ...)
    if (k > 1) {
      last <- steps[[k]]
      attr(res, "gdb_match") <- list(table = last$table, by = last$by,
                                     type = last$type, matched = NA,
                                     total = NA, rate = NA, rows = nrow(res))
    }
    out[[k]] <- res
  }
  for (i in seq_along(steps)[-seq_len(k)]) {
    step <- steps[[i]]
    res <- gdb_add_table(res, step$table, by = step$by, select = step$select,
                         exclude = step$exclude, filter = step$filter,
                         dates = step$dates, first = step$first,
                         type = step$type, ...)
    out[[i]] <- res
  }
  out
}

#' @param conn A connection.
#' @return `gdb_query_steps()` returns the lazy table of a start table and
#'   the joins in the database that directly follow it. It runs in the
#'   separate process.
#' @rdname gdb_step_start_table
#' @keywords internal
#' @export
gdb_query_steps <- function(conn, steps) {
  start <- steps[[1]]
  qry <- gdb_tbl(conn, start$table)
  qry <- filter_tbl(qry, start$filter, start$dates, start$table)
  qry <- select_tbl(qry, start$select, start$exclude, table = start$table)
  if (!is.null(start$n)) {
    qry <- utils::head(qry, start$n)
  }
  for (step in steps[-1]) {
    qry <- gdb_join_tbl(qry, step$table, by = step$by, select = step$select,
                        exclude = step$exclude, filter = step$filter,
                        dates = step$dates, first = step$first,
                        type = step$type)
  }
  qry
}

#' @param data_name Name of the data frame of a `gdb_step_start_data()`
#'   start in the code; defaults to the name stored in the step.
#' @param db Optional database type to write into the code, such as
#'   `"demo"`.
#' @param result Name of the result in the code.
#' @return `steps_to_code()` returns the code as one string.
#' @rdname gdb_step_start_table
#' @export
steps_to_code <- function(steps, data_name = NULL, db = NULL, result = "res") {
  k <- check_steps(steps)
  start <- steps[[1]]
  db_arg <- if (!is.null(db)) paste0("db = ", deparse1(db))
  lines <- "library(mmbi.epi)"

  if (start$source == "data") {
    pipe <- c(data_name %||% start$name, select_code(start))
    lines <- c(lines, "", paste0(result, " <- ", pipe[1],
                                 if (length(pipe) > 1) " |>"),
               if (length(pipe) > 1) paste0("  ", pipe[-1]))
  } else {
    pipe <- c("conn", sprintf("gdb_tbl(%s)", deparse1(start$table)))
    run_args <- character()
    if (!is.null(start$dates)) {
      pipe <- c(pipe, dates_code(start$dates))
      run_args <- c(
        if (!is.null(start$dates$from)) paste0("from = ", deparse1(start$dates$from)),
        if (!is.null(start$dates$to)) paste0("to = ", deparse1(start$dates$to))
      )
    }
    if (!is.null(start$filter)) {
      pipe <- c(pipe, sprintf("dplyr::filter(%s)", start$filter))
    }
    pipe <- c(pipe, select_code(start))
    if (!is.null(start$n)) {
      pipe <- c(pipe, sprintf("utils::head(%d)", start$n))
    }
    for (step in steps[seq_len(k)][-1]) {
      pipe <- c(pipe, call_code("gdb_join_tbl", join_args(step)))
    }
    pipe <- c(pipe, "gdb_collect()")
    pipe <- paste0(pipe, c(rep(" |>", length(pipe) - 1), ""))
    fn_args <- paste(c("conn", sub(" = .*", "", run_args)), collapse = ", ")
    lines <- c(
      lines, "",
      sprintf("%s <- gdb_run(function(%s) {", result, fn_args),
      # first line of the pipe indented by 2 spaces, the rest by 4
      indent(pipe, c("  ", rep("    ", length(pipe) - 1))),
      if (length(c(run_args, db_arg))) {
        paste0("}, ", paste(c(run_args, db_arg), collapse = ", "), ")")
      } else {
        "})"
      }
    )
  }

  for (step in steps[-seq_len(max(k, 1L))]) {
    lines <- c(lines, "", paste0(
      result, " <- ",
      call_code("gdb_add_table", c(result, join_args(step), db_arg))
    ))
  }
  paste0(paste(lines, collapse = "\n"), "\n")
}

# Indent each line of a (possibly multi-line) string.
indent <- function(x, prefix) {
  unlist(Map(function(line, p) gsub("\n", paste0("\n", p), paste0(p, line)),
             x, prefix), use.names = FALSE)
}

# A call, wrapped at 78 characters with continuation lines indented by 2
# spaces; an argument that spans lines starts on a line of its own.
call_code <- function(fun, args, width = 78) {
  lines <- paste0(fun, "(")
  for (i in seq_along(args)) {
    arg <- paste0(args[i], if (i < length(args)) "," else ")")
    last <- lines[length(lines)]
    fits <- !grepl("\n", arg) &&
      nchar(last) + nchar(arg) + 1 <= width
    if (fits) {
      sep <- if (grepl("[(]$", last)) "" else " "
      lines[length(lines)] <- paste0(last, sep, arg)
    } else {
      lines <- c(lines, paste0("  ", gsub("\n", "\n  ", arg)))
    }
  }
  paste(lines, collapse = "\n")
}

# The filter() lines of a date filter, in the style of
#   loan_OutTime >= !!datetime_to_oracle_julian(as.Date(from))
dates_code <- function(dates) {
  col <- name_code(dates$column)
  bound <- function(arg) {
    if (dates$julian) sprintf("!!datetime_to_oracle_julian(as.Date(%s))", arg)
    else sprintf("!!as.Date(%s)", arg)
  }
  conds <- c(
    if (!is.null(dates$from)) paste(col, ">=", bound("from")),
    if (!is.null(dates$to)) paste(col, "<", bound("to"))
  )
  paste0("dplyr::filter(\n  ", paste(conds, collapse = ",\n  "), "\n)")
}

# The select() line of a step, or nothing.
select_code <- function(step) {
  if (!is.null(step$select)) {
    sprintf("dplyr::select(%s)", paste(name_code(step$select), collapse = ", "))
  } else if (!is.null(step$exclude)) {
    sprintf("dplyr::select(-c(%s))", paste(name_code(step$exclude), collapse = ", "))
  }
}

name_code <- function(x) {
  vapply(x, function(nm) deparse1(as.name(nm), backtick = TRUE), "", USE.NAMES = FALSE)
}

# Arguments of gdb_join_tbl() / gdb_add_table() for a join step.
join_args <- function(step) {
  c(
    deparse1(step$table),
    paste0("by = c(", name_code(names(step$by)), " = ", deparse1(unname(step$by)), ")"),
    if (!is.null(step$select)) paste0("select = ", code_vec(step$select)),
    if (!is.null(step$exclude)) paste0("exclude = ", code_vec(step$exclude)),
    if (!is.null(step$filter)) paste0("filter = ", deparse1(step$filter)),
    if (!is.null(step$dates)) paste0("dates = ", gdb_dates_code(step$dates)),
    if (!is.null(step$first)) paste0("first = ", deparse1(step$first)),
    paste0("type = ", deparse1(step$type))
  )
}

gdb_dates_code <- function(dates) {
  paste0(
    "gdb_dates(", deparse1(dates$column),
    if (!is.null(dates$from)) paste0(", from = ", deparse1(dates$from)),
    if (!is.null(dates$to)) paste0(", to = ", deparse1(dates$to)),
    if (!dates$julian) ", julian = FALSE",
    ")"
  )
}

code_vec <- function(x) {
  if (length(x) == 1) deparse1(x) else paste0("c(", paste(vapply(x, deparse1, ""), collapse = ", "), ")")
}

# Check the steps; returns the number of steps that run as one database
# query (0 when the start is a data frame).
check_steps <- function(steps) {
  if (length(steps) == 0 || !identical(steps[[1]]$kind, "start")) {
    cli::cli_abort("The first step must be a start.")
  }
  if (any(vapply(steps[-1], function(s) !identical(s$kind, "join"), TRUE))) {
    cli::cli_abort("Only the first step can be a start.")
  }
  method <- vapply(steps[-1], function(s) s$method, "")
  if (steps[[1]]$source == "data") {
    k <- 0L
  } else {
    k <- 1L + if (length(method)) sum(cumprod(method == "database")) else 0L
  }
  if (any(method[seq_along(method) >= k] == "database")) {
    cli::cli_abort(c(
      "A join in the database is only possible right after a database start or another join in the database.",
      i = "Use {.code method = \"ids\"} for the other joins."
    ))
  }
  k
}
