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

#' Read steps back from R code
#'
#' `steps_from_code()` is the reverse of [steps_to_code()]: it turns R code
#' of the same form back into steps, so the code can be edited (by hand, or
#' in the *R code* tab of [gdb_explore()]) and run again as steps. The code
#' is never run: it is parsed, and only literal values (strings, numbers,
#' `c()`, `as.Date()` and [gdb_dates()]) are read from it.
#'
#' The code may contain, in this order:
#'
#' 1. optionally `library(mmbi.epi)`;
#' 2. a start: either `res <- gdb_run(function(conn, ...) { conn |>
#'    gdb_tbl("TABLE") |> ... |> gdb_collect() }, ...)` or
#'    `res <- data_name`, optionally followed by `|> dplyr::select(...)`;
#' 3. any number of `res <- gdb_add_table(res, ...)`.
#'
#' Inside `gdb_run()` the pipe may contain, in this order: `dplyr::filter()`
#' (date conditions in the form written by `steps_to_code()` become a date
#' filter; other conditions a filter expression), `dplyr::select()` (columns
#' to keep, or `-c(...)` for columns to drop), `utils::head(n)` and
#' [gdb_join_tbl()] calls. The `dplyr::` and `utils::` prefixes are optional;
#' the result may have any name, as long as it is the same everywhere.
#' Anything else gives an error that says what is not supported.
#'
#' @param code R code, as one string or a character vector of lines.
#' @param data_name Name of the data frame a data start may refer to; `NULL`
#'   allows any name.
#' @return A list of steps, as for [gdb_run_steps()].
#' @seealso [steps_to_code()]
#' @export
#' @examples
#' steps <- list(
#'   gdb_step_start_table("LOAN", n = 100,
#'                        dates = gdb_dates("loan_OutTime", "2023-01-01", "2023-02-01")),
#'   gdb_step_join("BOOK", by = c(loan_Book = "book_Id"), method = "database"),
#'   gdb_step_join("AUTHOR", by = c(book_Author = "auth_Id"), exclude = "auth_Country")
#' )
#' code <- steps_to_code(steps, db = "demo")
#' code <- sub("utils::head(100)", "utils::head(500)", code, fixed = TRUE)
#' steps_from_code(code)
steps_from_code <- function(code, data_name = NULL) {
  code <- paste(code, collapse = "\n")
  exprs <- tryCatch(parse(text = code, keep.source = FALSE),
                    error = function(e) code_abort("The code has a syntax error: {conditionMessage(e)}"))
  result <- NULL
  steps <- list()
  for (ex in as.list(exprs)) {
    if (is_call_to(ex, "library")) {
      next
    }
    if (!(is.call(ex) && (identical(ex[[1]], as.name("<-")) ||
                          identical(ex[[1]], as.name("="))) && is.name(ex[[2]]))) {
      code_abort("Each statement must be {.code res <- ...}; not supported: {.code {code_line(ex)}}.")
    }
    name <- as.character(ex[[2]])
    rhs <- ex[[3]]
    if (is.null(result)) {
      result <- name
      steps <- parse_start(rhs, data_name)
    } else {
      if (name != result) {
        code_abort("Every step must assign to {.code {result}}, not {.code {name}}.")
      }
      if (!is_call_to(rhs, "gdb_add_table")) {
        code_abort("After the start, only {.code {result} <- gdb_add_table({result}, ...)} is supported; not {.code {code_line(rhs)}}.")
      }
      steps <- c(steps, list(parse_add_table(rhs, result)))
    }
  }
  if (length(steps) == 0) {
    code_abort("The code has no start: {.code res <- gdb_run(...)} or {.code res <- <data frame>}.")
  }
  check_steps(steps)
  steps
}

code_abort <- function(msg, .envir = parent.frame()) {
  cli::cli_abort(msg, .envir = .envir, call = NULL, class = "gdb_code_error")
}

code_line <- function(ex) {
  line <- paste(deparse(ex, width.cutoff = 60L), collapse = " ")
  if (nchar(line) > 70) paste0(substr(line, 1, 67), "...") else line
}

# Is `ex` a call to `fun`, with or without a package prefix?
is_call_to <- function(ex, fun) {
  is.call(ex) && identical(call_name(ex), fun)
}

# The name of the function of a call, without `pkg::`.
call_name <- function(ex) {
  f <- ex[[1]]
  if (is.call(f) && (identical(f[[1]], as.name("::")) ||
                     identical(f[[1]], as.name(":::")))) {
    f <- f[[3]]
  }
  if (is.name(f)) as.character(f) else ""
}

# The value of a literal: a constant, c(), as.Date() or gdb_dates().
literal <- function(ex) {
  if (is.null(ex) || (is.atomic(ex) && length(ex) == 1)) {
    return(ex)
  }
  if (is.call(ex) && identical(ex[[1]], as.name("-")) && length(ex) == 2 &&
      is.numeric(ex[[2]])) {
    return(-ex[[2]])
  }
  fun <- if (is.call(ex)) call_name(ex) else ""
  if (fun %in% c("c", "as.Date", "gdb_dates")) {
    args <- lapply(as.list(ex)[-1], literal)
    f <- switch(fun, c = c, as.Date = as.Date, gdb_dates = gdb_dates)
    return(do.call(f, args))
  }
  code_abort("Only literal values are supported here, not {.code {code_line(ex)}}.")
}

# Match the arguments of a call to `fun` and read them as literals.
literal_args <- function(ex, fun, allowed) {
  matched <- tryCatch(match.call(fun, ex),
                      error = function(e) code_abort("Arguments not understood in {.code {code_line(ex)}}: {conditionMessage(e)}"))
  args <- as.list(matched)[-1]
  bad <- setdiff(names(args), allowed)
  if (length(bad)) {
    code_abort("Not supported in {.code {call_name(ex)}()}: {.arg {bad}}.")
  }
  args
}

# res <- data_name, or data_name |> dplyr::select(...)
# res <- gdb_run(function(conn, ...) { ... }, ...)
parse_start <- function(ex, data_name) {
  if (is_call_to(ex, "gdb_run")) {
    return(parse_gdb_run(ex))
  }
  sel <- NULL
  if (is_call_to(ex, "select")) {
    sel <- parse_select(ex)
    ex <- ex[[2]]
  }
  if (!is.name(ex)) {
    code_abort("The start must be {.code gdb_run(...)} or a data frame; not {.code {code_line(ex)}}.")
  }
  name <- as.character(ex)
  if (!is.null(data_name) && name != data_name) {
    code_abort("The code starts from {.code {name}}, but the data frame is {.code {data_name}}.")
  }
  list(gdb_step_start_data(name, select = sel$select, exclude = sel$exclude))
}

parse_gdb_run <- function(ex) {
  args <- as.list(ex)[-1]
  if (length(args) == 0) {
    code_abort("{.code gdb_run()} needs a function.")
  }
  fn <- args[[1]]
  if (!is.null(names(args)) && nzchar(names(args)[1]) && names(args)[1] != "f") {
    code_abort("The function must be the first argument of {.code gdb_run()}.")
  }
  if (!is.call(fn) || !identical(fn[[1]], as.name("function"))) {
    code_abort("The first argument of {.code gdb_run()} must be {.code function(conn, ...) ...}.")
  }
  # values of the other arguments, such as from and to
  values <- lapply(args[-1], literal)
  bad <- setdiff(names(values), c("from", "to", "db"))
  if (length(bad)) {
    code_abort("Not supported in {.code gdb_run()}: {.arg {bad}}.")
  }
  body <- fn[[3]]
  if (is.call(body) && identical(body[[1]], as.name("{"))) {
    if (length(body) != 2) {
      code_abort("The function in {.code gdb_run()} must contain only the pipe.")
    }
    body <- body[[2]]
  }
  conn <- names(fn[[2]])[1]
  parse_pipe(body, conn, values)
}

# Unwind conn |> gdb_tbl() |> ... |> gdb_collect() into its calls.
parse_pipe <- function(ex, conn, values) {
  ops <- list()
  while (is.call(ex) && !is_call_to(ex, "gdb_tbl")) {
    if (length(ex) < 2) {
      code_abort("Not supported in the pipe: {.code {code_line(ex)}}.")
    }
    ops <- c(list(ex), ops)
    ex <- ex[[2]]
  }
  if (!is_call_to(ex, "gdb_tbl") || !identical(ex[[2]], as.name(conn))) {
    code_abort("The pipe must start with {.code {conn} |> gdb_tbl(\"TABLE\")}.")
  }
  tbl_args <- literal_args(ex, gdb_tbl, c("con", "table_name"))
  table <- literal(tbl_args$table_name)

  names_ops <- vapply(ops, call_name, "")
  if (length(names_ops) && names_ops[length(names_ops)] %in% c("collect", "gdb_collect")) {
    ops <- ops[-length(ops)]
    names_ops <- names_ops[-length(names_ops)]
  }
  # the order in which the steps apply them
  rank <- c(filter = 1, select = 2, head = 3, gdb_join_tbl = 4)
  unknown <- setdiff(names_ops, names(rank))
  if (length(unknown)) {
    code_abort("Not supported in the pipe: {.fn {unknown}}. Supported: filter(), select(), head(), gdb_join_tbl() and gdb_collect() or collect() at the end.")
  }
  r <- rank[names_ops]
  if (is.unsorted(r) || sum(names_ops == "select") > 1 || sum(names_ops == "head") > 1) {
    code_abort("The pipe must have filter(), then at most one select(), then at most one head(), then gdb_join_tbl().")
  }

  filters <- unlist(lapply(ops[names_ops == "filter"], function(op) as.list(op)[-(1:2)]),
                    recursive = FALSE)
  f <- parse_filters(filters, values)
  sel <- if (any(names_ops == "select")) parse_select(ops[[which(names_ops == "select")]])
  n <- if (any(names_ops == "head")) {
    head_op <- ops[[which(names_ops == "head")]]
    rest <- as.list(head_op)[-(1:2)]
    if (length(rest) != 1) code_abort("{.code head()} needs one number.")
    literal(rest[[1]])
  }
  steps <- list(gdb_step_start_table(table, select = sel$select,
                                     exclude = sel$exclude, filter = f$filter,
                                     dates = f$dates, n = n))
  for (op in ops[names_ops == "gdb_join_tbl"]) {
    steps <- c(steps, list(parse_join(op, "database")))
  }
  steps
}

# Split filter conditions into a date filter and a filter expression.
parse_filters <- function(conds, values) {
  from <- to <- column <- julian <- NULL
  other <- list()
  for (cond in conds) {
    d <- date_condition(cond, values)
    if (is.null(d)) {
      other <- c(other, list(cond))
      next
    }
    if ((!is.null(column) && column != d$column) ||
        (!is.null(julian) && julian != d$julian)) {
      code_abort("Date conditions must all be on the same column, in the same form.")
    }
    column <- d$column
    julian <- d$julian
    if (d$op == ">=") {
      if (!is.null(from)) code_abort("More than one lower bound for {.field {column}}.")
      from <- d$value
    } else {
      if (!is.null(to)) code_abort("More than one upper bound for {.field {column}}.")
      to <- d$value
    }
  }
  dates <- if (!is.null(column)) gdb_dates(column, from = from, to = to, julian = julian)
  filter <- if (length(other)) {
    texts <- vapply(other, function(x) paste(deparse(x, width.cutoff = 500L), collapse = " "), "")
    if (length(texts) == 1) texts else paste0("(", texts, ")", collapse = " & ")
  }
  list(dates = dates, filter = filter)
}

# col >= !!datetime_to_oracle_julian(as.Date(from)), col < !!as.Date(to), ...
# Returns NULL when `cond` is not a date condition.
date_condition <- function(cond, values) {
  if (!is.call(cond) || length(cond) != 3 || !is.name(cond[[2]])) return(NULL)
  op <- as.character(cond[[1]])
  if (!op %in% c(">=", "<")) return(NULL)
  rhs <- cond[[3]]
  # !!x is parsed as !(!(x))
  if (!(is.call(rhs) && identical(rhs[[1]], as.name("!")) &&
        is.call(rhs[[2]]) && identical(rhs[[2]][[1]], as.name("!")))) {
    return(NULL)
  }
  inner <- rhs[[2]][[2]]
  julian <- is_call_to(inner, "datetime_to_oracle_julian")
  if (julian) inner <- inner[[2]]
  if (!is_call_to(inner, "as.Date") || length(inner) != 2) return(NULL)
  value <- inner[[2]]
  if (is.name(value)) {
    nm <- as.character(value)
    if (is.null(values[[nm]])) {
      code_abort("{.code {nm}} is used in a date condition, but not given to {.code gdb_run()}.")
    }
    value <- values[[nm]]
  } else {
    value <- literal(value)
  }
  list(column = as.character(cond[[2]]), op = op, value = value, julian = julian)
}

# dplyr::select(a, b) or dplyr::select(-c(a, b)) / select(-a, -b)
parse_select <- function(op) {
  args <- as.list(op)[-(1:2)]
  if (length(args) == 0) code_abort("{.code select()} without columns.")
  is_minus <- function(a) is.call(a) && identical(a[[1]], as.name("-")) && length(a) == 2
  col_names <- function(a) {
    if (is.name(a) || is.character(a)) return(as.character(a))
    if (is_call_to(a, "c")) return(unlist(lapply(as.list(a)[-1], col_names)))
    code_abort("Only column names are supported in {.code select()}, not {.code {code_line(a)}}.")
  }
  minus <- vapply(args, is_minus, TRUE)
  if (all(minus)) {
    return(list(exclude = unlist(lapply(args, function(a) col_names(a[[2]])))))
  }
  if (any(minus)) {
    code_abort("{.code select()} must either keep columns or drop them with {.code -c(...)}, not both.")
  }
  list(select = unlist(lapply(args, col_names)))
}

parse_join <- function(op, method) {
  if (method == "database") {
    args <- literal_args(op, gdb_join_tbl,
                         c("qry", "table_name", "by", "select", "exclude",
                           "filter", "dates", "first", "type"))
    table <- args$table_name
  } else {
    args <- literal_args(op, gdb_add_table,
                         c("x", "table", "by", "select", "exclude", "filter",
                           "dates", "first", "type", "db"))
    table <- args$table
  }
  get <- function(nm) if (is.null(args[[nm]])) NULL else literal(args[[nm]])
  type <- get("type") %||% "left"
  if (!type %in% c("left", "inner")) {
    code_abort("Only left and inner joins are supported, not {.val {type}}.")
  }
  if (is.null(args$by)) code_abort("{.code {call_name(op)}()} needs {.arg by}.")
  gdb_step_join(literal(table), by = get("by"), select = get("select"),
                exclude = get("exclude"), filter = get("filter"),
                dates = get("dates"), first = get("first"), type = type,
                method = method)
}

parse_add_table <- function(ex, result) {
  first <- ex[[2]]
  if (!identical(first, as.name(result))) {
    code_abort("{.code gdb_add_table()} must add to {.code {result}}.")
  }
  parse_join(ex, "ids")
}
