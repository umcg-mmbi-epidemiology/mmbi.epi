#' Convert OpenEdge column names to their database spelling
#'
#' Turns upper-case names such as `"ORD_ID"` into the spelling used in the
#' database: the first word in lower case, every following word with an
#' initial capital (`"ord_Id"`). Underscores, including leading or trailing
#' ones, are kept as they are.
#'
#' Not used by the join helpers, which look up the actual spelling with
#' `oe_match_names()`; kept for converting names that are not tied to a
#' table at hand.
#'
#' @param x A character vector of column names.
#' @param con A connection, will be tested whether this is an OpenEdge connection.
#' @return A character vector of the same length. `NA` stays `NA`.
#' @examples
#' oe_column_name(c("ORD_ID", "RQST_ORDER", "CODE"))
#' #> "ord_Id" "rqst_Order" "code"
#' @noRd
oe_column_name <- function(x, con = NULL) {
  stopifnot(is.character(x))
  if (is.null(con) || is_openedge_con(con)) {
    x <- gsub("_([a-z])", "_\\U\\1", tolower(x), perl = TRUE)
    x <- gsub("([a-z])name$", "\\1Name", x)
    x <- gsub("([a-z])time$", "\\1Time", x)
    x <- gsub("([a-z])reportTime$", "\\1ReportTime", x)
    x <- gsub("([a-z])updateTime$", "\\1UpdateTime", x)
    x <- gsub("([a-z])id$", "\\1Id", x)
    x <- gsub("([a-z])value$", "\\1Value", x)
    x <- gsub("([a-z])icu$", "\\1ICU", x)
    x <- gsub("([a-z])date$", "\\1Date", x)
    x
  } else {
    x
  }
}

#' Look up the actual spelling of column names
#'
#' Matches `x` case-insensitively against `available` and returns the
#' spelling from `available`. An exact match always wins. Names without any
#' match are returned unchanged, so a typo still produces dplyr's usual
#' "column not found" error.
#'
#' @param x A character vector of column names as written in the code.
#' @param available A character vector of the columns that actually exist.
#' @return A character vector of the same length as `x`.
#' @examples
#' oe_match_names(c("ORD_ID", "MyKey", "typo"), c("ord_Id", "MyKey", "code"))
#' #> "ord_Id" "MyKey" "typo"
#' @noRd
oe_match_names <- function(x, available) {
  stopifnot(is.character(x), is.character(available))
  upper <- toupper(available)
  idx <- match(toupper(x), upper)
  ambiguous <- toupper(x) %in% upper[duplicated(upper)]
  replace <- !is.na(idx) & !ambiguous & !(x %in% available)
  x[replace] <- available[idx[replace]]
  x
}

#' Look up the actual spelling of the columns in a join `by`
#'
#' For a character `by`, matches the left-hand names against the columns of
#' the left table and the right-hand names against the columns of the right
#' table, using `oe_match_names()`. An unnamed element such as `"ORD_ID"`
#' refers to a column with that name on both sides; it is returned as a named
#' element, because the two tables may spell it differently.
#'
#' `NULL` (natural join) and `dplyr::join_by()` objects are returned
#' unchanged.
#'
#' @param by `NULL`, a character vector, or a `dplyr::join_by()` object.
#' @param x_cols Column names of the left table.
#' @param y_cols Column names of the right table.
#' @return `by`, with the actual column spellings where applicable.
#' @examples
#' oe_match_by(c("RQST_ORDER" = "ORD_ID"), c("rqst_Order"), c("ord_Id"))
#' #> c(rqst_Order = "ord_Id")
#' @noRd
oe_match_by <- function(by, x_cols, y_cols) {
  if (is.list(by)) {
    by$x <- oe_match_names(by$x, x_cols)
    by$y <- oe_match_names(by$y, y_cols)
    return(by)
  }
  if (!is.character(by)) {
    return(by)
  }
  x_names <- names(by)
  if (is.null(x_names)) x_names <- rep("", length(by))
  x_names[x_names == ""] <- by[x_names == ""]

  out <- oe_match_names(unname(by), y_cols)
  names(out) <- oe_match_names(x_names, x_cols)
  out
}

#' Is this a connection made with `connect_db("ProgressJ")`?
#'
#' Recognises the connection by the OpenEdge dialect that `connect_db()`
#' attaches with `dbplyr::with_dialect()`.
#'
#' @param con A database connection.
#' @return `TRUE` or `FALSE`.
#' @noRd
is_openedge_con <- function(con) {
  inherits(dbplyr::sql_dialect(con), "sql_dialect_openedge")
}

# Table names are not converted: they are in PascalCase without delimiters
# (e.g. "RequestCode"), which can't be derived from "REQUESTCODE". OpenEdge
# accepts the all-caps spelling for table names, so none is needed.


#' SQL-dialect voor Progress OpenEdge
#'
#' Bouwt voort op het generieke ODBC-dialect van dbplyr, maar gebruikt
#' `SELECT TOP n` in plaats van `LIMIT n`.
#' @noRd
dialect_openedge <- function() {
  d <- dbplyr::dialect_odbc()
  class(d) <- c("sql_dialect_openedge", class(d))
  d
}

#' @exportS3Method dbplyr::sql_query_select
#' @noRd
sql_query_select.sql_dialect_openedge <- function(con, select, from, where = NULL,
                                                  group_by = NULL, having = NULL,
                                                  window = NULL, order_by = NULL,
                                                  limit = NULL, distinct = FALSE,
                                                  ..., subquery = FALSE, lvl = 0) {
  if (identical(limit, Inf)) limit <- NULL

  # Interne dbplyr-functies; zie de toelichting bij R CMD check
  dbplyr_internal <- function(name) utils::getFromNamespace(name, "dbplyr")

  clauses <- dbplyr_internal("sql_select_clauses")
  clause_select <- dbplyr_internal("sql_clause_select")
  clause_from <- dbplyr_internal("sql_clause_from")
  clause_where <- dbplyr_internal("sql_clause_where")
  clause_group_by <- dbplyr_internal("sql_clause_group_by")
  clause_having <- dbplyr_internal("sql_clause_having")
  clause_window <- dbplyr_internal("sql_clause_window")
  clause_order_by <- dbplyr_internal("sql_clause_order_by")

  clauses(
    select   = clause_select(select, distinct, top = limit),
    from     = clause_from(from),
    where    = clause_where(where),
    group_by = clause_group_by(group_by),
    having   = clause_having(having),
    window   = clause_window(window),
    order_by = clause_order_by(order_by, subquery, limit),
    lvl      = lvl
  )
}

resolve_openedge_tbl <- function(x, y) {
  con <- dbplyr::remote_con(x)
  if (is_openedge_con(con) && is.character(y) && length(y) == 1L) {
    dplyr::tbl(con, y)
  } else {
    y
  }
}

join.tbl_sql <- function(x, y, by = NULL, ...) {
  con <- dbplyr::remote_con(x)
  if (is_openedge_con(con)) {
    if (is.character(y) && length(y) == 1L) {
      y <- dplyr::tbl(con, y)
    }
    if (!is.null(by)) {
      by <- oe_match_by(by, colnames(x), colnames(y))
    }
  }
  NextMethod()
}

#' @exportS3Method dplyr::left_join
#' @noRd
left_join.tbl_sql <- join.tbl_sql

#' @exportS3Method dplyr::right_join
#' @noRd
right_join.tbl_sql <- join.tbl_sql

#' @exportS3Method dplyr::inner_join
#' @noRd
inner_join.tbl_sql <- join.tbl_sql

#' @exportS3Method dplyr::full_join
#' @noRd
full_join.tbl_sql <- join.tbl_sql

#' @exportS3Method dplyr::semi_join
#' @noRd
semi_join.tbl_sql <- join.tbl_sql

#' @exportS3Method dplyr::anti_join
#' @noRd
anti_join.tbl_sql <- join.tbl_sql
