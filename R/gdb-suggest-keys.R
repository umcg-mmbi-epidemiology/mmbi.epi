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

#' Suggest join keys from naming conventions
#'
#' `gdb_suggest_keys()` ranks pairs of columns that probably join the current
#' result (with columns `x_cols`) to `table`, from naming conventions:
#'
#' 1. **Foreign key to id** (`fk_to_id`): a column `<prefix>_<Table>` in
#'    `x_cols` points to the id column `<prefix>_Id` of `table`, e.g.
#'    `loan_Book` to `BOOK.book_Id`.
#' 2. **Id from foreign key** (`id_from_fk`), the reverse: `table` has a
#'    column `<prefix>_<XTable>` that points to the id column of a table
#'    whose id column is in `x_cols`, e.g. `book_Id` to `LOAN.loan_Book`.
#' 3. **Same name** (`same_name`): a column with the same name on both sides.
#'
#' Names are compared case-insensitively. Rules 1 and 2 are configurable with
#' `options(gdb.key_patterns = ...)`: a list of rules, each a list with
#' `name`, `from` (`"x"` for rule 1, `"y"` for rule 2), `fk` (a regular
#' expression for the foreign key column, in which `{table}` stands for the
#' table it points to), `id` (a regular expression for the id column) and
#' `score`. See `gdb_key_patterns()` for the defaults.
#'
#' @param x_cols Column names of the current result.
#' @param table Name of the table to join.
#' @param catalog A catalog as returned by [gdb_catalog()].
#' @return A data frame with columns `x_col`, `y_col`, `rule` and `score`,
#'   best candidates first; no rows if nothing matches.
#' @export
#' @examples
#' cat <- data.frame(
#'   table  = c("BOOK", "BOOK", "BOOK", "LOAN", "LOAN"),
#'   column = c("book_Id", "book_Title", "book_Author", "loan_Id", "loan_Book")
#' )
#' gdb_suggest_keys(c("loan_Id", "loan_Book", "loan_Member"), "BOOK", cat)
#' gdb_suggest_keys(c("book_Id", "book_Title"), "LOAN", cat)
#' gdb_key_patterns()
gdb_suggest_keys <- function(x_cols, table, catalog = gdb_catalog()) {
  y_cols <- catalog$column[toupper(catalog$table) == toupper(table)]
  if (length(y_cols) == 0) {
    cli::cli_abort("Table {.val {table}} is not in the catalog.")
  }
  rules <- getOption("gdb.key_patterns", gdb_key_patterns())
  out <- list()
  for (rule in rules) {
    from <- rule$from %||% "x"
    if (from == "x") {
      fk <- grepl(fill_table(rule$fk, table), x_cols, ignore.case = TRUE)
      id <- grepl(rule$id, y_cols, ignore.case = TRUE)
      out[[length(out) + 1]] <- candidates(x_cols[fk], y_cols[id], rule)
    } else {
      # tables whose id column is in x_cols
      is_id <- grepl(rule$id, catalog$column, ignore.case = TRUE) &
        toupper(catalog$column) %in% toupper(x_cols)
      for (i in which(is_id)) {
        fk <- grepl(fill_table(rule$fk, catalog$table[i]), y_cols,
                    ignore.case = TRUE)
        x_col <- x_cols[toupper(x_cols) == toupper(catalog$column[i])]
        out[[length(out) + 1]] <- candidates(x_col, y_cols[fk], rule)
      }
    }
  }
  same <- x_cols[toupper(x_cols) %in% toupper(y_cols)]
  out[[length(out) + 1]] <- data.frame(
    x_col = same,
    y_col = y_cols[match(toupper(same), toupper(y_cols))],
    rule = rep("same_name", length(same)),
    score = rep(1, length(same)),
    stringsAsFactors = FALSE
  )
  res <- do.call(rbind, out)
  res <- res[!duplicated(res[c("x_col", "y_col")]), , drop = FALSE]
  # best score first; ties in the order of x_cols
  res <- res[order(-res$score, match(res$x_col, x_cols)), , drop = FALSE]
  rownames(res) <- NULL
  res
}

#' @rdname gdb_suggest_keys
#' @export
gdb_key_patterns <- function() {
  list(
    list(name = "fk_to_id", from = "x",
         fk = "^[^_]+_{table}$", id = "^[^_]+_Id$", score = 3),
    list(name = "id_from_fk", from = "y",
         fk = "^[^_]+_{table}$", id = "^[^_]+_Id$", score = 2)
  )
}

fill_table <- function(pattern, table) {
  # escape regex characters in the table name
  table <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", table)
  gsub("{table}", table, pattern, fixed = TRUE)
}

candidates <- function(x_col, y_col, rule) {
  grid <- expand.grid(x_col = x_col, y_col = y_col, stringsAsFactors = FALSE)
  grid$rule <- rep(rule$name %||% "custom", nrow(grid))
  grid$score <- rep(rule$score %||% 2, nrow(grid))
  grid
}

`%||%` <- function(a, b) if (is.null(a)) b else a
