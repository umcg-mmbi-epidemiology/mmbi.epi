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

#' Browse the tables and columns of the database
#'
#' `gdb_catalog()` reads all columns of a schema from the system catalog of
#' Progress OpenEdge (`SYSPROGRESS.SYSCOLUMNS`) and caches the result on
#' disk, so later calls are instant. `gdb_columns()` turns the catalog into a
#' nested list, so that typing `db$TABLE$` brings up the column names.
#' `gdb_find()` searches tables and columns by a regular expression.
#'
#' The catalog query assumes that `id` is the position of a column in its
#' table and that `nullflag` is `"Y"` when nulls are allowed. For the demo
#' database (`db = "demo"`, see [gdb_demo()]) the catalog is read from
#' `sqlite_master` and `PRAGMA table_info` instead.
#'
#' @param db Type of database, see [connect_db()]. Defaults to the database
#'   of the running [gdb_session()], or the option `gdb.db`.
#' @param schema Database schema (owner).
#' @param refresh Read the catalog from the database again, instead of from
#'   the cache.
#' @param cache_dir Directory of the cache. Defaults to the option
#'   `gdb.cache_dir`, or [tools::R_user_dir()].
#' @param ... Passed on to [gdb_run()], such as `db`.
#' @return `gdb_catalog()` and `gdb_find()` return a data frame with one row
#'   per column: `table`, `column`, `position`, `type`, `width`, `scale` and
#'   `nullable`. Names are spelled as in the database. `gdb_columns()` returns
#'   a named list of named lists.
#' @export
#' @examples
#' \dontrun{
#' cat <- gdb_catalog()
#' db <- gdb_columns(cat)
#'
#' sel <- unlist(db$BOOK[c("book_Title", "book_Year")], use.names = FALSE)
#' sel <- names(db$BOOK)                                  # all columns
#' sel <- grep("Time$", names(db$LOAN), value = TRUE)     # by pattern
#' sel <- setdiff(names(db$BOOK), c("book_Genre"))        # all but some
#'
#' gdb_find("title")
#' }
gdb_catalog <- function(db = gdb_default_db(),
                        schema = getOption("gdb.schema", "PUB"),
                        refresh = FALSE,
                        cache_dir = cache_dir_default(),
                        ...) {
  db <- tolower(db)
  # schema is put literally into the SQL: allow only safe characters
  stopifnot(is.character(schema), length(schema) == 1,
            grepl("^[A-Za-z0-9_]+$", schema))
  if (db == "demo") schema <- "demo"
  cache_file <- catalog_cache_file(db, schema, cache_dir)
  if (!refresh && file.exists(cache_file)) {
    return(readRDS(cache_file))
  }

  if (db == "demo") {
    out <- gdb_run(child_fn(function(conn) mmbi.epi::gdb_catalog_sqlite(conn)),
                   db = db, ...)
    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    saveRDS(out, cache_file)
    return(out)
  }

  sql <- sprintf(
    "SELECT tbl, id, col, coltype, width, scale, nullflag
     FROM SYSPROGRESS.SYSCOLUMNS
     WHERE owner = '%s'
     ORDER BY tbl, id",
    schema
  )
  res <- gdb_run(child_fn(function(conn, sql) DBI::dbGetQuery(conn, sql)),
                 sql = sql, db = db, ...)
  names(res) <- tolower(names(res))  # drivers may spell the names differently
  if (nrow(res) == 0) {
    cli::cli_abort("No columns found for schema {.val {schema}}.")
  }

  out <- data.frame(
    table    = trimws(res$tbl),
    column   = trimws(res$col),
    position = as.integer(res$id),
    type     = tolower(trimws(res$coltype)),
    width    = as.integer(res$width),
    scale    = as.integer(res$scale),
    nullable = toupper(trimws(res$nullflag)) == "Y",
    stringsAsFactors = FALSE
  )
  out <- out[order(toupper(out$table), out$position), ]
  rownames(out) <- NULL

  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  saveRDS(out, cache_file)
  out
}

#' @param catalog A catalog as returned by `gdb_catalog()`.
#' @rdname gdb_catalog
#' @export
gdb_columns <- function(catalog = gdb_catalog()) {
  lapply(split(catalog$column, catalog$table),
         function(x) stats::setNames(as.list(x), x))
}

#' @param pattern Regular expression, matched case-insensitively against
#'   table and column names.
#' @rdname gdb_catalog
#' @export
gdb_find <- function(pattern, catalog = gdb_catalog()) {
  hit <- grepl(pattern, catalog$table, ignore.case = TRUE) |
    grepl(pattern, catalog$column, ignore.case = TRUE)
  catalog[hit, , drop = FALSE]
}

#' Catalog of an SQLite database (internal)
#'
#' The part of [gdb_catalog()] for the demo database, which runs in the
#' separate process.
#'
#' @param conn An SQLite connection.
#' @return A catalog, as [gdb_catalog()].
#' @keywords internal
#' @export
gdb_catalog_sqlite <- function(conn) {
  tables <- DBI::dbGetQuery(
    conn,
    "SELECT name FROM sqlite_master
     WHERE type = 'table' AND name <> 'gdb_meta' AND name NOT LIKE 'sqlite%'
     ORDER BY name"
  )$name
  parts <- lapply(tables, function(t) {
    info <- DBI::dbGetQuery(
      conn, paste0("PRAGMA table_info(", DBI::dbQuoteIdentifier(conn, t), ")")
    )
    data.frame(
      table    = rep(t, nrow(info)),
      column   = info$name,
      position = as.integer(info$cid) + 1L,
      type     = tolower(info$type),
      width    = rep(NA_integer_, nrow(info)),
      scale    = rep(NA_integer_, nrow(info)),
      nullable = info$notnull == 0,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, parts)
  out <- out[order(toupper(out$table), out$position), ]
  rownames(out) <- NULL
  out
}

catalog_cache_file <- function(db, schema, cache_dir = cache_dir_default()) {
  file.path(cache_dir, paste0("catalog_", db, "_", schema, ".rds"))
}
