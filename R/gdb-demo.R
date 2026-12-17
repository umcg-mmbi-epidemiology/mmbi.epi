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

#' Create the demo database: a library
#'
#' `gdb_demo()` creates a small SQLite database of a fictional library, so
#' that every function and the [gdb_explore()] app can be tried without a
#' real database: `connect_db("demo")`, `gdb_run(..., db = "demo")` and
#' `gdb_session("demo")` use it, through a separate R process just like a
#' real database. The data are generated with a fixed seed, so they are the
#' same every time. Some keys are missing (`NA`) or point to rows that do not
#' exist (orphans), so that left and inner joins give different results.
#'
#' As in many production databases, dates and times are stored as Julian
#' days (see [datetime_to_oracle_julian()]): `loan_OutTime` and
#' `loan_ReturnTime` as numbers with a fraction for the time, `loan_DueDate`
#' and `mem_JoinDate` as whole numbers. Filter them with [gdb_dates()];
#' convert them with [oracle_julian_to_datetime()].
#'
#' Tables:
#'
#' - `LOAN`: `loan_Id`, `loan_Book`, `loan_Member`, `loan_Branch`,
#'   `loan_OutTime`, `loan_DueDate`, `loan_ReturnTime`
#' - `BOOK`: `book_Id`, `book_Title`, `book_Author`, `book_Genre`, `book_Year`
#' - `AUTHOR`: `auth_Id`, `auth_Name`, `auth_Country`
#' - `MEMBER`: `mem_Id`, `mem_Name`, `mem_Branch`, `mem_JoinDate`
#' - `BRANCH`: `bra_Id`, `bra_Name`, `bra_City`
#'
#' `gdb_demo()` also stores the path in the option `gdb.demo_path` (read
#' by `connect_db("demo")` and passed on to separate processes), and writes
#' the matching catalog to the cache of [gdb_catalog()].
#'
#' @param path File of the database. Defaults to the option
#'   `gdb.demo_path`, the environment variable `GDB_DEMO_PATH`, or
#'   `gdb_demo_library.sqlite` in [tools::R_user_dir()].
#' @param n_loans Number of loans.
#' @param overwrite Create the file again if it exists. A file made by an
#'   older version of 'mmbi.epi' is always created again.
#' @return The path, invisibly.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("RSQLite", quietly = TRUE)) {
#'   path <- gdb_demo(file.path(tempdir(), "gdb_demo_library.sqlite"))
#'   gdb_run(function(conn) {
#'     conn |>
#'       gdb_tbl("LOAN") |>
#'       gdb_join_tbl("BOOK", by = c(loan_Book = "book_Id")) |>
#'       dplyr::count(book_Genre) |>
#'       dplyr::collect()
#'   }, db = "demo")
#'   gdb_find("branch", catalog = gdb_catalog(db = "demo"))
#' }
#' }
gdb_demo <- function(path = demo_path(), n_loans = 3000, overwrite = FALSE) {
  rlang::check_installed("RSQLite", "to create the demo database")
  path <- path.expand(path)
  options(gdb.demo_path = path)
  if (file.exists(path) && !overwrite) {
    if (identical(demo_file_version(path), demo_version) &&
        isTRUE(demo_file_epoch(path) == julian_epoch())) {
      return(invisible(path))
    }
    cli::cli_inform("The demo database is out of date; creating it again.")
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  if (file.exists(path)) {
    unlink(path)
  }
  tables <- demo_tables(n_loans)
  conn <- DBI::dbConnect(RSQLite::SQLite(), path, extended_types = TRUE)
  on.exit(DBI::dbDisconnect(conn))
  for (nm in names(tables)) {
    DBI::dbWriteTable(conn, nm, tables[[nm]])
  }
  # the Julian days of the demo follow the option gdb.julian_epoch; with
  # another epoch the file is created again
  DBI::dbWriteTable(conn, "gdb_meta",
                    data.frame(key = c("version", "julian_epoch"),
                               value = c(demo_version, julian_epoch())))
  catalog <- gdb_catalog_sqlite(conn)
  dir.create(cache_dir_default(), showWarnings = FALSE, recursive = TRUE)
  saveRDS(catalog, catalog_cache_file("demo", "demo"))
  cli::cli_inform("Created the demo library database in {.path {path}}.")
  invisible(path)
}

# Version of the demo data; increase it when the tables change.
demo_version <- 2L

demo_file_version <- function(path) {
  tryCatch({
    conn <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(conn))
    as.integer(DBI::dbGetQuery(
      conn, "SELECT value FROM gdb_meta WHERE key = 'version'"
    )$value)
  }, error = function(e) NA_integer_)
}

demo_file_epoch <- function(path) {
  tryCatch({
    conn <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(conn))
    as.numeric(DBI::dbGetQuery(
      conn, "SELECT value FROM gdb_meta WHERE key = 'julian_epoch'"
    )$value)
  }, error = function(e) NA_real_)
}

demo_path <- function() {
  default <- file.path(tools::R_user_dir("mmbi.epi", "data"),
                       "gdb_demo_library.sqlite")
  getOption("gdb.demo_path", Sys.getenv("GDB_DEMO_PATH", default))
}

# The demo data, as a named list of data frames.
demo_tables <- function(n_loans = 3000) {
  withr_seed(20240101, {
    pick <- function(x, n) x[sample.int(length(x), n, replace = TRUE)]
    with_na <- function(x, p) {
      x[stats::runif(length(x)) < p] <- NA
      x
    }

    branch <- data.frame(
      bra_Id   = 1:6,
      bra_Name = c("Central", "North", "South", "East", "West", "Harbour"),
      bra_City = c("Demo City", "Demo City", "Demo City", "Sampleton",
                   "Sampleton", "Exampleport"),
      stringsAsFactors = FALSE
    )

    n_auth <- 150
    author <- data.frame(
      auth_Id      = seq_len(n_auth),
      auth_Name    = sprintf("Author %03d", seq_len(n_auth)),
      auth_Country = with_na(pick(c("Atlantis", "Borduria", "Freedonia",
                                    "Genovia", "Syldavia"), n_auth), 0.05),
      stringsAsFactors = FALSE
    )

    n_book <- 900
    adj <- c("Silent", "Hidden", "Last", "Golden", "Broken", "Endless",
             "Northern", "Quiet", "Second", "Lost")
    noun <- c("River", "Garden", "Letter", "Island", "Library", "Winter",
              "Map", "Bridge", "Lantern", "Harbour")
    # mostly existing authors; some missing, some orphans (no such author)
    book_author <- pick(seq_len(n_auth), n_book)
    book_author[sample.int(n_book, 25)] <- n_auth + sample.int(50, 25)
    book <- data.frame(
      book_Id     = seq_len(n_book),
      book_Title  = sprintf("The %s %s (%d)", pick(adj, n_book),
                            pick(noun, n_book), seq_len(n_book)),
      book_Author = with_na(book_author, 0.02),
      book_Genre  = with_na(pick(c("Fiction", "Mystery", "History",
                                   "Science", "Poetry", "Travel"), n_book),
                            0.03),
      book_Year   = sample(1950:2024, n_book, replace = TRUE),
      stringsAsFactors = FALSE
    )

    n_mem <- 600
    member <- data.frame(
      mem_Id       = seq_len(n_mem),
      mem_Name     = sprintf("Member %04d", seq_len(n_mem)),
      mem_Branch   = with_na(pick(branch$bra_Id, n_mem), 0.03),
      mem_JoinDate = as.integer(datetime_to_oracle_julian(
        as.Date("2015-01-01") + sample.int(365 * 9, n_mem, replace = TRUE)
      )),
      stringsAsFactors = FALSE
    )

    # loans: some books and members do not exist (orphans), a few are NA
    loan_book <- pick(seq_len(n_book), n_loans)
    loan_book[sample.int(n_loans, round(n_loans * 0.02))] <-
      n_book + sample.int(100, round(n_loans * 0.02), replace = TRUE)
    loan_member <- pick(seq_len(n_mem), n_loans)
    loan_member[sample.int(n_loans, round(n_loans * 0.01))] <-
      n_mem + sample.int(50, round(n_loans * 0.01), replace = TRUE)
    out <- as.POSIXct("2023-01-01", tz = "UTC") +
      sort(stats::runif(n_loans, 0, 2 * 365 * 86400))
    out <- as.POSIXct(round(out, "mins"))
    returned <- as.POSIXct(round(out + stats::runif(n_loans, 1, 40) * 86400,
                                 "mins"))
    returned[stats::runif(n_loans) < 0.08] <- NA
    loan <- data.frame(
      loan_Id         = seq_len(n_loans),
      loan_Book       = with_na(loan_book, 0.005),
      loan_Member     = loan_member,
      loan_Branch     = pick(branch$bra_Id, n_loans),
      loan_OutTime    = datetime_to_oracle_julian(out),
      loan_DueDate    = as.integer(datetime_to_oracle_julian(as.Date(out) + 21)),
      loan_ReturnTime = datetime_to_oracle_julian(returned),
      stringsAsFactors = FALSE
    )
    list(LOAN = loan, BOOK = book, AUTHOR = author, MEMBER = member,
         BRANCH = branch)
  })
}

# Evaluate `expr` with a fixed seed, leaving the random state of the
# session as it was.
withr_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  on.exit({
    if (is.null(old)) {
      rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old, envir = globalenv())
    }
  })
  set.seed(seed)
  expr
}
