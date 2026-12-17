skip_if_no_demo <- function() {
  testthat::skip_if_not_installed("RSQLite")
  testthat::skip_if_not_installed("callr")
}

# The demo tables, generated locally (not read from the database).
demo <- function() mmbi.epi:::demo_tables()

plain <- function(x) {
  x <- as.data.frame(x)
  attr(x, "gdb_match") <- NULL
  attr(x, "gdb_sql") <- NULL
  x
}
