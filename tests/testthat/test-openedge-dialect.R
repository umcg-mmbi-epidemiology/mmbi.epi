test_that("head() gets translated to TOP instead of LIMIT", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))

  con <- dbplyr::with_dialect(con, dialect_openedge())
  lf <- dbplyr::lazy_frame(x = 1, con = con)
  sql <- dbplyr::remote_query(head(lf, 5))

  expect_match(sql, "SELECT TOP 5", fixed = TRUE)
  expect_no_match(sql, "LIMIT", fixed = TRUE)
})

test_that("the OpenEdge dialect puts double quotes around table names", {
  skip_if_not(utils::packageVersion("dbplyr") >= "2.6.0",
              "dialects need dbplyr >= 2.6.0")
  skip_if_not_installed("RSQLite")
  base <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(base))
  conn <- dbplyr::with_dialect(base, dialect_openedge())

  src <- table_source(conn, "Order", "PUB")
  expect_equal(src$sql, "\"PUB\".\"Order\"")
  lazy <- dbplyr::lazy_frame(a = 1, con = conn, .name = src$from)
  sql <- dbplyr::sql_render(utils::head(lazy, 10))
  expect_match(sql, "SELECT TOP 10", fixed = TRUE)
  expect_match(sql, "FROM \"PUB\".\"Order\"", fixed = TRUE)
})
