with_quoting <- function(mode, expr) {
  old <- options(gdb.quote_tables = mode)
  on.exit(options(old))
  expr
}

test_that("the dialect quotes schema and table names by default", {
  con <- dbplyr::simulate_odbc()
  q <- function(x) as.character(dbplyr::escape(dbplyr::ident(x), con = con))
  src <- mmbi.epi:::table_source(con, "Order", "PUB")
  expect_equal(src$sql, paste0(q("PUB"), ".", q("Order")))
  expect_s3_class(src$from, "dbplyr_schema")
  # already quoted: not quoted twice
  expect_equal(mmbi.epi:::table_source(con, "\"Order\"", "PUB")$sql,
               paste0(q("PUB"), ".", q("Order")))
  expect_equal(mmbi.epi:::table_source(con, "Order-Line", "PUB")$sql,
               paste0(q("PUB"), ".", q("Order-Line")))
  expect_equal(mmbi.epi:::table_source(con, "LOAN", NULL)$sql, q("LOAN"))
  # the SQL dbplyr writes for it
  lazy <- dbplyr::lazy_frame(a = 1, con = con, .name = src$from)
  expect_match(as.character(dbplyr::sql_render(lazy)),
               paste0("FROM ", src$sql), fixed = TRUE)
})

test_that("with quote_tables = auto or never only some names are quoted", {
  auto <- function(t) with_quoting("auto", mmbi.epi:::table_sql(t, "PUB"))
  expect_equal(auto("LOAN"), "PUB.LOAN")
  expect_equal(auto("Order-Line"), "PUB.\"Order-Line\"")
  expect_equal(auto("my table"), "PUB.\"my table\"")
  expect_equal(auto("a\"b"), "PUB.\"a\"\"b\"")
  expect_equal(auto("\"Order\""), "PUB.\"Order\"")
  expect_equal(with_quoting("never", mmbi.epi:::table_sql("Order-Line", "PUB")),
               "PUB.Order-Line")
  src <- with_quoting("auto", mmbi.epi:::table_source(dbplyr::simulate_odbc(),
                                                     "LOAN", "PUB"))
  expect_s3_class(src$from, "AsIs")
  expect_error(with_quoting("sometimes", mmbi.epi:::table_sql("LOAN", "PUB")))
})

test_that("gdb_collect() keeps the SQL with the result", {
  skip_if_no_demo()
  res <- gdb_run(function(conn) {
    conn |> mmbi.epi::gdb_tbl("BOOK") |> utils::head(3) |> mmbi.epi::gdb_collect()
  }, db = "demo", session = FALSE)
  expect_equal(nrow(res), 3)
  expect_match(gdb_sql(res), "FROM `BOOK`")
  expect_match(gdb_sql(res), "LIMIT 3")
})

test_that("a failing query shows its SQL, also from the separate process", {
  skip_if_no_demo()
  err <- tryCatch(
    gdb_run(function(conn) {
      conn |> mmbi.epi::gdb_tbl("BOOK") |>
        dplyr::filter(dplyr::sql("no_such_column = 1")) |> mmbi.epi::gdb_collect()
    }, db = "demo", session = FALSE),
    error = function(e) e
  )
  expect_s3_class(err, "error")
  expect_match(gdb_sql(err), "no_such_column")
  msg <- mmbi.epi:::error_message(err)
  expect_match(msg, "could not run the query")
  expect_match(msg, "no such column")
  expect_match(msg, "SELECT")
  expect_no_match(msg, "callr subprocess")
})

test_that("gdb_tbl() shows the SQL of a table that cannot be read", {
  skip_if_no_demo()
  err <- tryCatch(
    gdb_run(function(conn) mmbi.epi::gdb_tbl(conn, "NO_SUCH_TABLE"),
            db = "demo", session = FALSE),
    error = function(e) e
  )
  expect_match(gdb_sql(err), "SELECT \\* FROM `NO_SUCH_TABLE` WHERE \\(0 = 1\\)")
  expect_match(mmbi.epi:::error_message(err), "Could not read table NO_SUCH_TABLE")
})

test_that("joins and fetches by ids keep their SQL", {
  skip_if_no_demo()
  ids <- c(1, 2, 3)
  y <- gdb_fetch_by_ids("BOOK", "book_Id", ids, chunk_size = 2, db = "demo")
  expect_length(gdb_sql(y), 2)
  expect_match(gdb_sql(y)[1], "IN")

  steps <- list(gdb_step_start_table("LOAN", n = 20),
                gdb_step_join("BOOK", by = c(loan_Book = "book_Id"),
                              method = "database"),
                gdb_step_join("AUTHOR", by = c(book_Author = "auth_Id"),
                              method = "ids"))
  res <- mmbi.epi:::gdb_run_steps_all(steps, db = "demo")
  expect_null(res[[1]])
  expect_match(gdb_sql(res[[2]]), "JOIN")
  expect_match(gdb_sql(res[[3]]), "AUTHOR")
})

test_that("error_message() joins the chain of errors without repeats", {
  inner <- simpleError("near \"order\": syntax error")
  outer <- rlang::error_cnd(message = "Can't query fields.", parent = inner)
  expect_equal(mmbi.epi:::error_message(outer),
               "Can't query fields.\nnear \"order\": syntax error")
  same <- rlang::error_cnd(message = "boom", parent = simpleError("boom"))
  expect_equal(mmbi.epi:::error_message(same), "boom")
})

test_that("the Steps tab shows the SQL of each step", {
  r1 <- structure(data.frame(a = 1), gdb_sql = "SELECT 1")
  r2 <- structure(data.frame(a = 1), gdb_sql = c("SELECT 2", "SELECT 3"))
  results <- list(NULL, r1, r2)
  expect_match(as.character(mmbi.epi:::step_sql_ui(results, 1)),
               "Part of the query of step 2")
  expect_match(as.character(mmbi.epi:::step_sql_ui(results, 2)), "SELECT 1")
  html <- as.character(mmbi.epi:::step_sql_ui(results, 3))
  expect_match(html, "first of 2 queries")
  expect_no_match(html, "SELECT 3")
  expect_null(mmbi.epi:::step_sql_ui(list(data.frame(a = 1)), 1))
})

test_that("mmbi.epi options apply in the separate process", {
  skip_if_no_demo()
  old <- options(gdb.quote_tables = "always", gdb.test_value = 42)
  on.exit(options(old))
  one_off <- gdb_run(function(conn) {
    c(getOption("gdb.quote_tables"), getOption("gdb.test_value"))
  }, db = "demo", session = FALSE)
  expect_equal(one_off, c("always", "42"))
  gdb_session("demo")
  on.exit(gdb_session_stop(), add = TRUE)
  options(gdb.test_value = 43)
  in_session <- gdb_run(function(conn) getOption("gdb.test_value"),
                        db = "demo")
  expect_equal(in_session, 43)
})
