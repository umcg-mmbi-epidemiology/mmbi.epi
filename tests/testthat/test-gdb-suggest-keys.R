test_that("foreign key to id is suggested first", {
  skip_if_no_demo()
  cat <- gdb_catalog(db = "demo")
  loan_cols <- cat$column[cat$table == "LOAN"]

  s <- gdb_suggest_keys(loan_cols, "BOOK", cat)
  expect_equal(s$x_col[1], "loan_Book")
  expect_equal(s$y_col[1], "book_Id")
  expect_equal(s$rule[1], "fk_to_id")

  s <- gdb_suggest_keys(c(loan_cols, "book_Title", "book_Author"), "AUTHOR", cat)
  expect_equal(s$x_col[1], "book_Author")
  expect_equal(s$y_col[1], "auth_Id")

  s <- gdb_suggest_keys(c(loan_cols, "mem_Name", "mem_Branch"), "BRANCH", cat)
  expect_equal(s$x_col[1:2], c("loan_Branch", "mem_Branch"))
  expect_true(all(s$y_col[1:2] == "bra_Id"))
})

test_that("the reverse rule and same names are found", {
  skip_if_no_demo()
  cat <- gdb_catalog(db = "demo")
  s <- gdb_suggest_keys(c("book_Id", "book_Title"), "LOAN", cat)
  expect_equal(s$x_col[1], "book_Id")
  expect_equal(s$y_col[1], "loan_Book")
  expect_equal(s$rule[1], "id_from_fk")

  s <- gdb_suggest_keys(c("BOOK_ID", "other"), "BOOK", cat)
  expect_equal(s$rule, "same_name")
  expect_equal(s$y_col, "book_Id")

  expect_equal(nrow(gdb_suggest_keys("nothing", "BOOK", cat)), 0)
  expect_error(gdb_suggest_keys("x", "NO_SUCH_TABLE", cat), "not in the catalog")
})

test_that("key patterns are configurable", {
  cat <- data.frame(table = c("ORDERS", "ORDERS", "CUSTOMER", "CUSTOMER"),
                    column = c("ID", "CUSTOMER_ID", "ID", "NAME"))
  old <- options(gdb.key_patterns = list(
    list(name = "table_id", from = "x", fk = "^{table}_ID$", id = "^ID$",
         score = 5)
  ))
  on.exit(options(old))
  s <- gdb_suggest_keys(c("ID", "CUSTOMER_ID"), "CUSTOMER", cat)
  expect_equal(s$x_col[1], "CUSTOMER_ID")
  expect_equal(s$y_col[1], "ID")
  expect_equal(s$rule[1], "table_id")
})
