test_that("gdb_fetch_by_ids chunks, drops NA and duplicates, matches case", {
  skip_if_no_demo()
  ids <- c(5, 3, NA, 3, 1:20, 99999)
  expect_message(
    res <- gdb_fetch_by_ids("BOOK", "BOOK_ID", ids = ids,
                            select = c("book_title"), chunk_size = 7),
    "20 rows from BOOK for 21 ids in 3 queries"
  )
  expect_equal(names(res), c("book_Id", "book_Title"))
  expect_setequal(res$book_Id, 1:20)
  expect_equal(anyDuplicated(res$book_Id), 0)
})

test_that("gdb_fetch_by_ids without ids returns no rows but all columns", {
  skip_if_no_demo()
  expect_warning(
    res <- suppressMessages(gdb_fetch_by_ids("AUTHOR", "auth_Id", ids = c(NA, NA))),
    "No ids"
  )
  expect_equal(nrow(res), 0)
  expect_equal(names(res), c("auth_Id", "auth_Name", "auth_Country"))
})

test_that("unknown columns give a clear error", {
  skip_if_no_demo()
  expect_error(gdb_fetch_by_ids("BOOK", "no_col", ids = 1), "no_col")
})

test_that("the demo catalog is read from SQLite", {
  skip_if_no_demo()
  cat <- gdb_catalog(db = "demo", refresh = TRUE)
  expect_setequal(unique(cat$table), c("AUTHOR", "BOOK", "BRANCH", "LOAN", "MEMBER"))
  expect_equal(cat$column[cat$table == "LOAN"],
               c("loan_Id", "loan_Book", "loan_Member", "loan_Branch",
                 "loan_OutTime", "loan_DueDate", "loan_ReturnTime"))
  expect_equal(nrow(gdb_find("^bra_", cat)), 3)
})
