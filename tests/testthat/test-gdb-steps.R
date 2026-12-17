test_that("steps_to_code() gives the same result as gdb_run_steps()", {
  skip_if_no_demo()
  gdb_session("demo")
  on.exit(gdb_session_stop())

  steps <- list(
    gdb_step_start_table("LOAN", filter = "loan_Branch %in% c(2, 3)",
                         select = c("loan_Id", "loan_Book", "loan_Member",
                                    "loan_Branch"), n = 400),
    gdb_step_join("BOOK", by = c(loan_Book = "book_Id"), method = "database"),
    gdb_step_join("BRANCH", by = c(loan_Branch = "bra_Id"),
                  select = "bra_Name", method = "database"),
    gdb_step_join("AUTHOR", by = c(book_Author = "auth_Id")),
    gdb_step_join("MEMBER", by = c(loan_Member = "mem_Id"), type = "inner"),
    gdb_step_join("BRANCH", by = c(mem_Branch = "bra_Id"))
  )
  res <- suppressMessages(gdb_run_steps(steps))
  expect_true(all(res$loan_Branch %in% c(2, 3)))
  expect_true("bra_Name_BRANCH" %in% names(res))

  code <- steps_to_code(steps, db = "demo")
  expect_match(code, "gdb_join_tbl(\"BOOK\"", fixed = TRUE)
  expect_match(code, "res <- gdb_add_table(res, \"AUTHOR\"", fixed = TRUE)
  env <- new.env()
  suppressMessages(eval(parse(text = code), envir = env))
  expect_equal(plain(env$res), plain(res))
})

test_that("a start from data is written with its name", {
  skip_if_no_demo()
  gdb_session("demo")
  on.exit(gdb_session_stop())
  my_loans <- demo()$LOAN[1:50, ]
  steps <- list(gdb_step_start_data("my_loans"),
                gdb_step_join("BOOK", by = c(loan_Book = "book_Id")))
  res <- suppressMessages(gdb_run_steps(steps, data = my_loans))
  code <- steps_to_code(steps)
  expect_match(code, "res <- my_loans", fixed = TRUE)
  env <- new.env()
  env$my_loans <- my_loans
  suppressMessages(eval(parse(text = code), envir = env))
  expect_equal(plain(env$res), plain(res))
})

test_that("joins in the database must follow a database start", {
  expect_error(
    steps_to_code(list(gdb_step_start_data("x"),
                       gdb_step_join("BOOK", by = c(a = "b"), method = "database"))),
    "only possible"
  )
  expect_error(
    steps_to_code(list(gdb_step_start_table("LOAN"),
                       gdb_step_join("BOOK", by = c(a = "b")),
                       gdb_step_join("AUTHOR", by = c(a = "b"), method = "database"))),
    "only possible"
  )
  expect_error(steps_to_code(list(gdb_step_join("BOOK", by = "a"))), "start")
  expect_error(gdb_step_start_table("LOAN", filter = "a =="), NULL)
  expect_output(print(gdb_step_join("BOOK", by = c(a = "b"))),
                "Left join BOOK by a = b, in R \\(id list\\)")
})
