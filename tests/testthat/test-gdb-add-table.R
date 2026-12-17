test_that("gdb_add_table joins step by step, also the same table twice", {
  skip_if_no_demo()
  d <- demo()
  gdb_session("demo")
  on.exit(gdb_session_stop())

  loans <- d$LOAN[1:500, c("loan_Id", "loan_Book", "loan_Member", "loan_Branch")]
  res <- suppressMessages(
    loans |>
      gdb_add_table("BOOK", by = c(loan_Book = "book_Id"),
                    select = c("book_Title", "book_Author")) |>
      gdb_add_table("AUTHOR", by = c(book_Author = "auth_Id")) |>
      gdb_add_table("MEMBER", by = c(loan_Member = "mem_Id")) |>
      gdb_add_table("BRANCH", by = c(loan_Branch = "bra_Id")) |>
      gdb_add_table("BRANCH", by = c(mem_Branch = "bra_Id"))
  )
  expect_equal(nrow(res), 500)
  expect_equal(res$loan_Id, loans$loan_Id)
  expect_true(all(c("bra_Name", "bra_City", "bra_Name_BRANCH",
                    "bra_City_BRANCH") %in% names(res)))

  # the same as joining the generated tables locally
  expected <- loans |>
    dplyr::left_join(d$BOOK[c("book_Id", "book_Title", "book_Author")],
                     by = c(loan_Book = "book_Id")) |>
    dplyr::left_join(d$AUTHOR, by = c(book_Author = "auth_Id")) |>
    dplyr::left_join(d$MEMBER, by = c(loan_Member = "mem_Id")) |>
    dplyr::left_join(d$BRANCH, by = c(loan_Branch = "bra_Id")) |>
    dplyr::left_join(d$BRANCH, by = c(mem_Branch = "bra_Id"),
                     suffix = c("", "_BRANCH"))
  expect_equal(plain(res), as.data.frame(expected), ignore_attr = TRUE)

  # a third time gets a number
  res3 <- suppressMessages(gdb_add_table(res, "BRANCH", by = c(loan_Branch = "bra_Id")))
  expect_true("bra_Name_BRANCH_2" %in% names(res3))
})

test_that("match rate is reported; inner join drops orphans and NA", {
  skip_if_no_demo()
  d <- demo()
  loans <- d$LOAN[, c("loan_Id", "loan_Book")]
  expect_message(
    left <- gdb_add_table(loans, "BOOK", by = c(loan_Book = "book_Id"),
                          select = "book_Title"),
    "BOOK: .* of 3,000 rows matched"
  )
  info <- attr(left, "gdb_match")
  expected <- sum(loans$loan_Book %in% d$BOOK$book_Id)
  expect_equal(info$matched, expected)
  expect_lt(info$matched, 3000)      # the demo has orphans and NA
  expect_equal(info$rate, expected / 3000)
  expect_equal(nrow(left), 3000)

  inner <- suppressMessages(
    gdb_add_table(loans, "BOOK", by = c(loan_Book = "book_Id"),
                  select = "book_Title", type = "inner")
  )
  expect_equal(nrow(inner), expected)
})

test_that("gdb_add_table checks its arguments", {
  expect_error(gdb_add_table(1:3, "BOOK", by = "x"), "data frame")
  expect_error(gdb_add_table(data.frame(a = 1), "BOOK", by = c(b = "book_Id")),
               "not in")
  expect_error(gdb_add_table(data.frame(a = 1), "BOOK", by = c("a", "b")),
               "one column")
})
