test_that("first_rows_tbl() keeps the row with the smallest value per key", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "ITEM", data.frame(
    item_Id     = c(5, 3, 9, 3, 7, NA, 8),
    item_Group = c(1, 1, 1, 2, 2, 3, NA),
    item_Code   = c("a", "b", "c", "d", "e", "f", "g")
  ))
  res <- dplyr::tbl(con, "ITEM") |>
    mmbi.epi:::first_rows_tbl("item_Group", "ITEM_ID") |>
    dplyr::arrange(item_Group) |>
    dplyr::collect()
  # group 1: id 3; group 2: id 3; group 3 has only NA ids; NA key: no
  # match
  expect_equal(res$item_Group, c(1, 2))
  expect_equal(res$item_Id, c(3, 3))
  expect_equal(res$item_Code, c("b", "d"))
  expect_equal(names(res), c("item_Id", "item_Group", "item_Code"))

  # ties: all rows with the smallest value stay
  DBI::dbWriteTable(con, "TIE", data.frame(k = c(1, 1, 1), v = c(2, 2, 4)))
  tie <- dplyr::collect(mmbi.epi:::first_rows_tbl(dplyr::tbl(con, "TIE"), "k", "v"))
  expect_equal(nrow(tie), 2)
  # the SQL needs no window functions
  sql <- dbplyr::remote_query(
    mmbi.epi:::first_rows_tbl(dplyr::tbl(con, "ITEM"), "item_Group", "item_Id"))
  expect_match(sql, "GROUP BY")
  expect_match(sql, "MIN(", fixed = TRUE)
  expect_no_match(sql, "OVER")
})

test_that("first gives the same result in the database and in R", {
  skip_if_no_demo()
  # per book only its first loan
  steps <- function(method) list(
    gdb_step_start_table("BOOK", n = 300),
    gdb_step_join("LOAN", by = c(book_Id = "loan_Book"), first = "loan_Id",
                  select = c("loan_Id", "loan_Member"), method = method)
  )
  db <- plain(gdb_run_steps(steps("database"), db = "demo"))
  ids <- plain(gdb_run_steps(steps("ids"), db = "demo"))
  key <- function(d) d[order(d$book_Id), c("book_Id", "loan_Id", "loan_Member")]
  expect_equal(key(db), key(ids), ignore_attr = TRUE)

  # compare with the demo tables in R
  t <- demo()
  books <- utils::head(t$BOOK, 300)
  loans <- t$LOAN[!is.na(t$LOAN$loan_Book), ]
  firsts <- stats::aggregate(loan_Id ~ loan_Book, loans, min)
  expected <- merge(books["book_Id"], firsts, by.x = "book_Id",
                    by.y = "loan_Book", all.x = TRUE)
  expect_equal(nrow(db), nrow(books))  # one row per book
  expect_equal(key(db)$loan_Id, expected$loan_Id[order(expected$book_Id)])
})

test_that("first is written into the code and read back", {
  steps <- list(
    gdb_step_start_table("BOOK"),
    gdb_step_join("LOAN", by = c(book_Id = "loan_Book"), first = "loan_Id",
                  method = "database"),
    gdb_step_join("MEMBER", by = c(loan_Member = "mem_Id"), first = "mem_Id")
  )
  code <- steps_to_code(steps, db = "demo")
  expect_match(code, 'gdb_join_tbl("LOAN", by = c(book_Id = "loan_Book"), first = "loan_Id"',
               fixed = TRUE)
  expect_match(code, 'first = "mem_Id"', fixed = TRUE)
  back <- steps_from_code(code)
  expect_equal(back[[2]]$first, "loan_Id")
  expect_equal(back[[3]]$first, "mem_Id")
  expect_match(format(back[[2]]), "first row per key by loan_Id")
  expect_null(gdb_step_join("LOAN", by = "x", first = "")$first)
  expect_error(gdb_step_join("LOAN", by = "x", first = c("a", "b")), "one column")
})
