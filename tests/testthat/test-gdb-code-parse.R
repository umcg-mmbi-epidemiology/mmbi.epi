same_steps <- function(a, b) {
  expect_equal(length(a), length(b))
  for (i in seq_along(a)) expect_equal(unclass(a[[i]]), unclass(b[[i]]))
}

test_that("steps_from_code() reads back what steps_to_code() writes", {
  cases <- list(
    list(gdb_step_start_table("LOAN")),
    list(gdb_step_start_table("LOAN", n = 10, filter = "loan_Branch %in% c(2, 3)",
                              select = c("loan_Id", "loan_Book")),
         gdb_step_join("BOOK", by = c(loan_Book = "book_Id"), method = "database",
                       exclude = c("book_Genre", "book_Year"), type = "inner"),
         gdb_step_join("AUTHOR", by = c(book_Author = "auth_Id"),
                       select = "auth_Name", filter = "auth_Country == \"Genovia\"")),
    list(gdb_step_start_table("LOAN", exclude = "loan_DueDate",
                              dates = gdb_dates("loan_OutTime", "2023-01-01", "2023-02-01")),
         gdb_step_join("MEMBER", by = c(loan_Member = "mem_Id"),
                       dates = gdb_dates("mem_JoinDate", from = "2020-01-01")),
         gdb_step_join("BRANCH", by = c(mem_Branch = "bra_Id"),
                       dates = gdb_dates("x", to = "2024-01-01", julian = FALSE))),
    list(gdb_step_start_table("LOAN", dates = gdb_dates("loan_OutTime", to = "2023-01-01")),
         gdb_step_join("BOOK", by = "book_Id", method = "database",
                       dates = gdb_dates("book_Added", "2020-01-01", julian = FALSE))),
    list(gdb_step_start_table("LOAN",
                              dates = gdb_dates("d", "2023-01-01", "2023-02-01", julian = FALSE))),
    list(gdb_step_start_data("my_loans", exclude = c("a", "b")),
         gdb_step_join("BOOK", by = c(loan_Book = "book_Id"))),
    list(gdb_step_start_data("my_loans", select = "a"))
  )
  for (steps in cases) {
    # without db: no empty argument at the end of gdb_run()
    expect_no_match(steps_to_code(steps), ", )", fixed = TRUE)
    code <- steps_to_code(steps, db = "demo")
    same_steps(steps_from_code(code), steps)
    # lines, as from readLines(), work too
    same_steps(steps_from_code(strsplit(code, "\n")[[1]]), steps)
  }
})

test_that("edited code becomes edited steps", {
  steps <- list(gdb_step_start_table("LOAN", n = 100),
                gdb_step_join("BOOK", by = c(loan_Book = "book_Id")))
  code <- steps_to_code(steps)
  code <- sub("utils::head(100)", "head(5000)", code, fixed = TRUE)
  code <- sub("type = \"left\"", "type = \"inner\", exclude = c(\"book_Genre\")",
              code, fixed = TRUE)
  code <- paste0(code, "\nres <- gdb_add_table(res, \"AUTHOR\", by = c(book_Author = \"auth_Id\"))\n")
  s <- steps_from_code(code)
  expect_equal(s[[1]]$n, 5000L)
  expect_equal(s[[2]]$type, "inner")
  expect_equal(s[[2]]$exclude, "book_Genre")
  expect_equal(s[[3]]$table, "AUTHOR")
  expect_equal(s[[3]]$method, "ids")

  # hand-written variants: no prefixes, another result name, filter without
  # gdb_run() arguments, several filter conditions
  s <- steps_from_code('
    out <- gdb_run(function(conn) conn |> gdb_tbl("LOAN") |>
      filter(loan_OutTime >= !!datetime_to_oracle_julian(as.Date("2023-05-01")),
             loan_Branch == 2, loan_Book > 10) |>
      select(-loan_DueDate, -loan_ReturnTime) |> collect())
    out <- gdb_add_table(out, "BOOK", by = c(loan_Book = "book_Id"))
  ')
  expect_equal(s[[1]]$dates$from, "2023-05-01")
  expect_null(s[[1]]$dates$to)
  expect_equal(s[[1]]$filter, "(loan_Branch == 2) & (loan_Book > 10)")
  expect_equal(s[[1]]$exclude, c("loan_DueDate", "loan_ReturnTime"))
})

test_that("code that is not understood gives a clear error", {
  err <- function(code, msg) {
    expect_error(steps_from_code(code), msg, class = "gdb_code_error")
  }
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\") |> mutate(a = 1))",
      "Not supported in the pipe")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\") |> head(5) |> filter(a == 1))",
      "must have filter\\(\\), then")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\"))\nres <- res[1:3, ]",
      "only .* gdb_add_table")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\"))\nother <- gdb_add_table(other, \"B\", by = \"x\")",
      "must assign to")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(tbl_name))", "literal")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\"))\nres <- gdb_add_table(res, \"B\", by = \"x\", type = \"full\")",
      "left and inner")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\"))\nres <- gdb_add_table(res, \"B\", by = \"x\", chunk_size = 5)",
      "chunk_size")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\") |> filter(t >= !!as.Date(from)))",
      "not given")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\") |> select(a, -b))", "not both")
  err("res <- gdb_run(function(conn) {\n x <- 1\n conn |> gdb_tbl(\"LOAN\")\n})", "only the pipe")
  err("res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\")))", "syntax error")
  err("library(mmbi.epi)", "no start")
  err("res <- my_data", NA)  # fine without data_name
  expect_error(steps_from_code("res <- other_data", data_name = "my_data"),
               "starts from")
  # a join in the database after a join in R
  expect_error(steps_from_code('
    res <- gdb_run(function(conn) conn |> gdb_tbl("L"))
    res <- gdb_add_table(res, "B", by = "x")
  '), NA)
  # it never runs code
  expect_error(steps_from_code("res <- gdb_run(function(conn) conn |> gdb_tbl(stop(\"ran\")))"),
               "literal")
})
