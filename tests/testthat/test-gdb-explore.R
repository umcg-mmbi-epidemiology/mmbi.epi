test_that("the app starts from a table and joins step by step", {
  skip_if_no_demo()
  skip_if_not_installed("shiny")
  on.exit(gdb_session_stop())
  app <- gdb_explore_app(db = "demo")
  shiny::testServer(app, {
    session$setInputs(start_table = "LOAN", start_cols = NULL,
                      start_filter = "", start_n = 300)
    session$setInputs(start_go = 1)
    expect_equal(nrow(current()), 300)
    expect_true(db_chain())

    # BOOK: key suggested
    session$setInputs(add_table = "BOOK")
    session$setInputs(left_key = "loan_Book", right_key = "book_Id",
                      add_cols = NULL, join_type = "left",
                      join_method = "database")
    session$setInputs(join_go = 1)
    expect_equal(length(state$steps), 2)
    expect_equal(state$steps[[2]]$method, "database")

    join <- function(n, table, left, right, type = "left") {
      session$setInputs(add_table = table)
      session$setInputs(left_key = left, right_key = right, add_cols = NULL,
                        join_type = type, join_method = "ids")
      session$setInputs(join_go = n)
    }
    suppressMessages({
      join(2, "AUTHOR", "book_Author", "auth_Id")
      join(3, "MEMBER", "loan_Member", "mem_Id")
      join(4, "BRANCH", "loan_Branch", "bra_Id")
      join(5, "BRANCH", "mem_Branch", "bra_Id")
    })
    expect_equal(length(state$steps), 6)
    expect_true("bra_Name_BRANCH" %in% names(current()))
    expect_equal(nrow(current()), 300)
    expect_match(output$match_info, "BRANCH: .* of 300 rows matched")

    session$setInputs(undo = 1)
    expect_equal(length(state$steps), 5)

    # the R code gives the same result
    env <- new.env()
    suppressMessages(eval(parse(text = code()), envir = env))
    expect_equal(plain(env$res), plain(current()))
  })
})

test_that("the app starts from a data frame", {
  skip_if_no_demo()
  skip_if_not_installed("shiny")
  on.exit(gdb_session_stop())
  my_loans <- demo()$LOAN[1:40, ]
  app <- gdb_explore_app(my_loans, db = "demo", data_name = "my_loans")
  shiny::testServer(app, {
    expect_equal(nrow(current()), 40)
    expect_false(db_chain())
    session$setInputs(add_table = "BOOK")
    session$setInputs(left_key = "loan_Book", right_key = "book_Id",
                      add_cols = c("book_Title"), join_type = "inner",
                      join_method = "ids")
    suppressMessages(session$setInputs(join_go = 1))
    expect_equal(names(current()), c(names(my_loans), "book_Title"))
    expect_match(code(), "res <- my_loans", fixed = TRUE)
    session$setInputs(undo = 1)
    session$setInputs(undo = 2)   # the start cannot be undone
    expect_equal(length(state$steps), 1)
  })
})

test_that("the app filters on dates and chooses columns afterwards", {
  skip_if_no_demo()
  skip_if_not_installed("shiny")
  on.exit(gdb_session_stop())
  app <- gdb_explore_app(db = "demo")
  shiny::testServer(app, {
    session$setInputs(start_table = "LOAN", start_cols = NULL,
                      start_filter = "", start_n = NA,
                      start_date_col = "loan_OutTime",
                      start_dates = as.Date(c("2023-02-01", "2023-02-28")),
                      start_julian = "julian")
    session$setInputs(start_go = 1)
    lo <- datetime_to_oracle_julian(as.Date("2023-02-01"))
    hi <- datetime_to_oracle_julian(as.Date("2023-03-01"))  # end included
    expect_true(all(current()$loan_OutTime >= lo & current()$loan_OutTime < hi))
    n_start <- nrow(current())
    expect_gt(n_start, 50)
    expect_match(code(), "to = \"2023-03-01\"")

    session$setInputs(add_table = "MEMBER")
    session$setInputs(left_key = "loan_Member", right_key = "mem_Id",
                      add_cols = NULL, join_type = "inner",
                      join_method = "ids", add_filter = "mem_Branch == 2",
                      add_date_col = "")
    suppressMessages(session$setInputs(join_go = 1))
    expect_true(all(current()$mem_Branch == 2))
    expect_lt(nrow(current()), n_start)

    session$setInputs(add_table = "BRANCH")
    session$setInputs(left_key = "mem_Branch", right_key = "bra_Id",
                      add_cols = NULL, join_type = "left", join_method = "ids",
                      add_filter = "", add_date_col = "")
    suppressMessages(session$setInputs(join_go = 2))
    expect_true("bra_City" %in% names(current()))

    # afterwards: drop columns of the start table, including a key that a
    # later step needs (it is kept)
    session$setInputs(col_step = "1")
    session$setInputs(col_keep = c("loan_Id", "loan_OutTime"))
    suppressMessages(session$setInputs(col_apply = 1))
    expect_equal(state$steps[[1]]$select, c("loan_Id", "loan_Member", "loan_OutTime"))
    expect_false("loan_Book" %in% names(current()))
    expect_true(all(c("mem_Branch", "bra_City") %in% names(current())))
    # and of the BRANCH step
    session$setInputs(col_step = "3")
    session$setInputs(col_keep = c("bra_Id", "bra_Name"))
    suppressMessages(session$setInputs(col_apply = 2))
    expect_equal(state$steps[[3]]$exclude, "bra_City")
    expect_false("bra_City" %in% names(current()))
    expect_match(code(), 'exclude = "bra_City"', fixed = TRUE)

    env <- new.env()
    suppressMessages(eval(parse(text = code()), envir = env))
    expect_equal(plain(env$res), plain(current()))
  })
})

test_that("edited R code runs as steps, and bad code changes nothing", {
  skip_if_no_demo()
  skip_if_not_installed("shiny")
  on.exit(gdb_session_stop())
  start <- steps_to_code(list(gdb_step_start_table("LOAN", n = 50)), db = "demo")
  app <- gdb_explore_app(db = "demo", code = start)
  shiny::testServer(app, {
    expect_equal(length(state$steps), 1)          # started from the code
    expect_equal(nrow(current()), 50)
    expect_equal(input$join_method %||% "database", "database")

    edited <- paste0(
      sub("utils::head(50)", "utils::head(80)", code(), fixed = TRUE),
      "\nres <- gdb_add_table(res, \"BOOK\", by = c(loan_Book = \"book_Id\"),",
      " select = \"book_Title\", type = \"inner\", db = \"demo\")\n"
    )
    session$setInputs(code_edit = edited)
    suppressMessages(session$setInputs(code_run = 1))
    expect_equal(length(state$steps), 2)
    expect_equal(state$steps[[1]]$n, 80L)
    expect_true("book_Title" %in% names(current()))
    expect_lte(nrow(current()), 80)

    before <- state$steps
    session$setInputs(code_edit = "res <- gdb_run(function(conn) conn |> gdb_tbl(\"LOAN\") |> mutate(a = 1))")
    session$setInputs(code_run = 2)
    expect_identical(state$steps, before)          # unchanged
    session$setInputs(code_edit = "res <- gdb_run(function(conn) conn |> gdb_tbl(\"NO_SUCH_TABLE\"))")
    session$setInputs(code_run = 3)
    expect_identical(state$steps, before)          # error while running
  })
})

test_that("the UI has a demo badge", {
  skip_if_not_installed("shiny")
  html <- as.character(mmbi.epi:::explore_ui("demo", has_data = FALSE))
  expect_match(html, "DEMO &ndash; library", fixed = TRUE)
  html <- as.character(mmbi.epi:::explore_ui("progress", has_data = TRUE))
  expect_no_match(html, "DEMO")
  expect_no_match(html, "start_table")
})

test_that("the app shows the running version and warns about a newer one", {
  expect_equal(mmbi.epi:::loaded_version(),
               unname(getNamespaceVersion("mmbi.epi")))
  testthat::local_mocked_bindings(
    packageVersion = function(pkg, ...) package_version("99.0.0"),
    .package = "utils"
  )
  expect_equal(mmbi.epi:::newer_installed(), "99.0.0")
  ui <- as.character(mmbi.epi:::explore_ui("demo", has_data = FALSE))
  expect_match(ui, "Version 99.0.0 is installed: restart R")
})
