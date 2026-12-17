test_that("gdb_dates() describes a date range", {
  d <- gdb_dates("loan_OutTime", from = as.Date("2023-01-01"), to = "2023-02-01")
  expect_s3_class(d, "gdb_dates")
  expect_equal(d$from, "2023-01-01")
  expect_true(d$julian)
  expect_output(print(d), "loan_OutTime >= 2023-01-01 and < 2023-02-01 \\(Julian days\\)")
  expect_null(gdb_dates("x", to = "2023-01-01")$from)
  expect_error(gdb_dates("x"), "from")
  expect_error(gdb_dates(c("a", "b"), from = "2023-01-01"), "one column")
})

test_that("date filters compare with Julian days or with dates", {
  lf <- dbplyr::lazy_frame(t = 1, con = dbplyr::simulate_dbi())
  sql <- dbplyr::sql_render(mmbi.epi:::filter_tbl(
    lf, dates = gdb_dates("T", "2023-01-01", "2023-01-02")
  ))
  # 2023-01-01 with the default epoch (2440589 for 1970-01-01)
  expect_match(sql, "`t` >= 2459947", fixed = TRUE)
  expect_match(sql, "`t` < 2459948", fixed = TRUE)
  sql <- dbplyr::sql_render(mmbi.epi:::filter_tbl(
    lf, dates = gdb_dates("t", "2023-01-01", julian = FALSE)
  ))
  expect_match(sql, "2023-01-01", fixed = TRUE)
  expect_no_match(sql, "2459946")
})

test_that("columns are kept, dropped and keys always kept", {
  kc <- mmbi.epi:::keep_columns
  expect_equal(kc(c("a", "b", "c")), c("a", "b", "c"))
  expect_equal(kc(c("a", "b", "c"), select = c("C", "a")), c("c", "a"))
  expect_equal(kc(c("a", "b", "c"), exclude = "b"), c("a", "c"))
  expect_equal(kc(c("a", "b", "c"), exclude = "a", always = "a"), c("a", "b", "c"))
  expect_error(kc(c("a", "b"), exclude = "z"), "z")
})

test_that("filters and column choices work on every table, also in code", {
  skip_if_no_demo()
  gdb_session("demo")
  on.exit(gdb_session_stop())
  d <- demo()

  steps <- list(
    gdb_step_start_table("LOAN", exclude = c("loan_DueDate", "loan_ReturnTime"),
                         dates = gdb_dates("loan_OutTime", "2023-03-01", "2023-05-01")),
    gdb_step_join("BOOK", by = c(loan_Book = "book_Id"), method = "database",
                  exclude = "book_Genre", filter = "book_Year >= 2000"),
    gdb_step_join("MEMBER", by = c(loan_Member = "mem_Id"), select = "mem_Branch",
                  dates = gdb_dates("mem_JoinDate", from = "2020-01-01")),
    gdb_step_join("AUTHOR", by = c(book_Author = "auth_Id"), type = "inner",
                  filter = "auth_Country %in% c('Genovia', 'Syldavia')")
  )
  res <- suppressMessages(gdb_run_steps(steps))

  out <- d$LOAN$loan_OutTime
  in_range <- out >= datetime_to_oracle_julian(as.Date("2023-03-01")) &
    out < datetime_to_oracle_julian(as.Date("2023-05-01"))
  expect_true(all(res$loan_OutTime >= datetime_to_oracle_julian(as.Date("2023-03-01"))))
  expect_lte(nrow(res), sum(in_range))
  expect_false(any(c("loan_DueDate", "loan_ReturnTime", "book_Genre",
                     "mem_Name", "mem_JoinDate") %in% names(res)))
  expect_true(all(res$auth_Country %in% c("Genovia", "Syldavia")))
  # BOOK filtered before a left join: old books give NA, rows stay
  books <- d$BOOK
  old <- res$loan_Book %in% books$book_Id[books$book_Year < 2000]
  expect_true(all(is.na(res$book_Title[old])))
  # MEMBER filtered on Julian join dates
  joined_before <- d$MEMBER$mem_Id[d$MEMBER$mem_JoinDate <
                                     datetime_to_oracle_julian(as.Date("2020-01-01"))]
  expect_true(all(is.na(res$mem_Branch[res$loan_Member %in% joined_before])))

  code <- steps_to_code(steps, db = "demo")
  expect_match(code, "gdb_run(function(conn, from, to) {", fixed = TRUE)
  expect_match(code, "loan_OutTime >= !!datetime_to_oracle_julian(as.Date(from))",
               fixed = TRUE)
  expect_match(code, "dplyr::select(-c(loan_DueDate, loan_ReturnTime))", fixed = TRUE)
  expect_match(code, "}, from = \"2023-03-01\", to = \"2023-05-01\", db = \"demo\")",
               fixed = TRUE)
  expect_match(code, "dates = gdb_dates(\"mem_JoinDate\", from = \"2020-01-01\")",
               fixed = TRUE)
  env <- new.env()
  suppressMessages(eval(parse(text = code), envir = env))
  expect_equal(plain(env$res), plain(res))
})

test_that("a data start can drop columns", {
  skip_if_no_demo()
  gdb_session("demo")
  on.exit(gdb_session_stop())
  my_loans <- demo()$LOAN[1:30, ]
  steps <- list(gdb_step_start_data("my_loans", exclude = "loan_DueDate"),
                gdb_step_join("BRANCH", by = c(loan_Branch = "bra_Id")))
  res <- suppressMessages(gdb_run_steps(steps, data = my_loans))
  expect_false("loan_DueDate" %in% names(res))
  code <- steps_to_code(steps)
  expect_match(code, "res <- my_loans |>\n  dplyr::select(-c(loan_DueDate))", fixed = TRUE)
  env <- new.env()
  env$my_loans <- my_loans
  suppressMessages(eval(parse(text = code), envir = env))
  expect_equal(plain(env$res), plain(res))
})

test_that("an old demo database is created again", {
  skip_if_no_demo()
  path <- tempfile(fileext = ".sqlite")
  conn <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbWriteTable(conn, "LOAN", data.frame(loan_Id = 1))
  DBI::dbDisconnect(conn)
  old <- options(gdb.demo_path = getOption("gdb.demo_path"))
  on.exit(options(old))
  expect_message(gdb_demo(path), "out of date")
  expect_equal(mmbi.epi:::demo_file_version(path), mmbi.epi:::demo_version)
  expect_silent(gdb_demo(path))
})

test_that("Julian columns are recognised for display", {
  x <- data.frame(loan_Id = 2459946, loan_OutTime = 2459946.5,
                  book_Year = 2459946, mem_JoinDate = NA_real_)
  expect_equal(mmbi.epi:::julian_columns(x), "loan_OutTime")
})

test_that("Julian days count from the epoch of the database", {
  # 1970-01-01 is day 2440589 in this package (option set on load), one day
  # later than Oracle's J
  expect_equal(datetime_to_oracle_julian(as.Date("1970-01-01")), 2440589)
  expect_equal(oracle_julian_to_datetime(2440589), as.Date("1970-01-01"))
  # a stored value whose date the application shows as 2025-01-01 04:09
  v <- 2460678 + (4 * 60 + 9) / 1440
  expect_equal(format(oracle_julian_to_datetime(v), "%Y-%m-%d %H:%M"),
               "2025-01-01 04:09")

  old <- options(gdb.julian_epoch = 2440588)
  on.exit(options(old))
  expect_equal(datetime_to_oracle_julian(as.Date("1970-01-01")), 2440588)
  expect_equal(format(oracle_julian_to_datetime(v), "%Y-%m-%d %H:%M"),
               "2025-01-02 04:09")
  # the argument wins over the option
  expect_equal(datetime_to_oracle_julian(as.Date("1970-01-01"), epoch = 2440589),
               2440589)
  # a time stored with 6 decimals, cut off: 04:09:00 as 0.172916
  expect_equal(format(oracle_julian_to_datetime(2460678.172916, epoch = 2440589),
                      "%Y-%m-%d %H:%M:%OS3"),
               "2025-01-01 04:09:00.000")
  # round trip with a time
  t <- as.POSIXct("2024-06-30 23:59:00", tz = "UTC")
  expect_equal(as.numeric(oracle_julian_to_datetime(datetime_to_oracle_julian(t))),
               as.numeric(t))

  options(gdb.julian_epoch = "x")
  expect_error(datetime_to_oracle_julian(Sys.Date()), "julian_epoch")
})

test_that("Julian days hold clock times of the time zone in gdb.julian_tz", {
  v <- 2460678.172916  # 2025-01-01 04:09 in the application
  x <- oracle_julian_to_datetime(v, tz = "Europe/Amsterdam", epoch = 2440589)
  expect_equal(format(x, "%Y-%m-%d %H:%M:%S %Z"), "2025-01-01 04:09:00 CET")
  x <- oracle_julian_to_datetime(v, tz = "UTC", epoch = 2440589)
  expect_equal(format(x, "%Y-%m-%d %H:%M:%S %Z"), "2025-01-01 04:09:00 UTC")
  # the option is the default
  old <- options(gdb.julian_tz = "Europe/Amsterdam", gdb.julian_epoch = 2440589)
  on.exit(options(old))
  expect_equal(format(oracle_julian_to_datetime(v), "%H:%M %Z"), "04:09 CET")

  # back: the clock time in the time zone counts, also in summer time
  t <- as.POSIXct("2025-07-01 12:00:00", tz = "UTC")  # 14:00 in Amsterdam
  expect_equal(datetime_to_oracle_julian(t) - 2440589,
               as.numeric(as.Date("2025-07-01")) + 14 / 24)
  expect_equal(datetime_to_oracle_julian(t, tz = "UTC") - 2440589,
               as.numeric(as.Date("2025-07-01")) + 12 / 24)
  expect_equal(as.numeric(oracle_julian_to_datetime(datetime_to_oracle_julian(t))),
               as.numeric(t))
  # dates are not affected by the time zone
  expect_equal(datetime_to_oracle_julian(as.Date("2025-07-01")),
               as.numeric(as.Date("2025-07-01")) + 2440589)
  expect_equal(oracle_julian_to_datetime(2460678), as.Date("2025-01-01"))

  options(gdb.julian_tz = "")
  expect_error(oracle_julian_to_datetime(v), "julian_tz")
})

test_that("date filters use the epoch, also in the separate process", {
  skip_if_no_demo()
  d <- gdb_dates("loan_OutTime", from = "2023-03-01", to = "2023-03-02")
  get <- function() gdb_run(function(conn, d) {
    conn |> mmbi.epi::gdb_tbl("LOAN") |> mmbi.epi:::filter_tbl(dates = d) |>
      mmbi.epi::gdb_collect()
  }, d = d, db = "demo", session = FALSE)
  res <- get()
  days <- unique(as.Date(oracle_julian_to_datetime(res$loan_OutTime)))
  expect_true(all(days == as.Date("2023-03-01")))
  expect_true(nrow(res) > 0)
})
