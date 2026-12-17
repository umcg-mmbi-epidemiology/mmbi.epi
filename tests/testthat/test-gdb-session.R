test_that("gdb_session() starts, is reused and stops", {
  skip_if_no_demo()
  gdb_session_stop()
  expect_false(gdb_session_running())

  gdb_session("demo")
  expect_true(gdb_session_running())
  pid <- gdb_run(function(conn) Sys.getpid())
  expect_equal(gdb_run(function(conn) Sys.getpid()), pid)   # same process
  expect_identical(gdb_session("demo"), gdb_session("demo")) # reused
  expect_equal(gdb_run(function(conn) Sys.getpid()), pid)
  expect_true("LOAN" %in% gdb_run(function(conn) DBI::dbListTables(conn)))

  # without the session: a new process each time
  expect_false(gdb_run(function(conn) Sys.getpid(), session = FALSE) == pid)

  expect_true(gdb_session_stop())
  expect_false(gdb_session_running())
  expect_false(gdb_session_stop())
})

test_that("gdb_run() restarts a crashed session", {
  skip_if_no_demo()
  gdb_session("demo")
  on.exit(gdb_session_stop())
  pid <- gdb_run(function(conn) Sys.getpid())
  mmbi.epi:::.gdb$session$kill()
  expect_false(gdb_session_running())
  expect_message(pid2 <- gdb_run(function(conn) Sys.getpid()), "starting it again")
  expect_false(pid2 == pid)
  expect_true(gdb_session_running())
})

test_that("errors in the session are passed on", {
  skip_if_no_demo()
  gdb_session("demo")
  on.exit(gdb_session_stop())
  err <- tryCatch(gdb_run(function(conn) stop("boom in child")),
                  error = function(e) e)
  expect_match(mmbi.epi:::error_message(err), "boom in child")
  expect_true(gdb_session_running())   # still usable
})
