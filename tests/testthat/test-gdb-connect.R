test_that("missing connection variables give an error, not an ODBC abort", {
  vars <- c("GDB_DRIVER", "GDB_HOST", "GDB_PORT", "GDB_DB", "GDB_USER")
  old <- Sys.getenv(vars, unset = NA, names = TRUE)
  on.exit({
    set <- old[!is.na(old)]
    if (length(set)) do.call(Sys.setenv, as.list(set))
    Sys.unsetenv(names(old)[is.na(old)])
  })
  Sys.unsetenv(vars)
  Sys.setenv(GDB_HOST = "db.example.org")

  for (db in c("progress", "oracle")) {
    expect_error(connect_db(db), "GDB_DRIVER")
    expect_error(gdb_run(function(conn) 1, db = db), "not set")
    expect_error(gdb_session(db), "not set")
  }
  expect_false(gdb_session_running())
  expect_error(connect_db("progress_jdbc"), "PROGRESS_JAR")
  expect_no_error(mmbi.epi:::check_db_env("demo"))

  Sys.setenv(GDB_DRIVER = "x", GDB_PORT = "1", GDB_DB = "x", GDB_USER = "x")
  expect_no_error(mmbi.epi:::check_db_env("progress"))
})

test_that("the app shows one error when the database is not configured", {
  skip_if_not_installed("shiny")
  old <- Sys.getenv("GDB_DRIVER", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("GDB_DRIVER") else Sys.setenv(GDB_DRIVER = old))
  Sys.unsetenv("GDB_DRIVER")
  shiny::testServer(gdb_explore_app(db = "progress"), {
    expect_false(session_ok)
    expect_equal(nrow(catalog), 0)
  })
})

test_that("Progress over ODBC converts text from Windows-1252 by default", {
  expect_equal(mmbi.epi:::progress_odbc_args()$encoding, "windows-1252")
  old <- options(gdb.encoding = "latin1")
  on.exit(options(old))
  expect_equal(mmbi.epi:::progress_odbc_args()$encoding, "latin1")
  options(gdb.encoding = "")
  expect_equal(mmbi.epi:::progress_odbc_args()$encoding, "")
  options(gdb.encoding = NULL)
  expect_equal(mmbi.epi:::db_encoding(), "windows-1252")
})

test_that("the default encoding name is known to iconv", {
  # odbc converts with iconv; the name must be one it knows
  expect_equal(iconv("caf\xe9", mmbi.epi:::db_encoding(), "UTF-8"),
               "café")
})
