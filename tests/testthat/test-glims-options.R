test_that("loading the package sets the GLIMS options of the generic layer", {
  opts <- glims_options()
  expect_equal(opts$gdb.env_prefix, "MMBI_EPIDS")
  expect_equal(opts$gdb.julian_epoch, 2440589)
  expect_equal(opts$gdb.julian_tz, "Europe/Amsterdam")
  expect_equal(opts$gdb.encoding, "windows-1252")
  expect_true(all(grepl("^gdb[.]", names(opts))))

  # options that are already set are kept, the others are set
  old <- options(gdb.julian_epoch = 2440588, gdb.env_prefix = NULL)
  on.exit(options(old))
  set <- set_glims_options()
  expect_equal(getOption("gdb.julian_epoch"), 2440588)
  expect_equal(getOption("gdb.env_prefix"), "MMBI_EPIDS")
  expect_true("gdb.env_prefix" %in% names(set))
  expect_false("gdb.julian_epoch" %in% names(set))
})

test_that("connect_db() reads the MMBI_EPIDS_* environment variables", {
  old <- options(gdb.env_prefix = "MMBI_EPIDS")
  on.exit(options(old), add = TRUE)
  vars <- paste0("MMBI_EPIDS_", c("DRIVER", "HOST", "PORT", "DB", "USER"))
  env <- Sys.getenv(vars, unset = NA, names = TRUE)
  on.exit({
    keep <- env[!is.na(env)]
    if (length(keep)) do.call(Sys.setenv, as.list(keep))
    Sys.unsetenv(names(env)[is.na(env)])
  }, add = TRUE)
  Sys.unsetenv(vars)
  # the names of the old glims connection work as well
  expect_error(connect_db("Progress"), "MMBI_EPIDS_DRIVER")
  expect_error(connect_db("ProgressJ"), "PROGRESS_JAR|MMBI_EPIDS_HOST")
  expect_error(connect_db("Oracle"), "MMBI_EPIDS_DRIVER")

  Sys.setenv(MMBI_EPIDS_DRIVER = "drv", MMBI_EPIDS_HOST = "h",
             MMBI_EPIDS_PORT = "1", MMBI_EPIDS_DB = "d", MMBI_EPIDS_USER = "u")
  args <- progress_odbc_args()
  expect_equal(args$Driver, "drv")
  expect_equal(args$HostName, "h")
  expect_equal(args$DatabaseName, "d")
})
