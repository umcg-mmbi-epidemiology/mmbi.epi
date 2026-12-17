# All tests run against the demo database of a library, in a temporary
# directory, through real separate R processes. The environment variables
# of the generic layer get the generic prefix (GDB_DRIVER etc.).
options(
  gdb.db = "demo",
  gdb.env_prefix = "GDB",
  gdb.cache_dir = file.path(tempdir(), "gdb-cache"),
  gdb.demo_path = file.path(tempdir(), "gdb_demo_library.sqlite")
)
# when the package is loaded from source (devtools::test()), the separate
# processes must load it from source too
if (requireNamespace("pkgload", quietly = TRUE) &&
    pkgload::is_dev_package("mmbi.epi")) {
  options(gdb.pkg_path = pkgload::pkg_path(testthat::test_path()))
}
if (requireNamespace("RSQLite", quietly = TRUE)) {
  suppressMessages(gdb_demo())
}
