# ===================================================================== #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at University Medical Center Groningen (UMCG),             #
#  department of Medical Microbiology & Infection Prevention (MMBI),    #
#  unit Epidemiology & Data Science:                                    #
#  https://github.com/umcg-mmbi-epidemiology                            #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

#' Run database code in a separate R process
#'
#' ODBC drivers (such as the Progress OpenEdge driver) often need their own
#' libraries on `LD_LIBRARY_PATH`, which must be set before R starts.
#' `gdb_run()` therefore runs `f` in a separate R process that starts with
#' those paths, loads 'mmbi.epi', opens a connection with [connect_db()] and
#' calls `f(conn, ...)`.
#'
#' While a [gdb_session()] runs, `gdb_run()` uses that persistent process
#' and its open connection instead of starting a new one; `db` then defaults
#' to the database of the session. Use `session = FALSE` to always start a
#' new process.
#'
#' Everything that needs the connection must happen inside `f`: the
#' connection and lazy tables only exist in the separate process. So always
#' return a plain result: a data frame after [dplyr::collect()], a vector or
#' a list.
#'
#' @param f A function whose first argument is the connection.
#' @param ... Further arguments passed on to `f`. They are copied to the
#'   other process, so they must not be connections or lazy tables.
#' @param db Type of database, see [connect_db()].
#' @param ld_paths Directories to put in front of `LD_LIBRARY_PATH`.
#'   Defaults to the option `gdb.ld_paths`, or the library folders of a
#'   default Progress installation.
#' @param pkg_path Optional path to the source of 'mmbi.epi', loaded with
#'   [pkgload::load_all()] instead of [library()]. Useful during development.
#'   Defaults to the option `gdb.pkg_path`.
#' @param repos Repository setting passed on to the other process, which does
#'   not read `.Rprofile`.
#' @param show Show the output of the other process.
#' @param session Use the running [gdb_session()], if there is one for `db`.
#' @return The value of `f`.
#' @export
#' @examples
#' \dontrun{
#' loans <- gdb_run(function(conn, from) {
#'   conn |>
#'     gdb_tbl("LOAN") |>
#'     dplyr::filter(loan_OutTime >= !!from) |>
#'     dplyr::select(loan_Id, loan_Book, loan_OutTime) |>
#'     dplyr::collect()
#' }, from = as.POSIXct("2025-01-01"))
#'
#' # several things at once, in one process and one connection
#' cols <- gdb_run(function(conn, tables) {
#'   lapply(stats::setNames(tables, tables),
#'          function(t) colnames(gdb_tbl(conn, t)))
#' }, tables = c("LOAN", "BOOK"))
#' }
gdb_run <- function(f, ...,
                    db = gdb_default_db(),
                    ld_paths = getOption("gdb.ld_paths",
                                         c("/usr/dlc/odbc/lib", "/usr/dlc/lib")),
                    pkg_path = getOption("gdb.pkg_path", ""),
                    repos = getOption("repos"),
                    show = TRUE,
                    session = TRUE) {
  db <- tolower(db)
  if (session && !is.null(.gdb$session) && identical(.gdb$settings$db, db)) {
    return(session_run(f, list(...)))
  }
  check_db_env(db)
  callr::r(
    function(f, db, pkg_path, repos, gdb_opts, ...) {
      options(repos = repos)
      options(gdb_opts)
      if (nzchar(pkg_path)) {
        pkgload::load_all(pkg_path, quiet = TRUE)
      } else {
        library(mmbi.epi)
      }
      conn <- connect_db(db)
      on.exit(DBI::dbDisconnect(conn))
      f(conn, ...)
    },
    args = list(f = f, db = db, pkg_path = path.expand(pkg_path),
                repos = repos, gdb_opts = gdb_options(), ...),
    env = child_env(ld_paths),
    show = show
  )
}
