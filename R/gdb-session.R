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

#' A persistent database session in a separate R process
#'
#' Starting an R process, loading 'mmbi.epi' and connecting to the database
#' takes a few seconds for every [gdb_run()]. `gdb_session()` starts one
#' persistent R process instead (a [callr::r_session]) with the driver
#' libraries on `LD_LIBRARY_PATH`, loads 'mmbi.epi' there and opens the
#' connection once; the connection stays in that process. While the session
#' runs, [gdb_run()] (and so [gdb_fetch_by_ids()], [gdb_add_table()] and
#' [gdb_catalog()]) uses it, which makes repeated calls, and the
#' [gdb_explore()] app, responsive. If the session process has crashed,
#' [gdb_run()] starts it again.
#'
#' Calling `gdb_session()` while a session for the same database runs reuses
#' it; a session for another database is stopped first.
#'
#' @inheritParams gdb_run
#' @param restart Stop a running session and start a new one.
#' @return `gdb_session()` returns the [callr::r_session] invisibly.
#'   `gdb_session_stop()` returns `TRUE` invisibly if a session was stopped.
#'   `gdb_session_running()` returns `TRUE` or `FALSE`.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("RSQLite", quietly = TRUE)) {
#'   gdb_demo(file.path(tempdir(), "gdb_demo_library.sqlite"))
#'   gdb_session("demo")
#'   gdb_run(function(conn) DBI::dbListTables(conn))  # runs in the session
#'   gdb_session_stop()
#' }
#' }
gdb_session <- function(db = getOption("gdb.db", "progress"),
                        ld_paths = getOption("gdb.ld_paths",
                                             c("/usr/dlc/odbc/lib", "/usr/dlc/lib")),
                        pkg_path = getOption("gdb.pkg_path", ""),
                        repos = getOption("repos"),
                        restart = FALSE) {
  db <- tolower(db)
  if (gdb_session_running()) {
    if (!restart && identical(.gdb$settings$db, db)) {
      return(invisible(.gdb$session))
    }
    gdb_session_stop()
  }
  check_db_env(db)
  settings <- list(db = db, ld_paths = ld_paths,
                   pkg_path = path.expand(pkg_path), repos = repos)
  with_cli_status(paste("Starting", db, "session"),
                  session_start(settings))
  invisible(.gdb$session)
}

#' @rdname gdb_session
#' @export
gdb_session_stop <- function() {
  rs <- .gdb$session
  .gdb$session <- NULL
  .gdb$settings <- NULL
  if (is.null(rs)) {
    return(invisible(FALSE))
  }
  if (rs$is_alive()) {
    try(rs$run(function() {
      conn <- get0(".gdb_conn", envir = globalenv())
      if (!is.null(conn)) DBI::dbDisconnect(conn)
    }), silent = TRUE)
    rs$close()
  }
  invisible(TRUE)
}

#' @rdname gdb_session
#' @export
gdb_session_running <- function() {
  !is.null(.gdb$session) && .gdb$session$is_alive()
}

# Package-level state: the running session and the settings it started with.
.gdb <- new.env(parent = emptyenv())

# The database of the running session, else the option.
gdb_default_db <- function() {
  if (!is.null(.gdb$session)) {
    return(.gdb$settings$db)
  }
  getOption("gdb.db", "progress")
}

session_start <- function(settings) {
  rs <- callr::r_session$new(
    options = callr::r_session_options(
      env = child_env(settings$ld_paths)
    ),
    wait = TRUE
  )
  tryCatch(
    rs$run(
      function(db, pkg_path, repos, gdb_opts) {
        options(repos = repos)
        options(gdb_opts)
        if (nzchar(pkg_path)) {
          pkgload::load_all(pkg_path, quiet = TRUE)
        } else {
          library(mmbi.epi)
        }
        assign(".gdb_conn", connect_db(db), envir = globalenv())
        TRUE
      },
      args = list(db = settings$db, pkg_path = settings$pkg_path,
                  repos = settings$repos, gdb_opts = gdb_options())
    ),
    error = function(e) {
      rs$close()
      cli::cli_abort("Could not start the {settings$db} session.", parent = e)
    }
  )
  .gdb$session <- rs
  .gdb$settings <- settings
  invisible(rs)
}

# Run f(conn, ...) in the running session; restart it once if it crashed.
session_run <- function(f, args) {
  run <- function() {
    .gdb$session$run(
      function(f, args, gdb_opts) {
        # the gdb.* options of now, such as gdb.schema
        options(gdb_opts)
        do.call(f, c(list(get(".gdb_conn", envir = globalenv())), args))
      },
      args = list(f = f, args = args, gdb_opts = gdb_options())
    )
  }
  if (!gdb_session_running()) {
    session_restart()
  }
  tryCatch(run(), error = function(e) {
    if (gdb_session_running()) {
      stop(e)
    }
    session_restart()
    run()
  })
}

session_restart <- function() {
  settings <- .gdb$settings
  cli::cli_inform("The {settings$db} session stopped; starting it again.")
  try(.gdb$session$close(), silent = TRUE)
  .gdb$session <- NULL
  session_start(settings)
}

# The gdb.* options, to set in a child process as well.
gdb_options <- function() {
  opts <- options()
  opts[grepl("^gdb[.]", names(opts))]
}

# Environment variables of a child process.
child_env <- function(ld_paths) {
  ld <- paste(c(ld_paths, Filter(nzchar, Sys.getenv("LD_LIBRARY_PATH"))),
              collapse = ":")
  c(callr::rcmd_safe_env(), LD_LIBRARY_PATH = ld, GDB_DEMO_PATH = demo_path())
}
