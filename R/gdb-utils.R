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

# Match column names case-insensitively against `available`; returns the
# spelling in `available`. `table` is only used in the error message.
match_names <- function(x, available, table = "the table") {
  found <- available[match(toupper(x), toupper(available))]
  if (anyNA(found)) {
    missing <- x[is.na(found)]
    n <- length(missing)
    cli::cli_abort("{cli::qty(n)}Column{?s} not found in {table}: {.val {missing}}.")
  }
  found
}

# Functions sent to the separate process are serialized with their
# environment. A function created inside this package would carry a
# reference to the package namespace, which the other process then tries to
# load before 'mmbi.epi' is attached (or loaded from source). Give such
# functions the global environment instead, and refer to package functions
# with `mmbi.epi::`.
child_fn <- function(f) {
  environment(f) <- globalenv()
  f
}

# A join key as a named character vector of length 1: c(x_col = "y_col").
# An unnamed key uses the same name on both sides.
normalize_by <- function(by) {
  if (!is.character(by) || length(by) != 1 || is.na(by)) {
    cli::cli_abort("{.arg by} must be one column name, such as {.code c(loan_Book = \"book_Id\")}.")
  }
  if (is.null(names(by)) || !nzchar(names(by))) {
    names(by) <- by
  }
  by
}

# Make `new` names unique against `existing` (and each other) by appending
# `suffix`, and then a number: bra_Name -> bra_Name_BRANCH -> bra_Name_BRANCH_2.
dedupe_names <- function(new, existing, suffix) {
  out <- new
  for (i in seq_along(out)) {
    taken <- c(existing, out[-i])
    if (out[i] %in% taken) {
      cand <- paste0(new[i], suffix)
      k <- 2
      while (cand %in% taken) {
        cand <- paste0(new[i], suffix, "_", k)
        k <- k + 1
      }
      out[i] <- cand
    }
  }
  out
}

# The innermost message of an error, e.g. of an error in a callr subprocess.
error_message <- function(e) {
  # The messages along the chain of errors, without the wrappers of callr
  # ("in callr subprocess") and without repeats: dbplyr's "Can't query
  # fields." says what failed, its parent why.
  msgs <- character()
  while (inherits(e, "condition")) {
    if (!inherits(e, "callr_error")) {
      # for rlang errors this includes the bullets, without "Error:" and the
      # class header
      msg <- trimws(cli::ansi_strip(rlang::cnd_header(e)))
      body <- cli::ansi_strip(rlang::cnd_body(e))
      if (length(body) && any(nzchar(body))) {
        msg <- paste(c(msg, body[nzchar(body)]), collapse = "\n")
      }
      if (!nzchar(msg)) msg <- trimws(cli::ansi_strip(conditionMessage(e)))
      if (nzchar(msg) && !any(grepl(msg, msgs, fixed = TRUE))) {
        msgs <- c(msgs, msg)
      }
    }
    e <- e$parent
  }
  paste(msgs, collapse = "\n")
}

# Directory of the catalog cache.
cache_dir_default <- function() {
  getOption("gdb.cache_dir", tools::R_user_dir("mmbi.epi", "cache"))
}

# The prefix of the environment variables that connect_db() reads: with the
# prefix "GDB", the driver is in GDB_DRIVER.
env_prefix <- function() {
  prefix <- getOption("gdb.env_prefix", "GDB")
  if (!is.character(prefix) || length(prefix) != 1 || is.na(prefix) || !nzchar(prefix)) {
    cli::cli_abort("Option {.code gdb.env_prefix} must be one string, such as {.val GDB}.")
  }
  prefix
}

# The name of an environment variable that connect_db() reads.
env_name <- function(name) paste0(env_prefix(), "_", name)

# The value of an environment variable that connect_db() reads.
env_value <- function(name) Sys.getenv(env_name(name))

# Environment variables that connect_db() needs, per type of database.
db_env_vars <- function(db) {
  switch(tolower(db),
         progress      = ,
         oracle        = env_name(c("DRIVER", "HOST", "PORT", "DB", "USER")),
         progress_jdbc = c("PROGRESS_JAR", "JAVA_HOME",
                           env_name(c("HOST", "PORT", "DB", "USER"))),
         character())
}

# Stop with a clear error when variables that connect_db() needs are empty.
# Without this, an empty driver name makes unixODBC abort the whole R process.
check_db_env <- function(db) {
  vars <- db_env_vars(db)
  missing <- vars[!nzchar(Sys.getenv(vars))]
  if (length(missing) > 0) {
    one <- length(missing) == 1
    what <- if (one) "environment variable" else "environment variables"
    verb <- if (one) "is" else "are"
    them <- if (one) "it" else "them"
    cli::cli_abort(c(
      "Cannot connect to the {db} database: {what} {.envvar {missing}} {verb} not set.",
      i = "Set {them} in {.file ~/.Renviron} and restart R, or use {.code db = \"demo\"} to try the demo database."
    ), call = NULL)
  }
  invisible(TRUE)
}

# The version of mmbi.epi whose code runs in this R session. (packageVersion()
# reads the installed files instead, which can be newer when mmbi.epi was
# installed again without restarting R.)
loaded_version <- function() {
  unname(getNamespaceVersion("mmbi.epi"))
}

# The installed version when it is newer than the running one, else NULL.
newer_installed <- function() {
  installed <- tryCatch(utils::packageVersion("mmbi.epi"),
                        error = function(e) NULL)
  if (!is.null(installed) && installed > loaded_version()) {
    as.character(installed)
  }
}
