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

#' Explore and join tables in an app
#'
#' `gdb_explore()` opens a 'shiny' app to build a data set step by step:
#' start with a table of the database (or with `data`, a data frame from the
#' R session), then add tables one at a time. Join keys are suggested by
#' [gdb_suggest_keys()]; any column of the current result can be the key,
#' also one added by an earlier step, and the same table can be added more
#' than once. Every table can be filtered before it is fetched: on a date
#' range (also for dates stored as Julian days, see [gdb_dates()]) and with a
#' 'dplyr' expression. In the *Columns* tab you choose, also afterwards,
#' which columns of each step to keep; the steps are then run again. The
#' *R code* tab shows the steps as reproducible code ([steps_to_code()]).
#' That code can also be edited there and run again ("Run edited code"); it
#' is read back into steps with [steps_from_code()], so it must keep the
#' same form. Code that is not understood gives an error and changes
#' nothing. With `code`, the app starts from such code. "Done" closes the
#' app and returns the result, so `res <- gdb_explore()` gives the data
#' frame.
#'
#' The *Result* tab shows columns with Julian days (numbers between 1900
#' and 2100 in a column whose name contains "time" or "date"; option
#' `gdb.date_pattern`) as dates; the returned and downloaded data keep
#' the numbers, so they match the R code.
#'
#' The app starts (or reuses) a [gdb_session()], so every action runs in the
#' same R process with an open connection. A session started by the app is
#' stopped when the app ends.
#'
#' @param data Optional data frame to start from.
#' @param db Type of database, see [connect_db()]. Use `"demo"` to try the
#'   app on the demo database of a library ([gdb_demo()]).
#' @param code Optional R code to start from, as written by
#'   [steps_to_code()] (a string, or lines as from [readLines()]).
#' @param ... Passed on to [shiny::runApp()], such as `launch.browser` or
#'   `port`.
#' @return `gdb_explore()` returns the result when "Done" is clicked, else
#'   `NULL`. `gdb_explore_app()` returns the app (a `shiny.appobj`).
#' @export
#' @examples
#' \dontrun{
#' res <- gdb_explore(db = "demo")
#'
#' loans <- gdb_run(function(conn) {
#'   conn |> gdb_tbl("LOAN") |> utils::head(500) |> dplyr::collect()
#' }, db = "demo")
#' res <- gdb_explore(loans, db = "demo")
#'
#' # continue from code saved earlier
#' res <- gdb_explore(db = "demo", code = readLines("my_steps.R"))
#' }
gdb_explore <- function(data = NULL, db = gdb_default_db(), code = NULL, ...) {
  data_name <- if (is.null(data)) NULL else deparse1(substitute(data))
  app <- gdb_explore_app(data, db = db, data_name = data_name, code = code)
  shiny::runApp(app, ...)
}

#' @param data_name Name of `data` in the R code.
#' @rdname gdb_explore
#' @export
gdb_explore_app <- function(data = NULL, db = gdb_default_db(),
                            data_name = "x", code = NULL) {
  db <- tolower(db)
  if (!is.null(newer_installed())) {
    cli::cli_warn(c(
      "This R session runs mmbi.epi {loaded_version()}, but {newer_installed()} is installed.",
      i = "Restart R to use the new version (in Positron: Session > Restart R)."
    ))
  }
  if (!is.null(data) && !is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  if (is.null(data_name) || !grepl("^[.A-Za-z][.A-Za-z0-9_]*$", data_name)) {
    data_name <- "x"
  }
  shiny::shinyApp(explore_ui(db, has_data = !is.null(data)),
                  explore_server(data, db, data_name, code))
}

explore_ui <- function(db, has_data) {
  demo <- db == "demo"
  title <- shiny::span(
    class = "d-flex align-items-center",
    "mmbi.epi",
    shiny::span(class = "text-muted small ms-2", loaded_version()),
    if (!is.null(newer_installed())) {
      shiny::span(class = "badge bg-danger ms-2", id = "restart-badge",
                  paste0("Version ", newer_installed(),
                         " is installed: restart R to use it"))
    },
    if (demo) shiny::span(class = "badge bg-warning text-dark ms-2",
                          id = "demo-badge",
                          shiny::HTML("DEMO &ndash; library"))
  )
  start_card <- if (!has_data) {
    bslib::card(
      bslib::card_header("1. Start table"),
      shiny::selectizeInput("start_table", "Table", choices = NULL),
      shiny::selectizeInput("start_cols", "Columns (empty = all)",
                            choices = NULL, multiple = TRUE),
      filter_inputs("start"),
      shiny::numericInput("start_n", "Max rows (empty = all)", value = 1000,
                          min = 1),
      shiny::actionButton("start_go", "Fetch start table",
                          class = "btn-primary")
    )
  }
  join_card <- bslib::card(
    bslib::card_header(if (has_data) "Add table" else "2. Add table"),
    shiny::selectizeInput("add_table", "Table", choices = NULL),
    shiny::selectizeInput("add_cols", "Columns (empty = all)",
                          choices = NULL, multiple = TRUE),
    shiny::selectInput("left_key", "Key in current result", choices = NULL),
    shiny::selectInput("right_key", "Key in new table", choices = NULL),
    shiny::uiOutput("key_hint"),
    filter_inputs("add"),
    shiny::selectInput("add_first", "Only the first row per key, by",
                       choices = c("(all rows)" = "")),
    shiny::radioButtons("join_type", "Join", inline = TRUE,
                        choices = c("left", "inner")),
    shiny::radioButtons("join_method", "Method", inline = TRUE,
                        choices = join_methods(TRUE),
                        selected = "database"),
    shiny::actionButton("join_go", "Fetch and join", class = "btn-primary")
  )
  bslib::page_sidebar(
    title = title,
    window_title = if (demo) "mmbi.epi - DEMO" else "mmbi.epi",
    sidebar = bslib::sidebar(
      width = 380,
      start_card,
      join_card,
      bslib::card(
        shiny::downloadButton("download_csv", "CSV"),
        shiny::downloadButton("download_rds", "RDS"),
        shiny::actionButton("done", "Done", class = "btn-success")
      )
    ),
    bslib::navset_card_tab(
      id = "tabs",
      bslib::nav_panel(
        "Result",
        shiny::textOutput("result_info"),
        shiny::textOutput("match_info"),
        shiny::checkboxInput("show_dates", "Show Julian days as dates",
                             value = TRUE),
        DT::DTOutput("result")
      ),
      bslib::nav_panel(
        "Columns",
        shiny::selectInput("col_step", "Columns of", choices = NULL,
                           width = "100%"),
        shiny::uiOutput("col_picker"),
        shiny::textOutput("columns_title"),
        DT::DTOutput("columns")
      ),
      bslib::nav_panel(
        "Steps",
        shiny::uiOutput("last_sql"),
        shiny::uiOutput("steps"),
        shiny::actionButton("undo", "Undo last step")
      ),
      bslib::nav_panel(
        "R code",
        shiny::div(
          class = "mb-2",
          shiny::actionButton("code_run", "Run edited code",
                              class = "btn-primary btn-sm"),
          shiny::actionButton("code_reset", "Reset",
                              class = "btn-outline-secondary btn-sm"),
          shiny::tags$button(
            "Copy", class = "btn btn-outline-secondary btn-sm",
            onclick = "navigator.clipboard.writeText(document.getElementById('code_edit').value)"
          )
        ),
        shiny::helpText(
          "Edit the code and click \"Run edited code\" to run it as steps.",
          "Keep the form of the generated code; code that is not understood",
          "gives an error and changes nothing."
        ),
        shiny::tagAppendAttributes(
          shiny::textAreaInput("code_edit", NULL, rows = 24, width = "100%",
                               resize = "vertical"),
          .cssSelector = "textarea",
          style = "font-family: monospace; font-size: 0.85em;",
          spellcheck = "false"
        )
      )
    )
  )
}

# Choices of the join method; "database" only while it is possible.
join_methods <- function(database) {
  c("in database" = if (database) "database", "in R (id list)" = "ids")
}

# Inputs for a date filter and a filter expression; `prefix` is "start" or
# "add".
filter_inputs <- function(prefix) {
  id <- function(x) paste0(prefix, "_", x)
  shiny::tagList(
    shiny::selectInput(id("date_col"), "Date filter on",
                       choices = c("(none)" = "")),
    shiny::conditionalPanel(
      sprintf("input.%s != ''", id("date_col")),
      shiny::dateRangeInput(id("dates"), "From - until (both included)",
                            start = Sys.Date() - 30, end = Sys.Date(),
                            separator = "to"),
      shiny::radioButtons(id("julian"), "Stored as", inline = TRUE,
                          choices = c("Julian days" = "julian",
                                      "Date / time" = "date"))
    ),
    shiny::textInput(id("filter"), "Filter (dplyr expression)",
                     placeholder = if (prefix == "start") "e.g. loan_Branch == 3"
                                   else "e.g. book_Year >= 2000")
  )
}

explore_server <- function(data, db, data_name, start_code = NULL) {
  function(input, output, session) {
    started <- !gdb_session_running() || !identical(gdb_default_db(), db)
    session_ok <- !is.null(gdb_notify_errors(
      with_notification("Starting the database session", gdb_session(db))
    ))
    # without a session the catalog would fail with the same error again
    catalog <- if (session_ok) gdb_notify_errors(
      with_notification("Reading the catalog", gdb_catalog(db = db))
    )
    if (is.null(catalog)) {
      catalog <- data.frame(table = character(), column = character(),
                            position = integer(), type = character())
    }
    shiny::onStop(function() if (started) gdb_session_stop())
    tables <- sort(unique(catalog$table))
    table_cols <- function(t) catalog$column[catalog$table == t]
    is_date_type <- function(t, col) {
      type <- catalog$type[catalog$table == t & catalog$column == col]
      length(type) == 1 && grepl("date|time", type, ignore.case = TRUE)
    }
    # date-like columns first: a date type, or "time"/"date" in the name
    date_choices <- function(t) {
      cols <- table_cols(t)
      pattern <- getOption("gdb.date_pattern", "(time|date)")
      likely <- vapply(cols, function(col) is_date_type(t, col) ||
                         grepl(pattern, col, ignore.case = TRUE), TRUE)
      c("(none)" = "", cols[likely], cols[!likely])
    }

    state <- shiny::reactiveValues(steps = list(), results = list(),
                                   last_sql = NULL)
    # errors become notifications; the SQL of a failed query is kept to show
    # in the Steps tab
    notify_errors <- function(expr) {
      gdb_notify_errors(expr, on_error = function(e) {
        sql <- gdb_sql(e)
        if (!is.null(sql)) state$last_sql <- list(sql = sql, ok = FALSE)
      })
    }
    if (!is.null(data)) {
      state$steps <- list(gdb_step_start_data(data_name))
      state$results <- list(data)
    }
    current <- shiny::reactive({
      n <- length(state$results)
      if (n == 0) NULL else state$results[[n]]
    })
    db_chain <- shiny::reactive({
      # a join in the database is possible while all steps so far are
      steps <- state$steps
      length(steps) > 0 && steps[[1]]$source == "database" &&
        all(vapply(steps[-1], function(s) s$method == "database", TRUE))
    })

    shiny::updateSelectizeInput(session, "start_table", choices = tables,
                                selected = "", server = TRUE)
    shiny::updateSelectizeInput(session, "add_table", choices = tables,
                                selected = "", server = TRUE)

    # filters --------------------------------------------------------------
    update_date_cols <- function(prefix, t) {
      shiny::updateSelectInput(session, paste0(prefix, "_date_col"),
                               choices = date_choices(t), selected = "")
    }
    observe_date_col <- function(prefix, table_input) {
      shiny::observeEvent(input[[paste0(prefix, "_date_col")]], {
        col <- input[[paste0(prefix, "_date_col")]]
        if (!nzchar(col)) return()
        julian <- !is_date_type(input[[table_input]], col)
        shiny::updateRadioButtons(session, paste0(prefix, "_julian"),
                                  selected = if (julian) "julian" else "date")
      })
    }
    observe_date_col("start", "start_table")
    observe_date_col("add", "add_table")
    # the filters of the start or add form
    read_filters <- function(prefix) {
      col <- input[[paste0(prefix, "_date_col")]]
      range <- input[[paste0(prefix, "_dates")]]
      dates <- if (!is.null(col) && nzchar(col) && length(range) == 2) {
        gdb_dates(col,
                  from = if (!is.na(range[1])) range[1],
                  # the form includes the end date: `to` is the day after
                  to = if (!is.na(range[2])) range[2] + 1,
                  julian = identical(input[[paste0(prefix, "_julian")]], "julian"))
      }
      list(dates = dates, filter = input[[paste0(prefix, "_filter")]])
    }

    # start ----------------------------------------------------------------
    shiny::observeEvent(input$start_table, {
      shiny::updateSelectizeInput(session, "start_cols",
                                  choices = table_cols(input$start_table),
                                  selected = character())
      update_date_cols("start", input$start_table)
    }, ignoreInit = TRUE)

    set_steps <- function(steps, results) {
      state$steps <- steps
      state$results <- results
      sql <- if (length(results)) gdb_sql(results[[length(results)]])
      state$last_sql <- if (!is.null(sql)) list(sql = sql, ok = TRUE)
      shiny::updateSelectInput(session, "col_step",
                               choices = col_step_choices(steps),
                               selected = as.character(length(steps)))
    }

    shiny::observeEvent(input$start_go, {
      shiny::req(input$start_table)
      notify_errors({
        n <- input$start_n
        f <- read_filters("start")
        step <- gdb_step_start_table(
          input$start_table,
          select = if (length(input$start_cols)) input$start_cols,
          filter = f$filter, dates = f$dates,
          n = if (is.null(n) || is.na(n)) NULL else n
        )
        res <- with_notification(
          paste("Fetching", input$start_table),
          gdb_run_steps(list(step), db = db)
        )
        # a new start replaces all steps
        set_steps(list(step), list(res))
      })
    })

    # add table ------------------------------------------------------------
    shiny::observeEvent(list(input$add_table, current()), {
      t <- input$add_table
      if (is.null(t) || !nzchar(t)) return()
      shiny::updateSelectizeInput(session, "add_cols",
                                  choices = table_cols(t),
                                  selected = character())
      update_date_cols("add", t)
      shiny::updateSelectInput(session, "add_first",
                               choices = c("(all rows)" = "", table_cols(t)),
                               selected = "")
      x_cols <- names(current())
      sug <- if (length(x_cols)) gdb_suggest_keys(x_cols, t, catalog) else NULL
      left <- if (!is.null(sug) && nrow(sug)) sug$x_col[1] else NULL
      right <- if (!is.null(sug) && nrow(sug)) sug$y_col[1] else NULL
      shiny::updateSelectInput(session, "left_key", choices = x_cols,
                               selected = left)
      shiny::updateSelectInput(session, "right_key", choices = table_cols(t),
                               selected = right)
      output$key_hint <- shiny::renderUI({
        if (is.null(sug) || nrow(sug) == 0) {
          return(shiny::helpText("No key suggested: pick both keys."))
        }
        shiny::helpText(paste0(
          "Suggested: ",
          paste(utils::head(sprintf("%s = %s", sug$x_col, sug$y_col), 3),
                collapse = "; ")
        ))
      })
    }, ignoreInit = TRUE)

    shiny::observe({
      # in the database is the default whenever it is possible
      shiny::updateRadioButtons(session, "join_method",
                                choices = join_methods(db_chain()),
                                selected = if (db_chain()) "database" else "ids",
                                inline = TRUE)
    })

    shiny::observeEvent(input$join_go, {
      shiny::req(current(), input$add_table, input$left_key, input$right_key)
      notify_errors({
        f <- read_filters("add")
        step <- gdb_step_join(
          input$add_table,
          by = stats::setNames(input$right_key, input$left_key),
          select = if (length(input$add_cols)) input$add_cols,
          filter = f$filter, dates = f$dates,
          first = input$add_first,
          type = input$join_type,
          method = if (db_chain()) input$join_method else "ids"
        )
        res <- with_notification(
          paste("Fetching and joining", input$add_table),
          if (step$method == "database") {
            gdb_run_steps(c(state$steps, list(step)), db = db)
          } else {
            gdb_add_table(current(), step$table, by = step$by,
                          select = step$select, filter = step$filter,
                          dates = step$dates, first = step$first,
                          type = step$type, db = db)
          }
        )
        set_steps(c(state$steps, list(step)), c(state$results, list(res)))
        shiny::updateSelectizeInput(session, "add_table", selected = "")
        shiny::updateTextInput(session, "add_filter", value = "")
      })
    })

    # undo -----------------------------------------------------------------
    shiny::observeEvent(input$undo, {
      n <- length(state$steps)
      if (n <= 1 && !is.null(data)) return()  # the data cannot be undone
      if (n == 0) return()
      steps <- state$steps[-n]
      results <- state$results[-n]
      if (length(steps) && is.null(results[[length(results)]])) {
        # part of one database query: run the remaining steps again
        res <- notify_errors(with_notification(
          "Fetching again", gdb_run_steps(steps, data = data, db = db)
        ))
        if (is.null(res)) return()
        results[[length(results)]] <- res
      }
      set_steps(steps, results)
    })

    # result ---------------------------------------------------------------
    output$result_info <- shiny::renderText({
      res <- current()
      if (is.null(res)) return("No result yet: fetch a start table.")
      sprintf("%s rows, %s columns", format(nrow(res), big.mark = ","),
              ncol(res))
    })
    output$match_info <- shiny::renderText({
      res <- current()
      if (is.null(res) || length(state$steps) < 2) return("")
      paste("Last join:", match_text(attr(res, "gdb_match")))
    })
    output$result <- DT::renderDT({
      res <- current()
      shiny::req(res)
      res <- as.data.frame(res)
      if (isTRUE(input$show_dates)) {
        for (col in julian_columns(res)) {
          res[[col]] <- oracle_julian_to_datetime(res[[col]])
        }
      }
      DT::datatable(res, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE))
    })

    # columns --------------------------------------------------------------
    col_step_choices <- function(steps) {
      c("Table selected in the sidebar" = "0",
        stats::setNames(as.character(seq_along(steps)),
                        sprintf("Step %d: %s", seq_along(steps),
                                vapply(steps, format, ""))))
    }
    # all columns of the table of step i
    step_columns <- function(step) {
      if (step$kind == "start" && step$source == "data") names(data)
      else table_cols(step$table)
    }
    step_table <- function(step) {
      if (step$kind == "start" && step$source == "data") step$name else step$table
    }
    selected_step <- shiny::reactive({
      i <- suppressWarnings(as.integer(input$col_step))
      if (length(i) == 0 || is.na(i) || i < 1 || i > length(state$steps)) NULL
      else i
    })
    sidebar_table <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$start_table, sidebar_table(input$start_table))
    shiny::observeEvent(input$add_table, {
      if (nzchar(input$add_table)) sidebar_table(input$add_table)
    })
    shown_table <- shiny::reactive({
      i <- selected_step()
      if (is.null(i)) sidebar_table() else step_table(state$steps[[i]])
    })

    output$col_picker <- shiny::renderUI({
      i <- selected_step()
      if (is.null(i)) {
        return(shiny::helpText(
          "Pick a step to choose which of its columns to keep."
        ))
      }
      step <- state$steps[[i]]
      all <- step_columns(step)
      keep <- keep_columns(all, step$select, step$exclude)
      shiny::tagList(
        shiny::checkboxGroupInput("col_keep", NULL, choices = all,
                                  selected = keep, inline = TRUE),
        shiny::div(class = "d-flex gap-2 align-items-center",
                   shiny::actionLink("col_all", "All"), shiny::span("|"),
                   shiny::actionLink("col_none", "None")),
        shiny::div(class = "mt-2 mb-3",
                   shiny::actionButton("col_apply", "Apply and fetch again",
                                       class = "btn-primary btn-sm"))
      )
    })
    shiny::observeEvent(input$col_all, {
      i <- selected_step()
      shiny::req(i)
      shiny::updateCheckboxGroupInput(
        session, "col_keep", selected = step_columns(state$steps[[i]])
      )
    })
    shiny::observeEvent(input$col_none, {
      shiny::updateCheckboxGroupInput(session, "col_keep",
                                      selected = character())
    })
    shiny::observeEvent(input$col_apply, {
      i <- selected_step()
      shiny::req(i)
      steps <- state$steps
      step <- steps[[i]]
      all <- step_columns(step)
      keep <- all[all %in% input$col_keep]
      # keys that later steps join on must stay
      later_keys <- unlist(lapply(steps[-seq_len(i)], function(s) names(s$by)))
      own_key <- if (step$kind == "join") unname(step$by)
      needed <- setdiff(all[toupper(all) %in% toupper(c(later_keys, own_key))],
                        keep)
      if (length(needed)) {
        shiny::showNotification(
          paste("Kept because later steps join on it:",
                paste(needed, collapse = ", ")),
          type = "warning"
        )
        keep <- all[all %in% c(keep, needed)]
      }
      drop <- setdiff(all, keep)
      step$select <- NULL
      step$exclude <- NULL
      if (length(drop) > length(keep)) {
        step$select <- keep
      } else if (length(drop) > 0) {
        step$exclude <- drop
      }
      steps[[i]] <- step
      results <- notify_errors(with_notification(
        "Fetching again", gdb_run_steps_all(steps, data = data, db = db)
      ))
      if (!is.null(results)) {
        set_steps(steps, results)
        shiny::updateSelectInput(session, "col_step", selected = as.character(i))
      }
    })

    output$columns_title <- shiny::renderText({
      t <- shown_table()
      if (is.null(t) || !nzchar(t)) "Select a table to see its columns."
      else paste("Catalog of", t)
    })
    output$columns <- DT::renderDT({
      t <- shown_table()
      shiny::req(t, t %in% catalog$table)
      DT::datatable(catalog[catalog$table == t, , drop = FALSE],
                    rownames = FALSE,
                    options = list(pageLength = 25, dom = "ft"))
    })

    # steps and code -------------------------------------------------------
    output$steps <- shiny::renderUI({
      if (length(state$steps) == 0) return(shiny::p("No steps yet."))
      items <- lapply(seq_along(state$steps), function(i) {
        shiny::tags$li(format(state$steps[[i]]),
                       step_sql_ui(state$results, i))
      })
      shiny::tags$ol(items)
    })
    output$last_sql <- shiny::renderUI({
      last <- state$last_sql
      if (is.null(last)) return(NULL)
      shiny::div(
        class = "mb-3",
        shiny::tags$h6(if (last$ok) "Last query sent to the database"
                       else "Last query sent to the database (failed)",
                       class = if (!last$ok) "text-danger"),
        if (length(last$sql) > 1) {
          shiny::helpText(sprintf(
            "First of %d queries; the others differ only in the ids.",
            length(last$sql)))
        },
        sql_pre(last$sql[1])
      )
    })
    code <- shiny::reactive({
      if (length(state$steps) == 0) return("")
      steps_to_code(state$steps, data_name = data_name, db = db)
    })
    # the editor shows the code of the current steps
    shiny::observe({
      shiny::updateTextAreaInput(session, "code_edit", value = code())
    })
    shiny::observeEvent(input$code_reset, {
      shiny::updateTextAreaInput(session, "code_edit", value = code())
    })
    # read edited code back into steps and run them; on any error nothing
    # changes
    run_code <- function(text) {
      notify_errors({
        steps <- steps_from_code(text, data_name = if (!is.null(data)) data_name)
        results <- with_notification(
          "Running the code", gdb_run_steps_all(steps, data = data, db = db)
        )
        set_steps(steps, results)
        TRUE
      })
    }
    shiny::observeEvent(input$code_run, run_code(input$code_edit))

    output$download_csv <- shiny::downloadHandler(
      filename = function() "gdb_result.csv",
      content = function(file) utils::write.csv(current(), file, row.names = FALSE)
    )
    output$download_rds <- shiny::downloadHandler(
      filename = function() "gdb_result.rds",
      content = function(file) saveRDS(current(), file)
    )
    shiny::observeEvent(input$done, shiny::stopApp(current()))

    if (!is.null(data)) {
      set_steps(state$steps, state$results)
    }
    if (!is.null(start_code) && session_ok) {
      run_code(start_code)
    }

    # for tests
    shiny::exportTestValues(n_steps = length(state$steps), code = code())
  }
}

# Show a notification while `expr` runs.
with_notification <- function(msg, expr) {
  if (is.null(shiny::getDefaultReactiveDomain())) {
    return(expr)
  }
  id <- shiny::showNotification(paste0(msg, "..."), duration = NULL,
                                closeButton = FALSE)
  on.exit(shiny::removeNotification(id), add = TRUE)
  expr
}

# Evaluate `expr`; show an error as a notification and return NULL.
# `on_error` is called with the error first.
gdb_notify_errors <- function(expr, on_error = NULL) {
  tryCatch(expr, error = function(e) {
    if (!is.null(on_error)) on_error(e)
    msg <- error_message(e)
    if (!is.null(gdb_sql(e))) {
      # the SQL is shown in the Steps tab, not in the notification
      msg <- sub("\nSQL sent to the database:.*$", "", msg)
      msg <- paste0(msg, "\nThe SQL is in the Steps tab.")
    }
    if (!is.null(shiny::getDefaultReactiveDomain())) {
      shiny::showNotification(shiny::div(style = "white-space: pre-wrap;", msg),
                              type = "error", duration = 15)
    } else {
      cli::cli_warn("{msg}")
    }
    NULL
  })
}

# The SQL of step `i`, folded away, for the Steps tab.
step_sql_ui <- function(results, i) {
  res <- if (i <= length(results)) results[[i]]
  if (is.null(res)) {
    # part of the single query of a later step
    later <- which(!vapply(results, is.null, TRUE))
    k <- later[later > i][1]
    if (is.na(k)) return(NULL)
    return(shiny::div(class = "text-muted small",
                      sprintf("Part of the query of step %d.", k)))
  }
  sql <- gdb_sql(res)
  if (is.null(sql)) return(NULL)
  label <- if (length(sql) > 1) {
    sprintf("SQL (first of %d queries; the others differ only in the ids)",
            length(sql))
  } else {
    "SQL"
  }
  shiny::tags$details(shiny::tags$summary(label, class = "small"),
                      sql_pre(sql[1]))
}

sql_pre <- function(sql) {
  shiny::tags$pre(class = "small border rounded p-2 bg-light",
                  style = "white-space: pre-wrap; max-height: 20em; overflow: auto;",
                  sql)
}
