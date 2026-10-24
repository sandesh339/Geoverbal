#' Open the graphical geospatial chat pane
#'
#' Opens a local Shiny gadget in the RStudio Viewer pane. The pane shows discovered
#' data, questions about ambiguous sources, the complete proposed R code, and
#' the result. Generated code runs only after the Run button is pressed.
#'
#' @param agent A `geo_agent`. `NULL` uses OpenAI when a request is submitted.
#' @param viewer A Shiny viewer function. Defaults to the RStudio Viewer pane.
#' @return Invisibly returns the last `geo_run`, or `NULL` if no code was run.
#' @export
geo_chat_window <- function(agent = NULL, viewer = NULL) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Install the optional `shiny` package for the graphical chat window.",
         call. = FALSE)
  }
  if (!interactive()) {
    stop("`geo_chat_window()` requires an interactive R session.", call. = FALSE)
  }
  if (!is.null(agent) && !inherits(agent, "geo_agent")) {
    stop("`agent` must be a geo_agent.", call. = FALSE)
  }
  if (is.null(viewer)) {
    viewer <- shiny::paneViewer(minHeight = "maximize")
  }
  app <- shiny::shinyApp(geo_chat_ui(), geo_chat_server(agent))
  invisible(shiny::runGadget(app, viewer = viewer, stopOnCancel = FALSE))
}

geo_chat_ui <- function() {
  css <- system.file("www", "chat.css", package = "geoverbal")
  js <- system.file("www", "chat.js", package = "geoverbal")
  shiny::fluidPage(
    if (nzchar(css)) shiny::includeCSS(css),
    if (nzchar(js)) shiny::includeScript(js),
    shiny::tags$div(
      class = "gv-app",
      shiny::tags$header(
        class = "gv-header",
        shiny::tags$div(class = "gv-header-leading",
          shiny::tags$button(
            type = "button", id = "toggle_data", class = "gv-sidebar-toggle",
            `aria-controls` = "project_sidebar", `aria-expanded` = "false",
            shiny::tags$span(class = "gv-sidebar-toggle-icon", "\u2630"),
            shiny::tags$span("Data")
          ),
          shiny::tags$div(class = "gv-brand",
            shiny::tags$span(class = "gv-brand-mark", "G"),
            shiny::tags$span("Geoverbal")
          )
        ),
        shiny::actionButton("close", "Close", class = "gv-close")
      ),
      shiny::tags$div(class = "gv-sidebar-backdrop", `aria-hidden` = "true"),
      shiny::tags$aside(
        id = "project_sidebar", class = "gv-sidebar", inert = "",
        `aria-hidden` = "true", `aria-label` = "Project data",
        shiny::tags$div(class = "gv-sidebar-heading",
          shiny::tags$div(
            shiny::tags$h3("Project data"),
            shiny::tags$span(class = "gv-data-count",
                             shiny::textOutput("catalog_count", inline = TRUE))
          ),
          shiny::tags$button(type = "button", id = "close_data",
                             class = "gv-sidebar-dismiss", `aria-label` = "Close project data",
                             "\u00d7")
        ),
        shiny::tags$div(class = "gv-sidebar-body",
          shiny::tags$div(class = "gv-data-path", shiny::textOutput("project_root")),
          shiny::selectInput("selected_sources", "Use specific sources (optional)",
                             choices = character(), multiple = TRUE),
          shiny::tags$p(class = "gv-hint",
                        "Leave empty to let Geoverbal suggest data."),
          shiny::checkboxInput(
            "allow_inspect",
            "Let the assistant read a few rows and summary statistics (sent to the model)",
            value = FALSE),
          shiny::tags$div(class = "gv-data-actions",
            shiny::actionButton("refresh", "Refresh data", class = "gv-refresh")
          ),
          shiny::tags$div(class = "gv-catalog-section",
            shiny::tags$h4("Available sources"),
            shiny::tags$div(class = "gv-catalog", shiny::tableOutput("catalog_table"))
          )
        )
      ),
      shiny::tags$main(
        class = "gv-main",
        shiny::tags$div(class = "gv-conversation",
          shiny::tags$div(class = "gv-history", shiny::uiOutput("history")),
          shiny::uiOutput("proposal"),
          shiny::uiOutput("run_controls"),
          shiny::uiOutput("result_panel")
        )
      ),
      shiny::tags$div(class = "gv-composer-shell",
        shiny::tags$div(class = "gv-compose",
          shiny::textAreaInput("prompt", label = "Message", rows = 2,
                               placeholder = "Ask about your data, or any R question..."),
          shiny::tags$div(class = "gv-compose-actions",
            shiny::tags$span(class = "gv-status",
                             shiny::textOutput("status", inline = TRUE)),
            shiny::tags$button(type = "button", id = "plan",
                               class = "btn gv-send", "Send")
          )
        ),
        shiny::tags$p(class = "gv-composer-note",
                      "Code runs only after you review it. Text answers need no review.")
      )
    )
  )
}

geo_source_labels <- function(entries) {
  if (!nrow(entries)) return(character())
  stats::setNames(entries$id,
                  paste0(entries$id, "  [", entries$kind, "] ", entries$name))
}

geo_is_repair_request <- function(request) {
  # Questions such as "why did this fail?" or "what does this error mean?"
  # should be answered, not treated as a request to rewrite the code.
  question <- grepl("^\\s*(what|why|how|which|where|when|who|explain|tell me|is|are|does|do|did|can you explain)\\b|\\?\\s*$",
                    request, ignore.case = TRUE, perl = TRUE)
  !question && grepl(
    "\\b(error|failed|failure|fix|repair|retry|problem|didn't work|doesn't work)\\b",
    request, ignore.case = TRUE, perl = TRUE)
}

# A compact summary of the conversation, sent to the model so follow-ups such
# as "explain that code" or "why did it fail" have something to refer to.
geo_history_text <- function(messages, plan = NULL, run = NULL,
                             max_chars = 6000L) {
  lines <- character()
  chat <- Filter(function(m) m$role %in% c("user", "assistant"), messages)
  for (m in utils::tail(chat, 8L)) {
    prefix <- if (identical(m$role, "user")) "User: " else "Assistant: "
    lines <- c(lines, paste0(prefix, m$text))
  }
  if (!is.null(plan) && identical(plan$status, "ready")) {
    state_label <- if (is.null(run)) "not run yet" else run$status
    lines <- c(lines, "", paste0("Most recent proposed code (", state_label, "):"),
               plan$code)
    if (!is.null(run)) {
      if (!is.null(run$error)) {
        lines <- c(lines, paste("Run error:", run$error))
      } else if (!is.null(run$result)) {
        lines <- c(lines, paste("Result class:",
                                paste(class(run$result), collapse = "/")))
      }
    }
  }
  text <- paste(lines, collapse = "\n")
  if (nchar(text) > max_chars) {
    text <- paste0("...", substr(text, nchar(text) - max_chars + 4L, nchar(text)))
  }
  text
}

geo_failed_run_context <- function(plan, run, follow_up = NULL) {
  paste(
    "The previous approved analysis failed. Propose corrected code for review.",
    "Keep the same selected source IDs. Do not ask for code or an error message;",
    "both are included below. Do not execute the revision.",
    "Original request:", plan$prompt,
    "Selected source IDs:", paste(plan$source_ids, collapse = ", "),
    "Failed R code:\n", run$code,
    "Run error:\n", run$error,
    if (!is.null(follow_up)) paste("User follow-up:", follow_up) else "",
    sep = "\n"
  )
}

geo_draw_result <- function(value) {
  if (inherits(value, "sf")) {
    plot(sf::st_geometry(value))
  } else if (inherits(value, c("SpatRaster", "SpatVector"))) {
    terra::plot(value)
  } else if (inherits(value, "ggplot")) {
    print(value)
  }
}

geo_archived_result_ui <- function(message) {
  answer <- message$run
  if (is.null(answer)) return(NULL)
  value <- answer$result
  show_image <- !is.null(answer$plot_path) && file.exists(answer$plot_path)
  show_plot <- inherits(value, c("sf", "SpatRaster", "SpatVector", "ggplot"))
  show_table <- is.data.frame(value) && !show_plot
  shiny::tags$div(class = "gv-archived-result",
    shiny::tags$strong(if (identical(answer$status, "complete")) "Result" else "Run error"),
    if (!is.null(answer$error)) shiny::tags$p(answer$error),
    if (show_image) shiny::imageOutput(paste0("archive_image_", message$id)),
    if (show_plot && !show_image) shiny::plotOutput(
      paste0("archive_plot_", message$id), height = "300px"),
    if (show_table) shiny::tags$pre(class = "gv-result-value",
      paste(utils::capture.output(print(utils::head(value, 12L))), collapse = "\n")),
    if (!is.null(value) && !show_plot && !show_table) shiny::tags$pre(
      class = "gv-result-value",
      paste(utils::capture.output(print(value)), collapse = "\n")),
    if (!is.null(answer$output_dir)) shiny::tags$p("Files: ",
      shiny::tags$code(answer$output_dir))
  )
}

geo_archived_plan_ui <- function(message) {
  plan <- message$plan
  # Open by default so earlier analyses stay visible exactly as they were
  # when a new question is asked. The reader can still collapse them.
  shiny::tags$details(class = "gv-archive", open = NA,
    shiny::tags$summary(if (is.null(message$run))
      "View earlier proposed analysis" else
      if (identical(message$run$status, "complete"))
        "View earlier analysis and result" else "View earlier analysis and error"),
    shiny::tags$div(class = "gv-archive-content",
      shiny::tags$p(plan$summary),
      shiny::tags$strong("Selected sources"),
      shiny::tags$ul(lapply(plan$source_ids, shiny::tags$li)),
      if (length(plan$assumptions)) shiny::tagList(
        shiny::tags$strong("Assumptions"),
        shiny::tags$ul(lapply(plan$assumptions, shiny::tags$li))),
      shiny::tags$strong("R code"),
      shiny::tags$pre(class = "gv-code", plan$code),
      geo_archived_result_ui(message)
    )
  )
}

geo_chat_server <- function(agent = NULL) {
  function(input, output, session) {
    state <- shiny::reactiveValues(
      catalog = NULL, plan = NULL, plan_message_id = NULL,
      run = NULL, messages = list(), selected_sources = character(),
      clarification_count = 0L,
      status = "Ready"
    )

    add_message <- function(role, text) {
      id <- length(state$messages) + 1L
      state$messages <- append(state$messages,
                               list(list(id = id,
                                         role = role, text = as.character(text))))
      invisible(id)
    }

    archive_current <- function() {
      plan <- state$plan
      if (is.null(plan) || !identical(plan$status, "ready")) return(invisible(NULL))
      id <- length(state$messages) + 1L
      answer <- state$run
      state$messages <- append(state$messages,
        list(list(id = id, role = "archive", plan = plan, run = answer)))
      if (!is.null(answer) && !is.null(answer$plot_path) &&
          file.exists(answer$plot_path)) {
        local({
          image_path <- answer$plot_path
          output[[paste0("archive_image_", id)]] <- shiny::renderImage(
            list(src = image_path, contentType = "image/png",
                 alt = "Earlier analysis plot"), deleteFile = FALSE)
        })
      } else if (!is.null(answer) && inherits(answer$result,
          c("sf", "SpatRaster", "SpatVector", "ggplot"))) {
        local({
          value <- answer$result
          output[[paste0("archive_plot_", id)]] <- shiny::renderPlot(
            geo_draw_result(value))
        })
      }
      invisible(id)
    }

    scan_data <- function() {
      catalog <- tryCatch(
        geo_catalog(root = if (is.null(agent)) NULL else agent$root,
                    envir = if (is.null(agent)) .GlobalEnv else agent$envir),
        error = function(e) e
      )
      if (inherits(catalog, "error")) {
        state$status <- paste("Catalog error:", conditionMessage(catalog))
        return(invisible(NULL))
      }
      state$catalog <- catalog
      shiny::updateSelectInput(session, "selected_sources",
                               choices = geo_source_labels(catalog$entries),
                               selected = character())
      state$status <- "Data catalog ready"
      invisible(catalog)
    }

    # Tell the page the server finished without adding a message, so the
    # Send button cannot stay disabled.
    idle <- function(immediate = TRUE) {
      tryCatch(session$sendCustomMessage("gv_idle",
                                         list(immediate = isTRUE(immediate))),
               error = function(e) NULL)
    }

    submit_request <- function(request, sources = NULL, show_user = TRUE,
                               repair = FALSE, continuation = FALSE,
                               require_code = FALSE) {
      request <- trimws(request)
      if (!nzchar(request)) {
        state$status <- "Enter a request first"
        idle()
        return(invisible(NULL))
      }
      failed_plan <- state$plan
      failed_run <- state$run
      history <- geo_history_text(state$messages, failed_plan, failed_run)
      can_repair <- !is.null(failed_plan) && !is.null(failed_run) &&
        identical(failed_run$status, "error") &&
        (is.null(sources) || setequal(sources, failed_plan$source_ids))
      repair <- can_repair &&
        (isTRUE(repair) || geo_is_repair_request(request))
      context <- if (repair) geo_failed_run_context(
        failed_plan, failed_run, if (isTRUE(show_user)) request else NULL) else NULL
      plan_request <- if (repair) failed_plan$prompt else request
      if (repair) sources <- failed_plan$source_ids
      if (!isTRUE(continuation)) {
        archive_current()
        state$selected_sources <- if (is.null(sources)) character() else sources
        state$clarification_count <- 0L
      }
      if (isTRUE(show_user)) add_message("user", request)
      state$plan <- NULL
      state$plan_message_id <- NULL
      state$run <- NULL
      state$status <- "Planning analysis..."
      plan <- tryCatch(
        ask_geo(plan_request, agent = agent, sources = sources,
                context = context, history = history,
                require_code = isTRUE(require_code),
                inspect = if (isTRUE(input$allow_inspect)) TRUE else NULL),
        error = function(e) e)
      if (inherits(plan, "error")) {
        state$status <- "Planning failed"
        add_message("assistant", conditionMessage(plan))
        idle(immediate = FALSE)
        return(invisible(NULL))
      }
      state$plan <- plan
      if (identical(plan$status, "needs_input")) {
        if (state$clarification_count >= 6L ||
            (state$clarification_count > 0L &&
             !length(setdiff(plan$options, state$selected_sources)))) {
          state$plan <- NULL
          state$status <- "More detail needed"
          add_message("assistant", paste(
            "I still cannot form a runnable plan from the selected sources.",
            plan$question,
            "Please describe the missing detail in a new message, or choose different data in the Data panel."))
          idle(immediate = FALSE)
          return(invisible(NULL))
        }
        state$status <- "Choose data sources"
        state$plan_message_id <- add_message("assistant", plan$question)
      } else if (identical(plan$status, "answer")) {
        state$status <- "Answer ready"
        state$plan_message_id <- add_message("assistant", plan$answer)
      } else {
        state$status <- "Review sources and code"
        state$plan_message_id <- add_message("assistant", plan$summary)
      }
      idle(immediate = FALSE)
      invisible(plan)
    }

    scan_data()
    shiny::observeEvent(input$refresh, scan_data())

    shiny::observeEvent(input$chat_submit, {
      selected <- input$selected_sources
      if (!length(selected)) selected <- NULL
      request <- input$chat_submit$text
      submit_request(request, sources = selected)
    })

    shiny::observeEvent(input$choose_sources, {
      plan <- state$plan
      if (is.null(plan) || !identical(plan$status, "needs_input")) return()
      ids <- input$choice_sources
      added <- setdiff(ids, state$selected_sources)
      if (!length(added)) {
        state$status <- "Choose another source to continue"
        idle()
        return()
      }
      state$selected_sources <- unique(c(state$selected_sources, ids))
      state$clarification_count <- state$clarification_count + 1L
      submit_request(plan$prompt, sources = state$selected_sources,
                     show_user = FALSE, continuation = TRUE)
    })

    shiny::observeEvent(input$revise_failed, {
      plan <- state$plan
      answer <- state$run
      if (is.null(plan) || is.null(answer) ||
          !identical(answer$status, "error")) {
        idle()
        return()
      }
      submit_request(plan$prompt, sources = plan$source_ids,
                     show_user = FALSE, repair = TRUE)
    })

    shiny::observeEvent(input$to_code, {
      plan <- state$plan
      if (is.null(plan) || !identical(plan$status, "answer")) {
        idle()
        return()
      }
      submit_request(plan$prompt, show_user = FALSE, require_code = TRUE)
    })

    shiny::observeEvent(input$run, {
      plan <- state$plan
      if (is.null(plan) || !identical(plan$status, "ready")) return()
      state$status <- "Running reviewed code..."
      answer <- tryCatch(run_geo(plan, approved = TRUE), error = function(e) e)
      if (inherits(answer, "error")) {
        state$status <- "Run failed"
        state$run <- structure(list(status = "error", result = NULL,
                                    code = plan$code,
                                    error = conditionMessage(answer),
                                    output_dir = NULL), class = "geo_run")
        # The result panel below the code reports the error, so the outcome
        # stays in chronological order after the plan it belongs to.
        idle(immediate = TRUE)
        return()
      }
      state$run <- answer
      state$status <- if (identical(answer$status, "complete"))
        "Analysis complete" else "Analysis failed"
      idle(immediate = TRUE)
    })

    shiny::observeEvent(input$close, shiny::stopApp(state$run))

    output$project_root <- shiny::renderText({
      if (is.null(state$catalog)) "" else state$catalog$root
    })
    output$catalog_count <- shiny::renderText({
      if (is.null(state$catalog)) "No catalog" else
        paste(nrow(state$catalog$entries), "sources found")
    })
    output$catalog_table <- shiny::renderTable({
      if (is.null(state$catalog)) return(NULL)
      utils::head(state$catalog$entries[, c("id", "kind", "details"),
                                         drop = FALSE], 30L)
    }, striped = TRUE, rownames = FALSE)
    output$status <- shiny::renderText(state$status)

    output$history <- shiny::renderUI({
      if (!length(state$messages)) {
        return(shiny::tags$div(class = "gv-empty",
          shiny::tags$div(class = "gv-empty-mark", "G"),
          shiny::tags$h2("What would you like to explore?"),
          shiny::tags$p("Ask about data in this R project, or any R question.")
        ))
      }
      shiny::tagList(lapply(state$messages, function(message) {
        if (identical(message$role, "archive"))
          return(geo_archived_plan_ui(message))
        shiny::tags$div(
          class = paste("gv-message", paste0("gv-", message$role)),
          shiny::tags$span(class = "gv-message-avatar",
            if (identical(message$role, "user")) "You" else "G"),
          shiny::tags$div(class = "gv-message-body",
            shiny::tags$strong(if (identical(message$role, "user"))
              "You" else "Geoverbal"),
            shiny::tags$p(
              class = if (identical(message$role, "assistant"))
                "gv-typewriter" else NULL,
              `data-message-id` = as.character(message$id),
              message$text)
          )
        )
      }))
    })

    output$proposal <- shiny::renderUI({
      plan <- state$plan
      if (is.null(plan)) return(NULL)
      if (identical(plan$status, "answer")) {
        # Offer code only when the model judged the answer as something R
        # could run. Plain explanations and descriptions get no button.
        if (!isTRUE(plan$offer_code) && !length(plan$inspected)) return(NULL)
        return(shiny::tags$div(class = "gv-panel",
          `data-response-id` = as.character(state$plan_message_id),
          if (length(plan$inspected)) shiny::tags$p(
            class = "gv-hint",
            "Looked at (read-only): ", paste(plan$inspected, collapse = ", ")),
          if (isTRUE(plan$offer_code)) shiny::actionButton(
            "to_code", "Turn this into code", class = "btn-primary")
        ))
      }
      if (identical(plan$status, "needs_input")) {
        options <- plan$catalog$entries[
          match(setdiff(plan$options, state$selected_sources),
                plan$catalog$entries$id), , drop = FALSE]
        return(shiny::tags$div(class = "gv-panel",
          `data-response-id` = as.character(state$plan_message_id),
          shiny::tags$h4(class = "gv-proposal-typewriter", "Choose the data"),
          if (length(state$selected_sources)) shiny::tags$p(
            class = "gv-chosen-so-far",
            "Selected so far: ", paste(state$selected_sources, collapse = ", ")),
          if (nrow(options)) shiny::checkboxGroupInput(
            "choice_sources", NULL, choices = geo_source_labels(options)),
          if (nrow(options)) shiny::actionButton(
            "choose_sources", "Use selected sources", class = "btn-primary")
          else shiny::tags$p(
            "No matching catalog source was suggested. Reply in the chat with more detail, or choose sources in the Data panel.")
        ))
      }
      shiny::tags$div(class = "gv-panel",
        `data-response-id` = as.character(state$plan_message_id),
        shiny::tags$h4(class = "gv-proposal-typewriter", "Proposed analysis"),
        if (length(plan$inspected)) shiny::tags$p(
          class = "gv-hint",
          "Looked at (read-only): ", paste(plan$inspected, collapse = ", ")),
        shiny::tags$strong(class = "gv-proposal-typewriter", "Selected sources"),
        shiny::tags$ul(lapply(plan$source_ids, function(id)
          shiny::tags$li(class = "gv-proposal-typewriter", id))),
        if (length(plan$assumptions)) shiny::tags$div(
          shiny::tags$strong(class = "gv-proposal-typewriter", "Assumptions"),
          shiny::tags$ul(lapply(plan$assumptions, function(assumption)
            shiny::tags$li(class = "gv-proposal-typewriter", assumption)))),
        shiny::tags$strong(class = "gv-proposal-typewriter", "R code to run"),
        shiny::tags$pre(class = "gv-code gv-proposal-typewriter", plan$code)
      )
    })

    output$run_controls <- shiny::renderUI({
      plan <- state$plan
      if (is.null(plan) || !identical(plan$status, "ready") ||
          !is.null(state$run)) return(NULL)
      shiny::tags$div(class = "gv-run-controls",
        shiny::actionButton("run", "Run reviewed code", class = "btn-success"),
        shiny::tags$span("Runs with your local R permissions."))
    })

    output$result_panel <- shiny::renderUI({
      answer <- state$run
      if (is.null(answer)) return(NULL)
      value <- answer$result
      show_image <- !is.null(answer$plot_path) && file.exists(answer$plot_path)
      show_table <- is.data.frame(value)
      show_plot <- inherits(value, c("sf", "SpatRaster", "SpatVector", "ggplot"))
      show_value <- !is.null(value) && !show_table && !show_plot
      value_preview <- if (show_value) {
        if (is.atomic(value) && length(value) <= 20L) {
          paste(as.character(value), collapse = "\n")
        } else {
          paste(utils::capture.output(utils::str(value, max.level = 2L,
                                                  list.len = 20L, vec.len = 10L)),
                collapse = "\n")
        }
      } else NULL
      shiny::tags$div(class = "gv-panel gv-result",
        shiny::tags$h4(if (identical(answer$status, "complete"))
          "Result" else "Run error"),
        if (!is.null(answer$error)) shiny::tags$p(answer$error),
        if (!is.null(value)) shiny::tags$p(
          "Class: ", paste(class(value), collapse = "/")),
        if (show_table) shiny::tableOutput("result_table"),
        if (show_image) shiny::imageOutput("result_image"),
        if (show_plot && !show_image) shiny::plotOutput(
          "result_plot", height = "340px"),
        if (show_value) shiny::tags$pre(class = "gv-result-value", value_preview),
        if (identical(answer$status, "error")) shiny::tags$div(
          shiny::tags$details(
            shiny::tags$summary("Failed R code"),
            shiny::tags$pre(class = "gv-code", answer$code)
          ),
          shiny::actionButton("revise_failed", "Suggest corrected code",
                              class = "btn-primary")
        ),
        if (!is.null(answer$output_dir)) shiny::tags$p(
          "Files: ", shiny::tags$code(answer$output_dir))
      )
    })

    output$result_table <- shiny::renderTable({
      answer <- state$run
      if (is.null(answer) || !is.data.frame(answer$result)) return(NULL)
      value <- answer$result
      if (inherits(value, "sf")) value <- sf::st_drop_geometry(value)
      utils::head(value, 12L)
    }, rownames = FALSE)

    output$result_plot <- shiny::renderPlot({
      answer <- state$run
      if (is.null(answer) || is.null(answer$result)) return(NULL)
      geo_draw_result(answer$result)
    })

    output$result_image <- shiny::renderImage({
      answer <- state$run
      if (is.null(answer) || is.null(answer$plot_path) ||
          !file.exists(answer$plot_path)) return(NULL)
      list(src = answer$plot_path, contentType = "image/png",
           alt = "Analysis plot")
    }, deleteFile = FALSE)
  }
}
