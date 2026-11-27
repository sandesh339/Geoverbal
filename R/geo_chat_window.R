#' Open the graphical geospatial chat pane
#'
#' Opens a local Shiny gadget in the RStudio Viewer pane. The pane shows discovered
#' data, questions about ambiguous sources, text answers, the complete proposed
#' R code, and the result. Generated code runs only after the Run button is
#' pressed. Model calls and code runs happen in background R processes, so the
#' pane stays responsive and a running request can be stopped.
#'
#' The conversation is saved under `.geoverbal-runs` in the project and
#' restored the next time the pane opens. Set
#' `options(geoverbal.save_chat = FALSE)` to turn that off.
#'
#' @param agent A `geo_agent`. `NULL` uses `geo_agent_llm()` when a request is
#'   submitted, which reads `getOption("geoverbal.provider")` and
#'   `getOption("geoverbal.model")`.
#' @param viewer A Shiny viewer function. Defaults to the RStudio Viewer pane.
#' @return Invisibly returns the last `geo_run`, or `NULL` if no code was run.
#' @export
geo_chat_window <- function(agent = NULL, viewer = NULL) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Install the `shiny` package for the graphical chat window.",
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
        shiny::tags$div(class = "gv-header-actions",
          shiny::actionButton("new_chat", "New chat", class = "gv-close"),
          shiny::actionButton("close", "Close", class = "gv-close")
        )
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
          shiny::tags$div(class = "gv-data-path", shiny::textOutput("model_label")),
          shiny::selectInput("selected_sources", "Use specific sources (optional)",
                             choices = character(), multiple = TRUE),
          shiny::tags$p(class = "gv-hint",
                        "Leave empty to let Geoverbal suggest data."),
          shiny::checkboxInput(
            "allow_inspect",
            "Let the assistant read a few rows, summary statistics, and result previews (sent to the model)",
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

# ---- Plain-data views -------------------------------------------------------
# The pane renders from these lists, never from live R objects. That keeps
# earlier results, restored conversations, and the current result identical,
# and nothing here can hold a stale pointer.

geo_plan_view <- function(plan) {
  list(prompt = plan$prompt, summary = plan$summary,
       source_ids = plan$source_ids, assumptions = plan$assumptions,
       code = plan$code, inspected = plan$inspected)
}

geo_run_view <- function(run, prompt = NULL) {
  list(status = run$status, stopped = isTRUE(run$stopped),
       error = if (is.null(run$error)) NULL else geo_strip_ansi(run$error),
       warnings = run$warnings, messages = run$messages,
       console = utils::head(run$console, 60L),
       plots = run$plots, widget = run$widget_path,
       text = run$text, table = run$table,
       result_class = run$result_class, result_path = run$result_path,
       result_type = run$result_type, output_dir = run$output_dir,
       elapsed = run$elapsed, code = run$code, prompt = prompt)
}

geo_error_view <- function(message, code = NULL) {
  list(status = "error", stopped = FALSE, error = message,
       warnings = character(), messages = character(), console = character(),
       plots = character(), widget = NULL, text = character(), table = NULL,
       result_class = character(), result_path = NULL, result_type = "",
       output_dir = NULL, elapsed = NA_real_, code = code, prompt = NULL)
}

# A compact summary of the conversation, sent to the model so follow-ups such
# as "explain that code" or "why did it fail" have something to refer to.
# Result values are included only when the user allowed that.
geo_history_text <- function(messages, plan = NULL, run = NULL,
                             include_values = FALSE, max_chars = 6000L) {
  lines <- character()
  chat <- Filter(function(m) m$role %in% c("user", "assistant"), messages)
  for (m in utils::tail(chat, 8L)) {
    prefix <- if (identical(m$role, "user")) "User: " else "Assistant: "
    lines <- c(lines, paste0(prefix, substr(m$text, 1L, 1500L)))
  }
  if (inherits(plan, "geo_plan")) {
    plan <- if (identical(plan$status, "ready")) geo_plan_view(plan) else NULL
  }
  if (is.null(plan)) {
    archives <- Filter(function(m) identical(m$role, "archive"), messages)
    if (length(archives)) {
      latest <- archives[[length(archives)]]
      plan <- latest$plan
      run <- latest$run
    }
  }
  if (!is.null(plan) && !is.null(plan$code)) {
    state_label <- if (is.null(run)) "not run yet" else run$status
    lines <- c(lines, "", paste0("Most recent proposed code (", state_label, "):"),
               plan$code)
    if (!is.null(run)) {
      if (!is.null(run$error)) {
        lines <- c(lines, paste("Run error:", run$error))
      } else if (length(run$result_class)) {
        lines <- c(lines, paste("Result class:",
                                paste(run$result_class, collapse = "/")))
      }
      if (length(run$warnings)) {
        lines <- c(lines, paste("Warnings:", paste(utils::head(run$warnings, 3L),
                                                   collapse = " | ")))
      }
      if (isTRUE(include_values) && identical(run$status, "complete")) {
        preview <- if (!is.null(run$table) && !is.null(run$table$head)) {
          c(paste0("(", run$table$nrow, " rows x ", run$table$ncol, " columns)"),
            utils::capture.output(print(run$table$head, row.names = FALSE)))
        } else run$text
        if (length(preview)) {
          lines <- c(lines, "Result preview:",
                     substr(paste(utils::head(preview, 20L), collapse = "\n"),
                            1L, 1500L))
        }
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

# ---- Saved conversations ----------------------------------------------------

geo_conversation_path <- function(root) {
  file.path(root, ".geoverbal-runs", "conversation.rds")
}

geo_conversation_save <- function(root, messages, last = NULL) {
  if (!isTRUE(getOption("geoverbal.save_chat", TRUE)) || is.null(root)) {
    return(invisible(FALSE))
  }
  tryCatch({
    path <- geo_conversation_path(root)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    messages <- utils::tail(messages, 200L)
    saveRDS(list(version = 1L, saved = Sys.time(), messages = messages,
                 last = last), path)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

geo_conversation_load <- function(root) {
  empty <- list(messages = list(), last = NULL)
  if (!isTRUE(getOption("geoverbal.save_chat", TRUE)) || is.null(root)) {
    return(empty)
  }
  path <- geo_conversation_path(root)
  if (!file.exists(path)) return(empty)
  saved <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(saved) || !identical(saved$version, 1L) ||
      !is.list(saved$messages)) return(empty)
  keep <- Filter(function(m) is.list(m) && is.character(m$role) &&
                   length(m$role) == 1L &&
                   m$role %in% c("user", "assistant", "archive"),
                 saved$messages)
  keep <- lapply(seq_along(keep), function(i) {
    m <- keep[[i]]
    m$id <- i
    m
  })
  list(messages = keep, last = if (is.list(saved$last)) saved$last else NULL)
}

# ---- Rendering --------------------------------------------------------------

# Model answers are Markdown. Raw HTML in them is neutralized: only a small
# set of formatting tags produced by the Markdown renderer is kept, without
# attributes.
geo_sanitize_html <- function(html) {
  allowed <- c("p", "br", "strong", "em", "code", "pre", "ul", "ol", "li",
               "blockquote", "h1", "h2", "h3", "h4", "h5", "h6", "hr",
               "table", "thead", "tbody", "tr", "th", "td", "del")
  pattern <- "<(/?)([A-Za-z][A-Za-z0-9]*)([^<>]*)>"
  found <- gregexpr(pattern, html, perl = TRUE)
  tags <- regmatches(html, found)[[1L]]
  if (!length(tags)) return(html)
  clean <- vapply(tags, function(tag) {
    parts <- regmatches(tag, regexec(pattern, tag, perl = TRUE))[[1L]]
    closing <- nzchar(parts[[2L]])
    name <- tolower(parts[[3L]])
    if (identical(name, "a")) return("")
    if (!name %in% allowed) {
      return(gsub(">", "&gt;", gsub("<", "&lt;", tag, fixed = TRUE), fixed = TRUE))
    }
    if (closing) return(paste0("</", name, ">"))
    if (identical(name, "code")) {
      language <- regmatches(parts[[4L]], regexec(
        "class=\"(language-[A-Za-z0-9]+)\"", parts[[4L]]))[[1L]]
      if (length(language) == 2L) {
        return(paste0("<code class=\"", language[[2L]], "\">"))
      }
    }
    paste0("<", name, ">")
  }, character(1L), USE.NAMES = FALSE)
  regmatches(html, found) <- list(clean)
  html
}

geo_markdown <- function(text) {
  text <- paste(as.character(text), collapse = "\n")
  escaped <- function() {
    plain <- gsub("&", "&amp;", text, fixed = TRUE)
    plain <- gsub("<", "&lt;", plain, fixed = TRUE)
    plain <- gsub(">", "&gt;", plain, fixed = TRUE)
    paste0("<p>", gsub("\n", "<br>", plain, fixed = TRUE), "</p>")
  }
  if (!requireNamespace("commonmark", quietly = TRUE)) return(escaped())
  tryCatch(
    geo_sanitize_html(commonmark::markdown_html(text, hardbreaks = TRUE,
                                                extensions = TRUE)),
    error = function(e) escaped())
}

# Serve a file from a run folder to the pane and return its URL.
geo_asset_url <- function(path, output_dir) {
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !nzchar(path) || !file.exists(path) || !is.character(output_dir) ||
      length(output_dir) != 1L || !dir.exists(output_dir)) return(NULL)
  dir <- normalizePath(output_dir, winslash = "/")
  file <- normalizePath(path, winslash = "/")
  if (!startsWith(tolower(file), paste0(tolower(dir), "/"))) return(NULL)
  if (is.null(.geo_state$assets)) .geo_state$assets <- list()
  prefix <- .geo_state$assets[[dir]]
  if (is.null(prefix)) {
    prefix <- paste0("gvrun", length(.geo_state$assets) + 1L, "x",
                     sample.int(99999L, 1L))
    shiny::addResourcePath(prefix, dir)
    .geo_state$assets[[dir]] <- prefix
  }
  parts <- strsplit(substring(file, nchar(dir) + 2L), "/", fixed = TRUE)[[1L]]
  paste0(prefix, "/", paste(vapply(parts, utils::URLencode, character(1L),
                                   reserved = TRUE), collapse = "/"))
}

geo_code_ui <- function(code) {
  shiny::tags$div(class = "gv-code-wrap",
    shiny::tags$div(class = "gv-code-tools",
      shiny::tags$button(type = "button", class = "gv-copy", "Copy"),
      shiny::tags$button(type = "button", class = "gv-open-code",
                         "Open in editor")),
    shiny::tags$pre(class = "gv-code", code))
}

geo_plan_ui <- function(plan) {
  shiny::tagList(
    if (length(plan$inspected)) shiny::tags$p(
      class = "gv-hint",
      "Looked at (read-only): ", paste(plan$inspected, collapse = ", ")),
    shiny::tags$strong("Selected sources"),
    if (length(plan$source_ids))
      shiny::tags$ul(lapply(plan$source_ids, shiny::tags$li)) else
        shiny::tags$p(class = "gv-hint", "None. This code needs no project data."),
    if (length(plan$assumptions)) shiny::tagList(
      shiny::tags$strong("Assumptions"),
      shiny::tags$ul(lapply(plan$assumptions, shiny::tags$li))),
    shiny::tags$strong("R code"),
    geo_code_ui(plan$code)
  )
}

geo_table_ui <- function(table) {
  if (!is.list(table) || !is.data.frame(table$head)) return(NULL)
  top <- table$head
  note <- paste0(
    if (isTRUE(table$nrow > nrow(top)))
      paste0("Showing ", nrow(top), " of ", format(table$nrow, big.mark = ","), " rows") else
        paste0(table$nrow, if (identical(as.integer(table$nrow), 1L)) " row" else " rows"),
    ", ", table$ncol, if (identical(as.integer(table$ncol), 1L)) " column" else " columns")
  if (!ncol(top)) return(shiny::tags$p(class = "gv-run-meta", note))
  shiny::tags$div(class = "gv-table-wrap",
    shiny::tags$table(class = "gv-table",
      shiny::tags$thead(shiny::tags$tr(lapply(names(top), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(top)), function(i) {
        cells <- vapply(top, function(column) as.character(column[[i]]),
                        character(1L))
        shiny::tags$tr(lapply(unname(cells), shiny::tags$td))
      }))),
    shiny::tags$p(class = "gv-run-meta", note))
}

geo_view_ui <- function(view, live = FALSE) {
  if (is.null(view)) return(NULL)
  complete <- identical(view$status, "complete")
  stopped <- isTRUE(view$stopped)
  plots <- Filter(Negate(is.null),
                  lapply(view$plots, geo_asset_url, output_dir = view$output_dir))
  widget <- if (!is.null(view$widget))
    geo_asset_url(view$widget, view$output_dir) else NULL
  missing_plots <- length(view$plots) - length(plots)
  meta <- c(
    if (length(view$result_class) && complete)
      paste("Class:", paste(view$result_class, collapse = "/")),
    if (is.numeric(view$elapsed) && length(view$elapsed) == 1L &&
        !is.na(view$elapsed)) paste0("Took ", format(view$elapsed, nsmall = 1), " s"))
  shiny::tags$div(
    class = if (live) "gv-panel gv-result" else "gv-archived-result",
    shiny::tags$h4(if (complete) "Result" else if (stopped) "Stopped" else "Run error"),
    if (!is.null(view$error)) shiny::tags$p(class = "gv-error-text", view$error),
    if (length(view$warnings)) shiny::tags$div(class = "gv-warnings",
      shiny::tags$strong(paste0("Warnings (", length(view$warnings), ")")),
      shiny::tags$ul(lapply(utils::head(view$warnings, 8L), shiny::tags$li))),
    lapply(plots, function(url) shiny::tags$div(class = "gv-plot",
      shiny::tags$img(src = url, alt = "Analysis plot",
                      title = "Click to enlarge"))),
    if (missing_plots > 0L) shiny::tags$p(class = "gv-run-meta",
      "The plot files for this run are no longer on disk."),
    if (!is.null(widget)) shiny::tags$iframe(
      class = "gv-widget", src = widget, title = "Interactive result"),
    geo_table_ui(view$table),
    if (length(view$text)) shiny::tags$pre(
      class = "gv-result-value", paste(view$text, collapse = "\n")),
    if (length(view$messages)) shiny::tags$details(
      shiny::tags$summary(paste0("Messages (", length(view$messages), ")")),
      shiny::tags$pre(class = "gv-result-value",
                      paste(utils::head(view$messages, 40L), collapse = "\n"))),
    if (length(view$console)) shiny::tags$details(
      shiny::tags$summary("Console output"),
      shiny::tags$pre(class = "gv-result-value",
                      paste(view$console, collapse = "\n"))),
    if (!complete && live && !stopped && !is.null(view$code)) shiny::actionButton(
      "revise_failed", "Suggest corrected code", class = "btn-primary"),
    if (length(meta)) shiny::tags$p(class = "gv-run-meta",
                                    paste(meta, collapse = " \u00b7 ")),
    if (!is.null(view$output_dir)) shiny::tags$p(class = "gv-run-meta",
      "Files: ", shiny::tags$code(view$output_dir))
  )
}

geo_archived_plan_ui <- function(message) {
  plan <- message$plan
  run <- message$run
  # Open by default so earlier analyses stay visible exactly as they were
  # when a new question is asked. The reader can still collapse them.
  shiny::tags$details(class = "gv-archive", open = NA,
    shiny::tags$summary(if (is.null(run))
      "View earlier proposed analysis" else
      if (identical(run$status, "complete"))
        "View earlier analysis and result" else "View earlier analysis and error"),
    shiny::tags$div(class = "gv-archive-content",
      geo_plan_ui(plan),
      geo_view_ui(run, live = FALSE)
    )
  )
}

geo_message_ui <- function(message) {
  if (identical(message$role, "archive")) return(geo_archived_plan_ui(message))
  user <- identical(message$role, "user")
  shiny::tags$div(
    class = paste("gv-message", paste0("gv-", message$role)),
    `data-message-id` = as.character(message$id),
    shiny::tags$span(class = "gv-message-avatar", if (user) "You" else "G"),
    shiny::tags$div(class = "gv-message-body",
      shiny::tags$strong(if (user) "You" else "Geoverbal"),
      if (user) shiny::tags$p(message$text) else
        shiny::tags$div(class = "gv-md", shiny::HTML(geo_markdown(message$text)))
    )
  )
}

# ---- Server -----------------------------------------------------------------

geo_chat_server <- function(agent = NULL) {
  function(input, output, session) {
    cache <- new.env(parent = emptyenv())
    state <- shiny::reactiveValues(
      catalog = NULL, plan = NULL, plan_message_id = NULL,
      run = NULL, view = NULL, messages = list(),
      selected_sources = character(), clarification_count = 0L,
      status = "Ready", job = NULL, last = NULL
    )

    # The page shows a working indicator between these two messages.
    busy <- function(label, stoppable = TRUE) {
      try(session$sendCustomMessage(
        "gv_busy", list(label = label, stoppable = isTRUE(stoppable))),
        silent = TRUE)
    }
    # Sent after the outputs of this flush, so the indicator goes away at the
    # same moment the reply or result appears.
    idle <- function() {
      send <- function() {
        try(session$sendCustomMessage("gv_idle", list(done = TRUE)),
            silent = TRUE)
      }
      if (inherits(try(session$onFlushed(send, once = TRUE), silent = TRUE),
                   "try-error")) send()
      invisible(NULL)
    }

    get_agent <- function() {
      if (!is.null(agent)) return(agent)
      if (is.null(cache$agent)) cache$agent <- geo_agent_llm()
      cache$agent
    }

    add_message <- function(role, text) {
      id <- length(state$messages) + 1L
      state$messages <- append(state$messages,
                               list(list(id = id, role = role,
                                         text = paste(as.character(text),
                                                      collapse = "\n"))))
      invisible(id)
    }

    # The reviewed plan and its result, as one entry for the scrollback.
    current_record <- function() {
      plan <- state$plan
      if (is.null(plan) || !identical(plan$status, "ready")) return(NULL)
      list(role = "archive", plan = geo_plan_view(plan), run = state$view)
    }

    archive_current <- function() {
      record <- current_record()
      if (is.null(record)) return(invisible(NULL))
      record$id <- length(state$messages) + 1L
      state$messages <- append(state$messages, list(record))
      invisible(record$id)
    }

    save_conversation <- function() {
      if (is.null(state$catalog)) return(invisible(NULL))
      messages <- state$messages
      record <- current_record()
      if (!is.null(record)) {
        record$id <- length(messages) + 1L
        messages <- c(messages, list(record))
      }
      geo_conversation_save(state$catalog$root, messages, state$last)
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

    finish_plan <- function(plan) {
      if (inherits(plan, "condition")) {
        state$status <- "Planning failed"
        add_message("assistant", geo_error_text(plan))
      } else if (!inherits(plan, "geo_plan")) {
        state$status <- "Planning failed"
        add_message("assistant", "The planner returned nothing usable.")
      } else {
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
          } else {
            state$status <- if (length(plan$options)) "Choose data sources" else
              "Waiting for your reply"
            state$plan_message_id <- add_message("assistant", plan$question)
          }
        } else if (identical(plan$status, "answer")) {
          state$status <- "Answer ready"
          state$plan_message_id <- add_message("assistant", plan$answer)
        } else {
          state$status <- "Review sources and code"
          state$plan_message_id <- add_message("assistant", plan$summary)
        }
      }
      idle()
      save_conversation()
      invisible(NULL)
    }

    finish_run <- function(job, outcome) {
      run <- geo_run_finish(job, outcome)
      state$run <- run
      state$view <- geo_run_view(run, prompt = job$plan$prompt)
      if (identical(run$status, "complete") && !is.null(run$result_path)) {
        state$last <- state$view[c("result_path", "result_type",
                                   "result_class", "table")]
      }
      state$status <- if (identical(run$status, "complete"))
        "Analysis complete" else if (isTRUE(run$stopped)) "Stopped" else
          "Analysis failed"
      idle()
      save_conversation()
      invisible(NULL)
    }

    # Model calls and code runs are background jobs. This checks the active
    # one and finishes it when its result has arrived.
    poll_job <- function() {
      current <- state$job
      if (is.null(current)) return(invisible(NULL))
      if (identical(current$type, "ask")) {
        out <- geo_ask_poll(current$job)
        if (is.null(out)) return(invisible(NULL))
        state$job <- NULL
        finish_plan(out)
      } else {
        out <- geo_run_poll(current$job)
        if (is.null(out)) return(invisible(NULL))
        state$job <- NULL
        finish_run(current$job, out)
      }
      invisible(NULL)
    }

    shiny::observe({
      if (is.null(state$job)) return()
      shiny::invalidateLater(200, session)
      shiny::isolate(poll_job())
    })

    submit_request <- function(request, sources = NULL, show_user = TRUE,
                               repair = FALSE, continuation = FALSE,
                               require_code = FALSE) {
      request <- trimws(request)
      if (!is.null(state$job)) return(invisible(NULL))
      if (!nzchar(request)) {
        state$status <- "Enter a request first"
        idle()
        return(invisible(NULL))
      }
      failed_plan <- state$plan
      failed_view <- state$view
      history <- geo_history_text(state$messages, failed_plan, failed_view,
                                  include_values = isTRUE(input$allow_inspect))
      can_repair <- !is.null(failed_plan) &&
        identical(failed_plan$status, "ready") && !is.null(failed_view) &&
        identical(failed_view$status, "error") &&
        (is.null(sources) || setequal(sources, failed_plan$source_ids))
      repair <- can_repair &&
        (isTRUE(repair) || geo_is_repair_request(request))
      context <- if (repair) geo_failed_run_context(
        failed_plan, failed_view, if (isTRUE(show_user)) request else NULL) else NULL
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
      state$view <- NULL
      state$status <- "Thinking..."
      job <- tryCatch(
        geo_ask_start(plan_request, agent = get_agent(), sources = sources,
                      context = context, history = history,
                      require_code = isTRUE(require_code),
                      inspect = if (isTRUE(input$allow_inspect)) TRUE else NULL,
                      previous = state$last, background = TRUE),
        error = function(e) e)
      if (inherits(job, "error")) {
        finish_plan(job)
        return(invisible(NULL))
      }
      state$job <- list(type = "ask", job = job)
      busy("Thinking\u2026")
      poll_job()
      invisible(NULL)
    }

    scan_data()
    shiny::isolate({
      if (!is.null(state$catalog)) {
        saved <- geo_conversation_load(state$catalog$root)
        state$messages <- saved$messages
        state$last <- saved$last
        if (length(saved$messages)) state$status <- "Earlier conversation restored"
      }
    })
    # Load heavy packages in the background so the first run is fast.
    geo_worker_warm("run")
    if (is.null(agent) || is.list(agent$background)) geo_worker_warm("model")

    shiny::observeEvent(input$refresh, scan_data())

    shiny::observeEvent(input$chat_submit, {
      selected <- input$selected_sources
      if (!length(selected)) selected <- NULL
      request <- input$chat_submit$text
      submit_request(request, sources = selected)
    })

    shiny::observeEvent(input$choose_sources, {
      plan <- state$plan
      if (!is.null(state$job)) return()
      if (is.null(plan) || !identical(plan$status, "needs_input")) {
        idle()
        return()
      }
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
      view <- state$view
      if (!is.null(state$job)) return()
      if (is.null(plan) || is.null(view) ||
          !identical(view$status, "error")) {
        idle()
        return()
      }
      submit_request(plan$prompt, sources = plan$source_ids,
                     show_user = FALSE, repair = TRUE)
    })

    shiny::observeEvent(input$to_code, {
      plan <- state$plan
      if (!is.null(state$job)) return()
      if (is.null(plan) || !identical(plan$status, "answer")) {
        idle()
        return()
      }
      submit_request(plan$prompt, show_user = FALSE, require_code = TRUE)
    })

    shiny::observeEvent(input$run, {
      plan <- state$plan
      if (!is.null(state$job)) return()
      if (is.null(plan) || !identical(plan$status, "ready")) {
        idle()
        return()
      }
      state$status <- "Running reviewed code..."
      job <- tryCatch(geo_run_start(plan, approved = TRUE), error = function(e) e)
      if (inherits(job, "error")) {
        # The result panel below the code reports the error, so the outcome
        # stays in chronological order after the plan it belongs to.
        state$view <- geo_error_view(geo_error_text(job), code = plan$code)
        state$status <- "Run failed"
        idle()
        save_conversation()
        return()
      }
      state$job <- list(type = "run", job = job)
      busy("Running code\u2026")
      poll_job()
    })

    shiny::observeEvent(input$stop, {
      current <- state$job
      if (is.null(current)) {
        idle()
        return()
      }
      if (identical(current$type, "ask")) {
        geo_ask_cancel(current$job)
        state$job <- NULL
        state$status <- "Stopped"
        add_message("assistant", "Stopped.")
        idle()
        save_conversation()
        if (is.list(current$job$agent$background)) geo_worker_warm("model")
      } else {
        geo_run_cancel(current$job)
        state$status <- "Stopping..."
        busy("Stopping\u2026", stoppable = FALSE)
        poll_job()
      }
    })

    shiny::observeEvent(input$new_chat, {
      if (!is.null(state$job)) return()
      state$messages <- list()
      state$plan <- NULL
      state$plan_message_id <- NULL
      state$run <- NULL
      state$view <- NULL
      state$last <- NULL
      state$selected_sources <- character()
      state$clarification_count <- 0L
      state$status <- "New chat"
      if (!is.null(state$catalog)) {
        geo_conversation_save(state$catalog$root, list(), NULL)
      }
      try(session$sendCustomMessage("gv_reset", list()), silent = TRUE)
    })

    shiny::observeEvent(input$open_code, {
      code <- input$open_code$code
      if (!is.character(code) || length(code) != 1L || !nzchar(code)) return()
      opened <- requireNamespace("rstudioapi", quietly = TRUE) &&
        rstudioapi::isAvailable() && rstudioapi::hasFun("documentNew") &&
        !inherits(try(rstudioapi::documentNew(text = code, type = "r"),
                      silent = TRUE), "try-error")
      state$status <- if (opened) "Code opened in a new editor tab" else
        "Could not open the editor. Use Copy instead."
    })

    shiny::observeEvent(input$close, {
      current <- state$job
      if (!is.null(current)) {
        if (identical(current$type, "ask")) geo_ask_cancel(current$job) else
          geo_run_cancel(current$job)
      }
      shiny::stopApp(state$run)
    })

    output$project_root <- shiny::renderText({
      if (is.null(state$catalog)) "" else state$catalog$root
    })
    output$model_label <- shiny::renderText({
      if (!is.null(agent)) {
        if (is.null(agent$provider)) return("Model: custom planner")
        return(paste0("Model: ", agent$provider,
                      if (!is.null(agent$model)) paste0(" / ", agent$model) else " (default)"))
      }
      model <- getOption("geoverbal.model")
      paste0("Model: ", getOption("geoverbal.provider", "openai"),
             if (!is.null(model)) paste0(" / ", model) else " (default)")
    })
    output$catalog_count <- shiny::renderText({
      if (is.null(state$catalog)) "No catalog" else
        paste(nrow(state$catalog$entries), "sources found")
    })
    output$catalog_table <- shiny::renderTable({
      if (is.null(state$catalog)) return(NULL)
      utils::head(state$catalog$entries[, c("id", "kind", "details"),
                                         drop = FALSE], 40L)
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
        # One item that cannot be drawn must not take the conversation down.
        tryCatch(geo_message_ui(message), error = function(e)
          shiny::tags$p(class = "gv-run-meta",
                        "An earlier item could not be displayed."))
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
        # A question with no data to pick is answered in the message box.
        if (!nrow(options)) return(NULL)
        return(shiny::tags$div(class = "gv-panel",
          shiny::tags$h4("Choose the data"),
          if (length(state$selected_sources)) shiny::tags$p(
            class = "gv-chosen-so-far",
            "Selected so far: ", paste(state$selected_sources, collapse = ", ")),
          shiny::checkboxGroupInput(
            "choice_sources", NULL, choices = geo_source_labels(options)),
          shiny::actionButton(
            "choose_sources", "Use selected sources", class = "btn-primary")
        ))
      }
      shiny::tags$div(class = "gv-panel",
        shiny::tags$h4("Proposed analysis"),
        geo_plan_ui(geo_plan_view(plan))
      )
    })

    output$run_controls <- shiny::renderUI({
      plan <- state$plan
      if (is.null(plan) || !identical(plan$status, "ready") ||
          !is.null(state$view) || !is.null(state$job)) return(NULL)
      shiny::tags$div(class = "gv-run-controls",
        shiny::actionButton("run", "Run reviewed code", class = "btn-success"),
        shiny::tags$span(class = "gv-run-note",
                         "Runs with your local R permissions."))
    })

    output$result_panel <- shiny::renderUI({
      view <- state$view
      if (is.null(view)) return(NULL)
      tryCatch(geo_view_ui(view, live = TRUE), error = function(e)
        shiny::tags$div(class = "gv-panel gv-result",
          shiny::tags$h4("Result"),
          shiny::tags$p("The result could not be displayed: ",
                        conditionMessage(e)),
          if (!is.null(view$output_dir)) shiny::tags$p(
            "Files: ", shiny::tags$code(view$output_dir))))
    })
  }
}
