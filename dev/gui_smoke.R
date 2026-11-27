library(geoverbal)

# Runs happen on a background worker, so wait for the pane's job to finish.
wait_idle <- function(state, session) {
  for (i in seq_len(1200)) {
    if (is.null(state$job)) return(invisible(TRUE))
    Sys.sleep(0.1)
    session$elapse(250)
  }
  stop("The background job did not finish.")
}

ui <- geoverbal:::geo_chat_ui()
stopifnot(inherits(ui, "shiny.tag.list"))

gui_root <- tempfile("geo-gui-")
dir.create(gui_root)
utils::write.csv(data.frame(value = c(1, 2, 3)),
                 file.path(gui_root, "measurements.csv"), row.names = FALSE)
gui_agent <- new_geo_agent(
  function(request) jsonlite::toJSON(list(
    status = "ready", source_ids = "file:measurements.csv",
    summary = "Summarize measurements", assumptions = character(),
    code = "result <- summary(geo_data[['file:measurements.csv']])"
  ), auto_unbox = TRUE),
  root = gui_root, envir = new.env(parent = emptyenv())
)

shiny::testServer(geoverbal:::geo_chat_server(gui_agent), {
  stopifnot(nrow(state$catalog$entries) == 1L,
            is.null(state$plan), is.null(state$run))
  session$setInputs(chat_submit = list(text = "Summarize measurements",
                                       request_id = 1))
  stopifnot(identical(state$plan$status, "ready"), is.null(state$run))
  session$setInputs(run = 1)
  wait_idle(state, session)
  stopifnot(identical(state$run$status, "complete"),
            !is.null(state$run$result),
            file.exists(file.path(state$run$output_dir, "manifest.json")))
  session$setInputs(chat_submit = list(text = "Do a second analysis",
                                       request_id = 2))
  archives <- Filter(function(x) identical(x$role, "archive"), state$messages)
  stopifnot(length(archives) == 1L,
            identical(archives[[1L]]$run$status, "complete"),
            identical(archives[[1L]]$plan$prompt, "Summarize measurements"),
            length(archives[[1L]]$run$result_class) > 0L,
            grepl("View earlier analysis and result",
                  htmltools::renderTags(geoverbal:::geo_archived_plan_ui(
                    archives[[1L]]))$html, fixed = TRUE))
})

multi_root <- tempfile("geo-gui-multi-")
dir.create(multi_root)
utils::write.csv(data.frame(value = 1), file.path(multi_root, "background.csv"),
                 row.names = FALSE)
utils::write.csv(data.frame(value = 2), file.path(multi_root, "roads.csv"),
                 row.names = FALSE)
multi_calls <- 0L
multi_agent <- new_geo_agent(function(request) {
  multi_calls <<- multi_calls + 1L
  selected <- if (grepl("USER-SELECTED SOURCE IDS:", request, fixed = TRUE))
    tail(strsplit(request, "USER-SELECTED SOURCE IDS:", fixed = TRUE)[[1L]],
         1L) else ""
  has_background <- grepl("file:background.csv", selected, fixed = TRUE)
  has_roads <- grepl("file:roads.csv", selected, fixed = TRUE)
  if (!has_background) return(jsonlite::toJSON(list(
    status = "needs_input", question = "Which background?",
    options = "file:background.csv"), auto_unbox = TRUE))
  if (!has_roads) return(jsonlite::toJSON(list(
    status = "needs_input", question = "Which roads?",
    options = "file:roads.csv"), auto_unbox = TRUE))
  jsonlite::toJSON(list(status = "ready",
    source_ids = c("file:background.csv", "file:roads.csv"),
    summary = "Use both layers", assumptions = character(),
    code = "result <- geo_data[['file:roads.csv']]"), auto_unbox = TRUE)
}, root = multi_root, envir = new.env(parent = emptyenv()))

shiny::testServer(geoverbal:::geo_chat_server(multi_agent), {
  session$setInputs(chat_submit = list(text = "Map roads over background",
                                       request_id = 1))
  stopifnot(identical(state$plan$status, "needs_input"))
  session$setInputs(choice_sources = "file:background.csv", choose_sources = 1)
  stopifnot(identical(state$plan$status, "needs_input"),
            identical(state$selected_sources, "file:background.csv"))
  previous_calls <- multi_calls
  session$setInputs(choose_sources = 2)
  stopifnot(identical(multi_calls, previous_calls))
  session$setInputs(choice_sources = "file:roads.csv", choose_sources = 3)
  stopifnot(identical(state$plan$status, "ready"),
            setequal(state$plan$source_ids,
                     c("file:background.csv", "file:roads.csv")))
})

choice_root <- tempfile("geo-gui-choices-")
dir.create(choice_root)
utils::write.csv(data.frame(rainfall = 1),
                 file.path(choice_root, "rainfall_a.csv"), row.names = FALSE)
utils::write.csv(data.frame(rainfall = 2),
                 file.path(choice_root, "rainfall_b.csv"), row.names = FALSE)
choice_agent <- new_geo_agent(
  function(request) {
    if (!grepl("USER-SELECTED SOURCE IDS:", request, fixed = TRUE)) {
      return(jsonlite::toJSON(list(
        status = "needs_input", question = "Which rainfall file?",
        options = c("file:rainfall_a.csv", "file:rainfall_b.csv")
      ), auto_unbox = TRUE))
    }
    jsonlite::toJSON(list(
      status = "ready", source_ids = "file:rainfall_a.csv",
      summary = "Use selected rainfall", assumptions = character(),
      code = "result <- geo_data[['file:rainfall_a.csv']]"
    ), auto_unbox = TRUE)
  }, root = choice_root, envir = new.env(parent = emptyenv())
)

shiny::testServer(geoverbal:::geo_chat_server(choice_agent), {
  session$setInputs(chat_submit = list(text = "Summarize rainfall",
                                       request_id = 1))
  stopifnot(identical(state$plan$status, "needs_input"),
            is.null(state$run))
  session$setInputs(choice_sources = "file:rainfall_a.csv",
                    choose_sources = 1)
  stopifnot(identical(state$plan$status, "ready"),
            identical(state$plan$source_ids, "file:rainfall_a.csv"),
            is.null(state$run))
})

repair_root <- tempfile("geo-gui-repair-")
dir.create(repair_root)
utils::write.csv(data.frame(value = 1:3),
                 file.path(repair_root, "measurements.csv"), row.names = FALSE)
repair_agent <- new_geo_agent(function(request) {
  if (grepl("PRIOR RUN DIAGNOSTICS", request, fixed = TRUE)) {
    stopifnot(grepl("simulated failure", request, fixed = TRUE),
              grepl("result <- stop", request, fixed = TRUE))
    code <- "result <- nrow(geo_data[['file:measurements.csv']])"
  } else {
    code <- "result <- stop('simulated failure')"
  }
  jsonlite::toJSON(list(
    status = "ready", source_ids = "file:measurements.csv",
    summary = "Count measurements", assumptions = character(), code = code
  ), auto_unbox = TRUE)
}, root = repair_root, envir = new.env(parent = emptyenv()))

shiny::testServer(geoverbal:::geo_chat_server(repair_agent), {
  session$setInputs(chat_submit = list(text = "Count measurements",
                                       request_id = 1))
  session$setInputs(run = 1)
  wait_idle(state, session)
  stopifnot(identical(state$run$status, "error"),
            grepl("line 1", state$run$error, fixed = TRUE))
  session$setInputs(chat_submit = list(text = "there is run error",
                                       request_id = 2))
  stopifnot(identical(state$plan$status, "ready"),
            identical(state$plan$prompt, "Count measurements"),
            grepl("nrow", state$plan$code, fixed = TRUE),
            is.null(state$run))
})

stopifnot(geoverbal:::geo_is_repair_request("there is run error"),
          geoverbal:::geo_is_repair_request("fix it"),
          !geoverbal:::geo_is_repair_request("What does this error mean?"),
          !geoverbal:::geo_is_repair_request("why did it fail"))

code_agent <- new_geo_agent(function(request) {
  if (grepl("wants runnable R code", request, fixed = TRUE)) {
    return(jsonlite::toJSON(list(
      status = "ready", source_ids = character(), summary = "Add numbers",
      assumptions = character(), code = "result <- 1 + 1"
    ), auto_unbox = TRUE))
  }
  jsonlite::toJSON(list(status = "answer", answer = "Use sum().",
                        offer_code = TRUE), auto_unbox = TRUE)
}, root = repair_root, envir = new.env(parent = emptyenv()))

shiny::testServer(geoverbal:::geo_chat_server(code_agent), {
  session$setInputs(chat_submit = list(text = "How do I add numbers?",
                                       request_id = 1))
  stopifnot(identical(state$plan$status, "answer"), is.null(state$run),
            isTRUE(state$plan$offer_code))
  replies <- Filter(function(m) identical(m$role, "assistant"), state$messages)
  stopifnot(any(vapply(replies, function(m)
    grepl("Use sum()", m$text, fixed = TRUE), logical(1))))
  session$setInputs(to_code = 1)
  stopifnot(identical(state$plan$status, "ready"),
            grepl("1 + 1", state$plan$code, fixed = TRUE))
})

# A result that holds a raster inside a list is drawn from its saved view,
# so archiving it cannot break the conversation.
raster_envir <- new.env(parent = emptyenv())
raster_envir$r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2,
                              ymin = 0, ymax = 2, crs = "EPSG:3857")
terra::values(raster_envir$r) <- 1:4
list_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "obj:r", summary = "list with a raster",
  assumptions = character(),
  code = "plot(1:3)\nresult <- list(raster = geo_data[['obj:r']], cells = 4)"
), auto_unbox = TRUE), root = tempfile("geo-gui-list-"), envir = raster_envir)
dir.create(list_agent$root)
shiny::testServer(geoverbal:::geo_chat_server(list_agent), {
  session$setInputs(chat_submit = list(text = "list raster", request_id = 1))
  session$setInputs(run = 1)
  wait_idle(state, session)
  stopifnot(identical(state$view$status, "complete"),
            any(grepl("SpatRaster", state$view$text, fixed = TRUE)),
            length(state$view$plots) == 1L)
  session$setInputs(chat_submit = list(text = "and again", request_id = 2))
  archives <- Filter(function(x) identical(x$role, "archive"), state$messages)
  html <- htmltools::renderTags(geoverbal:::geo_archived_plan_ui(archives[[1L]]))$html
  stopifnot(grepl("View earlier analysis and result", html, fixed = TRUE),
            grepl("plot-001.png", html, fixed = TRUE),
            grepl("SpatRaster", html, fixed = TRUE))
})

# Stopping a long run from the pane.
stop_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = character(), summary = "Sleep",
  assumptions = character(), code = "Sys.sleep(60)\nresult <- 1"
), auto_unbox = TRUE), root = repair_root, envir = new.env(parent = emptyenv()))
shiny::testServer(geoverbal:::geo_chat_server(stop_agent), {
  session$setInputs(chat_submit = list(text = "Take a long time", request_id = 1))
  session$setInputs(run = 1)
  Sys.sleep(1.5)
  session$elapse(250)
  stopifnot(!is.null(state$job))
  session$setInputs(stop = 1)
  wait_idle(state, session)
  stopifnot(identical(state$run$status, "error"), isTRUE(state$run$stopped),
            identical(state$view$status, "error"), is.null(state$job))
})

# The conversation is saved in the project and restored on the next open.
saved <- geoverbal:::geo_conversation_load(repair_root)
stopifnot(length(saved$messages) >= 2L,
          identical(saved$messages[[1L]]$role, "user"))
shiny::testServer(geoverbal:::geo_chat_server(stop_agent), {
  stopifnot(length(state$messages) == length(saved$messages))
  session$setInputs(new_chat = 1)
  stopifnot(length(state$messages) == 0L)
})
stopifnot(length(geoverbal:::geo_conversation_load(repair_root)$messages) == 0L)

geo_stop_workers()
cat("GUI smoke assertions passed\n")
