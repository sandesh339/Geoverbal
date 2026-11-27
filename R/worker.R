# Background R workers.
#
# The "run" worker executes approved code. It stays alive between runs, so
# heavy packages such as terra load once instead of on every run. The "model"
# worker makes model calls, so the chat pane stays responsive while it waits.
.geo_state <- new.env(parent = emptyenv())

geo_secret_names <- c(
  "OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GOOGLE_API_KEY", "GEMINI_API_KEY",
  "MISTRAL_API_KEY", "GROQ_API_KEY", "OPENROUTER_API_KEY", "DEEPSEEK_API_KEY"
)

geo_strip_ansi <- function(x) gsub("\033\\[[0-9;]*[A-Za-z]", "", x)

# Turn an error from a worker or a model provider into text a person can act on.
geo_error_text <- function(e) {
  msg <- if (inherits(e, "callr_error") && !is.null(e$parent)) {
    conditionMessage(e$parent)
  } else if (inherits(e, "condition")) {
    conditionMessage(e)
  } else {
    as.character(e)
  }
  msg <- trimws(geo_strip_ansi(paste(msg, collapse = "\n")))
  # Already explained once; do not wrap it again.
  if (grepl("\n\nDetails: ", msg, fixed = TRUE)) return(msg)
  short <- substr(gsub("[[:space:]]+", " ", msg), 1L, 300L)
  if (grepl("\\b401\\b|unauthorized|api key (has )?expired|invalid api key|incorrect api key|expired_secret_key",
            msg, ignore.case = TRUE)) {
    return(paste0(
      "The model provider rejected the API key (it is expired or invalid). ",
      "Put a working key in the project's .Renviron file, restart R, and try again.",
      "\n\nDetails: ", short))
  }
  if (grepl("\\b429\\b|rate limit|quota", msg, ignore.case = TRUE)) {
    return(paste0(
      "The model provider refused the request because of a rate limit or quota. ",
      "Wait a moment, or check the plan and billing for your key.",
      "\n\nDetails: ", short))
  }
  if (grepl("could not resolve host|failed to connect|connection (was )?(refused|reset)|timeout was reached|network is unreachable",
            msg, ignore.case = TRUE)) {
    return(paste0(
      "Could not reach the model provider. Check the internet connection and try again.",
      "\n\nDetails: ", short))
  }
  msg
}

geo_worker_alive <- function(w) {
  !is.null(w) && isTRUE(tryCatch(w$is_alive(), error = function(e) FALSE))
}

geo_worker_new <- function(kind) {
  if (!requireNamespace("callr", quietly = TRUE)) {
    stop("Install the `callr` package to run generated R code.", call. = FALSE)
  }
  session <- callr::r_session$new(
    options = callr::r_session_options(libpath = .libPaths()),
    wait = TRUE, wait_timeout = 60000)
  if (identical(kind, "run")) {
    # Analysis code has no use for model keys. The child reads .Renviron on
    # startup, so the keys are removed after it has started.
    tryCatch(session$run(function(keys) Sys.unsetenv(keys),
                         list(geo_secret_names)),
             error = function(e) NULL)
  }
  session
}

geo_worker_get <- function(kind = "run") {
  w <- .geo_state[[kind]]
  if (!geo_worker_alive(w) || identical(w$get_state(), "finished")) {
    if (!is.null(w)) try(w$close(), silent = TRUE)
    w <- geo_worker_new(kind)
    .geo_state[[kind]] <- w
    .geo_state[[paste0(kind, "_task")]] <- NULL
    .geo_state[[paste0(kind, "_warm")]] <- FALSE
  }
  w
}

geo_worker_kill <- function(kind = "run") {
  w <- .geo_state[[kind]]
  if (!is.null(w)) {
    try(w$kill(), silent = TRUE)
    try(w$close(), silent = TRUE)
  }
  .geo_state[[kind]] <- NULL
  .geo_state[[paste0(kind, "_task")]] <- NULL
  .geo_state[[paste0(kind, "_warm")]] <- FALSE
  invisible(NULL)
}

# Start loading heavy packages in the background. Returns at once.
geo_worker_warm <- function(kind = "run") {
  tryCatch({
    w <- geo_worker_get(kind)
    if (identical(w$get_state(), "idle") &&
        !isTRUE(.geo_state[[paste0(kind, "_warm")]])) {
      packages <- if (identical(kind, "run")) c("terra", "sf") else "ellmer"
      w$call(function(packages) {
        for (p in packages) try(loadNamespace(p), silent = TRUE)
        TRUE
      }, list(packages))
      .geo_state[[paste0(kind, "_task")]] <- "warm"
    }
  }, error = function(e) NULL)
  invisible(NULL)
}

# TRUE when the worker is idle and can take a new call. A worker that is
# still warming up reports FALSE until it has finished.
geo_worker_ready <- function(kind = "run") {
  w <- geo_worker_get(kind)
  task_key <- paste0(kind, "_task")
  state <- w$get_state()
  if (identical(state, "idle")) return(TRUE)
  if (identical(state, "busy")) {
    if (identical(.geo_state[[task_key]], "warm")) {
      if (identical(w$poll_process(0), "ready")) {
        try(w$read(), silent = TRUE)
        .geo_state[[task_key]] <- NULL
        .geo_state[[paste0(kind, "_warm")]] <- TRUE
        return(TRUE)
      }
      return(FALSE)
    }
    # A call nobody is waiting for any more. Start clean.
    geo_worker_kill(kind)
    geo_worker_get(kind)
    return(TRUE)
  }
  FALSE
}

#' Stop the background R workers
#'
#' Geoverbal keeps one R process warm for running approved code and one for
#' model calls. This closes both. They start again when next needed.
#'
#' @return Invisibly `NULL`.
#' @export
geo_stop_workers <- function() {
  geo_worker_kill("run")
  geo_worker_kill("model")
  invisible(NULL)
}

# Terra objects hold external pointers that do not survive saveRDS(). Pack
# them, including inside plain lists, before saving and unpack after loading.
geo_pack <- function(x, depth = 0L) {
  if (inherits(x, c("SpatRaster", "SpatVector", "SpatRasterCollection",
                    "SpatRasterDataset"))) {
    return(terra::wrap(x))
  }
  if (is.list(x) && !is.object(x) && depth < 6L) {
    x[] <- lapply(x, geo_pack, depth = depth + 1L)
  }
  x
}

geo_unpack <- function(x, depth = 0L) {
  if (inherits(x, c("PackedSpatRaster", "PackedSpatVector",
                    "PackedSpatRasterDC"))) {
    return(terra::unwrap(x))
  }
  if (is.list(x) && !is.object(x) && depth < 6L) {
    x[] <- lapply(x, geo_unpack, depth = depth + 1L)
  }
  x
}

# Runs inside the worker. It must be self-contained: it may only use base R
# and `pkg::` calls, never functions from this package.
geo_child_run <- function(code, specs, attempt_dir, root,
                          plot_size = c(1350, 975, 150)) {
  started <- Sys.time()
  old_wd <- getwd()
  old_search <- search()
  old_options <- options()
  old_globals <- ls(globalenv(), all.names = TRUE)

  pack <- function(x, depth = 0L) {
    if (inherits(x, c("SpatRaster", "SpatVector", "SpatRasterCollection",
                      "SpatRasterDataset"))) return(terra::wrap(x))
    if (is.list(x) && !is.object(x) && depth < 6L) {
      x[] <- lapply(x, pack, depth = depth + 1L)
    }
    x
  }
  unpack <- function(x, depth = 0L) {
    if (inherits(x, c("PackedSpatRaster", "PackedSpatVector",
                      "PackedSpatRasterDC"))) return(terra::unwrap(x))
    if (is.list(x) && !is.object(x) && depth < 6L) {
      x[] <- lapply(x, unpack, depth = depth + 1L)
    }
    x
  }

  drawn <- FALSE
  mark_drawn <- function(...) drawn <<- TRUE
  setHook("before.plot.new", mark_drawn, "replace")
  setHook("before.grid.newpage", mark_drawn, "replace")

  on.exit({
    try(grDevices::graphics.off(), silent = TRUE)
    setHook("before.plot.new", NULL, "replace")
    setHook("before.grid.newpage", NULL, "replace")
    try(setwd(old_wd), silent = TRUE)
    for (name in setdiff(search(), old_search)) {
      try(detach(name, character.only = TRUE, force = TRUE), silent = TRUE)
    }
    try(options(old_options), silent = TRUE)
    leftovers <- setdiff(ls(globalenv(), all.names = TRUE), old_globals)
    if (length(leftovers)) rm(list = leftovers, envir = globalenv())
    gc(verbose = FALSE)
  }, add = TRUE)

  geo_data <- list()
  for (id in names(specs)) {
    spec <- specs[[id]]
    ext <- spec$extension
    geo_data[[id]] <- if (ext %in% c("tif", "tiff", "vrt", "nc")) {
      terra::rast(spec$path)
    } else if (ext %in% c("gpkg", "shp", "geojson")) {
      sf::st_read(spec$path, quiet = TRUE)
    } else if (ext == "csv") {
      utils::read.csv(spec$path, check.names = FALSE)
    } else if (ext == "tsv") {
      utils::read.delim(spec$path, check.names = FALSE)
    } else {
      unpack(readRDS(spec$path))
    }
  }

  env <- new.env(parent = globalenv())
  env$geo_data <- geo_data
  if (dir.exists(root)) setwd(root)

  grDevices::png(file.path(attempt_dir, "plot-%03d.png"),
                 width = plot_size[[1L]], height = plot_size[[2L]],
                 res = plot_size[[3L]])

  warnings <- character()
  messages <- character()
  value <- NULL
  failure <- NULL
  console <- utils::capture.output({
    failure <- tryCatch({
      expressions <- parse(text = code, keep.source = TRUE)
      references <- attr(expressions, "srcref")
      for (index in seq_along(expressions)) {
        withCallingHandlers(
          tryCatch(eval(expressions[[index]], envir = env), error = function(e) {
            line <- if (length(references) >= index)
              as.integer(references[[index]][[1L]]) else NA_integer_
            location <- if (is.na(line)) paste("expression", index) else
              paste("line", line)
            stop("Generated R code failed at ", location, ": ",
                 conditionMessage(e), call. = FALSE)
          }),
          warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            invokeRestart("muffleWarning")
          },
          message = function(m) {
            messages <<- c(messages, sub("\n$", "", conditionMessage(m)))
            invokeRestart("muffleMessage")
          }
        )
      }
      if (!exists("result", envir = env, inherits = FALSE)) {
        stop("Generated code must assign its final answer to `result`.",
             call. = FALSE)
      }
      value <- get("result", envir = env, inherits = FALSE)
      if (inherits(value, c("ggplot", "tmap", "trellis"))) print(value)
      # Show spatial results even when the code drew nothing itself.
      if (!drawn) try({
        if (inherits(value, "SpatRaster") && terra::hasValues(value)) {
          terra::plot(value)
        } else if (inherits(value, "SpatVector")) {
          terra::plot(value)
        } else if (inherits(value, "sf")) {
          plot(sf::st_geometry(value))
        } else if (inherits(value, "sfc")) {
          plot(value)
        }
      }, silent = TRUE)
      NULL
    }, error = function(e) conditionMessage(e))
  })

  try(grDevices::graphics.off(), silent = TRUE)
  plots <- list.files(attempt_dir, pattern = "^plot-[0-9]+\\.png$",
                      full.names = TRUE)
  if (!drawn) {
    unlink(plots)
    plots <- character()
  }
  warnings <- unique(warnings)
  elapsed <- function() round(as.numeric(difftime(Sys.time(), started,
                                                   units = "secs")), 2)
  if (!is.null(failure)) {
    return(list(ok = FALSE, error = failure, console = console,
                warnings = warnings, messages = messages, plots = plots,
                widget = "", result_path = "", result_type = "",
                result_class = character(), text = character(),
                table = NULL, elapsed = elapsed()))
  }

  result_class <- class(value)
  widget <- ""
  if (inherits(value, "htmlwidget") &&
      requireNamespace("htmlwidgets", quietly = TRUE)) {
    target <- file.path(attempt_dir, "widget.html")
    saved <- tryCatch({
      htmlwidgets::saveWidget(value, target, selfcontained = FALSE,
                              libdir = "widget_files")
      TRUE
    }, error = function(e) FALSE)
    if (saved && file.exists(target)) widget <- target
  }

  # A short text or table preview, made here where the object is native.
  options(max.print = 1500L, width = 100L)
  text <- character()
  table <- NULL
  frame <- NULL
  if (inherits(value, "sf")) {
    frame <- sf::st_drop_geometry(value)
  } else if (inherits(value, "SpatVector")) {
    frame <- terra::as.data.frame(value)
  } else if (is.data.frame(value)) {
    frame <- as.data.frame(value)
  }
  if (!is.null(frame)) {
    top <- utils::head(frame, 12L)
    shown <- as.data.frame(lapply(top, function(column) {
      if (is.numeric(column)) format(column, digits = 5, trim = TRUE) else
        as.character(column)
    }), stringsAsFactors = FALSE, check.names = FALSE)
    names(shown) <- names(top)
    table <- list(head = shown, nrow = nrow(frame), ncol = ncol(frame))
  } else if (!is.null(value) && !nzchar(widget) &&
             !inherits(value, c("ggplot", "tmap", "trellis", "SpatRaster"))) {
    text <- tryCatch(utils::capture.output(print(value)),
                     error = function(e) utils::capture.output(utils::str(value, max.level = 2)))
    if (length(text) > 80L) {
      text <- c(text[seq_len(80L)],
                paste0("... (", length(text) - 80L, " more lines)"))
    }
  } else if (inherits(value, "SpatRaster")) {
    text <- tryCatch(utils::capture.output(print(value)),
                     error = function(e) character())
  }

  result_type <- "rds"
  result_path <- file.path(attempt_dir, "result.rds")
  written <- FALSE
  if (inherits(value, "SpatRaster") && terra::hasValues(value)) {
    path <- file.path(attempt_dir, "result.tif")
    written <- tryCatch({
      terra::writeRaster(value, path, overwrite = TRUE)
      TRUE
    }, error = function(e) FALSE)
    if (written) { result_type <- "raster"; result_path <- path }
  } else if (inherits(value, "SpatVector")) {
    path <- file.path(attempt_dir, "result.gpkg")
    written <- tryCatch({
      terra::writeVector(value, path, overwrite = TRUE)
      TRUE
    }, error = function(e) FALSE)
    if (written) { result_type <- "vector"; result_path <- path }
  }
  if (!written) {
    saved <- tryCatch({
      saveRDS(pack(value), result_path)
      TRUE
    }, error = function(e) FALSE)
    if (!saved) {
      # Some objects cannot be saved. Keep the preview and say so.
      result_path <- ""
      result_type <- ""
      warnings <- c(warnings, "The result object could not be saved to disk.")
    }
  }

  list(ok = TRUE, error = NULL, console = console, warnings = warnings,
       messages = messages, plots = plots, widget = widget,
       result_path = result_path, result_type = result_type,
       result_class = result_class, text = text, table = table,
       elapsed = elapsed())
}
