#' Run a reviewed geospatial plan
#'
#' Generated R code runs in a separate R process. That process has the user's
#' normal filesystem permissions; it is not a security sandbox. Review the
#' displayed code and data sources before setting `approved = TRUE`.
#'
#' By default the code runs on a background R worker that stays alive between
#' runs, so packages such as terra load once. Each run still gets a clean
#' environment: objects, attached packages, options, and the working directory
#' are reset afterwards. Use `worker = "fresh"` to start a new R process for
#' this run instead.
#'
#' @param plan A ready `geo_plan` returned by `ask_geo()`.
#' @param approved Explicit approval to run the displayed code.
#' @param retries Maximum number of automatic model revisions after an R error.
#'   The default is zero so revised code is never executed without a fresh
#'   review. Set above zero only if you authorize automatic revisions.
#' @param output_dir Folder for code, plots, and result files. Defaults to a
#'   timestamped folder under `.geoverbal-runs` in the project.
#' @param timeout Maximum seconds for each R execution attempt.
#' @param worker `"warm"` reuses the background worker; `"fresh"` starts a new
#'   R process for this run.
#' @return A `geo_run` object with the result, files, warnings, and any error.
#' @export
run_geo <- function(plan, approved = FALSE, retries = 0L,
                    output_dir = NULL, timeout = 120,
                    worker = c("warm", "fresh")) {
  worker <- match.arg(worker)
  if (length(retries) != 1L || is.na(retries) || retries < 0 || retries > 3) {
    stop("`retries` must be between 0 and 3.", call. = FALSE)
  }
  job <- geo_run_start(plan, approved = approved, output_dir = output_dir,
                       timeout = timeout, worker = worker)
  attempts <- list()
  active_plan <- plan
  repeat {
    outcome <- geo_run_wait(job)
    attempt <- length(attempts) + 1L
    attempts[[attempt]] <- list(code = active_plan$code,
                                error = outcome$error,
                                directory = job$attempt_dir)
    if (isTRUE(outcome$ok) || attempt > retries || isTRUE(outcome$stopped)) break
    revision_request <- paste(
      "The approved R analysis failed. Return a corrected JSON proposal",
      "with the SAME source_ids. Preserve the user's request and assumptions.",
      "Do not select new files.\nOriginal request:", plan$prompt,
      "\nSource IDs:", paste(plan$source_ids, collapse = ", "),
      "\nFailed code:\n", active_plan$code,
      "\nR error:\n", outcome$error,
      sep = "\n"
    )
    revised_data <- tryCatch(
      geo_parse_model_reply(plan$agent$planner(revision_request), plan$catalog,
                            preferred_sources = plan$source_ids),
      error = function(e) NULL
    )
    if (is.null(revised_data) || !identical(revised_data$status, "ready")) break
    revised_plan <- tryCatch(
      geo_make_plan(revised_data, plan$prompt, plan$catalog, plan$agent,
                    user_sources = plan$source_ids),
      error = function(e) NULL
    )
    if (is.null(revised_plan) ||
        identical(revised_plan$code, active_plan$code)) break
    active_plan <- revised_plan
    job <- geo_run_start(active_plan, approved = TRUE,
                         output_dir = job$output_dir, timeout = timeout,
                         worker = worker, attempt = attempt + 1L,
                         specs = job$specs)
  }
  geo_run_finish(job, outcome, plan = plan, active_plan = active_plan,
                 attempts = attempts)
}

# ---- Non-blocking run API, used by the chat pane ---------------------------

geo_run_start <- function(plan, approved = FALSE, output_dir = NULL,
                          timeout = 120, worker = "warm", attempt = 1L,
                          specs = NULL) {
  if (!inherits(plan, "geo_plan")) stop("`plan` must be a geo_plan.", call. = FALSE)
  if (!identical(plan$status, "ready")) {
    stop("Choose the data source before running this request.", call. = FALSE)
  }
  if (!identical(approved, TRUE)) {
    stop("Review the code and sources, then call run_geo(plan, approved = TRUE).",
         call. = FALSE)
  }
  if (length(timeout) != 1L || is.na(timeout) || timeout <= 0) {
    stop("`timeout` must be positive.", call. = FALSE)
  }
  if (is.null(output_dir)) {
    try(geo_clean_runs(plan$catalog$root), silent = TRUE)
    stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
    output_dir <- file.path(plan$catalog$root, ".geoverbal-runs",
                            paste0(stamp, "-", sprintf("%06d", sample.int(999999L, 1L))))
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
  if (is.null(specs)) specs <- geo_prepare_sources(plan, output_dir)
  attempt_dir <- file.path(output_dir, paste0("attempt-", attempt))
  dir.create(attempt_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(plan$code, file.path(attempt_dir, "analysis.R"), useBytes = TRUE)

  job <- new.env(parent = emptyenv())
  job$id <- paste0("run-", format(Sys.time(), "%H%M%OS3"), "-", sample.int(99999L, 1L))
  job$plan <- plan
  job$output_dir <- output_dir
  job$attempt_dir <- attempt_dir
  job$specs <- specs
  job$timeout <- timeout
  job$kind <- worker
  job$state <- "waiting"
  job$queued <- Sys.time()
  job$outcome <- NULL
  job$session <- NULL
  if (identical(worker, "fresh")) job$session <- geo_worker_new("run")
  job
}

geo_run_failure <- function(message, stopped = FALSE, partial = NULL) {
  out <- list(ok = FALSE, error = message, console = character(),
              warnings = character(), messages = character(),
              plots = character(), widget = "", result_path = "",
              result_type = "", result_class = character(),
              text = character(), table = NULL, elapsed = NA_real_,
              stopped = stopped)
  if (is.list(partial)) for (name in intersect(names(partial), names(out))) {
    if (!name %in% c("ok", "error", "stopped")) out[[name]] <- partial[[name]]
  }
  out
}

geo_run_done <- function(job, outcome) {
  if (identical(job$kind, "fresh")) {
    try(job$session$close(), silent = TRUE)
  } else if (identical(.geo_state$run_task, job$id)) {
    .geo_state$run_task <- NULL
  }
  if (is.null(outcome$stopped)) outcome$stopped <- FALSE
  outcome$error <- if (is.null(outcome$error)) NULL else
    geo_strip_ansi(outcome$error)
  job$outcome <- outcome
  job$state <- "done"
  outcome
}

# Returns NULL while the run is in progress, then the outcome list.
geo_run_poll <- function(job) {
  if (identical(job$state, "done")) return(job$outcome)
  seconds <- function(since) as.numeric(difftime(Sys.time(), since, units = "secs"))

  if (identical(job$state, "waiting")) {
    w <- if (identical(job$kind, "fresh")) job$session else
      tryCatch(if (geo_worker_ready("run")) geo_worker_get("run") else NULL,
               error = function(e) e)
    if (inherits(w, "error")) {
      return(geo_run_done(job, geo_run_failure(paste(
        "Could not start the background R worker:", conditionMessage(w)))))
    }
    if (is.null(w)) {
      if (seconds(job$queued) > 120) {
        geo_worker_kill("run")
        job$queued <- Sys.time()
      }
      return(NULL)
    }
    started <- tryCatch({
      w$call(geo_child_run, list(code = job$plan$code, specs = job$specs,
                                 attempt_dir = job$attempt_dir,
                                 root = job$plan$catalog$root))
      TRUE
    }, error = function(e) e)
    if (inherits(started, "error")) {
      if (!identical(job$kind, "fresh")) geo_worker_kill("run")
      return(geo_run_done(job, geo_run_failure(paste(
        "Could not start the run:", conditionMessage(started)))))
    }
    if (!identical(job$kind, "fresh")) .geo_state$run_task <- job$id
    job$worker <- w
    job$started <- Sys.time()
    job$state <- "running"
    return(NULL)
  }

  w <- job$worker
  stop_message <- function() {
    if (identical(job$stopping, "timeout")) {
      paste0("The code did not finish within ", job$timeout,
             " seconds and was stopped. Try a smaller area, a sample of the ",
             "data, or a longer timeout.")
    } else {
      "The run was stopped before it finished."
    }
  }
  if (!geo_worker_alive(w)) {
    if (!identical(job$kind, "fresh")) geo_worker_kill("run")
    message <- if (!is.null(job$stopping)) stop_message() else paste(
      "The background R process stopped unexpectedly. It may have run out",
      "of memory or crashed. Nothing was saved from this run.")
    return(geo_run_done(job, geo_run_failure(message,
                                             stopped = !is.null(job$stopping))))
  }
  if (identical(w$poll_process(0), "ready")) {
    res <- tryCatch(w$read(), error = function(e) list(error = e))
    if (!is.null(job$stopping)) {
      return(geo_run_done(job, geo_run_failure(stop_message(), stopped = TRUE)))
    }
    if (!is.null(res$error)) {
      return(geo_run_done(job, geo_run_failure(geo_error_text(res$error))))
    }
    outcome <- res$result
    if (!is.list(outcome) || is.null(outcome$ok)) {
      return(geo_run_done(job, geo_run_failure(
        "The background R process returned no result.")))
    }
    if (!isTRUE(outcome$ok)) {
      return(geo_run_done(job, geo_run_failure(outcome$error,
                                               partial = outcome)))
    }
    return(geo_run_done(job, outcome))
  }
  if (is.null(job$stopping) && seconds(job$started) > job$timeout) {
    geo_run_cancel(job, reason = "timeout")
    return(NULL)
  }
  if (!is.null(job$stopping) && seconds(job$stop_requested) > 4) {
    # The code ignored the interrupt, for example inside compiled code.
    if (identical(job$kind, "fresh")) try(w$kill(), silent = TRUE) else
      geo_worker_kill("run")
    out <- geo_run_done(job, geo_run_failure(stop_message(), stopped = TRUE))
    if (!identical(job$kind, "fresh")) geo_worker_warm("run")
    return(out)
  }
  NULL
}

geo_run_cancel <- function(job, reason = "user") {
  if (identical(job$state, "done")) return(invisible(job))
  if (identical(job$state, "waiting")) {
    job$stopping <- reason
    geo_run_done(job, geo_run_failure("The run was stopped before it started.",
                                      stopped = TRUE))
    return(invisible(job))
  }
  if (is.null(job$stopping)) {
    job$stopping <- reason
    job$stop_requested <- Sys.time()
    try(job$worker$interrupt(), silent = TRUE)
  }
  invisible(job)
}

geo_run_wait <- function(job) {
  repeat {
    outcome <- geo_run_poll(job)
    if (!is.null(outcome)) return(outcome)
    Sys.sleep(0.05)
  }
}

geo_load_result <- function(outcome) {
  path <- outcome$result_path
  if (!isTRUE(outcome$ok) || !is.character(path) || !nzchar(path) ||
      !file.exists(path)) return(NULL)
  tryCatch(
    if (identical(outcome$result_type, "raster")) terra::rast(path) else
      if (identical(outcome$result_type, "vector")) sf::st_read(path, quiet = TRUE) else
        geo_unpack(readRDS(path)),
    error = function(e) NULL)
}

geo_run_finish <- function(job, outcome, plan = job$plan, active_plan = plan,
                           attempts = NULL) {
  if (is.null(attempts)) {
    attempts <- list(list(code = active_plan$code, error = outcome$error,
                          directory = job$attempt_dir))
  }
  output_dir <- job$output_dir
  status <- if (isTRUE(outcome$ok)) "complete" else "error"
  manifest <- list(
    request = plan$prompt,
    sources = lapply(seq_len(nrow(plan$sources)), function(i)
      as.list(plan$sources[i, c("id", "source", "name", "kind", "path")])),
    assumptions = active_plan$assumptions,
    attempts = attempts,
    status = status,
    stopped = isTRUE(outcome$stopped),
    elapsed_seconds = outcome$elapsed,
    warnings = outcome$warnings,
    plots = basename(outcome$plots)
  )
  try(jsonlite::write_json(manifest, file.path(output_dir, "manifest.json"),
                           auto_unbox = TRUE, pretty = TRUE, null = "null"),
      silent = TRUE)
  plots <- outcome$plots[file.exists(outcome$plots)]
  structure(list(
    status = status,
    stopped = isTRUE(outcome$stopped),
    result = geo_load_result(outcome),
    result_class = outcome$result_class,
    result_path = if (nzchar(outcome$result_path)) outcome$result_path else NULL,
    result_type = outcome$result_type,
    text = outcome$text,
    table = outcome$table,
    code = active_plan$code,
    sources = plan$sources,
    assumptions = active_plan$assumptions,
    console = outcome$console,
    warnings = outcome$warnings,
    messages = outcome$messages,
    error = outcome$error,
    plots = plots,
    plot_path = if (length(plots)) plots[[1L]] else NULL,
    widget_path = if (nzchar(outcome$widget) && file.exists(outcome$widget))
      outcome$widget else NULL,
    output_dir = output_dir,
    attempts = attempts,
    elapsed = outcome$elapsed
  ), class = "geo_run")
}

geo_prepare_sources <- function(plan, output_dir) {
  specs <- list()
  for (i in seq_along(plan$source_ids)) {
    id <- plan$source_ids[[i]]
    row <- plan$sources[i, , drop = FALSE]
    if (identical(row$source, "file")) {
      if (!file.exists(row$path)) stop("A selected file is missing: ", row$path)
      specs[[id]] <- list(kind = row$kind, path = row$path,
                          extension = tolower(tools::file_ext(row$path)))
      next
    }
    name <- sub("^obj:", "", id)
    if (!exists(name, envir = plan$catalog$envir, inherits = FALSE)) {
      stop("A selected R object is no longer available: ", name)
    }
    value <- get(name, envir = plan$catalog$envir, inherits = FALSE)
    if (inherits(value, "SpatRaster")) {
      path <- file.path(output_dir, paste0("input-", i, ".tif"))
      terra::writeRaster(value, path, overwrite = TRUE)
      extension <- "tif"
    } else if (inherits(value, "SpatVector")) {
      path <- file.path(output_dir, paste0("input-", i, ".gpkg"))
      terra::writeVector(value, path, overwrite = TRUE)
      extension <- "gpkg"
    } else {
      path <- file.path(output_dir, paste0("input-", i, ".rds"))
      saveRDS(geo_pack(value), path)
      extension <- "rds"
    }
    specs[[id]] <- list(kind = row$kind, path = path, extension = extension)
  }
  specs
}

#' Remove old run folders
#'
#' Every run writes its code, plots, and result under `.geoverbal-runs` in
#' the project. This keeps the newest runs and removes older ones. It is
#' called automatically before each run.
#'
#' @param root Project folder. Defaults to the active RStudio project or the
#'   working directory.
#' @param keep Number of newest runs to keep. Defaults to
#'   `getOption("geoverbal.keep_runs", 30)`. Use `Inf` to keep everything.
#' @param max_mb Total size cap in megabytes for the kept runs. Defaults to
#'   `getOption("geoverbal.max_run_mb", 500)`. The three newest runs are never
#'   removed. Use `Inf` for no size cap.
#' @return Invisibly, the folders that were removed.
#' @export
geo_clean_runs <- function(root = NULL,
                           keep = getOption("geoverbal.keep_runs", 30),
                           max_mb = getOption("geoverbal.max_run_mb", 500)) {
  if (is.null(root)) root <- geo_project_root()
  base <- file.path(root, ".geoverbal-runs")
  if (!dir.exists(base)) return(invisible(character()))
  runs <- list.dirs(base, recursive = FALSE, full.names = TRUE)
  runs <- runs[grepl("^[0-9]{8}-[0-9]{6}-[0-9]{6}$", basename(runs))]
  if (!length(runs)) return(invisible(character()))
  runs <- runs[order(basename(runs), decreasing = TRUE)]
  remove <- character()
  if (is.finite(keep) && length(runs) > keep) {
    remove <- runs[seq.int(max(keep, 0) + 1L, length(runs))]
    runs <- setdiff(runs, remove)
  }
  if (is.finite(max_mb) && length(runs) > 3L) {
    sizes <- vapply(runs, function(run) {
      files <- list.files(run, recursive = TRUE, full.names = TRUE)
      sum(file.size(files), na.rm = TRUE) / 1e6
    }, numeric(1L))
    over <- which(cumsum(sizes) > max_mb)
    over <- over[over > 3L]
    if (length(over)) remove <- c(remove, runs[over])
  }
  if (length(remove)) unlink(remove, recursive = TRUE)
  invisible(remove)
}

#' @export
print.geo_run <- function(x, ...) {
  cat("Geospatial run:", x$status,
      if (!is.null(x$elapsed) && !is.na(x$elapsed))
        paste0("(", x$elapsed, " s)") else "", "\n")
  cat("Output:", x$output_dir, "\n")
  if (!is.null(x$error)) cat("Error:", x$error, "\n")
  if (length(x$warnings)) {
    cat("Warnings:\n", paste0(" - ", x$warnings, collapse = "\n"), "\n", sep = "")
  }
  if (length(x$messages)) {
    cat("Messages:\n", paste0(" - ", x$messages, collapse = "\n"), "\n", sep = "")
  }
  if (!is.null(x$result)) {
    cat("Result class:", paste(class(x$result), collapse = "/"), "\n")
    if (is.data.frame(x$result)) print(utils::head(x$result), ...)
  }
  if (length(x$plots)) cat("Plots:", paste(x$plots, collapse = "\n       "), "\n")
  if (!is.null(x$widget_path)) cat("Interactive widget:", x$widget_path, "\n")
  invisible(x)
}
