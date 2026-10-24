#' Run a reviewed geospatial plan
#'
#' Generated R code runs in a separate R process. The process has the user's
#' normal filesystem permissions; it is not a security sandbox. Review the
#' displayed code and data sources before setting `approved = TRUE`.
#'
#' @param plan A ready `geo_plan` returned by `ask_geo()`.
#' @param approved Explicit approval to run the displayed code.
#' @param retries Maximum number of automatic model revisions after an R error.
#'   The default is zero so revised code is never executed without a fresh
#'   review. Set above zero only if you authorize automatic revisions.
#' @param output_dir Folder for code, plots, and result files. Defaults to a
#'   timestamped folder under `.geoverbal-runs` in the project.
#' @param timeout Maximum seconds for each R execution attempt.
#' @return A `geo_run` object with the result, files, and any error.
#' @export
run_geo <- function(plan, approved = FALSE, retries = 0L,
                    output_dir = NULL, timeout = 120) {
  if (!inherits(plan, "geo_plan")) stop("`plan` must be a geo_plan.", call. = FALSE)
  if (!identical(plan$status, "ready")) {
    stop("Choose the data source before running this request.", call. = FALSE)
  }
  if (!identical(approved, TRUE)) {
    stop("Review the code and sources, then call run_geo(plan, approved = TRUE).",
         call. = FALSE)
  }
  if (length(retries) != 1L || is.na(retries) || retries < 0 || retries > 3) {
    stop("`retries` must be between 0 and 3.", call. = FALSE)
  }
  if (length(timeout) != 1L || is.na(timeout) || timeout <= 0) {
    stop("`timeout` must be positive.", call. = FALSE)
  }
  if (is.null(output_dir)) {
    stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
    output_dir <- file.path(plan$catalog$root, ".geoverbal-runs",
                            paste0(stamp, "-", sprintf("%06d", sample.int(999999L, 1L))))
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)

  specs <- geo_prepare_sources(plan, output_dir)
  active_plan <- plan
  attempts <- list()
  for (attempt in seq_len(as.integer(retries) + 1L)) {
    attempt_dir <- file.path(output_dir, paste0("attempt-", attempt))
    dir.create(attempt_dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(active_plan$code, file.path(attempt_dir, "analysis.R"), useBytes = TRUE)
    outcome <- geo_execute_once(active_plan$code, specs, attempt_dir, timeout)
    attempts[[attempt]] <- list(code = active_plan$code,
                                error = outcome$error,
                                directory = attempt_dir)
    if (isTRUE(outcome$ok)) break
    if (attempt > retries) break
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
    active_plan <- tryCatch(
      geo_make_plan(revised_data, plan$prompt, plan$catalog, plan$agent,
                    user_sources = plan$source_ids),
      error = function(e) active_plan
    )
    if (identical(active_plan$code, attempts[[attempt]]$code)) break
  }

  result <- NULL
  if (isTRUE(outcome$ok) && file.exists(outcome$result_path)) {
    result <- if (identical(outcome$result_type, "raster"))
      terra::rast(outcome$result_path) else if (identical(outcome$result_type, "vector"))
      sf::st_read(outcome$result_path, quiet = TRUE) else readRDS(outcome$result_path)
  }
  manifest <- list(
    request = plan$prompt,
    sources = lapply(seq_len(nrow(plan$sources)), function(i)
      as.list(plan$sources[i, c("id", "source", "name", "kind", "path")])),
    assumptions = active_plan$assumptions,
    attempts = attempts,
    status = if (isTRUE(outcome$ok)) "complete" else "error"
  )
  jsonlite::write_json(manifest, file.path(output_dir, "manifest.json"),
                       auto_unbox = TRUE, pretty = TRUE)
  structure(list(
    status = manifest$status,
    result = result,
    code = active_plan$code,
    sources = plan$sources,
    assumptions = active_plan$assumptions,
    console = outcome$console,
    error = outcome$error,
    plot_path = if (file.exists(outcome$plot_path)) outcome$plot_path else NULL,
    output_dir = output_dir,
    attempts = attempts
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
      saveRDS(value, path)
      extension <- "rds"
    }
    specs[[id]] <- list(kind = row$kind, path = path, extension = extension)
  }
  specs
}

geo_execute_once <- function(code, specs, attempt_dir, timeout) {
  if (!requireNamespace("callr", quietly = TRUE)) {
    stop("Install the `callr` package to run generated R code.", call. = FALSE)
  }
  tryCatch(callr::r(
    function(code, specs, attempt_dir) {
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
          readRDS(spec$path)
        }
      }
      env <- new.env(parent = .GlobalEnv)
      env$geo_data <- geo_data
      plot_path <- file.path(attempt_dir, "plot.png")
      grDevices::png(plot_path, width = 900, height = 650)
      on.exit(if (grDevices::dev.cur() > 1L) grDevices::dev.off(), add = TRUE)
      output <- tryCatch({
        console <- utils::capture.output({
          expressions <- parse(text = code, keep.source = TRUE)
          references <- attr(expressions, "srcref")
          for (index in seq_along(expressions)) {
            expression <- expressions[[index]]
            tryCatch(eval(expression, envir = env), error = function(e) {
              line <- if (length(references) >= index)
                as.integer(references[[index]][[1L]]) else NA_integer_
              location <- if (is.na(line)) paste("expression", index) else
                paste("line", line)
              stop("Generated R code failed at ", location, ": ",
                   conditionMessage(e), call. = FALSE)
            })
          }
        })
        if (!exists("result", envir = env, inherits = FALSE)) {
          stop("Generated code must assign its final answer to `result`.")
        }
        value <- get("result", envir = env, inherits = FALSE)
        if (inherits(value, "ggplot")) print(value)
        list(ok = TRUE, value = value, console = console, error = NULL)
      }, error = function(e) list(ok = FALSE, value = NULL,
                                   console = character(),
                                   error = conditionMessage(e)))
      grDevices::dev.off()
      if (!isTRUE(output$ok)) {
        return(list(ok = FALSE, console = output$console, error = output$error,
                    result_path = "", result_type = "",
                    plot_path = plot_path))
      }
      value <- output$value
      if (inherits(value, "SpatRaster")) {
        result_type <- "raster"
        result_path <- file.path(attempt_dir, "result.tif")
        terra::writeRaster(value, result_path, overwrite = TRUE)
      } else if (inherits(value, "SpatVector")) {
        result_type <- "vector"
        result_path <- file.path(attempt_dir, "result.gpkg")
        terra::writeVector(value, result_path, overwrite = TRUE)
      } else {
        result_type <- "rds"
        result_path <- file.path(attempt_dir, "result.rds")
        saveRDS(value, result_path)
      }
      list(ok = TRUE, console = output$console, error = NULL,
           result_path = result_path, result_type = result_type,
           plot_path = plot_path)
    },
    args = list(code = code, specs = specs, attempt_dir = attempt_dir),
    timeout = timeout, libpath = .libPaths()
  ), error = function(e) list(ok = FALSE, console = character(),
                             error = conditionMessage(e), result_path = "",
                             result_type = "",
                             plot_path = file.path(attempt_dir, "plot.png")))
}

#' @export
print.geo_run <- function(x, ...) {
  cat("Geospatial run:", x$status, "\n")
  cat("Output:", x$output_dir, "\n")
  if (!is.null(x$error)) cat("Error:", x$error, "\n")
  if (!is.null(x$result)) {
    cat("Result class:", paste(class(x$result), collapse = "/"), "\n")
    if (is.data.frame(x$result)) print(utils::head(x$result), ...)
  }
  if (!is.null(x$plot_path)) cat("Plot:", x$plot_path, "\n")
  invisible(x)
}
