#' Discover usable data in the current RStudio project or working directory
#'
#' The catalog contains metadata only. Raster cells and vector features are not
#' sent to an AI model by this function. Hidden folders, package libraries, and
#' generated output folders are skipped.
#'
#' @param root Folder to inspect. Defaults to the active RStudio project, then
#'   to `getwd()`.
#' @param envir R environment whose data objects should be listed.
#' @param max_files Maximum number of candidate files to catalog.
#' @param max_depth Maximum folder depth below `root`.
#' @param extra Optional data frame of additional catalog rows, such as the
#'   result of a previous run. Mostly for internal use.
#' @return A `geo_catalog` object with `entries` and `root`.
#' @export
geo_catalog <- function(root = NULL, envir = .GlobalEnv,
                        max_files = 200L, max_depth = 4L, extra = NULL) {
  if (is.null(root)) root <- geo_project_root()
  if (!is.character(root) || length(root) != 1L || !dir.exists(root)) {
    stop("`root` must be an existing directory.", call. = FALSE)
  }
  if (!is.environment(envir)) stop("`envir` must be an R environment.", call. = FALSE)
  if (length(max_files) != 1L || is.na(max_files) || max_files < 1L ||
      length(max_depth) != 1L || is.na(max_depth) || max_depth < 0L) {
    stop("`max_files` must be positive and `max_depth` non-negative.", call. = FALSE)
  }

  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  rows <- list()
  object_names <- ls(envir = envir, all.names = FALSE)
  other_objects <- 0L
  for (name in object_names) {
    value <- tryCatch(get(name, envir = envir, inherits = FALSE), error = function(e) NULL)
    kind <- geo_object_kind(value)
    if (is.na(kind)) next
    if (identical(kind, "object")) {
      # Keep the catalog readable in a busy session.
      other_objects <- other_objects + 1L
      if (other_objects > 50L) next
    }
    row <- tryCatch(geo_object_row(name, value, kind), error = function(e) NULL)
    if (!is.null(row)) rows[[length(rows) + 1L]] <- row
  }

  paths <- geo_find_files(root, as.integer(max_files), as.integer(max_depth))
  for (path in paths) {
    rows[[length(rows) + 1L]] <- geo_file_row(path, root)
  }

  empty <- data.frame(
    id = character(), source = character(), name = character(),
    kind = character(), details = character(), columns = character(),
    crs = character(), extent = character(), path = character(),
    stringsAsFactors = FALSE
  )
  entries <- if (length(rows)) do.call(rbind, rows) else empty
  if (is.data.frame(extra) && nrow(extra)) {
    entries <- rbind(extra[, names(empty), drop = FALSE], entries)
  }
  # Data files and spatial or tabular objects first, loose objects last.
  entries <- entries[order(entries$kind == "object"), , drop = FALSE]
  rownames(entries) <- NULL
  structure(list(root = root, entries = entries, envir = envir), class = "geo_catalog")
}

geo_project_root <- function() {
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    project <- tryCatch(rstudioapi::getActiveProject(), error = function(e) NULL)
    if (!is.null(project) && dir.exists(project)) return(project)
  }
  getwd()
}

geo_object_kind <- function(x) {
  if (inherits(x, "SpatRaster")) return("raster")
  if (inherits(x, "sf") || inherits(x, "SpatVector")) return("vector")
  if (is.data.frame(x)) return("table")
  # Other data-like objects (vectors, matrices, lists, fitted models) are
  # cataloged as "object". Functions, environments, and this package's own
  # agent, plan, and run objects are skipped.
  if (is.null(x) || is.function(x) || is.environment(x) ||
      inherits(x, c("geo_agent", "geo_plan", "geo_run", "geo_catalog",
                    "geo_result", "R6"))) {
    return(NA_character_)
  }
  # Single values and short vectors are settings and counters, not data.
  if (is.atomic(x) && is.null(dim(x)) && length(x) < 10L) return(NA_character_)
  if (is.list(x) && !is.object(x) && !length(x)) return(NA_character_)
  if (is.language(x) || inherits(x, c("formula", "connection", "json"))) {
    return(NA_character_)
  }
  "object"
}

geo_row <- function(id, source, name, kind, details = "", columns = "",
                    crs = "", extent = "", path = "") {
  data.frame(id = id, source = source, name = name, kind = kind,
             details = details, columns = columns, crs = crs,
             extent = extent, path = path, stringsAsFactors = FALSE)
}

geo_object_row <- function(name, x, kind) {
  details <- paste(class(x), collapse = "/")
  columns <- ""
  crs <- ""
  extent <- ""
  if (inherits(x, "sf")) {
    details <- paste(nrow(x), "features;", paste(unique(as.character(
      sf::st_geometry_type(x))), collapse = "/"))
    columns <- paste(setdiff(names(x), attr(x, "sf_column")), collapse = ", ")
    crs <- geo_sf_crs(x)
    extent <- geo_extent(sf::st_bbox(x))
  } else if (inherits(x, "SpatRaster")) {
    details <- paste(terra::nlyr(x), "layers;", terra::nrow(x), "x", terra::ncol(x), "cells")
    columns <- paste(names(x), collapse = ", ")
    crs <- terra::crs(x, proj = TRUE)
    extent <- geo_extent(as.vector(terra::ext(x)))
  } else if (inherits(x, "SpatVector")) {
    details <- paste(terra::nrow(x), "features;", terra::geomtype(x))
    columns <- paste(names(x), collapse = ", ")
    crs <- terra::crs(x, proj = TRUE)
    extent <- geo_extent(as.vector(terra::ext(x)))
  } else if (is.data.frame(x)) {
    details <- paste(nrow(x), "rows x", ncol(x), "columns")
    columns <- paste(names(x), collapse = ", ")
  } else {
    size <- if (!is.null(dim(x))) paste(dim(x), collapse = " x ") else
      paste("length", length(x))
    details <- paste0(paste(class(x), collapse = "/"), "; ", size)
    if (is.list(x) && !is.null(names(x))) {
      columns <- paste(utils::head(names(x), 20L), collapse = ", ")
    }
  }
  geo_row(paste0("obj:", name), "session", name, kind, details,
          columns, crs, extent)
}

geo_sf_crs <- function(x) {
  crs <- sf::st_crs(x)
  if (is.na(crs)) return("")
  if (!is.na(crs$epsg)) return(paste0("EPSG:", crs$epsg))
  if (is.null(crs$input)) return("")
  crs$input
}

geo_extent <- function(x) {
  if (length(x) != 4L || anyNA(x)) return("")
  paste(round(as.numeric(x), 4), collapse = ", ")
}

geo_find_files <- function(root, max_files, max_depth) {
  extensions <- c("tif", "tiff", "vrt", "nc", "gpkg", "shp", "geojson",
                  "csv", "tsv", "rds")
  ignored <- c(".git", ".Rproj.user", ".r-lib", ".check-staging",
               ".geoverbal-runs", "node_modules", "renv", "output")
  queue <- list(list(path = root, depth = 0L))
  found <- character()
  while (length(queue) && length(found) < max_files) {
    current <- queue[[1L]]
    queue <- queue[-1L]
    children <- tryCatch(list.files(current$path, all.files = FALSE,
                                    full.names = TRUE, no.. = TRUE),
                         error = function(e) character())
    for (child in children) {
      if (dir.exists(child)) {
        if (current$depth < max_depth && !basename(child) %in% ignored) {
          queue[[length(queue) + 1L]] <- list(path = child, depth = current$depth + 1L)
        }
      } else if (tolower(tools::file_ext(child)) %in% extensions) {
        found <- c(found, child)
        if (length(found) >= max_files) break
      }
    }
  }
  found
}

geo_file_row <- function(path, root) {
  rel <- substring(normalizePath(path, winslash = "/", mustWork = TRUE),
                   nchar(root) + 2L)
  ext <- tolower(tools::file_ext(path))
  kind <- if (ext %in% c("tif", "tiff", "vrt", "nc")) "raster" else
    if (ext %in% c("gpkg", "shp", "geojson")) "vector" else "table"
  info <- file.info(path)
  details <- paste(ext, "file;", round(info$size / 1024), "KB; ",
                   format(info$mtime, "%Y-%m-%d"))
  columns <- ""
  crs <- ""
  extent <- ""
  # Read headers and geospatial metadata; do not read raster cell values.
  tryCatch({
    if (kind == "raster") {
      x <- terra::rast(path)
      columns <- paste(names(x), collapse = ", ")
      crs <- terra::crs(x, proj = TRUE)
      extent <- geo_extent(as.vector(terra::ext(x)))
      details <- paste(details, terra::nlyr(x), "layers")
    } else if (kind == "vector") {
      layers <- sf::st_layers(path)
      details <- paste(details, length(layers$name), "layer(s)")
      if (length(layers$name) > 1L) {
        details <- paste0(details, " [", paste(layers$name, collapse = ", "), "]")
      }
      if (length(layers$crs) && !is.na(layers$crs[[1L]])) {
        crs <- if (!is.na(layers$crs[[1L]]$epsg))
          paste0("EPSG:", layers$crs[[1L]]$epsg) else layers$crs[[1L]]$input
      }
      # A proxy reads the header only: field names, count, and extent.
      proxy <- terra::vect(path, proxy = TRUE)
      columns <- paste(names(proxy), collapse = ", ")
      details <- paste0(details, "; ", nrow(proxy), " features; ",
                        terra::geomtype(proxy))
      extent <- geo_extent(as.vector(terra::ext(proxy)))
    } else if (ext %in% c("csv", "tsv")) {
      sep <- if (ext == "tsv") "\t" else ","
      header <- utils::read.table(path, header = TRUE, sep = sep, nrows = 0L,
                                  check.names = FALSE)
      columns <- paste(names(header), collapse = ", ")
    }
  }, error = function(e) {
    details <<- paste(details, "(metadata unavailable)")
  })
  geo_row(paste0("file:", rel), "file", basename(path), kind,
          details, columns, crs, extent,
          normalizePath(path, winslash = "/", mustWork = TRUE))
}

#' Rank likely data sources for a request
#' @param prompt Natural-language request.
#' @param catalog A `geo_catalog`.
#' @return Catalog entries sorted by a simple, inspectable relevance score.
#' @export
rank_geo_data <- function(prompt, catalog) {
  if (!inherits(catalog, "geo_catalog")) stop("`catalog` must be a geo_catalog.")
  entries <- catalog$entries
  if (!nrow(entries)) return(transform(entries, score = numeric()))
  words <- unique(strsplit(tolower(gsub("[^[:alnum:]]+", " ", prompt)), " +")[[1L]])
  words <- words[nchar(words) >= 3L]
  words <- setdiff(words, c("the", "and", "for", "with", "from", "each", "show",
                            "map", "data", "file", "using", "what", "where"))
  scores <- numeric(nrow(entries))
  for (i in seq_len(nrow(entries))) {
    text <- tolower(paste(entries$name[i], entries$columns[i], entries$details[i]))
    scores[i] <- sum(vapply(words, function(word)
      grepl(word, text, fixed = TRUE), logical(1)))
    # Very short names such as "x" or "df" would match almost any request.
    if (nchar(entries$name[i]) >= 3L &&
        grepl(tolower(entries$name[i]), tolower(prompt), fixed = TRUE))
      scores[i] <- scores[i] + 20
    if (grepl(tolower(entries$id[i]), tolower(prompt), fixed = TRUE))
      scores[i] <- scores[i] + 30
  }
  entries$score <- scores
  entries[order(-entries$score, entries$id), , drop = FALSE]
}

# Read-only inspection. These are fixed package functions, never model-written
# code, and they run only when the user enables inspection. What they return
# (a few rows and summary statistics) is sent to the model, and the output is
# capped before it leaves the session.
geo_inspect_sources <- function(ids, catalog, rows = 5L, max_chars = 3500L) {
  if (!length(ids)) return("No valid catalog IDs were requested.")
  parts <- vapply(ids, function(id) {
    row <- catalog$entries[catalog$entries$id == id, , drop = FALSE]
    text <- if (!nrow(row)) "Not in the catalog." else tryCatch(
      paste(geo_describe_value(geo_load_source(row[1L, , drop = FALSE],
                                               catalog$envir), rows),
            collapse = "\n"),
      error = function(e) paste("Could not inspect:", conditionMessage(e)))
    if (nchar(text) > max_chars) {
      text <- paste0(substr(text, 1L, max_chars), "\n...(truncated)")
    }
    paste0("### ", id, "\n", text)
  }, character(1L))
  paste(parts, collapse = "\n\n")
}

geo_load_source <- function(row, envir) {
  if (identical(row$source, "session")) {
    name <- sub("^obj:", "", row$id)
    if (!exists(name, envir = envir, inherits = FALSE)) {
      stop("the object is no longer available")
    }
    return(get(name, envir = envir, inherits = FALSE))
  }
  path <- row$path
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("tif", "tiff", "vrt", "nc")) {
    terra::rast(path)
  } else if (ext %in% c("gpkg", "shp", "geojson")) {
    sf::st_read(path, quiet = TRUE)
  } else if (ext == "csv") {
    utils::read.csv(path, check.names = FALSE, nrows = 100000L)
  } else if (ext == "tsv") {
    utils::read.delim(path, check.names = FALSE, nrows = 100000L)
  } else if (ext == "rds") {
    readRDS(path)
  } else {
    stop("unsupported file type: ", ext)
  }
}

geo_describe_value <- function(x, rows = 5L) {
  if (inherits(x, "SpatVector")) x <- sf::st_as_sf(x)
  if (inherits(x, "SpatRaster")) {
    sampled <- terra::ncell(x) > 5e6
    y <- if (sampled) terra::spatSample(x, 1e6, method = "regular",
                                        as.raster = TRUE) else x
    stats <- terra::global(y, c("min", "max", "mean", "sd"), na.rm = TRUE)
    return(c(
      paste0("SpatRaster: ", terra::nlyr(x), " layer(s), ", terra::nrow(x),
             " x ", terra::ncol(x), " cells"),
      paste("Resolution:", paste(signif(terra::res(x), 6), collapse = " x ")),
      paste("CRS:", terra::crs(x, proj = TRUE)),
      paste("Layers:", paste(names(x), collapse = ", ")),
      if (sampled) "Statistics come from a regular sample of cells." else
        "Statistics cover all cells; NA is ignored.",
      utils::capture.output(print(signif(stats, 5)))
    ))
  }
  if (inherits(x, "sf")) {
    attrs <- sf::st_drop_geometry(x)
    return(c(
      paste0("sf object: ", nrow(x), " feature(s), geometry ",
             paste(unique(as.character(sf::st_geometry_type(x))),
                   collapse = "/")),
      paste("CRS:", geo_sf_crs(x)),
      paste("Bounding box:", geo_extent(sf::st_bbox(x))),
      paste("Columns:", paste(names(attrs), collapse = ", ")),
      "Column types:",
      utils::capture.output(print(vapply(attrs, function(col) class(col)[[1L]],
                                         character(1L)))),
      "First rows:",
      utils::capture.output(print(utils::head(attrs, rows)))
    ))
  }
  if (is.data.frame(x)) {
    return(c(
      paste0("Table: ", nrow(x), " rows x ", ncol(x), " columns"),
      utils::capture.output(utils::str(x, vec.len = 3, list.len = 30)),
      "First rows:",
      utils::capture.output(print(utils::head(x, rows))),
      "Summary:",
      utils::capture.output(print(summary(x)))
    ))
  }
  c(paste0("Object of class ", paste(class(x), collapse = "/")),
    utils::capture.output(utils::str(x, max.level = 2, list.len = 15,
                                     vec.len = 5)))
}

# A catalog row for the result of the previous run, so a follow-up request
# can build on it. `previous` is a geo_run, or a list with the same
# result_path, result_type, result_class, and table fields.
geo_previous_row <- function(previous, label = NULL) {
  path <- previous$result_path
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !nzchar(path) || !file.exists(path)) return(NULL)
  classes <- as.character(unlist(previous$result_class, use.names = FALSE))
  kind <- if (identical(previous$result_type, "raster")) "raster" else
    if (identical(previous$result_type, "vector") || "sf" %in% classes) "vector" else
      if ("data.frame" %in% classes) "table" else "object"
  columns <- if (is.list(previous$table) && !is.null(previous$table$head))
    paste(names(previous$table$head), collapse = ", ") else ""
  details <- paste0("result of the previous run",
                    if (length(classes)) paste0(" (", paste(classes, collapse = "/"), ")") else "",
                    if (is.character(label) && length(label) == 1L && nzchar(label))
                      paste0("; request: ", substr(label, 1L, 120L)) else "")
  geo_row("result:last", "file", "previous result", kind, details, columns,
          path = normalizePath(path, winslash = "/", mustWork = TRUE))
}
