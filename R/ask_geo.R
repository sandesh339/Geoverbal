#' Calculate the mean raster value within each polygon
#'
#' Polygon boundaries are weighted by their fraction of each raster cell.
#' Polygons are transformed to the raster's coordinate reference system when
#' necessary. The raster is not resampled.
#'
#' @param raster A single-layer `terra::SpatRaster` or a raster file path.
#' @param polygons An `sf` polygon object or a vector file path.
#' @param value_name Name of the new result column.
#' @param prompt Optional request to retain with the result.
#' @return A `geo_result` list.
#' @export
mean_raster_by_polygon <- function(raster, polygons, value_name = "mean_value",
                                   prompt = NULL) {
  if (!is.character(value_name) || length(value_name) != 1L ||
      is.na(value_name) || !nzchar(value_name)) {
    stop("`value_name` must be one non-empty column name.", call. = FALSE)
  }

  r <- read_raster_input(raster)
  p <- read_polygon_input(polygons)

  if (terra::nlyr(r) != 1L) {
    stop("Use a raster with exactly one layer for this first version.", call. = FALSE)
  }
  if (!nzchar(terra::crs(r))) {
    stop("The raster has no coordinate reference system (CRS).", call. = FALSE)
  }
  if (is.na(sf::st_crs(p))) {
    stop("The polygons have no coordinate reference system (CRS).", call. = FALSE)
  }
  if (nrow(p) == 0L) {
    stop("The polygon layer is empty.", call. = FALSE)
  }
  if (value_name %in% names(p)) {
    stop("`value_name` already exists in the polygon attributes.", call. = FALSE)
  }

  geometry <- as.character(sf::st_geometry_type(p))
  if (!all(geometry %in% c("POLYGON", "MULTIPOLYGON"))) {
    stop("`polygons` must contain only POLYGON or MULTIPOLYGON geometries.", call. = FALSE)
  }
  if (any(sf::st_is_empty(p))) {
    stop("The polygon layer contains empty geometries.", call. = FALSE)
  }
  validity <- sf::st_is_valid(p)
  if (anyNA(validity) || !all(validity)) {
    stop("The polygon layer has invalid geometries; repair them with sf::st_make_valid().",
         call. = FALSE)
  }

  v <- terra::vect(p)
  transformed <- !terra::same.crs(r, v)
  if (transformed) {
    v <- terra::project(v, terra::crs(r))
  }

  extracted <- terra::extract(r, v, fun = mean, na.rm = TRUE, exact = TRUE)
  if (nrow(extracted) != nrow(p) || !identical(extracted[[1L]], seq_len(nrow(p)))) {
    stop("Raster extraction did not return one result per polygon in input order.",
         call. = FALSE)
  }

  values <- as.numeric(extracted[[2L]])
  values[is.nan(values)] <- NA_real_
  p[[value_name]] <- values

  table <- sf::st_drop_geometry(p)
  result <- list(
    features = p,
    table = table,
    value_column = value_name,
    prompt = prompt,
    checks = list(
      raster_crs = terra::crs(r),
      polygon_crs = sf::st_crs(p)$input,
      polygons_transformed = transformed,
      polygon_count = nrow(p),
      polygons_without_data = sum(is.na(values)),
      boundary_method = "Exact cell-fraction weighted mean",
      missing_cell_method = "Ignored missing raster cells"
    ),
    workflow = c(
      "Validate raster layer, polygon geometry, and both coordinate systems",
      if (transformed) "Transform polygons to the raster CRS" else "Use matching coordinate systems",
      "Extract cell-fraction weighted mean with terra::extract(exact = TRUE)",
      "Attach results to polygons in original input order"
    )
  )
  class(result) <- "geo_result"
  result
}

read_raster_input <- function(x) {
  if (inherits(x, "SpatRaster")) return(x)
  if (is.character(x) && length(x) == 1L && !is.na(x) && file.exists(x)) {
    return(terra::rast(x))
  }
  stop("`raster` must be a terra SpatRaster or an existing raster file path.",
       call. = FALSE)
}

read_polygon_input <- function(x) {
  if (inherits(x, "sf")) return(x)
  if (is.character(x) && length(x) == 1L && !is.na(x) && file.exists(x)) {
    return(sf::st_read(x, quiet = TRUE))
  }
  stop("`polygons` must be an sf object or an existing vector file path.",
       call. = FALSE)
}

#' @export
print.geo_result <- function(x, ...) {
  cat("Geospatial result: mean raster value by polygon\n")
  cat("Polygons:", x$checks$polygon_count, "\n")
  cat("Polygons without raster data:", x$checks$polygons_without_data, "\n")
  cat("Polygons transformed to raster CRS:", x$checks$polygons_transformed, "\n\n")
  print(utils::head(x$table), ...)
  invisible(x)
}

#' @export
plot.geo_result <- function(x, ...) {
  plot(x$features[x$value_column], ...)
  invisible(x)
}
