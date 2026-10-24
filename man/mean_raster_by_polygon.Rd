\name{mean_raster_by_polygon}
\alias{mean_raster_by_polygon}
\title{Calculate the mean raster value within each polygon}
\usage{mean_raster_by_polygon(raster, polygons, value_name = "mean_value", prompt = NULL)}
\arguments{
  \item{raster}{A single-layer \code{terra::SpatRaster} or raster file path.}
  \item{polygons}{An \code{sf} polygon object or vector file path.}
  \item{value_name}{Name of the new result column.}
  \item{prompt}{Optional text retained with the result.}
}
\value{A \code{geo_result} list.}
\description{Calculates a cell-fraction weighted raster mean by polygon. It checks geometry and coordinate systems and transforms polygons to the raster CRS if needed.}
