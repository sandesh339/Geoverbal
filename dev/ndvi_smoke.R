library(geoverbal)

ndvi_agent <- new_geo_agent(
  function(request) jsonlite::toJSON(list(
    status = "ready",
    source_ids = "file:sample_data/ndvi.tif",
    summary = "Display the supplied raster",
    assumptions = character(),
    code = "result <- geo_data[['file:sample_data/ndvi.tif']]"
  ), auto_unbox = TRUE),
  root = getwd(), envir = new.env(parent = emptyenv())
)

ndvi_plan <- ask_geo("Display the supplied NDVI raster", agent = ndvi_agent,
                     sources = "file:sample_data/ndvi.tif")
ndvi_run <- run_geo(ndvi_plan, approved = TRUE,
                    output_dir = tempfile("geoverbal-ndvi-smoke-"))
stopifnot(identical(ndvi_run$status, "complete"),
          inherits(ndvi_run$result, "SpatRaster"),
          terra::hasValues(ndvi_run$result),
          all(is.finite(as.numeric(terra::global(ndvi_run$result, range,
                                                 na.rm = TRUE)[1, ]))))
cat("NDVI raster run passed\n")
