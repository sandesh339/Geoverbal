# NDVI run against the sample NAIP image, with a scripted planner (no API key).
library(geoverbal)

naip <- "file:sample_data/naip1m.tif"
ndvi_agent <- new_geo_agent(
  function(request) jsonlite::toJSON(list(
    status = "ready",
    source_ids = naip,
    summary = "NDVI from a coarse copy of the NAIP image",
    assumptions = c("Band 1 is red and band 4 is near-infrared",
                    "The image is aggregated by 20 for speed"),
    code = paste(
      sprintf("r <- terra::aggregate(geo_data[['%s']][[c(1, 4)]], 20)", naip),
      "result <- (r[[2]] - r[[1]]) / (r[[2]] + r[[1]])",
      "names(result) <- 'ndvi'", sep = "\n")
  ), auto_unbox = TRUE),
  root = getwd(), envir = new.env(parent = emptyenv())
)

ndvi_plan <- ask_geo("Compute NDVI from the NAIP image", agent = ndvi_agent,
                     sources = naip)
ndvi_run <- run_geo(ndvi_plan, approved = TRUE,
                    output_dir = tempfile("geoverbal-ndvi-smoke-"))
if (!identical(ndvi_run$status, "complete")) stop(ndvi_run$error)
value_range <- as.numeric(terra::global(ndvi_run$result, range, na.rm = TRUE)[1, ])
stopifnot(inherits(ndvi_run$result, "SpatRaster"),
          terra::hasValues(ndvi_run$result),
          all(is.finite(value_range)), value_range[[1L]] >= -1,
          value_range[[2L]] <= 1, length(ndvi_run$plots) == 1L)
cat("NDVI raster run passed\n")
