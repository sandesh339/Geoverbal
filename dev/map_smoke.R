library(geoverbal)

ids <- c("file:sample_data/landcover.tif", "file:sample_data/roads.shp")
code <- paste(
  "background <- geo_data[['file:sample_data/landcover.tif']]",
  "roads <- geo_data[['file:sample_data/roads.shp']]",
  "terra::plot(background)",
  "plot(sf::st_geometry(roads), add = TRUE, col = 'red', lwd = 2)",
  "result <- roads",
  sep = "\n"
)
agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = ids, summary = "Roads over landcover",
  assumptions = "Use local landcover as the background", code = code
), auto_unbox = TRUE), root = getwd(), envir = new.env(parent = emptyenv()))
plan <- ask_geo("Map roads with a local background", agent = agent,
                sources = ids)
answer <- run_geo(plan, approved = TRUE,
                  output_dir = file.path(tempdir(), "geoverbal-map-smoke"))
if (!identical(answer$status, "complete")) stop(answer$error)
stopifnot(identical(answer$status, "complete"),
          file.exists(answer$plot_path),
          inherits(answer$result, "sf"))
archived <- geoverbal:::geo_archived_result_ui(list(id = 4L, run = answer))
stopifnot(grepl("archive_image_4", htmltools::renderTags(archived)$html,
                fixed = TRUE))
cat("Map smoke assertions passed\n")
