# Map run against the sample data, with a scripted planner (no API key).
library(geoverbal)

ids <- c("file:sample_data/lc1m_broad.tif", "file:sample_data/trainpoly.shp")
code <- paste(
  "background <- geo_data[['file:sample_data/lc1m_broad.tif']]",
  "polygons <- sf::st_transform(geo_data[['file:sample_data/trainpoly.shp']], terra::crs(background))",
  "terra::plot(background)",
  "plot(sf::st_geometry(polygons), add = TRUE, border = 'red', lwd = 2)",
  "result <- polygons",
  sep = "\n"
)
agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = ids, summary = "Training polygons over land cover",
  assumptions = "Polygons are transformed to the raster CRS", code = code
), auto_unbox = TRUE), root = getwd(), envir = new.env(parent = emptyenv()))
plan <- ask_geo("Map training polygons over land cover", agent = agent,
                sources = ids)
answer <- run_geo(plan, approved = TRUE,
                  output_dir = file.path(tempdir(), "geoverbal-map-smoke"))
if (!identical(answer$status, "complete")) stop(answer$error)
stopifnot(length(answer$plots) == 1L, file.exists(answer$plot_path),
          inherits(answer$result, "sf"),
          grepl("class", paste(names(answer$table$head), collapse = " "),
                fixed = TRUE))
archived <- geoverbal:::geo_archived_plan_ui(list(
  id = 4L, role = "archive", plan = geoverbal:::geo_plan_view(plan),
  run = geoverbal:::geo_run_view(answer)))
html <- htmltools::renderTags(archived)$html
stopifnot(grepl("plot-001.png", html, fixed = TRUE),
          grepl("gv-table", html, fixed = TRUE))
cat("Map smoke assertions passed\n")
