# Run this file from the project root after installing geoverbal.
# It uses the example raster and districts shipped with terra.

library(geoverbal)

elevation <- terra::rast(system.file("ex/elev.tif", package = "terra"))
districts <- sf::st_read(
  system.file("ex/lux.shp", package = "terra"),
  quiet = TRUE
)

answer <- mean_raster_by_polygon(
  raster = elevation,
  polygons = districts,
  value_name = "mean_elevation"
)

print(answer)
print(answer$checks)

dir.create("demo/output", recursive = TRUE, showWarnings = FALSE)
utils::write.csv(answer$table, "demo/output/mean_elevation.csv", row.names = FALSE)
sf::st_write(answer$features, "demo/output/mean_elevation.geojson",
             quiet = TRUE, delete_dsn = TRUE)
grDevices::png("demo/output/mean_elevation.png", width = 900, height = 650)
plot(answer, main = "Mean elevation by district")
grDevices::dev.off()
