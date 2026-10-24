library(geoverbal)

# Two polygons cover one raster column each. Their exact means are known.
r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2,
                 ymin = 0, ymax = 2, crs = "EPSG:3857")
terra::values(r) <- 1:4
left <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 2),
                                  c(0, 2), c(0, 0))))
right <- sf::st_polygon(list(rbind(c(1, 0), c(2, 0), c(2, 2),
                                   c(1, 2), c(1, 0))))
p <- sf::st_sf(id = c("left", "right"),
               geometry = sf::st_sfc(left, right, crs = 3857))

answer <- mean_raster_by_polygon(r, p)
stopifnot(
  inherits(answer, "geo_result"),
  inherits(answer$features, "sf"),
  identical(answer$table$id, c("left", "right")),
  isTRUE(all.equal(answer$table$mean_value, c(2, 3))),
  identical(answer$checks$polygons_transformed, FALSE)
)

# Verify that mismatched CRSs are handled by transforming the polygons.
p_lonlat <- sf::st_transform(p, 4326)
answer_transformed <- mean_raster_by_polygon(r, p_lonlat)
stopifnot(
  identical(answer_transformed$checks$polygons_transformed, TRUE),
  isTRUE(all.equal(answer_transformed$table$mean_value, c(2, 3)))
)
