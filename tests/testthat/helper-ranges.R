# a 1-degree grid over 20 x 20 degrees with row-major ids like the global grid, and small polygons on it
grid10 <- function(f = tempfile(fileext = ".tif")) {
  r <- terra::rast(nrows = 20, ncols = 20, xmin = 0, xmax = 20, ymin = 40, ymax = 60, crs = "EPSG:4326")
  terra::values(r) <- 1:400
  terra::writeRaster(r, f, overwrite = TRUE); f
}
grid10_area <- function(f) { o <- tempfile(fileext = ".tif"); terra::writeRaster(grid_area_km2(terra::rast(f)), o, datatype = "FLT8S"); o }
ply <- function(...) sf::st_sf(geometry = sf::st_sfc(..., crs = 4326))
sq  <- function(x0, y0, x1, y1) sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))

# a source file as IUCN delivers it. species 1: extant + extinct polygons and two points; 2: an introduced polygon;
# 3: a self-crossing ring. `edit` moves one coordinate of species 2 and nothing else
range_gpkg <- function(edit = FALSE, reorder = FALSE) {
  g <- sf::st_sfc(sf::st_multipolygon(list(sq(2.3, 42.2, 9.7, 51.5))), sf::st_multipolygon(list(sq(12.1, 55.1, 15.9, 58.2))),
                  sf::st_point(c(18.5, 41.5)), sf::st_point(c(18.6, 41.6)),
                  sf::st_multipolygon(list(sq(1.1, 41.1, 3.3, if (edit) 44.5 else 44.4))),
                  sf::st_multipolygon(list(sf::st_polygon(list(rbind(c(2, 42), c(10, 50), c(10, 42), c(2, 50), c(2, 42)))))), crs = 4326)
  x <- sf::st_sf(id_no = c(1L, 1L, 1L, 1L, 2L, 3L), sci_name = c(rep("Aus bus", 4), "Cus, dus", "Eus fus"),
                 presence = c(1L, 5L, 1L, 1L, 1L, 1L), origin = c(1L, 1L, 1L, 1L, 3L, 1L), seasonal = 1L, citation = "x", geom = g)
  if (reorder) x <- x[c(6, 5, 4, 3, 2, 1), ]
  f <- tempfile(fileext = ".gpkg"); suppressWarnings(sf::st_write(x, f, layer = "exported", quiet = TRUE)); f
}
