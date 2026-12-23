# Extracted from test-iucn.R:44

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
grid10 <- function(f = tempfile(fileext = ".tif")) {
  # 1-degree cells over 20 x 20 degrees, row-major ids like the global grid
  r <- terra::rast(nrows = 20, ncols = 20, xmin = 0, xmax = 20, ymin = 40, ymax = 60, crs = "EPSG:4326")
  terra::values(r) <- 1:400
  terra::writeRaster(r, f, overwrite = TRUE); f
}
ply <- function(...) sf::st_sf(geometry = sf::st_sfc(..., crs = 4326))
sq  <- function(x0, y0, x1, y1) sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
worms <- tibble::tribble(
  ~taxonID, ~acceptedNameUsageID, ~scientificName,   ~taxonomicStatus, ~kingdom,   ~family,       ~genus,
  1, 1,  "Gadus morhua",       "accepted",   "Animalia", "Gadidae",     "Gadus",
  2, 1,  "Gadus callarias",    "unaccepted", "Animalia", "Gadidae",     "Gadus",
  3, 3,  "Aus bus",            "accepted",   "Animalia", "Aidae",       "Aus",
  4, 4,  "Aus bus",            "accepted",   "Animalia", "Zeidae",      "Aus",
  5, 5,  "Cus dus",            "accepted",   "Plantae",  "Cidae",       "Cus",
  6, 6,  "Eus fus",            "accepted",   "Animalia", "Eidae",       "Eus",
  7, 7,  "Eus fus",            "accepted",   "Animalia", "Eidae",       "Eus",
  8, NA, "Gus nullus",         "unaccepted", "Animalia", "Gidae",       "Gus")
tax <- function(id, nm, k = "ANIMALIA", f = NA) data.frame(id_no = id, scientific_name = nm, kingdom = k, family = f)

# test -------------------------------------------------------------------------
m <- iucn_match_worms(
    rbind(tax(10, "Gadus morhua", f = "GADIDAE"), tax(11, "Gadus callarias", f = "GADIDAE"), tax(12, "Morhua vulgaris")),
    worms, synonyms = data.frame(id_no = 12, name = "Gadus callarias"))
expect_equal(m$worms_id,   c(1, 1, 1))
expect_equal(m$match_type, c("accepted", "synonym", "iucn_synonym"))
expect_equal(m$worms_name, rep("Gadus morhua", 3))
