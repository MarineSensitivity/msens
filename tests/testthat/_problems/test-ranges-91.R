# Extracted from test-ranges.R:91

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_ranges <- function() for (p in c("exactextractr", "wk", "arrow")) testthat::skip_if_not_installed(p)

# test -------------------------------------------------------------------------
skip_ranges()
skip_if(!nzchar(Sys.which("tippecanoe")) || !nzchar(Sys.which("pmtiles")))
f <- grid10()
a <- grid10_area(f)
d <- tempfile("store_")
ix <- ranges_index(range_gpkg(), "exported", "id_no")[1, ]
