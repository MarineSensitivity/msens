# Extracted from test-ranges.R:6

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_ranges <- function() for (p in c("exactextractr", "wk", "arrow")) testthat::skip_if_not_installed(p)

# test -------------------------------------------------------------------------
a <- ranges_index(range_gpkg(), "exported", "id_no")
