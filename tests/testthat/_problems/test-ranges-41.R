# Extracted from test-ranges.R:41

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_ranges <- function() for (p in c("exactextractr", "wk", "arrow")) testthat::skip_if_not_installed(p)

# test -------------------------------------------------------------------------
skip_ranges()
f <- grid10()
a <- grid10_area(f)
x <- ply(sq(2.3, 42.2, 9.7, 51.5), sq(12.1, 55.1, 15.9, 58.2))
e <- range_cells(x, f, a)
k <- range_check(x, e, f)
expect_true(k$ok)
expect_equal(k$n_vertex_out, 0L)
expect_equal(k$area_pixel_km2, k$area_km2, tolerance = 1e-3)
g <- ply(sq(2, 42, 9, 51))
expect_true(range_check(g, range_cells(g, f, a), f)$ok)
k <- range_check(x, range_cells(x[1, ], f, a), f)
expect_false(k$ok_area)
expect_false(k$ok_vertex)
k <- range_check(x, rbind(e, data.frame(cell_id = 381:400, area_km2 = 9000, cov = 1)), f)
expect_false(k$ok_area)
expect_false(range_check(x, e[0, ], f)$ok)
y <- ply(sq(42.2, 2.3, 51.5, 9.7))
expect_false(range_check(y, e, f)$ok)
bow <- ply(sf::st_polygon(list(rbind(c(2, 42), c(10, 50), c(10, 42), c(2, 50), c(2, 42)))))
v <- sf::st_make_valid(bow)
k   <- range_check(bow, range_cells(v, f, a), f, x_valid = v)
expect_false(k$ok_repair)
expect_true(k$ok_area)
