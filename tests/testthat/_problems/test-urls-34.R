# Extracted from test-urls.R:34

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
cls <- function(u, ...) url_audit(u, ...)$class

# test -------------------------------------------------------------------------
withr::local_options(msens.atlas_bases = NULL)
cfg <- stac_cfg("v9")
expect_identical(cfg$stac_base,    "https://file.marinesensitivity.org/stac")
expect_identical(cfg$data_base,    "https://file.marinesensitivity.org/derived")
expect_identical(cfg$file_base,    "https://file.marinesensitivity.org")
expect_identical(cfg$titiler_base, "https://titiler.marinesensitivity.org/msens")
expect_identical(cfg$pg_base,      "https://tile.marinesensitivity.org")
expect_identical(cfg$atlas_base,   "https://storage.oceanmetrics.io/marine-atlas")
fm <- function(f, arg) formals(f)[[arg]]
for (f in list(cell_tile_url, cog_tile_url, cog_point_value, cell_stats))
    expect_identical(eval(fm(f, "base")), "https://titiler-v8.marinesensitivity.org")
expect_identical(eval(fm(build_storage_index, "site_url")), "https://storage.marinesensitivity.org")
expect_identical(eval(fm(build_storage_index, "obj_url")), "https://storage.oceanmetrics.io")
