# Extracted from test-urls.R:18

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
cls <- function(u, ...) url_audit(u, ...)$class

# test -------------------------------------------------------------------------
withr::local_options(msens.atlas_bases = NULL)
expect_identical(atlas_bases(), list(
    store          = "https://storage.oceanmetrics.io",
    atlas          = "https://storage.oceanmetrics.io/marine-atlas",
    file           = "https://file.marinesensitivity.org",
    storage        = "https://storage.marinesensitivity.org",
    titiler        = "https://titiler-v8.marinesensitivity.org",
    titiler_legacy = "https://titiler.marinesensitivity.org/msens",
    stac           = "https://file.marinesensitivity.org/stac",
    stac_api       = "https://stac-api.marinesensitivity.org",
    app            = "https://app.marinesensitivity.org",
    preview        = "https://preview.marinesensitivity.org"))
