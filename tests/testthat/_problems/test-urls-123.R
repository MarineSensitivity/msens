# Extracted from test-urls.R:123

# prequel ----------------------------------------------------------------------
cls <- function(u, ...) url_audit(u, ...)$class

# test -------------------------------------------------------------------------
u <- "http://localhost:9000/b/marine-atlas/v9/x.tif"
withr::local_options(msens.atlas_bases = NULL)
expect_equal(cls(u), "external")
withr::local_options(msens.atlas_bases = list(store = "http://localhost:9000/b"))
expect_equal(cls(u), "store")
expect_equal(cls("https://storage.oceanmetrics.io/marine-atlas/v9/x.tif"), "external")
