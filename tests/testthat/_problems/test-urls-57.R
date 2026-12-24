# Extracted from test-urls.R:57

# prequel ----------------------------------------------------------------------
cls <- function(u, ...) url_audit(u, ...)$class

# test -------------------------------------------------------------------------
expect_equal(cls("https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/marine-atlas/v9/native/am/x.tif"), "store")
expect_equal(cls("https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/marine-atlas/v9/manifest.json"), "store")
