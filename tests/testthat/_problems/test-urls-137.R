# Extracted from test-urls.R:137

# prequel ----------------------------------------------------------------------
cls <- function(u, ...) url_audit(u, ...)$class

# test -------------------------------------------------------------------------
ok  <- c("https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/marine-atlas/v9/a.tif",
           "https://file.marinesensitivity.org/stac/v9/collection.json",
           "https://example.com/x.tif")
bad <- sprintf("https://file.marinesensitivity.org/pmtiles/v9/rng_iucn/%d.pmtiles?v=1", 1:7)
expect_silent(res <- url_audit_assert(ok, "pointers"))
expect_equal(res$class, c("store", "page", "external"))
