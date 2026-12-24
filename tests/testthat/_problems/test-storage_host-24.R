# Extracted from test-storage_host.R:24

# test -------------------------------------------------------------------------
withr::local_options(msens.atlas_bases = NULL, msens.atlas_bucket = NULL)
withr::local_envvar(MSENS_STORE_BASE = NA, MSENS_STORE_BUCKET = NA)
expect_identical(store_http("s3://oceanmetrics.io-public/marine-atlas/v11"),
                   "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/marine-atlas/v11")
