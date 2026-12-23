# Extracted from test-stac-golden.R:94

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
for (v in c("1.0.0", "1.1.0")) test_that(sprintf("the STAC writers reproduce the golden tree byte for byte (sdm %s)", v), {
  # the golden trees were written when the default store was the S3 origin (before msens 0.70.0 made it the
  # storage host), so the store is pinned here: the test is about the shape of the catalog, not the host
  withr::local_options(msens.atlas_bases = NULL)
  withr::local_envvar(MSENS_STORE_BASE = "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public")
  d <- tempfile("stac_golden_"); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  stac_golden_build(d, v)
  gold <- stac_golden_dir(v)

  # the same set of files: nothing new, nothing dropped
  expect_identical(stac_golden_files(d), stac_golden_files(gold))
  expect_gt(length(stac_golden_files(gold)), 40)

  for (f in intersect(stac_golden_files(d), stac_golden_files(gold))) {
    new <- file.path(d, f); old <- file.path(gold, f)
    same <- identical(readBin(new, "raw", file.size(new)), readBin(old, "raw", file.size(old)))
    if (!same) {
      a <- readLines(old, warn = FALSE); b <- readLines(new, warn = FALSE)
      i <- which(a[seq_len(min(length(a), length(b)))] != b[seq_len(min(length(a), length(b)))])[1]
      fail(sprintf("%s differs from the golden file (first at line %s):\n  golden: %s\n  now:    %s",
                   f, i, a[i], b[i]))
    } else {
      succeed()
    }
  }
})
stac_golden_docs <- function(v) {
  gold <- stac_golden_dir(v)
  lapply(stats::setNames(nm = stac_golden_files(gold)), function(f)
    paste(readLines(file.path(gold, f), warn = FALSE), collapse = "\n"))
}

# test -------------------------------------------------------------------------
expect_equal(eval(formals(stac_build)$sdm_version), c("1.1.0", "1.0.0"))
docs <- stac_golden_docs("1.1.0")
expect_length(docs, 57)
id1 <- "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"
id0 <- "https://marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json"
res <- lapply(docs, stacsdm4r::sdm_validate, advice = FALSE)
sdm <- vapply(res, function(r) r$applicable, NA)
expect_equal(sum(sdm), 46L)
