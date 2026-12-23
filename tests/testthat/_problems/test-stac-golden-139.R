# Extracted from test-stac-golden.R:139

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
d0 <- stac_golden_docs("1.0.0")
d1 <- stac_golden_docs("1.1.0")
expect_identical(names(d1), names(d0))
id1 <- "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"
id0 <- "https://marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json"
back <- function(x) {
    if (!is.list(x)) return(if (identical(x, id1)) id0 else x)
    if (!is.null(names(x))) {
      if (!is.null(x[["sdm:spatial_key"]])) {
        expect_equal(x[["sdm:spatial_key"]]$column, "cell_id")
        x[["table:primary_geometry"]] <- "cell_id"
      }
      x[c("sdm:spatial_key", "sdm:value_column", "sdm:areas", "sdm:reviews")] <- NULL
      x <- x[order(names(x))]
    }
    lapply(x, back)
  }
sorted <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[order(names(x))]
    lapply(x, sorted)
  }
changed <- character()
for (f in names(d1)) {
    a <- jsonlite::fromJSON(d1[[f]], simplifyVector = FALSE); b <- jsonlite::fromJSON(d0[[f]], simplifyVector = FALSE)
    expect_identical(back(a), sorted(b), info = f)
    if (!identical(d1[[f]], d0[[f]])) changed <- c(changed, f)
  }
uses <- vapply(d0, function(j) grepl(id0, j, fixed = TRUE), NA)
expect_setequal(changed, names(d0)[uses])
