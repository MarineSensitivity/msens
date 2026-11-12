test_that("atlas_bucket() default and overrides", {
  withr::local_envvar(MSENS_STORE_BUCKET = NA); withr::local_options(msens.atlas_bucket = NULL)
  expect_identical(atlas_bucket(), "s3://oceanmetrics.io-public")
  withr::local_envvar(MSENS_STORE_BUCKET = "s3://other-bucket/")
  expect_identical(atlas_bucket(), "s3://other-bucket")
  withr::local_options(msens.atlas_bucket = "s3://opt-bucket")
  expect_identical(atlas_bucket(), "s3://opt-bucket")
  withr::local_options(msens.atlas_bucket = "https://nope")
  expect_error(atlas_bucket(), "s3://")
})

test_that("MSENS_STORE_BASE moves atlas_bases()$store and everything that follows it", {
  withr::local_options(msens.atlas_bases = NULL)
  withr::local_envvar(MSENS_STORE_BASE = "https://storage.oceanmetrics.io")
  expect_identical(atlas_bases()$store, "https://storage.oceanmetrics.io")
  expect_identical(atlas_bases()$atlas, "https://storage.oceanmetrics.io/marine-atlas")
  expect_identical(atlas_base_url(), "https://storage.oceanmetrics.io/marine-atlas")
})

test_that("store_http() maps the store bucket to the store base and leaves a foreign bucket path-style", {
  withr::local_options(msens.atlas_bases = NULL, msens.atlas_bucket = NULL)
  withr::local_envvar(MSENS_STORE_BASE = NA, MSENS_STORE_BUCKET = NA)
  expect_identical(store_http("s3://oceanmetrics.io-public/marine-atlas/v11"),
                   "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/marine-atlas/v11")
  withr::local_envvar(MSENS_STORE_BASE = "https://storage.oceanmetrics.io")
  expect_identical(store_http("s3://oceanmetrics.io-public/marine-atlas/v11"), "https://storage.oceanmetrics.io/marine-atlas/v11")
  expect_identical(store_http("s3://elsewhere/x.parquet"), "https://s3.us-east-1.amazonaws.com/elsewhere/x.parquet")
  expect_identical(store_http("https://already/x"), "https://already/x")
  expect_identical(atlas_base_url("s3://oceanmetrics.io-public/marine-atlas"), "https://storage.oceanmetrics.io/marine-atlas")
})

test_that("storage_list() pages by cursor, walks folders, and treats an empty folder as none", {
  pages <- list(
    "https://h/marine-atlas/cog/" = list(prefix = "marine-atlas/cog/", folders = list("global05/", "usa05/"),
      objects = list(list(key = "marine-atlas/cog/README.md", size = 10, uploaded = "2026-11-01T00:00:00Z", etag = "a")), cursor = NULL),
    "https://h/marine-atlas/cog/global05/" = list(folders = list(),
      objects = list(list(key = "marine-atlas/cog/global05/aaaaaaaaaaaaaaaa.tif", size = 1, uploaded = "u", etag = "e1")), cursor = "C1"),
    "https://h/marine-atlas/cog/global05/?cursor=C1" = list(folders = list(),
      objects = list(list(key = "marine-atlas/cog/global05/bbbbbbbbbbbbbbbb.tif", size = 2, uploaded = "u", etag = "e2")), cursor = NULL))
  seen <- character()
  fetch <- function(url) { seen <<- c(seen, url); p <- pages[[url]]; if (is.null(p)) stop("HTTP 404 Not Found"); p }
  d <- storage_list("marine-atlas/cog", base = "https://h", fetch = fetch)
  expect_identical(d$key, c("marine-atlas/cog/README.md", "marine-atlas/cog/global05/aaaaaaaaaaaaaaaa.tif",
                            "marine-atlas/cog/global05/bbbbbbbbbbbbbbbb.tif"))
  expect_identical(d$size, c(10, 1, 2))
  expect_true("https://h/marine-atlas/cog/usa05/" %in% seen)      # the empty folder was asked and was a 404
  d1 <- storage_list("marine-atlas/cog/", base = "https://h", recursive = FALSE, fetch = fetch)
  expect_identical(d1$key, "marine-atlas/cog/README.md")
  expect_identical(nrow(storage_list("marine-atlas/none/", base = "https://h", fetch = fetch)), 0L)
})

test_that("cog_store_index() and native_store_index() read the store through the host listing", {
  withr::local_options(msens.atlas_bases = NULL, msens.atlas_bucket = NULL)
  withr::local_envvar(MSENS_STORE_BASE = "https://h", MSENS_STORE_BUCKET = NA)
  pages <- list(
    "https://h/marine-atlas/cog/global05/" = list(folders = list(), objects = list(
      list(key = "marine-atlas/cog/global05/aaaaaaaaaaaaaaaa.tif", size = 1), list(key = "marine-atlas/cog/global05/notes.txt", size = 1)), cursor = NULL),
    "https://h/marine-atlas/native/bl/" = list(folders = list("v8/"), objects = list(
      list(key = "marine-atlas/native/bl/cccccccccccccccc.pmtiles", size = 1), list(key = "marine-atlas/native/bl/dddddddddddddddd.tif", size = 1)), cursor = NULL),
    "https://h/marine-atlas/native/bl/v8/" = list(folders = list(), objects = list(list(key = "marine-atlas/native/bl/v8/legacy.tif", size = 1)), cursor = NULL))
  local_mocked_bindings(storage_list = function(prefix, base = NULL, recursive = TRUE, fetch = NULL, aws = "aws") {
    f <- function(url) { p <- pages[[url]]; if (is.null(p)) stop("HTTP 404"); p }
    # call the real pager with the fake fetch
    msens:::storage_list_real(prefix, base = "https://h", recursive = recursive, fetch = f) })
  expect_identical(cog_store_index("global05"), "aaaaaaaaaaaaaaaa")
  expect_identical(native_store_index("bl"), c("cccccccccccccccc", "dddddddddddddddd"))
})
