test_that("atlas_bucket() default is the R2 bucket, never the retired AWS one, and overrides", {
  withr::local_envvar(MSENS_STORE_BUCKET = NA); withr::local_options(msens.atlas_bucket = NULL)
  expect_identical(atlas_bucket(), "s3://oceanmetrics-io-public-enam")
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

test_that("store_http() maps the store bucket AND its retired AWS name to the store base; a foreign bucket stays path-style", {
  withr::local_options(msens.atlas_bases = NULL, msens.atlas_bucket = NULL)
  withr::local_envvar(MSENS_STORE_BASE = NA, MSENS_STORE_BUCKET = NA)
  expect_identical(store_http("s3://oceanmetrics-io-public-enam/marine-atlas/v11"),
                   "https://storage.oceanmetrics.io/marine-atlas/v11")
  # a path written before the move (workflows' s3_atlas) never resolves to AWS
  expect_identical(store_http("s3://oceanmetrics.io-public/marine-atlas/v11"),
                   "https://storage.oceanmetrics.io/marine-atlas/v11")
  expect_identical(store_http("s3://oceanmetrics.io-public"), "https://storage.oceanmetrics.io")
  expect_identical(atlas_base_url("s3://oceanmetrics.io-public/marine-atlas"), "https://storage.oceanmetrics.io/marine-atlas")
  # a bucket whose name merely starts with the store's is foreign
  expect_identical(store_http("s3://oceanmetrics.io-public-other/x"), "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public-other/x")
  expect_identical(store_http("s3://elsewhere/x.parquet"), "https://s3.us-east-1.amazonaws.com/elsewhere/x.parquet")
  expect_identical(store_http("https://already/x"), "https://already/x")
  withr::local_envvar(MSENS_STORE_BASE = "https://h")
  expect_identical(store_http("s3://oceanmetrics-io-public-enam/marine-atlas/v11"), "https://h/marine-atlas/v11")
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
  d <- storage_list("marine-atlas/cog", base = "https://h", fetch = fetch, pace = 0)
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
  local_mocked_bindings(storage_list = function(prefix, base = NULL, recursive = TRUE, ...) {
    f <- function(url) { p <- pages[[url]]; if (is.null(p)) stop("HTTP 404"); p }
    # call the real pager with the fake fetch
    msens:::storage_list_real(prefix, base = "https://h", recursive = recursive, fetch = f, pace = 0) })
  expect_identical(cog_store_index("global05"), "aaaaaaaaaaaaaaaa")
  expect_identical(native_store_index("bl"), c("cccccccccccccccc", "dddddddddddddddd"))
})

# ---- 0.73.0: R2 is the only store. listing works against the storage host alone ----

# a fake storage host: a tree of keys served one level and `page` entries at a time, as the Worker does
fake_host <- function(keys, page = 2, base = "https://h") {
  seen <- character()
  fetch <- function(url) {
    seen <<- c(seen, url)
    pre    <- sub("\\?.*$", "", sub(paste0("^", base, "/"), "", url))
    cursor <- if (grepl("?cursor=", url, fixed = TRUE)) as.integer(utils::URLdecode(sub("^.*\\?cursor=", "", url))) else 0L
    under  <- keys[startsWith(keys, pre)]; rest <- substring(under, nchar(pre) + 1)
    sub_dirs <- unique(sub("/.*$", "", rest[grepl("/", rest)]))
    folders  <- if (length(sub_dirs)) sort(paste0(sub_dirs, "/")) else character()
    files   <- sort(under[!grepl("/", rest)])
    ent <- c(if (length(folders)) paste0("D", folders), if (length(files)) paste0("F", files))   # folders first, then objects
    if (!length(ent)) stop("HTTP 404 Not Found")
    take <- ent[seq_len(length(ent)) > cursor & seq_len(length(ent)) <= cursor + page]
    list(prefix = pre, folders = as.list(substring(take[startsWith(take, "D")], 2)),
         objects = lapply(substring(take[startsWith(take, "F")], 2), function(k) list(key = k, size = nchar(k), uploaded = "u", etag = "e")),
         cursor = if (cursor + page < length(ent)) as.character(cursor + page) else NULL)
  }
  list(fetch = fetch, seen = function() seen)
}

test_that("storage_list() recurses client-side over the one-level listing: every folder, every page, nothing twice", {
  keys <- c("a/x.txt", "a/b/1.tif", "a/b/2.tif", "a/b/3.tif", "a/b/c/deep.parquet", "a/d/4.tif", "a/e/f/g/h.json", "zz/other.txt")
  h <- fake_host(keys, page = 2)
  d <- storage_list("a", base = "https://h", fetch = h$fetch, pace = 0)
  expect_identical(d$key, sort(keys[startsWith(keys, "a/")]))
  expect_identical(d$size, as.numeric(nchar(d$key)))
  expect_false(anyDuplicated(h$seen()) > 0)                         # no page is asked twice
  expect_true(any(grepl("?cursor=", h$seen(), fixed = TRUE)))       # and the paging was exercised
  expect_identical(storage_list("a", base = "https://h", recursive = FALSE, fetch = h$fetch, pace = 0)$key, "a/x.txt")
  expect_identical(rownames(d), as.character(seq_len(nrow(d))))
})

test_that("storage_list() paces the host: `pace` seconds between requests, none before the first", {
  h <- fake_host(c("a/1", "a/b/2", "a/c/3"), page = 10)
  t0 <- Sys.time(); storage_list("a", base = "https://h", fetch = h$fetch, pace = 0.05); el <- as.numeric(Sys.time() - t0, units = "secs")
  expect_length(h$seen(), 3)
  expect_gte(el, 0.1)                                               # two gaps of 0.05 s for three requests
  expect_lt(el, 2)
})

test_that("storage_folders() returns every sub-folder of one level across pages, and none for a missing folder", {
  h <- fake_host(sprintf("v/serve/model_cell/mdl_id=%d/data_0.parquet", c(5, 12, 7, 300, 41)), page = 2)
  expect_identical(storage_folders("v/serve/model_cell", base = "https://h", fetch = h$fetch, pace = 0),
                   sort(sprintf("mdl_id=%d/", c(5, 12, 7, 300, 41))))
  expect_length(h$seen(), 3)                                        # 5 folders, 2 a page: three requests, not five
  expect_identical(storage_folders("v/none", base = "https://h", fetch = h$fetch, pace = 0), character())
})

# a fake of ONE GET: a queue of answers, each list(status, type, retry_after, body)
fake_get <- function(answers) {
  i <- 0; urls <- character()
  list(get = function(url) { i <<- i + 1; urls <<- c(urls, url); a <- answers[[min(i, length(answers))]]
         list(status = a$status, type = a$type, retry_after = if (is.null(a$retry_after)) NA_real_ else a$retry_after, json = function() a$body) },
       n = function() i, urls = function() urls)
}
page_ok <- list(status = 200L, type = "application/json; charset=utf-8",
                body = list(prefix = "p/", folders = list(), objects = list(list(key = "p/a.txt", size = 3, uploaded = "u", etag = "e")), cursor = NULL))

test_that("the host fetch retries a 429 and a transient 5xx: Retry-After when given, else 2, 4, 8 ... s; then succeeds", {
  g <- fake_get(list(list(status = 429L, retry_after = 7), list(status = 503L), list(status = 429L, retry_after = 9999), page_ok))
  waits <- numeric()
  local_mocked_bindings(.storage_get = g$get, .storage_wait = function(seconds) waits <<- c(waits, seconds))
  d <- storage_list("p", base = "https://h", via = "host", pace = 0)
  expect_identical(d$key, "p/a.txt")
  expect_identical(g$n(), 4)
  expect_identical(waits, c(7, 4, 60))                              # the server's 7 s; no header: 2^2; a huge header is capped at a minute
  expect_identical(unique(g$urls()), "https://h/p/")
})

test_that("the host fetch gives up after six tries of a 429", {
  g <- fake_get(list(list(status = 429L, retry_after = 0)))
  local_mocked_bindings(.storage_get = g$get, .storage_wait = function(seconds) NULL)
  expect_error(storage_list("p", base = "https://h", via = "host", pace = 0), "HTTP 429 from https://h/p/ after 6 tries")
  expect_identical(g$n(), 6)
})

test_that("REGRESSION: a 400 on a cursor page (the Worker's bad_cursor for any listing failure) is retried; a 400 on a first page is not", {
  page1 <- list(status = 200L, type = "application/json", body = list(folders = list(), objects = list(list(key = "p/a", size = 1)), cursor = "C=="))
  page2 <- list(status = 200L, type = "application/json", body = list(folders = list(), objects = list(list(key = "p/b", size = 1)), cursor = NULL))
  g <- fake_get(list(page1, list(status = 400L), page2)); waits <- numeric()
  local_mocked_bindings(.storage_get = g$get, .storage_wait = function(seconds) waits <<- c(waits, seconds))
  expect_identical(storage_list("p", base = "https://h", via = "host", pace = 0)$key, c("p/a", "p/b"))
  expect_identical(g$urls(), c("https://h/p/", "https://h/p/?cursor=C%3D%3D", "https://h/p/?cursor=C%3D%3D"))
  expect_identical(waits, 2)
  g <- fake_get(list(list(status = 400L)))
  local_mocked_bindings(.storage_get = g$get)
  expect_error(storage_list("p", base = "https://h", via = "host", pace = 0), "HTTP 400 from https://h/p/$")
  expect_identical(g$n(), 1)
})

test_that("a 404 from the host is an empty folder, any other status an error, and a non-JSON answer is refused", {
  local_mocked_bindings(.storage_wait = function(seconds) NULL)
  local_mocked_bindings(.storage_get = fake_get(list(list(status = 404L)))$get)
  expect_identical(nrow(storage_list("p", base = "https://h", via = "host", pace = 0)), 0L)
  expect_identical(storage_folders("p", base = "https://h", pace = 0), character())
  local_mocked_bindings(.storage_get = fake_get(list(list(status = 403L)))$get)
  expect_error(storage_list("p", base = "https://h", via = "host", pace = 0), "HTTP 403 from https://h/p/")
  local_mocked_bindings(.storage_get = fake_get(list(list(status = 200L, type = "text/html; charset=utf-8")))$get)
  expect_error(storage_list("p", base = "https://h", via = "host", pace = 0), "not a JSON listing")
})

test_that("one GET asks for JSON and turns an HTTP status into data, not an R error", {
  skip_if_not_installed("httr2", "1.0.0")
  asked <- NULL
  httr2::local_mocked_responses(function(req) { asked <<- req
    httr2::response(429, headers = list(`Retry-After` = "3", `Content-Type` = "application/json"), body = charToRaw('{"error":"rate_limited"}')) })
  r <- msens:::.storage_get("https://h/p/")
  expect_identical(r$status, 429L); expect_identical(r$retry_after, 3); expect_match(r$type, "json")
  expect_identical(asked$url, "https://h/p/")
  httr2::local_mocked_responses(function(req) httr2::response(200, headers = list(`Content-Type` = "application/json"), body = charToRaw('{"folders":["a/"],"objects":[],"cursor":null}')))
  expect_identical(msens:::.storage_get("https://h/p/")$json()$folders, list("a/"))
})

test_that("storage_list(via = 'rclone') reads one `rclone lsf` of the R2 remote: same shape, read-only arguments", {
  calls <- list()
  run <- function(bin, args) { calls[[length(calls) + 1]] <<- list(bin = bin, args = args)
    c("b/2.tif\t20\t2026-11-06T23:17:57Z", "x.txt\t3\t2026-11-01T00:00:00Z", "", "b/c/deep.parquet\t400\t2026-11-02T00:00:00Z") }
  rc <- list(bin = "/x/rclone-r2.sh", remote = "r2:bkt")
  d <- storage_list("a", via = "rclone", rclone = rc, run = run)
  expect_identical(d$key, c("a/b/2.tif", "a/b/c/deep.parquet", "a/x.txt"))
  expect_identical(d$size, c(20, 400, 3))
  expect_identical(d$uploaded[1], "2026-11-06T23:17:57Z")
  expect_true(all(is.na(d$etag)))
  expect_identical(names(d), c("key", "size", "uploaded", "etag"))
  a <- calls[[1]]$args
  expect_identical(calls[[1]]$bin, "/x/rclone-r2.sh")
  expect_identical(a[1], "lsf")                                     # a listing: never copy, sync, delete or purge
  expect_true(all(c("--files-only", "-R", "--use-server-modtime") %in% a))
  expect_identical(a[length(a)], shQuote("r2:bkt/a/"))
  storage_list("a", via = "rclone", rclone = rc, run = run, recursive = FALSE)
  expect_false("-R" %in% calls[[2]]$args)
})

test_that("the rclone path: a missing prefix (exit 3) is empty, any other failure is an error, no remote is an error", {
  rc <- list(bin = "rclone", remote = "r2:bkt")
  expect_identical(nrow(storage_list("a", via = "rclone", rclone = rc, run = function(bin, args) structure("directory not found", status = 3L))), 0L)
  expect_identical(nrow(storage_list("a", via = "rclone", rclone = rc, run = function(bin, args) character())), 0L)
  expect_error(storage_list("a", via = "rclone", rclone = rc, run = function(bin, args) structure("AccessDenied", status = 1L)), "rclone lsf r2:bkt/a/ failed \\(exit 1\\): AccessDenied")
  expect_error(storage_list("a", via = "rclone", rclone = NULL), "no rclone remote")
})

test_that("via = 'auto': rclone only for a recursive listing of the configured store on a machine that has the remote", {
  withr::local_options(msens.atlas_bases = NULL); withr::local_envvar(MSENS_STORE_BASE = "https://h")
  rc  <- list(bin = "rclone", remote = "r2:bkt")
  run <- function(bin, args) "k.txt\t1\t2026-01-01T00:00:00Z"
  h   <- fake_host(c("a/host.txt"), page = 10)
  local_mocked_bindings(.storage_fetch = function(url) h$fetch(url))
  expect_identical(storage_list("a", via = "auto", rclone = rc, run = run, pace = 0)$key, "a/k.txt")                    # rclone
  expect_identical(storage_list("a", via = "auto", rclone = NULL, run = run, pace = 0)$key, "a/host.txt")               # no remote: host
  expect_identical(storage_list("a", via = "auto", rclone = rc, run = run, recursive = FALSE, pace = 0)$key, "a/host.txt")   # one level: host
  expect_identical(storage_list("a", base = "https://other", via = "auto", rclone = rc, run = run, pace = 0)$key, character())  # another host: its own listing (the fake serves only https://h)
  expect_identical(storage_list("a", via = "auto", rclone = rc, run = run, fetch = h$fetch, pace = 0)$key, "a/host.txt")     # an injected fetch: host
  withr::local_envvar(MSENS_STORAGE_LIST = "host")
  expect_identical(storage_list("a", rclone = rc, run = run, pace = 0)$key, "a/host.txt")                               # the setting wins
  withr::local_envvar(MSENS_STORAGE_LIST = "s3"); expect_error(storage_list("a", rclone = rc, run = run), "auto, host or rclone")
})

test_that("store_rclone() finds the wrapper only when it exists; the remote follows the bucket", {
  withr::local_options(msens.rclone = NULL, msens.store_remote = NULL, msens.atlas_bucket = NULL)
  withr::local_envvar(MSENS_RCLONE = file.path(tempdir(), "no-such-rclone"), OM_RCLONE = NA, MSENS_STORE_REMOTE = NA, MSENS_STORE_BUCKET = NA)
  expect_null(store_rclone())
  f <- withr::local_tempfile(fileext = ".sh"); writeLines("#!/bin/sh", f)
  withr::local_envvar(MSENS_RCLONE = f)
  expect_identical(store_rclone(), list(bin = f, remote = "r2:oceanmetrics-io-public-enam"))
  withr::local_envvar(MSENS_STORE_REMOTE = "r2:other/")
  expect_identical(store_rclone()$remote, "r2:other")
  withr::local_envvar(MSENS_RCLONE = "")
  expect_null(store_rclone())
})

test_that("REGRESSION: no function of the package runs the aws CLI or defaults to the retired AWS bucket", {
  ns  <- asNamespace("msens")
  fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  src <- vapply(fns, function(f) paste(deparse(f), collapse = "\n"), "")
  expect_identical(names(src)[grepl("system2?\\([^)]*aws|\"s3\", *\"ls\"|s3api", src)], character())
  # no function takes an `aws` binary (s3_list_all keeps the name, ignored, for its old callers)
  has_aws <- vapply(fns, function(f) "aws" %in% names(formals(f)), logical(1))
  expect_identical(names(fns)[has_aws], "s3_list_all")
  # no default argument names the retired bucket or AWS
  fm <- vapply(fns, function(f) paste(vapply(as.list(formals(f)), function(x) paste(deparse(x), collapse = " "), ""), collapse = " "), "")
  expect_identical(names(fm)[grepl("oceanmetrics\\.io-public|amazonaws", fm)], character())
  # the retired store is named by two documented constants and by no function body
  expect_identical(msens:::STORE_BUCKET_RETIRED, "s3://oceanmetrics.io-public")
  expect_identical(msens:::STORE_ORIGIN_RETIRED, "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public")
  expect_identical(names(src)[grepl("oceanmetrics\\.io-public", src)], character())
})

test_that("s3_list_all() is a deprecated shim over storage_list(): it never lists AWS and refuses a foreign bucket", {
  withr::local_options(msens.atlas_bucket = NULL); withr::local_envvar(MSENS_STORE_BUCKET = NA)
  local_mocked_bindings(storage_list = function(prefix, ...) data.frame(key = paste0(prefix, "/k"), size = 7, uploaded = "u", etag = "e"))
  expect_warning(d <- s3_list_all(prefix = "marine-atlas"), "storage_list")
  expect_identical(d, data.frame(key = "marine-atlas/k", size = 7))
  expect_warning(s3_list_all("s3://oceanmetrics.io-public", "marine-atlas"), "storage_list")     # the old default argument still lists the store
  expect_error(suppressWarnings(s3_list_all("s3://obis-maps", "sdm")), "lists the store only")
})
