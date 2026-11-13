# The bucket denies anonymous ListBucket (verified: 403), so a browser sees only
# what a generated index.html tells it. The cost of this index is the number of
# PAGES, not objects: a directory of 20,000 files is one page, while a tree of
# 17,765 Hive partition DIRECTORIES would be 17,765 pages nobody reads.

# the generator is retired (the storage host lists folders itself, 2026-11-13); its golden pages name the S3 origin
local_s3_origin <- function(env = parent.frame())
  withr::local_envvar(MSENS_STORE_BASE = "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public", .local_envir = env)

objs <- function(extra = NULL) rbind(data.frame(
  key = c("marine-atlas/latest.txt",
          "marine-atlas/versions.json",
          "marine-atlas/",                                   # 0-byte dir marker
          "marine-atlas/v8/manifest.json",
          "marine-atlas/v8/tables/taxon.parquet",
          "marine-atlas/v8/tables/zone.parquet",
          "marine-atlas/cog/global05/abc.tif",
          "marine-atlas/cog/global05/def.tif",
          "marine-atlas/index.html"),                        # our own page
  size = c(3, 1200, 0, 4000, 5e6, 2e6, 3e5, 3e5, 999),
  stringsAsFactors = FALSE), extra)

# a Hive tree: many partition DIRECTORIES, one file each
hive <- function(n) data.frame(
  key = sprintf("marine-atlas/v8/serve/model_cell/mdl_id=%d/data_0.parquet", seq_len(n)),
  size = 1e6, stringsAsFactors = FALSE)

test_that("a directory of many FILES is browsable - it is only one page", {
  local_s3_origin()
  ix <- build_storage_index(objs())
  expect_true("marine-atlas/cog/index.html" %in% ix$key)
  expect_true("marine-atlas/cog/global05/index.html" %in% ix$key)
  # and it links, rather than being labelled unbrowsable
  cog <- ix$html[ix$key == "marine-atlas/cog/index.html"]
  expect_match(cog, "href='[^']*/marine-atlas/cog/global05/'")
  expect_false(grepl("not browsable", cog))
})

test_that("a tree of many DIRECTORIES is listed but not expanded", {
  local_s3_origin()
  ix <- build_storage_index(objs(hive(600)), max_child_dirs = 500)
  expect_false(any(grepl("mdl_id=", ix$key)))          # no page PER partition
  # ...but the crowded directory itself IS browsable: one page listing them all
  expect_true("marine-atlas/v8/serve/model_cell/index.html" %in% ix$key)
  mc <- ix$html[ix$key == "marine-atlas/v8/serve/model_cell/index.html"]
  expect_match(mc, "mdl_id=1/")
  # each partition holds exactly one object, so it links STRAIGHT to the file
  expect_match(mc, "amazonaws[^']*mdl_id=1/data_0\\.parquet")
  # and `serve/` still links down into it
  expect_match(ix$html[ix$key == "marine-atlas/v8/serve/index.html"],
               "href='[^']*/serve/model_cell/'")
})

test_that("a multi-file directory under a crowded parent is labelled, not dead-linked", {
  local_s3_origin()
  multi <- rbind(hive(600), data.frame(
    key = c("marine-atlas/v8/serve/model_cell/mdl_id=1/data_1.parquet"),
    size = 1e6, stringsAsFactors = FALSE))
  ix <- build_storage_index(objs(multi), max_child_dirs = 500)
  mc <- ix$html[ix$key == "marine-atlas/v8/serve/model_cell/index.html"]
  expect_match(mc, "partitioned data")
})

test_that("a tree just under the threshold IS expanded", {
  local_s3_origin()
  ix <- build_storage_index(objs(hive(3)), max_child_dirs = 500)
  expect_true("marine-atlas/v8/serve/model_cell/mdl_id=1/index.html" %in% ix$key)
})

test_that("generated pages and directory markers are never indexed", {
  local_s3_origin()
  ix <- build_storage_index(objs())
  expect_false(any(grepl("index\\.html</a>", ix$html)))
  root <- ix$html[ix$key == "marine-atlas/index.html"]
  expect_false(grepl("<td><a[^>]*></a></td>", root))    # no blank-name row
})

test_that("huge directories are capped with an explicit note", {
  local_s3_origin()
  many <- data.frame(key = sprintf("marine-atlas/native/am/f%04d.tif", 1:50),
                     size = 1e5, stringsAsFactors = FALSE)
  ix <- build_storage_index(objs(many), max_rows = 10)
  am <- ix$html[ix$key == "marine-atlas/native/am/index.html"]
  expect_match(am, "showing 10 of 50 entries")
})

test_that("folder links go to the browse host, file links to the object host", {
  local_s3_origin()
  ix <- build_storage_index(objs())
  root <- ix$html[ix$key == "marine-atlas/index.html"]
  expect_match(root, "https://storage\\.marinesensitivity\\.org/marine-atlas/v8/")
  expect_match(root, "amazonaws\\.com/oceanmetrics\\.io-public/marine-atlas/latest\\.txt")
})

test_that("pages are self-contained and empty input is not an error", {
  local_s3_origin()
  h <- storage_page("t", "s", "<p>x</p>", "c")
  expect_match(h, "<style>")
  expect_false(grepl("<link[^>]+stylesheet", h))
  expect_equal(nrow(build_storage_index(data.frame(key = character(), size = numeric()))), 0L)
})

# ---- ga4 snippet -------------------------------------------------------------

test_that("ga4_id = NULL leaves the page byte-identical to what 0.50.0 emitted", {
  local_s3_origin()
  tmp <- tempfile(); on.exit(unlink(tmp))
  md5 <- function(x) { writeBin(charToRaw(x), tmp); unname(tools::md5sum(tmp)) }
  # digests recorded from the pre-ga4_id code
  expect_identical(md5(storage_page("t", "s", "<p>b</p>", "c")), "70536b549ea3ef028620bb8c9b3c2a25")
  ix <- build_storage_index(data.frame(key = c("a/b/c.tif", "d.json", "a/e.parquet"), size = c(1, 2, 3)))
  expect_identical(md5(paste(ix$key, ix$html, collapse = "|")), "a31e9181658f6a6fc33654c4cd338e1e")
  expect_false(grepl("gtag|googletagmanager", storage_page("t")))
})

test_that("ga4_id adds the gtag snippet with content_group 'storage'", {
  local_s3_origin()
  pg <- storage_page("t", ga4_id = "G-TEST123")
  expect_match(pg, "googletagmanager.com/gtag/js?id=G-TEST123", fixed = TRUE)
  expect_match(pg, "gtag('config','G-TEST123',{content_group:'storage'})", fixed = TRUE)
  # inside <head>, before the title
  expect_lt(regexpr("gtag", pg), regexpr("<title>", pg))
  expect_error(storage_page("t", ga4_id = "G-X'><script>"))
  # build_storage_index passes it to every page
  ix <- build_storage_index(objs(), ga4_id = "G-TEST123")
  expect_true(all(grepl("content_group:'storage'", ix$html, fixed = TRUE)))
})

# ---- linking rule (regression): files -> object store, folders -> browse host --

test_that("file links use obj_url; folder and breadcrumb links use site_url", {
  local_s3_origin()
  site <- "https://site.test"; obj <- "https://obj.test/bucket"
  o <- data.frame(
    key  = c("top.json",                                  # a file at the root
             "marine-atlas/v8/tables/taxon.parquet",      # nested dirs
             "marine-atlas/v8/manifest.json",
             sprintf("marine-atlas/serve/model_cell/mdl_id=%d/data_0.parquet", 1:3),
             "marine-atlas/serve/model_cell/mdl_id=9/a.parquet",   # a partition with
             "marine-atlas/serve/model_cell/mdl_id=9/b.parquet"),  # two objects
    size = 100, stringsAsFactors = FALSE)
  ix <- build_storage_index(o, site_url = site, obj_url = obj, max_child_dirs = 2L)

  # the crowded directory is collapsed: no page per partition
  expect_false(any(grepl("mdl_id=", ix$key)))
  expect_true("marine-atlas/serve/model_cell/index.html" %in% ix$key)

  hrefs <- unlist(lapply(ix$html, function(h) {
    m <- regmatches(h, gregexpr("href='[^']*'", h))[[1]]
    sub("^href='(.*)'$", "\\1", m)
  }))
  folder <- grepl("/$", hrefs)
  # every folder / crumb link is on the browse host, and only there
  expect_true(length(hrefs[folder]) > 0)
  expect_true(all(startsWith(hrefs[folder], site)))
  # every file link (incl. the single-object partition linked straight to its object)
  # is on the object store; none is on the browse host
  expect_true(all(startsWith(hrefs[!folder], obj)))
  expect_false(any(startsWith(hrefs[!folder], site)))
  # and each object is reachable under its exact key
  expect_true(all(c(paste0(obj, "/top.json"),
                    paste0(obj, "/marine-atlas/v8/tables/taxon.parquet"),
                    paste0(obj, "/marine-atlas/serve/model_cell/mdl_id=1/data_0.parquet")) %in% hrefs))
  # the root file is linked from the root page, the two-object partition is not linked at all
  root <- ix$html[ix$key == "index.html"]
  expect_match(root, paste0("href='", obj, "/top.json'"), fixed = TRUE)
  mc <- ix$html[ix$key == "marine-atlas/serve/model_cell/index.html"]
  expect_false(grepl("mdl_id=9/'", mc, fixed = TRUE))
  expect_false(grepl(paste0(site, "/marine-atlas/serve/model_cell/mdl_id"), mc, fixed = TRUE))
})
