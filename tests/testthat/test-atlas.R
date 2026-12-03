# atlas connection + views ----
# attach_atlas() must create the named views that the calc/score helpers reference by bare name
# (scores_for_pra -> tbl(con,"zone"|"zone_metric"|"metric"), species_for_cells -> "model_cell"|
# "taxon"|"cell"), so the whole read/score API composes off one connection. Regression guard for
# the gap where attach_atlas only set up httpfs and left those helpers unusable.

test_that("atlas_views errors without a configured base", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_error(atlas_views(con, base = NULL), "attach_atlas")
})

test_that("attach_atlas creates the composable view set + val->value alias (live release)", {
  skip_if_not_installed("duckdb")
  skip_if_offline("storage.oceanmetrics.io")

  con <- tryCatch(attach_atlas(anon = TRUE), error = function(e) skip(conditionMessage(e)))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con,
    "SELECT table_name FROM information_schema.tables WHERE table_schema = 'main'")$table_name
  expect_true(all(
    c("cell", "taxon", "dataset", "model", "metric", "cell_metric",
      "zone", "zone_cell", "zone_metric", "native_asset") %in% views))

  # scoring tables expose the `value` alias of `val` (apps/calc reference `value`)
  zm_cols <- DBI::dbGetQuery(con,
    "SELECT column_name FROM information_schema.columns WHERE table_name = 'zone_metric'")$column_name
  expect_true(all(c("val", "value") %in% zm_cols))
})

test_that("scores_for_pra composes off an attach_atlas connection (live release)", {
  skip_if_not_installed("duckdb")
  skip_if_offline("storage.oceanmetrics.io")

  con <- tryCatch(attach_atlas(anon = TRUE), error = function(e) skip(conditionMessage(e)))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  # pick any Program Area key present in the release, then score it
  pk <- DBI::dbGetQuery(con,
    "SELECT value FROM zone WHERE fld = 'programarea_key' LIMIT 1")$value
  skip_if(length(pk) == 0, "no program-area zones in release")

  sc <- scores_for_pra(con, pk)
  expect_s3_class(sc, "data.frame")
  expect_true(all(c("component", "score", "even") %in% names(sc)))
  expect_gt(nrow(sc), 0)
  expect_false("all" %in% sc$component)          # the aggregate row is dropped
})

# ---- 0.73.0: the release is read through the storage host; no s3:// glob, no credentials ----

test_that("model_cell_urls() builds one data_0.parquet URL per listed partition, sorted by mdl_id, a page of folders a request", {
  asked <- character()
  fetch <- function(url) { asked <<- c(asked, url)
    if (url == "https://h/marine-atlas/v9/serve/model_cell/")
      return(list(folders = list("mdl_id=35025/", "mdl_id=7/", "notes/"), objects = list(), cursor = "C"))
    if (url == "https://h/marine-atlas/v9/serve/model_cell/?cursor=C")
      return(list(folders = list("mdl_id=120/"), objects = list(list(key = "x", size = 1)), cursor = NULL))
    stop("HTTP 404 Not Found") }
  u <- model_cell_urls("https://h/marine-atlas/v9/", fetch = fetch, pace = 0)
  expect_identical(u, sprintf("https://h/marine-atlas/v9/serve/model_cell/mdl_id=%s/data_0.parquet", c("7", "120", "35025")))
  expect_length(asked, 2)                                            # two listing pages, never one request per partition
  expect_identical(model_cell_urls("https://h/marine-atlas/v0", fetch = fetch, pace = 0), character())   # no serve/model_cell: none
  # the publisher knows its partitions: no listing at all
  expect_identical(model_cell_urls("https://h/a/v1", mdl_ids = c(100000L, 3L, 3L)),
                   c("https://h/a/v1/serve/model_cell/mdl_id=3/data_0.parquet", "https://h/a/v1/serve/model_cell/mdl_id=100000/data_0.parquet"))
  expect_error(model_cell_urls("s3://bucket/marine-atlas/v9"), "https://")
  expect_error(model_cell_urls("https://h/a/v1", mdl_ids = c(1.5, 2)), "whole")
})

test_that("model_cell_view_sql(): a file list for HTTPS, a single glob otherwise, quotes refused", {
  expect_identical(model_cell_view_sql(c("https://h/a.parquet", "https://h/b.parquet")), paste0(
    "CREATE OR REPLACE VIEW model_cell AS\n",
    "  SELECT m.mdl_key, mc.mdl_id, mc.cell_id, mc.val, mc.val AS value\n",
    "  FROM read_parquet(['https://h/a.parquet', 'https://h/b.parquet'], hive_partitioning = true) mc JOIN model m USING (mdl_id)"))
  expect_match(model_cell_view_sql("/d/serve/model_cell/*/*.parquet", replace = FALSE),
               "^CREATE VIEW model_cell AS.*read_parquet\\('/d/serve/model_cell/\\*/\\*\\.parquet', hive_partitioning = true\\)")
  expect_error(model_cell_view_sql("x'); DROP TABLE model; --"), "without quotes")
  expect_error(model_cell_view_sql(character()), "without quotes")
})

# a tiny local release: the ten tables and a three-partition model_cell, laid out as the store lays them out
local_release <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env); dir.create(file.path(d, "tables"))
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  for (t in c("cell", "taxon", "dataset", "metric", "zone_cell", "native_asset"))
    DBI::dbExecute(con, sprintf("COPY (SELECT 1 AS id) TO '%s/tables/%s.parquet' (FORMAT PARQUET)", d, t))
  for (t in c("cell_metric", "zone_metric", "zone"))
    DBI::dbExecute(con, sprintf("COPY (SELECT 1 AS id, 0.5 AS val) TO '%s/tables/%s.parquet' (FORMAT PARQUET)", d, t))
  DBI::dbExecute(con, sprintf("COPY (SELECT * FROM (VALUES (1, 'am|a'), (2, 'bl|b'), (30, 'gm|c')) t(mdl_id, mdl_key)) TO '%s/tables/model.parquet' (FORMAT PARQUET)", d))
  for (id in c(1, 2, 30)) {
    p <- file.path(d, "serve", "model_cell", paste0("mdl_id=", id)); dir.create(p, recursive = TRUE)
    DBI::dbExecute(con, sprintf("COPY (SELECT %d AS cell_id, %f AS val) TO '%s/data_0.parquet' (FORMAT PARQUET)", id * 10L, id / 100, p))
  }
  d
}

test_that("atlas_views() over a file list: the ten tables, the value alias, and model_cell by mdl_key with the partition read from the path", {
  skip_if_not_installed("duckdb")
  d <- local_release()
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  files <- sprintf("%s/serve/model_cell/mdl_id=%d/data_0.parquet", d, c(1, 2, 30))
  local_mocked_bindings(model_cell_urls = function(base, mdl_ids = NULL, fetch = NULL, pace = 0.1) { expect_identical(base, d); files })
  atlas_views(con, base = d)
  v <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_schema = 'main'")$table_name
  expect_setequal(v, c("cell", "taxon", "dataset", "model", "metric", "cell_metric", "zone", "zone_cell", "zone_metric", "native_asset", "model_cell"))
  expect_equal(DBI::dbGetQuery(con, "SELECT value FROM zone_metric")$value, 0.5)
  expect_equal(DBI::dbGetQuery(con, "SELECT mdl_key, mdl_id, cell_id, value FROM model_cell ORDER BY mdl_id"),
               data.frame(mdl_key = c("am|a", "bl|b", "gm|c"), mdl_id = c(1, 2, 30), cell_id = c(10, 20, 300), value = c(0.01, 0.02, 0.30)),
               ignore_attr = TRUE)
  expect_equal(DBI::dbGetQuery(con, "SELECT cell_id FROM model_cell WHERE mdl_key = 'gm|c'")$cell_id, 300)
})

test_that("atlas_views(): anon skips model_cell without listing; a failed or empty listing warns and leaves the tables usable", {
  skip_if_not_installed("duckdb")
  d <- local_release()
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  local_mocked_bindings(model_cell_urls = function(...) stop("must not list"))
  expect_no_warning(atlas_views(con, base = d, anon = TRUE))
  has_mc <- function() "model_cell" %in% DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables")$table_name
  expect_false(has_mc())
  expect_warning(atlas_views(con, base = d), "model_cell view not created: the listing of .* failed: must not list")
  local_mocked_bindings(model_cell_urls = function(...) character())
  expect_warning(atlas_views(con, base = d), "no partition listed")
  expect_false(has_mc())
  expect_equal(DBI::dbGetQuery(con, "SELECT count(*) n FROM model")$n, 3)
  expect_error(atlas_views(DBI::dbConnect(duckdb::duckdb()), base = NULL), "attach_atlas")
})

test_that("attach_atlas(): the default reads through the storage host with no credentials and no s3:// path", {
  skip_if_not_installed("duckdb")
  withr::local_options(msens.atlas_bases = NULL); withr::local_envvar(MSENS_STORE_BASE = NA)
  sql <- character(); seen <- list()
  local_mocked_bindings(atlas_views = function(con, ...) { seen <<- list(base = attr(con, "atlas_base"), s3 = attr(con, "atlas_s3"), args = list(...)); invisible(con) })
  local_mocked_bindings(dbExecute = function(conn, statement, ...) { sql <<- c(sql, statement); 0L }, .package = "DBI")
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  out <- attach_atlas(con, version = "v11")
  expect_identical(attr(out, "atlas_base"), "https://storage.oceanmetrics.io/marine-atlas/v11")
  expect_null(attr(out, "atlas_s3"))
  expect_identical(seen$base, "https://storage.oceanmetrics.io/marine-atlas/v11")
  expect_identical(sql, "INSTALL httpfs; LOAD httpfs;")              # no aws extension, no secret, no s3 setting
  expect_identical(atlas_path(out, "tables", "taxon.parquet"), "https://storage.oceanmetrics.io/marine-atlas/v11/tables/taxon.parquet")
})

test_that("attach_atlas(bucket = ): the S3-compatible API is an explicit opt-in with its endpoint, region and secret", {
  skip_if_not_installed("duckdb")
  withr::local_options(msens.atlas_bases = NULL); withr::local_envvar(MSENS_STORE_BASE = NA, MSENS_S3_ENDPOINT = NA)
  sql <- character()
  local_mocked_bindings(atlas_views = function(con, ...) invisible(con))
  local_mocked_bindings(dbExecute = function(conn, statement, ...) { sql <<- c(sql, statement); 0L }, .package = "DBI")
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  out <- attach_atlas(con, version = "v11", bucket = "s3://oceanmetrics-io-public-enam/marine-atlas/", endpoint = "acct.r2.cloudflarestorage.com")
  expect_identical(attr(out, "atlas_s3"), "s3://oceanmetrics-io-public-enam/marine-atlas/v11")
  expect_identical(attr(out, "atlas_base"), "https://storage.oceanmetrics.io/marine-atlas/v11")   # the tables stay on HTTPS
  expect_true("SET s3_url_style='path'; SET s3_region='auto';" %in% sql)
  expect_true("SET s3_endpoint='acct.r2.cloudflarestorage.com';" %in% sql)
  expect_true(any(grepl("CREATE OR REPLACE SECRET atlas_s3 \\(TYPE s3, PROVIDER credential_chain, REGION 'auto', URL_STYLE 'path', ENDPOINT 'acct.r2.cloudflarestorage.com'\\)", sql)))
  sql <- character(); attach_atlas(con, version = "v11", bucket = "s3://b/marine-atlas", anon = TRUE)
  expect_false(any(grepl("SECRET|INSTALL aws", sql)))                # anon: no credentials even on the opt-in path
  expect_error(attach_atlas(con, bucket = "https://nope"), "s3://")
  expect_error(attach_atlas(con, bucket = "s3://b/x", endpoint = "h'; DROP"), "plain strings")
})

test_that("atlas_views(s3_base = ) reads model_cell by the opt-in glob and never lists the host", {
  skip_if_not_installed("duckdb")
  d <- local_release()
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  local_mocked_bindings(model_cell_urls = function(...) stop("must not list"))
  atlas_views(con, base = d, s3_base = d)                            # a local dir stands in for the s3:// base: same glob
  expect_equal(DBI::dbGetQuery(con, "SELECT count(*) n FROM model_cell")$n, 3)
})

test_that("attach_atlas reads model_cell through the storage host, one partition per model (live release)", {
  skip_if_not_installed("duckdb")
  skip_if_offline("storage.oceanmetrics.io")
  skip_on_cran()
  con <- tryCatch(suppressWarnings(attach_atlas()), error = function(e) skip(conditionMessage(e)))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_schema = 'main'")$table_name
  skip_if_not("model_cell" %in% views, "the host listing was not available")
  # a partition that exists: only merged models have cells, so `min(mdl_id) FROM model` may be a model without any
  id <- as.numeric(sub("^.*mdl_id=([0-9]+)/.*$", "\\1", model_cell_urls(attr(con, "atlas_base"))[1]))
  n  <- DBI::dbGetQuery(con, sprintf("SELECT count(*) n, count(DISTINCT mdl_key) k FROM model_cell WHERE mdl_id = %s", format(id, scientific = FALSE)))
  expect_gt(n$n, 0); expect_equal(as.numeric(n$k), 1)
})
