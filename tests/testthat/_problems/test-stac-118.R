# Extracted from test-stac.R:118

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "msens", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
stac_fixture_con <- function(legacy, native_asset = FALSE) {
  con <- DBI::dbConnect(duckdb::duckdb())
  ds  <- data.frame(
    ds_key = c("ms_merge", "am_0.05"), name_short = c("merge", "am"),
    name_display = c("Merged models", "AquaMaps"), description = c("merged", "suitability"),
    response_type = c("suitability", "suitability"), temporal_res = c("static", "static"),
    source_broad = c("MarineSensitivity", "AquaMaps"), citation = NA_character_,
    year_pub = c(2026L, 2019L), sort_order = 1:2,
    date_obs_beg = as.Date(NA), date_obs_end = as.Date(NA),
    date_env_beg = as.Date(NA), date_env_end = as.Date(NA), stringsAsFactors = FALSE)
  if (!legacy) {
    ds$native_format <- c(NA_character_, "raster")
    # a vector dataset beside the raster one
    ds <- rbind(ds, transform(ds[2, ], ds_key = "rng_iucn", name_short = "iucn",
                              name_display = "IUCN ranges", sort_order = 3L, native_format = "vector"))
  }
  DBI::dbWriteTable(con, "dataset", ds)
  mdl <- if (legacy)
    data.frame(mdl_seq = c(54241L, 100L), ds_key = c("ms_merge", "am_0.05"), time_period = NA_character_)
  else
    data.frame(mdl_key = c("ms_merge|WORMS:137209", "am|Fis-1", "rng_iucn|1"),
               ds_key  = c("ms_merge", "am_0.05", "rng_iucn"))
  DBI::dbWriteTable(con, "model", mdl)
  # the release's pointer table, when it publishes one (v7, v7b, v8, v9; not v1-v6)
  if (native_asset) DBI::dbWriteTable(con, "native_asset", data.frame(
    mdl_key = "am|Fis-1", ds_key = "am_0.05", asset_type = "cog", representation = "native",
    asset_url = "https://x.org/marine-atlas/native/am_0.05/3004e503c8824a67.tif"))
  con
}
read_item <- function(d, ver, ds) jsonlite::fromJSON(
  file.path(d, ver, ds, sprintf("msens-%s-%s-model_cell.json", ver, ds)), simplifyVector = FALSE)
stac_asset_hrefs <- function(d, ver) {
  f <- list.files(file.path(d, ver), "-model_cell\\.json$", recursive = TRUE, full.names = TRUE)
  unlist(lapply(f, function(x) vapply(
    jsonlite::fromJSON(x, simplifyVector = FALSE)$assets, `[[`, "", "href")))
}
old_assets <- c("native_asset", "cog_native", "cog_model", "pmtiles_native")

# test -------------------------------------------------------------------------
con <- stac_fixture_con(legacy = FALSE, native_asset = TRUE)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
d   <- tempfile("stac_")
on.exit(unlink(d, recursive = TRUE), add = TRUE)
expect_no_error(stac_build("v9", dir_out = d, con = con))
for (k in c("am_0.05", "rng_iucn")) {            # raster, vector
    a  <- read_item(d, "v9", k)$assets
    na <- a[["native_asset"]]
    expect_equal(sum(names(a) == "native_asset"), 1L, info = k)
    expect_equal(na$href, "https://storage.oceanmetrics.io/marine-atlas/v9/tables/native_asset.parquet", info = k)
    expect_equal(na$type, "application/vnd.apache.parquet", info = k)
    expect_equal(unlist(na$roles), c("metadata", "index"), info = k)
    expect_match(na$title, k, fixed = TRUE)         # tells the reader which ds_key to filter on
    expect_true(all(c("mdl_key", "ds_key", "representation", "asset_type", "asset_url") %in%
                    vapply(na$`table:columns`, `[[`, "", "name")), info = k)
    # the old per-directory assets are gone
    expect_false(any(c("cog_native", "cog_model", "pmtiles_native") %in% names(a)), info = k)
  }
