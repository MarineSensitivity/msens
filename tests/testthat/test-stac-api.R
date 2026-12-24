# Per-model Items for the searchable STAC API (workflows/publish_stac_api.qmd writes one Parquet
# file per dataset from stac_api_items_sql(); the API makes one Item per row, every column that
# is not a member of an Item becoming a property). A harvest found the Items it served were not
# documents of the sdm extension: `stac_extensions` was empty and six keys sat in the closed
# sdm: namespace that the extension does not define. These tests hold the rows to the schema,
# through stac_api_items(), which rebuilds the Item the API makes from a row.

# a release in miniature: a merged dataset, a suitability dataset, two mask layers
api_fx_con <- function(taxon_model = TRUE) {
  con <- DBI::dbConnect(duckdb::duckdb())
  ok  <- tryCatch({DBI::dbExecute(con, "LOAD spatial"); TRUE}, error = function(e) FALSE)
  if (!ok) { DBI::dbDisconnect(con, shutdown = TRUE); testthat::skip("the DuckDB spatial extension is not installed") }
  ds <- rbind(
    stac_golden_ds("ms_merge", NA_character_, "static", "MarineSensitivity", "merge", "Merged Model", "m", year_pub = 2025),
    stac_golden_ds("am", "suitability", "static", "AquaMaps", "am", "AquaMaps SDM", "a",
                   citation = "Kaschner et al. (2019) AquaMaps.", env = c(NA, "2019-01-01"), native_format = "raster"),
    stac_golden_ds("rng_iucn", "binary", "static", "IUCN", "iucn", "IUCN Range", "r",
                   citation = "IUCN Red List. Version 2025-2.", native_format = "vector", is_mask = TRUE),
    stac_golden_ds("ch_nmfs", "binary", "static", "NOAA NMFS", "ch", "NMFS Critical Habitat", "c", is_mask = TRUE))
  ds$sort_order <- seq_len(nrow(ds))
  DBI::dbWriteTable(con, "dataset", ds)
  url <- function(x) paste0("https://x.org/marine-atlas/", x)
  na  <- function(mdl_key, ds_key, mk, type, rep, f, box = c(-180, -60, 180, 80), rescale = c(1L, 100L), cm = "spectral_r")
    data.frame(ms_merge_key = mk, mdl_key = mdl_key, ds_key = ds_key, asset_type = type, representation = rep,
               asset_url = url(f), rescale_min = rescale[1], rescale_max = rescale[2], colormap = cm,
               xmin = box[1], ymin = box[2], xmax = box[3], ymax = box[4], stringsAsFactors = FALSE)
  DBI::dbWriteTable(con, "native_asset", rbind(
    na("am|Fis-1", "am", "ms_merge|WORMS:101", "cog", "model",  "cog/global05/aaaa.tif"),
    na("am|Fis-1", "am", "ms_merge|WORMS:101", "cog", "native", "native/am/bbbb.tif", box = c(-170.5, -50, 160, 70.25)),
    # no display hints recorded, a taxon without a common name
    na("am|Fis-2", "am", "ms_merge|WORMS:102", "cog", "model",  "cog/global05/cccc.tif", rescale = c(NA, NA), cm = NA),
    # no taxon row at all
    na("am|Fis-3", "am", "ms_merge|WORMS:999", "cog", "model",  "cog/global05/dddd.tif"),
    na("rng_iucn|10", "rng_iucn", "ms_merge|WORMS:101", "cog",     "model",  "cog/global05/eeee.tif"),
    na("rng_iucn|10", "rng_iucn", "ms_merge|WORMS:101", "pmtiles", "native", "native/rng_iucn/ffff.pmtiles"),
    na("ms_merge|WORMS:101", "ms_merge", "ms_merge|WORMS:101", "cog", "model", "cog/global05/1111.tif"),
    na("ms_merge|WORMS:102", "ms_merge", "ms_merge|WORMS:102", "cog", "model", "cog/global05/2222.tif"),
    na("ms_merge|BOTW:9",    "ms_merge", "ms_merge|BOTW:9",    "cog", "model", "cog/global05/3333.tif")))
  DBI::dbWriteTable(con, "taxon", data.frame(
    taxon_authority = c("worms", "worms", "botw"), taxon_id = c("101", "102", "9"),
    ms_merge_key    = c("ms_merge|WORMS:101", "ms_merge|WORMS:102", "ms_merge|BOTW:9"),
    scientific_name = c("Gadus morhua", "Lenisquilla lata", "Morus bassanus"),
    common_name     = c("Atlantic cod", NA, "Northern Gannet"),
    sp_cat          = c("fish", "invertebrate", "bird"), stringsAsFactors = FALSE))
  if (taxon_model) DBI::dbWriteTable(con, "taxon_model", data.frame(
    mdl_key      = c("am|Fis-1", "rng_iucn|10", "ch_nmfs|7", "am|Fis-2", "rng_iucn|11"),
    ds_key       = c("am", "rng_iucn", "ch_nmfs", "am", "rng_iucn"),
    ms_merge_key = c("ms_merge|WORMS:101", "ms_merge|WORMS:101", "ms_merge|WORMS:101", "ms_merge|WORMS:102", "ms_merge|BOTW:9"),
    stringsAsFactors = FALSE))
  con
}
api_fx_items <- function(con, ds_key, ...) {
  withr::local_options(msens.atlas_bases = NULL)
  stac_api_items(con, stac_api_items_sql(con, ds_key, stac_cfg("v11"), ...), paste0("msens-v11-", ds_key))
}
api_fx_valid <- function(item) stacsdm4r::sdm_validate(stacsdm4r::sdm_to_json(item), advice = FALSE)

WML <- "https://stac-extensions.github.io/web-map-links/v1.2.0/schema.json"
SDM <- "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"

test_that("an Item of the API declares the extension and carries exactly its dataset's block and its taxon", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  items <- api_fx_items(con, "am")
  expect_equal(names(items), c("am-Fis-1", "am-Fis-2", "am-Fis-3"))
  it <- items[["am-Fis-1"]]
  expect_equal(unclass(it$stac_extensions), c(WML, SDM))
  expect_identical(it$properties, list(
    datetime     = "2023-01-01T00:00:00",
    mdl_key      = "am|Fis-1",
    ms_merge_key = "ms_merge|WORMS:101",
    ds_key       = "am",
    `sdm:response_type`     = "suitability",
    `sdm:method`            = "env_envelope",
    `sdm:source_authority`  = "AquaMaps",
    `sdm:temporal_interval` = "static",
    `sdm:value_unit`        = "percent",
    `sdm:value_range`       = list(0, 100),
    `sdm:env_datetime`      = list(NULL, "2019-01-01T00:00:00Z"),
    `sdm:taxon`             = list(scientific_name = "Gadus morhua", common_name = "Atlantic cod",
                                   authorities = list(worms = 101L), group = "fish")))
  expect_equal(it$collection, "msens-v11-am")
  # the envelope of the model's files
  expect_equal(unclass(it$bbox), c(-180, -60, 180, 80))
  expect_equal(it$geometry$type, "Polygon")
})

test_that("the sdm: block of every Item is the one the static catalog gives its dataset", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  withr::local_options(msens.atlas_bases = NULL)
  cfg <- stac_cfg("v11")
  for (k in c("am", "rng_iucn", "ms_merge")) {
    ds     <- DBI::dbGetQuery(con, sprintf("SELECT * FROM dataset WHERE ds_key = '%s'", k))
    static <- jsonlite::fromJSON(msens:::.stac_json(stac_model_cell_item(ds, cfg)), simplifyVector = FALSE)$properties
    static <- static[grepl("^sdm:", names(static)) & !names(static) %in% c("sdm:areas", "sdm:reviews")]
    expect_gte(length(static), 4)
    for (it in api_fx_items(con, k)) {
      own <- it$properties[setdiff(grep("^sdm:", names(it$properties), value = TRUE), c("sdm:taxon", "sdm:areas", "sdm:reviews"))]
      expect_equal(own, static, info = it$id)
    }
  }
})

test_that("every Item is valid against the schema of the version asked for", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  for (k in c("am", "rng_iucn", "ms_merge")) {
    for (it in api_fx_items(con, k)) {
      v <- api_fx_valid(it)
      expect_true(v$ok, info = paste(it$id, paste(v$errors$pointer, v$errors$message, collapse = "; ")))
      expect_equal(v$schema, "sdm-1.1.0")
    }
    for (it in api_fx_items(con, k, sdm_version = "1.0.0")) {
      v <- api_fx_valid(it)
      expect_true(v$ok, info = it$id); expect_equal(v$schema, "sdm-1.0.0")
      expect_false(any(c("sdm:areas", "sdm:reviews") %in% names(it$properties)))
    }
  }
})

test_that("REGRESSION: the six keys the extension does not define are gone from the sdm: namespace", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  gone <- paste0("sdm:", c("scientific_name", "common_name", "sp_cat", "rescale_min", "rescale_max", "colormap"))
  ok   <- paste0("sdm:", c("response_type", "method", "source_authority", "temporal_interval", "value_unit",
                           "value_range", "climatological", "method_detail", "env_datetime", "taxon", "areas", "reviews"))
  for (k in c("am", "rng_iucn", "ms_merge")) {
    sql  <- stac_api_items_sql(con, k, stac_cfg("v11"), areas = stac_golden_areas(), reviews = stac_golden_reviews())
    cols <- names(DBI::dbGetQuery(con, sprintf("SELECT * EXCLUDE (geometry) FROM (%s) LIMIT 0", sql)))
    expect_false(any(gone %in% cols), info = k)
    expect_true(all(grep("^sdm:", cols, value = TRUE) %in% ok), info = k)
    # the members of an Item the API reads by name, and the three keys that were always there
    expect_true(all(c("id", "bbox", "stac_extensions", "assets", "links", "datetime", "mdl_key", "ms_merge_key", "ds_key") %in% cols))
  }
  # held as it was served (no identifier, the six keys), an Item is refused by the validator
  old <- api_fx_items(con, "am")[[1]]
  old$stac_extensions <- I(character()); old$properties[["sdm:colormap"]] <- "spectral_r"
  expect_false(api_fx_valid(old)$ok)
})

test_that("the taxon holds only what the taxon table has: no common name, another authority, no row", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  am <- api_fx_items(con, "am")
  expect_identical(am[["am-Fis-2"]]$properties[["sdm:taxon"]],
                   list(scientific_name = "Lenisquilla lata", authorities = list(worms = 102L), group = "invertebrate"))
  expect_false("sdm:taxon" %in% names(am[["am-Fis-3"]]$properties))            # no taxon row: no taxon
  expect_true(api_fx_valid(am[["am-Fis-3"]])$ok)
  mm <- api_fx_items(con, "ms_merge")
  expect_identical(mm[["ms_merge-BOTW-9"]]$properties[["sdm:taxon"]],
                   list(scientific_name = "Morus bassanus", common_name = "Northern Gannet",
                        authorities = list(botw = 9L), group = "bird"))
  # an authority the schema does not list, or an id that is not a whole number: no authorities
  DBI::dbExecute(con, "UPDATE taxon SET taxon_authority = 'ncbi' WHERE taxon_id = '101'")
  DBI::dbExecute(con, "UPDATE taxon SET taxon_id = 'urn:x:102' WHERE taxon_id = '102'")
  am <- api_fx_items(con, "am")
  expect_identical(am[["am-Fis-1"]]$properties[["sdm:taxon"]],
                   list(scientific_name = "Gadus morhua", common_name = "Atlantic cod", group = "fish"))
  expect_null(am[["am-Fis-2"]]$properties[["sdm:taxon"]]$authorities)
  expect_true(all(vapply(am, function(it) api_fx_valid(it)$ok, NA)))
})

test_that("display hints are web-map-links links built like cog_tile_url(), one pair per COG, never properties", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  withr::local_options(msens.atlas_bases = NULL)
  am  <- api_fx_items(con, "am")
  lk  <- am[["am-Fis-1"]]$links
  expect_equal(vapply(lk, `[[`, "", "rel"), c("xyz", "tilejson", "xyz", "tilejson"))    # model, then native
  u_m <- "https://x.org/marine-atlas/cog/global05/aaaa.tif"; u_n <- "https://x.org/marine-atlas/native/am/bbbb.tif"
  expect_equal(lk[[1]]$href, cog_tile_url(u_m, colormap = "spectral_r", rescale = c(1, 100)))
  expect_equal(lk[[3]]$href, cog_tile_url(u_n, colormap = "spectral_r", rescale = c(1, 100)))
  expect_equal(lk[[1]]$href, paste0("https://titiler-v8.marinesensitivity.org/cog/tiles/WebMercatorQuad/{z}/{x}/{y}.png",
                                    "?url=https%3A%2F%2Fx.org%2Fmarine-atlas%2Fcog%2Fglobal05%2Faaaa.tif",
                                    "&colormap_name=spectral_r&rescale=1,100"))
  # the TileJSON of the same file, as the static catalog derives it from the tile URL
  expect_equal(lk[[2]]$href, sub("/tiles/([^/]+)/\\{z\\}/\\{x\\}/\\{y\\}\\.png", "/\\1/tilejson.json", lk[[1]]$href))
  expect_equal(lk[[1]]$type, "image/png"); expect_equal(lk[[2]]$type, "application/json")
  expect_match(lk[[3]]$title, "the native asset", fixed = TRUE)
  # hints that are not recorded are not made up
  expect_equal(am[["am-Fis-2"]]$links[[1]]$href, paste0(
    "https://titiler-v8.marinesensitivity.org/cog/tiles/WebMercatorQuad/{z}/{x}/{y}.png",
    "?url=https%3A%2F%2Fx.org%2Fmarine-atlas%2Fcog%2Fglobal05%2Fcccc.tif"))
  # nothing about display among the properties, under any prefix
  expect_false(any(grepl("rescale|colormap", names(am[["am-Fis-1"]]$properties))))
  # another titiler
  alt <- stac_api_items(con, stac_api_items_sql(con, "am", stac_cfg("v11"), titiler = "https://t.example.org/"), "c")
  expect_match(alt[[1]]$links[[1]]$href, "^https://t\\.example\\.org/cog/tiles/")
})

test_that("an asset's media type follows asset_type: a PMTiles file is not a GeoTIFF and has no tile link", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  it <- api_fx_items(con, "rng_iucn")[["rng_iucn-10"]]
  expect_equal(names(it$assets), c("model", "native"))
  expect_equal(it$assets$model$type, "image/tiff; application=geotiff; profile=cloud-optimized")
  expect_equal(it$assets$native$type, "application/vnd.pmtiles")
  expect_equal(it$assets$native$href, "https://x.org/marine-atlas/native/rng_iucn/ffff.pmtiles")
  expect_equal(it$assets$model$roles, list("data", "visual"))
  expect_length(it$links, 2)                                                   # the COG's pair only
  expect_false(any(grepl("pmtiles", vapply(it$links, `[[`, "", "href"))))
  expect_identical(it$properties[["sdm:value_range"]], list(0, 1))            # the nominal domain of a range
  # a release whose native_asset has no asset_type column: every file is a COG, as before
  DBI::dbExecute(con, "ALTER TABLE native_asset DROP COLUMN asset_type")
  expect_equal(api_fx_items(con, "am")[[1]]$assets$model$type, "image/tiff; application=geotiff; profile=cloud-optimized")
})

test_that("a merged model names the mask layers its own taxon has, and only those", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  mm  <- api_fx_items(con, "ms_merge")
  a   <- mm[["ms_merge-WORMS-101"]]$properties[["sdm:areas"]]
  expect_equal(vapply(a, `[[`, "", "scheme"), c("iucn_range", "critical_habitat"))   # dataset order
  expect_identical(a[[1]], list(
    roles = list("mask"), title = "IUCN Range",
    description = paste("Mask layer of the merged model (is_mask in the release's dataset table): the merged surface of a",
                        "taxon that has a surface in this dataset is kept only inside the taxon's mask layers."),
    scheme = "iucn_range", href = "https://file.marinesensitivity.org/stac/v11/rng_iucn/collection.json",
    citation = "IUCN Red List. Version 2025-2."))
  expect_false("citation" %in% names(a[[2]]))                                 # none recorded for that dataset
  expect_equal(vapply(mm[["ms_merge-BOTW-9"]]$properties[["sdm:areas"]], `[[`, "", "scheme"), "iucn_range")
  expect_false("sdm:areas" %in% names(mm[["ms_merge-WORMS-102"]]$properties))  # suitability only: not masked
  # the mask layers are areas of the merged model, not of its inputs
  expect_false(any(vapply(api_fx_items(con, "am"), function(it) "sdm:areas" %in% names(it$properties), NA)))
  expect_true(all(vapply(mm, function(it) api_fx_valid(it)$ok, NA)))

  # without taxon_model the release does not say which model a layer masks: none is claimed
  con2 <- api_fx_con(taxon_model = FALSE); on.exit(DBI::dbDisconnect(con2, shutdown = TRUE), add = TRUE)
  expect_false(any(vapply(api_fx_items(con2, "ms_merge"), function(it) "sdm:areas" %in% names(it$properties), NA)))
})

test_that("supplied areas and reviews: a dataset's rows on every model, a model's rows on that model", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  am  <- api_fx_items(con, "am", areas = stac_golden_areas(), reviews = stac_golden_reviews())
  fao <- list(roles = list("mask"), title = "FAO major fishing areas of the species", scheme = "fao_areas",
              gazetteer = "https://example.org/places", ids = list(27L, 34L),
              citation = "FAO (2020) Major fishing areas. https://example.org/fao")
  expect_identical(am[["am-Fis-2"]]$properties[["sdm:areas"]], list(fao))
  expect_identical(am[["am-Fis-1"]]$properties[["sdm:areas"]], list(
    fao, list(roles = list("mask"), title = "Regional patch", scheme = "patch", href = "https://example.org/patch.geojson")))
  expect_identical(am[["am-Fis-2"]]$properties[["sdm:reviews"]], list(list(
    reviewer = list(id = "https://example.org/reviewers/7", affiliation = "Example Institute"),
    date = "2026-11-20", rating = 4L, comment = "Core range is right.", version = "v11")))
  expect_identical(am[["am-Fis-1"]]$properties[["sdm:reviews"]][[2]], list(
    reviewer = list(id = "https://example.org/reviewers/8"), date = "2026-11-21", rating = 2L,
    comment = "Too far north.", version = "v11"))
  expect_true(all(vapply(am, function(it) api_fx_valid(it)$ok, NA)))
  # identifiers that are not all whole numbers are all written as text
  txt <- api_fx_items(con, "am", areas = data.frame(ds_key = "am", roles = "mask", gazetteer = "https://example.org/places",
                                                    ids = c("27;34", "marine_realms:3")))
  expect_identical(lapply(txt[[1]]$properties[["sdm:areas"]], `[[`, "ids"), list(list("27", "34"), list("marine_realms:3")))
  expect_true(api_fx_valid(txt[[1]])$ok)
  # a quote in the text is data, not SQL
  q <- api_fx_items(con, "am", areas = data.frame(ds_key = "am", roles = "mask", title = "the species' range; DROP"))
  expect_equal(q[[1]]$properties[["sdm:areas"]][[1]]$title, "the species' range; DROP")
  # 1.0.0 has neither field
  expect_error(stac_api_items_sql(con, "am", stac_cfg("v11"), sdm_version = "1.0.0", areas = stac_golden_areas()),
               "need sdm_version = \"1.1.0\"", fixed = TRUE)
})

test_that("REGRESSION: an absent list is an empty list in the row, never NULL, and the Item does not carry it", {
  # the API's own builder (create_stac_item) drops an empty list but serves a NULL list as a missing
  # value of its data frame (found by running it on the v11 files: `"sdm:areas": NA`, not serialisable)
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  nulls <- function(ds_key, ...) {
    sql  <- stac_api_items_sql(con, ds_key, stac_cfg("v11"), ...)
    cols <- DBI::dbGetQuery(con, paste("DESCRIBE", sql))$column_name
    q    <- paste(sprintf('count(*) FILTER (WHERE "%s" IS NULL) AS "%s"', cols, cols), collapse = ", ")
    r    <- unlist(DBI::dbGetQuery(con, sprintf("SELECT %s FROM (%s)", q, sql)))
    r[r > 0]
  }
  d <- DBI::dbGetQuery(con, sprintf(
    'SELECT mdl_key, len("sdm:areas") AS n_areas, len(links) AS n_links FROM (%s) ORDER BY mdl_key',
    stac_api_items_sql(con, "ms_merge", stac_cfg("v11"))))
  expect_equal(d$mdl_key, c("ms_merge|BOTW:9", "ms_merge|WORMS:101", "ms_merge|WORMS:102"))
  expect_equal(as.integer(d$n_areas), c(1L, 2L, 0L))
  expect_equal(as.integer(d$n_links), c(2L, 2L, 2L))
  expect_length(nulls("ms_merge"), 0)
  expect_length(nulls("rng_iucn"), 0)
  expect_length(nulls("ms_merge", reviews = data.frame(
    ds_key = "ms_merge", mdl_key = "ms_merge|WORMS:101", reviewer_id = "https://example.org/reviewers/7",
    date = "2026-01-15", rating = 4L)), 0)
  # the one NULL the rows can hold: the taxon of a model that has no row in the taxon table
  expect_equal(nulls("am"), c(`sdm:taxon` = 1))
  # an Item whose only file is a PMTiles has no tile link: an empty list, not NULL
  DBI::dbExecute(con, "DELETE FROM native_asset WHERE mdl_key = 'rng_iucn|10' AND asset_type = 'cog'")
  expect_length(nulls("rng_iucn"), 0)
  expect_equal(DBI::dbGetQuery(con, sprintf("SELECT len(links) AS n FROM (%s)",
    stac_api_items_sql(con, "rng_iucn", stac_cfg("v11"))))$n, 0)
  it <- api_fx_items(con, "rng_iucn")[[1]]
  expect_length(it$links, 0)
  expect_true(api_fx_valid(it)$ok)
  # and the rebuilt Item carries no empty sdm:areas
  expect_false("sdm:areas" %in% names(api_fx_items(con, "ms_merge")[["ms_merge-WORMS-102"]]$properties))
})

test_that("stac_api_items_sql refuses a release it cannot describe", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  cfg <- stac_cfg("v11")
  expect_error(stac_api_items_sql(con, "nope", cfg), "dataset has 0 rows for ds_key 'nope'")
  expect_error(stac_api_items_sql(con, c("am", "bl"), cfg), "one dataset key")
  # a dataset whose block the schema refuses stops here, before anything is written
  DBI::dbExecute(con, "UPDATE dataset SET temporal_res = 'weekly' WHERE ds_key = 'am'")
  expect_error(stac_api_items_sql(con, "am", cfg), class = "sdm_invalid")
  DBI::dbExecute(con, "ALTER TABLE native_asset DROP COLUMN asset_url")
  expect_error(stac_api_items_sql(con, "rng_iucn", cfg), "native_asset lacks: asset_url")
})

test_that("the Parquet file the API reads gives the same Items as the SELECT, with the column types it needs", {
  con <- api_fx_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  pq  <- tempfile(fileext = ".parquet"); on.exit(unlink(pq), add = TRUE)
  sql <- stac_api_items_sql(con, "ms_merge", stac_cfg("v11"))
  DBI::dbExecute(con, sprintf("COPY (%s) TO '%s' (FORMAT PARQUET)", sql, pq))
  expect_identical(stac_api_items(con, pq, "msens-v11-ms_merge"), stac_api_items(con, sql, "msens-v11-ms_merge"))
  expect_length(stac_api_items(con, pq, "msens-v11-ms_merge", limit = 2), 2)
  sch <- DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", pq))
  type <- function(k) sch$column_type[sch$column_name == k]
  expect_equal(type("geometry"), "BLOB"); expect_equal(type("bbox"), "DOUBLE[]")
  expect_match(type("assets"), "^MAP"); expect_equal(type("stac_extensions"), "VARCHAR[]")
  expect_match(type("links"), "^STRUCT\\(rel VARCHAR, href VARCHAR, \"type\" VARCHAR, title VARCHAR\\)\\[\\]$")
  # geometry is the WKB of the bbox envelope
  g <- DBI::dbGetQuery(con, sprintf("SELECT ST_AsText(ST_GeomFromWKB(geometry)) g FROM read_parquet('%s') LIMIT 1", pq))$g
  expect_equal(g, "POLYGON ((-180 -60, -180 80, 180 80, 180 -60, -180 -60))")
})
