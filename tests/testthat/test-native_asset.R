# native_asset_backfill(): a v8-shaped native_asset for a model_asset-only release ----

ref_row <- function(key, type = "cog", rep = "native", url = paste0("https://x.invalid/", key),
                    layer = NA_character_, bbox = c(-180, 180, -10, 10)) data.frame(
  ms_merge_key = "ms_merge|WORMS:1", mdl_key = key, ds_key = sub("\\|.*$", "", key),
  asset_type = type, representation = rep, asset_url = url, rescale_min = 1L, rescale_max = 100L,
  colormap = "spectral_r", xmin = bbox[1], xmax = bbox[2], ymin = bbox[3], ymax = bbox[4],
  source_layer = layer, stringsAsFactors = FALSE)

fx_ma <- data.frame(mdl_seq = c(10L, 20L, 30L, 40L, 50L),
  ds_key = c("am", "bl", "rng_iucn", "ms_merge", "ch_nmfs"),
  cog_url = paste0("https://x.invalid/cog/", 1:5, ".tif"), stringsAsFactors = FALSE)
fx_xw <- data.frame(mdl_seq = c(10L, 20L, 30L, 40L, 50L),
  mdl_key = c("am|Fis-1", "bl|bl:777", "rng_iucn|rng_iucn:Zus aus", "ms_merge|WORMS:1",
              "ch_nmfs|ch_nmfs:Acropora palmata"), stringsAsFactors = FALSE)
fx_ref <- rbind(
  ref_row("am|Fis-1"),
  ref_row("bl|777", "pmtiles", layer = "bl", bbox = c(1, 2, 3, 4)),
  ref_row("ch_nmfs|Acropora_palmata", "pmtiles", layer = "ch_nmfs"),
  ref_row("am|Fis-1", "cog", "model"),                     # a v8 model row: never copied
  ref_row("ms_merge|WORMS:1", "cog", "model"))

H16 <- "0123456789abcdef"; H16b <- "fedcba9876543210"
fx_store <- data.frame(
  asset_url = c("https://x.invalid/am|Fis-1", "https://x.invalid/bl|777",
                "https://x.invalid/ch_nmfs|Acropora_palmata"),
  hash = c(H16b, H16, H16b), stringsAsFactors = FALSE)
B <- "https://s3.example/marine-atlas"; P <- "https://files.example/pmtiles"

test_that("native_key / native_url lay out the unversioned store, COGs AND PMTiles on S3", {
  expect_equal(native_key("am", H16b), paste0("native/am/", H16b, ".tif"))
  expect_equal(native_key("bl", H16, "pmtiles"), paste0("native/bl/", H16, ".pmtiles"))
  expect_equal(native_url("am", H16b, base = B), paste0(B, "/native/am/", H16b, ".tif"))
  # 0.47.0: PMTiles default to the S3 store (the file host is no longer the default home)
  expect_equal(native_url("bl", H16, "pmtiles", base = B), paste0(B, "/native/bl/", H16, ".pmtiles"))
  expect_false(grepl("file.marinesensitivity.org", native_url("bl", H16, "pmtiles")))
  expect_true(startsWith(native_url("bl", H16, "pmtiles"), atlas_base_url()))
  expect_equal(native_url("bl", H16, "pmtiles", pmtiles_base = P), paste0(P, "/native/bl/", H16, ".pmtiles"))   # override kept
  expect_false(grepl("v[0-9]", native_url("bl", H16, "pmtiles", base = B)))   # no version in the path
  expect_error(native_key("am", "nothex"))                                  # a malformed hash never makes a key
  expect_error(native_key("am|x", H16))                                     # nor a ds_key with a separator
  # 0.47.0: a 32-hex bytes-MD5 is NO LONGER a key - the MD5 is a catalog integrity column
  expect_error(native_key("am", paste0(H16, H16b)))
})

test_that("native_hash_file is the MD5 of the bytes (== an S3 single-part ETag)", {
  f <- tempfile(); writeBin(charToRaw("hello"), f)
  expect_equal(native_hash_file(f), "5d41402abc4b2a76b9719d911017c592")
})

test_that("native_store_rewrite re-points native rows and refuses an unmapped one", {
  ref <- fx_ref[fx_ref$mdl_key %in% c("am|Fis-1", "bl|777") & fx_ref$representation == "native", ]
  o <- native_store_rewrite(ref, fx_store, base = B, pmtiles_base = P)
  expect_equal(o$asset_url, c(paste0(B, "/native/am/", H16b, ".tif"), paste0(P, "/native/bl/", H16, ".pmtiles")))
  expect_equal(o$content_hash, c(H16b, H16))                                 # the pointer names its object
  expect_error(native_store_rewrite(ref, fx_store[1, ]), "no store mapping")
  m <- rbind(fx_store, fx_store[1, ])
  expect_error(native_store_rewrite(ref, m))                                # duplicate mapping
})

test_that("native_key_v8 spells v1-v7 keys the way v8 does", {
  expect_equal(native_key_v8("bl|bl:22698216"), "bl|22698216")
  expect_equal(native_key_v8("ch_nmfs|ch_nmfs:Acropora globiceps"), "ch_nmfs|Acropora_globiceps")
  expect_equal(native_key_v8("am|Fis-29291"), "am|Fis-29291")            # already identical
  expect_equal(native_key_v8("ms_merge|WORMS:137209"), "ms_merge|WORMS:137209")
  expect_equal(native_key_v8("rng_turtle_swot_dps|rng_turtle_swot_dps:CC"), "rng_turtle_swot_dps|CC")
})

test_that("a matched input gets a model row AND a native row, copied from the reference", {
  o <- native_asset_backfill(fx_ma, fx_xw, fx_ref, fx_store, base = B, pmtiles_base = P)
  expect_named(o, c("ms_merge_key", "mdl_key", "ds_key", "asset_type", "representation",
                    "asset_url", "rescale_min", "rescale_max", "colormap", "xmin", "xmax",
                    "ymin", "ymax", "source_layer", "content_hash", "source_key"))
  a <- o[o$mdl_key == "20", ]
  expect_setequal(a$representation, c("model", "native"))
  nat <- a[a$representation == "native", ]
  expect_equal(nat$asset_type, "pmtiles"); expect_equal(nat$source_layer, "bl")
  # v1-v7 key this model by mdl_seq ("20") but the original's tile features carry the reference's key
  expect_equal(nat$source_key, "bl|777")
  expect_true(is.na(a$source_key[a$representation == "model"]))             # a COG has no feature key
  expect_equal(nat$asset_url, paste0(P, "/native/bl/", H16, ".pmtiles"))   # store URL, not the reference's
  expect_false(any(grepl("x.invalid", o$asset_url[o$representation == "native"])))
  expect_equal(c(nat$xmin, nat$xmax, nat$ymin, nat$ymax), c(1, 2, 3, 4))
  mod <- a[a$representation == "model", ]
  expect_equal(mod$asset_url, "https://x.invalid/cog/2.tif")             # v7's OWN gridded COG
  expect_equal(c(mod$rescale_min, mod$rescale_max, mod$colormap), c("1", "100", "spectral_r"))
})

test_that("an unmatched input keeps exactly one model row", {
  o <- native_asset_backfill(fx_ma, fx_xw, fx_ref, fx_store, base = B, pmtiles_base = P)
  expect_equal(o$representation[o$mdl_key == "30"], "model")             # rng_iucn: no original
})

test_that("a merged model gets only a model row, keyed by its own seq (taxon key, as v1-v7)", {
  o <- native_asset_backfill(fx_ma, fx_xw, fx_ref, fx_store, base = B, pmtiles_base = P)
  m <- o[o$mdl_key == "40", ]
  expect_equal(nrow(m), 1L); expect_equal(m$representation, "model")
  expect_equal(m$ms_merge_key, "40"); expect_equal(m$ds_key, "ms_merge")
  expect_true(all(is.na(o$ms_merge_key[o$mdl_key != "40"])))
})

test_that("regression: a single-dataset taxon's own model keeps its taxon key (v1-v7 merged card)", {
  # v1-v7 give a taxon's surface via taxon.mdl_seq == model_asset.mdl_seq, even for an `am` model
  o <- native_asset_backfill(fx_ma, fx_xw, fx_ref, fx_store, taxon_key = c(10, 40))
  expect_equal(o$ms_merge_key[o$mdl_key == "10" & o$representation == "model"], "10")
  expect_true(is.na(o$ms_merge_key[o$mdl_key == "10" & o$representation == "native"]))
  expect_equal(o$ms_merge_key[o$mdl_key == "40"], "40")
  expect_true(all(is.na(o$ms_merge_key[o$mdl_key %in% c("20", "30", "50")])))
})

test_that("a v8 'model' row is never mistaken for an original", {
  o <- native_asset_backfill(fx_ma, fx_xw, fx_ref[fx_ref$representation == "model", ], fx_store)
  expect_false(any(o$representation == "native"))
})

test_that("an original with no store mapping is an error (never falls back to the versioned URL)", {
  expect_error(native_asset_backfill(fx_ma, fx_xw, fx_ref, fx_store[1:2, ]), "no store mapping")
})

test_that("a duplicate (mdl_key, representation) in the reference is an error", {
  expect_error(native_asset_backfill(fx_ma, fx_xw, rbind(fx_ref, ref_row("am|Fis-1")), fx_store),
               "duplicate \\(mdl_key, representation\\)")
})

test_that("a duplicated mdl_seq or crosswalk key is an error", {
  expect_error(native_asset_backfill(rbind(fx_ma, fx_ma[1, ]), fx_xw, fx_ref, fx_store), "duplicated mdl_seq")
  expect_error(native_asset_backfill(fx_ma, rbind(fx_xw, fx_xw[1, ]), fx_ref, fx_store), "twice")
})

test_that("mdl_key spelling matches taxon_model (mdl_seq as a plain string, no '.0')", {
  ma <- fx_ma; ma$mdl_seq <- as.numeric(ma$mdl_seq)                      # v7 stores DOUBLEs
  o <- native_asset_backfill(ma, fx_xw, fx_ref, fx_store)
  expect_true(all(grepl("^[0-9]+$", o$mdl_key)))
})

test_that("regression: a v7-shaped release (model_asset + backfilled native_asset) ships both reps", {
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = tempfile("na_", fileext = ".duckdb")))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "taxon", data.frame(
    taxon_id = as.numeric(137162), taxon_authority = "worms", scientific_name = "Sterna paradisaea",
    common_name = "Arctic Tern", sp_cat = "bird", mdl_seq = 40L, is_ok = TRUE,
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "taxon_model", data.frame(
    taxon_id = as.numeric(137162), ds_key = c("ms_merge", "am_0.05", "bl", "rng_iucn"),
    mdl_seq = c(40L, 10L, 20L, 30L), stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "model_asset", data.frame(
    mdl_key = fx_xw$mdl_key[1:4], mdl_seq = fx_ma$mdl_seq[1:4], ds_key = fx_ma$ds_key[1:4],
    cog_url = fx_ma$cog_url[1:4], grid_id = "usa05", ver = "v7", stringsAsFactors = FALSE))
  before <- app_taxon_shards(con, "v7")
  DBI::dbWriteTable(con, "native_asset", native_asset_backfill(
    fx_ma[1:4, ], fx_xw[1:4, ], fx_ref, fx_store, taxon_key = DBI::dbGetQuery(con, "SELECT mdl_seq FROM taxon")$mdl_seq))
  after <- app_taxon_shards(con, "v7")
  card <- function(sh) unlist(lapply(sh, function(s) unname(s$taxa)), recursive = FALSE)[[1]]
  b <- card(before); a <- card(after)
  reps <- function(cd) setNames(lapply(cd$inputs, function(i) vapply(i$assets, `[[`, "", "rep")),
                                vapply(cd$inputs, `[[`, "", "mdl_key"))
  expect_true(all(lengths(reps(b)) == 1L))                               # before: one asset each
  expect_setequal(reps(a)[["10"]], c("model", "native"))                 # am
  expect_setequal(reps(a)[["20"]], c("model", "native"))                 # bl
  expect_equal(reps(a)[["30"]], "model")                                 # rng_iucn: unmatched
  expect_equal(a$merged$url, b$merged$url)                               # merged surface unchanged
  # only `assets` differs: everything else in the card is identical
  strip <- function(cd) { cd$inputs <- lapply(cd$inputs, function(i) { i$assets <- NULL; i }); cd }
  expect_identical(strip(a), strip(b))
})

test_that("native_vintage_check flags a source whose vintage differs, not one that matches", {
  a <- data.frame(ds_key = c("am_0.05", "bl", "rng_iucn", "zz"), year_pub = c(2023L, 2024L, 2025L, 1L),
                  date_created = c("2025-05-27", NA, "2026-02-10", NA), stringsAsFactors = FALSE)
  b <- data.frame(ds_key = c("am", "bl", "rng_iucn"), year_pub = c(2023L, 2025L, 2025L),
                  date_created = c("2025-05-27", NA, "2026-02-10"), stringsAsFactors = FALSE)
  o <- native_vintage_check(a, b)
  expect_equal(o$ds_key, c("am", "bl", "rng_iucn", "zz"))
  expect_equal(o$same, c(TRUE, FALSE, TRUE, NA))                 # NA = no such dataset in the reference
  expect_equal(o$differs[2], "year_pub")
})

test_that("regression: a taxon whose own surface is an input model keeps `merged` after the backfill", {
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = tempfile("na2_", fileext = ".duckdb")))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "taxon", data.frame(
    taxon_id = as.numeric(1), taxon_authority = "worms", scientific_name = "Zus aus",
    common_name = "Z", sp_cat = "fish", mdl_seq = 10L, is_ok = TRUE, stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "taxon_model", data.frame(
    taxon_id = as.numeric(1), ds_key = c("am_0.05", "bl"), mdl_seq = c(10L, 20L),
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "model_asset", data.frame(
    mdl_key = fx_xw$mdl_key[1:2], mdl_seq = fx_ma$mdl_seq[1:2], ds_key = fx_ma$ds_key[1:2],
    cog_url = fx_ma$cog_url[1:2], grid_id = "usa05", ver = "v7", stringsAsFactors = FALSE))
  card <- function(sh) unlist(lapply(sh, function(s) unname(s$taxa)), recursive = FALSE)[[1]]
  before <- card(app_taxon_shards(con, "v7"))$merged$url
  expect_equal(before, "https://x.invalid/cog/1.tif")
  DBI::dbWriteTable(con, "native_asset", native_asset_backfill(
    fx_ma[1:2, ], fx_xw[1:2, ], fx_ref, fx_store, taxon_key = 10L))
  expect_equal(card(app_taxon_shards(con, "v7"))$merged$url, before)
})

test_that("native_store_index lists only {ds_key}/{hash}.ext objects, ignoring the release-scoped layout", {
  H <- "0123456789abcdef"; rc <- list(bin = "rclone", remote = "r2:bkt")
  listing <- c(sprintf("am/%s.tif\t1\t2026-09-30T10:00:00Z", H),
               sprintf("bl/%s.pmtiles\t1\t2026-09-30T10:00:00Z", "fedcba9876543210"),
               "am_native/am_Fis-1.tif\t1\t2026-09-30T10:00:00Z",
               "pmtiles/bl/22694870.pmtiles\t1\t2026-09-30T10:00:00Z")
  asked <- character()
  local_mocked_bindings(storage_list = function(prefix, base = NULL, ...) { asked <<- c(asked, prefix)
    msens:::storage_list_rclone(prefix, rclone = rc, run = function(bin, args) listing) })
  expect_setequal(native_store_index(), c(H, "fedcba9876543210"))
  expect_identical(asked, "marine-atlas/native/")
  local_mocked_bindings(storage_list = function(prefix, base = NULL, ...)
    msens:::storage_list_rclone(prefix, rclone = rc, run = function(bin, args) structure(character(), status = 3L)))
  expect_equal(native_store_index(), character())                           # empty store is not an error
})

test_that("key_map matches a v1-v7 model whose original keys differently (IUCN: name in v7, id_no in v8)", {
  ma <- fx_ma; xw <- fx_xw
  ref <- rbind(fx_ref, ref_row("rng_iucn|132859", "pmtiles", layer = "rng_iucn"))
  st  <- rbind(fx_store, data.frame(asset_url = "https://x.invalid/rng_iucn|132859", hash = H16b))
  o0 <- native_asset_backfill(ma, xw, ref, st, base = B)
  expect_equal(o0$representation[o0$mdl_key == "30"], "model")                       # no key join: one row
  o1 <- native_asset_backfill(ma, xw, ref, st, base = B, key_map = data.frame(mdl_seq = 30L, ref_key = "rng_iucn|132859"))
  expect_setequal(o1$representation[o1$mdl_key == "30"], c("model", "native"))      # now it has its original
  expect_equal(o1$asset_url[o1$mdl_key == "30" & o1$representation == "native"], paste0(B, "/native/rng_iucn/", H16b, ".pmtiles"))
  expect_equal(o1$content_hash[o1$mdl_key == "30" & o1$representation == "native"], H16b)
  expect_equal(nrow(o1), nrow(o0) + 1L)                                              # nothing else moved
  expect_error(native_asset_backfill(ma, xw, ref, st, base = B, key_map = data.frame(mdl_seq = 30L, ref_key = "rng_iucn|1")), "does not hold")
  expect_error(native_asset_backfill(ma, xw, ref, st, base = B, key_map = data.frame(mdl_seq = c(30L, 30L), ref_key = c("rng_iucn|132859", "bl|777"))), "twice")
  expect_error(native_asset_backfill(ma, xw, ref, st, base = B, key_map = data.frame(mdl_seq = c(30L, 20L), ref_key = c("rng_iucn|132859", "rng_iucn|132859"))), "one original")
  expect_error(native_asset_backfill(ma, xw, ref, st, base = B, key_map = data.frame(mdl_seq = 999L, ref_key = "rng_iucn|132859")), "not an input")
})

test_that("native_asset_restore_model gives every vector range its gridded row back, and refuses a range with no COG", {
  na <- rbind(ref_row("bl|777", "pmtiles", layer = "bl", bbox = c(1, 2, 3, 4)),
              ref_row("am|Fis-1", "cog", "native"), ref_row("am|Fis-1", "cog", "model"))
  na$content_hash <- c(H16, H16b, NA_character_)
  mu <- data.frame(mdl_key = "bl|777", asset_url = paste0(B, "/cog/global05/", H16b, ".tif"), content_hash = H16b)
  o <- native_asset_restore_model(na, mu)
  expect_equal(nrow(o), 4L)
  r <- o[o$mdl_key == "bl|777" & o$representation == "model", ]
  expect_equal(nrow(r), 1L)
  expect_equal(c(r$asset_type, r$ds_key, r$colormap, r$source_layer), c("cog", "bl", "spectral_r", NA))
  expect_equal(c(r$rescale_min, r$rescale_max, r$xmin, r$xmax, r$ymin, r$ymax), c(1, 100, 1, 2, 3, 4))   # bbox follows the range
  expect_equal(r$asset_url, mu$asset_url); expect_equal(r$content_hash, H16b)
  expect_equal(o[o$mdl_key == "am|Fis-1", ], na[na$mdl_key == "am|Fis-1", ], ignore_attr = TRUE)           # nothing else touched
  expect_equal(nrow(native_asset_restore_model(o, mu)), 4L)                                                  # idempotent
  expect_error(native_asset_restore_model(na, mu[0, ]), "no gridded COG")
})

test_that("source_key: a backfilled PMTiles row carries the feature key of the reference tile, a COG row none", {
  o <- native_asset_backfill(fx_ma, fx_xw, fx_ref, fx_store, base = B)
  expect_equal(o$source_key[o$mdl_key == "20" & o$representation == "native"], "bl|777")          # pmtiles
  expect_equal(o$source_key[o$mdl_key == "50" & o$representation == "native"], "ch_nmfs|Acropora_palmata")
  expect_true(all(is.na(o$source_key[o$asset_type == "cog"])))                                    # cogs
  # a reference that already says which key its features carry wins over the mdl_key default
  ref2 <- fx_ref; ref2$source_key <- NA_character_; ref2$source_key[ref2$mdl_key == "bl|777"] <- "bl|777-tile"
  o2 <- native_asset_backfill(fx_ma, fx_xw, ref2, fx_store, base = B)
  expect_equal(o2$source_key[o2$mdl_key == "20" & o2$representation == "native"], "bl|777-tile")
})

test_that("native_asset_carry_forward re-points ONLY the model rows at the patch's model_asset, keeps every original, and refuses a different model set", {
  na <- rbind(ref_row("10", "cog", "model", url = paste0(B, "/cog/usa05/", H16, ".tif")),
              ref_row("10", "cog", "native", url = paste0(B, "/native/am/", H16b, ".tif")),
              ref_row("20", "pmtiles", "native", url = paste0(B, "/native/bl/", H16, ".pmtiles"), layer = "bl"),
              ref_row("20", "cog", "model", url = paste0(B, "/cog/usa05/", H16b, ".tif")))
  na$content_hash <- c(H16, H16b, H16, H16b); na$source_key <- c(NA, NA, "bl|777", NA)
  H3 <- "aaaaaaaaaaaaaaaa"
  ma <- data.frame(mdl_seq = c(20L, 10L), cog_url = c(paste0(B, "/cog/usa05/", H16b, ".tif"), paste0(B, "/cog/usa05/", H3, ".tif")))
  o <- native_asset_carry_forward(na, ma)
  expect_identical(names(o), names(na)); expect_equal(nrow(o), 4L)
  expect_equal(o$asset_url[1], paste0(B, "/cog/usa05/", H3, ".tif"))             # model 10 repainted: new url ...
  expect_equal(o$content_hash[1], H3)                                            # ... and the hash its store key carries
  expect_equal(o[2:4, ], na[2:4, ], ignore_attr = TRUE)                          # model 20 unchanged, both originals untouched (incl. source_key)
  ma$content_hash <- c(H16, H16b)                                                # an explicit hash wins over the one parsed from the URL
  expect_equal(native_asset_carry_forward(na, ma)$content_hash[1], H16b)
  expect_error(native_asset_carry_forward(na, rbind(ma, data.frame(mdl_seq = 30L, cog_url = "x", content_hash = H3))), "no `model` row")
  expect_error(native_asset_carry_forward(na, ma[1, ]), "patch lacks")
})

# asset_catalog_missing() / asset_catalog_register(): a release that lands catalogs what it points at ----
test_that("asset_catalog_register catalogs exactly the missing usa05 COGs, from the files, keeps first_ver, and is idempotent", {
  mk <- function(payload, enc = "int1u-nd0-noovr") content_hash_encoded(payload, enc)
  p1 <- "0123456789abcdef"; p2 <- "fedcba9876543210"; p3 <- "aaaaaaaaaaaaaaaa"
  k1 <- mk(p1); k2 <- mk(p2); k3 <- mk(p3, "flt4s-nd9999-noovr")
  u <- function(k) paste0(B, "/cog/usa05/", k, ".tif")
  d <- tempfile(); dir.create(d)
  writeBin(as.raw(1:10), file.path(d, paste0(k2, ".tif"))); writeBin(as.raw(1:30), file.path(d, paste0(k3, ".tif")))
  old <- asset_catalog_rows(paste0("cog/usa05/", k1, ".tif"), p1, "int1u-nd0-noovr",
                            { f <- file.path(d, paste0(k1, ".tif")); writeBin(as.raw(1:5), f); f }, first_ver = "v7")
  urls <- c(u(k1), u(k2), u(k3), u(k2))                                  # one catalogued, two missing, one repeated
  pay <- c(p1, p2, p3, p2); enc <- c("int1u-nd0-noovr", "int1u-nd0-noovr", "flt4s-nd9999-noovr", "int1u-nd0-noovr")
  expect_setequal(asset_catalog_missing(old, urls), paste0("cog/usa05/", c(k2, k3), ".tif"))
  asked <- NULL
  fetch <- function(keys) { asked <<- keys; file.path(d, basename(keys)) }
  o <- asset_catalog_register(old, urls, pay, enc, "v7c", fetch)
  expect_setequal(asked, paste0("cog/usa05/", c(k2, k3), ".tif"))         # k1 was already catalogued: never fetched
  expect_equal(nrow(o), 3L)
  n <- o[o$key == paste0("cog/usa05/", k3, ".tif"), ]
  expect_equal(c(n$store, n$grid_id, n$asset_type, n$first_ver, n$enc, n$content_hash), c("cog", "usa05", "cog", "v7c", "flt4s-nd9999-noovr", p3))
  expect_equal(n$bytes, 30)                                               # from the file
  expect_equal(o$first_ver[o$key == paste0("cog/usa05/", k1, ".tif")], "v7")   # an existing row is untouched
  again <- asset_catalog_register(o, urls, pay, enc, "v7c", function(keys) stop("must not fetch"))
  expect_equal(nrow(again), 3L); expect_length(attr(again, "added"), 0L)  # idempotent: a second run finds 0 missing
  expect_length(asset_catalog_missing(o, urls), 0L)
  # unknown payload (legacy convention): NA hash / enc are accepted
  expect_equal(nrow(asset_catalog_register(old, u(k2), NA_character_, NA_character_, "v7c", fetch)), 2L)
  # a wrong encoding tag, or a URL that is not a store object, stops here
  expect_error(asset_catalog_register(old, u(k2), p2, "flt4s-nd9999-noovr", "v7c", fetch), "content_hash_encoded")
  expect_error(asset_catalog_missing(old, "https://x.invalid/v7/native/am/x.tif"), "not store objects")
})
