# Extracted from test-native_asset.R:208

# prequel ----------------------------------------------------------------------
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
H16 <- "0123456789abcdef"
H16b <- "fedcba9876543210"
fx_store <- data.frame(
  asset_url = c("https://x.invalid/am|Fis-1", "https://x.invalid/bl|777",
                "https://x.invalid/ch_nmfs|Acropora_palmata"),
  hash = c(H16b, H16, H16b), stringsAsFactors = FALSE)
B <- "https://s3.example/marine-atlas"
P <- "https://files.example/pmtiles"

# test -------------------------------------------------------------------------
fake <- tempfile()
H <- "0123456789abcdef"
writeLines(c("#!/bin/sh", "cat <<EOF",
    sprintf("2026-09-30 10:00:00  1 marine-atlas/native/am/%s.tif", H),
    sprintf("2026-09-30 10:00:00  1 marine-atlas/native/bl/%s.pmtiles", "fedcba9876543210"),
    "2026-09-30 10:00:00  1 marine-atlas/native/am_native/am_Fis-1.tif",
    "2026-09-30 10:00:00  1 marine-atlas/native/pmtiles/bl/22694870.pmtiles", "EOF"), fake)
Sys.chmod(fake, "0755")
expect_setequal(native_store_index(aws = fake), c(H, "fedcba9876543210"))
empty <- tempfile()
writeLines(c("#!/bin/sh", "exit 1"), empty)
Sys.chmod(empty, "0755")
expect_equal(native_store_index(aws = empty), character())
