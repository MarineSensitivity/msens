# Extracted from test-storage.R:81

# prequel ----------------------------------------------------------------------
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
hive <- function(n) data.frame(
  key = sprintf("marine-atlas/v8/serve/model_cell/mdl_id=%d/data_0.parquet", seq_len(n)),
  size = 1e6, stringsAsFactors = FALSE)

# test -------------------------------------------------------------------------
ix <- build_storage_index(objs())
root <- ix$html[ix$key == "marine-atlas/index.html"]
expect_match(root, "https://storage\\.marinesensitivity\\.org/marine-atlas/v8/")
expect_match(root, "amazonaws\\.com/oceanmetrics\\.io-public/marine-atlas/latest\\.txt")
