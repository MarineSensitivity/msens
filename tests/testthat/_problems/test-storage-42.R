# Extracted from test-storage.R:42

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
ix <- build_storage_index(objs(hive(600)), max_child_dirs = 500)
expect_false(any(grepl("mdl_id=", ix$key)))
expect_true("marine-atlas/v8/serve/model_cell/index.html" %in% ix$key)
mc <- ix$html[ix$key == "marine-atlas/v8/serve/model_cell/index.html"]
expect_match(mc, "mdl_id=1/")
expect_match(mc, "amazonaws[^']*mdl_id=1/data_0\\.parquet")
