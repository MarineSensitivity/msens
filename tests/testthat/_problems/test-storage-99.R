# Extracted from test-storage.R:99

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
tmp <- tempfile()
on.exit(unlink(tmp))
md5 <- function(x) { writeBin(charToRaw(x), tmp); unname(tools::md5sum(tmp)) }
expect_identical(md5(storage_page("t", "s", "<p>b</p>", "c")), "70536b549ea3ef028620bb8c9b3c2a25")
ix <- build_storage_index(data.frame(key = c("a/b/c.tif", "d.json", "a/e.parquet"), size = c(1, 2, 3)))
expect_identical(md5(paste(ix$key, ix$html, collapse = "|")), "a31e9181658f6a6fc33654c4cd338e1e")
