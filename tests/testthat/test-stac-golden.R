# The published catalog must not change shape by accident. Every file stac_build() and the other
# STAC writers produce for the synthetic releases of helper-stac-golden.R is compared BYTE FOR
# BYTE with the tree in tests/testthat/stac_golden, which msens 0.68.5 wrote before the sdm:
# rules moved to stacsdm4r. Key order, array layout and number formatting are all pinned.

test_that("the STAC writers reproduce the golden tree byte for byte", {
  d <- tempfile("stac_golden_"); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  stac_golden_build(d)
  gold <- stac_golden_dir()

  # the same set of files: nothing new, nothing dropped
  expect_identical(stac_golden_files(d), stac_golden_files(gold))
  expect_gt(length(stac_golden_files(gold)), 40)

  for (f in intersect(stac_golden_files(d), stac_golden_files(gold))) {
    new <- file.path(d, f); old <- file.path(gold, f)
    same <- identical(readBin(new, "raw", file.size(new)), readBin(old, "raw", file.size(old)))
    if (!same) {
      a <- readLines(old, warn = FALSE); b <- readLines(new, warn = FALSE)
      i <- which(a[seq_len(min(length(a), length(b)))] != b[seq_len(min(length(a), length(b)))])[1]
      fail(sprintf("%s differs from the golden file (first at line %s):\n  golden: %s\n  now:    %s",
                   f, i, a[i], b[i]))
    } else {
      succeed()
    }
  }
})

test_that("the golden tree covers every code path of the builder", {
  gold <- stac_golden_dir()
  rd   <- function(...) jsonlite::fromJSON(file.path(gold, ...), simplifyVector = FALSE)
  it   <- function(ver, k) rd(ver, ver, k, sprintf("msens-%s-%s-model_cell.json", ver, k))
  co   <- function(ver, k) rd(ver, ver, k, "collection.json")

  # every response type the builder emits
  rt <- vapply(c("ms_merge", "rng_iucn", "ax", "gm", "bm", "og", "zz"),
               function(k) co("v11", k)[["sdm:response_type"]], "")
  expect_equal(unname(rt), c("suitability", "range", "probability", "density", "biomass", "occurrence", "mixed"))
  # every temporal interval, and the datacube dimension only when there are several periods
  expect_equal(co("v11", "gm")[["sdm:temporal_interval"]], "monthly")
  expect_equal(co("v11", "seas")[["sdm:temporal_interval"]], "seasonal")
  expect_equal(co("v11", "ax")[["sdm:temporal_interval"]], "static")
  expect_equal(unlist(it("v11", "gm")$properties[["cube:dimensions"]]$month$values), c("2019-01", "2019-02", "2019-03"))
  expect_equal(it("v11", "seas")$properties[["cube:dimensions"]]$season$type, "season")
  expect_null(it("v11", "zz")$properties[["cube:dimensions"]])
  expect_true(it("v11", "zz")$properties[["sdm:climatological"]])
  expect_null(it("v9", "gm")$properties[["cube:dimensions"]])
  # optional fields
  expect_equal(co("v11", "ms_merge")[["sdm:method_detail"]], "max / multiplicative merge across contributing datasets")
  expect_equal(co("v11", "am")[["sdm:env_datetime"]], list("2000-01-01T00:00:00Z", "2014-12-31T00:00:00Z"))
  expect_equal(co("v11", "rng_iucn")[["sdm:env_datetime"]], list("2005-01-01T00:00:00Z", NULL))
  expect_equal(co("v11", "ch_nmfs")[["sdm:env_datetime"]], list(NULL, "2020-12-31T00:00:00Z"))
  expect_match(co("v11", "am")[["sci:citation"]], "Kaschner")
  expect_equal(it("v11", "am")$properties$start_datetime, "2000-01-01T00:00:00Z")
  expect_equal(it("v11", "seas")$properties[["sdm:method"]], "expert_range_polygon")
  # the single-taxon seasonal Item, one asset per season
  sp <- rd("direct", "season_item_taxon.json")
  expect_equal(sp$properties[["sdm:taxon"]]$scientific_name, "Somateria mollissima")
  expect_equal(names(sp$assets), c("winter", "spring", "summer", "fall"))
  expect_equal(names(rd("v11", "v11", "nc_atl_birds_dens", "msens-v11-nc_atl_birds_dens-NOGA.json")$assets),
               c("summer", "fall"))
  # legacy release, catalog and version levels
  expect_match(it("v7b", "ms_merge")$assets$data$href, "/v7b/tables/model_asset\\.parquet$")
  expect_false(any(vapply(it("v7b", "bl")$links, `[[`, "", "rel") == "xyz"))
  expect_null(it("v7", "am_0.05")$assets$native_asset)
  expect_equal(rd("v11", "catalog.json")$type, "Catalog")
  expect_equal(rd("v11", "v11", "collection.json")$id, "msens-v11")
  kids <- vapply(Filter(function(l) l$rel == "child", rd("register", "catalog.json")$links), `[[`, "", "href")
  expect_equal(kids, paste0("./", c("v7", "v7b", "v9", "v10", "v11"), "/collection.json"))
})
