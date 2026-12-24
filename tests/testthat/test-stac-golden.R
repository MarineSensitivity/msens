# The published catalog must not change shape by accident. Every file stac_build() and the other
# STAC writers produce for the synthetic releases of helper-stac-golden.R is compared BYTE FOR
# BYTE with a golden tree, once per version of the sdm extension: tests/testthat/stac_golden for
# 1.0.0, which msens 0.68.5 wrote before the sdm: rules moved to stacsdm4r (PERMANENT: asking for
# "1.0.0" keeps giving the catalog as it was published), and tests/testthat/stac_gold_1.1 for
# the released 1.1.0, the default. Key order, array layout and number formatting are all pinned.

for (v in c("1.0.0", "1.1.0")) test_that(sprintf("the STAC writers reproduce the golden tree byte for byte (sdm %s)", v), {
  # the golden trees were written when the default store was the S3 origin (before msens 0.70.0 made it the
  # storage host), so the store is pinned here: the test is about the shape of the catalog, not the host
  withr::local_options(msens.atlas_bases = NULL)
  withr::local_envvar(MSENS_STORE_BASE = "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public")
  d <- tempfile("stac_golden_"); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  stac_golden_build(d, v)
  gold <- stac_golden_dir(v)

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

# ---- the 1.1.0 tree ------------------------------------------------------------------------

stac_golden_docs <- function(v) {
  gold <- stac_golden_dir(v)
  lapply(stats::setNames(nm = stac_golden_files(gold)), function(f)
    paste(readLines(file.path(gold, f), warn = FALSE), collapse = "\n"))
}

test_that("1.1.0 is the default, and every 1.1.0 document names that identifier and validates against it", {
  expect_equal(eval(formals(stac_build)$sdm_version), c("1.1.0", "1.0.0"))
  docs <- stac_golden_docs("1.1.0")
  expect_length(docs, 54)              # 57 less the Item of the unlisted dataset (IUCN) in v7, v7b and v11
  id1 <- "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"
  id0 <- "https://marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json"
  res <- lapply(docs, stacsdm4r::sdm_validate, advice = FALSE)
  sdm <- vapply(res, function(r) r$applicable, NA)
  expect_equal(sum(sdm), 43L)
  expect_true(all(vapply(res[sdm], function(r) isTRUE(r$ok) && identical(r$schema, "sdm-1.1.0"), NA)))
  expect_equal(nrow(msens:::.stac_validate(docs, "1.1.0")), 0L)
  for (f in names(docs)) {
    ext <- unlist(jsonlite::fromJSON(docs[[f]], simplifyVector = FALSE)$stac_extensions)
    expect_equal(sum(ext == id1), as.integer(sdm[[f]]), info = f)       # once on an SDM document, else never
    expect_false(grepl(id0, docs[[f]], fixed = TRUE), info = f)        # the 1.0.0 identifier is gone
    expect_false(grepl("sdm:h3_resolution", docs[[f]], fixed = TRUE))  # deprecated in 1.1.0, never written
  }
  # held to 1.0.0 instead, every one of them is refused for its identifier
  expect_setequal(unique(msens:::.stac_validate(docs, "1.0.0")$file), names(docs)[sdm])
})

test_that("the 1.1.0 tree is the 1.0.0 tree but for the identifier, the keyed data asset, areas and reviews", {
  d0 <- stac_golden_docs("1.0.0"); d1 <- stac_golden_docs("1.1.0")
  # msens 0.74.0 stopped offering the IUCN ranges, which the 1.0.0 tree (as published) still does: the Items go, the
  # child links go, and the three Collection documents that remain differ in licence and links only
  unl <- grepl("/rng_iucn/", names(d0), fixed = TRUE)
  expect_equal(sum(unl), 6L)
  expect_identical(names(d1), names(d0)[!(unl & grepl("model_cell", names(d0)))])
  d0  <- d0[names(d1)]
  listed <- function(x, f) {
    if (grepl("/rng_iucn/", f, fixed = TRUE)) x[c("license", "links")] <- NULL
    x$links <- Filter(function(l) !identical(l$href, "./rng_iucn/collection.json"), x$links)
    x
  }
  id1 <- "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"
  id0 <- "https://marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json"
  # a parsed 1.1.0 document taken back to its 1.0.0 form; named lists sorted, as key order is
  # pinned by the byte comparison above
  back <- function(x) {
    if (!is.list(x)) return(if (identical(x, id1)) id0 else x)
    if (!is.null(names(x))) {
      if (!is.null(x[["sdm:spatial_key"]])) {
        expect_equal(x[["sdm:spatial_key"]]$column, "cell_id")
        x[["table:primary_geometry"]] <- "cell_id"
      }
      x[c("sdm:spatial_key", "sdm:value_column", "sdm:areas", "sdm:reviews")] <- NULL
      x <- x[order(names(x))]
    }
    lapply(x, back)
  }
  sorted <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[order(names(x))]
    lapply(x, sorted)
  }
  changed <- character()
  for (f in names(d1)) {
    a <- listed(jsonlite::fromJSON(d1[[f]], simplifyVector = FALSE), f); b <- listed(jsonlite::fromJSON(d0[[f]], simplifyVector = FALSE), f)
    expect_identical(back(a), sorted(b), info = f)
    if (!identical(d1[[f]], d0[[f]])) changed <- c(changed, f)
  }
  # the documents that changed are exactly those of the extension (43 of 54), and the 3 version Collections that lost a child
  uses <- vapply(d0, function(j) grepl(id0, j, fixed = TRUE), NA)
  lost <- vapply(d0, function(j) grepl("./rng_iucn/collection.json", j, fixed = TRUE), NA)
  expect_equal(sum(lost), 3L)
  expect_setequal(changed, names(d0)[uses | lost])
  expect_length(changed, 46)
})

test_that("the 1.1.0 tree carries sdm:areas and sdm:reviews exactly where they are recorded or supplied", {
  gold <- stac_golden_dir("1.1.0")
  rd   <- function(...) jsonlite::fromJSON(file.path(gold, ...), simplifyVector = FALSE)
  it   <- function(ver, k) rd(ver, ver, k, sprintf("msens-%s-%s-model_cell.json", ver, k))
  co   <- function(ver, k) rd(ver, ver, k, "collection.json")
  desc <- paste("Mask layer of the merged model (is_mask in the release's dataset table): the merged surface of a",
                "taxon that has a surface in this dataset is kept only inside the taxon's mask layers.")
  mask <- function(ver, title, scheme, k) list(
    roles = list("mask"), title = title, description = desc, scheme = scheme,
    href = sprintf("https://file.marinesensitivity.org/stac/%s/%s/collection.json", ver, k))

  # recorded: the datasets flagged is_mask, on the merged dataset's Collection and Item, in dataset order
  v11 <- list(mask("v11", "IUCN ranges", "iucn_range", "rng_iucn"),
              mask("v11", "NMFS critical habitat", "critical_habitat", "ch_nmfs"))
  expect_identical(co("v11", "ms_merge")[["sdm:areas"]], v11)
  expect_identical(it("v11", "ms_merge")$properties[["sdm:areas"]], v11)
  v7b <- list(mask("v7b", "IUCN ranges", "iucn_range", "rng_iucn"), mask("v7b", "BirdLife ranges", "birdlife_range", "bl"))
  expect_identical(co("v7b", "ms_merge")[["sdm:areas"]], v7b)                # a legacy release too
  expect_identical(it("v7b", "ms_merge")$properties[["sdm:areas"]], v7b)
  expect_null(co("v9", "ms_merge")[["sdm:areas"]])                           # no dataset flagged: none invented
  expect_null(co("v11", "rng_iucn")[["sdm:areas"]])                          # a mask layer is not itself masked

  # supplied: a gazetteer reference with whole-number ids, and an area with two roles
  fao <- list(list(roles = list("mask"), title = "FAO major fishing areas of the species", scheme = "fao_areas",
                   gazetteer = "https://example.org/places", ids = list(27L, 34L),
                   citation = "FAO (2020) Major fishing areas. https://example.org/fao"))
  expect_identical(co("v11", "am")[["sdm:areas"]], fao)
  expect_identical(it("v11", "am")$properties[["sdm:areas"]], fao)
  expect_identical(co("v11", "gm")[["sdm:areas"]], list(list(
    roles = list("background", "mask"), title = "Survey strata",
    description = "Background points and predictions are limited to the surveyed strata.", scheme = "survey_strata")))
  rev <- list(list(reviewer = list(id = "https://example.org/reviewers/7", affiliation = "Example Institute"),
                   date = "2026-11-20", rating = 4L, comment = "Core range is right.", version = "v11"))
  expect_identical(co("v11", "am")[["sdm:reviews"]], rev)
  expect_identical(it("v11", "am")$properties[["sdm:reviews"]], rev)
  # on one line each, as every array msens writes
  txt <- readLines(file.path(gold, "v11", "v11", "am", "collection.json"))
  expect_true('      "roles": ["mask"],' %in% txt); expect_true('      "ids": [27, 34],' %in% txt)

  # rows that name ONE model are not dataset-level: nowhere in the static tree
  all <- unlist(stac_golden_docs("1.1.0"))
  expect_false(any(grepl("Regional patch", all, fixed = TRUE)))
  expect_false(any(grepl("Too far north", all, fixed = TRUE)))
  # and nothing else carries either field: areas on the Collection and the Item of ms_merge in
  # v11, v7b and v7, of am and of gm in v11 (10 documents); reviews on those of am (2)
  expect_equal(sum(grepl('"sdm:areas"', all, fixed = TRUE)), 10L)
  expect_equal(sum(grepl('"sdm:reviews"', all, fixed = TRUE)), 2L)
})

test_that("the keyed data asset names its key and its value column under 1.1.0, and only there", {
  gold <- stac_golden_dir("1.1.0")
  a <- jsonlite::fromJSON(file.path(gold, "v11", "v11", "am", "msens-v11-am-model_cell.json"),
                          simplifyVector = FALSE)$assets
  expect_identical(a$data[["sdm:spatial_key"]], list(
    column = "cell_id", scheme = "grid",
    href = "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public/marine-atlas/v11/tables/cell.parquet"))
  expect_identical(a$data[["sdm:value_column"]], "val")
  expect_null(a$data[["table:primary_geometry"]])
  expect_true("val" %in% vapply(a$data[["table:columns"]], `[[`, "", "name"))   # the value column is a listed column
  expect_null(a$native_asset[["sdm:spatial_key"]])                             # a pointer table, not a surface
  # a legacy release's registry maps a model to its COG: no key, no value column
  l <- jsonlite::fromJSON(file.path(gold, "v7b", "v7b", "ms_merge", "msens-v7b-ms_merge-model_cell.json"),
                          simplifyVector = FALSE)$assets
  expect_false(any(grepl("^sdm:", unlist(lapply(l, names)))))
})
