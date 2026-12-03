# The rules of the sdm STAC extension come from stacsdm4r: its identifier, the sdm: block
# (stacsdm4r::sdm_props), the Taxon Object (stacsdm4r::sdm_taxon) and validation against the
# bundled JSON Schema (stacsdm4r::sdm_validate), which stac_build() runs as a gate on every Item
# and Collection before anything is written. msens keeps the layout of the published catalog.
# every builder writes the released 1.1.0 by default and the 1.0.0 of the catalog as it was
# published on request (sdm_version).

sdm_fx_ds   <- function(...) rbind(stac_golden_ds("ok", "suitability", "static", "A", year_pub = 2020), ...)
sdm_fx_con  <- function(ds) stac_golden_con(
  ds, data.frame(mdl_key = paste0(ds$ds_key, "|1"), ds_key = ds$ds_key, stringsAsFactors = FALSE))
sdm_fx_json <- function(node) as.character(msens:::.stac_json(node))

# ---- identifier ------------------------------------------------------------------------------

test_that("msens writes the released 1.1.0 identifier by default and the 1.0.0 one on request, read from stacsdm4r", {
  # the catalog was migrated to 1.1.0 on purpose in msens 0.72.0; PERMANENT: "1.0.0" stays available
  expect_equal(msens:::SDM_VERSIONS, c("1.1.0", "1.0.0"))
  expect_equal(msens:::.sdm_ext_url(), "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json")
  expect_equal(msens:::.sdm_ext_url("1.1.0"), stacsdm4r::sdm_extension("1.1.0"))
  expect_equal(msens:::.sdm_ext_url("1.0.0"), "https://marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json")
  expect_equal(msens:::.sdm_ext_url("1.0.0"), stacsdm4r::sdm_extension("1.0.0"))
  expect_error(msens:::.sdm_ext_url("1.2.0"), "should be one of")               # no unreleased version

  cfg <- stac_cfg("v9"); ds <- stac_golden_ds("am", source_broad = "AquaMaps", citation = "x")
  nodes <- function(...) list(
    stac_dataset_collection(ds, cfg, ...), stac_model_cell_item(ds, cfg, ...),
    stac_model_cell_item(ds, cfg, id_field = "mdl_seq", ...), stac_season_cog_item(stac_golden_nc()[1:2, ], cfg, ...))
  for (v in c("1.1.0", "1.0.0")) for (node in nodes(sdm_version = v)) {
    ext <- unclass(node$stac_extensions)
    expect_equal(ext[length(ext)], msens:::.sdm_ext_url(v))                      # listed last, once
    expect_equal(sum(grepl("/stac-sdm/", ext, fixed = TRUE)), 1L)
    expect_true(stacsdm4r::sdm_validate(sdm_fx_json(node), advice = FALSE)$schema == paste0("sdm-", v))
  }
  expect_identical(nodes(), nodes(sdm_version = "1.1.0"))                        # the default
  expect_error(stac_dataset_collection(ds, cfg, sdm_version = "2.0.0"), "should be one of")
})

# ---- the sdm: block --------------------------------------------------------------------------

test_that("stac_sdm_props maps a dataset row to the exact block, in the published key order", {
  expect_identical(
    stac_sdm_props(stac_golden_ds("ms_merge", "suitability", "static", "MarineSensitivity")),
    list(`sdm:response_type`     = "suitability",
         `sdm:method`            = "derived_merge",
         `sdm:source_authority`  = "MarineSensitivity",
         `sdm:temporal_interval` = "static",
         `sdm:value_unit`        = "percent",
         `sdm:value_range`       = I(c(0, 100)),
         `sdm:method_detail`     = "max / multiplicative merge across contributing datasets"))
  expect_identical(
    stac_sdm_props(stac_golden_ds("gm", "density", "monthly", "NOAA SEFSC",
                                  env = c("2000-01-01", "2014-12-31"))),
    list(`sdm:response_type`     = "density",
         `sdm:method`            = "density_surface_model",
         `sdm:source_authority`  = "NOAA SEFSC",
         `sdm:temporal_interval` = "monthly",
         `sdm:value_unit`        = "n_per_km2",
         `sdm:climatological`    = TRUE,
         `sdm:env_datetime`      = I(c("2000-01-01T00:00:00Z", "2014-12-31T00:00:00Z"))))
  # every fallback: no response type, interval or authority
  expect_identical(
    stac_sdm_props(stac_golden_ds("zz", NA_character_, NA_character_, NA_character_)),
    list(`sdm:response_type` = "mixed", `sdm:method` = "expert_range_polygon",
         `sdm:source_authority` = "MarineSensitivity", `sdm:temporal_interval` = "static"))
  # the mapping does not depend on the version of the extension
  for (ds in list(stac_golden_ds("ms_merge", "suitability", "static", "MarineSensitivity"),
                  stac_golden_ds("gm", "density", "monthly", "NOAA SEFSC", env = c("2000-01-01", NA))))
    expect_identical(stac_sdm_props(ds, sdm_version = "1.0.0"), stac_sdm_props(ds, sdm_version = "1.1.0"))
})

test_that("each dataset.response_type maps to its sdm:response_type, unit and range", {
  got <- lapply(c("suitability", "binary", "probability", "density", "biomass", "occurrence", "other"),
                function(rt) stac_sdm_props(stac_golden_ds("x", rt)))
  expect_equal(vapply(got, `[[`, "", "sdm:response_type"),
               c("suitability", "range", "probability", "density", "biomass", "occurrence", "mixed"))
  expect_equal(lapply(got, `[[`, "sdm:value_unit"),
               list("percent", "unitless", "unitless", "n_per_km2", "kg_per_km2", NULL, NULL))
  expect_equal(lapply(got, function(p) unclass(p[["sdm:value_range"]])),
               list(c(0, 100), c(0, 1), c(0, 1), NULL, NULL, NULL, NULL))
  # every one is in the closed vocabulary of the extension version msens writes
  expect_true(all(vapply(got, `[[`, "", "sdm:response_type") %in%
                    stacsdm4r::sdm_vocab("response_type", version = "1.0.0")))
})

test_that("an open-ended environmental window keeps a null on the open side, on one line", {
  beg <- stac_sdm_props(stac_golden_ds("x", env = c("2005-01-01", NA)))[["sdm:env_datetime"]]
  end <- stac_sdm_props(stac_golden_ds("x", env = c(NA, "2020-12-31")))[["sdm:env_datetime"]]
  expect_identical(beg, I(c("2005-01-01T00:00:00Z", NA)))
  expect_identical(end, I(c(NA, "2020-12-31T00:00:00Z")))
  expect_null(stac_sdm_props(stac_golden_ds("x"))[["sdm:env_datetime"]])
  expect_match(sdm_fx_json(list(`sdm:env_datetime` = beg)), '"sdm:env_datetime": ["2005-01-01T00:00:00Z", null]',
               fixed = TRUE)
})

test_that("stac_sdm_props stops on a block the schema of its version rejects, unless check = FALSE", {
  # `annual` is a temporal interval of 1.1.0, not of 1.0.0
  bad <- stac_golden_ds("x", "density", "annual", "B")
  expect_error(stac_sdm_props(bad, sdm_version = "1.0.0"),
               "SDM extension 1\\.0\\.0.*sdm:temporal_interval: must be one of: static, monthly, seasonal",
               class = "sdm_invalid")
  expect_error(stac_dataset_collection(bad, stac_cfg("v9"), sdm_version = "1.0.0"), class = "sdm_invalid")
  expect_error(stac_model_cell_item(bad, stac_cfg("v9"), sdm_version = "1.0.0"), class = "sdm_invalid")
  expect_error(stac_model_cell_item(bad, stac_cfg("v7"), id_field = "mdl_seq", sdm_version = "1.0.0"),
               class = "sdm_invalid")
  # under 1.1.0, the default, the same row is valid
  expect_equal(stac_sdm_props(bad)[["sdm:temporal_interval"]], "annual")
  expect_no_error(stac_dataset_collection(bad, stac_cfg("v9")))
  expect_no_error(stac_model_cell_item(bad, stac_cfg("v9")))
  # an interval neither version knows is refused by both, each with its own vocabulary
  worse <- stac_golden_ds("x", "density", "weekly", "B")
  expect_error(stac_sdm_props(worse),
               "SDM extension 1\\.1\\.0.*sdm:temporal_interval: must be one of: static, annual, seasonal, monthly",
               class = "sdm_invalid")
  expect_error(stac_sdm_props(worse, sdm_version = "1.0.0"), class = "sdm_invalid")
  expect_error(stac_model_cell_item(worse, stac_cfg("v7"), id_field = "mdl_seq"), class = "sdm_invalid")
  # unchecked: the block as mapped, same order
  expect_identical(
    stac_sdm_props(bad, check = FALSE, sdm_version = "1.0.0"),
    list(`sdm:response_type` = "density", `sdm:method` = "expert_range_polygon",
         `sdm:source_authority` = "B", `sdm:temporal_interval` = "annual", `sdm:value_unit` = "n_per_km2"))
  # a valid row gives the same block either way
  ok <- stac_golden_ds("am", "suitability", "seasonal", "AquaMaps", env = c("2000-01-01", NA))
  expect_identical(stac_sdm_props(ok, check = FALSE), stac_sdm_props(ok))
})

# ---- taxon -----------------------------------------------------------------------------------

test_that("a taxon is a Taxon Object of the extension, written in the key order given", {
  nc  <- stac_golden_nc(); nc <- nc[nc$sp_code == "NOGA", ]; cfg <- stac_cfg("v11")
  it  <- stac_season_cog_item(nc, cfg, taxon = stac_golden_taxon())
  expect_identical(it$properties[["sdm:taxon"]], stac_golden_taxon())
  # it sits after the datacube dimension, as published
  expect_equal(utils::tail(names(it$properties), 2), c("cube:dimensions", "sdm:taxon"))
  expect_null(stac_season_cog_item(nc, cfg)$properties[["sdm:taxon"]])

  # the caller's order is kept; a whole-number id is an integer (`100000`, not `1e+05`); a NULL
  # member is dropped instead of written as null
  tx <- stac_season_cog_item(nc, cfg, taxon = list(
    group = "bird", scientific_name = "Morus bassanus", common_name = NULL,
    authorities = list(worms = 100000)))$properties[["sdm:taxon"]]
  expect_equal(names(tx), c("group", "scientific_name", "authorities"))
  expect_identical(tx$authorities$worms, 100000L)
  expect_match(sdm_fx_json(tx), '"worms": 100000', fixed = TRUE)
})

test_that("REGRESSION: a taxon whose group is a logical is refused (the spec wants a string)", {
  nc <- stac_golden_nc(); nc <- nc[nc$sp_code == "NOGA", ]; cfg <- stac_cfg("v11")
  bad <- list(scientific_name = "Morus bassanus", group = TRUE)
  # checked against the schema of the version written
  expect_error(stac_season_cog_item(nc, cfg, taxon = bad), "SDM extension 1\\.1\\.0.*sdm:taxon/group: must be string",
               class = "sdm_invalid")
  expect_error(stac_season_cog_item(nc, cfg, taxon = bad, sdm_version = "1.0.0"),
               "SDM extension 1\\.0\\.0.*sdm:taxon/group: must be string", class = "sdm_invalid")
  expect_error(stac_season_cog_item(nc, cfg, taxon = list(scientific_name = "Morus bassanus", rank = "sp")),
               "unused argument")
  expect_error(stac_season_cog_item(nc, cfg, taxon = "Morus bassanus"), "named list")
  # unchecked, it is kept as given and the gate names it
  it <- stac_season_cog_item(nc, cfg, taxon = bad, check = FALSE)
  expect_identical(it$properties[["sdm:taxon"]], bad)
  expect_equal(msens:::.stac_validate(list("noga.json" = msens:::.stac_json(it))),
               data.frame(file = "noga.json", pointer = "/properties/sdm:taxon/group", message = "must be string"))
})

# ---- the validation gate ---------------------------------------------------------------------

test_that("the gate passes a valid release and the golden tree, and skips nodes without sdm fields", {
  gold <- stac_golden_dir()
  docs <- lapply(stats::setNames(nm = stac_golden_files(gold)), function(f)
    paste(readLines(file.path(gold, f), warn = FALSE), collapse = "\n"))
  expect_equal(nrow(msens:::.stac_validate(docs, "1.0.0")), 0L)
  expect_silent(msens:::.stac_gate(docs, sdm_version = "1.0.0"))

  # which documents the gate validates: every Item and every dataset Collection, each against the
  # 1.0.0 schema. the rest are not SDM documents: sdm_validate() says `applicable = FALSE`, `ok = NA`
  res  <- lapply(docs, stacsdm4r::sdm_validate, advice = FALSE)
  uses <- vapply(res, function(v) v$applicable, NA)
  type <- vapply(docs, function(j) jsonlite::fromJSON(j, simplifyVector = FALSE)$type, "")
  expect_true(all(uses[type == "Feature"]))
  expect_false(any(uses[type == "Catalog"]))
  not_sdm <- names(docs)[type == "Collection" & !uses]
  expect_setequal(not_sdm, c(sprintf("%s/%s/collection.json", c("v11", "v9", "v7b", "v7"), c("v11", "v9", "v7b", "v7")),
                             "direct/frac_version.json"))
  expect_true(all(vapply(res[uses], function(v) isTRUE(v$ok) && identical(v$schema, "sdm-1.0.0"), NA)))
  expect_true(all(vapply(res[!uses], function(v) is.na(v$ok) && !nrow(v$errors), NA)))
})

test_that("REGRESSION: a version Collection that does not declare the extension is not a gate failure", {
  # sdm_validate() once reported it invalid for lacking the identifier (the live v11/collection.json)
  cfg <- stac_cfg("v11")
  v   <- stacsdm4r::sdm_validate(sdm_fx_json(stac_version_collection(c("am", "gm"), cfg)), advice = FALSE)
  expect_false(v$applicable); expect_identical(v$ok, NA); expect_equal(v$level, "not_applicable")
  expect_equal(nrow(msens:::.stac_validate(list(
    "v11/collection.json" = msens:::.stac_json(stac_version_collection(c("am", "gm"), cfg)),
    "catalog.json"        = msens:::.stac_json(stac_root_catalog(cfg))))), 0L)
})

test_that("stac_build stops on an invalid document with file, JSON pointer and message, and writes nothing", {
  # `annual`: refused by the 1.0.0 schema
  con <- sdm_fx_con(sdm_fx_ds(stac_golden_ds("bad", "density", "annual", "B", year_pub = 2020)))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d   <- tempfile("stac_"); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  e   <- expect_error(stac_build("v9", dir_out = d, con = con, sdm_version = "1.0.0"), class = "msens_stac_invalid")
  expect_equal(e$errors, data.frame(
    file    = c("v9/bad/collection.json", "v9/bad/msens-v9-bad-model_cell.json"),
    pointer = c("/sdm:temporal_interval", "/properties/sdm:temporal_interval"),
    message = "must be one of: static, monthly, seasonal"))
  msg <- conditionMessage(e)
  expect_match(msg, "2 of 6 STAC documents are not valid against the sdm extension 1.0.0", fixed = TRUE)
  expect_match(msg, "v9/bad/msens-v9-bad-model_cell.json  /properties/sdm:temporal_interval  must be one of: static, monthly, seasonal",
               fixed = TRUE)
  expect_match(msg, "Nothing was written", fixed = TRUE)
  # not even the valid dataset, the root or the version Collection
  expect_false(dir.exists(d))
  # the same release is valid under the default 1.1.0, which knows `annual`
  expect_no_error(suppressMessages(stac_build("v9", dir_out = d, con = con)))
  expect_length(list.files(d, recursive = TRUE), 6)
  unlink(d, recursive = TRUE)

  # `weekly`: refused by the default 1.1.0 too, and the gate names the version it held the catalog to
  con2 <- sdm_fx_con(sdm_fx_ds(stac_golden_ds("bad", "density", "weekly", "B", year_pub = 2020)))
  on.exit(DBI::dbDisconnect(con2, shutdown = TRUE), add = TRUE)
  e <- expect_error(stac_build("v9", dir_out = d, con = con2), class = "msens_stac_invalid")
  expect_equal(e$errors, data.frame(
    file    = c("v9/bad/collection.json", "v9/bad/msens-v9-bad-model_cell.json"),
    pointer = c("/sdm:temporal_interval", "/properties/sdm:temporal_interval"),
    message = "must be one of: static, annual, seasonal, monthly"))
  expect_match(conditionMessage(e), "2 of 6 STAC documents are not valid against the sdm extension 1.1.0", fixed = TRUE)
  expect_false(dir.exists(d))
  # the default is the strict gate
  expect_equal(eval(formals(stac_build)$validate)[1], "error")
  expect_error(stac_build("v9", dir_out = d, con = con, validate = "ignore"), "should be one of")
})

test_that("validate = 'warn' turns the gate into a warning and writes the catalog as built", {
  con <- sdm_fx_con(sdm_fx_ds(stac_golden_ds("bad", "density", "weekly", "B", year_pub = 2020)))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d   <- tempfile("stac_"); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  w   <- expect_warning(out <- suppressMessages(stac_build("v9", dir_out = d, con = con, validate = "warn")),
                        class = "msens_stac_invalid")
  expect_equal(nrow(w$errors), 2L)
  expect_match(conditionMessage(w), "v9/bad/collection.json  ", fixed = TRUE)
  expect_match(conditionMessage(w), "The catalog is written anyway", fixed = TRUE)
  expect_equal(out, file.path(d, "catalog.json"))
  expect_setequal(list.files(d, recursive = TRUE), c(
    "catalog.json", "v9/collection.json", "v9/ok/collection.json", "v9/ok/msens-v9-ok-model_cell.json",
    "v9/bad/collection.json", "v9/bad/msens-v9-bad-model_cell.json"))
  bad <- jsonlite::fromJSON(file.path(d, "v9", "bad", "collection.json"), simplifyVector = FALSE)
  expect_equal(bad[["sdm:temporal_interval"]], "weekly")
  # a valid release raises nothing under either setting, and writes the same bytes
  con2 <- sdm_fx_con(sdm_fx_ds()); on.exit(DBI::dbDisconnect(con2, shutdown = TRUE), add = TRUE)
  d1 <- tempfile("stac_"); d2 <- tempfile("stac_"); on.exit(unlink(c(d1, d2), recursive = TRUE), add = TRUE)
  expect_no_warning(suppressMessages(stac_build("v9", dir_out = d1, con = con2, validate = "warn")))
  expect_no_error(suppressMessages(stac_build("v9", dir_out = d2, con = con2)))
  for (f in list.files(d1, recursive = TRUE))
    expect_identical(readLines(file.path(d1, f)), readLines(file.path(d2, f)), info = f)
})

test_that("the gate reaches the assets: a season outside the vocabulary names the asset", {
  nc <- stac_golden_nc(); nc$season[nc$season == "fall"] <- "autumn"
  f  <- tempfile(fileext = ".csv"); on.exit(unlink(f))
  utils::write.csv(nc, f, row.names = FALSE)
  con <- sdm_fx_con(sdm_fx_ds()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  d   <- tempfile("stac_"); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  e   <- expect_error(stac_build("v9", dir_out = d, con = con, nc_csv = f), class = "msens_stac_invalid")
  expect_equal(e$errors$file, sprintf("v9/nc_atl_birds_dens/msens-v9-nc_atl_birds_dens-%s.json", c("COEI", "NOGA")))
  expect_equal(unique(e$errors$pointer), "/assets/autumn/sdm:season")
  expect_equal(unique(e$errors$message), "must be one of: winter, spring, summer, fall")
})

test_that("the gate validates the JSON text as written, and a node that uses sdm: without declaring it", {
  cfg  <- stac_cfg("v9"); ds <- stac_golden_ds("am", source_broad = "AquaMaps")
  item <- stac_model_cell_item(ds, cfg)
  ok   <- sdm_fx_json(item)
  expect_equal(nrow(msens:::.stac_validate(list(a = ok))), 0L)
  # an array left as a scalar is seen in the text; handed the R list, stacsdm4r validates its own
  # serialisation, which boxes the key, and passes it
  item$properties[["sdm:derived_from"]] <- "am"
  e <- msens:::.stac_validate(list("a.json" = sdm_fx_json(item)))
  expect_equal(e$pointer, "/properties/sdm:derived_from"); expect_equal(e$message, "must be array")
  expect_true(stacsdm4r::sdm_validate(item, advice = FALSE)$ok)
  # the identifier dropped from a node that still carries the block, or replaced by the other
  # version's: both are held to the version being written
  for (v in c("1.1.0", "1.0.0")) {
    coll <- stac_dataset_collection(ds, cfg, sdm_version = v)
    ext  <- unclass(coll$stac_extensions)
    expect_equal(nrow(msens:::.stac_validate(list("c.json" = sdm_fx_json(coll)), v)), 0L)
    for (other in list(setdiff(ext, msens:::.sdm_ext_url(v)),
                       c(setdiff(ext, msens:::.sdm_ext_url(v)), msens:::.sdm_ext_url(setdiff(c("1.1.0", "1.0.0"), v))))) {
      coll$stac_extensions <- I(other)
      e <- msens:::.stac_validate(list("c.json" = sdm_fx_json(coll)), v)
      expect_equal(e$pointer, "/stac_extensions")
      expect_equal(e$message, paste("must contain the identifier", stacsdm4r::sdm_extension(v)))
    }
  }
  # an unknown field in the closed sdm: namespace
  coll <- stac_dataset_collection(ds, cfg); coll[["sdm:colormap"]] <- "spectral_r"
  e <- msens:::.stac_validate(list("c.json" = sdm_fx_json(coll)))
  expect_equal(e$pointer, "/sdm:colormap"); expect_match(e$message, "unknown field 'sdm:colormap'", fixed = TRUE)
})

# ---- serialisation ---------------------------------------------------------------------------

test_that("msens' JSON is stacsdm4r::sdm_to_json(arrays = 'inline') byte for byte, but for number rounding", {
  cfg <- stac_cfg("v11"); nc <- stac_golden_nc()
  ds  <- stac_golden_ds("am", "suitability", "monthly", "AquaMaps", citation = "x", native_format = "raster",
                        obs = c("2000-01-01", NA), env = c("2000-01-01", NA))
  nodes <- function(cfg, v = "1.1.0") list(
    stac_root_catalog(cfg), stac_version_collection(c("am", "gm"), cfg),
    stac_dataset_collection(ds, cfg, "i.json", sdm_version = v),
    stac_model_cell_item(ds, cfg, time_periods = c("2019-01", "2019-02"), has_native_asset = TRUE, sdm_version = v),
    stac_model_cell_item(ds, cfg, id_field = "mdl_seq", cog_ex = "https://x.org/a.tif", has_native_asset = TRUE,
                         sdm_version = v),
    stac_season_cog_item(nc[nc$sp_code == "COEI", ], cfg, taxon = stac_golden_taxon(), sdm_version = v))
  # every node of a release (whole-degree bbox), in both versions: the same bytes, so every array
  # msens marks with I() is one stacsdm4r writes as an array, and the reverse
  for (v in c("1.1.0", "1.0.0")) for (node in nodes(cfg, v))
    expect_identical(stacsdm4r::sdm_to_json(node, arrays = "inline"), sdm_fx_json(node), info = paste(v, node$id))
  # the arrays of an area (roles, ids) at length one, and a review
  with_areas <- stac_model_cell_item(ds, cfg, areas = stac_golden_areas(), reviews = stac_golden_reviews())
  expect_identical(stacsdm4r::sdm_to_json(with_areas, arrays = "inline"), sdm_fx_json(with_areas))
  # ...and every golden file of both trees is what sdm_to_json() writes from its parsed document
  for (gold in c(stac_golden_dir("1.0.0"), stac_golden_dir("1.1.0"))) for (f in stac_golden_files(gold)) {
    txt <- paste(readLines(file.path(gold, f), warn = FALSE), collapse = "\n")
    expect_identical(stacsdm4r::sdm_to_json(jsonlite::fromJSON(txt, simplifyVector = FALSE), arrays = "inline"),
                     txt, info = f)
  }
  # the one difference, and why the published bytes stay with jsonlite: msens rounds numbers to
  # four decimals (jsonlite's default, pinned by stac_golden/direct/frac_*.json), stacsdm4r
  # writes them in full
  cfg$bbox <- c(-179.123456789, -18.5, 179.98765, 75.25)
  node <- nodes(cfg)[[2]]
  expect_match(sdm_fx_json(node), "[-179.1235, -18.5, 179.9877, 75.25]", fixed = TRUE)
  expect_match(stacsdm4r::sdm_to_json(node, arrays = "inline"), "[-179.123456789, -18.5, 179.98765, 75.25]", fixed = TRUE)
})

test_that(".stac_write writes exactly what jsonlite::write_json wrote before", {
  node <- stac_model_cell_item(stac_golden_ds("am", source_broad = "AquaMaps"), stac_cfg("v9"))
  f <- tempfile(fileext = ".json"); g <- tempfile(fileext = ".json"); on.exit(unlink(c(f, g)))
  expect_equal(msens:::.stac_write(node, f), f)
  jsonlite::write_json(node, g, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  expect_identical(readBin(f, "raw", file.size(f)), readBin(g, "raw", file.size(g)))
})
