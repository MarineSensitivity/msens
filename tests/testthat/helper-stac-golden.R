# synthetic releases whose whole STAC tree is pinned byte for byte, once per version of the sdm
# extension msens writes ----
# tests/testthat/stac_golden       sdm_version = "1.0.0": written by the stac.R of msens 0.68.5,
#                                  BEFORE the sdm: rules moved to stacsdm4r, and never rewritten
#                                  since, so a difference there is a change of the catalog as it
#                                  was published and not of the fixture
# tests/testthat/stac_gold_1.1 sdm_version = "1.1.0" (the default from msens 0.72.0): the same
#                                  releases, plus what only 1.1.0 can say (sdm:areas from the
#                                  is_mask flag and from an areas table, sdm:reviews)
# regenerate the 1.1.0 tree (only when a change of the output is intended): devtools::load_all();
# source this file; stac_golden_update(). the 1.0.0 tree is not to be regenerated.

# a short folder name for 1.1.0: a path of a package must stay within 100 bytes (R CMD check, portable
# file names)
stac_golden_dir <- function(sdm_version = "1.0.0")
  testthat::test_path(if (sdm_version == "1.0.0") "stac_golden" else "stac_gold_1.1")

# one dataset row; every column the builder reads
stac_golden_ds <- function(ds_key, response_type = "suitability", temporal_res = "static",
                           source_broad = NA_character_, name_short = ds_key, name_display = NA_character_,
                           description = NA_character_, citation = NA_character_, year_pub = NA_integer_,
                           obs = c(NA, NA), env = c(NA, NA), native_format = NA_character_, is_mask = NA) {
  data.frame(
    ds_key = ds_key, name_short = name_short, name_display = name_display, description = description,
    response_type = response_type, temporal_res = temporal_res, source_broad = source_broad,
    citation = citation, year_pub = as.integer(year_pub),
    date_obs_beg = as.Date(obs[1]), date_obs_end = as.Date(obs[2]),
    date_env_beg = as.Date(env[1]), date_env_end = as.Date(env[2]),
    native_format = native_format, is_mask = is_mask, stringsAsFactors = FALSE)
}

stac_golden_con <- function(ds, mdl, native_asset = FALSE, legacy = FALSE) {
  con <- DBI::dbConnect(duckdb::duckdb())
  ds$sort_order <- seq_len(nrow(ds))
  if (legacy) ds$native_format <- NULL
  DBI::dbWriteTable(con, "dataset", ds)
  DBI::dbWriteTable(con, "model", mdl)
  if (native_asset) DBI::dbWriteTable(con, "native_asset", data.frame(
    mdl_key = "am|Fis-1", ds_key = "am", asset_type = "cog", representation = "native",
    asset_url = "https://x.org/marine-atlas/native/am/3004e503c8824a67.tif"))
  con
}

# v8 onward (mdl_key): every response type, every temporal interval, each optional field
stac_golden_con_v11 <- function() {
  ds <- rbind(
    # derived merge: method_detail, value range, no citation, no dates
    stac_golden_ds("ms_merge", "suitability", "static", "MarineSensitivity", "merge", "Merged models",
                   "Merged suitability across datasets", year_pub = 2026),
    # citation (scientific extension), observation window (start/end), environmental vintage
    stac_golden_ds("am", "suitability", "static", "AquaMaps", "am", "AquaMaps", "AquaMaps suitability",
                   citation = "Kaschner et al. (2019) AquaMaps. https://www.aquamaps.org", year_pub = 2019,
                   obs = c("2000-01-01", "2014-12-31"), env = c("2000-01-01", "2014-12-31"),
                   native_format = "raster"),
    # binary -> range; open-ended observation and environmental windows
    # (is_mask: a mask layer of the merged model, written as sdm:areas of ms_merge under 1.1.0)
    stac_golden_ds("rng_iucn", "binary", "static", "IUCN", "iucn", "IUCN ranges", "IUCN range polygons",
                   year_pub = 2025, obs = c("2010-06-15", NA), env = c("2005-01-01", NA),
                   native_format = "vector", is_mask = TRUE),
    # binary; only the end of the environmental window
    stac_golden_ds("ch_nmfs", "binary", "static", "NOAA NMFS", "ch", "NMFS critical habitat",
                   "Critical habitat", year_pub = 2024, env = c(NA, "2020-12-31"), is_mask = TRUE),
    # monthly density with three months: datacube month dimension
    stac_golden_ds("gm", "density", "monthly", "NOAA SEFSC", "gm", "NOAA SEFSC (density)",
                   "Gulf cetacean density", native_format = "raster"),
    # seasonal density with four seasons: datacube season dimension; unknown key -> fallback method
    stac_golden_ds("seas", "density", "seasonal", "NOAA NCCOS", "seas", "Seasonal density",
                   "Seasonal density surfaces", year_pub = 2021),
    # probability; missing interval, authority, display name and description all fall back
    stac_golden_ds("ax", "probability", NA_character_, NA_character_, "ax short"),
    stac_golden_ds("bm", "biomass", "static", "Example Biomass Lab", "bm", "Biomass", "Biomass surfaces"),
    # occurrence; no model rows, so the example tile link falls back to the merge key
    stac_golden_ds("og", "occurrence", "static", "OBIS/GBIF", "og", "Occurrences", "Occurrence grids"),
    # missing response type -> mixed; monthly with ONE period: climatological, no datacube dimension
    stac_golden_ds("zz", NA_character_, "monthly", "Somebody", NA_character_))
  mdl <- data.frame(
    mdl_key = c("ms_merge|WORMS:137209", "am|Fis-1", "rng_iucn|1", "ch_nmfs|7",
                "gm|WORMS:136980|1", "gm|WORMS:136980|2", "gm|WORMS:136980|3",
                "seas|A|winter", "seas|A|spring", "seas|A|summer", "seas|A|fall",
                "ax|1", "bm|1", "zz|1"),
    ds_key  = c("ms_merge", "am", "rng_iucn", "ch_nmfs", "gm", "gm", "gm",
                "seas", "seas", "seas", "seas", "ax", "bm", "zz"),
    time_period = c(NA, NA, NA, NA, "2019-02", "2019-01", "2019-03",
                    "winter", "spring", "summer", "fall", NA, NA, "2019-07"),
    stringsAsFactors = FALSE)
  stac_golden_con(ds, mdl, native_asset = TRUE)
}

# v8 onward whose registry has no time_period column and no native_asset table
stac_golden_con_v9 <- function() {
  ds <- rbind(
    stac_golden_ds("ms_merge", "suitability", "static", "MarineSensitivity", "merge", "Merged models", "merged",
                   year_pub = 2026),
    stac_golden_ds("gm", "density", "monthly", "NOAA SEFSC", "gm", "NOAA SEFSC (density)", "density",
                   native_format = "raster"))
  mdl <- data.frame(mdl_key = c("ms_merge|WORMS:137209", "gm|WORMS:136980"), ds_key = c("ms_merge", "gm"),
                    stringsAsFactors = FALSE)
  stac_golden_con(ds, mdl)
}

# legacy (mdl_seq) release
stac_golden_con_legacy <- function() {
  ds <- rbind(
    stac_golden_ds("ms_merge", "suitability", "static", "MarineSensitivity", "merge", "Merged models", "merged",
                   year_pub = 2026),
    stac_golden_ds("am_0.05", "suitability", "static", "AquaMaps", "am", "AquaMaps", "suitability",
                   citation = "Kaschner et al. (2019) AquaMaps.", year_pub = 2019,
                   obs = c("2000-01-01", "2014-12-31"), env = c("2000-01-01", "2014-12-31")),
    stac_golden_ds("rng_iucn", "binary", "static", "IUCN", "iucn", "IUCN ranges", "ranges", year_pub = 2025,
                   is_mask = TRUE),
    stac_golden_ds("bl", "binary", "static", "BirdLife", "bl", "BirdLife ranges", "ranges", year_pub = 2024,
                   is_mask = TRUE))
  mdl <- data.frame(mdl_seq = c(54241L, 100L, 200L, 300L), ds_key = c("ms_merge", "am_0.05", "rng_iucn", "bl"),
                    time_period = NA_character_, stringsAsFactors = FALSE)
  stac_golden_con(ds, mdl, legacy = TRUE)
}

stac_golden_model_asset <- function() data.frame(
  mdl_seq = c(54241L, 100L, 200L, 300L), ds_key = c("ms_merge", "am_0.05", "rng_iucn", "bl"),
  # bl has no COG: its Item gets no example tile links
  cog_url = c("https://x.org/marine-atlas/cog/usa05/fea392a9c090b6cf.tif",
              "https://x.org/marine-atlas/cog/usa05/8f3828a996ab0ba4.tif",
              "https://x.org/marine-atlas/cog/usa05/0123456789abcdef.tif", NA),
  stringsAsFactors = FALSE)

# NCCOS season-COG metadata: one species with four seasons and two bands, one with two seasons
stac_golden_nc <- function() {
  url <- function(sp, s, v) sprintf("https://x.org/nccos/%s_%s_%s.tif", sp, s, v)
  a <- expand.grid(var = c("n_per_km2", "cv"), season = c("winter", "spring", "summer", "fall"),
                   stringsAsFactors = FALSE)
  b <- data.frame(var = "n_per_km2", season = c("summer", "fall"), stringsAsFactors = FALSE)
  rbind(
    data.frame(ds_key = "nc_atl_birds_dens", sp_code = "COEI", season = a$season, var = a$var,
               cog_url = url("COEI", a$season, a$var), stringsAsFactors = FALSE),
    data.frame(ds_key = "nc_atl_birds_dens", sp_code = "NOGA", season = b$season, var = b$var,
               cog_url = url("NOGA", b$season, b$var), stringsAsFactors = FALSE))
}

# a taxon object as stac_season_cog_item() documents it
stac_golden_taxon <- function() list(
  scientific_name = "Somateria mollissima", common_name = "Common Eider", group = "bird",
  authorities = list(worms = 137074L, botw = "comeid"))

# areas and reviews a workflow hands to stac_build() (1.1.0 only): a gazetteer reference with
# whole-number ids, an area with two roles and no geometry, and rows that name ONE model, which
# belong on that model's Item (the STAC API) and not in the dataset-level static catalog
stac_golden_areas <- function() data.frame(
  ds_key      = c("am", "gm", "am"),
  mdl_key     = c(NA, NA, "am|Fis-1"),
  roles       = c("mask", "background;mask", "mask"),
  title       = c("FAO major fishing areas of the species", "Survey strata", "Regional patch"),
  description = c(NA, "Background points and predictions are limited to the surveyed strata.", NA),
  scheme      = c("fao_areas", "survey_strata", "patch"),
  gazetteer   = c("https://example.org/places", NA, NA),
  ids         = c("27;34", NA, NA),
  href        = c(NA, NA, "https://example.org/patch.geojson"),
  citation    = c("FAO (2020) Major fishing areas. https://example.org/fao", NA, NA),
  stringsAsFactors = FALSE)

stac_golden_reviews <- function() data.frame(
  ds_key               = c("am", "am"),
  mdl_key              = c(NA, "am|Fis-1"),
  reviewer_id          = c("https://example.org/reviewers/7", "https://example.org/reviewers/8"),
  reviewer_affiliation = c("Example Institute", NA),
  date                 = c("2026-11-20", "2026-11-21"),
  rating               = c(4, 2),
  comment              = c("Core range is right.", "Too far north."),
  version              = "v11",
  stringsAsFactors = FALSE)

# build every fixture tree under `dir` with the package's own writers, in one version of the
# extension. 1.0.0 passes no areas or reviews: those fields do not exist there
stac_golden_build <- function(dir, sdm_version = "1.0.0") {
  withr::local_options(msens.atlas_bases = NULL)
  quiet <- function(expr) suppressMessages(expr)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  v       <- sdm_version
  areas   <- if (v != "1.0.0") stac_golden_areas()
  reviews <- if (v != "1.0.0") stac_golden_reviews()
  # the 1.0.0 tree predates msens 0.74.0, which stopped offering the IUCN ranges
  unl     <- if (v != "1.0.0") stac_unlisted() else character()

  # full v8+ release with NCCOS seasonal Items
  nc_csv <- tempfile(fileext = ".csv"); on.exit(unlink(nc_csv), add = TRUE)
  utils::write.csv(stac_golden_nc(), nc_csv, row.names = FALSE)
  con <- stac_golden_con_v11(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  quiet(stac_build("v11", dir_out = file.path(dir, "v11"), con = con, nc_csv = nc_csv, sdm_version = v,
                   areas = areas, reviews = reviews, unlisted = unl))

  # v8+ release without time_period or the pointer table
  con9 <- stac_golden_con_v9(); on.exit(DBI::dbDisconnect(con9, shutdown = TRUE), add = TRUE)
  quiet(stac_build("v9", dir_out = file.path(dir, "v9"), con = con9, sdm_version = v, unlisted = unl))

  # legacy release: with the model registry and the pointer table, then with neither
  conl <- stac_golden_con_legacy(); on.exit(DBI::dbDisconnect(conl, shutdown = TRUE), add = TRUE)
  quiet(stac_build("v7b", dir_out = file.path(dir, "v7b"), con = conl,
                   model_asset = stac_golden_model_asset(), has_native_asset = TRUE, sdm_version = v,
                   unlisted = unl))
  quiet(stac_build("v7", dir_out = file.path(dir, "v7"), con = conl, sdm_version = v, unlisted = unl))

  # node builders called directly: a single-taxon seasonal Item, and a fractional study-area bbox
  cfg <- stac_cfg("v11")
  nc  <- stac_golden_nc()
  msens:::.stac_write(
    stac_season_cog_item(nc[nc$sp_code == "COEI", ], cfg, taxon = stac_golden_taxon(), sdm_version = v),
    file.path(dir, "direct", "season_item_taxon.json"))
  cfg_frac      <- cfg
  cfg_frac$bbox <- c(-179.123456789, -18.5, 179.98765, 75.25)
  ds <- DBI::dbGetQuery(con, "SELECT * FROM dataset WHERE ds_key = 'am'")
  msens:::.stac_write(stac_version_collection("am", cfg_frac), file.path(dir, "direct", "frac_version.json"))
  msens:::.stac_write(stac_dataset_collection(ds, cfg_frac, "x.json", sdm_version = v),
                      file.path(dir, "direct", "frac_dataset.json"))
  msens:::.stac_write(stac_model_cell_item(ds, cfg_frac, mdl_key_ex = "am|Fis-1", has_native_asset = TRUE,
                                           sdm_version = v),
                      file.path(dir, "direct", "frac_item.json"))

  # root catalog: registered out of order, then aliased for the other origin
  f <- file.path(dir, "register", "catalog.json")
  dir.create(dirname(f), showWarnings = FALSE)
  for (v in c("v9", "v7", "v10", "v7b", "v11", "v7b")) stac_catalog_register(f, v)
  stac_catalog_alias_write(stac_catalog_alias(f), file.path(dir, "alias", "catalog.json"))
  invisible(dir)
}

stac_golden_files <- function(dir) sort(list.files(dir, recursive = TRUE))

# overwrite the expected 1.1.0 tree with what the loaded code writes. the 1.0.0 tree is the
# catalog as it was published: it is compared against, never rewritten
stac_golden_update <- function(sdm_version = "1.1.0") {
  stopifnot("the 1.0.0 golden tree is not to be regenerated" = sdm_version != "1.0.0")
  # the store the test pins, else every href of the tree moves to the storage host
  withr::local_envvar(MSENS_STORE_BASE = "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public")
  dir <- stac_golden_dir(sdm_version)
  unlink(dir, recursive = TRUE)
  stac_golden_build(dir, sdm_version)
  message(length(stac_golden_files(dir)), " golden files written to ", dir)
  invisible(dir)
}
