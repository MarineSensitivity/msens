# generate a static STAC catalog (with the sdm: extension) from the msens stores ----
# see the sdm extension: https://oceanmetrics.io/stac-sdm
# the catalog describes the cloud-native artifacts msens already writes (GeoParquet,
# COGs) plus the live DuckDB-SQL TiTiler endpoint, with the prediction interval
# (month/season) made explicit via the datacube extension + sdm:* phenology fields.
#
# the rules of the sdm extension itself (its identifier, the names and vocabularies of the sdm:
# block, the Taxon Object, validation against the JSON Schema) come from the stacsdm4r package.
# what stays here is what is specific to the Marine Sensitivity Toolkit: the release layout, the
# dataset -> field mappings, the links between nodes, and the exact JSON layout of the published
# catalog (key order, arrays on one line), which tests/testthat/stac_golden pins byte for byte.

# versions of the sdm extension msens can write, the default first: the released 1.1.0, and the
# 1.0.0 the catalog was published in until msens 0.72.0 (still pinned byte for byte). every
# builder takes `sdm_version`; the identifier is read from the specification bundled with stacsdm4r
SDM_VERSIONS <- c("1.1.0", "1.0.0")
.sdm_version <- function(sdm_version = SDM_VERSIONS) match.arg(sdm_version, SDM_VERSIONS)
.sdm_ext_url <- function(sdm_version = SDM_VERSIONS) stacsdm4r::sdm_extension(.sdm_version(sdm_version))

DATACUBE_EXT   <- "https://stac-extensions.github.io/datacube/v2.2.0/schema.json"
TABLE_EXT      <- "https://stac-extensions.github.io/table/v1.2.0/schema.json"
RASTER_EXT     <- "https://stac-extensions.github.io/raster/v1.1.0/schema.json"
WML_EXT        <- "https://stac-extensions.github.io/web-map-links/v1.2.0/schema.json"
ALT_EXT        <- "https://stac-extensions.github.io/alternate-assets/v1.2.0/schema.json"
VERSION_EXT    <- "https://stac-extensions.github.io/version/v1.2.0/schema.json"
SCI_EXT        <- "https://stac-extensions.github.io/scientific/v1.0.0/schema.json"
ITEM_ASSETS_EXT<- "https://stac-extensions.github.io/item-assets/v1.0.0/schema.json"

#' Default configuration (base URLs) for STAC generation
#'
#' Mirrors the `is_prod`/`pmtiles_base_url` pattern: defaults point at the public
#' marinesensitivity.org hosts, read from [atlas_bases()]. Override for local or
#' MMA-internal deployments with `options(msens.atlas_bases = ...)`.
#'
#' @param version data version (e.g. "v7")
#' @return named list of base URLs + the study-area bbox
#' @export
#' @concept stac
stac_cfg <- function(version = "v7") {
  b <- atlas_bases()
  list(
    version      = version,
    # static catalog tree (served from /share/public/stac)
    stac_base    = b$stac,
    # versioned derived data: GeoParquet, COGs, GeoPackages (served from /share/data/derived)
    data_base    = paste0(b$file, "/derived"),
    file_base    = b$file,
    # custom DuckDB-SQL TiTiler factory (mounted at /msens on the titiler host)
    titiler_base = b$titiler_legacy,
    # pg_tileserv vector tiles
    pg_base      = "https://tile.marinesensitivity.org",
    # v8 partitioned-Parquet release (path-style; the dotted bucket breaks vhost TLS)
    atlas_base   = b$atlas,
    # full study-area bbox [W,S,E,N] (US EEZ incl. Pacific territories + Alaska)
    bbox         = c(-180, -18, 180, 75))
}

#' Encode SQL as urlsafe base64 for the TiTiler `sql=` query parameter
#'
#' Matches `server/titiler/factory.py::_decode_sql` (`urlsafe_b64decode`, padding
#' optional). Use the result directly in `?sql=` on the /msens endpoints.
#'
#' @param sql a single `SELECT cell_id, value ...` statement
#' @return urlsafe base64 string (padding stripped)
#' @importFrom base64enc base64encode
#' @export
#' @concept stac
sdm_sql_b64 <- function(sql) {
  b64 <- base64enc::base64encode(charToRaw(sql))
  sub("=+$", "", chartr("+/", "-_", b64))
}

# ---- internal mappers -------------------------------------------------------

# dataset.response_type -> sdm:response_type enum
.sdm_response_type <- function(x) {
  switch(
    x %or% "mixed",
    suitability = "suitability",
    binary      = "range",
    probability = "probability",
    density     = "density",
    biomass     = "biomass",
    occurrence  = "occurrence",
    "mixed")
}

# ds_key -> sdm:method (open vocab); fall back by source
.sdm_method <- function(ds_key, source_broad = NA_character_) {
  m <- c(
    am                  = "env_envelope",
    am_0.05             = "env_envelope",   # v7 alias
    bl                  = "expert_range_polygon",
    rng_iucn            = "expert_range_polygon",
    rng_fws             = "expert_range_polygon",
    rng_turtle_swot_dps = "expert_range_polygon",
    ch_fws              = "critical_habitat",
    ch_nmfs             = "critical_habitat",
    ca_nmfs             = "core_area",
    ms_merge            = "derived_merge",
    gm                  = "density_surface_model",
    nc_atl_birds_dens   = "density_surface_model",
    nc_pac_birds_dens   = "density_surface_model")
  if (ds_key %in% names(m)) return(unname(m[ds_key]))
  "expert_range_polygon"
}

# value unit + nominal range by response type
.sdm_value <- function(response_type) {
  switch(
    response_type,
    suitability = list(unit = "percent",  range = c(0, 100)),
    density     = list(unit = "n_per_km2", range = NULL),
    biomass     = list(unit = "kg_per_km2", range = NULL),
    range       = list(unit = "unitless", range = c(0, 1)),
    probability = list(unit = "unitless", range = c(0, 1)),
    list(unit = NULL, range = NULL))
}

`%or%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

.iso <- function(d) {
  if (is.null(d) || is.na(d)) return(NULL)
  paste0(format(as.Date(d), "%Y-%m-%d"), "T00:00:00Z")
}

# one node as the pretty JSON text msens publishes (arrays preserved at length 1 via I()).
# stacsdm4r::sdm_to_json(arrays = "inline") writes the same bytes for every node whose numbers
# have at most four decimals (test-stac-sdm.R asserts it), which is every node of a release: the
# study-area bbox is whole degrees. it writes numbers in full, though, where jsonlite's default
# rounds to four decimals, and stac_golden pins that rounding for a fractional bbox, so the
# published bytes stay with jsonlite until that difference is accepted on purpose.
.stac_json <- function(obj) jsonlite::toJSON(
  obj, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")

# write JSON text as jsonlite::write_json() does
.stac_write_json <- function(json, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(json, path, useBytes = TRUE)
  invisible(path)
}

# write one node to disk
.stac_write <- function(obj, path) .stac_write_json(.stac_json(obj), path)

# ---- the sdm: block, through stacsdm4r ----------------------------------------------------

# key order of the sdm: block on a dataset Collection and its model-surface Item, as published
# since v7. stacsdm4r::sdm_props() returns the order of the specification's field table instead.
SDM_BLOCK_ORDER <- paste0("sdm:", c(
  "response_type", "method", "source_authority", "temporal_interval", "value_unit", "value_range",
  "climatological", "method_detail", "env_datetime"))

# the sdm: block from plain arguments (those of stacsdm4r::sdm_props(), NULL = absent).
# sdm_props() names the fields and, with check = TRUE, checks them against the bundled JSON Schema
# of `sdm_version`; msens only puts the keys of `order` first (the fields that came with 1.1.0,
# sdm:areas and sdm:reviews, follow in the order of the specification's field table) and keeps
# the arrays of an area on one line. stac_build() passes check = FALSE so that its gate reports
# an invalid block together with its file instead of stopping at the first dataset.
.sdm_block <- function(args, order = SDM_BLOCK_ORDER, check = TRUE, sdm_version = SDM_VERSIONS) {
  p <- do.call(stacsdm4r::sdm_props, c(args, list(version = .sdm_version(sdm_version), check = check)))
  if (!is.null(p[["sdm:areas"]])) p[["sdm:areas"]] <- lapply(p[["sdm:areas"]], function(a) {
    a$roles <- I(unlist(a$roles))
    if (!is.null(a$ids)) a$ids <- I(unlist(a$ids))
    a
  })
  p[c(intersect(order, names(p)), setdiff(names(p), order))]
}

# a Taxon Object through stacsdm4r::sdm_taxon() (schema check; whole-number authority ids as
# integers; NULL members dropped), in the key order the caller gave
.sdm_taxon <- function(taxon, check = TRUE, sdm_version = SDM_VERSIONS) {
  if (is.null(taxon)) return(NULL)
  stopifnot("`taxon` must be a named list" = is.list(taxon), !is.null(names(taxon)))
  t <- do.call(stacsdm4r::sdm_taxon, c(taxon, list(version = .sdm_version(sdm_version), check = check)))
  t[intersect(names(taxon), names(t))]
}

# ---- sdm:areas and sdm:reviews (extension 1.1.0) -------------------------------------------

# `scheme` of the mask layers msens knows, by dataset key (an open vocabulary: `iucn_range` is the
# specification's own value, the others name the source as plainly). a key not listed gets none.
MASK_SCHEMES <- c(
  rng_iucn            = "iucn_range",
  bl                  = "birdlife_range",
  rng_fws             = "fws_range",
  rng_turtle_swot_dps = "swot_dps_range",
  ch_nmfs             = "critical_habitat",
  ch_fws              = "critical_habitat",
  ca_nmfs             = "core_area",
  dps_nmfs            = "esa_listed_entity")

# optional text columns of an areas table and of a reviews table
AREA_COLS   <- c("title", "description", "scheme", "gazetteer", "asset", "href", "citation")
REVIEW_COLS <- c("reviewer_name", "reviewer_id", "reviewer_affiliation", "comment", "version")

# areas and reviews came with 1.1.0: a table handed over for 1.0.0 is a mistake, not something
# to drop silently
.sdm_needs_1_1 <- function(sdm_version, areas = NULL, reviews = NULL) {
  stopifnot(
    "`areas` and `reviews` need sdm_version = \"1.1.0\": sdm:areas and sdm:reviews came with that version" =
      sdm_version != "1.0.0" || (is.null(areas) && is.null(reviews)))
  invisible(TRUE)
}

# text column with blanks as NA
.stac_text <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

# one cell that holds several values: a list cell as it is, text split at `;`
.stac_split <- function(x) {
  if (is.list(x))   x <- unlist(x)
  if (is.factor(x)) x <- as.character(x)
  x <- x[!is.na(x)]
  if (is.character(x)) {
    x <- trimws(unlist(strsplit(x, ";", fixed = TRUE)))
    x <- x[nzchar(x)]
  }
  x
}

# identifiers of an area: whole numbers (also as text of digits) are integers, the rest strings
.stac_ids <- function(x) {
  x <- .stac_split(x)
  if (!length(x)) return(NULL)
  if (is.character(x) && !all(grepl("^[0-9]{1,9}$", x))) return(x)
  x <- as.numeric(x)
  stopifnot("the `ids` of an area must be strings or whole numbers" = all(x == round(x)))
  if (all(abs(x) < .Machine$integer.max)) as.integer(x) else x
}

# an areas table in its canonical shape: ds_key, mdl_key (NA = the whole dataset), roles and ids
# as list columns, every optional text column present (NA = absent); other columns are kept
.stac_area_tbl <- function(areas) {
  if (is.null(areas)) return(NULL)
  stopifnot(
    "`areas` must be a data frame"               = is.data.frame(areas),
    "`areas` needs the columns ds_key and roles" = all(c("ds_key", "roles") %in% names(areas)))
  a <- as.data.frame(areas, stringsAsFactors = FALSE)
  n <- nrow(a)
  for (k in setdiff(c("mdl_key", AREA_COLS), names(a))) a[[k]] <- rep(NA_character_, n)
  for (k in c("ds_key", "mdl_key", AREA_COLS))          a[[k]] <- .stac_text(a[[k]])
  a$roles <- I(lapply(seq_len(n), function(i) as.character(.stac_split(areas$roles[i]))))
  a$ids   <- I(lapply(seq_len(n), function(i) if ("ids" %in% names(areas)) .stac_ids(areas$ids[i])))
  stopifnot(
    "every area needs a ds_key"         = !anyNA(a$ds_key),
    "every area needs at least one role" = all(lengths(a$roles) > 0))
  a
}

# a reviews table in its canonical shape: ds_key, mdl_key, the reviewer columns, date (text),
# rating (integer), comment, version
.stac_review_tbl <- function(reviews) {
  if (is.null(reviews)) return(NULL)
  stopifnot(
    "`reviews` must be a data frame"              = is.data.frame(reviews),
    "`reviews` needs the columns ds_key and date" = all(c("ds_key", "date") %in% names(reviews)),
    "`reviews` needs reviewer_name, reviewer_id or reviewer_affiliation" =
      any(c("reviewer_name", "reviewer_id", "reviewer_affiliation") %in% names(reviews)))
  r <- as.data.frame(reviews, stringsAsFactors = FALSE)
  n <- nrow(r)
  for (k in setdiff(c("mdl_key", REVIEW_COLS), names(r))) r[[k]] <- rep(NA_character_, n)
  for (k in c("ds_key", "mdl_key", REVIEW_COLS))          r[[k]] <- .stac_text(r[[k]])
  r$date   <- if (inherits(r$date, c("Date", "POSIXt"))) format(r$date, "%Y-%m-%d") else .stac_text(r$date)
  rating   <- if ("rating" %in% names(r)) r$rating else rep(NA_real_, n)
  r$rating <- suppressWarnings(as.numeric(rating))
  stopifnot(
    # a rating that is not a number is refused, not dropped
    "a rating must be a whole number from 1 to 5 (or empty)" = !any(is.na(r$rating) & !is.na(.stac_text(rating))),
    "every review needs a ds_key" = !anyNA(r$ds_key),
    # the day the review was made: never filled in with today's date
    "every review needs a date"   = !anyNA(r$date))
  r
}

# two canonical tables, one after the other (either may be NULL); NULL when no row is left
.stac_rows <- function(a, b) {
  x <- dplyr::bind_rows(a, b)
  if (nrow(x)) x else NULL
}

# rows of a canonical table for one dataset: those that name no model and, with `mdl_key`, those
# of that model
.stac_rows_of <- function(x, ds_key, mdl_key = NULL) {
  stopifnot(
    "`ds_key` must be one dataset key" = is.character(ds_key) && length(ds_key) == 1 && !is.na(ds_key),
    "`mdl_key` must be NULL or one model key" = is.null(mdl_key) || (is.character(mdl_key) && length(mdl_key) == 1))
  x[which(x$ds_key == ds_key & (is.na(x$mdl_key) | x$mdl_key %in% mdl_key)), , drop = FALSE]
}

# one object per row, built by `make(i)`; an error names the table and the row and keeps its
# class (stacsdm4r's `sdm_invalid`, `sdm_contact_detail`)
.stac_objects <- function(x, what, make) {
  if (!nrow(x)) return(NULL)
  lapply(seq_len(nrow(x)), function(i) tryCatch(make(i), error = function(e) {
    e$message <- sprintf("%s, row for ds_key '%s'%s: %s", what, x$ds_key[i],
                         if (is.na(x$mdl_key[i])) "" else sprintf(" and mdl_key '%s'", x$mdl_key[i]), e$message)
    stop(e)
  }))
}

#' Area Objects (`sdm:areas`) of a dataset or a model, from a table of areas
#'
#' `sdm:areas` (extension 1.1.0) lists the areas that limited a model, so that a reader does not
#' take "no value here" for "not suitable here". This turns the rows of a plain table into Area
#' Objects with [stacsdm4r::sdm_area()]. It is how a workflow passes areas to [stac_build()] and
#' to [stac_api_items_sql()]: msens writes on its own only the mask layers a release records
#' ([stac_mask_areas()]).
#'
#' Columns of `areas`, one row per area:
#' \describe{
#'   \item{`ds_key`}{REQUIRED. The dataset whose models the area limited.}
#'   \item{`mdl_key`}{The one model it limited. Missing (`NA`) = every model of the dataset: the
#'     area is written on the dataset's Collection, on its model-surface Item and on each of its
#'     per-model Items. A row that names a model is written on that model's Item only.}
#'   \item{`roles`}{REQUIRED. `mask` (the surface is kept only inside the area), `background`
#'     (background or pseudo-absence points were drawn inside it), or both as `"background;mask"`
#'     (or a list column).}
#'   \item{`title`, `description`}{Name of the area; how it was chosen or made.}
#'   \item{`scheme`}{The set of areas it comes from: `iucn_range`, `worms_distribution`,
#'     `fao_areas`, `marine_realms`, `eez`, `lme`, `meow`, `buffer`, `convex_hull`, or another
#'     honest name (open vocabulary).}
#'   \item{`gazetteer`, `ids`}{URL of a gazetteer and the identifiers of the areas in it,
#'     `;`-separated (or a list column); whole numbers are written as numbers. Only for
#'     identifiers that really resolve there.}
#'   \item{`asset`, `href`}{Key of an asset with role `area` in the same document, or URL of the
#'     geometry or of the dataset it was taken from.}
#'   \item{`citation`}{Reference for the set of areas.}
#' }
#' A blank cell is an absent field. Other columns are ignored.
#'
#' @param areas data frame of areas (see the columns above), or `NULL`
#' @param ds_key dataset key
#' @param mdl_key `NULL` (default) for the areas of the whole dataset, or a model key to add that
#'   model's own
#' @return list of Area Objects in row order, or `NULL` when there is none
#' @examples
#' areas <- data.frame(
#'   ds_key = "am", roles = "mask", scheme = "fao_areas", title = "FAO major fishing areas",
#'   gazetteer = "https://example.org/places", ids = "fao:27;fao:34")
#' stac_areas(areas, "am")
#' @export
#' @concept stac
stac_areas <- function(areas, ds_key, mdl_key = NULL) {
  a <- .stac_area_tbl(areas)
  if (is.null(a)) return(NULL)
  a <- .stac_rows_of(a, ds_key, mdl_key)
  v <- function(k, i) if (is.na(a[[k]][i])) NULL else a[[k]][i]
  .stac_objects(a, "areas", function(i) stacsdm4r::sdm_area(
    roles = a$roles[[i]], title = v("title", i), description = v("description", i),
    scheme = v("scheme", i), gazetteer = v("gazetteer", i), ids = a$ids[[i]], asset = v("asset", i),
    href = v("href", i), citation = v("citation", i)))
}

#' Review Objects (`sdm:reviews`) of a dataset or a model, from a table of reviews
#'
#' `sdm:reviews` (extension 1.1.0) records that someone who knows the taxon or the region looked
#' at a surface. This turns the rows of a plain table into Review Objects with
#' [stacsdm4r::sdm_review()]. No release table records reviews, so every review comes through
#' this table.
#'
#' Columns of `reviews`, one row per review:
#' \describe{
#'   \item{`ds_key`, `mdl_key`}{The dataset and, optionally, the one model reviewed; as in
#'     [stac_areas()].}
#'   \item{`reviewer_name`, `reviewer_id`, `reviewer_affiliation`}{Who reviewed; at least one per
#'     row. `reviewer_id` is an `http(s)` URL: an ORCID iD, an OceanExpert profile, or a URL the
#'     publisher issues. A STAC document is public: an `@` in any of the three (an email address)
#'     is refused.}
#'   \item{`date`}{REQUIRED. Day of the review, `YYYY-MM-DD` (text or `Date`). It is never
#'     filled in.}
#'   \item{`rating`}{Whole number from 1 (the surface does not match what the reviewer knows) to
#'     5 (it does).}
#'   \item{`comment`}{What the reviewer found.}
#'   \item{`version`}{The release reviewed, e.g. `v11`: a review does not carry over to a new
#'     run of the model.}
#' }
#'
#' @param reviews data frame of reviews (see the columns above), or `NULL`
#' @param ds_key dataset key
#' @param mdl_key `NULL` (default) for the reviews of the whole dataset, or a model key to add
#'   that model's own
#' @return list of Review Objects in row order, or `NULL` when there is none
#' @examples
#' reviews <- data.frame(
#'   ds_key = "am", reviewer_id = "https://example.org/reviewers/7", date = "2026-11-20",
#'   rating = 4, comment = "Core range is right.", version = "v11")
#' stac_reviews(reviews, "am")
#' @export
#' @concept stac
stac_reviews <- function(reviews, ds_key, mdl_key = NULL) {
  r <- .stac_review_tbl(reviews)
  if (is.null(r)) return(NULL)
  r <- .stac_rows_of(r, ds_key, mdl_key)
  v <- function(k, i) if (is.na(r[[k]][i])) NULL else r[[k]][i]
  .stac_objects(r, "reviews", function(i) stacsdm4r::sdm_review(
    reviewer = stacsdm4r::sdm_reviewer(
      name = v("reviewer_name", i), id = v("reviewer_id", i), affiliation = v("reviewer_affiliation", i)),
    date = r$date[i], rating = v("rating", i), comment = v("comment", i), version = v("version", i)))
}

#' Mask areas of the merged dataset, from the `is_mask` flag of the `dataset` table
#'
#' The one constraint a release records about its models: `dataset.is_mask` flags the datasets
#' (expert ranges, critical habitat) whose footprints mask the merged model. The merged surface
#' of a taxon that has a surface in a mask layer is kept only inside the taxon's mask layers
#' ([merge_sql()]: suitability beyond the expert range never enters the merged surface; how the
#' mask layers of one taxon combine is the merge rule of the release). Each
#' flagged dataset becomes one area with role `mask` of the merged dataset: `title` from its
#' display name, `scheme` from its key where msens knows one (`rng_iucn` is `iucn_range`),
#' `citation` from its citation, and `href` the dataset's own Collection in the catalog, where
#' the per-taxon geometries are. No `gazetteer` or `ids`: the ranges are not entries of a
#' gazetteer.
#'
#' @param datasets the `dataset` table (`ds_key`, `is_mask`, and where present `name_display`,
#'   `name_short`, `citation`), in the order the areas are written
#' @param cfg config from [stac_cfg()]
#' @param ds_key key of the merged dataset the areas belong to (default `"ms_merge"`)
#' @return an areas table for [stac_areas()] with the extra column `mask_ds_key` (the dataset
#'   each area comes from), or `NULL` when the table has no `is_mask` column, no merged dataset
#'   or no mask layer
#' @export
#' @concept stac
stac_mask_areas <- function(datasets, cfg, ds_key = "ms_merge") {
  stopifnot(
    "`datasets` must be the dataset table (a data frame with ds_key)" = is.data.frame(datasets) && "ds_key" %in% names(datasets),
    "`ds_key` must be one dataset key" = is.character(ds_key) && length(ds_key) == 1 && !is.na(ds_key))
  if (!"is_mask" %in% names(datasets) || !ds_key %in% datasets$ds_key) return(NULL)
  m <- datasets[which(as.logical(datasets$is_mask) & datasets$ds_key != ds_key), , drop = FALSE]
  if (!nrow(m)) return(NULL)
  col <- function(k) if (k %in% names(m)) .stac_text(m[[k]]) else rep(NA_character_, nrow(m))
  title <- col("name_display")
  title[is.na(title)] <- col("name_short")[is.na(title)]
  title[is.na(title)] <- m$ds_key[is.na(title)]
  .stac_area_tbl(data.frame(
    ds_key      = ds_key,
    mdl_key     = NA_character_,
    roles       = "mask",
    title       = title,
    description = paste(
      "Mask layer of the merged model (is_mask in the release's dataset table): the merged surface of a",
      "taxon that has a surface in this dataset is kept only inside the taxon's mask layers."),
    scheme      = unname(MASK_SCHEMES[m$ds_key]),
    href        = paste0(cfg$stac_base, "/", cfg$version, "/", m$ds_key, "/collection.json"),
    citation    = col("citation"),
    mask_ds_key = m$ds_key,
    stringsAsFactors = FALSE))
}

# ---- node builders ----------------------------------------------------------

#' Build the SDM properties block shared by Collections and Items
#'
#' Maps one row of the `dataset` table to the fields of the `sdm` STAC extension. The block is
#' assembled and checked by [stacsdm4r::sdm_props()] against the JSON Schema of the extension
#' version asked for, then returned in the key order the catalog has always used.
#'
#' @param ds one-row data.frame from the `dataset` table
#' @param check `TRUE` (default) stops when the block is not valid against the extension's schema
#'   (e.g. a `temporal_res` outside `static` / `monthly` / `seasonal`, or `annual`, which only
#'   1.1.0 knows). `FALSE` returns the block as mapped; [stac_build()] uses it so that its
#'   validation gate reports every invalid document with its file.
#' @param sdm_version version of the `sdm` extension to write: `"1.1.0"` (default, the released
#'   one) or `"1.0.0"` (the catalog as published until msens 0.72.0)
#' @param areas,reviews optional tables of areas and of expert reviews (see [stac_areas()] and
#'   [stac_reviews()]). The rows of this dataset that name no model are written as `sdm:areas` and
#'   `sdm:reviews`. Only with `sdm_version = "1.1.0"`: the fields came with that version, and a
#'   table given for `"1.0.0"` is an error.
#' @return named list of core + optional sdm: fields
#' @importFrom stacsdm4r sdm_area sdm_extension sdm_props sdm_review sdm_reviewer sdm_spatial_key
#' @importFrom stacsdm4r sdm_taxon sdm_validate
#' @importFrom dplyr bind_rows
#' @export
#' @concept stac
stac_sdm_props <- function(ds, check = TRUE, sdm_version = c("1.1.0", "1.0.0"), areas = NULL,
                           reviews = NULL) {
  sdm_version <- .sdm_version(sdm_version)
  .sdm_needs_1_1(sdm_version, areas, reviews)
  rt  <- .sdm_response_type(ds$response_type)
  v   <- .sdm_value(rt)
  ti  <- ds$temporal_res %or% "static"
  env <- c(.iso(ds$date_env_beg) %or% NA, .iso(ds$date_env_end) %or% NA)
  .sdm_block(check = check, sdm_version = sdm_version, args = list(
    response_type     = rt,
    method            = .sdm_method(ds$ds_key, ds$source_broad),
    source_authority  = ds$source_broad %or% "MarineSensitivity",
    temporal_interval = ti,
    value_unit        = v$unit,
    value_range       = v$range,
    climatological    = if (ti %in% c("monthly", "seasonal")) TRUE,
    method_detail     = if (identical(ds$ds_key, "ms_merge"))
      "max / multiplicative merge across contributing datasets",
    env_datetime      = if (!all(is.na(env))) env,
    areas             = stac_areas(areas, ds$ds_key),
    reviews           = stac_reviews(reviews, ds$ds_key)))
}

#' Dataset Collection node
#'
#' @param ds one-row data.frame from the `dataset` table
#' @param cfg config from [stac_cfg()]
#' @param item_files file names of the Collection's Items, linked as `./<file>`
#' @param check,sdm_version,areas,reviews passed to [stac_sdm_props()]
#' @param unlisted datasets a release uses but does not offer ([stac_unlisted()]): no CC-BY licence
#' @return STAC Collection as a list
#' @export
#' @concept stac
stac_dataset_collection <- function(ds, cfg, item_files = character(), check = TRUE,
                                    sdm_version = c("1.1.0", "1.0.0"), areas = NULL, reviews = NULL,
                                    unlisted = stac_unlisted()) {
  sdm_version <- .sdm_version(sdm_version)
  obs_beg <- .iso(ds$date_obs_beg); obs_end <- .iso(ds$date_obs_end)
  if (is.null(obs_beg)) obs_beg <- paste0(ds$year_pub %or% 2025, "-01-01T00:00:00Z")
  has_cite <- !is.null(ds$citation) && !is.na(ds$citation)
  exts <- if (has_cite) c(VERSION_EXT, SCI_EXT, ITEM_ASSETS_EXT, .sdm_ext_url(sdm_version))
          else          c(VERSION_EXT, ITEM_ASSETS_EXT, .sdm_ext_url(sdm_version))
  node <- c(list(
    type           = "Collection",
    stac_version   = "1.0.0",
    stac_extensions= I(exts),
    id             = paste0("msens-", cfg$version, "-", ds$ds_key),
    title          = ds$name_display %or% ds$name_short %or% ds$ds_key,
    description    = ds$description %or% ds$name_short %or% ds$ds_key,
    license        = .stac_license(ds$ds_key, unlisted),
    extent         = list(
      spatial  = list(bbox     = list(I(cfg$bbox))),
      temporal = list(interval = list(I(c(obs_beg, obs_end %or% NA))))),
    version        = cfg$version,
    deprecated     = FALSE),
    stac_sdm_props(ds, check = check, sdm_version = sdm_version, areas = areas, reviews = reviews),
    list(
      item_assets = list(data = list(
        type  = "application/vnd.apache.parquet",
        roles = I("data"),
        title = "Per-taxon surfaces (GeoParquet of model_cell rows)")),
      links = c(
        list(
          list(rel = "root",   href = "../../catalog.json"),
          list(rel = "parent", href = "../collection.json"),
          list(rel = "self",   href = paste0(
            cfg$stac_base, "/", cfg$version, "/", ds$ds_key, "/collection.json"))),
        if (ds$ds_key == "rng_iucn" && "rng_iucn" %in% unlisted) list(list(rel = "license", href = "https://www.iucnredlist.org/terms/terms-of-use",
                                               title = "IUCN Red List Terms and Conditions of Use")),
        lapply(item_files, function(f) list(rel = "item", href = paste0("./", f))))))
  if (has_cite)
    node[["sci:citation"]] <- ds$citation
  node
}

#' Model-surface Item for a (DuckDB-backed) dataset
#'
#' Describes the dataset's per-taxon surfaces as a static GeoParquet asset plus
#' the live DuckDB-SQL TiTiler endpoint (as a web-map link + an alternate asset),
#' parameterized by `{mdl_seq}`. If the dataset has more than one prediction
#' interval, a datacube temporal/season dimension enumerates them.
#'
#' The data asset is a table keyed by `cell_id`, with no geometry column. With
#' `sdm_version = "1.1.0"` it says so in the fields that version added for such a table:
#' `sdm:spatial_key` (`column` `cell_id`, `scheme` `grid`, `href` the release's `tables/cell.parquet`,
#' which holds the centre and the attributes of every cell under the same `cell_id`) and
#' `sdm:value_column` (`val`). With `"1.0.0"` it keeps the stand-in that version was published
#' with, `table:primary_geometry` naming `cell_id`. The registry asset of a legacy release maps a
#' model to its COG and holds no surface, so it carries neither.
#'
#' @param ds one-row data.frame from `dataset`
#' @param cfg config from [stac_cfg()]
#' @param time_periods character vector of distinct `model.time_period` for the dataset
#' @param mdl_key_ex a representative `mdl_key` of the dataset, baked into the example tile links
#' @param id_field `"mdl_key"` (v8 onward) or `"mdl_seq"` — a LEGACY release (v1–v7b, `usa05` grid).
#'   A legacy release publishes no `dist_merged/` Parquet and is not served by the SQL tile
#'   factory: its surfaces are one content-addressed COG per model, registered in
#'   `tables/model_asset.parquet`, so that registry is the Item's data asset and the example tile
#'   links go through titiler's stock `/cog`.
#' @param has_native_asset `TRUE` when the release publishes `tables/native_asset.parquet` (the pointer
#'   table of per-model COG / PMTiles files in the content-addressed store); a raster or vector dataset
#'   then gets one `native_asset` asset linking it. `FALSE` (default) emits no per-model file asset
#'   rather than a dead link. [stac_build()] sets it from the release's tables.
#' @param cog_ex for a legacy release, the `cog_url` of a representative model (example links);
#'   `NA` omits the links rather than inventing one.
#' @param check,sdm_version,areas,reviews passed to [stac_sdm_props()]
#' @return STAC Item as a list
#' @export
#' @concept stac
stac_model_cell_item <- function(ds, cfg, time_periods = NULL, mdl_key_ex = NA_character_,
                                 id_field = c("mdl_key", "mdl_seq"), cog_ex = NA_character_,
                                 has_native_asset = FALSE, check = TRUE,
                                 sdm_version = c("1.1.0", "1.0.0"), areas = NULL, reviews = NULL) {
  id_field    <- match.arg(id_field)
  sdm_version <- .sdm_version(sdm_version)
  if (id_field == "mdl_seq")
    return(.stac_model_cell_item_legacy(ds, cfg, cog_ex = cog_ex, has_native_asset = has_native_asset,
                                        check = check, sdm_version = sdm_version, areas = areas,
                                        reviews = reviews))
  id     <- paste0("msens-", cfg$version, "-", ds$ds_key, "-model_cell")
  props  <- stac_sdm_props(ds, check = check, sdm_version = sdm_version, areas = areas, reviews = reviews)
  obs_beg<- .iso(ds$date_obs_beg); obs_end <- .iso(ds$date_obs_end)
  if (!is.null(obs_beg) && !is.null(obs_end)) {
    props$datetime <- NULL; props$start_datetime <- obs_beg; props$end_datetime <- obs_end
  } else {
    props$datetime <- paste0(ds$year_pub %or% 2025, "-01-01T00:00:00Z")
  }
  props$title       <- paste0(ds$name_display %or% ds$ds_key, " surfaces, ", cfg$version)
  props$description  <- paste0(
    "Per-taxon model surfaces stored as model_cell rows; served statically as ",
    "GeoParquet and dynamically via the DuckDB-SQL TiTiler endpoint.")

  exts <- c(TABLE_EXT, WML_EXT, ALT_EXT, .sdm_ext_url(sdm_version))

  # multi-interval -> datacube dimension (months or seasons)
  is_monthly  <- identical(ds$temporal_res, "monthly")
  is_seasonal <- identical(ds$temporal_res, "seasonal")
  if (!is.null(time_periods) && length(time_periods) > 1 && (is_monthly || is_seasonal)) {
    exts <- c(DATACUBE_EXT, exts)
    if (is_monthly) {
      mons <- sort(unique(sub("/.*$", "", time_periods)))
      props[["cube:dimensions"]] <- list(month = list(
        type = "temporal", extent = I(c(paste0(mons[1], "-01T00:00:00Z"), NA)),
        values = I(mons), step = "P1M"))
    } else {
      props[["cube:dimensions"]] <- list(season = list(
        type = "season",
        values = I(c("winter", "spring", "summer", "fall")),
        description = "Climatological season of the prediction"))
    }
  }

  # SQL that retrieves a per-taxon surface (literal {mdl_key} placeholder, filled by
  # clients). model_cell holds (mdl_key, cell_id, val); the factory expects a `value`
  # column, so alias val -> value. The SQL validator blocks read_parquet/httpfs, so
  # model_cell is a server-side table/view, not a remote parquet scan.
  sql_tmpl <- "SELECT cell_id, val AS value FROM model_cell WHERE mdl_key = '{mdl_key}'"
  # a representative baked URL (a real mdl_key from this dataset) for the web-map link
  sql_ex   <- glue::glue("SELECT cell_id, val AS value FROM model_cell WHERE mdl_key = '{mdl_key_ex %or% \"ms_merge|WORMS:0\"}'")
  b64      <- sdm_sql_b64(sql_ex)
  rescale  <- if (.sdm_response_type(ds$response_type) == "suitability") "0,100" else NULL
  tj       <- glue::glue("{cfg$titiler_base}/tilejson.json?sql={b64}&colormap=spectral_r")
  xyz      <- glue::glue("{cfg$titiler_base}/tiles/{{z}}/{{x}}/{{y}}.png?sql={b64}&colormap=spectral_r")
  if (!is.null(rescale)) { tj <- paste0(tj, "&rescale=", rescale); xyz <- paste0(xyz, "&rescale=", rescale) }

  pq_href <- glue::glue("{cfg$atlas_base}/{cfg$version}/dist_merged/")

  # per-model distribution files (Phase 4b/4c): one file PER MODEL, in the content-addressed
  # store ({atlas_base}/cog/{grid_id}/{hash}.tif and {atlas_base}/native/{ds_key}/{hash}.tif|.pmtiles).
  # the store is not listable (the bucket denies LIST; the file host has no directory indexes), so
  # there is no per-dataset directory to link. instead each release publishes a POINTER TABLE,
  # tables/native_asset.parquet: one row per (model, representation), where `representation` is
  # native (the source's own resolution original) or model (the surface on the analysis grid) and
  # `asset_url` is the absolute store URL of the COG or PMTiles. the Item links that one real file
  # and tells the reader to filter it by ds_key. a release without the table gets no asset at all.
  native_stac <- if (isTRUE(has_native_asset) && isTRUE(as.character(ds$native_format)[1] %in% c("raster", "vector")))
    list(native_asset = .stac_native_asset(ds, cfg))
  else list()

  list(
    type            = "Feature",
    stac_version    = "1.0.0",
    stac_extensions = I(exts),
    id              = id,
    collection      = paste0("msens-", cfg$version, "-", ds$ds_key),
    bbox            = I(cfg$bbox),
    geometry        = list(type = "Polygon", coordinates = .bbox_poly(cfg$bbox)),
    properties      = props,
    assets          = c(list(
      data = c(
        list(
          href  = pq_href,
          type  = "application/vnd.apache.parquet",
          roles = I("data"),
          title = "model_cell surfaces (partitioned GeoParquet; filter by mdl_key)"),
        # 1.0.0 had no field for a table keyed by cell id: the key stood in as the geometry column
        if (sdm_version == "1.0.0") list(`table:primary_geometry` = "cell_id"),
        list(`table:columns` = list(
          list(name = "mdl_key", type = "string", description = "stable model id (FK model.mdl_key)"),
          list(name = "cell_id", type = "int32",  description = "grid cell id (FK cell.cell_id)"),
          list(name = "val",     type = "double", description = "model value"))),
        # 1.1.0 names the key and the value column of a table with no geometry
        if (sdm_version != "1.0.0") list(
          `sdm:spatial_key`  = stacsdm4r::sdm_spatial_key(
            column = "cell_id", scheme = "grid",
            href   = as.character(glue::glue("{cfg$atlas_base}/{cfg$version}/tables/cell.parquet"))),
          `sdm:value_column` = "val"),
        list(alternate = list(duckdb_sql = list(
          href = cfg$titiler_base,
          `alternate:name` = "Live DuckDB-SQL surface",
          roles = I("data"),
          `sdm:sql_template` = sql_tmpl))))), native_stac),
    links = list(
      list(rel = "root",       href = "../../catalog.json"),
      list(rel = "parent",     href = "../collection.json"),
      list(rel = "collection", href = "../collection.json"),
      # web-map-links extends Links (not Assets): the live TiTiler endpoints
      list(rel = "xyz",        href = xyz, type = "image/png",
           title = "Rendered raster tiles via TiTiler (DuckDB SQL); re-bake sql= per mdl_key"),
      list(rel = "tilejson",   href = tj,  type = "application/json",
           title = "TileJSON for the DuckDB-SQL surface"),
      list(rel = "self",       href = paste0(
        cfg$stac_base, "/", cfg$version, "/", ds$ds_key, "/", id, ".json"))))
}

# the one asset that links a release's pointer table of per-model files (see stac_model_cell_item())
.stac_native_asset <- function(ds, cfg) list(
  href  = glue::glue("{cfg$atlas_base}/{cfg$version}/tables/native_asset.parquet"),
  type  = "application/vnd.apache.parquet",
  roles = I(c("metadata", "index")),
  title = glue::glue(
    "Per-model distribution files for this release (pointer table; filter by ds_key = '{ds$ds_key}'; ",
    "asset_url is a COG or PMTiles in the content-addressed store)"),
  `table:columns` = list(
    list(name = "mdl_key",        type = "string", description = "model id: model.mdl_key from v8; model.mdl_seq as text before"),
    list(name = "ds_key",         type = "string", description = "source dataset"),
    list(name = "asset_type",     type = "string", description = "cog or pmtiles"),
    list(name = "representation", type = "string", description = "native = the source's own resolution; model = the surface on the analysis grid"),
    list(name = "asset_url",      type = "string", description = "absolute URL of the file in the content-addressed store"),
    list(name = "content_hash",   type = "string", description = "hash of the file's surface and encoding")))

# A legacy (v1-v7b) release's Item. Everything it names EXISTS: `tables/` is what
# backfill_versions.qmd publishes, and `model_asset.parquet` maps each `mdl_seq` to the COG the
# apps draw. The live v7 Item named a Parquet path and an SQL tile factory that no longer reflect
# how a legacy release is served; a catalog that points at what is not there is worse than none.
.stac_model_cell_item_legacy <- function(ds, cfg, cog_ex = NA_character_, has_native_asset = FALSE,
                                         check = TRUE, sdm_version = SDM_VERSIONS, areas = NULL,
                                         reviews = NULL) {
  sdm_version <- .sdm_version(sdm_version)
  id     <- paste0("msens-", cfg$version, "-", ds$ds_key, "-model_cell")
  props  <- stac_sdm_props(ds, check = check, sdm_version = sdm_version, areas = areas, reviews = reviews)
  obs_beg<- .iso(ds$date_obs_beg); obs_end <- .iso(ds$date_obs_end)
  if (!is.null(obs_beg) && !is.null(obs_end)) {
    props$datetime <- NULL; props$start_datetime <- obs_beg; props$end_datetime <- obs_end
  } else {
    props$datetime <- paste0(ds$year_pub %or% 2025, "-01-01T00:00:00Z")
  }
  props$title       <- paste0(ds$name_display %or% ds$ds_key, " surfaces, ", cfg$version)
  props$description <- paste0(
    "Per-model surfaces on the regional 0.05-degree grid, each published as one content-addressed ",
    "Cloud-Optimized GeoTIFF. `model_asset.parquet` maps a model id (`mdl_seq`) to its COG.")

  tbl_base <- glue::glue("{cfg$atlas_base}/{cfg$version}/tables")
  links <- list(
    list(rel = "root",       href = "../../catalog.json"),
    list(rel = "parent",     href = "../collection.json"),
    list(rel = "collection", href = "../collection.json"))
  if (!is.na(cog_ex) && nzchar(cog_ex)) {
    rescale <- if (.sdm_response_type(ds$response_type) == "suitability") c(1, 100) else NULL
    xyz <- cog_tile_url(cog_ex, rescale = rescale)
    links <- c(links, list(
      list(rel = "xyz", href = xyz, type = "image/png",
           title = "Rendered raster tiles via titiler /cog (a representative model; swap url= per mdl_seq)"),
      list(rel = "tilejson", type = "application/json",
           href = sub("/tiles/([^/]+)/\\{z\\}/\\{x\\}/\\{y\\}\\.png", "/\\1/tilejson.json", xyz),
           title = "TileJSON for the same COG")))
  }
  links <- c(links, list(list(rel = "self", href = paste0(
    cfg$stac_base, "/", cfg$version, "/", ds$ds_key, "/", id, ".json"))))

  list(
    type            = "Feature",
    stac_version    = "1.0.0",
    stac_extensions = I(c(TABLE_EXT, WML_EXT, .sdm_ext_url(sdm_version))),
    id              = id,
    collection      = paste0("msens-", cfg$version, "-", ds$ds_key),
    bbox            = I(cfg$bbox),
    geometry        = list(type = "Polygon", coordinates = .bbox_poly(cfg$bbox)),
    properties      = props,
    assets          = c(list(
      data = list(
        href  = paste0(tbl_base, "/model_asset.parquet"),
        type  = "application/vnd.apache.parquet",
        roles = I("data"),
        title = "model registry: one content-addressed COG per model (filter by ds_key / mdl_seq)",
        `table:columns` = list(
          list(name = "mdl_seq",      type = "int32",  description = "model id (FK model.mdl_seq)"),
          list(name = "ds_key",       type = "string", description = "source dataset"),
          list(name = "n_cells",      type = "double", description = "cells carrying a value"),
          list(name = "content_hash", type = "string", description = "hash of the surface AND its encoding"),
          list(name = "cog_url",      type = "string", description = "the model's COG; render with titiler /cog"),
          list(name = "grid_id",      type = "string", description = "the grid its cell_id indexes"))),
      tables = list(
        href  = paste0(tbl_base, "/"),
        type  = "application/vnd.apache.parquet",
        roles = I("data"),
        title = "release tables (Parquet): model, taxon, taxon_model, dataset, cell, cell_metric, zone, zone_cell, zone_metric, zone_taxon")),
      # the pointer table a backfilled legacy release also publishes (v7, v7b): both representations per model
      if (isTRUE(has_native_asset) && ds$ds_key != "ms_merge") list(native_asset = .stac_native_asset(ds, cfg))),
    links = links)
}

#' Seasonal per-species Item from the NCCOS season-COG metadata
#'
#' One Item per (ds_key, sp_code); one COG Asset per season (the public
#' season-named GeoTIFFs), each tagged with `sdm:season` and `raster:bands`.
#'
#' @param d_sp rows of `nc_models.csv` for one (ds_key, sp_code)
#' @param cfg config from [stac_cfg()]
#' @param taxon optional list(scientific_name=, common_name=, group=, authorities=): the Taxon
#'   Object of the extension, built and checked by [stacsdm4r::sdm_taxon()] (so `group` must be a
#'   string, not a logical) and written in the key order given
#' @param check `TRUE` (default) stops when the `sdm:` block or the taxon is not valid against
#'   the extension's schema; `FALSE` keeps them as given (see [stac_sdm_props()])
#' @param sdm_version version of the `sdm` extension to write (see [stac_sdm_props()])
#' @return STAC Item as a list
#' @export
#' @concept stac
stac_season_cog_item <- function(d_sp, cfg, taxon = NULL, check = TRUE,
                                 sdm_version = c("1.1.0", "1.0.0")) {
  sdm_version <- .sdm_version(sdm_version)
  ds_key  <- d_sp$ds_key[1]; sp_code <- d_sp$sp_code[1]
  seasons <- unique(d_sp$season)
  id      <- paste0("msens-", cfg$version, "-", ds_key, "-", sp_code)
  # this Item has always carried the block in the order of the specification's field table
  # (stacsdm4r's own), with the taxon after the datacube dimension
  sdm     <- .sdm_block(check = check, order = character(), sdm_version = sdm_version, args = list(
    response_type     = "density",
    value_unit        = "n_per_km2",
    method            = "density_surface_model",
    source_authority  = "NOAA NCCOS",
    temporal_interval = "seasonal",
    climatological    = TRUE,
    taxon             = .sdm_taxon(taxon, check = check, sdm_version = sdm_version)))
  is_taxon <- names(sdm) == "sdm:taxon"
  props    <- c(
    list(
      datetime        = NULL,
      start_datetime  = "1980-01-01T00:00:00Z",
      end_datetime    = "2017-12-31T23:59:59Z",
      title           = paste0("NCCOS seasonal density: ", sp_code, ", ", cfg$version),
      description     = "Long-term seasonal relative density; one COG asset per season."),
    sdm[!is_taxon],
    list(`cube:dimensions` = list(season = list(
      type = "season", values = I(seasons),
      description = "Climatological season of the prediction"))),
    sdm[is_taxon])

  # one asset per season, using the n_per_km2 band row for the href; bands from all vars
  assets <- list()
  for (s in seasons) {
    d_s  <- d_sp[d_sp$season == s, ]
    href <- d_s$cog_url[1]
    bands <- lapply(seq_len(nrow(d_s)), function(i) list(
      `data_type` = "float32", unit = "n_per_km2",
      description = d_s$var[i], `spatial_resolution` = 5500))
    assets[[s]] <- list(
      href = href,
      type = "image/tiff; application=geotiff; profile=cloud-optimized",
      roles = I("data"),
      title = paste0(s, " relative density"),
      `sdm:season` = s,
      `raster:bands` = bands)
  }

  list(
    type            = "Feature",
    stac_version    = "1.0.0",
    stac_extensions = I(c(RASTER_EXT, DATACUBE_EXT, .sdm_ext_url(sdm_version))),
    id              = id,
    collection      = paste0("msens-", cfg$version, "-", ds_key),
    bbox            = I(c(-82, 24, -65, 45)),
    geometry        = list(type = "Polygon", coordinates = .bbox_poly(c(-82, 24, -65, 45))),
    properties      = props,
    assets          = assets,
    links = list(
      list(rel = "root",       href = "../../catalog.json"),
      list(rel = "parent",     href = "../collection.json"),
      list(rel = "collection", href = "../collection.json"),
      list(rel = "self",       href = paste0(
        cfg$stac_base, "/", cfg$version, "/", ds_key, "/", id, ".json"))))
}

# closed [W,S,E,N] -> GeoJSON polygon ring (nested list for jsonlite)
.bbox_poly <- function(b) {
  ring <- list(
    c(b[1], b[2]), c(b[3], b[2]), c(b[3], b[4]), c(b[1], b[4]), c(b[1], b[2]))
  list(lapply(ring, function(xy) I(xy)))
}

#' Datasets a release uses but does not offer
#'
#' The IUCN Red List terms of use (v3, section 4) do not allow the ranges to be reposted without a
#' written waiver. A release still masks models with them, and says so (`sdm:areas`), so the dataset's
#' own Collection document stays as the thing those references name; but no catalog links to it, it has
#' no Items, and the STAC API does not serve it.
#'
#' @return character vector of dataset keys
#' @export
#' @concept stac
#' @examples
#' stac_unlisted()
stac_unlisted <- function() "rng_iucn"

# STAC `license` of a dataset: CC-BY-4.0 is what WE license; a Red List range is not ours to license
.stac_license <- function(ds_key, unlisted = stac_unlisted()) if (ds_key %in% unlisted) "proprietary" else "CC-BY-4.0"

#' Version Collection node (parent of the dataset Collections)
#'
#' @param ds_keys character vector of dataset keys
#' @param cfg config from [stac_cfg()]
#' @param unlisted datasets that get no child link ([stac_unlisted()])
#' @return STAC Collection as a list
#' @export
#' @concept stac
stac_version_collection <- function(ds_keys, cfg, unlisted = stac_unlisted()) {
  child <- lapply(setdiff(ds_keys, unlisted), function(k) list(
    rel = "child", href = paste0("./", k, "/collection.json")))
  c(list(
    type            = "Collection",
    stac_version    = "1.0.0",
    stac_extensions = I(VERSION_EXT),
    id              = paste0("msens-", cfg$version),
    title           = paste0("MarineSensitivity SDMs, ", cfg$version),
    description     = paste0(
      "Species distribution / sensitivity model products for MarineSensitivity ",
      cfg$version, ", one child Collection per source dataset."),
    license         = "CC-BY-4.0",
    version         = cfg$version,
    extent          = list(
      spatial  = list(bbox     = list(I(cfg$bbox))),
      temporal = list(interval = list(I(c("2019-01-01T00:00:00Z", NA))))),
    links = c(
      list(
        list(rel = "root",   href = "../catalog.json"),
        list(rel = "parent", href = "../catalog.json"),
        list(rel = "self",   href = paste0(cfg$stac_base, "/", cfg$version, "/collection.json"))),
      child)))
}

#' Root Catalog node
#'
#' @param cfg config from [stac_cfg()]
#' @return STAC Catalog as a list
#' @export
#' @concept stac
stac_root_catalog <- function(cfg) {
  list(
    type         = "Catalog",
    stac_version = "1.0.0",
    id           = "marinesensitivity",
    title        = "MarineSensitivity STAC Catalog",
    description  = paste0(
      "Discovery + provenance catalog for MarineSensitivity species distribution ",
      "model products, using the sdm STAC extension."),
    links = list(
      list(rel = "root",  href = "./catalog.json"),
      list(rel = "self",  href = paste0(cfg$stac_base, "/catalog.json")),
      list(rel = "child", href = paste0("./", cfg$version, "/collection.json"))))
}

#' Register a version in a deployed root catalog (idempotent)
#'
#' [stac_build()] writes a root `catalog.json` that knows only the version it just built, so
#' copying it over a deployed catalog would orphan every other release. This edits the DEPLOYED
#' root instead: it adds `./{version}/collection.json` as a child if it is not already there and
#' keeps the children in release order (`v7`, `v7b`, `v8`, ... — numeric part, then suffix), which
#' is how a patch release dated after its successors still lands beside the release it patches.
#' A missing catalog is created.
#'
#' @param catalog_json path to the deployed root `catalog.json`
#' @param version version to register, e.g. `"v7b"`
#' @param cfg config from [stac_cfg()] (used only when the catalog does not exist yet)
#' @return invisibly, the child hrefs now in the catalog, in order
#' @importFrom jsonlite fromJSON
#' @export
#' @concept stac
stac_catalog_register <- function(catalog_json, version, cfg = stac_cfg(version)) {
  stopifnot(is.character(version), length(version) == 1, grepl("^v[0-9]+[a-z]?$", version))
  cat0 <- if (file.exists(catalog_json))
    jsonlite::fromJSON(catalog_json, simplifyVector = FALSE) else stac_root_catalog(cfg)
  is_child <- vapply(cat0$links, function(l) identical(l$rel, "child"), logical(1))
  hrefs    <- unique(c(vapply(cat0$links[is_child], function(l) l$href, ""),
                       paste0("./", version, "/collection.json")))
  vers     <- sub("^\\./([^/]+)/collection\\.json$", "\\1", hrefs)
  ord      <- order(as.integer(gsub("\\D", "", vers)), sub("^v[0-9]+", "", vers))
  cat0$links <- c(cat0$links[!is_child],
                  lapply(hrefs[ord], function(h) list(rel = "child", href = h)))
  .stac_write(cat0, catalog_json)
  invisible(hrefs[ord])
}

#' Alias of the root catalog for another origin
#'
#' The static root catalog lives on the file host with RELATIVE child links. The main site
#' (GitHub Pages, a different origin) serves an alias of it at `/stac/catalog.json`, in which every
#' child link is ABSOLUTE so a client starting there walks into the canonical tree. The alias
#' keeps every top-level field of the source (same order) and replaces `links` with, in order:
#' `root` and `self` (both `self_url`), `canonical` (the source catalog), `service-desc` (the
#' searchable STAC API), then every other source link except its `root` and `self`, with a
#' relative `href` resolved against `src_base` and an absolute one left untouched (`type` is
#' added as `application/json` when missing). Pure: no network unless `catalog` is a URL.
#'
#' @param catalog a parsed catalog (`jsonlite::fromJSON(x, simplifyVector = FALSE)`) or a path
#'   or URL to one
#' @param self_url where the alias is served
#' @param src_base base of the canonical STAC tree (the folder holding `catalog.json`)
#' @param api_url base of the searchable STAC API
#' @return the alias catalog as a list
#' @importFrom jsonlite fromJSON
#' @export
#' @concept stac
stac_catalog_alias <- function(catalog,
                               self_url = "https://marinesensitivity.org/stac/catalog.json",
                               src_base = atlas_bases()$stac,
                               api_url  = atlas_bases()$stac_api) {
  if (is.character(catalog)) {
    stopifnot(length(catalog) == 1, !is.na(catalog))
    catalog <- jsonlite::fromJSON(catalog, simplifyVector = FALSE)
  }
  stopifnot(
    "`catalog` must be a STAC Catalog" = is.list(catalog), identical(catalog$type, "Catalog"),
    "`catalog` has no links"           = is.list(catalog$links))
  rel_of <- function(l) if (is.null(l$rel)) NA_character_ else l$rel
  rels   <- vapply(catalog$links, rel_of, "")
  stopifnot("`catalog` needs at least one `child` link" = any(rels == "child"))

  src_base <- sub("/+$", "", src_base)
  api_url  <- sub("/+$", "", api_url)
  json     <- "application/json"

  rest <- lapply(catalog$links[!(rels %in% c("root", "self"))], function(l) {
    if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", l$href))
      l$href <- paste0(src_base, "/", sub("^\\./", "", l$href))
    if (is.null(l$type)) l$type <- json
    l
  })
  catalog$links <- c(
    list(list(rel = "root",         href = self_url, type = json),
         list(rel = "self",         href = self_url, type = json),
         list(rel = "canonical",    href = paste0(src_base, "/catalog.json"), type = json),
         list(rel = "service-desc", href = paste0(api_url, "/"), type = json,
              title = "searchable STAC API (one Item per model)")),
    rest)
  catalog
}

#' Write a catalog alias to disk
#'
#' A thin exported wrapper over the package's own node writer (`.stac_write()`, the same pretty
#' JSON every other STAC node is written with), so the alias is formatted exactly like the
#' canonical tree.
#'
#' @param alias catalog from [stac_catalog_alias()]
#' @param path output file
#' @return invisibly, `path`
#' @export
#' @concept stac
stac_catalog_alias_write <- function(alias, path) {
  stopifnot(is.list(alias), identical(alias$type, "Catalog"), is.character(path), length(path) == 1)
  .stac_write(alias, path)
}

#' Build the full static STAC catalog for a version
#'
#' Connects to the version's SDM DuckDB, emits a Collection + model-surface Item
#' per dataset, optionally adds NCCOS seasonal Items from `nc_models.csv`, and
#' writes the tree (root Catalog -> version Collection -> dataset Collections ->
#' Items) under `dir_out`.
#'
#' @param version data version (default "v7")
#' @param dir_out output directory for the catalog tree
#' @param cfg config from [stac_cfg()] (defaults to `stac_cfg(version)`)
#' @param nc_csv optional path to `nc_models.csv` for seasonal Items
#' @param con optional open DBI connection (else opens read-only via [sdm_db_con()])
#' @param model_asset for a LEGACY release (`model` keyed by `mdl_seq`, v1–v7b): data frame with
#'   `ds_key` and `cog_url` (the release's `tables/model_asset.parquet`), used for each dataset's
#'   example tile links. `NULL` builds the catalog without those links. Ignored from v8 on.
#' @param has_native_asset whether the release publishes `tables/native_asset.parquet`, so each raster /
#'   vector dataset Item links it (see [stac_model_cell_item()]). `NULL` (default) checks the connection
#'   for a `native_asset` table. A legacy release's local database has none even when the pointer table is
#'   published (v7, v7b since 2026-10-02): pass `TRUE` there and its Items link it beside `model_asset.parquet`.
#' @param sdm_version version of the `sdm` extension the catalog is written in: `"1.1.0"` (default,
#'   the released one) or `"1.0.0"` (the catalog as published until msens 0.72.0, byte for byte).
#'   Under `"1.1.0"` every Item and dataset Collection names the 1.1.0 identifier, the keyed data
#'   asset carries `sdm:spatial_key` and `sdm:value_column` (see [stac_model_cell_item()]), a
#'   `temporal_res` of `annual` is valid, and `sdm:areas` / `sdm:reviews` are written.
#' @param areas,reviews optional tables of the areas that limit a dataset's models and of expert
#'   reviews, one row each (columns in [stac_areas()] and [stac_reviews()]); `NULL` writes none
#'   but the mask layers below. The rows of a dataset that name no model (`mdl_key` missing) go on
#'   its Collection and on its model-surface Item. Only with `sdm_version = "1.1.0"`.
#'   What a release itself records is written without being asked: the datasets its `dataset`
#'   table flags `is_mask` become the `mask` areas of the merged dataset `ms_merge`
#'   ([stac_mask_areas()]). Nothing else in the release tables says where a model was limited
#'   (no FAO areas, no WoRMS distributions, no regional patches), so any other area, and every
#'   review, has to come through these two arguments.
#' @param validate the validation gate. Every Item and Collection that uses the `sdm` extension is
#'   validated, as the JSON text about to be written, with [stacsdm4r::sdm_validate()] against the
#'   schema of `sdm_version` (bundled with `stacsdm4r`: no network).
#'   `"error"` (default) stops with one line per problem (file, JSON pointer, message) and writes
#'   NOTHING; `"warn"` gives the same summary as a warning and writes the catalog anyway. The root
#'   Catalog and the version Collection carry no `sdm:` field and do not declare the extension:
#'   `sdm_validate()` reports them as not applicable and the gate leaves them alone.
#'   The condition raised has the class `msens_stac_invalid` and carries the problems as a data
#'   frame in `$errors` (`file`, `pointer`, `message`).
#' @param unlisted datasets the release uses but does not offer (default [stac_unlisted()]): their
#'   Collection is written, because mask areas refer to it, but nothing links to it and it has no Items.
#'   `character()` lists every dataset, as releases did before msens 0.74.0.
#' @return invisibly, the path to the root `catalog.json`
#' @importFrom DBI dbGetQuery dbListTables
#' @importFrom glue glue
#' @export
#' @concept stac
stac_build <- function(version = "v7", dir_out = NULL, cfg = NULL,
                       nc_csv = NULL, con = NULL, model_asset = NULL, has_native_asset = NULL,
                       validate = c("error", "warn"), sdm_version = c("1.1.0", "1.0.0"),
                       areas = NULL, reviews = NULL, unlisted = stac_unlisted()) {
  validate    <- match.arg(validate)
  sdm_version <- .sdm_version(sdm_version)
  .sdm_needs_1_1(sdm_version, areas, reviews)
  if (is.null(cfg))     cfg     <- stac_cfg(version)
  if (is.null(dir_out)) dir_out <- file.path(tempdir(), paste0("stac_", version))
  close_con <- FALSE
  if (is.null(con)) { con <- sdm_db_con(version, read_only = TRUE); close_con <- TRUE }
  on.exit(if (close_con) DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  datasets <- DBI::dbGetQuery(con, "SELECT * FROM dataset ORDER BY sort_order, ds_key")

  # sdm:areas (1.1.0): the mask layers the release records, then what the caller supplies
  if (sdm_version != "1.0.0")
    areas <- .stac_rows(stac_mask_areas(datasets, cfg), .stac_area_tbl(areas))

  # NCCOS seasonal source keys (from csv; not in the DuckDB in v7)
  d_nc <- NULL; nc_keys <- character()
  if (!is.null(nc_csv) && file.exists(nc_csv)) {
    d_nc    <- utils::read.csv(nc_csv, stringsAsFactors = FALSE)
    nc_keys <- unique(d_nc$ds_key)
  }

  # every node is built and serialised first, validated as a whole, and only then written: a
  # catalog that fails the gate leaves nothing behind in `dir_out`. the builders run with
  # check = FALSE so that an invalid sdm: block reaches the gate, which names its file.
  docs <- list()                                      # path relative to dir_out -> JSON text
  add  <- function(node, ...) docs[[file.path(...)]] <<- .stac_json(node)

  # root + version collection (children = all dataset keys)
  add(stac_root_catalog(cfg), "catalog.json")
  add(stac_version_collection(c(datasets$ds_key, nc_keys), cfg, unlisted = unlisted), version, "collection.json")

  # per DuckDB dataset: build item, then collection (with item link), then item
  # the model id is INTROSPECTED, never assumed: `mdl_key` from v8, `mdl_seq` before it. Selecting
  # `mdl_key` unconditionally made every legacy release fail here with a binder error, after the
  # root + version nodes were already written -- a half catalog with no datasets under it.
  mdl_flds <- DBI::dbListFields(con, "model")
  id_field <- if ("mdl_key" %in% mdl_flds) "mdl_key" else "mdl_seq"
  stopifnot("model table has neither mdl_key nor mdl_seq" = id_field %in% mdl_flds)
  has_tp   <- "time_period" %in% mdl_flds                          # v8 registry may omit it
  if (is.null(has_native_asset)) has_native_asset <- "native_asset" %in% DBI::dbListTables(con)
  for (i in seq_len(nrow(datasets))) {
    ds     <- datasets[i, ]
    dir_ds <- file.path(version, ds$ds_key)
    tps    <- if (has_tp) DBI::dbGetQuery(con, glue::glue(
      "SELECT DISTINCT time_period FROM model WHERE ds_key = '{ds$ds_key}'"))$time_period else NULL
    if (id_field == "mdl_key") {
      mk_ex <- DBI::dbGetQuery(con, glue::glue(
        "SELECT mdl_key FROM model WHERE ds_key = '{ds$ds_key}' LIMIT 1"))$mdl_key
      item  <- stac_model_cell_item(ds, cfg, time_periods = tps,
                                    mdl_key_ex = if (length(mk_ex)) mk_ex[1] else NA_character_,
                                    has_native_asset = has_native_asset, check = FALSE,
                                    sdm_version = sdm_version, areas = areas, reviews = reviews)
    } else {
      cog_ex <- if (is.data.frame(model_asset) && all(c("ds_key", "cog_url") %in% names(model_asset)))
        utils::head(model_asset$cog_url[model_asset$ds_key == ds$ds_key &
                                          !is.na(model_asset$cog_url)], 1) else character()
      item  <- stac_model_cell_item(ds, cfg, time_periods = tps, id_field = "mdl_seq",
                                    cog_ex = if (length(cog_ex)) cog_ex else NA_character_,
                                    has_native_asset = has_native_asset, check = FALSE,
                                    sdm_version = sdm_version, areas = areas, reviews = reviews)
    }
    listed <- !ds$ds_key %in% unlisted
    item_f <- paste0(item$id, ".json")
    add(stac_dataset_collection(ds, cfg, item_files = if (listed) item_f else character(), check = FALSE,
                                sdm_version = sdm_version, areas = areas, reviews = reviews, unlisted = unlisted), dir_ds, "collection.json")
    if (listed) add(item, dir_ds, item_f)
  }

  # NCCOS seasonal: per dataset, build per-species items + a stub Collection
  for (k in nc_keys) {
    d_k     <- d_nc[d_nc$ds_key == k, ]
    dir_ds  <- file.path(version, k)
    ds_stub <- data.frame(
      ds_key = k, response_type = "density", temporal_res = "seasonal",
      source_broad = "NOAA NCCOS",
      name_display = paste0("NCCOS seabird density (", k, ")"),
      description = "NCCOS seasonal seabird relative-density surfaces (season-named COGs).",
      year_pub = 2021L, date_obs_beg = NA, date_obs_end = NA,
      date_env_beg = NA, date_env_end = NA, citation = NA, name_short = k,
      stringsAsFactors = FALSE)
    items   <- lapply(unique(d_k$sp_code), function(sp)
      stac_season_cog_item(d_k[d_k$sp_code == sp, ], cfg, check = FALSE, sdm_version = sdm_version))
    item_fs <- vapply(items, function(it) paste0(it$id, ".json"), character(1))
    add(stac_dataset_collection(ds_stub, cfg, item_files = item_fs, check = FALSE, sdm_version = sdm_version,
                                areas = areas, reviews = reviews), dir_ds, "collection.json")
    for (it in items) add(it, dir_ds, paste0(it$id, ".json"))
  }

  # the gate: stop (nothing written) or warn (written anyway)
  .stac_gate(docs, validate, sdm_version = sdm_version)
  for (f in names(docs)) .stac_write_json(docs[[f]], file.path(dir_out, f))

  message(glue::glue("STAC catalog written: {file.path(dir_out, 'catalog.json')}"))
  invisible(file.path(dir_out, "catalog.json"))
}

# ---- validation gate, through stacsdm4r ----------------------------------------------------

# problems of JSON documents against the sdm extension msens writes, as a data frame (file,
# pointer, message; no rows when every document is valid). `docs` is a named list or vector of
# JSON texts, named by file; sdm_validate() checks each text as it is written. a document that
# is not an SDM document (the root Catalog, the version Collection) comes back `applicable =
# FALSE` with `ok = NA` and is skipped. one that uses the extension but was validated against
# another version than `sdm_version`, or names none, is held to the version being written.
.stac_validate <- function(docs, sdm_version = SDM_VERSIONS) {
  key <- paste0("sdm-", .sdm_version(sdm_version))
  out <- lapply(names(docs), function(f) {
    v <- stacsdm4r::sdm_validate(docs[[f]], advice = FALSE)
    if (!isTRUE(v$applicable)) return(NULL)
    if (!identical(v$schema, key)) v <- stacsdm4r::sdm_validate(docs[[f]], schema = key, advice = FALSE)
    if (isFALSE(v$ok)) data.frame(
      file = f, pointer = v$errors$pointer, message = v$errors$message, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) data.frame(file = character(), pointer = character(), message = character(),
                               stringsAsFactors = FALSE) else out
}

# stop or warn with a readable summary of what .stac_validate() found; returns the problems,
# invisibly
.stac_gate <- function(docs, validate = c("error", "warn"), sdm_version = SDM_VERSIONS) {
  validate    <- match.arg(validate)
  sdm_version <- .sdm_version(sdm_version)
  errors      <- .stac_validate(docs, sdm_version)
  if (!nrow(errors)) return(invisible(errors))
  ptr  <- ifelse(nzchar(errors$pointer), errors$pointer, "(document)")
  rows <- paste0("  ", format(errors$file), "  ", format(ptr), "  ", errors$message)
  msg  <- paste0(
    length(unique(errors$file)), " of ", length(docs), " STAC documents are not valid against the sdm ",
    "extension ", sdm_version, " (file, JSON pointer, message):\n", paste(rows, collapse = "\n"), "\n",
    if (validate == "error") "Nothing was written. Fix the source, or pass validate = \"warn\" to write the catalog anyway."
    else                     "The catalog is written anyway (validate = \"warn\").")
  cnd <- structure(
    class = c("msens_stac_invalid", if (validate == "error") "error" else "warning", "condition"),
    list(message = msg, call = NULL, errors = errors))
  if (validate == "error") stop(cnd) else warning(cnd)
  invisible(errors)
}
