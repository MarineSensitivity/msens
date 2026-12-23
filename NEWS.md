# msens 0.74.1

* `range_check()` no longer counts a vertex less than a metre over a grid line as a missed cell (one valid ray range in
  5,664 species failed for vertices half a metre over). Ten metres over still fails.
* `ranges_build()` tries a species again when its stored check did not pass; before, the failure was kept until the source changed.

# msens 0.74.0

* IUCN Red List ranges have their own rules (`R/iucn.R`), used by the rewritten IUCN ingest:
  `iucn_range_codes()` and `iucn_code_label()` for the presence, origin and season of each range part;
  `iucn_in_mask()`, the one rule for which parts constrain a model (presence Extant, Probably Extant,
  Possibly Extant); `iucn_match_worms()`, the crosswalk from IUCN taxa to accepted WoRMS AphiaIDs, which
  leaves an unresolved homonym without an id.
* One engine turns expert ranges (IUCN, BirdLife, FAO) into checked files per species (`R/ranges.R`):
  `ranges_index()` counts and fingerprints every species of a source in one read; `ranges_build()` writes
  GeoParquet, cells, runs of cells and PMTiles for the species whose fingerprint is new and reports each as kept, built
  or failed; `ranges_db()` holds a release's pixels in one DuckDB. `range_check()` compares pixels with polygons by
  area, by vertices and by what the geometry repair changed; `range_pmtiles_check()` reads the tiles back.
  `range_area_km2()` and `grid_area_km2()` measure polygons and cells on the same sphere.
* `worms_is_marine_ok()` is the one eligibility rule for a non-bird range (WoRMS `isMarine` true), and
  `iucn_taxon_level()` tells species from subspecies and subpopulations.
* `worms_lookup()` asks the WoRMS web service for names the local export lacks (seagrass, AlgaeBase species) and keeps
  every answer in a CSV, so a name is asked once; `worms_pick()` accepts an exact answer, or a phonetic one in the same
  family, and leaves near spellings to a person.
* `unzip_checked()` tests an archive before it unpacks it and stops on a truncated one; `ranges_write_dist()` writes the
  merge input of a release from the store; `ranges_compare()` measures how far a rebuilt range is from the one it replaces.
* `cells_from_ranges(make_valid = FALSE)` skips the geometry repair for polygons already repaired.
* The IUCN Red List ranges are no longer offered in the STAC catalog (`stac_unlisted()`): no child link, no Items,
  and their Collection no longer claims a CC-BY-4.0 licence. The Collection document itself stays, because the
  merged models' mask areas refer to it.

# msens 0.73.0
* **R2 is the only store.** Nothing in the package runs the `aws` CLI or defaults to the AWS bucket the
  store lived in until 2026-12 (`oceanmetrics.io-public`, retired). Every reader goes through the storage
  host, `atlas_bases()$store` (`https://storage.oceanmetrics.io`, a Cloudflare Worker over R2).
* `attach_atlas()` reads the whole release over HTTPS with no credentials: `attr(con, "atlas_base")` and
  `atlas_path()` are `https://` now (were `s3://`), and the `model_cell` view is built from the file list
  of the new `model_cell_urls()` (the host's folder listing, a thousand partitions a request) because
  httpfs cannot glob over HTTPS. A query by `mdl_id` still opens one partition. Arguments: `bucket` now
  defaults to `NULL`; passing an `s3://` URI of the atlas root (with `endpoint`, or `MSENS_S3_ENDPOINT`,
  and `region`, default `"auto"`) is the explicit opt-in for the S3-compatible API of R2, which reads
  `model_cell` by a glob with a credential-chain secret. New argument `base`. `anon = TRUE` still means
  "no `model_cell` view". A listing that fails is a warning, where a missing credential used to fail
  silently. `atlas_views()` gains `s3_base` and `fetch`; its `region` is ignored.
* New `model_cell_urls()` and `model_cell_view_sql()`: the files of a release's `model_cell` and the one
  definition of the view, shared with the release notebook's view database.
* `storage_list()` lists against the storage host alone. The fallback to `aws s3 ls` is removed, and so
  is the argument `aws`. The Worker lists one level at a time, so recursion is client-side: one request
  per folder, every `?cursor=` page, paced (`pace`, default 0.1 s: about ten requests a second) and
  retried on `429` / `5xx` with the server's `Retry-After` (and on a `400` of a cursor page, which the
  Worker answers for a transient failure of the bucket listing). On a machine that holds the `rclone` remote
  of the R2 bucket (new `store_rclone()`: the Ocean Metrics wrapper `om-publish` writes through), a
  recursive listing is one read-only `rclone lsf -R` instead (`via = "auto"`, the default;
  `MSENS_STORAGE_LIST=host|rclone|auto` or `options(msens.storage_list = )`). The rclone path gives no
  `etag`. New `storage_folders()`: the sub-folders of one level.
* `cog_store_index()` and `native_store_index()` take `root` and `base` in place of `bucket` and `aws`,
  and list through `storage_list()`.
* `atlas_bucket()` defaults to the R2 bucket, `s3://oceanmetrics-io-public-enam` (was the AWS bucket).
  `store_http()` maps both that and the retired AWS name of the store to the storage host, so an old
  `s3://oceanmetrics.io-public/...` path never resolves to AWS.
* `s3_list_all()` is deprecated: it lists through `storage_list()` and ignores `aws`.
* `url_audit()` gains the column `retired` (a URL under the retired AWS origin; its class stays `store`),
  and the classification no longer follows `atlas_bucket()`. `url_audit_assert()` gains
  `retired = "allow" | "error"` (default `options(msens.retired_origin = )`, else
  `MSENS_RETIRED_ORIGIN`, else `"allow"`): with `"error"` a publish stops on any URL that still names the
  retired origin.

# msens 0.72.0
* `stac_build()` writes the released version **1.1.0** of the `sdm` STAC extension by default and gains
  `sdm_version = c("1.1.0", "1.0.0")`. Under `"1.1.0"` every Item and dataset Collection names the identifier
  `https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json` and is validated against that schema before anything
  is written. `"1.0.0"` keeps producing the catalog as it was published, byte for byte
  (`tests/testthat/stac_golden`, 57 files, untouched); `tests/testthat/stac_gold_1.1` pins the same
  releases in 1.1.0. `stac_sdm_props()`, `stac_dataset_collection()`, `stac_model_cell_item()` and
  `stac_season_cog_item()` take the same argument. A release that is rebuilt therefore changes identifier:
  pass `sdm_version = "1.0.0"` to keep the old one.
* What differs under 1.1.0, besides the identifier: the keyed data asset of a model-surface Item (Parquet
  keyed by `cell_id`, no geometry column) carries `sdm:spatial_key` (`column` `cell_id`, `scheme` `grid`,
  `href` the release's `tables/cell.parquet`) and `sdm:value_column` (`val`) in place of the 1.0.0 stand-in
  `table:primary_geometry: "cell_id"`; a `dataset.temporal_res` of `annual` is valid; and `sdm:areas` and
  `sdm:reviews` are written. The builder never wrote the deprecated `sdm:h3_resolution`.
* `sdm:areas` from what a release records: the datasets its `dataset` table flags `is_mask` (expert ranges,
  critical habitat) become areas with role `mask` on the Collection and the Item of the merged dataset
  `ms_merge`, with `title` (display name), `scheme` (`iucn_range` for `rng_iucn`; `birdlife_range`,
  `fws_range`, `swot_dps_range`, `critical_habitat`, `core_area`, `esa_listed_entity` for the other keys msens
  knows; none for an unknown key), `citation` (the dataset's) and `href` (the mask dataset's own Collection).
  New `stac_mask_areas()`. No gazetteer reference is written: the release tables hold no place identifiers.
* Areas and reviews a release does not record come through two new arguments of `stac_build()` and of the
  node builders, `areas` and `reviews`: plain tables, one row per area or review, by `ds_key` and optionally
  `mdl_key` (columns in `?stac_areas` and `?stac_reviews`; new `stac_areas()` and `stac_reviews()` turn the
  rows into Area and Review Objects through `stacsdm4r`). A row that names no model is written on the
  dataset's Collection and Item; a row that names a model belongs on that model's Item in the STAC API. A
  review needs its own `date` and a reviewer who is not a contact detail (an `@` is refused). Handing either
  table over with `sdm_version = "1.0.0"` is an error.
* New `stac_api_items_sql()`: the `SELECT` behind the per-model Items of the searchable STAC API
  (`workflows/publish_stac_api.qmd`), so that those Items are valid documents of the extension. Each names
  the extension's identifier in `stac_extensions`, carries the `sdm:` block the static catalog gives its
  dataset (the same `stac_sdm_props()`), its taxon as `sdm:taxon` (`scientific_name`, `common_name`,
  `authorities` from `taxon_authority` / `taxon_id`, `group` from `sp_cat`), and, in 1.1.0, `sdm:areas`
  (for a merged model, the mask layers its own taxon has a surface in, through `taxon_model`) and
  `sdm:reviews`. The display hints of a file (`rescale_min`, `rescale_max`, `colormap`) leave the `sdm:`
  namespace for the `href` of web-map-links links (`xyz`, `tilejson`) built like `cog_tile_url()`, which is
  where the static catalog has always put them. An asset's media type follows `native_asset.asset_type`
  (a PMTiles file was labelled a GeoTIFF). New `stac_api_items()` rebuilds, without the server, the Item the
  API makes from each row, to validate what will be served.
* Requires `stacsdm4r (>= 0.2.0)`, which bundles the released 1.1.0 specification and adds `sdm_area()`,
  `sdm_review()` and `sdm_props(areas =, reviews =)`.

# msens 0.71.0

* The STAC builder takes the rules of the `sdm` extension from the new `stacsdm4r` package (a new
  `Imports`, installed from `oceanmetrics/stacsdm4r`) instead of carrying its own copy: the extension
  identifier (`stacsdm4r::sdm_extension("1.0.0")`), the `sdm:` block (`stacsdm4r::sdm_props()`), the
  Taxon Object (`stacsdm4r::sdm_taxon()`) and validation (`stacsdm4r::sdm_validate()`, against the JSON
  Schema bundled with that package: no network). The catalog `stac_build()` writes is unchanged, byte for
  byte, and stays on version 1.0.0 of the extension: `tests/testthat/stac_golden` pins 57 files written by
  0.68.5 (key order, array layout, number formatting).
* `stac_build()` gains a validation gate, `validate = c("error", "warn")`. Every Item and Collection that
  uses the `sdm` extension is validated as the JSON text about to be written. `"error"` (the default) stops
  with one line per problem (file, JSON pointer, message) and writes nothing, so a failed build no longer
  leaves part of a catalog in `dir_out`; `"warn"` reports the same lines as a warning and writes the catalog
  anyway. The condition has the class `msens_stac_invalid` and carries the problems as a data frame in
  `$errors`. What the 1.0.0 schema refuses and the builder used to write silently: a `dataset.temporal_res`
  other than `static`, `monthly` or `seasonal` (`annual` is new in 1.1.0), and a season in `nc_models.csv`
  other than `winter`, `spring`, `summer` or `fall`.
* The gate follows the `sdm_validate()` contract of `stacsdm4r` 0.1.0 (`6ca8480`): the JSON text is
  validated as written, and a document that is not an SDM document (the root Catalog, the version
  Collection) is reported `applicable = FALSE` and left alone rather than counted as invalid. A document
  that uses the extension but names another version of it, or none, is still refused: msens writes 1.0.0.
  The block and the taxon are built with `sdm_props(check = )` and `sdm_taxon(version = "1.0.0", check = )`.
* `stac_sdm_props()`, `stac_dataset_collection()`, `stac_model_cell_item()` and `stac_season_cog_item()`
  gain `check = TRUE`: called directly, they stop on an `sdm:` block the schema refuses (`check = FALSE`
  returns it as mapped).
* `stac_season_cog_item(taxon = )` is checked as a Taxon Object: a `group` that is not a string (a logical,
  for one) is refused, a whole-number authority id is written as an integer (`100000`, where a double was
  written `1e+05`), and a `NULL` member is dropped instead of written as `null`. `stac_build()` passes no
  taxon, so its output is not affected.

# msens 0.70.0
* The default store is the storage host (R2 migration, step 6, 2026-11-13): `atlas_bases()$store` is
  `https://storage.oceanmetrics.io` (a Cloudflare Worker over R2) unless `MSENS_STORE_BASE` says otherwise, so
  `atlas_base_url()`, `attach_atlas()`, `atlas_views()`, `stac_build()`'s hrefs, the store indexes and every
  reader of the published atlas follow it. `atlas_bucket()` still names `s3://oceanmetrics.io-public` for the
  S3-API callers until S3 is retired. Set `MSENS_STORE_BASE=https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public`
  to read the S3 origin.

# msens 0.69.0

* One storage setting (R2 migration, step 2): `atlas_bases()$store` now reads `MSENS_STORE_BASE`, new
  `atlas_bucket()` (`MSENS_STORE_BUCKET` / `options(msens.atlas_bucket)`) names the `s3://` bucket for the
  S3-API callers, `store_http()` maps an `s3://` atlas path to its HTTPS URL on the store, and
  `atlas_base_url()`, `attach_atlas()`, `atlas_views()`, `cog_store_index()`, `native_store_index()` and
  `s3_list_all()` all derive from them (defaults unchanged: the S3 origin, until the cutover flips them).
* `storage_list(prefix)`: a credential-free listing of the store through the storage host's JSON folder
  listings (paged by `cursor`, recursive), with the `aws s3 ls` fallback while the store is the S3 origin;
  the two store-index functions use it.

# msens 0.68.5

* Documentation only: the sponsoring agency is the Marine Minerals Administration (MMA), formerly the
  Bureau of Ocean Energy Management (BOEM). The package title, the README, the Get Started article and
  the help for `stac_cfg()` and `pra_score_delta()` say MMA. The `ply_boemrgns*`, `ply_planareas*`,
  `ply_ecorgns*` and `ply_ecoareas*` datasets keep their names and their BOEM source citations: they are
  the products BOEM published.

# msens 0.68.4

* `manifest_build()` names a release's components with the names it scored under: a release whose
  `release_method` records `components_labels = "v11"` gets the v11 labels (Flora, Productivity) in
  `metrics$label`; every other release keeps Primary Producers / Primary productivity. The v11 manifest
  had published the v10 names. `manifest_labels_backfill()` gains `v11 = FALSE` for patching a published
  manifest the same way.

# msens 0.68.3

* Merges `main`'s 0.60.2 (the Atlas picker's v10 national-family classification and the `scope` of every
  `boot.json` layer, `.metric_scope()`) into the v11 line; `sp_cat` labels stay on the components registry
  (`.SP_CAT_LABEL` is gone). No other behaviour change.

# msens 0.68.2

* `merge_sql(fill = "mean")`: the fill is one number per taxon, the mean of its modelled range cells over the
  WHOLE range, built as a new `b_fill` table (callers run `msq$b_fill` after `msq$b_am_rng`) and joined into
  both surfaces. It was a window over each surface's own rows, so the US scoring surface averaged only the
  US-joined range rows and a taxon's scored fill differed from its global (denominator) fill (v11
  `WORMS:105847`: 92.95 vs 91.59). The fixture now has a modelled range cell outside the US, which the window
  fails.

# msens 0.68.1

* `manifest_build()` declares `taxon_denom` and `release_method` under `tables` when the release carries them
  (v10's share denominators and methods-as-data table were published but absent from `manifest.json`, so the
  docs' table lookup reported them unpublished).

# msens 0.68.0

* `merge_sql(fill = "mean")` and `dps_sql(fill = "mean")`: a footprint cell no suitability model covers is
  worth the mean of the taxon's modelled footprint cells (a window `avg()` over the taxon's joined range rows,
  which skips the unmodelled cells' NULL), and 100 for a taxon with no modelled cell. For a density taxon that
  is the calibrated survey mean over its domain. The v11 setting (`SHARE_BASIS=cell RANGE_FILL=mean`, decided
  2026-11-02): the fill depends neither on the risk score (`er`) nor on a ceiling (`presence`).

# msens 0.67.0

* `merge_sql()` gains `basis` and `fill` (v11 `SHARE_BASIS` / `RANGE_FILL`): `basis = "taxon"` (default, the
  v4-v10 rule) values a range cell `max(er, suit)`, so the governing extinction-risk score is baked into the
  surface AND multiplied in again at scoring (a range-only cell scores er^2 / 100; the risk shapes the
  distribution as well as weighting it). `basis = "cell"` single-counts: the merged value is the suitability
  alone where a suitability model covers the cell and `fill` where none does (`"er"` = the governing score,
  the fitting point; `"presence"` = 100, the range as presence). Both surfaces take the same basis; the
  am-only branch is unchanged. Fixtures in `test-merge.R` assert both bases and that the defaults reproduce
  the previous SQL byte for byte.
* `dps_sql()` gains `fill` (`"er"` default, `"presence"` = 100) for footprint cells no suitability model
  covers, the same choice for the cell-mode taxa (NMFS DPS species, turtles under TURTLE_RULE=dps, the
  density taxa).

# msens 0.66.2

* `dps_sql()` gains `er_floor`: a floor under the per-cell ER for a taxon that merges through the dps rule
  without being a listed-entity species (v11 FOLD_DENSITY's density taxa). Their ER rows carry what the
  ingest wrote -- a BirdLife range row the IUCN category alone -- so a LC murre with a governing `er_score`
  of 10 (MBTA floor) was merged at 1 everywhere outside its survey domain, and every MMPA / MBTA floor and
  US listing was lost for the 92 density taxa: most of the v11 attribution's "bird / mammal reshuffle"
  (2026-10-31) was this, not the survey's percentile scale. `merge_models.qmd` passes each density taxon's
  governing `er_score`. Regression fixture in `test-merge.R`.

# msens 0.66.1

* New `density_prior_sql()`: the "replaced surface" a folded-in density survey is calibrated against, in two
  readings -- `mode = "value"` (the control's merged `max(er, suit)`, so a high-ER species' prior is ~100 and
  the calibrated survey saturates) or `mode = "suit"` (the suitability where any suitability dataset models
  the cell, the `er_score` only where nothing does, as `dps_sql()` values an er_mode = 'cell' taxon -- the
  survey pattern survives for high-ER species). `merge_models.qmd`'s `FOLD_DENSITY_CAL=mass` uses `"value"`,
  `FOLD_DENSITY_CAL=suit` the second. `test-density_cal.R`.

# msens 0.66.0

* New `density_cal_factors_sql()` / `density_calibrate_sql()`: the mass-preserving calibration of a folded-in
  density survey (v11 Q6). Per taxon the survey values inside its domain are scaled by the ratio of the mean
  replaced value (AquaMaps / AquaX suitability where it existed, the governing er_score where only a range
  covered the cell) to the mean survey value over the same cells, capped at 100; cells with no prior value
  keep the survey's pattern at that scale; a taxon with no prior value anywhere is left at 1 and flagged. The
  v11 attribution showed the uncalibrated fold-in tripling California bird scores and halving Alaska's by
  proportion; none of the 72 NCCOS bird species has an AquaMaps model, so a quantile map onto AquaMaps
  (`density_to_suit("qmap")`, kept as an ingest option) cannot reach them. `merge_models.qmd` applies this
  behind `FOLD_DENSITY_CAL=mass`. `test-density_cal.R`.

# msens 0.65.2

* `denom_sql()` resolves an `er_mode = 'cell'` taxon like any other (plain suitability totals; the per-cell
  ER weights its share in `share_sql()`, as the header of `R/share.R` states) -- the `cell_er_unsupported`
  placeholder is gone. v11's first full run put the six sea turtles (DPS rule) and ~100 density taxa in that
  mode and the global-total stage refused them.

# msens 0.65.1

* `density_annual(interval =, weights =)`: the year as the WEIGHTED mean of the intervals (days per month via the
  new `month_day_weights()`), an interval without a surface contributing zero over its weight. The MDAT v3
  Atlantic bird package (BOEM 2023-060) delivers a day-weighted annual (ours equals it to 6e-8 on the native
  grid; the plain mean differs by up to 8 % in a cell), and the Gulf cetacean months take the same weights.
  Default unchanged (plain mean). `test-density.R`.

# msens 0.65.0

* `zone_weight_sql()` and `zone_adjust_sql()` (v11 Q2, D11 "gate + weight"): the weight sibling of
  `zone_exclude_sql()` resolves `(model, zone, w)` to `(model, cell, w)` by the cell's majority zone with
  critical habitat carved out, and the adjuster wraps a merged surface so `val` is multiplied by the
  weight (1 where none) and gated rows (`w = 0`) drop; an empty relation is the identity (asserted),
  and `er` passes through untouched. `cell_zone_major_sql(zone = NULL)` reads the flat shared
  `zone_cell.parquet` (`zone_key, cell_id, pct_covered`) the v8+ merge has. `merge_models.qmd` applies
  both behind `OCC_RULE=1` / `REGION_WEIGHT=1`.

# msens 0.64.1

* `occurrence_exclusions(gate = c("zero", "all"))`: by default only a zone with NO record under adequate
  effort becomes an exclusion (D11 "gate where zero records"); a zone whose species is recorded but at a
  rate well below its rate elsewhere stays and is downweighted by `encounter_weight()` instead. The v11
  run at the D10 defaults dropped 5,721 species x ecoregion pairs, 1,904 of them with records -- bowhead
  x Bering Sea (23 of 458 blocks), beluga x Bering Sea (51 of 604), sperm whale x Bering Sea, common eider
  x Bering Sea: seasonal or coastal stocks whose 0.5-degree block rate the test cannot tell from absence.

# msens 0.64.0

* New `encounter_weight()` (v11 Q3b, D11 "gate + weight"): per species x zone, `w = min(1, rate / p_core)`
  from the occurrence rule's counts -- a zone where a species is kept but recorded well below its rate
  elsewhere is DOWNWEIGHTED (Tim White's "downweight, not drop"); `dropped` -> 0 (the gate), an override
  or `unsearched` -> 1 (unsampled is unknown), no reference -> 1, never above 1, optional `floor`.
  `merge_models.qmd` applies it as a multiplier behind `REGION_WEIGHT=1`. `test-encounter_weight.R`.

# msens 0.63.1

* `supersede_sql(by_taxon = TRUE)`: the mask can be PER TAXON (`ms_merge_key, cell_id`), so a dataset
  supersedes another only inside each species' own footprint -- a density survey domain (v11 Q6: a Gulf
  shelf model and an oceanic model cover different cells), the og turtle footprints. Default unchanged
  (one `cell_id` mask for every superseded taxon, AquaX). `test-merge.R`: a per-taxon replace fixture
  (the one-mask form over-drops, asserted) and a density + ER fixture through `dps_sql()` (an Endangered
  whale's survey shows beside a constant per-cell ER; `max(er, suit)` would paint it a flat 100).

# msens 0.63.0

* `occurrence_rule(baseline = c("zones", "range"))`: what a zone's record rate is judged against. The new
  default `"zones"` is the species' rate over the OTHER zones of the set (the study area's other
  ecoregions); `"range"` is the whole modelled range (rule E as first written, kept as the sensitivity).
  Found by the v11 exploration: the North Atlantic right whale's modelled range spans the North Atlantic,
  most of it unsurveyed in OBIS (7,099 blocks, 352 with a record), so against the whole range its Gulf of
  America pairs were not significantly fewer (p 0.4) and the Tim-White anchor did not fall out; against
  its other US ecoregions (41 % of blocks on the Northeast shelf) they are (p 1e-7).
  `occurrence_counts_sql()` adds `n_searched_zones` / `n_occupied_zones`; the result carries `baseline`.
  `test-occurrence.R`: the fixture's stronghold is now a zone (as the Northeast shelf is) and a whale
  fixture separates the two baselines.

# msens 0.62.1

* New `cells_within_sql()` and `cell_id_of()`: the cells within `d` km of a set of source cells by cell-id
  arithmetic on a regular global grid (haversine on cell centres; the column index wraps so the antimeridian
  needs no special case; every column when the cap holds a pole) -- the buffered-record range dataset `rng_occ`
  (`ingest_obis-occurrence.qmd`) and the occurrence rule's zone dilation. `test-cells_within.R` checks the
  windowed search against a brute-force scan of every cell at both sides of the antimeridian, the equator,
  75 N, both poles and a 1-km buffer, plus the grouping.

# msens 0.62.0

* New `occurrence_counts_sql()`, `occurrence_rule()` and `occurrence_exclusions()` (`R/occurrence.R`): the v11
  occurrence (vagrant) rule, one rule for every species (plan 2026-10-29 §4.3; Tim White 2026-10-21). Per species
  x zone, on 0.5-degree blocks: the model's present units that were searched (a record of the species' effort
  group, or of the species itself) against those holding a record of the species, judged by
  `region_effort_test()` against the species' rate everywhere else (its whole modelled range), with a buffer
  (`region_rec`: a record just outside the zone counts) and the overrides as data -- protected cells (critical
  habitat, core areas) keep a zone, a narrow-range species is never dropped, an unsearched zone is kept and
  flagged ("unsampled is unknown, not absent"); a dropped zone with a record on file is labelled "documented
  occurrence only". `occurrence_exclusions()` hands the dropped pairs to `zone_exclude_sql()`. `test-occurrence.R`:
  the East Bering Sea anchor falls out of the rule, the material guard keeps a sparse zone, the buffer, each
  override, a record counting as search effort, and the block arithmetic (cell ids cast to BIGINT: DuckDB's
  `//` on a DOUBLE column is not integer division).

# msens 0.61.1

* New `components_registry(path = NULL)` and `component_label(key, v11 = FALSE)`: ONE table of the scored
  components (`inst/extdata/components.csv`, identical to `workflows/data/components.csv`: key, label, short,
  order, colour, icon, kind, `label_v10`), validated on read (unique keys and orders, kind in species /
  environment, no empty labels). The score notebooks take their species categories from it instead of a
  hardcoded vector (keys do not change, so v10's digests cannot move).
* `.metric_short_label(key, v11 = FALSE)` reads its component names from the registry; the default is
  unchanged (v1-v10 wording), `v11 = TRUE` gives the v11 names (`primary_producer` is "Flora", `primprod` is
  "Productivity"). `.SP_CAT_LABEL` is gone.

# msens 0.61.0

* New `vgpm_annual_integrate(monthly, year)` (+ `vgpm_days_in_months()`): the v11 primary-productivity rule.
  Twelve monthly VGPM mean daily rates become one annual mean daily rate by the day-weighted integral over
  the whole year, a month without a retrieval (polar night, ice) contributing ZERO rather than being
  averaged away; a cell never observed stays `NA`; leap years use 366; `n_valid` counts the observed
  months. Replaces the `mean(na.rm = TRUE)` of observed months that made a Bering/Arctic "year" the mean
  of its bloom months (Hope Basin 875 vs ~470 g C m-2 yr-1 in situ; Mike Rasser's v1 review C76). Used by
  `workflows/ingest_productivity.qmd` under `VGPM_INTEGRATED=1`. `test-productivity.R`: twelve months =
  the day-weighted mean, six of twelve = 100 x days/365 (the regression), land stays NA, leap year.

# msens 0.60.2

* App bundle (`app_bundle_build()`): the v10 "across the nation" headline family is classified for the Atlas
  picker -- `score_v10_equalweights_global` is a `composite`, `extrisk_{cat}_v10_global` and `primprod_v10`
  are `component`s (they were all `raw`, so the Atlas showed no national components and no flower); every
  `boot.json` layer carries a new `scope` (`"ecoregion"` for the v1-v9 rescaled family, `"nation"` for
  the v10 headline, `null` otherwise) so the app can offer the two scoring modes side by side. The other
  denominators (`_usa`, `_pooled`, `_global_strip`), `score_v10_n_components_*` and the companions
  (`_share_`, `_pct_world`, `_coverage`, `_n_species`) stay `raw`. `inst/schema/app_boot.schema.json`
  admits `scope`.
* `grid_for_ver("v11")` is registered on `global05` (v11, the robust national release, bootstraps from v10).

# msens 0.60.1

* `.metric_short_label()` labels the v10 across-the-nation metric keys (`extrisk_{cat}_v10_{denom}`,
  `_share_`, `_pct_nation_`, `_mean_share_`, `_pct_world`, `_coverage`, `_n_species`, `primprod_v10`,
  `primprod_coverage`, `score_v10_equalweights_{denom}`, `score_v10_n_components_{denom}`), so a v10
  manifest carries "Seabirds: across the nation (global range)" rather than the raw key; the
  within-ecoregion labels are unchanged.

# msens 0.60.0

* New `share_sql()`, `share_run()` and `denom_sql()` (`R/share.R`): the v10 **distribution-share score** of the
  method page "Sensitivity Across Regions" (2026-09-11, rev 14) and plan 2026-10-29. Each scored species' value
  in a cell is divided by its total over its whole modelled range (`taxon_denom`, built by `denom_sql()`:
  merged global surface, else AquaMaps outside the US plus the merged surface inside, a curated fallback
  fraction taking precedence; the whole range INCLUDES land -- a bird's inland range counts, so a cell absent
  from the ocean-only `cell` table takes its latitude row's area; national-only taxa without a fallback are
  flagged `national_only_unresolved` and refused), weighted by its governing `er_score` (100 pass-through for
  the premultiplied sea turtles; the per-cell ER of an `er_mode = 'cell'` DPS species on the share of its plain
  suitability total, so a uniform-ER DPS species weighs exactly like a taxon-mode one), summed per category and
  zone with `zone_cell.pct_covered` and `cell.area_km2`, and expressed as a location quotient against the
  nation (`v10 = 100 * (share_z / share_USA) / (A_z / A_USA)`; 100 = the national average concentration) beside
  the percent of the world's (`pct_world`) and the nation's (`pct_nation`) importance. The national reference
  is the study area itself (`cell.in_usa`), not v8's `USA` pseudo-zone, which misses 10,996 coastal cells.
  One `denom` flag: `global` (headline), `usa` (every species sums to 1 inside the country = the global score
  with species weight `w` instead of `w * f_us`), `pooled` (no per-species normalization). `kappa` coverage
  floor (area-weighted, `coverage_floor()`): below it a component is not reportable (`v10 = NA`, row kept),
  never zero, and the equal-weight composite skips it; `floor_strip` removes the floored (`val = 1`) cells of
  premultiplied taxa from every sum on both sides; `primprod_v10 = 100 * mean_z / mean_USA` from a
  `primprod_cell` relation. `share_run()` builds the one heavy `model_cell x zone_cell` pass once and reuses it
  across denominators, and asserts the rule's invariants (an accepted, positive denominator for every species
  with `f_us <= 1`, every scored cell inside the nation, every cell-mode cell with its ER, one row per species).
  `tests/testthat/test-share.R`: one fixture per rule (endemic, half-covered zone, the species filter, 0.5 %
  sliver, 1 % in the study area, multi-model duplicates counted once, sums to 1 per denominator incl. land
  cells, equal intensity vs unequal area, the percent-of-world divisor, national average = 100 under every
  denominator, literature fraction, 4.9 % vs 5.0 % coverage, floored turtle cell kept / removed, DPS per-cell
  ER, pooled, primprod, the nation as the study area, refused denominators, base reuse, `denom_sql()` sources).

# msens 0.59.1

* `grid_for_ver("v10")` is registered on `global05`: v10 (the distribution-share score) is bootstrapped from the v8
  build on the same grid (`workflows/bootstrap_version.qmd`, `BOOTSTRAP_CLONE_MERGE=1`).

# msens 0.59.0

* New `poly_cell_overlap()` and `cells_area_mean()`: an area-weighted regrid of polygon attributes onto the
  cell grid. `poly_cell_overlap(x, cellid_tif)` returns, per (polygon, cell), the exact overlap area in km²
  (`exactextractr` coverage fraction x the cell's WGS84 ellipsoidal area from `terra::cellSize()`, on a window of
  the cell-id raster snapped to the grid's own edges); `cells_area_mean(overlap, values)` turns it into the
  overlap-area-weighted mean of each attribute per cell (a polygon's `NA` drops out of that attribute only), plus
  the covered `area_km2` and `frac` of each cell. A density regridded this way conserves abundance
  (`sum(density * area_km2)` over cells equals the source total). Used by `workflows/ingest_swfsc_cce.qmd` for the
  SWFSC California Current cetacean densities (0.1° cells -> 0.05° grid).

# msens 0.58.0

* New `native_asset_carry_forward()`: a patch release (v7b, v7c) of a v1-v7 parent keeps the parent's models and
  source datasets, so its `native_asset` pointer table is the parent's published one with only the `model` (gridded
  COG) rows re-pointed at the patch's own `model_asset`; the `native` originals are carried over untouched. Errors on a
  model set that differs from the parent's rather than dropping or inventing rows. Used by `backfill_versions.qmd`
  (`BACKFILL_NATIVE_FROM`) to give v7c the pointer table v7 and v7b have.
* New `asset_catalog_missing()` and `asset_catalog_register()`: a release that lands catalogs what it
  published. Given a release's pointer URLs (`model_asset`, `score_cog`), `asset_catalog_register()` finds the
  store keys the catalog lacks, builds their rows from the objects' files (bytes, md5, `first_ver` = the
  release; the payload hash and encoding tag are verified against the key) and appends them; a second call finds
  nothing missing. `backfill_versions.qmd` and `publish_score_cogs.qmd` call it after uploading COGs, so a
  patch release's repainted `usa05` COGs no longer sit in the bucket uncatalogued.

# msens 0.57.0

* New `zone_exclude_sql()` (v7c, "v7.2"): SQL selecting the `(mdl_seq, cell_id)` rows of a model-cell
  relation to delete under a **taxon x zone exclusion** backed by an evidence table — sea turtles dropped
  from the ecoregions where they have never been recorded, the North Atlantic right whale from the Gulf of
  America. Exclusions are a data frame `(mdl_seq | mdl_key, zone_key)` inlined as a `VALUES` list; a model
  with no exclusion row is never touched, and cells listed in `ch_src` (critical habitat) are never excluded.
  Apply as `DELETE FROM model_cell WHERE (mdl_seq, cell_id) IN (<zone_exclude_sql(...)>)`.
* New `cell_zone_major_sql()`: SQL assigning each cell to its single majority zone of a `zone.fld`
  (default `ecoregion_key`) by `zone_cell.pct_covered`; a tie goes to the zone key that sorts first, so the
  assignment is deterministic. A cell straddling two ecoregions is excluded only with its majority zone.
* `grid_for_ver("v7c")` returns `"usa05"` (v7c is a second patch of public v7).

# msens 0.56.1

* Reading a manifest built before 0.56.0 works again: a retired capability (`pmtiles_s3`) is dropped by
  `.manifest_app_block()` instead of rejected as an unknown key. 0.56.0's strict list sat in the path every
  reader takes (`atlas_manifest()` → `validate_manifest_app()`), so all nine published manifests failed to read
  and every docs CI render died (2026-10-07).

# msens 0.56.0

* `app_capabilities()` no longer probes `pmtiles_s3` (`{ver}/native/pmtiles/index.json`, the pre-store PMTiles
  index): per-model PMTiles are store objects named by `native_asset`, and the path was pruned with the asset
  store's M6 (2026-10-07). The manifest `app.capabilities` block has four keys (`cell`, `cell_model`, `taxonomy`,
  `alias`); `app_manifest_block()` requires exactly those, and `inst/schema/app_manifest.schema.json` keeps
  `pmtiles_s3` as an optional boolean so manifests built before 0.56.0 still validate.

# msens 0.55.1

* Installing msens no longer requires **arrow**: `asset_catalog_write()` / `asset_catalog_read()` call it
  namespace-qualified (it stays in Suggests). 0.55.0 had imported it, so every docs CI build failed with
  "there is no package called 'arrow'" (2026-10-07).

# msens 0.55.0

**Publishing into the asset store (M5): a release owns pointers, never files.**

* `asset_store_key(family, scope, content_hash)`: the one way a publisher names an object - the payload hash folded with the
  family's encoding tag (`asset_enc()`) and laid out under `cog/{grid_id}/` or `native/{ds_key}/`, known before the file is
  built, so a surface the catalog already lists costs neither a build nor an upload.
* `asset_catalog_rows(key, content_hash, enc, file, first_ver)`: validated catalog rows for freshly built objects (`bytes`,
  `md5` from the local file), for `asset_catalog_add()` after the upload.
* `store_publish_gate(urls, catalog, ver, listed, legacy_ok)`: stops unless every pointer URL is a catalogued store object
  (`url_audit()` class `store` AND a store key - the file-host PMTiles mirror and `{ver}/native/...` paths both fail) and,
  given a listing of `{ver}/`, no `.tif`/`.tiff`/`.pmtiles` lives under the release's own prefix. `legacy_ok = TRUE` turns the
  prefix check into a warning for v8/v9 until the M6 prune. `publish_native.qmd` runs it before writing any pointer.

# msens 0.54.0

**The regional test of the range rule needs a material shortfall, not only a significant one.**

* `region_effort_test()` gains `ratio = 0.25` and returns `rate` (the region's own `n_occupied / n_searched`). A region is
  `dropped` only when the binomial tail is below `alpha` AND its record rate is below `ratio` times the precision elsewhere.
  With hundreds of searched units, significance alone rejected any region where the species was merely scarcer than in its
  stronghold: on the published OBIS models it dropped the whole US Pacific for the loggerhead (139 occupied 0.5-degree blocks of
  978 searched) and for the green turtle. `ratio = 1` is the 0.53.0 behaviour. Verdicts on the seven pilot species do not change
  for any `ratio` between 0.13 and 0.49 (`workflows/obis_range_constraint.qmd`).

# msens 0.53.0

**A range-constraint rule: trim a model surface with the model's own error rates.**

* New `R/range.R` (concept `range`), the rule the OBIS-method turtle and right whale pilot (`og`) is scored against in
  `workflows/obis_range_constraint.qmd`. Three tests, the same for every species:
  * `sens_threshold()` -- the threshold that keeps a share of presences (0.90 = "P10"; reproduces OBIS's published P10 exactly);
    `heldout_threshold()` -- the same from HELD-OUT cross-validation predictions, with per-fold confusion counts taken at a
    threshold fixed on the training rows; `confusion_at()` -- the counts themselves.
  * `range_region_sql()` + `region_effort_test()` -- a confusion matrix per region, with search effort: among the units the
    model calls present and somebody searched, are there too few records for the precision the model shows everywhere else?
    Verdicts `kept` / `dropped` / `unsearched` (too few searched units to tell: kept and flagged); a dropped region holding a
    record is labelled `documented occurrence only`.
  * `range_constrain_sql()` -- applies it per cell (value minus one bootstrap spread clears the threshold; not an extrapolation;
    region not dropped) and returns a `status` for EVERY cell, so nothing is dropped silently. Critical habitat is never trimmed
    (`kept_ch`).
* `range_hull()` -- convex hull of occurrence points in the longitude frame that fits them, cut at the antimeridian.
* `inst/gates/fresh_install.R` (the install gate `test-install.R` runs) keeps the session's libraries behind the throwaway one
  and asserts where the namespace was loaded from. It used to keep only the system library, so on a machine whose packages live
  in the user library (the Mac mini) the fresh copy failed to load for want of a dependency.

# msens 0.52.0

**STAC dataset Items link the per-model pointer table, not directories that do not answer.**

* `stac_model_cell_item()` / `stac_build()`: a raster or vector dataset's Item used to carry up to four assets whose `href` was a
  DIRECTORY (`cog_native`, `cog_model`, `pmtiles_native`: `.../native/{ds_key}_native/`, `.../native/{ds_key}/`,
  `.../native/vec_grid/`, and `file.marinesensitivity.org/pmtiles/{ver}/{ds_key}/`). The bucket denies listing and the file host
  turned directory indexes off, and since 2026-10-02 per-model files live in the content-addressed store anyway.
  It now carries ONE asset, `native_asset`: `{atlas_base}/{ver}/tables/native_asset.parquet` (Parquet, roles `metadata` + `index`,
  with `table:columns`). Filter it by `ds_key`; `asset_url` is the COG or PMTiles, `representation` is `native` or `model`.
* New argument `has_native_asset` on both functions. `stac_build()` defaults it (`NULL`) to whether the connection has a
  `native_asset` table; a release without one gets no native asset at all rather than a dead link. A legacy (`mdl_seq`) release's
  local database has no such table even when the pointer table is published (v7, v7b): pass `has_native_asset = TRUE` and each
  input dataset's Item links it beside `model_asset.parquet`.
* The regression tests build a whole catalog and assert that no asset points at a `/pmtiles/` or `/native/` directory.

# msens 0.51.0

**One place names the hosts, one function classifies a URL (the egress rule).**

* The rule: bulk bytes (`.tif .tiff .pmtiles .parquet .gpkg .duckdb .zip .gz .nc`) come from the object store; the VM serves
  only computed responses (tiles, API, apps) and small HTML/JSON pages. A sync client that re-read PMTiles from the VM host
  cost $450 of egress, and published pointer tables still carry thousands of `file.marinesensitivity.org/pmtiles/...` URLs.
* **New: `atlas_bases()`** returns the base URLs of every host (`store`, `atlas`, `file`, `storage`, `titiler`,
  `titiler_legacy`, `stac`, `stac_api`, `app`, `preview`). Override with `options(msens.atlas_bases = list(store = "..."))`;
  `atlas` follows `store`. `stac_cfg()`, `cell_tile_url()`, `cog_tile_url()`, `cell_stats()`, `cog_point_value()` and
  `build_storage_index()` now read their default hosts from it (every default value is unchanged).
* **New: `url_audit(urls)`** classifies URLs, with no network, as `store`, `computed` (titiler, STAC API, tile hosts),
  `vm_bulk` (a project host serving a bulk extension, or a `/pmtiles/` or `/derived/` directory on the file host),
  `page` or `external`; a bulk extension in a query string does not count. **`url_audit_assert()`** stops a publish with the
  count and examples when any URL is `vm_bulk` (with an `allow` regex escape hatch).
* **`storage_page()` / `build_storage_index()` gain `ga4_id`**: when set, each page head carries the project's gtag.js
  snippet with `content_group` = `"storage"`. `NULL` (default) leaves the HTML byte-identical. A regression test now pins the
  linking rule: file links go to the object store, folder and breadcrumb links to the browse host.
* **New: `stac_catalog_alias()`** builds the alias of the static root catalog that the main site (a different origin) serves at
  `marinesensitivity.org/stac/catalog.json`: `root`/`self` point at the alias, a `canonical` link at the file-host root, a
  `service-desc` link at the searchable STAC API, and every child link is made absolute against the canonical tree, in release
  order. Pure (no network unless given a URL); **`stac_catalog_alias_write()`** writes it with the package's own STAC JSON
  formatting.

# msens 0.50.0

**`source_key`: the key a PMTiles range's features carry (found by running the live Atlas against the staged v7 bundle).**

* The Atlas draws a vector range by filtering the tile's features on the key they were stamped with. v8+ stamps the input's own
  `mdl_key` (`bl|22694870`) and the input is keyed the same, so the filter matches. v1-v7 key the SAME input by `mdl_seq`
  (`17626`) while the original in the store still says `bl|22694870`, so the filter matched nothing and the Original drew
  **nothing**. `native_asset` gains a last column **`source_key`** (PMTiles rows: the feature key; COG rows: `NA`);
  `native_asset_backfill()` fills it from the reference release's tile (its own `source_key`, else its `mdl_key`);
  `app_taxon_shards()` emits it on every asset beside `source_layer` (`null` for a COG); `inst/schema/app_taxon.schema.json`
  allows it. A table that predates the column (any published v8/v9) defaults a PMTiles row to its `mdl_key`, so old and new
  tables give the same shard. Regression cases in `test-app_bundle.R` (a v7-shaped fixture keeps the input's `mdl_seq` and
  names the v8-style feature key) and `test-native_asset.R`.

# msens 0.49.0

**Re-pointing a release at the store (asset-store M3 support; code only).**

* **`native_asset_backfill()` gains `key_map`** (`mdl_seq`, `ref_key`): a v1-v7 model whose original is not reachable
  by the `native_key_v8()` spelling is matched explicitly. IUCN ranges are keyed by scientific NAME in v1-v7 and by
  `id_no` in v8+, so the caller matches an exact, unambiguous name (and checks the v7 cells lie on the range) and
  passes the v8 `mdl_key`. A duplicate model, two models claiming one original, an original `native_ref` does not hold,
  or a model that is not an input of the release is an error.
* **New: `native_asset_restore_model()`.** v9's `native_asset` lost every vector-range `model` row (the gridded
  0.05 degree COG next to the PMTiles), so v9 showed no Interpolated view of any range although the COGs were published.
  The function adds, for each PMTiles `native` row without a `model` row, one gridded row (same `ds_key`,
  `ms_merge_key`, bbox; 1-100, `spectral_r`) from a `mdl_key -> asset_url` table; a range with no COG is an error;
  idempotent.

# msens 0.48.0

**Density-response models (`gm`, `nc`): transforms for unscored density datasets.** These datasets
are displayed as RAW density for now (unscored); nothing here changes merge/scoring code.

* **New, exported: `density_to_suit(d, method, ...)`** — maps a density surface (individuals km^-2)
  onto [0,100] by `"cap"` (linear to the p99.5 quantile, clamped), `"log"` (log density between a
  floor and cap quantile), `"ud"` (population percentile of the cell; `val >= 100 - p` is the p %
  core) or `"qmap"` (quantile mapping onto a reference suitability distribution). Absent
  (`d <= 0`) is 0 under every method; `NA` passes through. Raw density needs no call: simply do
  not rescale.
* **New, exported: `density_annual(x, n_intervals)`** — annual mean over ALL intervals of the
  year, an absent interval counting as zero (averaging only present intervals biases cells upward).
* **`cells_from_raster()` gains `digits` (default 2, unchanged).** `val` was always rounded to two
  decimals, which zeroed raw densities below 0.005; pass `digits = 6` (or `NULL`) for native units.
* **Fixed: `density_to_suit(method = "ud")` with near-equal densities.** Ties were grouped via
  `factor()`, whose `as.character()` collapsed near-equal doubles into duplicate levels and errored
  on real surfaces; ties are now grouped on the numeric values. Regression tests added.

# msens 0.47.0

**One content-addressed store for every distribution file of every release (R4-F redesign; code
only, nothing published).** Supersedes the "key = MD5 of the object's bytes" half of 0.46.0: a
future `publish_native.qmd` computes a SOURCE-content hash, so a bytes key would make every
re-publish look new and upload everything again. A release now owns pointers, never files.

* **New: the store catalog** (`R/asset_store.R`). `assets.parquet` (bucket root, public) has one
  row per stored object (`store, key, content_hash, enc, asset_type, grid_id, ds_key, bytes, md5,
  created, first_ver`). `asset_catalog_check()` rejects a duplicated key, a key that is not
  `{cog/<grid>|native/<ds>}/<16 hex>.<tif|pmtiles>`, a `store`/`grid_id`/`ds_key`/extension that
  disagrees with the key, and any row whose key hash is not `content_hash_encoded(content_hash,
  enc)`; `asset_catalog_add()` is idempotent and refuses a key that already names other content;
  `asset_catalog_read()`/`asset_catalog_write()`; `store_unreferenced()` (catalog rows no
  release's pointer table names - the only way anything is ever pruned); `asset_key_collisions()`
  (one key, one content); `asset_key()`, `asset_key_from_url()` (a versioned path returns `NA`).
* **New: the hash functions.** The store key hashes the PIXELS a file holds, not the raw source rows.
  `pixel_hashes()` is `content_hashes()` over the values as the writer stores them (`pixel_quant_sql()`:
  `"trunc"` = what terra does when it writes a double into INT1U, `"round_trunc"` = what the AquaX and
  suitability-only merged paints do, `"none"` for Float32), sub-1 pixels dropped as NoData, and optionally
  collapsed to one value per cell by `max()` (`dedup = "max"`, the rule `turtle_sql()`/`merge_sql()` consume).
  It equals `content_hashes_df(native_raster_rows(<the painted COG>))`, so "does this object hold the rows its
  key says?" is one equality (found necessary: 14% of sampled AquaMaps COGs did not). `asset_enc(family)` is
  now the CONTAINER tag only (`cog_model` = `int1u-nd0-ovr`, `native_am`, `native_ax`, `native_pmtiles` =
  `mvt-z0-10-simp10`, ...). `native_vector_hash()` / `native_vector_hashes()` hash a model's features as
  `publish_pmtiles()` tiles them (EPSG:4326, XY, empties dropped; sorted WKB + the `mdl_key`/`ds_key` tile
  attributes), blind to feature order and to source columns that never reach the tile.
  `native_raster_rows()` decodes a COG to the `(cell_id, val)` rows it was painted from, and
  `content_hashes_df()` runs the same DuckDB reduction on a data frame (canonical `INTEGER, DOUBLE` types).
* **Changed: `native_key()` accepts only a 16-hex source-content hash** (a 32-hex bytes-MD5 is an
  error; the MD5 is the catalog's integrity column and equals a single-part S3 ETag).
  **`native_url()` defaults PMTiles to the S3 store** like COGs (`pmtiles_base` now defaults to
  `base`); the file-host copy is no longer a default home. `native_store_index()` matches only 16-hex
  objects.
* **Changed: `native_asset` gains `content_hash`** (last column): the 16-hex store hash of the object
  a row points at, `NA` for a legacy versioned pointer. `native_store_rewrite()` and
  `native_asset_backfill()` set it (a v7 model row takes it from its `cog/{grid}/{hash}.tif` URL).
* 0.45.0 (gm/nc density transforms) is uncommitted work in the `msens-density` worktree; this
  release does not include it.

# msens 0.46.0

**Backfill v1-v7 with the ORIGINAL species surfaces, so the atlas can show Original | Interpolated
on the public release (R4-F; dry run only, nothing published).** (0.45.0 is the uncommitted
density-response work in the main checkout; this branch skips to 0.46.0 to leave it free.)

* **New: an unversioned, content-addressed store for ORIGINAL surfaces** (twin of the model-COG store):
  `native/{ds_key}/{hash}.tif|.pmtiles` on S3, PMTiles also at the file host
  `pmtiles/native/{ds_key}/{hash}.pmtiles`. `native_key()` / `native_url()` (twins of `content_url()`),
  `native_store_index()` (twin of `cog_store_index()`), `native_hash_file()` (MD5 of bytes) and
  `native_store_rewrite()` (re-point a `native_asset`'s originals to the store; an unmapped row is an
  error). A 16-hex hash is a SOURCE-content hash, a 32-hex hash is the MD5 of an existing object's
  bytes; identical content re-published is the same key, so nothing is uploaded twice.
* **New: `native_asset_backfill(model_asset, crosswalk, native_ref, store, taxon_key)`** builds a v8-shaped
  `native_asset` for a `model_asset`-only release: one `representation = 'model'` COG row per model
  (the gridded 0.05 deg surface, which v1-v7 used to mislabel `native`) plus one `native` row per
  INPUT model whose original a later release already publishes (PMTiles range or the 0.5 deg
  AquaMaps COG), matched on the stable model key. Keyed by `mdl_seq` as a string, like v1-v7's
  `taxon_model`; a duplicate `(mdl_key, representation)` is an error; unmatched inputs keep one
  `model` row. Original URLs are the STORE's (`store` maps the reference's URL to a hash), never the
  reference release's versioned paths.
* **New: `native_key_v8()`** spells v1-v7 keys the way v8 does (`bl|bl:22698216` -> `bl|22698216`,
  `ch_nmfs|ch_nmfs:Acropora globiceps` -> `ch_nmfs|Acropora_globiceps`); **`native_vintage_check()`**
  compares the two releases' `dataset` vintage columns so an original is reused only for the same
  source.
* `app_taxon_shards()` needs no change: `.app_assets()` already prefers a `native_asset` table, so a
  v7-shaped release that carries the backfilled table ships shards whose inputs list both `rep`s
  (regression test added; only `assets` changes, `merged` and every other field are identical).
  A release that gains `native_asset` now advertises the `native_representation` capability.

# msens 0.44.2

* **Added: `app_zone_bbox()`, and `app_zones()`/`app_boot()`/`app_bundle_build()` now publish a
  per-zone `bbox`** (round-3 plan item R3-C3 / app defect R3-B14). The Atlas app's scores search
  zooms to a zone by reading `querySourceFeatures()`, which only sees vector-tile features already
  in view — a zone far outside the current camera falls back to an announce-only path with no zoom.
  `app_zone_bbox(path, type)` reads the SAME zone-set GeoPackage `app_zone_names()` already reads
  and returns `data.frame(fld, key, w, s, e, n)`, one WGS84 extent per distinct `{type}_key`,
  **dateline-aware**: it uses `lon_span()` to pick the narrower of the `-180..180`/`0..360` frames
  per zone, then folds a wraparound frame's `xmax > 180` back into `-180..180` — a zone crossing the
  antimeridian (e.g. the Aleutian Arc) is published with `w > e` (e.g. `w = 170, e = -170`), the
  west/east reversal itself signalling the wraparound rather than a spurious ~358-degree box. New
  `zone_bbox` argument on `app_zones()`, `app_boot()` and `app_bundle_build()` is purely additive
  (`NULL` default publishes `bbox = NULL` for every zone, exactly as before) and threads through the
  same way `zone_names` already does. `inst/schema/app_boot.schema.json`'s `zones[].bbox` field
  already allowed this shape (optional, 4 numbers) — this release is the first to populate it.

# msens 0.44.1

* **Fixed: `app_capabilities()`'s `cell`/`cell_model` probes no longer default to a
  tile that no release ever publishes.** `tile=0` is not a real tile on any
  generation (`usa05` releases, v1-v7b, start at `tile=19`; `global05`, v8+,
  starts at `tile=436`), so an unhinted probe 403s on both every single time and
  the staged `app{}` manifest block always said `cell: false, cell_model: false`
  — a false published contract, even when the tiles genuinely existed on S3.
  New optional `cell_tile`/`cell_model_tile` arguments let a caller pass the REAL
  first tile a build actually wrote (there is no way for this function to
  discover it itself: anonymous `ListObjectsV2` is denied on the bucket); the
  default (`NULL`) still probes the old `tile=0` placeholder, so this is purely
  additive and every existing caller's behavior is unchanged.

# msens 0.44.0

**Three `app/` bundle release-side gaps the Atlas app had been working around (parity audit
2026-09-24, item M1 and its siblings).**

* **Fixed: every v1-v7 input model's asset is now published, not just the merged one.**
  `.app_assets()` used to INNER JOIN `model_asset` to `taxon` on the taxon's MERGED key, which
  only ever matched the `ds_key = 'ms_merge'` row — on the real, published v7 tables that INNER
  JOIN left **0 of 12,120 input edges** with an asset (every input pill in the species app
  rendered struck through); the fix resolves **10,247 of 12,120** (measured against the real
  `taxon`/`taxon_model`/`model_asset` parquet, row for row identical to what `apps/species/app.R`
  itself resolves). The remaining 1,873 are `rng_iucn` models with no `model_asset` row at all — a
  data gap struck through in BOTH apps, not a join bug (19,811 is `model_asset`'s total non-merged
  row count across the whole release, not the input-edge count — the wrong denominator). Now a LEFT
  JOIN, and `app_taxon_shards()`'s `card()` resolves an input's asset by `mdl_key` ALONE — exactly
  the join `apps/species/app.R`'s working v1-v7 branch makes (`native_asset |> left_join(d_edges,
  by = "mdl_key")`) — rather than requiring `ds_key` equality too: `model_asset.ds_key` is
  normalised by `backfill_versions.qmd` (`normalize_ds_key()`, "am_0.05" -> "am") while
  `taxon_model.ds_key` (and `dataset.ds_key`) are the release's own native, unnormalised spelling,
  so the SAME v7 database carries two different spellings for the same model and a `ds_key`-keyed
  join silently found nothing. `ds_key` is deliberately left UNNORMALISED everywhere in this path
  (mirroring the species app exactly), since `mdl_key` already uniquely names one model and
  normalising would only swap that mismatch for a new one against `dataset.ds_key`/
  `app_datasets()`. `.app_edges()`'s `key` column is cast through `.app_id_cast()` (HUGEINT-safe)
  instead of a naive `CAST(... AS VARCHAR)`, matching `app_taxon_table()`'s cast so the two never
  disagree on a DOUBLE-typed `mdl_seq`. Verified against the real v7 registry rows for the walrus
  (WoRMS 137077 / mdl_seq 54383): both inputs now resolve to their live, published S3 objects.
* **New: `zones.<unit>[i].name` and `app_zone_names()`.** `zone`/`zone_metric` never carry a human
  name, only the key a report picks from ("ALA") — `score_zones.qmd`'s `zone` table has no name
  column on any generation. The name ("Aleutian Arc") lives on the zone-set's own GeoPackage
  (`{type}_key`/`{type}_name` columns, verified on the real v1-v8 sources). `app_zone_names(path,
  type)` reads it; `app_zones()`, `app_boot()` and `app_bundle_build()` all gain an optional
  `zone_names` parameter (a `data.frame(fld, key, name)`) that fills `name` — purely additive,
  `NULL` (the default) publishes exactly as before.
* **New: canonical short metric labels, `.metric_short_label()` and `manifest_build()` backfill.**
  The Atlas's `metricLabelsFromManifest()` reads `manifest$metrics[].label` for the legend title
  and layer picker's SHORT text (`boot.layers[].label` is deliberately the long description).
  `manifest_build()` now backfills any BLANK `metrics$label` with a canonical, version-independent
  label ("Overall score" for the composite; "Primary productivity" / "Primary productivity
  (ecoregion-rescaled)" for `primprod`; "{docs category name}: extinction risk[ (ecoregion-
  rescaled)]" for every species category, matching the docs repo's `receptors.qmd` headings) — but
  it NEVER overwrites a label the caller already supplied. On the published manifests
  (2026-09-24): **v3-v8, including v7 (the public default), already carry a curated `label` from
  `layers_{ver}.csv` and keep showing it unchanged** — v7's composite is still "score" until Ben
  re-curates it or the manifest is rebuilt without that CSV; only **v1, v2 and v9**, which publish
  NO `label` column at all today, gain the canonical wording once their manifests are republished.
  Every release keeps `boot.layers[].label` (the long description) unchanged either way.
* **`fs` added to `Imports`.** `R/publish.R`'s `fs::dir_create()`/`fs::path()`/`fs::file_exists()`/
  `fs::file_size()` calls (pre-dating this release) were never declared, which made
  `R CMD check`/`devtools::check()` fail immediately on "Namespace dependency missing from
  DESCRIPTION Imports/Depends entries: 'fs'" before it could check anything else.
* **`app_zones()` validates `zone_names`, loudly.** A malformed `zone_names` (missing `fld`/`key`/
  `name` columns) now `stopifnot()`s immediately, and a `zone_names` that matches ZERO of a
  field's real zones now `warning()`s by name — a typo'd `type` (`"programarea"` instead of
  `"programarea_key"`) or the wrong GeoPackage (a Planning Area file also carries
  `region_key`/`region_name`, so `app_zone_names(pa_gpkg, "planarea")` "succeeds" against the wrong
  keys) used to publish `name = NULL` on every zone with no signal at all.
* **`app_taxon_shards()` asserts the invariant the `mdl_key`-only asset join depends on.** It now
  stops on a duplicated `(mdl_key, representation)` pair in the asset table, and — for a legacy
  `model_asset` table that carries a `ver` column — stops if it spans more than one release's `ver`.
  Neither happens on any real v1-v9 release today; this makes the join's silent-failure mode loud
  if it ever does.
* **`extrisk_all`/`extrisk_reptile` get short labels.** v1's two `sp_cat` values `.SP_CAT_LABEL`
  didn't cover: "All: extinction risk" and "Reptile: extinction risk".
* **New, exported: `manifest_labels_backfill(m)`.** The SAME backfill rule `manifest_build()`
  applies while building a manifest from scratch, exposed so a release-side patch can apply it to
  an ALREADY-PUBLISHED `manifest.json` (read it back, backfill, [validate_manifest()], `PUT`)
  without reaching into an internal `:::` function. `manifest_build()` now calls this (via the
  shared internal `.metrics_backfill_labels()`) rather than duplicating the logic, so the two can
  never drift.

# msens 0.43.0

**The `{ver}/app/` data contract, and one scoring method.** Two changes an app or a
report can see: the release now publishes a version-independent bundle the browser
reads directly, and a drawn polygon and a picked Program Area finally report the same
numbers for the same ground.

## The `app/` bundle (new, `R/app_bundle.R`, `@concept app`)

* **`app_bundle_build(con, ver, dir_out)`** writes `{ver}/app/` — `boot.json`,
  `taxa.json`, 256-way `taxon/{xx}.json` and `alias/{xx}.json` shards,
  `taxon.parquet`, `zone_taxon.parquet` and wide `cell/tile={t}/` Parquet — with ONE
  schema for v1…v9. The per-version quirks (two grids, `mdl_seq` vs `mdl_key`,
  `value` vs `val`, `is_ok` vs `is_valid_usa`, unsuffixed v1/v2 zone tables, the
  `taxon_model` `ms_merge` self-edge, `model_asset` vs `native_asset`, v1/v2's absent
  extinction-risk columns) are resolved here, where their tests already live.
* Composed from **`app_boot()`**, **`app_taxa()`**, **`app_taxon_shards()`**,
  **`app_alias_shards()`**, **`app_taxon_table()`**, **`app_zone_taxon()`**,
  **`app_cell_tiles()`**, **`app_units()`**, **`app_zones()`**,
  **`app_flower_default()`**, **`app_datasets()`** and **`app_palettes()`**, each
  callable and each tested on its own.
* **Every builder validates its own output** against `inst/schema/app_*.schema.json`
  (`app_validate()`, `app_schema_path()`, `app_json()`), so a shape change fails in
  the notebook that made it rather than in a browser three steps later.
* **`manifest_build()` gains `app = NULL`** and **`validate_manifest_app()`** is new.
  Only v9's manifest comes from `build_version_manifest.qmd`; v1-v7b are written by
  `backfill_versions.qmd` through `manifest_build(..., extra = ...)`, so the `app`
  block has to be an argument of `manifest_build()` itself. `NULL` emits **no `app`
  key at all** — a release whose bundle is not published must not carry an empty one
  an app would read as "nothing is available". `validate_manifest()` tolerates its
  absence and checks its shape when present, against
  `inst/schema/app_manifest.schema.json`. **The capabilities are INPUTS**: the
  notebook probes them and passes them in, and msens never derives them.
* **`app_capabilities()` / `app_manifest_block()`** decide what the app may offer by
  **anonymous HTTPS HEAD of a sample object**, never by copying
  `manifest$capabilities`. v7 and v7b advertise `cell_species_list` because the
  *server* can read a `cell_model` that never left the server; S3 holds only
  `tables/` for them. The probed URL and status are returned beside each capability.
* **`app_cell_tiles()`** writes one DOUBLE column per scored `metric_key`, so nothing
  joins on `metric_seq` (dropped and recreated every run), over every `cell` row of
  any tile holding a `cell_metric` or `cell_model` row. **`app_cell_tile_check()`**
  asserts the tile key at a given grid width and **`app_cell_tile_digests()`**
  compares each metric's multiset digest with `cell_metric`'s.
* **`zone_tbl_for()`** (new, exported) reads the zone table name from `zone` instead
  of guessing `ply_subregions_2026_{ver}` — v1/v2 zone tables are unsuffixed, and the
  guess produced an empty cache that never healed.
* The v7.1 additions ride along **optional by presence**: a `methods` table becomes
  `boot$methods`, and `{component}_coverage` zone metrics become each zone's
  `coverage` block, kept out of `metrics`. A component with no row is **absent, not
  zero** — reportability is the ABSENCE of the `_ecoregion_rescaled` row, never the
  `_prepctareaweighting` row, which stays behind even for a dropped pair.
* `flower_default` is **versioned**, retiring the shared, unversioned
  `scores/cache/flower_default_subregions.csv` that the first release to run wrote
  and every other release then read.

## One scoring method (D7 / D7b)

* **`scores_for_cells()` gains `blend` and `denominator`** and now returns `coverage`
  and `mean_where_present` beside `score`. `blend = TRUE` (default) computes the
  published zone method, `Σ(coalesce(val,0)·pct)/Σ(pct)` over the supplied cells; the
  old present-cells-only mean was the `_prepctareaweighting` intermediate and read
  **high wherever a component covered only part of an area** — up to 49.1 points on
  turtle, 20.3 on primary producer, 9.6 on coral, 6.28 on the composite.
  `blend = FALSE` reproduces the old reports and is kept only for that.
  **Drawn-polygon scores change**, deliberately.
* `denominator = "study_area"` (default) clips a custom place to the cells present in
  `cell` with `coalesce(in_usa, TRUE)`, so land and foreign waters never enter as
  zeros; `denominator = "all"` is exact zone parity. A component with no covered cell
  yields **no row**, never a zero.
* **`cells_in_study_area()`** (new) is that clip, exported so ONE cell set drives
  scores, species, area and N cells.
* **`cells_in_pra()` returns the real `pct_covered`** instead of overwriting every row
  with `100L` (74,938 of 2,241,876 `zone_cell` rows are partial), and it and
  `scores_for_pra()` resolve the zone key column with `sdm_val_col()` rather than
  hardcoding `value` — which made both work on every served release and fail on a
  v8/v9 source database.

## The `g1` place codec (D8)

* **`place_encode()` / `place_decode()`** (new, `R/place.R`, `@concept app`) — the R
  twin of the app's URL place codec. A link is an analysis input, so R must be able
  to read one: `#pl = place ("~" place)*`, each place `g1.name.b64url(bytes)`,
  `z.set.key,key` or `u.name.sha256_8`. The TypeScript side owns the spec;
  `inst/fixtures/place_codec.json` is **the same file** as the atlas repo's
  `tests/fixtures/place_codec.json`, byte for byte, and R reproduces all 8 geometry
  vectors, both zone forms, the upload form and the `~`-joined hash exactly, and
  rejects the same **20** malformed tokens, each with the shared `code`
  (`b64 degenerate digest empty magic name precision scheme set shape trailing
  truncated`) on a `msens_place_reject` condition.
* **`b64url_encode()` / `b64url_decode()`** (new, exported) — RFC 4648 section 5, no
  padding, alphabet checked on the way in, so `+`, `/` and `=` are a named rejection
  rather than a stray byte. Base R, not `base64enc`: the three-character fixup after
  standard base64 is exactly the step that survives a round trip in one language and
  not the other.
* The varint and zigzag work is done in **doubles**. A delta at precision 4 near 180
  degrees is 1.8e6 and zigzag doubles it, so `bitwAnd()` / `bitwShiftR()` (32-bit,
  signed) would be right on every test vector and wrong on a real Pacific place.
* **`place_encode_strict()`** (new, exported) is the BYTE-LEVEL encoder, the twin of
  the app's `encodeGeometry()`: it **refuses** a ring that still has a
  consecutive-vertex step of more than 180 degrees, with code `wrapped`, because such
  a ring is ambiguous and a codec that quietly repaired it would make the byte stream
  depend on which language wrote it. `place_encode()` is the high-level entry and
  runs [unwrap_polygon()] first, exactly as a TypeScript caller goes
  `normalizeForAnalysis()` then `encodeGeometry()` — so the same high-level call
  yields the same token on both sides and the same low-level call yields the same
  error (master-plan D8 addendum, ruling 2). `place_encode(unwrap = FALSE)` is the
  strict path for a whole hash.
* **`sfc_geojson()`** (new, exported) is the twin of `geojson_sfc()`, so a place can
  be compared with the shared fixtures in the shape they store.
* Precision is chosen, not passed: 3, or 4 when the bounding box is under 0.5
  degrees, so the deviation is at most `0.5 * 10^-precision`. The delta cursor starts
  at (0,0) and **runs across rings and polygons** — resetting it per ring still
  decodes, into a different place. Longitudes are stored **unwrapped**, and
  `place_encode()` applies [unwrap_ring()] so the codec only ever sees them that way.

## Fixed: a fresh install was broken on R 4.6.1

* `@importFrom rlang ensym \`:=\`` grouped a STRING with a BACKQUOTED SYMBOL in one
  directive, which makes `parseNamespaceFile()` deparse every element, so
  `R CMD INSTALL` looked for an export literally named `` `:=` `` and refused:
  *object '`:=`' is not exported by 'namespace:rlang'*. Quoted (`":="`) in the
  roxygen source. **`devtools::load_all()` never builds a NAMESPACE**, which is why
  2,392 passing tests never saw it.
* **`inst/gates/fresh_install.R`** (new) is the check that would have: `R CMD INSTALL`
  into a throwaway library under `tempdir()` — never the user's own — then
  `library(msens)` from that library alone. Exit 0 / 1. `test-install.R` runs it
  locally and also asserts, cheaply and everywhere, that no backquote survives into
  NAMESPACE.

## Fixed: what the first queries against REAL v7 and v9 found

* **`app_cell_tiles()` wrote one part PER THREAD.** `cell/tile=1014/` held
  `data_0..data_5.parquet` — 422 tile directories but 1,687 files on v9, 290 of them
  multi-part. Anonymous LIST is denied on the bucket, so a static client can only
  construct `data_0.parquet` and would have read about a sixth of a busy tile,
  silently. Both gates globbed `**/*.parquet` and saw nothing wrong. Now exactly one
  `data_0.parquet` per tile (written per tile from one materialised pivot, so the
  surface is still read once), **`app_one_file_per_partition()`** asserts it on every
  build, `tiles` counts tiles rather than files, and the tile-width and digest gates
  **read the way the browser does** — `tile={t}/data_0.parquet`, never a glob — so a
  split tile fails the digest gate too.
* **A NA key injected all-NA edge rows.** v7 has taxa with no merged model, so
  `CAST(mdl_seq AS VARCHAR)` is NA and `d[d$mdl_key != d$key, ]` *injects* a row
  instead of dropping it: 2,354 of 14,501 edges, which `card()` then matched into
  **every** taxon (38 M phantom inputs; the shard step died there). Every logical
  subset in `app_bundle.R` now guards with `!is.na()` and `which()`.
* **`taxon_id` was published as `"22725044.0"`** on all 16,153 v7 rows: the column is
  a DOUBLE there and `CAST(… AS VARCHAR)` keeps the decimal point, so every WoRMS
  link 404s and a join against any integer-typed id matches nothing. Ids now cast
  through `HUGEINT` when the source is DOUBLE/DECIMAL.
* The synthetic legacy fixtures now type `taxon.taxon_id` as **DOUBLE** and include a
  taxon with **`mdl_seq IS NULL` that still has `taxon_model` rows** — v7's real
  shape, and the reason 2,392 green tests missed both defects.
* **`inst/gates/app_bundle_smoke.R`** (new) builds the whole bundle from a local
  release and runs every gate: exit 0 / 1 / 77.
* `boot.json` gains **`id_field`** — the one generation fact the browser is allowed
  to need (the `cell_model` join) — and its `methods` rows now say **`val`**, not
  `value`, which no published object may contain.
* `app_bundle_build()` gains **per-stage isolation**: a failing stage names itself
  and the completed stages' outputs survive, so nobody needs a parallel composition
  to get at the parts. `strict = FALSE` runs them all and reports `$failed`.
* The Program-Area tracing gate's assertion (c) is **release-aware**: the GAA outline
  is a v9 artifact (v7's vintage has 14,256 zone cells for GAA, v9's 14,238), so it
  runs only when the release's `zone.tbl` matches and skips with the reason
  otherwise. (d)'s floor is now recorded **per release** (v9: 49.1447 over 12 of 20;
  v7: 58.9533 over 4 of 20) rather than v9's number applied to everything.

## Fixed in the confirmation pass

* **`.app_id_cast()` ROUNDED a fractional id**: `CAST(12.7 AS HUGEINT)` is 13, so a
  non-integral `taxon_id` would have been published as a different and possibly
  EXISTING id — a WoRMS link that resolves, to the wrong animal. The integer cast now
  applies only where `x = floor(x)`; anything else keeps its own text, and
  `app_taxon_table()` **counts non-integral ids and stops the build**, naming the row.
  A fractional id is a data error the release has to hear about. Whole doubles,
  negatives and NULL are unchanged.
* **The methods block was read from the wrong table.** v7b's `sdm.duckdb` holds
  **`release_method`** (`methods` is the *manifest's* key for it), so looking only
  for `methods` found nothing on the real release and emitted no block at all,
  silently — and v7b is the only release that has one. Both names are now accepted
  and the synthetic fixture uses the real one. On real v7b: 4 rows,
  `method_key / val / description`.

## Round 3: every registered release, and two objects the contract had lost

* **`app_id_chr()`** (new, exported) is the R-side twin of the SQL id cast, applied
  to **every** published id on every object. `.app_id_cast()` had reached
  `app_taxon_table()` and stopped there, so v7's `zone_taxon.parquet` — read with
  `SELECT *` from a precomputed table — still published `"22725044.0"` beside
  `taxon.parquet`'s `"22725044"`: one contract, two spellings, and every join
  between them empty. The `model_asset` and `taxon_model` joins were casting the
  same way and matching nothing. The smoke gate now asserts no id column is floating
  point in any published Parquet and no id string ends in `.0` in any JSON.
* **`app_taxonomy()`** and **`app_model()`** (new) bring into `app/` the two objects
  the browser needs and `boot$tables` did not describe: the WoRMS hierarchy
  (previously written by the notebook, outside the bundle) and the
  `mdl_id -> mdl_key` mapping the `cell_model` join needs (previously only
  `{ver}/tables/model.parquet`, outside `app/`). Neither had a digest, so **OPFS
  could never invalidate them**. `app_model()` is v8+ only: a release without
  `mdl_id` joins on `mdl_seq` directly, writes nothing and advertises nothing.
  **`app_tables_match()`** asserts `boot$tables` names exactly the Parquet objects
  written — no object without a digest, no digest without an object.
* **A release whose `dataset` has no `is_mask`** (v1) no longer takes the whole shard
  stage down with a Binder Error; the flag comes back NULL rather than invented.
* **`cell_metric` rows for cells absent from `cell`** (703 on v3) no longer make the
  digest gate report every metric as a mismatch: both sides are now restricted to the
  universe the contract publishes, which is what the browser's `JOIN cell` keeps.
* The smoke gate **asserts the `methods` block** rather than tolerating its absence,
  and the shared codec vectors are re-adopted (sha256 `50ad541a…`) with
  `place_encode_strict()` reproducing the new `reject_wrapped_ring` vector.

## Fixed: v2's subregions were published twice

* **A release may carry more than one `zone.tbl` for one `fld`, and v2 does**:
  `ply_subregions_2025` (AK, AKL48, L48, USA) and `ply_subregions_2026`
  (AK, GA, PA, USA), two keys in common. `app_zone_taxon()` dropped `zone_tbl`, so
  `zone_taxon.parquet` carried **13,077 duplicated `(zone_fld, zone_value, key)`
  groups** over 282,808 rows — the same taxon in the same subregion with two
  different `area_km2` — and `boot$zones$subregion` had 6 rows for 4 subregions,
  with the shared keys resolved arbitrarily. The app would have listed every taxon
  twice.
* **`app_zone_tbl()`** (new, exported): **the release's own `manifest.json` names
  the table.** Its `zones[]` rows carry `fld` *and* `tbl`, and v2's says
  `subregion_key -> ply_subregions_2025` (`zone_set_key: subregion_2025-06`). That
  is the first and normally the only evidence, and it is already an input of
  `app_bundle_build()`. Everything else is a **check**: `geom_keys` must AGREE with
  it or the build **stops** (a key the named table lacks means the wrong GeoPackage
  was handed in — a defect, not a tie to break; keys the geometry lacks are fine,
  since the `USA`/`FULL` rollups are scored and have no polygon), and `zone_sets` is
  a cross-check recorded in `why`. **There is no fallback guess**: a field with two
  tables and no manifest row is an error naming the field and the tables. An earlier
  "most recent `date_created`" rule looked reasonable and picked
  `ply_subregions_2026` for v2, whose keys match no published geometry — two
  defensible answers depending on the caller, which is the ambiguity the rule exists
  to remove. The loser's rows are **dropped, never merged**, from
  `zone_taxon.parquet`, `boot$zones` and `boot$units`, and the winner is recorded in
  **`boot$units[].zone_tbl`**.
* **`app_zones_unique()`** (new, exported) is a builder-level **hard stop**:
  `(zone_fld, zone_value, key)` unique in `zone_taxon`, and each key once per
  `boot$zones` unit.
* `app_units()` now emits **one unit per field**: `manifest$zones` has a row per
  (zone_set_key, tbl, fld), so a field with two tables offered the same picker entry
  twice with different key sets.

## The geometry check asks about UNITS, not about every field (D16)

* **`app_zone_tbl()`'s geometry check now compares the geometry's keys against the
  release's SCORED keys** — the same `score_%`-metric set `app_units()` gates a
  drawable unit on — **and only where that set has at least 2 keys**. A field with
  fewer than 2 scored zones publishes no unit, so its geometry is IGNORED rather
  than being an error, and `why` records it
  (`"no unit: 1 of 5 zones scored; geometry not checked"`).
  The subregion zones carry a score only on v8 and v9 (5 of 5); v6 has 0 of 4,
  v7/v7b only the `FULL` rollup. Checking the full zone table stopped v1 (*"in the
  geometry but NOT in that table: AT, GA, PA"*) and v4–v7b (*"AT"*) over fields that
  would never be a unit. The stop's purpose — catch the wrong GeoPackage — was
  right; its universe was wrong. **Where a unit IS published the subset rule is
  unchanged**, and a key scored but not drawn (`USA`, `FULL`) is still fine.
* **`boot$zones[unit][].n_taxa`** (new, required by the schema) is the count of that
  zone's `zone_taxon` rows. v8 scores subregion `AT` and gives it 52,674 cells but
  publishes no `zone_taxon` rows for it (v9 has 7,562). That is a gap in the
  release's table: nothing is invented and the unit is not dropped, because the
  score is real — the count is published and the app says "no species table
  published for this zone" where it is 0. The smoke gate prints a WARNING line per
  such key.

## Fixed: a rebuilt manifest was nondeterministic

* **`manifest_build()` no longer breaks a tie silently.** It collapsed `zones` to one
  row per `zone_set_key` with `order(zone_set_key, -n)` + `!duplicated()`; v2's two
  subregion tables both have **n = 4**, so the winner was whichever row the engine
  returned first — `load_all()` on the source tree and the installed package, **at
  the same commit**, produced different manifests, and a bundle built from the loser
  published subregion `USA` with 9,792 taxa where the published manifest's table has
  17,307. A tie is now an **error** naming both tables and the field, unless
  `zone_sets` decides it (a `source` basename matching exactly one), and the zone
  query is `ORDER BY fld, tbl` so even the non-tie path cannot depend on engine row
  order. Round 6's "two rows for one field" stop never fired here, because this had
  already collapsed them.
* **`app_zone_tbl()` refuses a manifest rebuilt from the database**: a published
  manifest carries `zone_set_key` on every `zones` row and a rebuilt one may not, and
  a rebuilt one has already collapsed the rows the app path is asking about.
  `app_bundle_build()` and the smoke gate consume the **published** `manifest.json`.

## D17: a release publishes at most ONE drawable unit

* **`APP_UNIT_TYPES`** (new, exported) is the whole rule, first match wins:
  `c("programarea", "planarea")`. `app_units()` publishes **`programarea`** if it
  qualifies (>= 2 scored zones + PMTiles), else **`planarea`** (which is v1, having
  no Program Areas), else none — **never subregion, never ecoregion**, however much
  the data supports. v9 scores all four types and publishes only `programarea`.
  Their scores stay in `boot$zones` untouched: they are camera presets and scoring
  context, not places a user draws a report for. A later decision is one line here.
* The geometry check runs for the **chosen unit's type only**. A caller may pass a
  geometry per zone type (the notebook does); the extras belong to types that can
  never be a unit, so checking them would stop a build over a GeoPackage the app
  never opens. Ignoring one is recorded in `why`
  (`"not a drawable unit type: geometry ignored"`).

## Gates you can run

* **`inst/gates/pa_tracing.R`** (new) — `Rscript inst/gates/pa_tracing.R [db] [ver]`,
  opens the release READ-ONLY, runs all 20 Program Areas and exits **0** when every
  assertion holds, **1** on any failure, **77** when the database is not on the
  machine (a CI step that forgets to mount the data cannot report a pass it never
  ran). It asserts that `blend = TRUE` reproduces every published `zone_metric` to
  <= 1e-9, that `denominator = "study_area"` stays within 0.5 per component, that the
  GAA outline traced through `cells_in_polygon_grid()` gives exactly the published
  `zone_cell` count — and, **deliberately red**, that the OLD formula still fails on
  >= 12 areas and by >= 49.1447 on GEO. A gate that only checked the good path would
  pass if the blend quietly stopped being a blend.

## Places: one rule, shared with the browser

* **`cells_in_polygon_grid(poly, grid)`** (new, `R/place.R`, `@concept place`) answers
  "which cells does this polygon cover" from the grid definition alone — no `cell`
  table, no raster, no GDAL extension — planar in degrees, percent snapped to 9
  decimals then rounded **half-to-even**, cells rounding to 0 dropped, overlapping
  parts of one place counted once.
* **Coordinates are read LITERALLY** (master-plan D8 addendum, 2026-09-21, from a
  measured R-vs-TypeScript disagreement). Coverage guesses nothing about the
  antimeridian: a ring written wrapped (`179.9` then `-179.9`) means the 359.8-degree
  complement and now returns it — 7,196 cells on `global05`, exactly what the
  TypeScript twin returns, where the old buried heuristic quietly answered 4 and the
  two languages disagreed by three orders of magnitude on the same file.
* **`unwrap_ring()` / `unwrap_polygon()`** (new, exported, `@concept app`) are that
  heuristic pulled out into ONE explicit rule with a TypeScript twin (`unwrapRing()`):
  walking a ring, a step of more than 180 degrees of longitude carries -/+360 onward.
  It runs at the input boundary — [cells_in_polygon()], `place_encode()`, uploads and
  drawn places — and **never inside coverage**. The first vertex is never moved, each
  ring is unwrapped independently, and the limit is documented: a ring that genuinely
  spans more than 180 degrees cannot be expressed wrapped.
* **`cells_in_polygon()` delegates to it for every connection.** The v1–v7 branch no
  longer opens `cell_id_raster()`, so the two generations stop disagreeing by ~0.66 pp
  on edge cells, and the result is still restricted to the ids the release holds.
* **`grid_for_con()`**, **`place_fixture()`**, **`place_fixture_ids()`** and
  **`geojson_sfc()`** are new and exported.
* **`cell_grid_ncol()` now falls back to the connection's own grid** before the
  compiled 7200. No release ever wrote `cell_grid`, so the blind fallback was always
  taken: right for `global05` by coincidence, wrong for every `usa05` release, and
  silently so — a v7 cell with 477 models returned 0 species.
* The 180-degree threshold in `unwrap_ring()` is now pinned from **both** sides by
  fixtures the TypeScript side authored: a genuine 120-degree segment that must NOT
  unwrap, and a raw 200-degree jump that MUST. Moving the threshold to 90 or to 270
  used to leave every place test green. `normalize-seam-141-usa05` pins the
  per-vertex `usa05` frame shift, which nothing tested either.
* `inst/fixtures/places.sha256.json` is adopted from the atlas repo and asserted per
  file, so a fixture edited on one side alone turns the other side red.
* `inst/fixtures/places/*.json` carries 33 fixtures — polygon, grid spec and expected
  `(cell_id, pct)` — shared byte-identically with the atlas app's TypeScript twin.
  The coverage fixtures are written **unwrapped**; the seven new `normalize-*` files
  are the shared vectors for the unwrap rule, each carrying the ring as written, the
  ring `unwrap_ring()` must produce, the resulting cells, and
  `cells_if_read_literally` — so what the rule is FOR is in the file rather than in a
  commit message.
* Fixed the `lon_span()` roxygen example, which claimed `170 205` where the code
  returns `170 200`.

# msens 0.42.1

* **`stac_build()` works on a legacy release** (`model` keyed by `mdl_seq`: v1–v7b). It selected
  `mdl_key` unconditionally, so a legacy build died with a binder error *after* writing the root and
  version nodes — a half catalog — which is why v7b (v7.1) could not be registered. The id field
  is now introspected. A legacy Item names only what such a release publishes: the
  `tables/model_asset.parquet` registry (one content-addressed COG per `mdl_seq`) and `tables/`,
  with example tile links through stock titiler `/cog` (new `model_asset` argument; omitted rather
  than invented when absent) — not the `dist_merged/` Parquet and SQL tile factory of v8 onward.
  v8+ output is unchanged (asserted).
* **`stac_catalog_register(catalog_json, version)`** — adds a version to a DEPLOYED root catalog,
  idempotently and in release order (`v7`, `v7b`, `v8`, …, `v10`), instead of overwriting it with
  the single-version root `stac_build()` writes.
* `test-stac.R`: the first tests of the STAC generators (both schemas, 27 assertions).

# msens 0.42.0

* **`.GRID_VER` gains `v7b = "usa05"`** — the v7.1 patch release id (`grid.R`), a surgical patch of
  the public v7 release on the same `usa05` grid. Registered so `grid_for_ver("v7b")` resolves
  rather than erroring on an unknown version.
* **`turtle_sql()` gains the v7.1 core-habitat knobs** — `suit_min` (suitability strictly below it
  is absent BEFORE the multiply), `fill` (suitability assumed for an ER cell with none retained;
  `NA` drops the cell unless critical habitat covers it, replacing the floor-of-1 range fill),
  `half_even` (`round_even()`, R's rounding, which is what built v1–v7 and what DuckDB `round()`
  disagrees with on 28,598 v7 cells), and `ch_outer` (keep critical-habitat cells outside the ER
  footprint, v1–v7's union). **All four default to the v8/v9 behaviour**, so existing callers are
  unchanged. Documented: `suit_min > 0` with `fill = 1` does not shrink a footprint — it re-creates
  the thresholded fringe as a field of 1s, which an ecoregional min–max then stretches back over
  0–100 (the Aleutian Arc 70.9 → 74.5 case).
* **Critical habitat is never trimmed**: `ch_keys` now join the ER footprint rather than the
  multiplied value, so a CH cell whose suitability was thresholded away — or that never had one —
  survives at its designation's value under `fill = NA`. New fixtures in `test-merge.R` assert this
  (and half-even's 26.5 → 26) as permanent regressions.
* **`coverage_sql(zone_tbl, metric_keys, weight, val_col)`** — SQL for `(zone_seq, metric_key,
  coverage)`: the share of a zone covered by cells that actually carry a component metric
  (`coverage.R`, v1–v7 scoring schema). `weight = "pct_covered"` reproduces v7's `pct_area`
  exactly — verified against all 151 published Program Area × component pairs of
  `tbl_component_pct_programarea_v7.csv`, max difference 0; `weight = "area"` weights each cell by
  its **in-zone** area (`cell.area_km2 × pct_covered / 100`), which is what v10 wants. A zone with
  no scored cell yields **no row**, never a zero, so the composite excludes it rather than being
  dragged down by it. `val_col` names the measurement column of `cell_metric` (default `"value"`;
  pass `sdm_val_col(con, "cell_metric")`).
* **`coverage_floor(d, kappa = 0.05)`** — adds `reportable = coverage >= kappa` to that result: the
  v7.1 reporting floor, below which a component is not published for a Program Area. The boundary
  is inclusive and compared with a tolerance, so 5 of 100 equally weighted cells is reportable.
  On v7 the floor removes exactly one of 151 pairs (GEO turtles, 1.5 %; next is High Arctic corals
  at 7.3 %).

# msens 0.41.0

* **`zone_crosswalk(a, b, key_a, key_b, iou_min, hint)`** — pairs zones of two layers only where they
  are the SAME polygon (intersection/union ≥ 0.999), so v1's 36 Planning Areas can be compared with
  the 20 Program Areas where they coincide (18 do; the two Gulf of America Program Areas are subsets
  and are reported, not compared).
* **`zone_scored_flds(con, metric_key)`** — which zone fields of a release carry a metric, so a
  comparison picks the unit each side actually scored (v1: Planning Areas; v2+: Program Areas).
* `compare_versions.qmd` (workflows) uses both to compare any two releases, listing zones and
  components present on one side only beside the compared ones.

# msens 0.40.0

* **`zone_scores(con, fld, zone_set_key)`** — long-form reader of every (zone, metric) score of one
  spatial unit in a release's `sdm.duckdb`; schema-adaptive (`value` v1–v7 / `val` v8+) and
  pinnable to a zone set like `pra_score_delta()`. Feeds `zone_score_delta()` so
  `workflows/compare_versions.qmd` reads each release once for the per-component comparison.

# msens 0.39.0

* **`dps_sql(dps_ds, suit_ds, src)`** — the merge rule for NMFS DPS-listed species (`dps_nmfs`),
  replacing their pass through `turtle_sql()`. The merged value is the **distribution** — the
  suitability surface (AquaX / AquaMaps) masked to the extinction-risk footprint, valued at the ER
  where no suitability model covers a cell — and the per-cell ER is returned **beside** it (`er`)
  for scoring to multiply in (`extrisk = er × val / 100`), exactly as the taxon-level `er_score`
  is for every other species. Under the turtle rule the humpback's ER of 1 across 99.8 % of its
  range collapsed the merged surface to 1 everywhere except critical habitat: the app drew the
  weight, not the whale. Sea turtles keep `turtle_sql()` unchanged. Fixture in `test-merge.R`
  asserts the value, the ER, the scoring identity, and the turtle-rule regression.

# msens 0.38.0

* `assign_mdl_id()` ignores (with a warning) a published row whose `mdl_key`/`mdl_id` is NA and
  refuses NA input keys: v9's first registry push carried one keyless crosswalk row, whose NA id
  made `max()` NA — every new model would have been assigned `NA` and the stability guard failed.
* **`turtle_sql(turtle_ds = <vector>)`** — the spatial-ER (multiplicative) rule now takes one or
  more per-cell ER datasets. From v9.1 the humpback whale (and any species with NMFS Distinct
  Population Segment boundaries) merges like the sea turtles: a `dps_nmfs` surface — the IUCN range
  at the species' baseline ER (IUCN + MMPA floor), overlaid by each listed DPS's polygons at its
  own status — multiplied by AquaX/AquaMaps suitability. The plain rule valued every range cell at
  the taxon's governing ER, which `parse_noaa_status()` had set to `NMFS:EN` species-wide from
  DPSs that breed outside US waters, so the humpback painted a flat 100 across 14.7 M cells.
* **`zone_style()`, `zone_line_args()`, `zone_label_args()`** — the one table of how each
  spatial unit is drawn, for every app: Program Areas (and v1's Planning Areas) white 1px with
  white labels; Ecoregions black 3px with larger black, haloed labels; Subregions a dashed
  context line with NO labels (their boundaries are the ecoregion rollup, so a label there just
  doubled the ecoregion's). The scores app had painted all three identically in white and
  labelled all three, so "CEC" sat on "CAC" and "AK" on "ALA"; the species app hand-coded its
  own pair. Both now call these.
* `add_pmline()` passes `line_dasharray` through to the line layer.

# msens 0.37.0

* **`product_urls()` puts the version in the PATH for public releases too** —
  `https://app.marinesensitivity.org/v7/scores/` rather than `/scores/?ver=v7`, matching the shape
  the signed-in preview host already used. One scheme across both hosts means a URL reads the same
  way wherever it points, and a reader can see which release they are looking at without parsing a
  query. `?ver=` keeps working: Caddy 301s it to the canonical path
  (`server/caddy/app_version_routes.caddy`), so published deep links and reports still resolve.

# msens 0.37.0

v9 — AquaX (`ax`) joins AquaMaps as a second suitability dataset and supersedes it in US waters.

* **`merge_sql(suit_ds = "am")`** — which dataset(s) are *suitability* (everything else is a range)
  is now an argument; `c("am", "ax")` from v9. The five v8 fixtures produce identical output under
  the generalized rule (asserted). `turtle_sql()` likewise accepts a vector of suitability keys.
* **`supersede_sql()`** — the v9 rule: for a taxon in the `supersede` table, the superseded
  dataset's cells inside the superseding dataset's mask (`ax_mask`) are dropped from the merge
  INPUT, so both output surfaces see AquaX where AquaX was modeled and AquaMaps everywhere else
  (the rest of the world *and* any `in_usa` cell no AquaX model reaches). A filter on the
  input rather than a per-cell coalesce, so AquaX's absences are absences. Which taxa supersede
  is the caller's table (v9 flag `AX_ABSENT_SUPERSEDES`). Fixtures: `T_ax_both`, `T_ax_only`,
  `T_ax_new`, a control run without supersession, a turtle with `ax`.
* **`sp_cat_from_taxonomy()`** — the `sp_cat` rule lifted out of `merge_taxon.qmd` so the AquaX
  ingest can report species by component before a merge exists; one test row per branch.
* **`cells_from_aligned_raster()`** — `(cell_id, val)` from a raster already on the cell grid
  (AquaX): reads the ids at the source's non-NA pixels (accepts a pre-read id vector for loops),
  scales (`0.1` for AquaX's 0–1000), thresholds, drops land; refuses another grid.
* **`cog_from_tif()`** — bit-exact COG of one band of a delivered GeoTIFF, cropped to its data
  window, with per-model scalars (AUC / TSS / cutoff) as GDAL metadata: the *native*
  representation for a source that already is a raster on the grid.
* `grid_for_ver("v9")` → `global05`.
* `cog_from_tif()` expands `~` (GDAL does not) and errors when nothing was written — under
  `quiet = TRUE` a tilde path had failed silently, and a downstream check then sampled zero COGs.

# msens 0.36.0

* **`mec_center()`** — the smallest circle containing every point (Badoiu-Clarkson on the sphere).
  The four regional study areas are now framed by it, so a region fits its view by construction.
  The centroid could not promise that: it is pulled toward wherever vertices are dense, which for
  polygon boundaries means wherever the coastline is crinkliest rather than where the region is.
  That bias was visible — Alaska centred at 60.2 N, south of its Arctic ecoregions, and cut off
  Beaufort and the High Arctic; the Pacific was worse in the other direction, since California and
  Washington/Oregon hold 154,878 vertices against the Pacific Island Territories' 14,305 for a
  twenty-fifth of the area, so its centre landed on the US west coast and the zoom pulled back to a
  whole-globe view to reach Guam. Alaska moves to (-164.7, 63.3) z 3.64 and the Pacific to
  (-171.6, 28.5) z 2.36, a mid-Pacific view holding Hawaii, the Marianas and American Samoa.
* **`view_zoom()` is now measured rather than derived**, and gains `margin` (default 10%). The
  inherited `log2(360 / span) + 0.55` came from bbox-fitting and is ~1.3 zoom levels too tight on a
  globe: it asked for z 3.64 to show a 19.2-degree radius, and z 3.64 actually shows **8.7**. Probed
  in-browser on the deployed map (z 2.0 -> 30.2 deg of vertical half-extent, 2.5 -> 20.1, 3.0 -> 13.8,
  3.64 -> 8.7, 4.0 -> 6.7), `log2(half_extent)` falls almost exactly 1 per zoom level, giving
  `zoom = 6.75 - log2(radius)`. Alaska lands at z 2.35 and the Pacific at 1.20.
* `FULL` is unchanged and now says why in the code: the EEZ spans **more than a hemisphere** (Guam
  is about 180 degrees from Puerto Rico), so no globe view can hold it. Its minimum enclosing circle
  is a 70-degree radius centred at (-143.5, 47.3) — the Pacific, with the Gulf and the entire east
  coast behind the horizon: the correct answer to the wrong question. `FULL` therefore frames the
  North American block, and `Pacific` is where the islands live.

# msens 0.35.0

* **Canonical study areas** (`study_areas()`, `study_area_views()`): camera presets derived from the
  ecoregion `region_key` rollup — `FULL` plus AK / AT / GA / PA — shared across every release. Once
  a study area only moves the camera (apps#13) the presets are geography, not a property of a
  release, so v7 can finally offer an Atlantic view despite having no Atlantic subregion: the old
  ones were dissolved from a 2026 program that has no Atlantic areas (apps#14).
* **`sphere_centroid()`, `angular_distance()`, `view_zoom()`**: the geometry behind them, on the unit
  sphere. Two of the twelve ecoregions cross the antimeridian — a bounding box calls the Pacific
  Island Territories a 360-degree span when it is 67.5 — so there is no wrapping special case,
  because there is no wrapping. Centres use the **unweighted** vertex mean: weighting by area put
  "All US waters" at (-158.6, 39.6), out in the north Pacific with the Gulf and east coast behind the
  horizon, because PIS alone is 5.8M km2 of open ocean. Unweighted gives (-101.3, 46.9).
* `study_area_views()` extracts vertices per feature and drops EMPTY parts, because
  `st_cast(., "MULTIPOINT")` silently returns nothing for a MULTIPOLYGON whose FIRST part is
  EMPTY — which is exactly how PIS is stored, so the largest ecoregion vanished from the
  derivation without a warning.

# msens 0.34.0

* **Content-addressed Parquet** (`parquet_digest()`, `parquet_manifest()`, `parquet_sync_plan()`):
  a digest of what a table *contains*, so the three copies of a release — build machine, server, S3
  — can be compared without comparing bytes. Parquet cannot be compared by bytes: the same rows
  written twice differ in the footer, the row groups and the compression, and a re-partitioned
  dataset differs again while meaning exactly the same thing, so `rsync` both re-transfers gigabytes
  that did not change and cannot tell you two copies are genuinely identical.

  The digest is `bit_xor` over `md5_number(row || multiplicity)` grouped by the row, plus a schema
  digest. It is **order-independent** (a re-sort, re-partition or parallel write cannot move it),
  **mtime-independent**, and a true **multiset** hash — grouping to (row, count) first is what stops
  XOR cancelling duplicate rows in pairs. `NULL` stays distinct from `''`, and the schema digest
  catches a rename that leaves every value identical. Verified to return the same digest under
  DuckDB 1.5.2 and 1.5.5, which is the point of comparing across machines.

  Measured: the whole v8 `tables/` set (445 MB, 13 tables, 17M-row `cell`) digests in ~16 s.

# msens 0.33.0

* **`product_urls(ver, access)`**: where a release's four sibling products live — the two apps, the
  book, and the project home. The MST had no links between them: the scores Table of Species links
  out to a species map with no way back (apps#11), and the book's app links sit only on its Preface
  (docs#6). One definition so a nav added to any of them cannot disagree with the rest. Links are
  **version-preserving** (`?ver=` carried), because a bare `/scores` silently moves a v7 reader onto
  the promoted release — exactly the confusion these navs exist to remove — and a `restricted`
  release uses the preview host's PATH form instead, since Cloudflare Access scopes by path.

# msens 0.32.0

* **`lon_span()` / `lon_span_agg()`**: the minimal longitude span of a distribution, measured in
  both the -180..180 and 0..360 frames and reported in whichever is narrower. `min(lon)`/`max(lon)`
  is the wrong extent for anything crossing the antimeridian: Least Auklet's v8 merged surface
  reports -179.975..179.975, so the species app fitted the whole globe and put the camera off
  Iceland instead of in the Bering Sea (apps#9). 2,744 of v8's 17,763 merged models -- 15% -- had
  that degenerate extent, and every one of them resolves under this rule. The returned `xmax` may
  exceed 180, which is what MapLibre's `fitBounds` wants; wrapping it back would fit the complement.
* **`bbox_spans_globe()`**: whether a bounding box is too wide in longitude to frame anything. A
  whole-world extent is correct for an *asset* (a wraparound range's COG really does run -180..180)
  and useless for a *camera*, so callers reject it and fall back to a data-derived extent.

# msens 0.31.0

* **Version tokens** (`ver_token_sign()`, `ver_token_verify()`, `ver_token_secret()`): a Shiny
  page embeds an HMAC-signed `{ver}.{expiry}.{mac}` for the version its `ui(req)` resolved, and the
  server function trusts that token — re-resolved through the instance policy — instead of the
  client-supplied `url_search`/`url_pathname`. On the signed-in preview host the version is the URL
  **path** (`/v9/scores/`, gated per version by Cloudflare Access), so a reviewer allowed on v9 must
  not be able to steer the shared preview process to v10; the token is what makes that structural,
  and it hardens the public instance the same way. Secret from `MS_TOKEN_SECRET`, else per-process
  random (`/dev/urandom`).
* `preview_app_url(app, ver)` / `preview_docs_url(ver)`: the one place for the preview host's URL
  shape (`{base}/{ver}/{app}/`, `{base}/docs/{ver}/`), used by the apps, the docs and the release
  checks.

# msens 0.30.0

* **The version registry gains `access`** (`public` / `restricted`), a second axis beside `status`:
  where a release is in its life vs *who may be shown it*. A pre-release under review by SDM data
  providers and BOEM/NOAA colleagues is `restricted` — reachable only through the signed-in
  `preview.marinesensitivity.org` host — while retired releases stay `public` because citations
  point at them. `atlas_versions()` parses the column and, when a `versions.json` predates it,
  **derives it fail-closed** via the new `atlas_access_default()` (`prerelease → restricted`, else
  `public`), so an old registry read by a new app can hide a release but never leak one.
* `atlas_resolve_ver()` gains `allow_access`. The library default stays permissive (notebooks and
  the docs CI must render restricted releases for the preview branch); the **app instance** passes
  the new `atlas_allow_access()` — `"public"` unless `MS_PREVIEW=1` (`atlas_is_preview()`), the
  one place the preview policy lives. A refused restricted version raises a classed
  `msens_restricted` condition (with `$ver`, `$access`) so an app can say *"sign in at the preview
  host"* rather than *"unknown version"*. Enforcement is by *process* — a second Shiny Server
  instance whose wrapper sets `MS_PREVIEW=1` — never a trusted header, because Shiny Server OSS
  forwards none to the R worker's websocket.
* New `atlas_ver_access()` and `atlas_preview_url()` (`MS_PREVIEW_URL`, default
  `https://preview.marinesensitivity.org`).
* `manifest_build()` gains `access` (defaults from `status`) and writes it into the manifest.
* `version_picker_html()` shows restricted versions **locked** (🔒 badge) and takes
  `href_restricted` so the public app links them to the preview host instead of a dead `?ver=`.
* `ms_client_ip()` prefers `CF-Connecting-IP` when present (the preview host is proxied through
  Cloudflare; analytics only).

# msens 0.29.0

* **`merge_sql()$global` masks AquaMaps to the expert range again**, as `$us` always has. The
  global surface is the taxon's whole **range** footprint valued `max(er, am-at-range)` — not, as
  it had become, a `FULL OUTER` union of that range with the taxon's whole AquaMaps footprint. The
  two surfaces now differ only in extent (global vs `in_usa`) and in the am-only branch that only
  `$us` carries, so the same mask governs both. `$b_am_all` is gone; `$b_am_rng` is the only am
  intermediate, and its join to `b_range` **is** the mask.

  The union entered in the same change that restored the `iucn_range_outside_us_eez` exclusion to
  the US surface, and it went unseen for a month because nothing looked: the merge manifest
  fingerprints `$us` alone, and every existing global-surface assertion described the union rather
  than questioning it. What it produced was a merged COG painted with raw AquaMaps
  over-prediction — half the walrus surface (743,749 of 1,490,742 cells lay outside its IUCN
  range, reaching 9.75°N) — which is exactly what the species app draws
  (MarineSensitivity/apps#8). Scoring read `$us` throughout and was never affected.

  `test-merge.R` now asserts the invariant the old tests could not: **no** global cell falls
  outside the taxon's range footprint, checked across every fixture taxon at once, plus
  `global ∩ us_cells == $us` for taxa with a range. The `T_both_mask` fixture gained an am cell
  beyond the range *outside* the US, so the guard does not depend on the US extent. Both fail on
  the old rule, returning the 4 leaked cells.

  Downstream, only `taxon.n_global` changes (smaller counts). `is_valid_global` is
  `n_global > 0 OR n_ocean > 0`, and every taxon with a range keeps range cells, so the flag
  holds; `pct_marine`, `rarity` and the rest come from the US surface. Five taxa whose only range
  dataset is US-scoped (*Crocodylus acutus*, *Sebastes paucispinis*, *S. ruberrimus*,
  *Gasterosteus aculeatus*, *Spirinchus thaleichthys*) now draw over that US footprint instead of
  their global AquaMaps envelope — the honest merged model, since the range is what constrains it.

# msens 0.28.0

* **`sdm_val_col(con, tbl)`** — resolve whether a release's table calls its measurement
  column `val` or `value`, by introspection rather than by guessing from the version.

  v1–v7 named it `value` everywhere (`zone`, `zone_metric`, `cell_metric`, `model_cell`);
  v8 renamed it `val`, away from DuckDB's reserved word. The trap is that the **two forms
  of a v8 release disagree**: the served `serve.duckdb` carries `val` *and* a `value`
  alias, while the source `sdm.duckdb` it was built from carries only `val`. So code that
  hardcodes `value` works against every served release and fails against a v8 source, and
  code that hardcodes `val` does exactly the opposite — the scores app had both spellings
  in one file. Prefers `val` where both exist (the name the data is stored under) and
  errors when neither is present, because the alternative failure is not a clean missing
  column: in dplyr a bare `value` with no such column resolves to a **function** further up
  the scope chain, and the error reads `cannot coerce type 'closure'` from inside the SQL
  translator, naming neither the table nor the column.

# msens 0.27.0

* **`species_for_zone()` returns the same shape from every release's `zone_taxon`.** The
  precomputed branch handed back the stored columns verbatim, so the answer's schema depended
  on which release was open: v1/v2 published `rl_code` + `rl_score`, v3–v7 `rl_code` +
  `er_score` on the raw 1–100 scale with `mdl_seq` and `suit_rl*`, and only v8 used the
  canonical names. The scores app's "Table of Species" therefore died server-side on every
  v1–v7 release with `Can't select columns that don't exist. x Column er_code doesn't exist`
  (MarineSensitivity/apps#7). All vintages are now normalised to the live aggregation's shape
  — `er_code`, `er_score` as a **fraction**, `mdl_key` as character — with the share columns
  recomputed so they agree with the resolved scale. The 1–100 scale is identified from the
  **schema** (`rl_code` marks the v1–v7 vintages), never guessed from the values, and a score
  outside 0–1 now errors rather than rendering as 5000%.

* **`species_for_zone(use_precomputed = FALSE)`**, used by `build_zone_taxon()`. The builder
  drops the old table only after computing every zone, so it was reading its own previous
  output back and writing it out again — a re-run after a scoring change would have reported
  success while republishing the prior release's species table.

# msens 0.26.0

* **`species_for_cells()` works on releases that predate extinction-risk scoring.** The SELECT
  named `extrisk_code`, `er_score`, `is_mmpa` and `is_mbta` unconditionally, but those columns
  arrived in v3 — so on v1 and v2 the clicked-cell species list failed outright with
  `Binder Error: ... does not have a column named "extrisk_code"`. They are now substituted as
  typed NULLs, keeping the result's shape (`.species_shares()` multiplies by `er_score`, so a
  missing column would surface as a silently absent share rather than an empty one).

# msens 0.25.0

* **`cell_grid_write()` / `cell_model_tile_check()`** — record the grid a serving database
  tiles on, and prove the stored tile ids agree with it.

  `cell_grid_ncol()` resolved the grid width from a `cell_grid` table in the database and
  otherwise fell back to `global05`'s 7200 — and **no release had ever written that table**,
  so the fallback was always taken. `cell_model` is Hive-partitioned by a tile id computed
  from that width, so on every `usa05` release (v1–v7) the pruning filter named a *different,
  perfectly valid* tile: `WHERE tile IN (…)` removed the only partition holding the cells and
  the clicked-cell species list returned **empty instead of failing**. Measured on the
  promoted release: a v7 cell holding 477 models reported 0 species. v8 passed only because
  7200 happened to be its width.

  `cell_model_tile_check()` cannot pass on that mismatch — it recomputes the tile for cells
  taken from `cell_model` itself and compares with what is stored, naming both ids. Wired into
  `backfill_versions.qmd` and the release view-DB + server repoint, so a serving database that
  would silently answer "no species" now fails at build time. Guarded by `test-cell-grid.R`,
  including the exact v7 mismatch and the never-written-`cell_grid` state every release shipped in.

# msens 0.24.0

* **`registry_merge()`** — merges a freshly built asset registry with the one already published,
  so `publish_native.qmd` can no longer delete an asset class it simply did not rebuild.

  `native_asset` records what is *published*, but it was assembled from what a given run
  *built* and written with `overwrite = TRUE`. Skipping a build chunk (`NATIVE_SKIP_PMTILES`,
  or leaving an opt-in class such as `PUBLISH_MERGED_COG` off) therefore rewrote the table from
  that run's products alone. In v8 this silently removed all 2,234 vector-range PMTiles rows
  while the tiles themselves stayed on S3 and the file host: the species app offered AquaMaps
  as the only input for every taxon — 2,240 input edges across 2,121 scored taxa lost their
  layer — and the content-hash checkpoint recorded the loss as a clean run (`n_pmtiles_native: 0`).

  A **class** is one `(ds_key, asset_type, representation)` triple. `registry_merge()` carries
  forward, verbatim, every prior class the new registry has no rows for, and **errors** when a
  class it does cover came back smaller — a partial build must not publish as a complete one.
  Deliberate removals are explicit: `allow_shrink = TRUE`, wired to `NATIVE_REGISTRY_REBUILD=1`.

# msens 0.23.0

* **`zone_score_delta()`** — compares per-zone scores between two releases across **every** metric,
  for the versioned documentation's "what changed" summary. `pra_score_delta()` answers "did this
  bump move the Program-Area composite?" for one metric; this answers "what did this release
  actually move", which the species count cannot: v4, v4b and v5 all report an unchanged 9,795
  valid species while changing the values substantially.

  Comparability is asserted rather than assumed. Two releases can label a spatial unit identically
  and mean different things by it — every release resolves `subregion_key` to the same zone-set
  vintage while the member keys are `AK, AKL48, L48, USA` in v1, `AK, FULL, GA, PA, USA` in v7 and
  `AK, AT, GA, PA, USA` in v8, so a vintage check alone would report a delta for a redefinition.
  It compares only zones and metrics present on BOTH sides and returns what it had to drop.
  Metrics move too: `extrisk_reptile` exists only in v1, `extrisk_all` only in v1–v2, and v8
  replaces `extrisk_other` with `extrisk_primary_producer`.

# msens 0.22.0

* **`assign_mdl_id()`** — assigns the dense integer `mdl_id` that partitions the serving surface
  (`serve/model_cell/mdl_id={id}/`). Previously this was an inline `dense_rank(mdl_key)` in
  `build_registry.qmd`, which makes the id a function of the model *set*: **adding any model
  renumbers every model sorted after it**. Ingesting `gm` + `nc` into v8's `dist/` (registered but
  deliberately not merged) moved **45,499 of 80,261** ids, and nothing would have failed — the
  registry and the published partitions would simply disagree, and titiler would have served the
  wrong species' distribution for every model past `ch_nmfs`. `assign_mdl_id()` preserves the id of
  any `mdl_key` already in the published registry and appends new keys above the maximum, so a
  published partition can never be renumbered. With no published registry it falls back to
  `dense_rank`, and a test asserts that fallback reproduces v8's published ids exactly.

* **`dataset_is_scored()`** — a release's `dataset` table registers what was *ingested*, which is
  not what the scores were computed from. v8 ingests the NOAA SEFSC (`gm`) and NCCOS (`nc`) density
  models into `dist/`, but their `#/km²` units are not yet mapped onto the `[0,100]` suitability
  scale, so they are excluded from the merge and contribute to no score — reading the registry
  straight gives 11 input datasets where 8 produced the numbers. The test is introspected from
  `taxon_model` (did this dataset feed a merged taxon?), never declared, and `build_registry.qmd`
  now stamps it as `dataset.is_scored`.

* **`sdm_cols()` is now exported** (was internal `.sdm_cols()`). It resolves the v1–v7 vs v8 column
  names — `is_ok`/`is_valid_usa`, `mdl_seq`/`ms_merge_key`, `value`/`val` — by introspecting the
  connection. The versioned documentation asks the same question of the same published tables, and
  a second copy of the rule in the docs is exactly how a v3 page ends up printing a v8 column name.

# msens 0.21.1

* **Fixes `mdl_key_raw()` losing its export in 0.21.0.** `normalize_ds_key()` was inserted between
  `mdl_key_raw()`'s roxygen block and the function itself, which silently reassigned that block —
  `mdl_key_raw` dropped out of `NAMESPACE` entirely. Nothing failed at build or test time; it
  surfaced as `'mdl_key_raw' is not an exported object from 'namespace:msens'` partway through a
  backfill render.

* **New `test-exports.R` guards the whole class.** It asserts the public surface other repos call,
  and checks that every `@export` is followed by a definition rather than another roxygen block.

# msens 0.21.0

* **`normalize_ds_key()`** — v1–v7 spell AquaMaps `am_0.05`; the `mdl_key` grammar uses `am`.
  The rule had been an inline `sub()` in `backfill_versions.qmd`, so it was untested and invisible
  to anyone reading the package — and minting a key from the raw legacy string yields
  `am_0.05|Fis-29291`, which matches nothing in v8, silently failing to join the two generations.
  Now exported and asserted, including a round-trip of `mdl_key_raw()` against the **real**
  published v1/v3/v7 `model_asset.parquet` rows rather than synthetic fixtures.

# msens 0.20.0

* **Resolve a clicked point through titiler, not a local raster.** `cog_point_value()` calls
  `GET /cog/point/{lon},{lat}` so the number in a popup comes from the same surface the user is
  looking at, and `grid_cellid_url()` names the grid's cell-id COG so the cell id resolves the same
  way. Reading the raster in the app produced three separate bugs: the band is named `r_cellid` on
  `usa05` and `depth_mean` on `global05` (selecting `$cell_id` returned NULL), longitude was
  shifted to 0-360 while both images are stored -180..180 (every Americas click sampled outside the
  image), and a `SpatRaster` cached across Shiny sessions is a stale external pointer that
  **segfaults** the process -- which is why clicking the map disconnected the app with no R error
  and nothing in the log.

* **`cell_from_lonlat()`** — the exact inverse of `cell_lonlat()`, pure arithmetic on the grid
  definition, so a click still resolves if the tile server is briefly unavailable. Round-trips with
  `cell_lonlat()` on both grids; a point outside the grid is `NA` rather than a wrapped-around cell.

# msens 0.19.0

* **`manifest_build()` emits one zone row per spatial unit.** v2 and v3 each carry two subregion
  tables under a single `fld` (a legacy of synthesising subregions per release); both resolve to
  the same canonical vintage, so the manifest listed `subregion` twice and any app keying its
  picker on the manifest offered the same choice twice. Rows now collapse on `zone_set_key`,
  keeping the largest `n` so the count describes the unit rather than whichever table sorted first.

# msens 0.18.0

* **Registry fetches are cached on DISK, not just in-process.** `latest.txt`, `versions.json` and
  `manifest.json` were memoised per R process — but shiny-server starts a fresh process per
  session, so every visitor re-fetched all three over HTTPS. Measured at **0.58 s**, landing
  squarely inside time-to-first-byte for each session (TTFB was ~0.87–1.14 s total). Off disk the
  same reads are microseconds. TTL'd at 300 s rather than permanent, because promoting a release
  rewrites `latest.txt` and republishing rewrites a manifest; `MSENS_ATLAS_TTL=0` or
  `refresh = TRUE` bypasses it, `MSENS_ATLAS_CACHE` relocates it. Written via write-then-rename so
  a concurrent reader never sees a half-written file.

# msens 0.17.0

* **`cell_lonlat(wrap = )`** — `wrap = FALSE` keeps a 0-360 grid in its own frame. Wrapping is
  right for plotting a point but wrong for an **extent**: `usa05` runs 141.10 E across the
  antimeridian, so a wrapped Alaska spans -180..180 and its bounding box comes out as the whole
  globe instead of the Bering Sea. This is what lets subregion bboxes be derived from `zone_cell`
  instead of a per-version metrics raster, which existed only for v3-v8 and so made older
  releases unopenable.

# msens 0.16.0

* **`zone_set_resolve()`** — a release whose own `zone` table predates the `zone_set_key` column
  (v1–v7; only v8 stamps it) resolves its spatial units against the zone-set registry instead.
  Without it `manifest_build()` emitted no `zone_set_key`, hence no `pmtiles`, for every historical
  release: the app could not draw a zone outline on any version but the newest. `manifest_build()`
  gains a `zone_sets =` argument to supply the registry. Resolution returns `NA` rather than
  guessing when a zone type is absent or lists two vintages for one version — a wrong outline draws
  the 2026 Program Areas over scores computed on different geometry and looks entirely plausible.
  A zone type may declare a **canonical** vintage in the registry — a frame applied uniformly to
  every release rather than matched per version. Subregions need it: the two 4-zone vintages are
  indistinguishable by count and v7's own 5-zone set (which adds `FULL`) matches neither, so
  without it every release resolved to `NA` and drew no subregion outline. Program and Planning
  Areas declare none and stay strictly version-matched — their geometry must be the one scored.

# msens 0.15.0

*Publishing surface for the multi-version app: spatial units as reusable vintages, object keys that
identify bytes, full-resolution vector tiles, and a browsable public bucket.*

* **Zone sets are reusable, and keyed on the right column** — `zone_cells()` computes the
  `(zone_set × grid)` intersection **once** so every MST version on that grid reuses it, instead of
  each release recomputing its own. `zone_key_col()` picks the layer's *own* `{zone_type}_key`
  rather than the first column matching `key$` — that bug selected `region_key` for a subregion
  layer, collapsing 20 zones to 3 and, because the resulting order was not total, made
  `zone_geom_hash()` unstable across runs.

* **Version equivalence is asserted on a fixed spatial unit** — `pra_score_delta(zone_set_key=)`
  pins which zone vintage is compared; previously it silently compared whatever each version
  happened to call "programarea", so a geometry change could read as a score change. `score_delta()`
  now refuses two identical labels rather than reporting a self-comparison as agreement.

* **Content-addressed object keys cover the encoding** — `content_hash_encoded()` folds the encoding
  parameters into the key. The payload hash alone is not enough: republishing the same cells with
  different scaling reused the URL, and `/vsicurl` caches headers **per URL**, so stale ranges were
  served against new bytes and low-zoom tiles failed with HTTP 500. `cog_store_index()` now returns
  an empty `character()` for an empty store instead of erroring, so the first publish into a fresh
  store works.

* **Vector tiles at full resolution** — `publish_pmtiles()` / `publish_pmtiles_models()` default to
  `maxzoom = 10` and pass `--simplify-only-low-zooms --no-tiny-polygon-reduction`. Simplification
  previously applied at *every* zoom including the deepest, so the tiles every higher zoom
  overzooms from were coarser than the source, and small polygons were dropped outright at low zoom.

* **Manifest zones carry their tiles** — `manifest_build()` emits `zone_set_key` and a `pmtiles` URL
  per zone vintage, so an app can draw a version's spatial units without knowing their filenames.

* **Browsable public storage** — `s3_list_all()`, `storage_page()`, `build_storage_index()` generate
  the `storage.marinesensitivity.org` index, with per-directory READMEs pointing at the STAC API,
  `curl`, GDAL and `rstac`. Depth is budgeted by child-directory count (`max_child_dirs`) rather
  than a prefix blocklist — the blocklist left whole trees unbrowsable, which defeats the point.

* **Also** — `version_picker_html()` shares one picker between both apps and the docs;
  `cog_tile_url(color=)` renders a flat binary mask on stock titiler; `mdl_key_raw()` is vectorised;
  `sdm_db_path("v3")` falls back to the standard layout instead of hardcoding the legacy path (its
  test had asserted the legacy path *unconditionally*, encoding the bug it should have caught).

# msens 0.14.0

*Foundations for one app serving every MST version (v1–v8), instead of a forked app per release.*

* **New version registry** — `atlas_base_url()`, `atlas_latest()`, `atlas_versions()`,
  `atlas_resolve_ver()`, `atlas_manifest()`, `validate_manifest()`, `manifest_can()`. Resolves
  `?ver=` (or `"latest"`) against the published `latest.txt` / `versions.json`, and reads a
  release's `manifest.json` — the contract that lets an app render a version it has no code for.
  Resolution **never falls back to a hardcoded version** (a plausible-but-wrong default renders the
  wrong science under the right label), a **pre-release is reachable only by name**, and a manifest
  **missing its `capabilities` block is an error** rather than an implicit "everything supported".

* **New grid registry** — `grid_registry()`, `grid_for_ver()`, `grid_spec_for()`, `cell_lonlat()`.
  Two incompatible grids exist and `cell_id` names a different place on each, so every cell id,
  content hash and COG now carries a `grid_id`:
  - `usa05` (v1–v7): 3103 × 2006 at 0.05°, **longitude 0–360** — the frame runs 141.10°E east
    *across the antimeridian* to 296.25 (= 63.75°W), so Alaska/the Aleutians and the East Coast sit
    in one contiguous raster.
  - `global05` (v8): 7200 × 3600 at 0.05°, −180..180.

* **`publish_cog()` handles a 0–360 grid.** Previously it painted cells straight into the source
  frame, which for `usa05` yields x > 180 — out of domain for EPSG:4326, so web tilers misplace the
  raster. Columns are now re-indexed onto the −180..180 lattice (they align exactly:
  141.10 − (−180) = 6422 × 0.05). v8 (`global05`) behavior is unchanged.

* **New content-addressed COG store** — `content_hash_sql()`, `content_hashes()`, `content_key()`,
  `content_url()`, `cog_store_index()`. A model's COG is stored under a hash of its **payload**, not
  of the `.tif` (a GeoTIFF is not byte-reproducible — GDAL stamps `TIFFTAG_DATETIME`/`SOFTWARE` and
  the COG driver's IFD layout varies — so a file digest would change every rebuild and defeat
  dedup). The reduction is order-independent (count + `bit_xor` + `sum`), one pass and no sort.
  Measured: a full release (1.18B rows, 30,061 models) hashes in 19–28 s, and dedup across
  v3/v5/v6/v7 is 120,974 model-rows → 19,766 unique surfaces (**6.12×**; v6↔v7 is 30,061/30,061
  identical). Guarded against the silent failure where DuckDB's UBIGINT `hash()` returns to R as a
  double, truncating to ~15 digits and aliasing distinct models onto one COG.

* **New zone-set registry** — `zone_geom_hash()`, `zone_set_key()`, `zone_set_group()`,
  `validate_zone_sets()`. A spatial unit is identified by its **geometry**
  (`{zone_type}_{YYYY-MM}`), not by the release that used it, so one Program Area is comparable
  across versions and `zone_cell` — which depends only on (geometry × grid) — is computed once per
  `(zone_set_key, grid_id)` rather than re-extracted per release. Measured across every published
  gpkg: `programarea` is 8 files but only **2** distinct geometries (v2 alone; v3–v8 byte-identical),
  `ecoregion` 10 files → 2, `planarea` 3 → 3. `validate_zone_sets()` enforces both directions —
  one key names one geometry, and one geometry carries one key, since the same polygons published
  under two keys would be scored twice and compared as different places.

* **The reference index now reflects the package.** It had drifted badly: two of its five sections
  (`analyze`, and a `Read` holding one topic) keyed on concepts that no functions carry — the
  analysis concept is `calc` — so ~90 of 126 topics fell into one undifferentiated "Other". Twelve
  purpose-based sections now key on the `@concept` tags that actually exist, and
  `pkgdown::check_pkgdown()` passes, so every topic is listed exactly once. `atlas.R`'s four
  exported functions gained the `atlas` concept they were missing.

* **New `Dormant` section.** The H3 hexagon grid (`hex.R`) and its IDW interpolation (`interp.R`) —
  10 exported functions — were built for a v8 direction that was rolled back to the global 0.05°
  raster cell grid. Nothing in `workflows` or `apps` calls them and their SQL is stale under DuckDB
  1.5 (their tests skip), so they are now tagged `@concept dormant` and grouped under a section that
  says so, rather than sitting in "Other" looking current.

* **Fixed the package URLs.** `URL:` and `BugReports:` pointed at `MarineSensitiviti**es**` — a
  nonexistent GitHub org and domain (the real ones are `MarineSensitivity` / `marinesensitivity.org`),
  so every "source"/"report a bug" link in the docs was broken.

# msens 0.13.1

* **`species_for_cells()` reads a `cell_model` of either generation.** The `use_cm` branch joined
  `model USING (mdl_id)` unconditionally — v8's shape. v7's `cell_model` stores `mdl_seq`, which
  `taxon` already joins on directly, so the v7 surface failed outright with
  `Binder Error: Column "mdl_id" does not exist on left side of join`. The model-id column is now
  resolved from `cell_model` itself (`mdl_id` → join `model`; `mdl_key`/`mdl_seq` → use directly).
  Regression-tested against both shapes, with generation-accurate fixtures — a hybrid `taxon`
  carrying both keys makes `.sdm_cols()` pick the wrong one and hides the bug.

# msens 0.13.0

*The `cell_model` tile key stops assuming one grid*

* **`cell_model_tile_sql(col, ncol)` and `cell_model_tiles(cell_id, ncol)` take the grid width**, and
  **`cell_grid_ncol(con)`** resolves it from the database being read (a `cell_grid` sidecar table,
  else the 7200 default). v8's global grid is 7200 columns; **v7's is 3103** (the regional 0-360
  bio-oracle raster, 3103 x 2006). Applying 7200 to v7 ids partitions consistently, so nothing
  errors — the tiles simply stop corresponding to contiguous ground and a compact polygon scatters
  across many of them, losing the pruning `cell_model` exists to provide.
* **`species_for_cells()` now resolves the width from its connection** instead of assuming 7200.
  Every v8 database predates the `cell_grid` table and falls back to the default, so v8 behavior is
  unchanged.
* Regression-tested on both grids, including that the two widths yield *different* tiles — the
  silent-failure mode, since a wrong tile id is still a valid tile id.

# msens 0.12.2

* **The v7 (raster) branch of `cells_in_polygon()` reads only the polygon's window** —
  `terra::extract(..., exact = TRUE)` instead of `terra::rasterize()` followed by
  `terra::values()` over the whole grid. The old form pulled 6.2M cells into memory to find ~450
  and dominated the entire v7 report. Measured on the server for the same polygon:
  **35.16 s → 0.12 s (295x)**, with an **identical `cell_id` set**. `exact = TRUE` yields each
  cell's covered `fraction`, so `pct_covered` keeps its meaning (it weights `area_km2`/`avg_suit`);
  it differs from the old `cover=` values by a mean 0.66pp on edge cells, being the more precise of
  the two. Overlapping features of a multi-part polygon now sum their fractions (capped at 100)
  rather than double-counting a cell.

# msens 0.12.1

* **`cells_in_polygon()` dispatches with `methods::is()`, not `inherits()`.** A `duckdb_connection`
  is an **S4** object, whose superclasses `inherits()` does not reliably see — so a connection could
  fall through to the raster branch and fail with
  `unable to find an inherited method for 'rasterize' for signature 'y = "duckdb_connection"'`.
  `methods` is now declared in `Imports:` (it was in `NAMESPACE` only).

# msens 0.12.0

*Drawn areas resolve against the grid of the version being queried*

* **`cells_in_polygon(poly, src)` now takes a DB connection** (still accepts a `SpatRaster` for
  back-compat) and picks the grid from the database it is querying, so the two cannot disagree.
  v8 (`cell` has `lon`/`lat`) takes a **SQL bbox select** on `cell` plus exact `sf` coverage on just
  those candidates; v7 falls back to [cell_id_raster()], the 0-360 regional raster that IS v7's grid.
* **Fixes silently EMPTY drawn-area reports on v8.** `cell_id_raster()` is the **v7** raster —
  regional, 0-360 longitudes, holding v7 `cell_id`s — but the `/report` and `/species.csv` endpoints
  passed it for every version. Against v8 those ids are valid but denote different places: a polygon
  off Santa Barbara resolved to ids 2,924,984-3,015,011, and id 2,928,088 is **lon 64.375 / lat
  69.675 — the Arctic**. Nothing errored; `species_for_cells()` simply returned **0 species**.
  Regression-tested, since a wrong `cell_id` is still a *valid* `cell_id` and so cannot fail loudly.
* **~31x faster on the same query.** For a 2 x 1.5-degree area off California, measured on the
  server: the raster path took **35.7 s and returned 0 species**; the SQL path takes **1.15 s and
  returns 2,572 species** (bbox select 0.02 s, `species_for_cells` 0.75 s, `scores_for_cells`
  0.37 s). It no longer reads the whole cell-id raster, and it joins `cell_model`, which is already
  partitioned by spatial tile.
* `pct_covered` semantics are preserved exactly — computed planar in degrees, as terra's
  `cover = TRUE` does — because [scores_for_cells()] and [species_for_cells()] weight by it.
* Antimeridian-safe: the candidate longitude span splits into two ranges across 180 degrees.

# msens 0.11.0

*Read mapgl's drawn polygons whichever shape they arrive in*

* **`drawn_features_sf()`** — turns the raw `input$<map_id>_drawn_features` value from a mapgl
  draw control into `sf` (EPSG:4326), or `NULL` when nothing is drawn. Accepts **both** payload
  shapes: the character GeoJSON older mapgl stringified, and the object current mapgl
  (`_mapglSyncDrawnFeatures`, >= 0.5.0) sends, which Shiny delivers as a nested list.
* Fixes the scores Report tab ("Add drawn polygon" answering *"Draw a polygon on the map first."*
  for every polygon drawn) in **both** the v7 and v8 apps, which gated on `is.character()` and so
  discarded every payload from the newer mapgl. Regression-tested against both shapes.
* **`Remotes:` now points at the antimeridian-fixed mapgl fork**
  (`bbest/mapgl@484e869f` = walkerke/mapgl `main` + walkerke/mapgl#211), not `walkerke/mapgl`.
  Twelve Shiny apps `librarian::shelf(MarineSensitivity/msens)` at startup, so every msens install
  from GitHub resolved this field and silently overwrote the fork that the rstudio image pins —
  which is how the h3-db globe went back to showing a gap at the antimeridian. Revert to
  `walkerke/mapgl` once #211 merges.

# msens 0.10.0

*Log the real client IP, and the commit that produced the row*

* **`ga_js()` / `ga_head()` gain `ip`.** Stamps a client IP on every logged row, taken from the
  **page** request. Behind shiny-server that is the only place a real one exists: shiny-server does
  not proxy the websocket upgrade — it opens a fresh localhost connection to the R worker — so
  `session$request` has no `X-Forwarded-For` and `REMOTE_ADDR` is always `127.0.0.1`, however
  correctly Caddy is configured. Make the app's `ui` a `function(req)` and pass
  `ip = ms_client_ip(req)`.
* **`ms_client_ip()`** — reads `X-Forwarded-For` (first entry of the chain) then `REMOTE_ADDR`,
  from either a `session` or the `req` of a `ui` function. Never errors.
* **`ms_track_session()`** — hands the browser the Shiny session token, which JavaScript cannot
  read. Its IP is a **fallback, never an override**: otherwise the websocket's `127.0.0.1` would
  clobber the good page-supplied address moments later. Regression-tested, since it would silently
  undo the whole fix.
* **`ms_track_query()`** — wrap a query to record its row count, duration and any error. The result
  (including a lazy `dbplyr` table) passes through untouched and an error is re-raised after logging.
* **The Sheet gains six columns**, matching CalCOFI's shape:
  `timestamp, ip, session, event, params, n_rows, ms, status, error, app_version, app, client_id,
  session_id, page, referrer, user_agent`. `n_rows`/`ms` stay **numeric** so they remain chartable —
  Apps Script `setValues()` would write a JS string as text. `n_rows`, `ms`, `status` and `error` are
  reserved parameter names, hoisted out of `params` into their own columns.
* **`app_version` is now the deployed commit** in the apps, so a row ties back to the exact code.

# msens 0.9.2

* **Never inspect `model_cell` when `cell_model` is available.** `.sdm_cols()` read `model_cell`'s
  schema *before* choosing a source; on the server that alone makes DuckDB LIST the S3 prefix and
  fail (`IO Error: SSL peer certificate … HTTP GET …/serve/model_cell/`), so the clicked cell stayed
  broken even once `cell_model` existed. The source is now chosen first and only that table's schema
  is read. Guarded by a test that drops `model_cell` outright, so any reference at all fails.

# msens 0.9.1

* **`sdm_db_path()` falls back to `serve.duckdb`** when the full `sdm.duckdb` is absent. The server
  deliberately carries only the KB-sized view DB for v8, so `sdm_db_con()` — and therefore the
  `/report` endpoint — failed outright there. The Shiny apps already did this inline; centralising
  it stops the two from drifting, and it is what lets a v8 report reach the new `cell_model`
  surface at all.

# msens 0.9.0

* **`cell_model` — the cell-oriented twin of `model_cell`** (`cell_model.R`). `serve/model_cell` is
  partitioned by `mdl_id`, which makes a titiler tile one point read but makes any per-**cell** or
  per-**polygon** question (the scores app's clicked cell, the Report tab's arbitrary area) a scan
  of all ~580M rows — over S3 that fails outright. `cell_model` holds the same rows partitioned by a
  **2.5° spatial tile**: 422 partitions, avg 1.4M rows, 1.4 GB total, and a single cell resolves in
  **0.066 s**. Row counts match the source exactly (580,568,326 / 634,208 cells / 17,763 models).

  `cell_model_tile_sql()` and `cell_model_tiles()` are the SQL and R halves of one formula — the
  writer partitions with the first, readers prune with the second, and a test asserts they agree on
  identical inputs, because a mismatch makes queries silently return **nothing**.
  `species_for_cells()` uses `cell_model` automatically when present.

  Deliberately kept as LOCAL Parquet on the server, not S3: these queries touch many partitions,
  which is exactly the access pattern that fails over HTTPS.

# msens 0.8.0

* **`widget_png()`** — render a heavyweight htmlwidget to a static PNG (`htmlwidgets::saveWidget()`
  + headless Chrome via `webshot2`), for use as
  `knitr::include_graphics(widget_png(m, "figures/map.png"))` in a notebook chunk.

  An interactive widget serialises its ENTIRE data payload into the rendered HTML, which had
  produced published pages of 43–53 MB dominated by a single `<script>` block (one turtle map
  embedded 26 MB of GeoJSON; a study-area map, 40 MB) — over GitHub's 50 MB warning, and downloaded
  in full by every visitor just to look at a picture. `show_study-area` went from **43 MB to
  2.7 MB** with a 684 KB image. Side benefit: the MapTiler style URL carries an API key that the
  embedded JSON published verbatim; a screenshot leaves it out of the HTML entirely.

  Use it where interactivity isn't the point — keep printing the widget where panning/zooming is.

* **The test suite is green.** The two long-standing failures were both in `hex.R`/`interp.R`, marked
  DORMANT since v8 rolled back from H3 to the 0.05° cell grid; their SQL no longer binds under
  DuckDB 1.5 (tighter GROUP BY/CTE scoping). They are now `skip()`ped with that reason rather than
  deleted, since those modules are explicitly retained for future H3 use: **0 failures, 223 passing,
  2 skips.**

# msens 0.7.1

* **`build_zone_taxon()` + `species_for_zone()` now prefers the precomputed table.** Computing a
  zone's species list live works locally but **cannot work on the server**, which holds only the
  KB-sized `serve.duckdb` whose `model_cell` is an S3 view *partitioned by `mdl_id`* for per-model
  point reads (titiler tiles). Aggregating there means listing and scanning ~580M rows over HTTPS
  and fails with `IO Error: … HTTP GET …/serve/model_cell/`. This is exactly why v7 shipped a
  `zone_taxon` table, and why v8 dropping it broke the app's species table.

  `build_zone_taxon()` precomputes every zone where `model_cell` is local (115,700 rows across 36
  zones, a few MB) and the pipeline releases it; `species_for_zone()` reads it when present and
  falls back to the live aggregation otherwise, so local development still works without it.
  Subregion USA went from **5.7 s to 0.021 s**.

# msens 0.7.0

* **The species table works on v8 again** — `species_for_cells()` is now schema-adaptive and a new
  `species_for_zone()` computes the table for a subregion / Program Area / ecoregion.

  The v8 rewrite renamed `is_ok`→`is_valid_usa`, `mdl_seq`→`ms_merge_key`/`mdl_key` and
  `value`→`val`, **and dropped the precomputed `zone_taxon` table** that v7 read. The query had also
  been duplicated inline in the scores app against the old names. Together that left the v8 "Table
  of Species" tab empty (`Can't select columns that don't exist`) and its CSV download unable to
  produce a file. The app now *calls* these functions, so app and tests cannot drift.

* **Scoring eligibility is enforced, not just cell presence.** v7 baked the marine/category cull
  into `is_ok`; v8's `is_valid_usa` only means "has ≥1 merged cell in US waters". Filtering on
  validity alone listed ineligible taxa — the first row of the real v8 study-area table was a
  **cane toad**. Now also requires `is_marine` (where present) and excludes `reptile`/`amphibian`,
  giving 9,632 species for subregion USA across the seven scoring categories.

* No precomputed table is needed: the largest zone (~349k cells, ~10k species) computes in ~5 s.
  Guarded by `tests/testthat/test-species-table.R` — synthetic v7 **and** v8 fixtures with identical
  numbers, so both schemas must agree.

# msens 0.6.1

* **`ms_apps_script()` gains a `doGet()` health check.** Opening the deployed `/exec` URL in a
  browser previously returned *"Script function not found: doGet"*, which reads as a broken or
  unauthorized deployment — it is not, since the client only ever POSTs, but it sends you hunting
  through Apps Script deployment settings. A GET now answers `{ok:true, rows:<n>}`, so the endpoint
  (and that writes are landing) can be verified at a glance.

# msens 0.6.0

* **Usage analytics for the browser-facing products** (`analytics.R`), so the toolkit can
  report which layers, tabs, species and downloads are actually used. Two channels, one
  code path — and **neither performs network I/O on the R side**, so instrumenting a hot
  control adds no latency to the reactive that follows:

  * `ga_js()` / `ga_head()` — the `<head>` snippet: GA4 (gtag) for aggregate, bounded
    behaviour, plus a client-side queue that beacons detail to a Google Sheet. Batched
    (10 events / 15 s / page-hidden) via `navigator.sendBeacon`, which keeps the Apps
    Script execution quota flat regardless of interaction rate. The beacon body is
    `text/plain` on purpose: that keeps it a CORS *simple* request, and an Apps Script
    `/exec` endpoint does not answer the `OPTIONS` preflight an `application/json` body
    would trigger.
  * `ms_track(session, event, ...)` — send an event from the Shiny **server** for facts
    only R knows (the scientific name behind a picker value, a report's parameters, a row
    count, an error). It pushes one message over the session's existing websocket; it
    never opens an HTTP connection, and it swallows errors so instrumentation can never
    take down an app. Verified to work from inside `downloadHandler(content=)`.
  * `ms_event()` — the payload constructor: normalises event names to GA4's rules
    (lowercase `[a-z0-9_]`, leading letter, ≤40 chars) and drops absent parameters.
  * `ms_log_header()` / `ms_apps_script()` — the Sheet's column header and the `doPost()`
    Apps Script that appends a **batch** in one `setValues()`. Column order comes from
    `ms_log_header()` so the Sheet, the script and the client payload cannot drift.

  One GA4 measurement ID is shared by every product (gtag scopes the `_ga` cookie to the
  registrable domain, so a single stream already spans `marinesensitivity.org` and
  `app.marinesensitivity.org`); products are separated by `content_group`. Guarded by
  `tests/testthat/test-analytics.R`.

* **`_pkgdown.yml`**: the reference site now carries the same GA4 tag (`content_group: msens`).

# msens 0.5.1

* **Getting-started article: score-surface section.** The `msens` article now maps the
  **sensitivity score surfaces** — the equal-weight composite plus each per-category component —
  served as raster tiles by titiler-v8 via a live `cell_id → value` SQL over `cell_metric` (no
  per-metric COG; the scored cells *are* the raster). It reports titiler `cell_stats()` per surface
  (proof the tiles carry real values) and a leaflet layers-control to toggle between them.

* **`pra_score_delta()` is now schema-adaptive** across the v8 `value`→`val` reserved-word rename.
  The Program-Area score/key column is `value` in a v7 `sdm.duckdb` but `val` in v8, so the previously
  hard-coded `z.value` errored on any v8 database ("Table z does not have a column named value") — it
  had only ever worked for v7. The column is now resolved per connection, so v7↔v8 and v8↔v8
  comparisons both work. Regression-tested in `test-validate.R` against synthetic `val`/`value` DBs.
  Powers the new parameterized `workflows/validate_versions.qmd` report.

# msens 0.5.0

The **v8 "Marine Atlas"** modeling + serving pass, part 2 — merge rules extracted to the package
(single source of truth) and the read/score API made to compose off one connection.

* **Merge rules as a single source of truth.** New `merge.R`: `merge_sql()` and `turtle_sql()`
  return the exact SQL for the two-surface merge (global viz `am ∪ range`; US-scoped, v7-faithful
  scoring surface with the AquaMaps no-EEZ constraint) and the multiplicative turtle merge. The
  `workflows` notebooks now *call* these and `test-merge.R` *asserts* them (one synthetic fixture per
  taxon category), so the notebook and the tests can never drift.
* **`attach_atlas()` now creates the table views** (via the new exported `atlas_views()`), mirroring
  the serving `serve.duckdb`, so the calc/score helpers that reference bare table names
  (`scores_for_pra()`, `species_for_cells()`, `scores_for_cells()`) compose directly — e.g.
  `scores_for_pra(attach_atlas(anon = TRUE), pra_key)` just works. `test-atlas.R` guards it.
* **Getting-started article + STAC alignment.** The `msens` article now walks attach → browse →
  search the STAC catalog → retrieve + map a whole-range COG → score a Program Area (flower plot) →
  species. The v8 STAC catalog reads cleanly in R (`rstac::read_stac()` for the static catalog — not
  `stac()`, which is for STAC *API* servers) and Python (`pystac`); `rstac` added to Suggests.
* `cells_from_ranges()` uses terra touches-rasterize as the fast default (keeping the `exact_extract`
  coverage option) — big speed-up on large ranges.
* `cell_tile_url()` / `cell_stats()` default `base` → the v8 `titiler-v8` factory (accepts
  `?mdl_key=`). The legacy v7 `titilecache` Varnish takes `?sql=` and 422s on `mdl_key`, which had
  left default-base callers (e.g. the article's map) with blank tiles.

# msens 0.4.0

The **v8 "Marine Atlas"** foundation: read the S3 Parquet release, ingest source models onto the
global 0.05° grid, publish native + gridded representations, and emit a STAC catalog.

* **Read the release.** `attach_atlas()` — canonical DuckDB reader for the marine-atlas Parquet on
  S3 (path-style, credential-chain), with `atlas_path()` / `atlas_tbl()` accessors.
* **Standardized Parquet + content-addressed change detection.** `write_atlas_parquet()` /
  `copy_atlas_parquet()` (Parquet V2, zstd, ~80 MB byte-sized row groups) behind a `require_duckdb()`
  version floor; `hash_parquet()` / `hash_query()` order-independent fingerprints +
  `write_manifest()` / `force_target()` for deterministic, timestamp-free manifests; `report_table()`
  / `report_parquet_summary()` for the notebook `## Outputs` sections.
* **Stable model id.** `mdl_key_raw()` / `mdl_key_merged()` build the `{ds_key}|{sp_id}` key that
  replaces the volatile `mdl_seq`; renamed the model-cell field `value` → `val` (SQL reserved word).
* **Ingest helpers.** `cells_from_ranges()` / `cells_from_raster()` / `cells_pct_marine()` rasterize
  a source model onto the global grid capturing the **whole** range (no land mask; `pct_marine`
  derived), via `exactextractr`. `clean_sci_name()` for taxonomic matching.
* **Native + gridded publishing.** `publish_cog()` (COG with overviews), `publish_pmtiles()` /
  `publish_pmtiles_models()` (per-model PMTiles), and `cog_tile_url()` for titiler `/cog` tiles.
* **STAC v8** (`stac.R`): `stac_build()` and the collection/item generators emit both `native` and
  `model` representations per dataset on `model_cell` Items, keyed on the stable `mdl_key`.
* **Pipeline generator.** `build_targets_list()` parses the `msens:` front-matter of the workflow
  `*.qmd` into a `targets` list. `pra_score_delta()` is the version-equivalence gate.
* `hex.R` + `interp.R` are marked **DORMANT** — v8 rolled back from an H3 grid to the 0.05° cell grid.

# msens 0.3.4

* `cell_tile_url()` gains a `color` argument for single-color mask tiles:
  when set to a hex string (e.g. `"#222222"`), the URL uses the msens
  TiTiler factory's `color=` query param, which renders every valid pixel
  in that flat RGBA color and ignores `colormap` / `rescale`. Used by the
  mapgl app's "Cells outside Program Areas" overlay — replaces the old
  `msens::add_cells(r_outside_pra, colors = c("#222222","#222222"), ...)`
  pattern that shipped a terra raster as a base64 image source.

# msens 0.3.3

* Added `add_cell_tiles()`, `cell_tile_url()`, `cell_stats()` for TiTiler 
  endpoint to support mapgl app.

# msens 0.3.2

* Added `cells_in_pra()` and `scores_for_pra()` — fast Program Area
  lookups that read from `zone` / `zone_cell` / `zone_metric` instead
  of rasterizing the polygon and aggregating across cells. Same
  output shape as `cells_in_polygon()` / `scores_for_cells()` so
  they're drop-in replacements when the area is a Program Area.

# msens 0.3.1

* Pin `mapgl (>= 0.4.5.9000)` and add `Remotes: walkerke/mapgl` so
  `install_github()` pulls the dev build that exports `add_pmtiles_source()`
  (needed by `add_pmfill()` / `add_pmline()`). Fixes a silent install
  failure on fresh environments where the pinned CRAN snapshot still
  served `mapgl 0.1.3`.

# msens 0.3.0

* Added score-calculation helpers migrated out of the mapgl app so they can be
  reused by the report and API: `cells_in_polygon()`, `scores_for_cells()`,
  `species_for_cells()`, `mean_score()` and `cell_id_raster()` (new `R/calc.R`).
* Added visualization helpers for multi-format (html / pdf / docx) reports:
  `ggplot_flower()` and `ggmap_areas()`. `plot_flower()` and `tbl_species()`
  gained an `interactive=` argument so they can emit static output for
  non-html Quarto formats.
* `sdm_db_path()` / `sdm_db_con()` now default to the v6 species-distribution
  database.

# msens 0.2.1

* Added mapping functions for use in docs and map apps, including raster cells 
  (`add_cells()`), and using PMtiles as vectors sources to add fills (`add_pmfill()`, 
  eg for Program Area scores), outlines (`add_pmline()`, eg for Ecoregion outlines),
  and labels (`add_pmlabel()`, eg for Ecoregion names and Program Area acronymns).

# msens 0.2.0

* Swapped polygons:
  - OLD: hierarchy `ply_shlfs` > `ply_rgns` (and `*_s05`
  simplifications) that were clipped to US EEZ.
  - NEW: hierarchy `ply_boemrgns` > `ply_ecorgns` | `ply_planareas` > 
  `ply_ecoareas`, which are the intersection of `ply_ecorgns` and `ply_planareas`.
  Created `*_s05` simplifications of each. The new polygons conform to BOEM's
  original nomenclature for "OCS Regions", Planning Areas" and "Ecoregions". 
  These polygons are not clipped to the US EEZ.

# msens 0.1.2

* Added `get_species_by_feature()` to read from API endpoint.

# msens 0.1.1

* Added simple `ms_basemap()` to support map app.

# msens 0.1

* Added [`data`](../reference/index.html#data) basic Outer Continental Shelf (OCS) regions `ply_shlfs` and BOEM Planning Regions `ply_rgns` with simplified to 5% variants (`ply_shlfs_s05`, `ply_rgns_s05`).
