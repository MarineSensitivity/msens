# per-model Items for the searchable STAC API (stac-fastapi-duckdb over Parquet) ----
# the static catalog of stac.R describes a release dataset by dataset. the STAC API serves one
# Item PER MODEL, read by DuckDB from one Parquet file per dataset, in which every column that is
# not a structural member of an Item (id, geometry, bbox, assets, links, stac_extensions, ...)
# becomes a property. workflows/publish_stac_api.qmd writes those files with the SELECT of
# stac_api_items_sql(), so that the `sdm:` block of a model's Item is the block the static
# catalog gives its dataset (the same stac_sdm_props()), and tests/testthat/test-stac-api.R holds
# the Items to the extension's schema.

# media type of a per-model file, by native_asset.asset_type
STAC_API_MEDIA <- c(
  cog     = "image/tiff; application=geotiff; profile=cloud-optimized",
  pmtiles = "application/vnd.pmtiles")

# authorities a Taxon Object can cross-reference (the schema closes the list)
TAXON_AUTHORITIES <- c("worms", "gbif", "itis", "iucn", "botw")

# a value of the dataset-level sdm: block as a DuckDB literal: a string, a logical, a number, or
# an array of numbers or of strings (NA = NULL), which stac_sdm_props() marks with I()
.sql_value <- function(x, con) {
  q   <- function(v) ifelse(is.na(v), "NULL", as.character(DBI::dbQuoteString(con, as.character(v))))
  num <- function(v) ifelse(is.na(v), "NULL", format(v, digits = 15, trim = TRUE, scientific = FALSE))
  arr <- inherits(x, "AsIs") || length(x) != 1
  x   <- unclass(x)
  if (is.character(x)) return(if (arr) sprintf("[%s]::VARCHAR[]", paste(q(x), collapse = ", ")) else q(x))
  if (is.logical(x) && !arr) return(if (x) "TRUE" else "FALSE")
  if (is.numeric(x)) return(if (arr) sprintf("[%s]::DOUBLE[]", paste(num(x), collapse = ", ")) else num(x))
  stop("cannot write a value of class ", class(x)[1], " as a DuckDB literal", call. = FALSE)
}

# Area Objects as DuckDB struct literals of ONE type: the members any of them has, absent ones
# NULL (the API drops a NULL member of an object). `ids` are BIGINT when every identifier is a
# whole number, else text
.sql_areas <- function(objs, con) {
  q      <- function(v) if (is.null(v)) "NULL" else as.character(DBI::dbQuoteString(con, as.character(v)))
  arr    <- function(v, type, f = q) if (is.null(v)) "NULL" else
    sprintf("[%s]", paste(vapply(v, function(e) f(e), ""), collapse = ", "))
  fields <- intersect(c("roles", "title", "description", "scheme", "gazetteer", "ids", "asset", "href", "citation"),
                      unique(unlist(lapply(objs, names))))
  ids    <- unlist(lapply(objs, `[[`, "ids"), recursive = FALSE)
  id_int <- length(ids) > 0 && all(vapply(ids, is.numeric, NA))
  type   <- vapply(fields, function(k) switch(k, roles = "VARCHAR[]", ids = if (id_int) "BIGINT[]" else "VARCHAR[]", "VARCHAR"), "")
  vapply(objs, function(o) {
    vals <- vapply(fields, function(k) switch(
      k,
      roles = arr(o$roles),
      ids   = arr(o$ids, f = if (id_int) function(e) format(e, scientific = FALSE) else q),
      q(o[[k]])), "")
    sprintf("{%s}::STRUCT(%s)",
            paste(sprintf("'%s': %s", fields, vals), collapse = ", "),
            paste(sprintf("\"%s\" %s", fields, type), collapse = ", "))
  }, "")
}

# Review Objects as DuckDB struct literals of one type
.sql_reviews <- function(objs, con) {
  q <- function(v) if (is.null(v)) "NULL" else as.character(DBI::dbQuoteString(con, as.character(v)))
  vapply(objs, function(o) sprintf(
    paste0("{'reviewer': {'name': %s, 'id': %s, 'affiliation': %s}, 'date': %s, 'rating': %s, 'comment': %s, 'version': %s}",
           "::STRUCT(\"reviewer\" STRUCT(\"name\" VARCHAR, \"id\" VARCHAR, \"affiliation\" VARCHAR), ",
           "\"date\" VARCHAR, \"rating\" INTEGER, \"comment\" VARCHAR, \"version\" VARCHAR)"),
    q(o$reviewer$name), q(o$reviewer$id), q(o$reviewer$affiliation), q(o$date),
    if (is.null(o$rating)) "NULL" else as.integer(o$rating), q(o$comment), q(o$version)), "")
}

# a CTE of objects per model: `rows` is a canonical areas or reviews table of ONE dataset,
# `lits` its objects as struct literals. a row that names no model belongs to every model, one
# that names a model to that model, and a mask layer (`mask_ds_key`) to the models whose taxon
# has a surface in that dataset (taxon_model)
.sql_objects_cte <- function(name, rows, lits, con, by_taxon_model = FALSE) {
  q   <- function(v) ifelse(is.na(v), "NULL", as.character(DBI::dbQuoteString(con, as.character(v))))
  msk <- if ("mask_ds_key" %in% names(rows)) rows$mask_ds_key else rep(NA_character_, nrow(rows))
  vals <- sprintf("(CAST(%s AS VARCHAR), CAST(%s AS VARCHAR), %d, %s)", q(rows$mdl_key), q(msk), seq_len(nrow(rows)), lits)
  on  <- "(r.mask_ds_key IS NULL AND (r.mdl_key IS NULL OR r.mdl_key = a.mdl_key))"
  if (by_taxon_model) on <- paste0(
    on, "\n      OR (r.mask_ds_key IS NOT NULL AND EXISTS (SELECT 1 FROM taxon_model tm",
    " WHERE tm.ms_merge_key = a.ms_merge_key AND tm.ds_key = r.mask_ds_key))")
  sprintf(paste0(
    "%s AS (\n  SELECT a.mdl_key, list(r.obj ORDER BY r.ord) AS objs\n",
    "  FROM a JOIN (VALUES\n    %s) r(mdl_key, mask_ds_key, ord, obj)\n      ON %s\n  GROUP BY a.mdl_key)"),
    name, paste(vals, collapse = ",\n    "), on)
}

#' SQL of the per-model STAC Items of one dataset, for the STAC API
#'
#' The searchable STAC API (`stac-fastapi-duckdb`) reads one Parquet file per dataset and serves
#' one Item per row: `id`, `geometry` (WKB), `bbox`, `assets`, `links` and `stac_extensions` are
#' the members of the Item, and **every other column is a property**. This returns the `SELECT`
#' that makes those rows from a release's `native_asset` table (one row per model and
#' representation), so that an Item is a valid document of the `sdm` extension:
#'
#' - `stac_extensions` names the identifier of `sdm_version` and the web-map-links extension.
#' - The dataset-level fields (`sdm:response_type`, `sdm:method`, `sdm:source_authority`,
#'   `sdm:temporal_interval`, and where the dataset has them `sdm:value_unit`, `sdm:value_range`,
#'   `sdm:climatological`, `sdm:method_detail`, `sdm:env_datetime`) are those of
#'   [stac_sdm_props()], the block [stac_build()] writes on the dataset's Collection and Item in
#'   the static catalog. `sdm:value_range` is therefore the nominal domain of the dataset, not
#'   the display stretch of a file.
#' - `sdm:taxon` is the model's taxon from the `taxon` table: `scientific_name`, `common_name`,
#'   `group` (`taxon.sp_cat`) and `authorities` (`taxon_authority` and `taxon_id`, e.g.
#'   `{"worms": 137209}`). A model without a taxon row gets no `sdm:taxon`.
#' - The display hints of a file (`native_asset.rescale_min`, `rescale_max`, `colormap`) are not
#'   fields of the extension and go where the static catalog puts them: in the `href` of
#'   web-map-links links, `rel` `xyz` and `tilejson`, one pair per Cloud-Optimized GeoTIFF, the
#'   URL being that of [cog_tile_url()] (`rescale=` and `colormap_name=` of the stock titiler
#'   `/cog`). A PMTiles file has no tile-server link, so its hints stay in
#'   `tables/native_asset.parquet`.
#' - With `sdm_version = "1.1.0"`, `sdm:areas` and `sdm:reviews`: the rows of `areas` and
#'   `reviews` for the dataset (on every one of its models) and for the model itself, and, on the
#'   Items of the merged dataset, the mask layers of [stac_mask_areas()] in which the model's
#'   taxon has a surface (`taxon_model`), so that each merged model names its own masks.
#'
#' An asset's media type follows `native_asset.asset_type` (`cog` or `pmtiles`).
#'
#' How an absent value is written follows what the API does with a row
#' (`stac_fastapi/duckdb/utilities.py`, `create_stac_item()` and `convert_type()`): it drops an
#' empty list and a NULL member of an object, so a model without areas, reviews or links holds
#' `[]` in that column and a taxon without a common name a NULL `common_name`. No column of the
#' result is NULL but `sdm:taxon` for a model that has no row in `taxon` (and `ms_merge_key`
#' where `native_asset` has none): a NULL list reaches the API as a missing value of its data
#' frame, which it does not drop reliably.
#'
#' @param con DBI connection to a DuckDB with the release's `dataset` and `native_asset` tables
#'   (and, where the release has them, `taxon` and `taxon_model`) and the `spatial` extension
#'   loaded: `geometry` is `ST_AsWKB(ST_MakeEnvelope(...))`
#' @param ds_key the dataset whose models are selected
#' @param cfg config from [stac_cfg()] (`version`, and `stac_base` for the mask areas)
#' @param sdm_version version of the `sdm` extension the Items name (see [stac_sdm_props()])
#' @param areas,reviews optional tables of areas and reviews (see [stac_areas()] and
#'   [stac_reviews()]); only with `sdm_version = "1.1.0"`
#' @param titiler base URL of the titiler service whose `/cog` renders a file (default
#'   `atlas_bases()$titiler`)
#' @return one `SELECT` statement (character), one row per model, ordered by `id`
#' @examples
#' \dontrun{
#' sql <- stac_api_items_sql(con, "am", stac_cfg("v11"))
#' DBI::dbExecute(con, sprintf("COPY (%s) TO 'items.parquet' (FORMAT PARQUET)", sql))
#' }
#' @importFrom DBI dbGetQuery dbListFields dbListTables dbQuoteString
#' @export
#' @concept stac
stac_api_items_sql <- function(con, ds_key, cfg, sdm_version = c("1.1.0", "1.0.0"), areas = NULL,
                               reviews = NULL, titiler = atlas_bases()$titiler) {
  sdm_version <- .sdm_version(sdm_version)
  .sdm_needs_1_1(sdm_version, areas, reviews)
  stopifnot(
    "`ds_key` must be one dataset key" = is.character(ds_key) && length(ds_key) == 1 && !is.na(ds_key),
    "`cfg` must come from stac_cfg()"  = is.list(cfg) && !is.null(cfg$version))
  q   <- function(v) as.character(DBI::dbQuoteString(con, as.character(v)))
  tbl <- DBI::dbListTables(con)
  stopifnot("the release has no native_asset table" = "native_asset" %in% tbl,
            "the release has no dataset table"      = "dataset" %in% tbl)
  datasets <- DBI::dbGetQuery(con, "SELECT * FROM dataset ORDER BY sort_order, ds_key")
  ds       <- datasets[which(datasets$ds_key == ds_key), , drop = FALSE]
  if (nrow(ds) != 1) stop(sprintf("dataset has %d rows for ds_key '%s': one is needed", nrow(ds), ds_key), call. = FALSE)
  na_f <- DBI::dbListFields(con, "native_asset")
  need <- c("mdl_key", "ds_key", "representation", "asset_url", "xmin", "ymin", "xmax", "ymax")
  if (!all(need %in% na_f))
    stop("native_asset lacks: ", paste(setdiff(need, na_f), collapse = ", "), call. = FALSE)

  # ---- the dataset-level block: what the static catalog writes for this dataset
  block <- stac_sdm_props(ds, sdm_version = sdm_version)
  cols  <- sprintf("%s AS \"%s\"", vapply(block, .sql_value, "", con = con), names(block))

  # ---- assets, and the display hints as web-map-links links (as the static catalog does)
  media <- if ("asset_type" %in% na_f) sprintf(
    "CASE asset_type WHEN 'pmtiles' THEN %s ELSE %s END", q(STAC_API_MEDIA[["pmtiles"]]), q(STAC_API_MEDIA[["cog"]]))
    else q(STAC_API_MEDIA[["cog"]])
  is_cog <- if ("asset_type" %in% na_f) "coalesce(asset_type, 'cog') = 'cog'" else "TRUE"
  hint   <- paste0(
    if ("colormap" %in% na_f) " || coalesce('&colormap_name=' || colormap, '')" else "",
    if (all(c("rescale_min", "rescale_max") %in% na_f))
      " || coalesce('&rescale=' || rescale_min || ',' || rescale_max, '')" else "")
  base   <- sub("/$", "", titiler)
  xyz    <- sprintf("%s || url_encode(asset_url)%s", q(paste0(base, "/cog/tiles/WebMercatorQuad/{z}/{x}/{y}.png?url=")), hint)
  tjs    <- sprintf("%s || url_encode(asset_url)%s", q(paste0(base, "/cog/WebMercatorQuad/tilejson.json?url=")), hint)
  mkey   <- if ("ms_merge_key" %in% na_f) "any_value(ms_merge_key)" else "NULL::VARCHAR"
  cte_a  <- sprintf(paste0(
    "a AS (\n  SELECT mdl_key, ds_key, %s AS ms_merge_key,\n",
    "    min(xmin) AS xmin, min(ymin) AS ymin, max(xmax) AS xmax, max(ymax) AS ymax,\n",
    "    map_from_entries(list(struct_pack(\n",
    "      key   := representation,\n",
    "      value := struct_pack(\n",
    "        href   := asset_url,\n",
    "        \"type\" := %s,\n",
    "        title  := CASE representation WHEN 'native' THEN 'Native/original surface'\n",
    "                                      ELSE 'Model surface (0.05 deg grid)' END,\n",
    "        roles  := ['data', 'visual'])) ORDER BY representation)) AS assets,\n",
    "    flatten(list([\n",
    "      struct_pack(rel := 'xyz', href := %s, \"type\" := 'image/png',\n",
    "                  title := 'Rendered raster tiles via titiler /cog: the ' || representation || ' asset'),\n",
    "      struct_pack(rel := 'tilejson', href := %s, \"type\" := 'application/json',\n",
    "                  title := 'TileJSON for the ' || representation || ' asset')]\n",
    "      ORDER BY representation) FILTER (WHERE %s)) AS links\n",
    "  FROM native_asset WHERE ds_key = %s\n  GROUP BY mdl_key, ds_key)"),
    mkey, media, xyz, tjs, is_cog, q(ds_key))

  # ---- the taxon of the model
  tx_f  <- if ("taxon" %in% tbl) DBI::dbListFields(con, "taxon") else character()
  has_t <- all(c("ms_merge_key", "scientific_name") %in% tx_f) && "ms_merge_key" %in% na_f
  taxon <- if (has_t) {
    auth <- if (all(c("taxon_authority", "taxon_id") %in% tx_f)) sprintf(paste0(
      "CASE WHEN lower(t.taxon_authority) IN (%s) AND try_cast(t.taxon_id AS BIGINT) IS NOT NULL THEN struct_pack(\n%s) END"),
      paste(sprintf("'%s'", TAXON_AUTHORITIES), collapse = ", "),
      paste(sprintf("        %s := CASE WHEN lower(t.taxon_authority) = '%s' THEN try_cast(t.taxon_id AS BIGINT) END",
                    TAXON_AUTHORITIES, TAXON_AUTHORITIES), collapse = ",\n"))
    members <- c(
      "scientific_name := t.scientific_name",
      if ("common_name" %in% tx_f) "common_name := t.common_name",
      if (!is.null(auth)) paste0("authorities := ", auth),
      if ("sp_cat" %in% tx_f) "\"group\" := t.sp_cat")
    sprintf("CASE WHEN t.scientific_name IS NOT NULL THEN struct_pack(\n      %s) END AS \"sdm:taxon\"",
            paste(members, collapse = ",\n      "))
  }

  # ---- sdm:areas and sdm:reviews (1.1.0): per model
  ctes <- cte_a; joins <- character(); obj_cols <- character()
  if (sdm_version != "1.0.0") {
    ar <- .stac_rows(stac_mask_areas(datasets, cfg), .stac_area_tbl(areas))
    ar <- if (!is.null(ar)) ar[which(ar$ds_key == ds_key), , drop = FALSE]
    # a mask layer is known per model only through taxon_model: without it, none is claimed
    by_tm <- "taxon_model" %in% tbl && "ms_merge_key" %in% na_f
    if (!is.null(ar) && !by_tm && "mask_ds_key" %in% names(ar)) ar <- ar[is.na(ar$mask_ds_key), , drop = FALSE]
    if (!is.null(ar) && nrow(ar)) {
      objs  <- lapply(seq_len(nrow(ar)), function(i) stac_areas(ar[i, , drop = FALSE], ds_key, ar$mdl_key[i] %or% NULL)[[1]])
      ctes  <- c(ctes, .sql_objects_cte("ar", ar, .sql_areas(objs, con), con, by_taxon_model = by_tm))
      joins <- c(joins, "LEFT JOIN ar ON ar.mdl_key = a.mdl_key")
      obj_cols <- c(obj_cols, "coalesce(ar.objs, []) AS \"sdm:areas\"")
    }
    rv <- .stac_review_tbl(reviews)
    rv <- if (!is.null(rv)) rv[which(rv$ds_key == ds_key), , drop = FALSE]
    if (!is.null(rv) && nrow(rv)) {
      objs  <- lapply(seq_len(nrow(rv)), function(i) stac_reviews(rv[i, , drop = FALSE], ds_key, rv$mdl_key[i] %or% NULL)[[1]])
      ctes  <- c(ctes, .sql_objects_cte("rv", rv, .sql_reviews(objs, con), con))
      joins <- c(joins, "LEFT JOIN rv ON rv.mdl_key = a.mdl_key")
      obj_cols <- c(obj_cols, "coalesce(rv.objs, []) AS \"sdm:reviews\"")
    }
  }

  select <- c(
    "regexp_replace(regexp_replace(a.mdl_key, '[|]', '-', 'g'), '[:]', '-', 'g') AS id",
    "ST_AsWKB(ST_MakeEnvelope(a.xmin, a.ymin, a.xmax, a.ymax)) AS geometry",
    "[a.xmin, a.ymin, a.xmax, a.ymax] AS bbox",
    sprintf("[%s] AS stac_extensions", paste(q(c(WML_EXT, .sdm_ext_url(sdm_version))), collapse = ", ")),
    "TIMESTAMP '2023-01-01 00:00:00' AS datetime",
    "a.mdl_key", "a.ms_merge_key", "a.ds_key",
    cols, taxon, obj_cols, "a.assets", "coalesce(a.links, []) AS links")
  paste0(
    "WITH ", paste(ctes, collapse = ",\n"), "\nSELECT\n  ", paste(select, collapse = ",\n  "), "\nFROM a\n",
    if (has_t) "LEFT JOIN taxon t ON t.ms_merge_key = a.ms_merge_key\n",
    if (length(joins)) paste0(paste(joins, collapse = "\n"), "\n"),
    "ORDER BY id")
}

# drop the NULL and the empty-list members of every object, as the API does when it builds an
# Item from a row; the nulls of an array stay (an open end of sdm:env_datetime)
.drop_nulls <- function(x) {
  if (!is.list(x)) return(x)
  if (!is.null(names(x))) x <- x[!vapply(x, function(e) is.null(e) || (is.list(e) && !length(e)), NA)]
  lapply(x, .drop_nulls)
}

#' The STAC Items the API serves from rows of [stac_api_items_sql()]
#'
#' Rebuilds, in R and without the server, the Item `stac-fastapi-duckdb` makes from each row
#' (its `create_stac_item()`): `id`, `bbox`, `assets`, `links` and `stac_extensions` are members
#' of the Item, the geometry is the envelope of `bbox` (which is how the rows are written), every
#' other column that is neither NULL nor an empty list is a property, and a NULL member of an
#' object is dropped. The links the API adds itself (`self`, `parent`, `collection`, `root`) are not there. Use it to
#' hold what will be served to the extension's schema before anything is deployed:
#' `stacsdm4r::sdm_validate(stacsdm4r::sdm_to_json(item))`.
#'
#' @param con DBI connection to a DuckDB
#' @param src what to read: a `SELECT` statement, or the path of a Parquet file written from one
#' @param collection id of the Collection the Items belong to (e.g. `msens-v11-am`)
#' @param limit optional number of Items to read
#' @return list of STAC Items (lists), named by `id`
#' @importFrom DBI dbGetQuery dbQuoteString
#' @importFrom jsonlite fromJSON
#' @export
#' @concept stac
stac_api_items <- function(con, src, collection, limit = NULL) {
  stopifnot(
    "`src` must be one SELECT statement or one Parquet path" = is.character(src) && length(src) == 1,
    "`collection` must be one Collection id" = is.character(collection) && length(collection) == 1,
    "`limit` must be NULL or one whole number" = is.null(limit) || (is.numeric(limit) && length(limit) == 1))
  from <- if (grepl("^\\s*(WITH|SELECT)\\b", src, ignore.case = TRUE)) sprintf("(%s)", src)
          else sprintf("read_parquet(%s)", as.character(DBI::dbQuoteString(con, src)))
  json <- DBI::dbGetQuery(con, sprintf(
    "SELECT to_json(r)::VARCHAR AS j FROM (SELECT * EXCLUDE (geometry) FROM %s) r%s",
    from, if (is.null(limit)) "" else sprintf(" LIMIT %d", as.integer(limit))))$j
  member <- c("id", "bbox", "assets", "links", "stac_extensions", "type", "stac_version", "collection")
  items  <- lapply(json, function(j) {
    r     <- .drop_nulls(jsonlite::fromJSON(j, simplifyVector = FALSE))
    props <- r[setdiff(names(r), member)]
    # a TIMESTAMP is served in ISO 8601
    if (is.character(props$datetime)) props$datetime <- sub(" ", "T", props$datetime, fixed = TRUE)
    b <- unlist(r$bbox)
    c(list(
      type            = "Feature",
      stac_version    = "1.0.0",
      stac_extensions = I(as.character(unlist(r$stac_extensions))),
      id              = r$id,
      collection      = collection,
      bbox            = I(b),
      geometry        = list(type = "Polygon", coordinates = .bbox_poly(b)),
      properties      = props,
      assets          = r$assets %or% stats::setNames(list(), character())),
      list(links = r$links %or% list()))
  })
  stats::setNames(items, vapply(items, function(it) it$id, ""))
}
