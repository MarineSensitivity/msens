# atlas.R — read the marine-atlas Parquet release from the store ----
#
# The release is read over HTTPS from the storage host (atlas_bases()$store, a Cloudflare Worker over
# R2): anonymous GET + HTTP range, no credentials. DuckDB's httpfs cannot glob over plain HTTPS, so the
# Hive-partitioned `serve/model_cell/mdl_id=*/data_0.parquet` is read from an explicit FILE LIST taken
# from the host's JSON folder listing (model_cell_urls()), and the partition filter still prunes to one
# file per model. The S3-compatible API of R2 (a glob, with credentials and an endpoint) is an explicit
# opt-in: attach_atlas(bucket = "s3://...", endpoint = "..."). Nothing here reads AWS.

#' Configure a DuckDB connection to read the marine-atlas release
#'
#' Loads `httpfs` and (unless `views = FALSE`) creates the named views over the released tables,
#' read through the storage host. No credentials are needed or used.
#'
#' **Opt-in, the S3-compatible API.** With `bucket` (the `s3://` URI of the atlas root, e.g.
#' `paste0(atlas_bucket(), "/marine-atlas")`) and `endpoint` (R2:
#' `<account>.r2.cloudflarestorage.com`; `MSENS_S3_ENDPOINT`), `model_cell` is read by a glob through
#' that API instead of the host's file list: path-style addressing, the given `region`, and a
#' credential-chain secret. The single-file tables are read over HTTPS either way.
#'
#' @param con   an open DuckDB connection, or `NULL` to open a fresh in-memory one
#' @param version atlas version (e.g. `"v8"`)
#' @param anon  if `TRUE`, the `model_cell` view is not created (as before 0.73.0, when it needed
#'   credentials: a caller that asked for none never had it, and skips the folder listing now)
#' @param views if `TRUE` (default), also create named views over the released
#'   tables (via [atlas_views()]) so the calc/score helpers compose directly —
#'   e.g. `scores_for_pra(attach_atlas(), pra_key)` just works
#' @param bucket `NULL` (default): read everything through the storage host. An `s3://` URI of the
#'   atlas root opts `model_cell` into the S3-compatible API
#' @param region region of the S3-compatible API (`"auto"` on R2)
#' @param base HTTPS base of the atlas root ([atlas_bases()]`$atlas`)
#' @param endpoint host of the S3-compatible API, without scheme (opt-in path only)
#' @return the (configured) DuckDB connection, with the release's HTTPS base in
#'   `attr(con, "atlas_base")`, the `s3://` base in `attr(con, "atlas_s3")` when opted in, and (unless
#'   `views = FALSE`) the atlas table views
#' @importFrom DBI dbConnect dbExecute
#' @concept atlas
#' @export
attach_atlas <- function(con = NULL, version = "v8", anon = FALSE, views = TRUE,
                         bucket = NULL, region = "auto", base = atlas_bases()$atlas,
                         endpoint = Sys.getenv("MSENS_S3_ENDPOINT", "")) {
  stopifnot("`version` is one release label" = is.character(version) && length(version) == 1 && nzchar(version),
            "`base` is one https:// URL" = is.character(base) && length(base) == 1 && grepl("^https?://", base))
  if (is.null(con)) con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbExecute(con, "INSTALL httpfs; LOAD httpfs;")
  s3_base <- NULL
  if (!is.null(bucket)) {
    stopifnot("`bucket` is one s3:// URI of the atlas root" = is.character(bucket) && length(bucket) == 1 && grepl("^s3://[^/]+", bucket),
              "`region` and `endpoint` are single plain strings" =
                length(region) == 1 && length(endpoint) == 1 && !grepl("['; ]", paste0(region, endpoint)))
    DBI::dbExecute(con, sprintf("SET s3_url_style='path'; SET s3_region='%s';", region))
    if (nzchar(endpoint)) DBI::dbExecute(con, sprintf("SET s3_endpoint='%s';", endpoint))
    if (!anon) {
      DBI::dbExecute(con, "INSTALL aws; LOAD aws;")
      try(DBI::dbExecute(con, sprintf(
        "CREATE OR REPLACE SECRET atlas_s3 (TYPE s3, PROVIDER credential_chain, REGION '%s', URL_STYLE 'path'%s)",
        region, if (nzchar(endpoint)) sprintf(", ENDPOINT '%s'", endpoint) else "")),
        silent = TRUE)
    }
    s3_base <- sprintf("%s/%s", sub("/+$", "", bucket), version)
  }
  attr(con, "atlas_base") <- sprintf("%s/%s", sub("/+$", "", base), version)
  attr(con, "atlas_s3")   <- s3_base
  if (views) atlas_views(con, anon = anon)
  con
}

#' The files of a release's `model_cell`, one per model
#'
#' `serve/model_cell/` is Hive-partitioned by the integer `mdl_id`, one file per partition
#' (`mdl_id=<id>/data_0.parquet`; the tile server reads a partition by this exact path). HTTPS has no
#' glob, so the partitions are taken from the storage host's folder listing ([storage_folders()]: a
#' thousand partitions a request) or, for a release that is still local, from `mdl_ids`.
#'
#' @param base HTTPS base of ONE release, e.g. `paste0(atlas_bases()$atlas, "/v11")`
#' @param mdl_ids integer model ids, to skip the listing (the publisher knows its partitions)
#' @param fetch,pace passed to [storage_folders()]
#' @return character vector of `https://` URLs sorted by `mdl_id`; none when the release has no
#'   `serve/model_cell/`
#' @export
#' @concept atlas
model_cell_urls <- function(base, mdl_ids = NULL, fetch = NULL, pace = 0.1) {
  stopifnot("`base` is one https:// URL of a release" = is.character(base) && length(base) == 1 && grepl("^https?://", base))
  base <- sub("/+$", "", base)
  if (is.null(mdl_ids)) {
    host    <- sub("^(https?://[^/]+).*$", "\\1", base)
    prefix  <- sub("^https?://[^/]+/?", "", paste0(base, "/serve/model_cell/"))
    folders <- storage_folders(prefix, base = host, fetch = fetch, pace = pace)
    mdl_ids <- suppressWarnings(as.numeric(sub("^mdl_id=([0-9]+)/$", "\\1", folders[grepl("^mdl_id=[0-9]+/$", folders)])))
  }
  stopifnot("`mdl_ids` are whole, non-negative numbers" =
              is.numeric(mdl_ids) && !anyNA(mdl_ids) && all(mdl_ids >= 0 & mdl_ids == floor(mdl_ids)))
  mdl_ids <- sort(unique(mdl_ids))
  if (!length(mdl_ids)) return(character())
  sprintf("%s/serve/model_cell/mdl_id=%s/data_0.parquet", base, format(mdl_ids, scientific = FALSE, trim = TRUE))
}

#' SQL of the `model_cell` view
#'
#' The one definition of the view, shared by [atlas_views()], the release notebook's view database and
#' the rewrite of a published one: `model_cell` joined back to `model`, so an ad-hoc query selects by
#' the stable `mdl_key` and not the volatile `mdl_id`, with `val AS value` for back-compat. `src` is
#' either one glob (a local path or an `s3://` URI) or a vector of files (HTTPS has no glob); Hive
#' partitioning is read from the paths either way, so `WHERE mdl_id = ...` opens one file.
#'
#' @param src one glob, or a character vector of file paths / URLs
#' @param replace `CREATE OR REPLACE VIEW` instead of `CREATE VIEW`
#' @return one SQL string
#' @export
#' @concept atlas
model_cell_view_sql <- function(src, replace = TRUE) {
  stopifnot("`src` is a non-empty character vector without quotes" =
              is.character(src) && length(src) > 0 && !anyNA(src) && !any(grepl("'", src, fixed = TRUE)))
  from <- if (length(src) == 1) sprintf("'%s'", src) else sprintf("[%s]", paste0("'", src, "'", collapse = ", "))
  sprintf(paste0(
    "CREATE %sVIEW model_cell AS\n",
    "  SELECT m.mdl_key, mc.mdl_id, mc.cell_id, mc.val, mc.val AS value\n",
    "  FROM read_parquet(%s, hive_partitioning = true) mc JOIN model m USING (mdl_id)"),
    if (isTRUE(replace)) "OR REPLACE " else "", from)
}

#' Create named views over the released atlas tables
#'
#' Mirrors the view set the serving `serve.duckdb` exposes, so the calc/score
#' helpers that reference bare table names (`tbl(con, "zone")`, `scores_for_pra()`,
#' `species_for_cells()`, …) compose directly with an [attach_atlas()] connection.
#' Single-file tables are read over HTTPS from the storage host (anonymous GET + HTTP range).
#' `model_cell` is Hive-partitioned under `serve/`: it is read from the file list of
#' [model_cell_urls()] (the host's folder listing, no credentials), or by a glob through the
#' S3-compatible API when [attach_atlas()] was opted into it (`s3_base`). It joins `model` back so
#' ad-hoc queries select by the stable `mdl_key`, not the volatile `mdl_id`. A release without the
#' listing (or without `serve/model_cell/`) gets a warning and no `model_cell` view. The scoring
#' tables store the metric in `val`; a `val AS value` alias is exposed for back-compat.
#'
#' @param con  connection from [attach_atlas()]
#' @param base base of the release (defaults to `attr(con, "atlas_base")`); an `s3://` URI of the
#'   store is mapped to HTTPS by [store_http()]
#' @param region ignored (kept for callers of the pre-0.73.0 signature)
#' @param anon  if `TRUE`, skip the `model_cell` view
#' @param s3_base `s3://` base of the release for the opt-in glob (defaults to `attr(con, "atlas_s3")`)
#' @param fetch for tests: passed to [model_cell_urls()]
#' @return `con`, invisibly
#' @importFrom DBI dbExecute
#' @concept atlas
#' @export
atlas_views <- function(con, base = attr(con, "atlas_base"), region = NULL, anon = FALSE,
                        s3_base = attr(con, "atlas_s3"), fetch = NULL) {
  if (is.null(base)) stop("con not configured; call attach_atlas() first")
  http     <- store_http(base)
  val_tbls <- c("cell_metric", "zone_metric", "zone")     # apps/calc reference `value`
  tbls     <- c("cell", "taxon", "dataset", "model", "metric", "cell_metric",
                "zone", "zone_cell", "zone_metric", "native_asset")
  for (t in tbls) {
    extra <- if (t %in% val_tbls) ", val AS value" else ""
    DBI::dbExecute(con, sprintf(
      "CREATE OR REPLACE VIEW %s AS SELECT *%s FROM read_parquet('%s/tables/%s.parquet')",
      t, extra, http, t))
  }
  if (!anon) {
    src <- if (!is.null(s3_base)) sprintf("%s/serve/model_cell/*/*.parquet", s3_base) else
      tryCatch(model_cell_urls(http, fetch = fetch), error = function(e) structure(character(), why = conditionMessage(e)))
    if (!length(src)) {
      warning("model_cell view not created: ", if (is.null(attr(src, "why"))) "no partition listed under " else "the listing of ",
              http, "/serve/model_cell/", if (!is.null(attr(src, "why"))) paste0(" failed: ", attr(src, "why")), call. = FALSE)
    } else {
      tryCatch(DBI::dbExecute(con, model_cell_view_sql(src)),
               error = function(e) warning("model_cell view not created: ", conditionMessage(e), call. = FALSE))
    }
  }
  invisible(con)
}

#' Path to a release component under the atlas base
#'
#' @param con connection from [attach_atlas()]
#' @param ... path parts under the version root, e.g. `"tables"`, `"taxon.parquet"`
#' @return an `https://…` string on the storage host
#' @concept atlas
#' @export
atlas_path <- function(con, ...) {
  base <- attr(con, "atlas_base")
  if (is.null(base)) stop("con not configured; call attach_atlas() first")
  paste(c(base, ...), collapse = "/")
}

#' Read a released derived table (`tables/<name>.parquet`) as a lazy relation
#'
#' @param con  connection from [attach_atlas()]
#' @param name table name (`cell`, `taxon`, `dataset`, `model`, `cell_metric`,
#'   `zone`, `zone_cell`, `zone_metric`, `metric`)
#' @return a `dplyr` tbl over the remote Parquet
#' @importFrom dplyr tbl
#' @concept atlas
#' @export
atlas_tbl <- function(con, name) {
  dplyr::tbl(con, glue::glue("read_parquet('{atlas_path(con, \"tables\", paste0(name, \".parquet\"))}')"))
}
