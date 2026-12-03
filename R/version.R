# version.R — the atlas VERSION registry: latest.txt, versions.json, manifest.json
#
# Historically the MST version was a CODE fact: `ver <- "v8"` hardcoded in each
# Shiny app, which forced a fork of the apps repo per release (apps_v1..apps_v6,
# branch v7, apps_v8) and stranded every app improvement in the newest fork.
# These helpers make it a DATA fact instead, so one app renders any version:
#
#   latest.txt          the newest RELEASED version (never a pre-release)
#   versions.json       {"versions":[{ver,status,access,released,...}]}
#   {ver}/manifest.json everything needed to render that version (see atlas_manifest)
#
# `status` says where a release is in its life (prerelease / released / retired);
# `access` says WHO may be shown it (public / restricted). They are separate
# axes: a pre-release under review by SDM providers and MMA/NOAA colleagues is
# `restricted`, reachable only through the signed-in preview host, while a
# retired release stays `public` forever because citations point at it. See
# atlas_allow_access() for how an app instance turns `access` into policy.
#
# Design rules, learned from the CalCOFI release registry:
#  - resolution NEVER silently falls back to a hardcoded version. A wrong-but-
#    plausible default is worse than a clear error: it renders the wrong science
#    under the right label.
#  - a pre-release is reachable ONLY by naming it explicitly, so promoting is a
#    deliberate act (writing latest.txt) gated on validation, not a side effect
#    of publishing data.
#  - all three files are tiny and immutable-ish, so they are memoised per session;
#    pass `refresh = TRUE` to re-fetch.

# session cache for the registry files (all small; keyed by URL)
.atlas_reg <- new.env(parent = emptyenv())

.atlas_cache_dir <- function() {
  d <- Sys.getenv("MSENS_ATLAS_CACHE", "")
  if (!nzchar(d)) d <- file.path(tempdir(), "msens-atlas")
  d
}

.atlas_fetch <- function(url, refresh = FALSE) {
  # In-process memo first: free, and correct within one session.
  if (!refresh && !is.null(.atlas_reg[[url]])) return(.atlas_reg[[url]])

  # Then a DISK cache, because the in-process memo does not survive the process.
  # shiny-server starts a fresh R process per session, so without this every
  # visitor re-fetches latest.txt + versions.json + manifest.json over HTTPS --
  # measured at ~0.58 s, which lands squarely in time-to-first-byte for every
  # single session. Off disk the same three reads are microseconds.
  #
  # TTL'd rather than permanent: these files are small but NOT immutable --
  # promoting a release rewrites latest.txt, and republishing rewrites a
  # manifest. Set MSENS_ATLAS_TTL=0 (or refresh = TRUE) to always go to network.
  ttl <- suppressWarnings(as.numeric(Sys.getenv("MSENS_ATLAS_TTL", "300")))
  if (is.na(ttl)) ttl <- 300
  f <- file.path(.atlas_cache_dir(),
                 paste0(substr(.hash_str(url), 1, 16), ".txt"))
  if (!refresh && ttl > 0 && file.exists(f) &&
      as.numeric(Sys.time() - file.mtime(f), units = "secs") < ttl) {
    txt <- tryCatch(paste(readLines(f, warn = FALSE), collapse = "\n"),
                    error = function(e) NULL)
    if (!is.null(txt) && nzchar(txt)) { .atlas_reg[[url]] <- txt; return(txt) }
  }

  txt <- tryCatch(
    paste(readLines(url, warn = FALSE), collapse = "\n"),
    warning = function(w) stop(sprintf("could not read '%s': %s", url, conditionMessage(w)), call. = FALSE),
    error   = function(e) stop(sprintf("could not read '%s': %s", url, conditionMessage(e)), call. = FALSE))
  .atlas_reg[[url]] <- txt
  if (ttl > 0) tryCatch({
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
    # write-then-rename so a concurrent reader never sees a half-written file
    tmp <- paste0(f, ".", Sys.getpid())
    writeLines(txt, tmp); file.rename(tmp, f)
  }, error = function(e) invisible(NULL))
  txt
}

# tiny, dependency-free digest for cache filenames (not security-sensitive)
.hash_str <- function(x) {
  b <- utf8ToInt(x)
  h1 <- 5381; h2 <- 52711
  for (i in seq_along(b)) {
    h1 <- (h1 * 33 + b[i]) %% 2147483647
    h2 <- (h2 * 31 + b[i] * i) %% 2147483647
  }
  sprintf("%08x%08x", h1, h2)
}

#' Base HTTPS URL of the marine-atlas release tree
#'
#' Path-style, because the bucket name contains dots and so breaks
#' virtual-hosted-style TLS (see [attach_atlas()] for the same constraint).
#'
#' @param bucket S3 URI of the atlas root; `NULL` (the default) = [atlas_bases()]`$atlas`, the one setting
#' @param region S3 region (a foreign bucket only)
#' @return an `https://` base URL with no trailing slash
#' @export
#' @concept version
atlas_base_url <- function(bucket = NULL, region = "us-east-1") {
  if (is.null(bucket)) return(atlas_bases()$atlas)
  store_http(bucket, region)
}

#' The promoted (latest released) atlas version
#'
#' Reads `latest.txt`. Errors if unreachable rather than guessing — see the design
#' note at the top of this file.
#'
#' @param base atlas base URL from [atlas_base_url()]
#' @param refresh re-fetch instead of using the session cache
#' @return a version string, e.g. `"v8"`
#' @export
#' @concept version
atlas_latest <- function(base = atlas_base_url(), refresh = FALSE) {
  v <- trimws(.atlas_fetch(sprintf("%s/latest.txt", base), refresh))
  v <- trimws(strsplit(v, "\n", fixed = TRUE)[[1]][1])
  if (!nzchar(v) || !.is_ver(v))
    stop(sprintf("latest.txt does not name a valid version (got '%s')", v), call. = FALSE)
  v
}

# a version label: v1, v4b, v10 ...  (NOT a free-form string: it becomes a URL path)
.is_ver <- function(x) grepl("^v[0-9]+[a-z]?$", x)

#' The atlas version registry
#'
#' Parses `versions.json`. `status` is one of `released`, `prerelease`, `retired`;
#' anything else is rejected, because an unrecognized status silently becoming
#' "showable" is how a half-built release reaches users.
#'
#' @param base atlas base URL from [atlas_base_url()]
#' @param refresh re-fetch instead of using the session cache
#' @return a data frame with at least `ver` and `status`, newest first
#' @importFrom jsonlite fromJSON
#' @export
#' @concept version
atlas_versions <- function(base = atlas_base_url(), refresh = FALSE) {
  j <- jsonlite::fromJSON(.atlas_fetch(sprintf("%s/versions.json", base), refresh),
                          simplifyDataFrame = TRUE)
  d <- if (is.data.frame(j)) j else j$versions
  if (!is.data.frame(d) || !all(c("ver", "status") %in% names(d)))
    stop("versions.json must hold an array of objects with at least `ver` and `status`", call. = FALSE)
  ok <- c("released", "prerelease", "retired")
  if (any(bad <- !d$status %in% ok))
    stop(sprintf("versions.json has unknown status %s (expected one of %s)",
                 paste(sQuote(unique(d$status[bad])), collapse = ", "),
                 paste(ok, collapse = ", ")), call. = FALSE)
  # `access`: explicit when the registry carries it; DERIVED when it predates the
  # field. Derivation fails closed -- a pre-release is restricted unless the
  # registry says otherwise -- so an old versions.json read by a new app can only
  # ever hide a release, never leak one under review.
  if (!"access" %in% names(d)) d$access <- rep(NA_character_, nrow(d))
  d$access <- as.character(d$access)
  d$access[is.na(d$access) | !nzchar(d$access)] <-
    atlas_access_default(d$status[is.na(d$access) | !nzchar(d$access)])
  if (any(bad <- !d$access %in% .access_ok))
    stop(sprintf("versions.json has unknown access %s (expected one of %s)",
                 paste(sQuote(unique(d$access[bad])), collapse = ", "),
                 paste(.access_ok, collapse = ", ")), call. = FALSE)
  d
}

# who may be shown a version
.access_ok <- c("public", "restricted")

#' Default `access` for a version whose registry row does not say
#'
#' A pre-release is `restricted` (under review; reachable only through the
#' signed-in preview host), everything else is `public`. Used by
#' [atlas_versions()] when `versions.json` predates the `access` field, and by
#' the registry writer to fill the column, so the two cannot disagree.
#'
#' @param status vector of `released` / `prerelease` / `retired`
#' @return character vector of `public` / `restricted`
#' @export
#' @concept version
atlas_access_default <- function(status)
  ifelse(status == "prerelease", "restricted", "public")

#' Which `access` values THIS app instance may show
#'
#' The one place the preview policy lives. The public Shiny Server instance
#' (`MS_PREVIEW` unset) may resolve `public` versions only; the preview instance
#' -- a second Shiny Server `server` block whose wrapper `app.R` sets
#' `MS_PREVIEW=1` and is reachable only through the signed-in
#' `preview.marinesensitivity.org` vhost -- may resolve everything. Enforcement is
#' by *process*, not by a trusted header: Shiny Server OSS opens its own
#' websocket to the R worker, so no proxy header ever reaches `session$request`,
#' and a client-supplied `url_search` could otherwise steer the shared instance
#' to a restricted release.
#'
#' @param preview is this the preview instance? Default reads `MS_PREVIEW`
#' @return character vector to pass as `allow_access` to [atlas_resolve_ver()]
#' @export
#' @concept version
atlas_allow_access <- function(preview = atlas_is_preview())
  if (isTRUE(preview)) .access_ok else "public"

#' Is this process the preview (signed-in) app instance?
#'
#' @return logical scalar: `MS_PREVIEW` is `1`/`true`
#' @export
#' @concept version
atlas_is_preview <- function()
  tolower(trimws(Sys.getenv("MS_PREVIEW", ""))) %in% c("1", "true", "yes")

#' Base URL of the signed-in preview host
#'
#' Where restricted versions are served (apps under `/scores`, `/species`; docs
#' under `/docs/{ver}/`). Overridable via `MS_PREVIEW_URL` for another
#' deployment; no trailing slash.
#'
#' @return a URL string
#' @export
#' @concept version
atlas_preview_url <- function() {
  u <- Sys.getenv("MS_PREVIEW_URL", "")
  if (!nzchar(u)) u <- "https://preview.marinesensitivity.org"   # "" (unset OR blank) -> default
  sub("/+$", "", u)
}

#' Resolve a requested version to a real, published one
#'
#' The single entry point every caller (app URL `?ver=`, report endpoint, notebook)
#' should use. `NULL`/`""`/`"latest"` resolve to [atlas_latest()]; anything else must
#' name a version present in [atlas_versions()]. A **pre-release is never returned
#' for "latest"** — it is reachable only by asking for it by name.
#'
#' A **restricted** version (see [atlas_allow_access()]) is likewise resolvable
#' only when the caller allows it; the public app instance passes
#' `allow_access = "public"` and gets a classed error (`msens_restricted`) it can
#' turn into a "sign in at the preview host" message rather than "unknown
#' version". Library callers (notebooks, the docs CI, the registry writer) keep
#' the permissive default -- restricting is an *instance* decision, not a
#' library one, and the docs CI must be able to render a restricted release for
#' the preview branch.
#'
#' @param ver requested version, or `NULL`/`"latest"`
#' @param base atlas base URL from [atlas_base_url()]
#' @param allow statuses that may be resolved when named explicitly
#' @param allow_access `access` values that may be resolved when named
#'   explicitly; app instances pass [atlas_allow_access()]
#' @param refresh re-fetch the registry instead of using the session cache
#' @return a validated version string
#' @export
#' @concept version
atlas_resolve_ver <- function(ver = NULL, base = atlas_base_url(),
                              allow = c("released", "prerelease", "retired"),
                              allow_access = c("public", "restricted"),
                              refresh = FALSE) {
  if (is.null(ver) || !nzchar(ver <- trimws(as.character(ver)[1])) || identical(ver, "latest"))
    return(atlas_latest(base, refresh))
  if (!.is_ver(ver))
    stop(sprintf("'%s' is not a version label (expected e.g. 'v8', 'v4b', or 'latest')", ver),
         call. = FALSE)
  d <- atlas_versions(base, refresh)
  i <- match(ver, d$ver)
  if (is.na(i))
    stop(sprintf("unknown version '%s'; published: %s", ver,
                 paste(d$ver, collapse = ", ")), call. = FALSE)
  if (!d$status[i] %in% allow)
    stop(sprintf("version '%s' has status '%s', which is not allowed here (allowed: %s)",
                 ver, d$status[i], paste(allow, collapse = ", ")), call. = FALSE)
  if (!d$access[i] %in% allow_access)
    stop(structure(class = c("msens_restricted", "error", "condition"), list(
      message = sprintf(
        "version '%s' is %s and not shown here (allowed access: %s); reviewers sign in at %s",
        ver, d$access[i], paste(allow_access, collapse = ", "), atlas_preview_url()),
      call = NULL, ver = ver, access = d$access[i])))
  ver
}

#' A version's `access` (`public` / `restricted`)
#'
#' @param ver version label (must exist in the registry)
#' @param base atlas base URL from [atlas_base_url()]
#' @param refresh re-fetch instead of using the session cache
#' @return `"public"` or `"restricted"`
#' @export
#' @concept version
atlas_ver_access <- function(ver, base = atlas_base_url(), refresh = FALSE) {
  d <- atlas_versions(base, refresh)
  i <- match(ver, d$ver)
  if (is.na(i)) stop(sprintf("unknown version '%s'", ver), call. = FALSE)
  d$access[i]
}

#' A version's manifest — the contract between a release and the apps
#'
#' `{ver}/manifest.json` declares everything needed to render that version, so the
#' app holds no per-version knowledge and publishing v9 needs no app edit. Required
#' keys are asserted here rather than defaulted: a **missing `capabilities` block
#' must fail loudly**, since defaulting an unknown capability to "supported" makes
#' the app promise a panel the data cannot fill.
#'
#' @param ver version (resolved through [atlas_resolve_ver()] if `NULL`/`"latest"`)
#' @param base atlas base URL from [atlas_base_url()]
#' @param refresh re-fetch instead of using the session cache
#' @return a list, with the resolved version in `$ver`
#' @importFrom jsonlite fromJSON
#' @export
#' @concept version
atlas_manifest <- function(ver = NULL, base = atlas_base_url(), refresh = FALSE) {
  ver <- atlas_resolve_ver(ver, base, refresh = refresh)
  m <- jsonlite::fromJSON(.atlas_fetch(sprintf("%s/%s/manifest.json", base, ver), refresh),
                          simplifyVector = TRUE, simplifyDataFrame = TRUE)
  validate_manifest(m, ver = ver)
}

#' Validate a version manifest
#'
#' Split from [atlas_manifest()] so the publishing notebook asserts the same
#' contract it writes, and the unit tests can exercise it without network.
#'
#' An `app` block is **optional by presence** (like v7.1's `methods`): a manifest
#' without one validates, and one with it is checked against
#' `inst/schema/app_manifest.schema.json`.
#'
#' @param m parsed manifest (list)
#' @param ver expected version, or `NULL` to skip the cross-check
#' @return `m`, invisibly-but-returned (with `$ver` guaranteed)
#' @export
#' @concept version
validate_manifest <- function(m, ver = NULL) {
  if (!is.list(m)) stop("manifest must be an object", call. = FALSE)
  req <- c("ver", "status", "grid_id", "id_field", "capabilities", "tables")
  if (length(miss <- setdiff(req, names(m))))
    stop(sprintf("manifest is missing required key(s): %s", paste(miss, collapse = ", ")),
         call. = FALSE)
  if (!is.list(m$capabilities) || !length(m$capabilities))
    stop("manifest `capabilities` must be a non-empty object; ",
         "an absent capability block would let the app assume every feature is supported",
         call. = FALSE)
  if (!m$id_field %in% c("mdl_seq", "mdl_key"))
    stop(sprintf("manifest `id_field` must be 'mdl_seq' or 'mdl_key' (got '%s')", m$id_field),
         call. = FALSE)
  if (!is.null(ver) && !identical(m$ver, ver))
    stop(sprintf("manifest declares ver '%s' but was fetched as '%s'", m$ver, ver), call. = FALSE)
  # `app` is optional by presence, like v7.1's `methods`: every release published
  # before the browser contract existed has no such key and must still validate.
  if (!is.null(m$app)) validate_manifest_app(m$app)
  m
}

#' Build a version manifest from that release's database
#'
#' Introspects the release rather than being told about it, so a manifest cannot
#' drift from the data it describes. Everything that differs between releases —
#' which model id is public, which tables exist, which metrics are cell-level,
#' which spatial units were scored — is *read*, not assumed.
#'
#' Capabilities are derived from presence, and default to **FALSE**: a release
#' that lacks `cell_model` must not advertise a per-cell species list.
#'
#' @param con open DuckDB connection to that release's database
#' @param ver version label
#' @param status `released`, `prerelease` or `retired`
#' @param access `public` or `restricted`; defaults from `status` via
#'   [atlas_access_default()], and is copied into the manifest so a release
#'   describes its own visibility
#' @param grid_id defaults to [grid_for_ver()]
#' @param base atlas base URL from [atlas_base_url()]
#' @param metrics optional data frame of published metric COGs to merge in
#'   (`metric_key`, `subregion_key`, `cog`, `rescale_min`, `rescale_max`); until
#'   score COGs are published the `score_cogs` capability stays FALSE
#' @param capabilities named logicals overriding the derived ones. Needed
#'   whenever a surface is NOT a table in `con`: v8's `cell_model`, for instance,
#'   is published as a Parquet directory beside the database, so deriving from
#'   `con` alone would advertise `cell_species_list = FALSE` and switch off a
#'   panel that works. Overrides must be justified by checking the RELEASE, not
#'   by optimism.
#' @param zone_tiles named list of `zone_set_key` -> PMTiles URL, attached to
#'   the zones table so an app resolves outlines by VINTAGE instead of a
#'   hardcoded unversioned filename on the file host
#' @param zone_sets the zone-set registry (`data/zone_sets.csv`), used to resolve
#'   `zone_set_key` for a release whose own `zone` table predates that column.
#'   Only v8 stamps `zone_set_key` into the database; v1–v7 record a spatial unit
#'   as `tbl`/`fld` only, so without the registry every historical manifest comes
#'   out with no `zone_set_key` and therefore no `pmtiles` — the app then cannot
#'   draw a single zone outline on any version but the newest.
#' @param extra named list merged into the manifest (e.g. `zone_sets`)
#' @param app the `app` block, or `NULL` (default) for a manifest with **no `app`
#'   key at all**. Give it `capabilities` (a named list of single logicals: `cell`,
#'   `cell_model`, `taxonomy`, `alias`, `pmtiles_s3`) and optionally `built_at` and
#'   `probed`; `schema`, `base` and `boot` are filled in from `ver` and `base`.
#'
#'   **The capabilities are INPUTS.** msens never derives them and never copies them
#'   from `capabilities` above: what a static browser can fetch is a question about
#'   the BUCKET, and only an anonymous HTTPS HEAD answers it. v7 and v7b both
#'   advertise `cell_species_list` because the *server* can read a `cell_model` that
#'   never left the server. The notebook probes with [app_capabilities()] and passes
#'   the result here; see [app_manifest_block()], which builds the same block
#'   standalone.
#' @return a validated manifest list
#' @importFrom DBI dbListTables dbListFields dbGetQuery
#' @importFrom utils modifyList
#' @export
#' @concept version
manifest_build <- function(con, ver, status = "released",
                           access = atlas_access_default(status),
                           grid_id = grid_for_ver(ver), base = atlas_base_url(),
                           metrics = NULL, capabilities = list(),
                           zone_tiles = list(), zone_sets = NULL,
                           extra = list(), app = NULL) {
  tbls <- DBI::dbListTables(con)
  has  <- function(x) x %in% tbls
  http <- sprintf("%s/%s", base, ver)

  # the PUBLIC model id: v8+ mint a stable mdl_key; v1-v7 only ever had the
  # autoincrement mdl_seq, which renumbers per rebuild (hence the crosswalk)
  id_field <- if (has("model") && "mdl_key" %in% DBI::dbListFields(con, "model"))
    "mdl_key" else "mdl_seq"

  want <- c("cell", "taxon", "model", "model_asset", "metric", "cell_metric",
            "zone", "zone_cell", "zone_metric", "zone_taxon", "dataset",
            "taxon_model", "listing", "native_asset",
            "taxon_denom", "release_method")   # v10+: the share denominators and the methods-as-data table
  tables <- stats::setNames(
    as.list(sprintf("%s/tables/%s.parquet", http, intersect(want, tbls))),
    intersect(want, tbls))

  # cell-level metrics only: zone-only metrics (ecoregion min/max) never rasterize
  met <- if (has("metric") && has("cell_metric"))
    DBI::dbGetQuery(con,
      "SELECT m.metric_key, m.description
         FROM metric m
        WHERE m.metric_seq IN (SELECT DISTINCT metric_seq FROM cell_metric)
        ORDER BY m.metric_seq") else data.frame()
  if (!is.null(metrics) && nrow(met))
    met <- merge(met, metrics, by = "metric_key", all.x = TRUE)

  # short label, backfilled -- NEVER overwritten. `metrics$label` (a curated
  # layers_{ver}.csv's `layer` column, when the caller supplies one) is the app's
  # SHORT legend/picker text; a release with none, or one whose curation left a
  # cell-scored key unlabelled, gets `.metric_short_label()`'s canonical wording
  # instead of the bare metric_key fragment ("score" for the composite before this).
  # ONE implementation (`.metrics_backfill_labels()`, app_bundle.R), shared with the
  # exported manifest_labels_backfill() so a release-side patch of an ALREADY
  # PUBLISHED manifest.json applies the identical rule.
  # the release's own component names: v11 (`release_method` components_labels = "v11") publishes
  # Flora / Productivity, every earlier release Primary Producers / Primary productivity
  met <- .metrics_backfill_labels(met, v11 = .release_components_v11(con))

  # zone_set_key when the release carries it, so the app can resolve each spatial
  # unit's PMTiles by vintage rather than a hardcoded, unversioned filename
  has_zsk <- has("zone") && "zone_set_key" %in% DBI::dbListFields(con, "zone")
  # ORDER BY fld, tbl -- fully deterministic. `ORDER BY 3` (fld alone) left the row
  # order of two tables under one fld to the engine, and it really does vary:
  # load_all() on the source tree and the installed package, same commit, gave
  # v2's subregion rows in opposite orders.
  zones <- if (has("zone"))
    DBI::dbGetQuery(con, if (has_zsk)
      "SELECT zone_set_key, tbl, fld, count(*) n FROM zone GROUP BY 1,2,3 ORDER BY fld, tbl"
      else "SELECT tbl, fld, count(*) n FROM zone GROUP BY 1,2 ORDER BY fld, tbl") else data.frame()
  # A release that predates the column gets its zone_set_key from the registry,
  # matched on (zone_type, this version). Without this only v8 -- the one release
  # that stamps the column into its own `zone` table -- ever carried zone tiles.
  if (nrow(zones) && !("zone_set_key" %in% names(zones)) && !is.null(zone_sets))
    zones$zone_set_key <- zone_set_resolve(ver, zones$fld, zone_sets)

  # One row per SPATIAL UNIT, not per source table. v2 and v3 each carry two
  # subregion tables under one `fld` (a legacy of synthesising subregions per
  # release), which both resolve to the same canonical vintage -- so the manifest
  # listed subregion twice and an app keying its picker on the manifest would offer
  # the same choice twice.
  #
  # Collapse on zone_set_key keeping the largest `n` -- and STOP on a tie. v2's two
  # subregion tables both have n = 4, so `!duplicated()` broke the tie by whichever
  # row the engine returned first: the source tree and the installed package, at the
  # same commit, produced DIFFERENT manifests, and the bundle built from the loser
  # published `USA` with 9,792 taxa where the published manifest's table has 17,307.
  # A silent, nondeterministic tie-break is worse than an error, and round 6's "two
  # rows for one field" stop never fired because this had already collapsed them.
  if (nrow(zones) && "zone_set_key" %in% names(zones)) {
    zones <- zones[order(zones$fld, zones$tbl), , drop = FALSE]
    keep <- rep(TRUE, nrow(zones))
    for (zk in unique(zones$zone_set_key[!is.na(zones$zone_set_key)])) {
      i <- which(zones$zone_set_key == zk)
      if (length(i) < 2L) next
      n <- as.numeric(zones$n[i])
      best <- i[n == max(n)]
      if (length(best) > 1L) {
        # the registry may still decide it: a `source` basename matching exactly one
        src <- if (!is.null(zone_sets) && "source" %in% names(zone_sets))
          sub("[.][^.]*$", "", basename(as.character(zone_sets$source))) else character()
        hit <- best[zones$tbl[best] %in% src]
        if (length(hit) == 1L) best <- hit else
          stop(sprintf(paste0(
            "zone set `%s` (%s) is served by %d tables with the same %d zones: %s.\n",
            "  Nothing here can choose between them, and picking one silently made ",
            "the manifest depend on engine row order -- the same commit gave ",
            "different answers from the source tree and the installed package.\n",
            "  Pass `zone_sets` (a `source` naming one of them), or fix the release."),
            zk, zones$fld[i][1], length(best), max(n),
            paste(zones$tbl[best], collapse = ", ")), call. = FALSE)
      }
      keep[setdiff(i, best[1])] <- FALSE
    }
    zones <- zones[keep, , drop = FALSE]
    zones <- zones[order(zones$fld, zones$tbl), , drop = FALSE]
    rownames(zones) <- NULL
  }

  if (nrow(zones) && length(zone_tiles) && "zone_set_key" %in% names(zones))
    zones$pmtiles <- unname(unlist(zone_tiles[zones$zone_set_key])[zones$zone_set_key])

  caps <- list(
    cell_species_list     = has("cell_model"),
    native_representation = has("native_asset"),
    programareas          = nrow(zones) > 0 && "programarea_key" %in% zones$fld,
    planareas             = nrow(zones) > 0 && "planarea_key"    %in% zones$fld,
    zone_taxon            = has("zone_taxon"),
    score_cogs            = !is.null(metrics) && nrow(met) > 0 && !all(is.na(met$cog)))

  if (length(capabilities)) {
    if (is.null(names(capabilities)) || !all(nzchar(names(capabilities))))
      stop("`capabilities` must be a NAMED list", call. = FALSE)
    if (!all(vapply(capabilities, function(x) is.logical(x) && length(x) == 1, logical(1))))
      stop("`capabilities` values must be single logicals", call. = FALSE)
    caps <- utils::modifyList(caps, capabilities)
  }

  if (!access %in% .access_ok)
    stop(sprintf("`access` must be one of %s (got '%s')",
                 paste(.access_ok, collapse = ", "), access), call. = FALSE)
  m <- c(list(ver = ver, status = status, access = access,
              grid_id = grid_id, id_field = id_field,
              capabilities = caps, tables = tables,
              metrics = met, zones = zones), extra)
  # `app` is OPTIONAL: v9's manifest comes from build_version_manifest.qmd and
  # v1-v7b's from backfill_versions.qmd through `extra =`, and a release whose
  # bundle has not been published yet must carry no `app` key rather than an empty
  # one that an app would read as "nothing is available".
  if (!is.null(app)) m$app <- .manifest_app_block(app, ver, base)
  validate_manifest(m, ver = ver)
}

# Normalise and check the `app` block. Kept beside manifest_build() rather than in
# app_bundle.R so a manifest can be built on a machine that never runs a bundle.
.manifest_app_block <- function(app, ver, base) {
  if (!is.list(app))
    stop("`app` must be a list with a `capabilities` element", call. = FALSE)
  caps <- app$capabilities
  if (!is.list(caps) || !length(caps) || is.null(names(caps)) || !all(nzchar(names(caps))))
    stop("`app$capabilities` must be a NON-EMPTY NAMED list of single logicals; ",
         "they are PROBED by the notebook (anonymous HTTPS HEAD), never derived here",
         call. = FALSE)
  if (!all(vapply(caps, function(x) is.logical(x) && length(x) == 1L && !is.na(x),
                  logical(1))))
    stop("`app$capabilities` values must be single non-NA logicals; ",
         "an unknown capability is FALSE, never absent and never NA", call. = FALSE)
  # a capability retired in a later msens is DROPPED from a manifest built before it, never an error:
  # this validates every manifest a READER opens (atlas_manifest()), and 0.56.0's strict list broke
  # reading all nine published manifests (docs CI 2026-10-07; pmtiles_s3 retired, probed path pruned)
  retired <- c("pmtiles_s3")
  caps <- caps[setdiff(names(caps), retired)]
  want <- c("cell", "cell_model", "taxonomy", "alias")
  if (length(miss <- setdiff(want, names(caps))))
    stop(sprintf("`app$capabilities` is missing: %s", paste(miss, collapse = ", ")),
         call. = FALSE)
  if (length(extra <- setdiff(names(caps), want)))
    stop(sprintf("`app$capabilities` has unknown key(s): %s (known: %s)",
                 paste(extra, collapse = ", "), paste(want, collapse = ", ")),
         call. = FALSE)
  out <- list(
    schema   = if (is.null(app$schema)) 1L else as.integer(app$schema),
    base     = sprintf("%s/%s/app", base, ver),
    boot     = sprintf("%s/%s/app/boot.json", base, ver),
    built_at = app$built_at %||%
      format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    capabilities = caps)
  if (!is.null(app$probed)) out$probed <- app$probed
  out
}

#' Validate a manifest's `app` block against `inst/schema/app_manifest.schema.json`
#'
#' Split out so [validate_manifest()] can call it only when the key is present: most
#' releases have no `app` block, and their manifests must keep validating.
#'
#' @param app the `app` block
#' @return `app`, invisibly; errors with the failing JSON pointers
#' @export
#' @concept version
validate_manifest_app <- function(app) {
  if (!requireNamespace("jsonvalidate", quietly = TRUE)) {
    # a machine without the validator still gets the structural checks
    .manifest_app_block(app, "v0", "https://example.invalid")
    return(invisible(app))
  }
  app_validate(app, "manifest", "manifest$app")
}

#' Does this version support a named capability?
#'
#' Unknown capabilities are `FALSE`, never `TRUE` — the app must not offer a panel
#' a release never declared.
#'
#' @param m manifest from [atlas_manifest()]
#' @param what capability name, e.g. `"cell_species_list"`
#' @return logical scalar
#' @export
#' @concept version
manifest_can <- function(m, what) isTRUE(m$capabilities[[what]])
