# storage_host.R — ONE setting for where the published atlas lives (R2 migration, 2026-11) ----
#
# Every reader and URL builder of the package derives from [atlas_bases()]'s `store` (the HTTPS front
# door, `https://storage.oceanmetrics.io`: a Cloudflare Worker over R2). `MSENS_STORE_BASE` (or the
# `msens.atlas_bases` option) moves a single session. Listings need no credentials: the Worker answers
# a folder URL with JSON ([storage_list()]). Since 0.73.0 nothing in the package calls the `aws` CLI or
# names the retired AWS bucket as a default: the store is R2 only. The S3-compatible API of R2
# ([atlas_bucket()], an `s3://` URI plus an endpoint) is an explicit opt-in ([attach_atlas()]`(bucket = )`),
# and the R2 remote of `rclone` is an optional faster path for recursive listings ([store_rclone()]).

# the name and origin the store had on AWS until its retirement (2026-12). kept ONLY so that an `s3://`
# path written before the move (workflows' `s3_atlas`, old manifests) still maps to the storage host in
# store_http(), and so that url_audit() still recognises a pointer that names the retired origin. nothing
# reads or lists them. remove once no caller passes the old name and no published pointer carries it.
STORE_BUCKET_RETIRED <- "s3://oceanmetrics.io-public"
STORE_ORIGIN_RETIRED <- "https://s3.us-east-1.amazonaws.com/oceanmetrics.io-public"

#' The `s3://` URI of the store bucket (the S3-compatible API of R2)
#'
#' Only the opt-in S3-API callers use it ([attach_atlas()]`(bucket = )`, an `rclone` remote); every
#' default reader goes through HTTPS, [atlas_bases()]`$store`. `MSENS_STORE_BUCKET` or
#' `options(msens.atlas_bucket = )` override the default, the R2 bucket `oceanmetrics-io-public-enam`.
#' The bucket the store had on AWS is retired and is no longer a default of anything.
#'
#' @return a single `s3://bucket` string with no trailing slash
#' @export
#' @concept urls
atlas_bucket <- function() {
  b <- getOption("msens.atlas_bucket", Sys.getenv("MSENS_STORE_BUCKET", "s3://oceanmetrics-io-public-enam"))
  stopifnot("the store bucket is one `s3://` URI" = is.character(b), length(b) == 1, grepl("^s3://[^/]+", b))
  sub("/+$", "", b)
}

#' Map an `s3://` atlas path to its HTTPS URL on the store
#'
#' The bucket of [atlas_bucket()] maps to [atlas_bases()]`$store`, and so does the retired AWS name of
#' the same store (paths written before the move to R2 still carry it). Any other bucket is somebody
#' else's and keeps the path-style AWS form.
#'
#' @param path an `s3://bucket/key` string (or already `https://`, returned unchanged)
#' @param region S3 region for a foreign bucket
#' @return an `https://` URL
#' @export
#' @concept urls
store_http <- function(path, region = "us-east-1") {
  if (!grepl("^s3://", path)) return(path)
  for (b in unique(c(atlas_bucket(), STORE_BUCKET_RETIRED)))
    if (identical(path, b) || startsWith(path, paste0(b, "/")))
      return(paste0(atlas_bases()$store, substring(path, nchar(b) + 1)))
  sub("^s3://", sprintf("https://s3.%s.amazonaws.com/", region), path)   # a foreign (AWS) bucket, never ours
}

#' The `rclone` remote of the store, when this machine has one
#'
#' A recursive listing through the storage host costs one request per folder (the Worker lists one
#' level at a time), which is thousands of requests for a Hive-partitioned tree. A machine that
#' publishes holds an `rclone` remote of the R2 bucket (the Ocean Metrics wrapper
#' `~/.config/oceanmetrics/rclone-r2.sh`, the one `om-publish` writes through), and one `rclone lsf -R`
#' lists the same tree in seconds. This finds it; [storage_list()] uses it when present.
#'
#' The binary is `options(msens.rclone = )`, else `MSENS_RCLONE`, else `OM_RCLONE`, else the wrapper's
#' default path; the remote is `options(msens.store_remote = )`, else `MSENS_STORE_REMOTE`, else
#' `r2:<bucket of atlas_bucket()>`.
#'
#' @return `NULL` when no usable binary exists, else a list with `bin` and `remote` (no trailing slash)
#' @export
#' @concept storage
store_rclone <- function() {
  bin <- getOption("msens.rclone", Sys.getenv("MSENS_RCLONE", Sys.getenv("OM_RCLONE", "~/.config/oceanmetrics/rclone-r2.sh")))
  if (!is.character(bin) || length(bin) != 1 || !nzchar(bin)) return(NULL)
  bin <- path.expand(bin)
  if (!file.exists(bin) && !nzchar(Sys.which(bin))) return(NULL)
  remote <- getOption("msens.store_remote", Sys.getenv("MSENS_STORE_REMOTE", paste0("r2:", sub("^s3://", "", atlas_bucket()))))
  stopifnot("the store remote is one `remote:bucket` string" = is.character(remote) && length(remote) == 1 && grepl("^[^:/]+:.+", remote))
  list(bin = bin, remote = sub("/+$", "", remote))
}

# which listing path: "host" (the Worker's JSON), "rclone" (the R2 remote), or "auto" (rclone when it can)
.storage_list_via <- function() {
  v <- getOption("msens.storage_list", Sys.getenv("MSENS_STORAGE_LIST", "auto"))
  stopifnot("`msens.storage_list` / MSENS_STORAGE_LIST is auto, host or rclone" = v %in% c("auto", "host", "rclone"))
  v
}

#' List the objects under a prefix of the store
#'
#' Two paths, one result shape, and neither touches AWS:
#'
#' * **host** (works everywhere, no credentials): the Worker answers a folder URL with JSON
#'   (`Accept: application/json`: `prefix`, `folders`, `objects[key,size,uploaded,etag]`, `cursor`), one
#'   level at a time, at most 1,000 entries a page, paged by `?cursor=`. The Worker has no recursive
#'   listing, so recursion is done here: one request per folder, paced (`pace` seconds apart, about ten
#'   a second by default, under the Worker's anonymous rate tier) and retried on `429` and `5xx` with the
#'   server's `Retry-After`. An empty folder is a 404 and lists as nothing.
#' * **rclone** (a publishing machine, see [store_rclone()]): one `rclone lsf` of the R2 remote. It is
#'   read-only, sees restricted prefixes the host hides from anonymous readers, and gives no `etag`.
#'
#' `via = "auto"` (the default; `MSENS_STORAGE_LIST` or `options(msens.storage_list = )` change it) takes
#' rclone for a recursive listing of the configured store when the machine has the remote, and the host
#' otherwise. A prefix that does not exist lists as zero rows on both paths.
#'
#' @param prefix key prefix, e.g. `"marine-atlas/cog/global05/"` (a trailing slash is added)
#' @param base the store's HTTPS base ([atlas_bases()]`$store`)
#' @param recursive descend into sub-folders
#' @param fetch for tests: `function(url) -> parsed JSON list` (forces the host path); default GETs with httr2
#' @param via `"auto"`, `"host"` or `"rclone"`
#' @param pace seconds between two requests of the host path
#' @param rclone the remote from [store_rclone()] (`NULL`: none)
#' @param run for tests: `function(bin, args) -> lines with attribute status`; default `system2()`
#' @return data frame `key`, `size` (bytes), `uploaded` (character) and `etag` (`NA` on the rclone path),
#'   sorted by `key`
#' @export
#' @concept storage
storage_list <- function(prefix, base = atlas_bases()$store, recursive = TRUE, fetch = NULL,
                         via = .storage_list_via(), pace = 0.1, rclone = store_rclone(), run = NULL) {
  via <- match.arg(via, c("auto", "host", "rclone"))
  if (via == "auto")
    via <- if (is.null(fetch) && recursive && !is.null(rclone) &&
               identical(sub("/+$", "", base), atlas_bases()$store)) "rclone" else "host"
  if (via == "rclone") {
    if (is.null(rclone)) stop("no rclone remote of the store on this machine (see store_rclone()); list with via = \"host\"", call. = FALSE)
    return(storage_list_rclone(prefix, rclone = rclone, recursive = recursive, run = run))
  }
  storage_list_real(prefix, base = base, recursive = recursive, fetch = fetch, pace = pace)
}

.storage_empty <- function() data.frame(key = character(), size = numeric(), uploaded = character(), etag = character(),
                                        stringsAsFactors = FALSE)
.storage_prefix <- function(prefix) {
  prefix <- sub("^/+", "", prefix)
  if (nzchar(prefix) && !endsWith(prefix, "/")) prefix <- paste0(prefix, "/")
  prefix
}

# one GET of a listing URL. an HTTP status is data here, never an R error: the retry rule is .storage_fetch()'s
.storage_get <- function(url) {
  r <- httr2::request(url) |>
    httr2::req_headers(Accept = "application/json") |>
    httr2::req_user_agent("msens storage_list") |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
  list(status = httr2::resp_status(r), type = httr2::resp_header(r, "Content-Type"),
       retry_after = suppressWarnings(as.numeric(httr2::resp_header(r, "Retry-After"))),
       json = function() httr2::resp_body_json(r))
}
.storage_wait <- function(seconds) Sys.sleep(seconds)

# the default fetch of the host path: one JSON listing page. a 429 (the Worker's anonymous rate tier) or a
# transient 5xx is retried, waiting the server's Retry-After when it gives one, else 2, 4, 8 ... seconds (60 at most).
# a 400 on a `?cursor=` page is transient too: the Worker answers `bad_cursor` for ANY failure of the bucket listing
# behind a cursor, and the same cursor answers a moment later (seen 2026-12-03 on page 18 of v8's model_cell)
.storage_fetch <- function(url, tries = 6L) {
  for (i in seq_len(tries)) {
    r <- .storage_get(url)
    if (!(r$status %in% c(408L, 429L, 500L, 502L, 503L, 504L) || (r$status == 400L && grepl("?cursor=", url, fixed = TRUE)))) break
    if (i == tries) stop(sprintf("HTTP %s from %s after %d tries", r$status, url, tries), call. = FALSE)
    .storage_wait(if (length(r$retry_after) == 1 && is.finite(r$retry_after)) min(max(r$retry_after, 0), 60) else min(60, 2^i))
  }
  if (r$status >= 400L) stop(sprintf("HTTP %s from %s", r$status, url), call. = FALSE)
  if (is.null(r$type) || !grepl("json", r$type))   # a stored index.html object answers a folder URL ahead of the JSON listing
    stop(sprintf("%s answered %s, not a JSON listing: a stored index.html object stands in front of this folder; list it with via = \"rclone\" on a publishing machine, or remove the page",
                 url, if (is.null(r$type)) "no content type" else r$type), call. = FALSE)
  r$json()
}

# every page of ONE folder: its objects and the names of its sub-folders. a 404 is an empty folder (NULL)
.storage_folder <- function(url, fetch, pace, state) {
  objs <- list(); folders <- character(); cursor <- NULL; found <- FALSE
  repeat {
    if (state$n > 0 && pace > 0) Sys.sleep(pace)
    state$n <- state$n + 1L
    u <- paste0(url, if (!is.null(cursor)) paste0("?cursor=", utils::URLencode(cursor, reserved = TRUE)))
    j <- tryCatch(fetch(u), error = function(e) {
      if (grepl("^HTTP 404( |$)", conditionMessage(e))) NULL else stop(e)
    })
    if (is.null(j)) break
    found <- TRUE
    if (length(j$objects)) objs <- c(objs, j$objects)
    if (length(j$folders)) { fd <- unlist(j$folders); folders <- c(folders, fd[grepl("^[^/]+/$", fd)]) }   # one level down, by name
    cursor <- j$cursor
    if (is.null(cursor) || !nzchar(cursor)) break
  }
  if (!found) return(NULL)
  list(objects = objs, folders = folders)
}

#' @keywords internal
storage_list_real <- function(prefix, base, recursive = TRUE, fetch = NULL, pace = 0.1) {
  prefix <- .storage_prefix(prefix)
  if (is.null(fetch)) fetch <- .storage_fetch
  state <- new.env(); state$n <- 0L
  rows <- list(); todo <- prefix
  while (length(todo)) {
    p <- todo[1]; todo <- todo[-1]
    f <- .storage_folder(paste0(sub("/+$", "", base), "/", p), fetch, pace, state)
    if (is.null(f)) next                                    # an empty folder is 404
    objs <- f$objects
    if (length(objs)) rows[[length(rows) + 1]] <- data.frame(
      key = vapply(objs, function(o) o$key, ""), size = vapply(objs, function(o) as.numeric(o$size), 0),
      uploaded = vapply(objs, function(o) if (is.null(o$uploaded)) NA_character_ else o$uploaded, ""),
      etag = vapply(objs, function(o) if (is.null(o$etag)) NA_character_ else o$etag, ""), stringsAsFactors = FALSE)
    if (recursive && length(f$folders)) todo <- c(todo, paste0(p, f$folders))
  }
  if (!length(rows)) return(.storage_empty())
  out <- do.call(rbind, rows); out <- out[order(out$key), , drop = FALSE]; rownames(out) <- NULL
  out
}

#' The sub-folders of one folder of the store
#'
#' One level of the storage host's JSON listing, every page of it: the names a Hive-partitioned tree is
#' made of (`mdl_id=123/`), at a thousand a request rather than one request each.
#'
#' @param prefix key prefix of the folder, e.g. `"marine-atlas/v11/serve/model_cell/"`
#' @inheritParams storage_list
#' @return character vector of folder names relative to `prefix`, each ending in `/`; none for a
#'   folder that does not exist
#' @export
#' @concept storage
storage_folders <- function(prefix, base = atlas_bases()$store, fetch = NULL, pace = 0.1) {
  if (is.null(fetch)) fetch <- .storage_fetch
  state <- new.env(); state$n <- 0L
  f <- .storage_folder(paste0(sub("/+$", "", base), "/", .storage_prefix(prefix)), fetch, pace, state)
  if (is.null(f)) character() else sort(unique(f$folders))
}

#' @keywords internal
storage_list_rclone <- function(prefix, rclone = store_rclone(), recursive = TRUE, run = NULL) {
  prefix <- .storage_prefix(prefix)
  if (is.null(run)) run <- function(bin, args) suppressWarnings(system2(bin, args, stdout = TRUE, stderr = TRUE))
  # --use-server-modtime: the listing's own time, so no HEAD per object; lsf never writes
  args <- c("lsf", "--files-only", "--format", "pst", "--separator", shQuote("\t"), "--time-format", "RFC3339",
            "--use-server-modtime", if (recursive) "-R", shQuote(paste0(rclone$remote, "/", prefix)))
  out <- run(rclone$bin, args)
  st  <- attr(out, "status"); if (is.null(st)) st <- 0L
  txt <- out[nzchar(trimws(out))]
  if (st == 3L) return(.storage_empty())                    # rclone: "directory not found" is an empty prefix
  if (st != 0L) stop(sprintf("rclone lsf %s/%s failed (exit %s): %s", rclone$remote, prefix, st,
                             paste(utils::tail(txt, 3), collapse = " ")), call. = FALSE)
  p  <- strsplit(txt, "\t", fixed = TRUE)
  ok <- vapply(p, length, integer(1)) == 3L
  if (!any(ok)) return(.storage_empty())
  out <- data.frame(key  = paste0(prefix, vapply(p[ok], `[`, "", 1)), size = as.numeric(vapply(p[ok], `[`, "", 2)),
                    uploaded = vapply(p[ok], `[`, "", 3), etag = NA_character_, stringsAsFactors = FALSE)
  out <- out[order(out$key), , drop = FALSE]; rownames(out) <- NULL
  out
}

# the hashes of a store class: the file stems under `root`/`prefix` whose key matches `pattern`
.store_hashes <- function(prefix, pattern, root = "marine-atlas", base = atlas_bases()$store) {
  keys <- storage_list(paste0(sub("/+$", "", root), "/", prefix), base = base)$key
  keys <- keys[grepl(pattern, keys)]
  unique(sub("\\.[^.]*$", "", basename(keys)))
}
