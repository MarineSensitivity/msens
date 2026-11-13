# storage_host.R — ONE setting for where the published atlas lives (R2 migration, 2026-11) ----
#
# Every reader and URL builder of the package derives from [atlas_bases()]'s `store` (the HTTPS front
# door) and from [atlas_bucket()] (the `s3://` URI the S3 API side still needs: `aws s3 ls`, httpfs
# globs). The default store is the storage host (flipped 0.70.0, 2026-11-13); `MSENS_STORE_BASE` /
# `MSENS_STORE_BUCKET` (or the `msens.atlas_bases` / `msens.atlas_bucket` options) move a single
# session. Listings no longer need credentials once the store is the storage host: the Worker answers a
# folder URL with JSON ([storage_list()]), which S3 never did (anonymous ListBucket is denied).

#' The `s3://` URI of the store bucket
#'
#' For the S3-API callers (`aws s3 ls`, DuckDB httpfs globs); HTTPS readers use [atlas_bases()]`$store`.
#' `MSENS_STORE_BUCKET` or `options(msens.atlas_bucket = )` override the default.
#'
#' @return a single `s3://bucket` string with no trailing slash
#' @export
#' @concept urls
atlas_bucket <- function() {
  b <- getOption("msens.atlas_bucket", Sys.getenv("MSENS_STORE_BUCKET", "s3://oceanmetrics.io-public"))
  stopifnot("the store bucket is one `s3://` URI" = is.character(b), length(b) == 1, grepl("^s3://[^/]+", b))
  sub("/+$", "", b)
}

#' Is a base URL the S3 origin (no anonymous listing) rather than the storage host?
#' @keywords internal
.is_s3_origin <- function(base) grepl("amazonaws\\.com", base, fixed = FALSE)

#' Map an `s3://` atlas path to its HTTPS URL on the store
#'
#' The bucket of [atlas_bucket()] maps to [atlas_bases()]`$store`; any other bucket keeps the
#' path-style S3 form (the dotted bucket name breaks virtual-hosted TLS).
#'
#' @param path an `s3://bucket/key` string (or already `https://`, returned unchanged)
#' @param region S3 region for a foreign bucket
#' @return an `https://` URL
#' @export
#' @concept urls
store_http <- function(path, region = "us-east-1") {
  if (!grepl("^s3://", path)) return(path)
  b <- atlas_bucket()
  if (startsWith(path, b)) return(paste0(atlas_bases()$store, substring(path, nchar(b) + 1)))
  sub("^s3://", sprintf("https://s3.%s.amazonaws.com/", region), path)
}

#' List the objects under a prefix of the store
#'
#' On the storage host the Worker answers a folder URL with JSON (`Accept: application/json`:
#' `prefix`, `folders`, `objects[key,size,uploaded,etag]`, `cursor`), paged by `?cursor=`; a
#' recursive listing walks `folders`. On the S3 origin (no anonymous listing) it falls back to
#' `aws s3 ls --recursive` with the host's credentials. Either way the result is the same shape.
#'
#' @param prefix key prefix, e.g. `"marine-atlas/cog/global05/"` (a trailing slash is added)
#' @param base the store's HTTPS base ([atlas_bases()]`$store`)
#' @param recursive descend into sub-folders
#' @param fetch for tests: `function(url) -> parsed JSON list`; default GETs with httr2
#' @param aws path to the `aws` CLI (S3 origin only)
#' @return data frame `key`, `size` (bytes), `uploaded` (character, `NA` on S3), `etag` (`NA` on S3)
#' @export
#' @concept storage
storage_list <- function(prefix, base = atlas_bases()$store, recursive = TRUE, fetch = NULL, aws = "aws")
  storage_list_real(prefix, base = base, recursive = recursive, fetch = fetch, aws = aws)

#' @keywords internal
storage_list_real <- function(prefix, base, recursive = TRUE, fetch = NULL, aws = "aws") {
  prefix <- sub("^/+", "", prefix); if (nzchar(prefix) && !endsWith(prefix, "/")) prefix <- paste0(prefix, "/")
  empty <- data.frame(key = character(), size = numeric(), uploaded = character(), etag = character(),
                      stringsAsFactors = FALSE)
  if (.is_s3_origin(base)) {
    d <- s3_list_all(atlas_bucket(), sub("/+$", "", prefix), aws = aws)   # s3_list_all adds the slash itself
    if (!nrow(d)) return(empty)
    return(data.frame(key = d$key, size = d$size, uploaded = NA_character_, etag = NA_character_,
                      stringsAsFactors = FALSE))
  }
  if (is.null(fetch)) fetch <- function(url) {
    r <- httr2::req_perform(httr2::req_headers(httr2::request(url), Accept = "application/json"))
    ct <- httr2::resp_content_type(r)
    if (!grepl("json", ct))   # a stored index.html page answers a folder URL ahead of the JSON listing
      stop(sprintf("%s answered %s, not a JSON listing: a stored index.html object stands in front of this folder (the storage-index pages); list it with `aws` while it does, or remove the page", url, ct), call. = FALSE)
    httr2::resp_body_json(r)
  }
  rows <- list(); todo <- prefix
  while (length(todo)) {
    p <- todo[1]; todo <- todo[-1]; cursor <- NULL
    repeat {
      url <- paste0(sub("/+$", "", base), "/", p, if (!is.null(cursor)) paste0("?cursor=", utils::URLencode(cursor, reserved = TRUE)))
      j <- tryCatch(fetch(url), error = function(e) {
        if (grepl("404", conditionMessage(e))) NULL else stop(e)
      })
      if (is.null(j)) break                                   # an empty folder is 404
      objs <- j$objects
      if (length(objs)) rows[[length(rows) + 1]] <- data.frame(
        key = vapply(objs, function(o) o$key, ""), size = vapply(objs, function(o) as.numeric(o$size), 0),
        uploaded = vapply(objs, function(o) if (is.null(o$uploaded)) NA_character_ else o$uploaded, ""),
        etag = vapply(objs, function(o) if (is.null(o$etag)) NA_character_ else o$etag, ""), stringsAsFactors = FALSE)
      if (recursive && length(j$folders)) todo <- c(todo, paste0(p, unlist(j$folders)))
      cursor <- j$cursor
      if (is.null(cursor) || !nzchar(cursor)) break
    }
  }
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows); out[order(out$key), , drop = FALSE]
}

# the hashes of a store class, from either listing path
.store_hashes <- function(prefix, pattern, bucket, aws) {
  base <- atlas_bases()$store
  keys <- if (.is_s3_origin(base) || !startsWith(bucket, atlas_bucket())) {   # a foreign bucket has no host listing
    pre <- paste0(bucket, "/", prefix)
    out <- suppressWarnings(system2(aws, c("s3", "ls", "--recursive", shQuote(pre)), stdout = TRUE, stderr = TRUE))
    # `aws s3 ls` exits 1 with NO output when the prefix does not exist yet (an empty store, not a failure)
    txt <- out[nzchar(trimws(out))]
    if (!is.null(attr(out, "status")) && attr(out, "status") != 0) {
      if (length(txt)) stop(sprintf("listing '%s' failed: %s", pre, paste(utils::tail(txt, 3), collapse = " ")), call. = FALSE)
      return(character())
    }
    sub("^.*\\s+", "", out[nzchar(out)])
  } else storage_list(sub("^s3://[^/]+/", "", paste0(bucket, "/", prefix)), base = base)$key
  keys <- keys[grepl(pattern, keys)]
  unique(sub("\\.[^.]*$", "", basename(keys)))
}
