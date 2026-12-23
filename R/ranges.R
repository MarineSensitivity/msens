# range polygons -> checked per-species products, versioned by the content of their source ----
#
# One engine for every expert-range source (IUCN Red List, BirdLife, FAO). The ingest notebooks choose the species;
# everything that turns a species' polygons into files, and every check on them, is here and tested (test-ranges.R).
#
#   ranges_index()   one read of the source: counts and a fingerprint per species
#   range_build()    one species -> range/ (GeoParquet), cell/ and run/ (Parquet), pmtiles/, check/
#   ranges_build()   all of them in parallel; a species whose fingerprint is already in the store costs nothing
#   ranges_db()      the pixels of a release in one DuckDB

# raise when the products of an UNCHANGED source would change (a cell rule, a column, a tile setting): it is part of
# every key, so all species are rebuilt once and the old files stay readable for the releases that name them
.range_recipe <- "1"
.range_dirs   <- c(range = "parquet", cell = "parquet", run = "parquet", pmtiles = "pmtiles", check = "parquet")

.range_con <- function(ext = character(), threads = NULL) {
  con <- DBI::dbConnect(duckdb::duckdb())
  if (!is.null(threads)) DBI::dbExecute(con, paste("SET threads =", threads))
  for (e in ext) tryCatch(DBI::dbExecute(con, paste("LOAD", e)),
                          error = function(err) { DBI::dbExecute(con, paste("INSTALL", e)); DBI::dbExecute(con, paste("LOAD", e)) })
  con
}
.sq <- function(x) paste0("'", gsub("'", "''", x), "'")

#' Inventory and fingerprint every species of range GeoPackages
#'
#' The initial read that every later count is compared with, and the version of each species' source. `fp` is a hash of
#' the attributes and coordinates of all of a species' features: it changes when any of them changes, and does not
#' change when a file is downloaded again or its features are reordered.
#'
#' @param gpkg paths of GeoPackages with one `layer` each
#' @param layer,id_col,name_col the layer, its integer species id, its scientific name
#' @param skip columns that identify a row or derive from the geometry, left out of the fingerprint
#' @param recipe version of the build rules, folded into `key`
#' @return a tibble, one row per file and species: `gpkg, layer, id_col, id, sci_name, fid_min, fid_max, n_feat, n_polygon,
#'   n_point, n_other, n_bytes, fp, key`
#' @export
#' @concept ranges
ranges_index <- function(gpkg, layer, id_col, name_col = "sci_name",
                         skip = c("fid", "geom", "OBJECTID", "Shape_Length", "Shape_Area"), recipe = .range_recipe) {
  con <- .range_con("sqlite"); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  one <- function(f) {
    f <- normalizePath(f, mustWork = TRUE)
    DBI::dbExecute(con, sprintf("ATTACH %s AS src (TYPE sqlite, READ_ONLY)", .sq(f)))
    on.exit(DBI::dbExecute(con, "DETACH src"), add = TRUE)
    cols <- DBI::dbGetQuery(con, sprintf('DESCRIBE src."%s"', layer))$column_name
    stopifnot("the layer lacks the id or name column" = all(c("fid", "geom", id_col, name_col) %in% cols))
    att  <- cols[!tolower(cols) %in% tolower(skip)]
    q    <- sprintf('SELECT fid AS fid_, "%s" AS id_, "%s" AS nm_, length(geom) AS nb_, hex(geom) AS h_, %s FROM "%s"',
                    id_col, name_col, paste(sprintf('"%s"', att), collapse = ", "), layer)
    # GeoPackage header: magic(2) version(1) flags(1) srs(4), an envelope of 0/32/48/48/64 bytes by flag bits 1-3, then WKB
    d <- DBI::dbGetQuery(con, sprintf("
      WITH f AS (SELECT *, ('0x' || substr(h_, 7, 2))::INT AS flags FROM sqlite_query('src', %s)),
           g AS (SELECT *, 2 * (8 + [0, 32, 48, 48, 64][1 + ((flags >> 1) & 7)]) + 1 AS pos_ FROM f),
           w AS (SELECT *, CASE WHEN h_ IS NULL OR ((flags >> 4) & 1) = 1 THEN NULL
                   WHEN substr(h_, pos_, 2) = '01' THEN ('0x' || substr(h_, pos_ + 4, 2) || substr(h_, pos_ + 2, 2))::INT %% 1000
                   ELSE ('0x' || substr(h_, pos_ + 6, 4))::INT %% 1000 END AS t FROM g),
           m AS (SELECT fid_::BIGINT AS fid, id_::BIGINT AS id, nm_, nb_::BIGINT AS nb, t,
                   md5(concat_ws('|', %s, coalesce(h_, '~'))) AS h FROM w)
      SELECT id, min(nm_) AS sci_name, min(fid) AS fid_min, max(fid) AS fid_max, count(*)::INT AS n_feat,
             count(*) FILTER (t IN (3, 6, 10, 12))::INT AS n_polygon, count(*) FILTER (t IN (1, 4))::INT AS n_point,
             count(*) FILTER (t IS NULL OR t NOT IN (1, 3, 4, 6, 10, 12))::INT AS n_other,
             sum(nb)::DOUBLE AS n_bytes, md5(string_agg(h, '' ORDER BY h)) AS fp
        FROM m GROUP BY id ORDER BY id", .sq(q), paste(sprintf('coalesce("%s"::VARCHAR, \'~\')', att), collapse = ", ")))
    # the file's own feature count, when its writer recorded one
    n <- tryCatch(DBI::dbGetQuery(con, sprintf("SELECT * FROM sqlite_query('src', 'SELECT feature_count AS n FROM gpkg_ogr_contents WHERE lower(table_name) = ''%s''')", tolower(layer)))$n,
                  error = function(e) NA)
    n <- as.numeric(n)
    if (length(n) && !is.na(n[1]) && n[1] != sum(d$n_feat))
      stop(f, ": read ", sum(d$n_feat), " features, the file says ", n[1])
    d$key <- DBI::dbGetQuery(con, sprintf("SELECT * FROM (VALUES %s) t(k)", paste(sprintf("(substr(md5('%s|%s'), 1, 12))", d$fp, recipe), collapse = ", ")))$k
    tibble::tibble(gpkg = f, layer = layer, id_col = id_col, d)
  }
  dplyr::bind_rows(lapply(gpkg, one))
}

#' The grid cells a set of polygons overlaps
#'
#' `exactextractr` on the cell-id raster: every cell with any overlap, with the fraction covered. Against
#' `terra::extract(touches = TRUE)` the cells are the same but for single slivers and the row at the pole, which
#' terra leaves out, at about a ninth of the time on a million-vertex range (and without subdividing it).
#'
#' @param x `sf` polygons (valid, EPSG:4326)
#' @param cellid,area rasters of cell ids and of cell areas ([grid_area_km2()])
#' @return data frame `cell_id, area_km2, cov`, one row per polygon and cell
#' @export
#' @concept ranges
range_cells <- function(x, cellid, area) {
  if (is.character(cellid)) cellid <- terra::rast(cellid)
  if (is.character(area))   area   <- terra::rast(area)
  e <- exactextractr::exact_extract(c(cellid, area), x, progress = FALSE)
  e <- do.call(rbind, e); names(e) <- c("cell_id", "area_km2", "cov")
  e[e$cov > 0 & !is.na(e$cell_id), ]
}

#' Check a range's pixels against its polygons
#'
#' Three questions, none answered with the code that made the pixels:
#' * **area**: the area of the polygons by arithmetic on their vertices ([range_area_km2()]) against the area of the
#'   cells weighted by the fraction covered. Lost parts, flipped rings, swapped coordinates, date-line tears and stray
#'   cells all move this ratio off 1.
#' * **vertices**: every vertex of the polygons must lie in one of the cells.
#' * **repair**: did the geometry repair change the area of the delivered polygons?
#'
#' @param x `sf` polygons as delivered
#' @param cells the cells of `x`, from [range_cells()] (one row per polygon and cell)
#' @param cellid raster of cell ids (path or `SpatRaster`)
#' @param x_valid the geometry the pixels were made from, when `x` had to be repaired
#' @param tol_area,tol_vertex,tol_repair largest accepted relative differences
#' @return a one-row tibble of the measurements with `ok_area`, `ok_vertex`, `ok_repair`, `ok`
#' @export
#' @concept ranges
range_check <- function(x, cells, cellid, x_valid = x, tol_area = 0.001, tol_vertex = 0.001, tol_repair = 0.01) {
  if (is.character(cellid)) cellid <- terra::rast(cellid)
  a_raw <- sum(range_area_km2(x))
  a_ply <- if (identical(x, x_valid)) a_raw else sum(range_area_km2(x_valid))
  a_pix <- sum(cells$area_km2 * cells$cov)
  ids   <- unique(cells$cell_id)
  xy    <- as.matrix(wk::wk_coords(sf::st_set_crs(sf::st_geometry(x_valid), NA))[c("x", "y")])
  # a vertex on a cell edge belongs to either side, so one that misses is tried a metre (1e-5 degree) to each corner. A
  # range that dips less than that over a grid line covers under 0.0002 of the next cell, which the rasterizer can
  # leave out (Urolophus bucculentus: 4 of 999 vertices, half a metre over)
  inside <- function(m) terra::cellFromXY(cellid, m)
  id_at  <- function(m) { k <- inside(m); v <- terra::extract(cellid, k)[[1]]; v }
  hit    <- id_at(xy) %in% ids
  for (d in list(c(1, 1), c(1, -1), c(-1, 1), c(-1, -1))) {
    if (all(hit)) break
    m <- xy[!hit, , drop = FALSE]; m[, 1] <- m[, 1] + 1e-5 * d[1]; m[, 2] <- m[, 2] + 1e-5 * d[2]
    hit[!hit] <- id_at(m) %in% ids
  }
  rel    <- function(a, b) if (b == 0) as.numeric(a != 0) else abs(a / b - 1)
  # below a hundredth of a cell a relative error means nothing
  tiny   <- 0.01 * (if (nrow(cells)) max(cells$area_km2) else 0)
  near   <- function(a, b, tol) rel(a, b) <= tol || abs(a - b) <= tiny
  out <- tibble::tibble(
    n_cells = length(ids), area_raw_km2 = a_raw, area_km2 = a_ply, area_pixel_km2 = a_pix, n_vertex = nrow(xy), n_vertex_out = sum(!hit),
    ok_area = near(a_pix, a_ply, tol_area), ok_vertex = length(ids) > 0 && mean(!hit) <= tol_vertex, ok_repair = near(a_ply, a_raw, tol_repair))
  out$ok <- out$ok_area & out$ok_vertex & out$ok_repair
  out
}

#' Runs of consecutive cell ids
#'
#' A range is mostly whole stretches of a grid row, so its cells compress to `from`-`to` runs: a small enough form to
#' keep every species of a release in one database table.
#' @param cell_id integer cell ids
#' @return tibble `cell_from, cell_to`, sorted
#' @export
#' @concept ranges
#' @examples
#' cell_runs(c(5, 6, 7, 10))
cell_runs <- function(cell_id) {
  x <- sort(unique(as.integer(cell_id)))
  if (!length(x)) return(tibble::tibble(cell_from = integer(), cell_to = integer()))
  brk <- which(diff(x) != 1L)
  tibble::tibble(cell_from = x[c(1L, brk + 1L)], cell_to = x[c(brk, length(x))])
}

#' Where the products of one species are
#' @param dir the store of a source
#' @param id,key columns of [ranges_index()]
#' @param what `"range"`, `"cell"`, `"run"`, `"pmtiles"` or `"check"`
#' @return paths
#' @export
#' @concept ranges
range_path <- function(dir, id, key, what = names(.range_dirs)) {
  what <- match.arg(what)
  file.path(path.expand(dir), what, paste0(id, "_", key, ".", .range_dirs[[what]]))
}

#' Build and check every product of one species' range
#'
#' Writes, under `dir`, files named `{id}_{key}`:
#' * `range/`: GeoParquet of the delivered features, unrepaired, with every source attribute and the labels of the codes;
#' * `cell/`: one row per cell, presence, origin and season, with the percent of the cell covered, `from_point` where a
#'   point and not a polygon put it there, and `in_mask` ([iucn_in_mask()]; never for a point);
#' * `run/`: the same cells as runs;
#' * `pmtiles/`: vector tiles carrying the codes and labels;
#' * `check/`: one row per code combination, written LAST, so a species with a check file is complete.
#'
#' Any disagreement on the way stops with a message: features read against the index, geometry types, bounds, vertices
#' and features read back from the GeoParquet, features and bounds in the tiles. A pixel check that fails is recorded
#' (`ok = FALSE`), not hidden: the notebook's gate reads it.
#'
#' @param s one row of [ranges_index()]
#' @param dir the store of the source
#' @param ds_key dataset key, for `mdl_key` and the tile layer
#' @param cellid_tif,area_tif rasters of cell ids and cell areas
#' @param pmtiles build the tiles
#' @param maxzoom deepest tile zoom; 8 resolves about 40 m
#' @return the check table, invisibly
#' @export
#' @concept ranges
range_build <- function(s, dir, ds_key, cellid_tif, area_tif, pmtiles = TRUE, maxzoom = 8) {
  stopifnot(nrow(s) == 1, all(c("gpkg", "layer", "id_col", "id", "key", "fid_min", "fid_max", "n_feat", "n_polygon", "n_point") %in% names(s)))
  # curved polygons (BirdLife) are read as straight segments, which GEOS can work with
  withr::local_envvar(OGR_STROKE_CURVE = "TRUE", TIPPECANOE_MAX_THREADS = "1")
  op <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(op)), add = TRUE)
  t0 <- Sys.time()
  p  <- function(what) range_path(dir, s$id, s$key, what)
  x  <- sf::st_read(s$gpkg, quiet = TRUE, query = sprintf(
    'SELECT * FROM "%s" WHERE fid BETWEEN %.0f AND %.0f AND "%s" = %.0f', s$layer, s$fid_min, s$fid_max, s$id_col, s$id))
  sf::st_geometry(x) <- "geom"
  if (nrow(x) != s$n_feat)     stop("read ", nrow(x), " of ", s$n_feat, " features")
  if (any(sf::st_is_empty(x))) stop(sum(sf::st_is_empty(x)), " empty geometries")
  x  <- sf::st_zm(x, drop = TRUE)
  bb <- sf::st_bbox(x)
  if (bb[1] < -180.001 || bb[3] > 180.001 || bb[2] < -90.001 || bb[4] > 90.001) stop("outside longitude-latitude bounds")
  ty    <- as.character(sf::st_geometry_type(x))
  is_pt <- ty %in% c("POINT", "MULTIPOINT")
  if (sum(is_pt) != s$n_point || sum(!is_pt) != s$n_polygon || !all(is_pt | grepl("POLYGON|SURFACE", ty)))
    stop("geometry types changed on read: ", paste(unique(ty), collapse = ", "))
  names(x)[match(c("presence", "origin", "seasonal"), tolower(names(x)))] <- c("presence", "origin", "seasonal")
  for (f in c("presence", "origin", "seasonal")) x[[paste0(f, "_label")]] <- iucn_code_label(x[[f]], f)
  x$in_mask <- iucn_in_mask(x$presence, x$origin) & !is_pt

  r <- terra::rast(cellid_tif); a <- terra::rast(area_tif)
  grp   <- paste(x$presence, x$origin, x$seasonal, is_pt)
  parts <- lapply(unique(grp), function(k) {
    xk  <- x[grp == k, ]; pt <- is_pt[grp == k][1]
    tag <- tibble::tibble(presence = as.integer(xk$presence[1]), origin = as.integer(xk$origin[1]), seasonal = as.integer(xk$seasonal[1]),
                          from_point = pt, in_mask = xk$in_mask[1])
    if (pt) {
      xy <- wk::wk_coords(sf::st_set_crs(sf::st_geometry(xk), NA))
      id <- terra::extract(r, terra::cellFromXY(r, as.matrix(xy[c("x", "y")])))[[1]]
      if (anyNA(id)) stop("a point is off the grid")
      cells <- tibble::tibble(cell_id = sort(unique(as.integer(id))), cover = NA_integer_)
      chk   <- tibble::tibble(n_cells = nrow(cells), ok = nrow(cells) > 0)
    } else {
      v <- xk
      if (!all(sf::st_is_valid(xk) %in% TRUE)) {      # the repair costs more than the pixels: only where needed
        v <- suppressWarnings(suppressMessages(sf::st_make_valid(xk)))
        v <- v[!sf::st_is_empty(v), ]
        if (any(sf::st_geometry_type(v) == "GEOMETRYCOLLECTION")) v <- suppressWarnings(sf::st_collection_extract(v, "POLYGON"))
        v <- v[grepl("POLYGON", sf::st_geometry_type(v)), ]
      }
      e     <- range_cells(v, r, a)
      chk   <- range_check(xk, e, r, x_valid = v)
      chk$repaired <- !identical(v, xk)
      o     <- order(e$cell_id, -e$cov); e <- e[o, ]; e <- e[!duplicated(e$cell_id), ]
      cells <- tibble::tibble(cell_id = as.integer(e$cell_id), cover = pmax(1L, as.integer(round(100 * pmin(e$cov, 1)))))
    }
    list(cells = dplyr::bind_cols(cells, tag), run = dplyr::bind_cols(cell_runs(cells$cell_id), tag),
         check = dplyr::bind_cols(tag, tibble::tibble(n_feat = nrow(xk)), chk))
  })
  pick  <- function(w) dplyr::bind_rows(lapply(parts, `[[`, w))
  mk    <- paste0(ds_key, "|", s$id)
  cells <- pick("cells"); cells <- tibble::tibble(mdl_key = mk, cells[order(cells$cell_id), ])
  run   <- tibble::tibble(id = as.integer(s$id), pick("run"))
  stopifnot("runs and cells disagree" = sum(run$cell_to - run$cell_from + 1) == nrow(cells))
  write_atlas_parquet(cells, p("cell"))
  write_atlas_parquet(run,   p("run"))

  con <- .range_con("spatial", threads = 1); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  d <- tibble::as_tibble(sf::st_drop_geometry(x)); d$wkb_ <- structure(unclass(sf::st_as_binary(sf::st_geometry(x))), class = NULL, names = NULL)
  DBI::dbWriteTable(con, "x", d)
  DBI::dbExecute(con, sprintf(
    "COPY (SELECT * EXCLUDE (wkb_), ST_SetCRS(ST_GeomFromWKB(wkb_), 'OGC:CRS84') AS geom FROM x) TO %s (FORMAT parquet, COMPRESSION zstd)", .sq(p("range"))))
  back <- DBI::dbGetQuery(con, sprintf("SELECT count(*)::INT AS n, sum(ST_NPoints(geom))::DOUBLE AS v FROM %s", .sq(p("range"))))
  n_v  <- nrow(wk::wk_coords(sf::st_set_crs(sf::st_geometry(x), NA)))
  if (back$n != s$n_feat || back$v != n_v)
    stop("the GeoParquet differs from the source: ", back$n, " of ", s$n_feat, " features, ", back$v, " of ", n_v, " vertices")

  if (pmtiles) {
    y <- x[, c("presence", "origin", "seasonal", "presence_label", "origin_label", "seasonal_label", "in_mask")]
    y <- cbind(y, id = as.integer(s$id), sci_name = s$sci_name); y$in_mask <- as.integer(y$in_mask)
    ints <- c("id", "presence", "origin", "seasonal", "in_mask")
    publish_pmtiles(y, p("pmtiles"), layer = ds_key, maxzoom = maxzoom, keep_attrs = setdiff(names(y), "geom"),
                    extra = c("-q", "-r1", unlist(lapply(ints, function(i) c("-T", paste0(i, ":int"))))))
    range_pmtiles_check(p("pmtiles"), n_feat = nrow(y), bbox = bb, ints = ints)
  }
  check <- tibble::tibble(id = as.integer(s$id), key = s$key, pick("check"), pmtiles = pmtiles,
                          secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2))
  write_atlas_parquet(check, p("check"))
  invisible(check)
}

#' Check a range's vector tiles against their source
#'
#' Reads the archive's own metadata: every feature kept, bounds that cover the range, codes typed as numbers (tippecanoe
#' types an integer column "mixed" when left to guess, and then no map filter on it matches). Stops on a difference.
#' @param f path of a `.pmtiles`
#' @param n_feat features written
#' @param bbox `xmin, ymin, xmax, ymax` of the source
#' @param ints attributes that must be numbers
#' @return `TRUE`, invisibly
#' @export
#' @concept ranges
range_pmtiles_check <- function(f, n_feat, bbox, ints = character()) {
  show <- function(flag) jsonlite::fromJSON(paste(system2("pmtiles", c("show", flag, shQuote(f)), stdout = TRUE, stderr = FALSE), collapse = ""), simplifyVector = FALSE)
  l  <- show("--metadata")$tilestats$layers[[1]]
  b  <- unlist(show("--header-json")$bounds)
  ty <- stats::setNames(vapply(l$attributes, function(i) i$type, ""), vapply(l$attributes, function(i) i$attribute, ""))
  if (l$count != n_feat) stop("tiles hold ", l$count, " of ", n_feat, " features")
  bbox <- pmin(pmax(as.numeric(bbox), c(-180, -85, -180, -85)), c(180, 85, 180, 85))    # web mercator ends at 85.05
  if (any(b[1:2] > bbox[1:2] + 0.05) || any(b[3:4] < bbox[3:4] - 0.05)) stop("tile bounds do not cover the range")
  if (!all(ty[ints] %in% "number")) stop("tile attributes not numeric: ", paste(ints[!ty[ints] %in% "number"], collapse = ", "))
  invisible(TRUE)
}

# the check files, of those given, that hold a check which did not pass
.range_failed <- function(f) {
  if (!length(f)) return(character())
  con <- .range_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  q <- sprintf("SELECT DISTINCT filename AS f FROM read_parquet([%s], union_by_name = true, filename = true) WHERE ok IS NOT TRUE",
               paste(vapply(f, .sq, ""), collapse = ", "))
  bad <- DBI::dbGetQuery(con, q)$f
  f[basename(f) %in% basename(bad)]
}

#' Build the products of many species, in parallel, once per version of their source
#'
#' @param sp rows of [ranges_index()], one per species
#' @param dir,ds_key,cellid_tif,area_tif,... see [range_build()]
#' @param workers parallel processes
#' @param redo rebuild species already in the store
#' @return a tibble `id, key, status, message`: `"kept"`, `"built"` or `"failed"`, one row per row of `sp`, never fewer
#' @export
#' @concept ranges
ranges_build <- function(sp, dir, ds_key, cellid_tif, area_tif, workers = 6L, redo = FALSE, ...) {
  stopifnot("one row per species" = !anyDuplicated(sp$id))
  dir <- path.expand(dir)
  for (d in names(.range_dirs)) dir.create(file.path(dir, d), recursive = TRUE, showWarnings = FALSE)
  out  <- tibble::tibble(id = sp$id, key = sp$key, status = "kept", message = NA_character_)
  f    <- range_path(dir, sp$id, sp$key, "check")
  todo <- which(redo | !file.exists(f) | f %in% .range_failed(f[file.exists(f)]))   # a stored failure is tried again
  todo <- todo[order(-sp$n_bytes[todo])]                 # largest first, so the end is not one long species
  if (!length(todo)) return(out)
  one <- function(i) tryCatch({ range_build(sp[i, ], dir, ds_key, cellid_tif, area_tif, ...); "" }, error = function(e) conditionMessage(e))
  res <- if (workers > 1) parallel::mclapply(todo, one, mc.cores = workers, mc.preschedule = FALSE) else lapply(todo, one)
  # a worker that was killed returns NULL or a try-error, which is a failure and never a silent gap
  msg <- vapply(res, function(m) if (is.character(m) && length(m) == 1 && !inherits(m, "try-error")) m else "the worker died", "")
  out$status[todo]  <- ifelse(nzchar(msg), "failed", "built")
  out$message[todo] <- ifelse(nzchar(msg), msg, NA_character_)
  out
}

#' The pixels of a release in one DuckDB
#'
#' Tables `species` (as given), `check` and `range_run`, the view `range_cell` (one row per cell) and the macro
#' `species_at(cell)`. Stops unless the cells of the runs equal the cells the checks counted.
#'
#' @param species one row per species of the release, with `id` and `key`
#' @param dir the store
#' @param path the database to write (replaced)
#' @return a one-row tibble of counts
#' @export
#' @concept ranges
ranges_db <- function(species, dir, path) {
  stopifnot(all(c("id", "key") %in% names(species)), !anyDuplicated(species$id))
  path <- path.expand(path); tmp <- paste0(path, ".tmp"); unlink(tmp)
  f    <- list(run = range_path(dir, species$id, species$key, "run"), check = range_path(dir, species$id, species$key, "check"))
  miss <- !file.exists(f$run) | !file.exists(f$check)
  if (any(miss)) stop(sum(miss), " species of the release are not in the store, e.g. ", paste(utils::head(species$id[miss], 5), collapse = ", "))
  con  <- DBI::dbConnect(duckdb::duckdb(tmp)); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "species", as.data.frame(species))
  lst  <- function(v) paste0("[", paste(.sq(v), collapse = ", "), "]")
  DBI::dbExecute(con, sprintf('CREATE TABLE "check" AS SELECT * FROM read_parquet(%s, union_by_name = true) ORDER BY id', lst(f$check)))
  DBI::dbExecute(con, sprintf("CREATE TABLE range_run AS SELECT * FROM read_parquet(%s) ORDER BY id, cell_from", lst(f$run)))
  DBI::dbExecute(con, "CREATE VIEW range_cell AS SELECT id, unnest(generate_series(cell_from, cell_to))::INT AS cell_id, presence, origin, seasonal, from_point, in_mask FROM range_run")
  DBI::dbExecute(con, "CREATE MACRO species_at(c) AS TABLE SELECT s.*, r.presence, r.origin, r.seasonal, r.from_point, r.in_mask FROM range_run r JOIN species s USING (id) WHERE c BETWEEN r.cell_from AND r.cell_to")
  n <- DBI::dbGetQuery(con, 'SELECT (SELECT count(DISTINCT id) FROM range_run)::INT AS n_species, count(*)::DOUBLE AS n_run,
         sum(cell_to - cell_from + 1)::DOUBLE AS n_cell, (SELECT sum(n_cells) FROM "check")::DOUBLE AS n_cell_checked FROM range_run')
  if (n$n_cell != n$n_cell_checked || n$n_species != nrow(species))
    stop("the database holds ", n$n_species, " species and ", n$n_cell, " cells; the checks counted ", nrow(species), " and ", n$n_cell_checked)
  DBI::dbExecute(con, "CHECKPOINT")
  DBI::dbDisconnect(con, shutdown = TRUE); on.exit()
  file.rename(tmp, path)
  tibble::as_tibble(n)
}

#' Unpack a download only when it is whole
#'
#' A copy that stopped half way still leaves a `.zip` with the right name. This tests the archive's checksums, unpacks,
#' and compares the bytes on disk with the archive's own list. An archive already unpacked whole is left alone.
#'
#' @param zip path of an archive
#' @param dir_out folder to unpack into (one folder per archive)
#' @return a one-row tibble `zip, n_files, bytes, status` (`"kept"` or `"unpacked"`); stops on a damaged archive
#' @export
#' @concept ranges
unzip_checked <- function(zip, dir_out) {
  zip <- path.expand(zip); dir_out <- path.expand(dir_out)
  l <- tryCatch(suppressWarnings(utils::unzip(zip, list = TRUE)), error = function(e) NULL)
  if (is.null(l) || !nrow(l)) stop("not a whole zip archive: ", basename(zip))
  l     <- l[!grepl("/$", l$Name), ]
  whole <- function() { f <- file.path(dir_out, l$Name); all(file.exists(f)) && all(file.size(f) == l$Length) }
  status <- "kept"
  if (!whole()) {
    if (system2("unzip", c("-tqq", shQuote(zip)), stdout = FALSE, stderr = FALSE) != 0) stop("the archive fails its checksums: ", basename(zip))
    dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)
    if (system2("unzip", c("-oqq", shQuote(zip), "-d", shQuote(dir_out)), stdout = FALSE, stderr = FALSE) != 0 || !whole())
      stop("unpacked files differ from the archive: ", basename(zip))
    status <- "unpacked"
  }
  tibble::tibble(zip = basename(zip), n_files = nrow(l), bytes = sum(l$Length), status = status)
}

#' Write the merge input of a release from the range store
#'
#' One Parquet per species, `mdl_key, cell_id, val`, of the cells in the mask: what `merge_models` reads. Kept apart from
#' the build because it belongs to a release and the store does not.
#'
#' @param sp data frame `id, key, val`
#' @param dir the store
#' @param dir_dist `dist/dataset={ds_key}` of the release (created; must be empty)
#' @param ds_key dataset key
#' @return number of species written; a species with no cell in the mask is left out
#' @export
#' @concept ranges
ranges_write_dist <- function(sp, dir, dir_dist, ds_key) {
  stopifnot(all(c("id", "key", "val") %in% names(sp)), !anyNA(sp$val), !anyDuplicated(sp$id))
  dir_dist <- path.expand(dir_dist); dir.create(dir_dist, recursive = TRUE, showWarnings = FALSE)
  if (length(list.files(dir_dist))) stop(dir_dist, " is not empty")
  con <- .range_con(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  n <- vapply(seq_len(nrow(sp)), function(i) {
    q <- sprintf("SELECT %s AS mdl_key, cell_id, %.6f::DOUBLE AS val FROM (SELECT DISTINCT cell_id FROM %s WHERE in_mask) ORDER BY cell_id",
                 .sq(paste0(ds_key, "|", sp$id[i])), sp$val[i], .sq(range_path(dir, sp$id[i], sp$key[i], "cell")))
    f <- file.path(dir_dist, paste0(sp$id[i], ".parquet"))
    k <- DBI::dbExecute(con, sprintf("COPY (%s) TO %s (FORMAT parquet, COMPRESSION zstd)", q, .sq(f)))
    if (k == 0) unlink(f)
    k > 0
  }, NA)
  sum(n)
}

#' Compare the mask of the range store with an earlier merge input, species by species
#'
#' @param sp data frame `id, key`
#' @param dir the store
#' @param dir_dist an earlier `dist/dataset={ds_key}`
#' @param workers parallel processes
#' @return tibble `id, n_old, n_new, n_both, jaccard` for the species in both
#' @export
#' @concept ranges
ranges_compare <- function(sp, dir, dir_dist, workers = 6L) {
  f  <- file.path(path.expand(dir_dist), paste0(sp$id, ".parquet"))
  sp <- sp[file.exists(f), ]; f <- f[file.exists(f)]
  if (!nrow(sp)) return(tibble::tibble(id = integer(), n_old = integer(), n_new = integer(), n_both = integer(), jaccard = double()))
  one <- function(ii) {
    con <- .range_con(threads = 1); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    dplyr::bind_rows(lapply(ii, function(i) DBI::dbGetQuery(con, sprintf(
      "SELECT %d::INT AS id, count(o.cell_id)::INT AS n_old, count(n.cell_id)::INT AS n_new, count(*) FILTER (o.cell_id = n.cell_id)::INT AS n_both
         FROM (SELECT DISTINCT cell_id FROM %s) o FULL JOIN (SELECT DISTINCT cell_id FROM %s WHERE in_mask) n USING (cell_id)",
      as.integer(sp$id[i]), .sq(f[i]), .sq(range_path(dir, sp$id[i], sp$key[i], "cell"))))))
  }
  g   <- split(seq_len(nrow(sp)), seq_len(nrow(sp)) %% max(1L, workers))
  res <- if (workers > 1) parallel::mclapply(g, one, mc.cores = workers) else lapply(g, one)
  out <- dplyr::bind_rows(res)
  stopifnot("a comparison worker failed" = nrow(out) == nrow(sp))
  out$jaccard <- out$n_both / (out$n_old + out$n_new - out$n_both)
  tibble::as_tibble(out[order(out$jaccard), ])
}
