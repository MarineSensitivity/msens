# ingest.R — rasterize/resample source models onto the global 0.05° cell grid ----
#
# Reusable helpers that turn a source distribution into `model_cell`-shaped
# (cell_id, value) rows on the v8 GLOBAL 0.05° grid. The grid (build_cell_grid.qmd's
# `cellid_tif`) carries `cell_id = 1:ncell` for EVERY cell (ocean AND land): v8
# captures the **whole** distribution and does NOT mask land — a species' global
# home range matters (birds are largely terrestrial). How marine a range is becomes
# a derived metric (cells_pct_marine()), not a filter. One helper per native format:
#   - vector ranges  -> cells_from_ranges()  (exactextractr coverage; here)
#   - raster SDMs     -> cells_from_raster()  (resample; here)
#   - AquaMaps 0.5°   -> a bilinear-weight JOIN in DuckDB (ingest_aquamaps.qmd),
#     kept there because it is SQL over am.duckdb + a precomputed w05 (ocean cells).

#' Rasterize range polygons onto the global 0.05° cell grid (whole range)
#'
#' Turns presence polygons (an IUCN/BOTW/NMFS range, a critical-habitat polygon)
#' into `(cell_id, value)` on the v8 grid, capturing the **whole** distribution —
#' land AND ocean (v8 does not mask land). Uses `exactextractr`, which is fast and
#' robust to messy geometry (self-intersections, MULTISURFACE — the usual range-map
#' "funk"). By default every cell the polygon overlaps gets `value` (100 =
#' presence); `cover = TRUE` weights by the fraction of each cell covered. Marine
#' share is separate — see [cells_pct_marine()].
#'
#' @param x an `sf`/`SpatVector` of (multi)polygons in EPSG:4326 [-180,180]
#' @param cellid_tif path to the GLOBAL cell-id COG (`cell_id` for every cell)
#' @param value value for a covered cell. For range datasets this is the species'
#'   **extinction-risk score from [compute_er_score()]** (e.g.
#'   `compute_er_score("NMFS:EN")` = 100, `"NMFS:TN"` = 50, `"IUCN:CR"` = 50) —
#'   NEVER a hard-coded number. Default 100 is only a convenience.
#' @param cover logical; `TRUE` = coverage fraction × `value`, `FALSE` (default) =
#'   flat `value` for any overlap
#' @param min_coverage keep cells whose covered fraction exceeds this (default 0 =
#'   any overlap; use 0.5 for a majority/centre-like rule)
#' @param max_vertices (exact path only) subdivide the range into chunks of at
#'   most this many vertices before rasterizing (default 1000). A globe-spanning
#'   range (a wide-ranging seabird) is one massive multipolygon that hangs
#'   `st_union` / `exact_extract`; subdividing bounds each chunk's raster window so
#'   it never touches the whole-globe polygon. Cells are de-duplicated afterward,
#'   so chunking is equivalent to a union here. Needs the `lwgeom` package; without
#'   it, falls back to the single-union path.
#' @param exact force the coverage-aware `exact_extract` path even for the flat
#'   any-overlap case (default `FALSE`). By default the flat case
#'   (`cover=FALSE`, `min_coverage=0`) uses the ~2x-faster `terra::rasterize`
#'   touches path, which yields an identical cell set; set `TRUE` for the
#'   boundary-exact coverage>0 behavior. `cover=TRUE` or `min_coverage>0` always
#'   use the exact path.
#' @param make_valid repair the polygons first (default). `FALSE` when the caller already did: on the
#'   largest ranges the repair costs more than the rasterizing.
#' @return a tibble `(cell_id integer, val double)`; empty if no overlap
#' @examples
#' \dontrun{
#' r <- msens::cells_from_ranges(ply_sp, cellid_tif)               # presence = 100, whole range
#' r <- msens::cells_from_ranges(ply_sp, cellid_tif, cover = TRUE) # coverage-weighted
#' }
#' @export
#' @concept ingest
#' @importFrom tibble tibble
cells_from_ranges <- function(x, cellid_tif, value = 100, cover = FALSE,
                              min_coverage = 0, max_vertices = 1000, exact = FALSE,
                              make_valid = TRUE) {
  stopifnot(file.exists(cellid_tif),
            requireNamespace("sf", quietly = TRUE))
  # range polygons are often invalid under s2 (duplicate vertices, self-touch);
  # make-valid with the planar GEOS engine, which tolerates that "funk"
  op <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(op), add = TRUE)
  x <- sf::st_as_sf(x)
  if (make_valid) x <- sf::st_make_valid(x)

  # fast path (DEFAULT for the flat-value / any-overlap case): terra::rasterize by
  # "touches" — the cells a range overlaps, no per-cell coverage math. ~2x faster than
  # exact_extract on large ranges, with an IDENTICAL cell set (verified, Jaccard 1.0).
  # Falls back to the exact path when coverage weighting is actually needed:
  # `cover=TRUE` (coverage x value), `min_coverage>0` (a fractional threshold), or an
  # explicit `exact=TRUE`.
  if (!cover && min_coverage == 0 && !exact) {
    r  <- terra::rast(cellid_tif)                          # values = cell_id (1:ncell)
    e  <- terra::extract(r, terra::vect(x), touches = TRUE, ID = FALSE)
    ci <- unique(e[[1]]); ci <- ci[!is.na(ci)]
    if (!length(ci)) return(tibble::tibble(cell_id = integer(), val = double()))
    return(tibble::tibble(cell_id = as.integer(ci), val = as.double(value)))
  }

  # exact path: subdivide + exact_extract (coverage-aware)
  stopifnot(requireNamespace("exactextractr", quietly = TRUE))
  geom <- sf::st_combine(sf::st_geometry(x))               # cheap merge, no dissolve

  # subdivide into vertex-bounded chunks so a huge global range doesn't hang the
  # union / whole-globe exact_extract; each chunk reads only its own small window
  chunks <- tryCatch(
    sf::st_sf(geometry = sf::st_collection_extract(
      lwgeom::st_subdivide(geom, max_vertices), "POLYGON")),
    error = function(e) sf::st_sf(geometry = sf::st_union(geom)))

  # exact_extract returns, per covered cell, the raster value (= cell_id) + the
  # fraction of the cell the chunk covers; combine chunks then de-dup cells
  df <- do.call(rbind, exactextractr::exact_extract(
    terra::rast(cellid_tif), chunks, progress = FALSE))
  df <- df[!is.na(df$value) & df$coverage_fraction > min_coverage, , drop = FALSE]
  if (nrow(df) == 0) return(tibble::tibble(cell_id = integer(), value = double()))
  # a cell may fall in >1 chunk -> keep its greatest coverage
  df <- df[order(df$value, -df$coverage_fraction), , drop = FALSE]
  df <- df[!duplicated(df$value), , drop = FALSE]

  v    <- if (cover) round(df$coverage_fraction * value, 2) else as.double(value)
  keep <- v > 0                                            # drop negligible (fp-sliver) cover cells
  tibble::tibble(cell_id = as.integer(df$value[keep]), val = v[keep])   # `val` not `value` (SQL reserved word)
}

#' Percent of a model's cells that are marine (ocean)
#'
#' A derived metric for a range that spans land + ocean: the share of its cells
#' that are ocean. v8 keeps the whole range ([cells_from_ranges()]); this reports
#' how marine it is (e.g. a seabird ~30% marine, a whale ~100%).
#'
#' @param cell_ids integer cell ids of a model's cells
#' @param ocean_cell_ids integer cell ids that are ocean (e.g. the `cell` table's)
#' @param area_km2 optional per-cell areas aligned to `cell_ids` for an
#'   area-weighted percent; `NULL` (default) = cell-count percent
#' @return numeric percent in [0,100], or `NA` if `cell_ids` is empty
#' @export
#' @concept ingest
cells_pct_marine <- function(cell_ids, ocean_cell_ids, area_km2 = NULL) {
  if (length(cell_ids) == 0) return(NA_real_)
  is_ocean <- cell_ids %in% ocean_cell_ids
  if (is.null(area_km2)) round(100 * mean(is_ocean), 1)
  else                   round(100 * sum(area_km2[is_ocean]) / sum(area_km2), 1)
}

#' Resample a raster SDM onto the global 0.05° cell grid
#'
#' For native raster SDMs on a *different* grid than the v8 0.05° (e.g. NCCOS
#' density COGs). Zero-fills absent cells within the source extent then bilinear-
#' resamples onto the cell grid (the same fade as AquaMaps) and returns
#' `(cell_id, value)` for cells at/above `min_value` — the source's own values
#' define coverage (no land mask; a marine SDM simply has no land values). A source
#' already on the v8 topology (AquaX, Bio-Oracle) needs no resample — read it
#' against `cellid_tif` directly.
#'
#' @param r a `SpatRaster` (single layer) in EPSG:4326
#' @param cellid_tif path to the global cell-id COG
#' @param method resampling method (default "bilinear"; use "near" for categorical)
#' @param min_value drop resampled cells below this (default 1)
#' @param zero_fill zero-fill NA within the source extent before resampling so the
#'   surface fades to 0 at its edge (default TRUE)
#' @param digits rounding of `val` (default 2, the atlas' [0,100] precision). Pass a larger
#'   value, or `NULL` for none, when `r` holds NATIVE units rather than [0,100] — a density of
#'   0.004 animals km^-2 rounds to 0 at two decimals, which is how the v8 `gm` ingest turned
#'   every low-density cetacean surface into a field of 0s and 100s (rescale BEFORE this call,
#'   or keep the digits).
#' @return a tibble `(cell_id integer, val double)`
#' @export
#' @concept ingest
#' @importFrom tibble tibble
cells_from_raster <- function(r, cellid_tif, method = "bilinear",
                              min_value = 1, zero_fill = TRUE, digits = 2) {
  stopifnot(file.exists(cellid_tif), inherits(r, "SpatRaster"),
            is.null(digits) || (is.numeric(digits) && length(digits) == 1))
  if (zero_fill) r[is.na(r)] <- 0
  r_cell <- terra::crop(terra::rast(cellid_tif), terra::ext(r))
  r_val  <- terra::resample(r, r_cell, method = method)
  r_val[r_val < min_value] <- NA

  s <- c(r_val, r_cell); names(s) <- c("v", "cell_id")
  d <- terra::as.data.frame(s, na.rm = TRUE)
  v <- if (is.null(digits)) d$v else round(d$v, digits)
  tibble::tibble(cell_id = as.integer(d$cell_id), val = v)   # `val` not `value`
}

#' `(cell_id, val)` from a raster ALREADY on the cell grid (no resample)
#'
#' The v8+ `global05` grid was anchored to the shared 0.05° [-180,180] topology of Bio-Oracle
#' and AquaX so that such a raster maps to `cell_id` by \strong{position}: pixel `i` of the
#' source is pixel `i` of the cell-id COG. This reads the cell ids at the source's non-NA
#' pixels rather than assuming `cell_id == i` — on `global05` the two coincide (and the AquaX
#' ingest asserts it), while a lookup-image grid (`usa05`'s `r_cellid.tif`) carries ids that
#' are not positions. Land pixels (`NA` in the cell-id raster) are dropped.
#'
#' No resample, no zero-fill, no land mask: the source's own values define coverage.
#'
#' @param x a `SpatRaster` (one layer) or a path; `band` selects the layer from a path
#' @param cellid_tif path to the grid's cell-id COG, OR an integer vector of cell ids read
#'   from it once (`terra::values(rast(cellid_tif), mat = FALSE)`) — pass the vector when
#'   calling in a loop, so the 100 MB id raster is read once per worker, not once per model
#' @param band layer index when `x` is a path (default 1)
#' @param scale multiply source values by this (AquaX 0–1000 → `0.1` gives the [0,100] scale)
#' @param min_value drop scaled values below this (default 1, like AquaMaps)
#' @param digits rounding of `val` (default 2)
#' @param tol extent tolerance in degrees (default 1e-4; the cell-id COG carries ~6e-6 of
#'   float drift against the nominal grid)
#' @return a tibble `(cell_id integer, val double)`
#' @export
#' @concept ingest
#' @importFrom tibble tibble
cells_from_aligned_raster <- function(x, cellid_tif, band = 1, scale = 1, min_value = 1,
                                      digits = 2, tol = 1e-4) {
  r <- if (inherits(x, "SpatRaster")) x else terra::rast(x, lyrs = band)
  stopifnot(terra::nlyr(r) == 1)
  if (is.character(cellid_tif)) {
    stopifnot(file.exists(cellid_tif))
    rc <- terra::rast(cellid_tif)
    if (!identical(as.integer(dim(r)[1:2]), as.integer(dim(rc)[1:2])))
      stop(sprintf("raster is %d x %d but the cell grid is %d x %d — not on this grid",
                   dim(r)[1], dim(r)[2], dim(rc)[1], dim(rc)[2]), call. = FALSE)
    d <- max(abs(as.vector(terra::ext(r)) - as.vector(terra::ext(rc))))
    if (d > tol) stop(sprintf("raster extent differs from the cell grid by %.2g deg (> tol %.2g)", d, tol),
                      call. = FALSE)
    ids <- terra::values(rc, mat = FALSE)
  } else {
    ids <- cellid_tif
    if (length(ids) != terra::ncell(r))
      stop(sprintf("cell-id vector has %d values but the raster has %d pixels", length(ids), terra::ncell(r)),
           call. = FALSE)
  }
  v   <- terra::values(r, mat = FALSE) * scale
  idx <- which(!is.na(v) & v >= min_value & !is.na(ids))
  tibble::tibble(cell_id = as.integer(ids[idx]), val = round(v[idx], digits))
}

#' Exact overlap of polygons with the cells of a grid, in km²
#'
#' The weights of an area-weighted regrid: for every polygon of `x` and every grid cell it
#' overlaps, the area (km²) of their intersection. Built from `exactextractr` coverage
#' fractions (exact, sub-cell) times each cell's area on the WGS84 ellipsoid
#' (`terra::cellSize()`, latitude-dependent), over a window of the cell-id raster cropped to
#' `x` on the grid's OWN cell edges (`snap = "out"`), so the cell ids are the grid's.
#'
#' The table depends on geometry only, so one call serves every layer that shares it (the
#' 13 SWFSC CCE species carry identical 0.1° cells); pass it to [cells_area_mean()] once per
#' layer. Coverage is planar within a cell (a 0.05° cell's area varies by < 0.01 % across its
#' height), so `area_km2` is exact to that order.
#'
#' @param x an `sf`/`sfc` of (multi)polygons in the grid's CRS (EPSG:4326)
#' @param cellid_tif path to the grid's cell-id COG (pixel value = `cell_id`)
#' @return a tibble `(poly_i integer, cell_id integer, area_km2 double, cell_km2 double)`, one
#'   row per (polygon, cell) with positive overlap: `poly_i` is the row of `x`, `area_km2` the
#'   overlap area and `cell_km2` the whole cell's area. Cells whose id is `NA` are dropped.
#' @seealso [cells_area_mean()]
#' @examples
#' \dontrun{
#' w <- poly_cell_overlap(ply_cells, cellid_tif)                  # once per geometry
#' d <- cells_area_mean(w, sf::st_drop_geometry(ply_cells)[c("DENSITY", "UNCERTAINTY")])
#' }
#' @export
#' @concept ingest
#' @importFrom terra rast crop ext cellSize
#' @importFrom sf st_as_sf st_bbox
#' @importFrom tibble tibble
poly_cell_overlap <- function(x, cellid_tif) {
  stopifnot(file.exists(cellid_tif))
  if (!requireNamespace("exactextractr", quietly = TRUE))
    stop("poly_cell_overlap() needs the exactextractr package", call. = FALSE)
  empty <- tibble::tibble(poly_i = integer(), cell_id = integer(),
                          area_km2 = double(), cell_km2 = double())
  x <- sf::st_as_sf(x)
  if (!nrow(x)) return(empty)

  # window of the cell-id raster on the grid's own edges, plus each cell's ellipsoidal area
  bb   <- sf::st_bbox(x)
  r_id <- terra::crop(
    terra::rast(cellid_tif),
    terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]), snap = "out")
  r_a  <- terra::cellSize(r_id, mask = FALSE, unit = "km")
  s    <- c(r_id, r_a); names(s) <- c("cell_id", "cell_km2")

  # per polygon: the cells it touches with their exact covered fraction
  d <- exactextractr::exact_extract(s, x, progress = FALSE)
  n <- vapply(d, nrow, integer(1))
  d <- do.call(rbind, d)
  if (is.null(d) || !nrow(d)) return(empty)
  d$poly_i <- rep(seq_along(n), n)
  d <- d[!is.na(d$cell_id) & d$coverage_fraction > 0, , drop = FALSE]
  tibble::tibble(
    poly_i   = as.integer(d$poly_i),
    cell_id  = as.integer(d$cell_id),
    area_km2 = d$coverage_fraction * d$cell_km2,
    cell_km2 = d$cell_km2)
}

#' Area-weighted mean of polygon attributes per grid cell
#'
#' Regrids polygon attributes onto grid cells by overlap area, using the table from
#' [poly_cell_overlap()]. For each attribute `v` and cell `c`:
#' \deqn{v_c = \sum_p v_p A(p \cap c) / \sum_p A(p \cap c)}
#' over the polygons `p` overlapping `c`; a polygon whose `v` is `NA` drops out of that
#' attribute's weights only. Also returns the covered area of each cell,
#' `area_km2` \eqn{= \sum_p A(p \cap c)}, and its covered fraction `frac = area_km2 / cell area`.
#'
#' For an intensive quantity such as a density (animals km^-2) the mean conserves the total:
#' `sum(v * area_km2)` over cells equals `sum(v_p * A_p)` over polygons, which is how an
#' ingest checks a regridded abundance against the source. Weighting a CV the same way is
#' only an approximation (CVs of overlapping parts do not average linearly).
#'
#' @param overlap tibble from [poly_cell_overlap()] (`poly_i`, `cell_id`, `area_km2`, `cell_km2`)
#' @param values data frame of numeric attributes, one row per polygon of the `x` given to
#'   [poly_cell_overlap()] (row `i` is `poly_i == i`)
#' @return a tibble `(cell_id, <one column per attribute of values>, area_km2, frac)` sorted by
#'   `cell_id`; an attribute is `NA` in a cell where every overlapping polygon has it `NA`
#' @seealso [poly_cell_overlap()]
#' @export
#' @concept ingest
#' @importFrom tibble tibble
cells_area_mean <- function(overlap, values) {
  values <- as.data.frame(values)
  stopifnot(
    all(c("poly_i", "cell_id", "area_km2", "cell_km2") %in% names(overlap)),
    ncol(values) > 0,
    all(vapply(values, is.numeric, logical(1))),
    !any(c("cell_id", "area_km2", "frac") %in% names(values)),
    nrow(overlap) == 0 || max(overlap$poly_i) <= nrow(values))

  if (!nrow(overlap)) {
    out <- tibble::tibble(cell_id = integer())
    for (k in names(values)) out[[k]] <- double()
    out$area_km2 <- double(); out$frac <- double()
    return(out)
  }

  ids    <- sort(unique(overlap$cell_id))
  gi     <- match(overlap$cell_id, ids)                       # group index 1..k, in id order
  sum_by <- function(v) as.vector(rowsum(v, gi, reorder = TRUE))
  a      <- overlap$area_km2

  out <- tibble::tibble(cell_id = as.integer(ids))
  for (k in names(values)) {
    v   <- values[[k]][overlap$poly_i]
    ok  <- !is.na(v)
    den <- sum_by(ifelse(ok, a, 0))
    num <- sum_by(ifelse(ok, v * a, 0))
    out[[k]] <- ifelse(den > 0, num / den, NA_real_)
  }
  out$area_km2 <- sum_by(a)
  out$frac     <- out$area_km2 / overlap$cell_km2[match(ids, overlap$cell_id)]
  out
}
