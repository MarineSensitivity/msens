# IUCN Red List ranges: codes, the mask rule and the WoRMS crosswalk (BirdLife uses the same codes) ----
#
# Everything here is CALLED by workflows/ingest_iucnredlist.org_ranges.qmd and ASSERTED by
# tests/testthat/test-iucn.R, so a rule cannot drift from its test. The attribute codes are those of
# "Mapping Standards and Data Quality for the IUCN Red List Spatial Data" v1.21 (Nov 2025).

#' IUCN range attribute codes
#'
#' The three codes every Red List range polygon and point carries: is the species there (`presence`),
#' how did it get there (`origin`), and when is it there (`seasonal`).
#'
#' @return a tibble `field, code, label`
#' @export
#' @concept iucn
#' @importFrom tibble tribble
#' @examples
#' iucn_range_codes()
iucn_range_codes <- function() tibble::tribble(
  ~field,     ~code, ~label,
  "presence", 1L,    "Extant",
  "presence", 2L,    "Probably Extant",
  "presence", 3L,    "Possibly Extant",
  "presence", 4L,    "Possibly Extinct",
  "presence", 5L,    "Extinct",
  "presence", 6L,    "Presence Uncertain",
  "presence", 7L,    "Expected Additional Range",
  "origin",   1L,    "Native",
  "origin",   2L,    "Reintroduced",
  "origin",   3L,    "Introduced",
  "origin",   4L,    "Vagrant",
  "origin",   5L,    "Origin Uncertain",
  "origin",   6L,    "Assisted Colonisation",
  "seasonal", 1L,    "Resident",
  "seasonal", 2L,    "Breeding Season",
  "seasonal", 3L,    "Non-breeding Season",
  "seasonal", 4L,    "Passage",
  "seasonal", 5L,    "Seasonal Occurrence Uncertain")

#' Label an IUCN range code
#'
#' @param code integer codes
#' @param field `"presence"`, `"origin"` or `"seasonal"`
#' @return character labels; an unknown code is an error, a missing one stays `NA`
#' @export
#' @concept iucn
#' @examples
#' iucn_code_label(c(1, 3), "presence")
iucn_code_label <- function(code, field = c("presence", "origin", "seasonal")) {
  field <- match.arg(field)
  d     <- iucn_range_codes()
  d     <- d[d$field == field, ]
  i     <- match(as.integer(code), d$code)
  bad   <- unique(code[is.na(i) & !is.na(code)])
  if (length(bad)) stop("unknown IUCN ", field, " code: ", paste(bad, collapse = ", "))
  d$label[i]
}

#' Is an IUCN range part inside the mask that constrains a distribution model?
#'
#' The mask is the area where the species may live today: presence Extant, Probably Extant or Possibly
#' Extant (1 to 3), whatever the origin and season. Extinct, possibly extinct, uncertain and expected
#' future areas are recorded by the ingest but never constrain a model.
#'
#' @param presence,origin integer codes (see [iucn_range_codes()])
#' @param presence_ok,origin_ok the codes that count
#' @return logical, `FALSE` for a missing code
#' @export
#' @concept iucn
#' @examples
#' iucn_in_mask(presence = c(1, 3, 4, 5), origin = 1)
iucn_in_mask <- function(presence, origin, presence_ok = 1:3, origin_ok = 1:6) {
  stopifnot(length(origin) %in% c(1L, length(presence)))
  (presence %in% presence_ok) & (rep_len(origin, length(presence)) %in% origin_ok)
}

#' Match IUCN taxa to accepted WoRMS AphiaIDs
#'
#' By name, in a fixed order; the first step that yields a candidate decides:
#' 1. `accepted`: the IUCN name is an accepted WoRMS name;
#' 2. `synonym`: the IUCN name is an unaccepted WoRMS name, followed to its accepted name;
#' 3. `iucn_synonym`: a synonym listed by IUCN is a WoRMS name, followed to its accepted name.
#'
#' A name can be a homonym (the same binomial for two animals). Candidates in another kingdom are never
#' taken; among the rest, one in the IUCN family wins, then one in the IUCN genus. If more than one
#' accepted id still remains the taxon is `ambiguous` and gets no id: a wrong range is worse than none.
#'
#' Step 3 is the loosest: IUCN keeps two species that share a synonym (`Salvelinus perisii` lists a synonym of
#' `Salmo trutta`). When the id it gives already belongs to another taxon matched by its own name, the taxon is
#' `conflict` and gets no id. Two taxa that WoRMS itself lumps (step 2) keep the same id on purpose: their ranges
#' are parts of one accepted species.
#'
#' @param taxa data frame `id_no, scientific_name, kingdom, family` (one row per taxon)
#' @param worms data frame `taxonID, acceptedNameUsageID, scientificName, taxonomicStatus, kingdom, family, genus`
#' @param synonyms optional data frame `id_no, name` of IUCN's own synonyms (binomials)
#' @return `taxa`'s `id_no` with `worms_id` (accepted AphiaID or `NA`), `worms_name`, `match_type`
#'   (`accepted`, `synonym`, `iucn_synonym`, `ambiguous`, `conflict`, `none`) and `family_agrees`
#' @export
#' @concept iucn
#' @importFrom dplyr filter transmute distinct inner_join left_join mutate group_by ungroup summarise bind_rows select n_distinct first if_else
#' @importFrom rlang .data
iucn_match_worms <- function(taxa, worms, synonyms = NULL) {
  stopifnot(
    all(c("id_no", "scientific_name", "kingdom", "family") %in% names(taxa)),
    all(c("taxonID", "acceptedNameUsageID", "scientificName", "taxonomicStatus", "kingdom", "family", "genus") %in% names(worms)),
    "one row per IUCN taxon" = !anyDuplicated(taxa$id_no))
  low <- function(x) tolower(trimws(x))
  w   <- worms |> dplyr::transmute(
    name     = low(.data$scientificName),
    accepted = .data$taxonomicStatus %in% "accepted",
    worms_id = dplyr::if_else(.data$accepted, as.numeric(.data$taxonID), as.numeric(.data$acceptedNameUsageID))) |>
    dplyr::filter(!is.na(.data$worms_id)) |> dplyr::distinct()
  # the accepted record's own classification decides, not the synonym's
  acc <- worms |> dplyr::filter(.data$taxonomicStatus %in% "accepted") |> dplyr::transmute(
    worms_id = as.numeric(.data$taxonID), worms_name = .data$scientificName,
    w_kingdom = low(.data$kingdom), w_family = low(.data$family), w_genus = low(.data$genus))
  tx  <- taxa |> dplyr::transmute(.data$id_no, name = low(.data$scientific_name), kingdom = low(.data$kingdom),
                                  family = low(.data$family), genus = sub(" .*$", "", .data$name))
  cand <- dplyr::bind_rows(
    tx |> dplyr::inner_join(w |> dplyr::filter(.data$accepted),  by = "name", relationship = "many-to-many") |> dplyr::mutate(step = 1L),
    tx |> dplyr::inner_join(w |> dplyr::filter(!.data$accepted), by = "name", relationship = "many-to-many") |> dplyr::mutate(step = 2L),
    if (!is.null(synonyms) && nrow(synonyms))
      synonyms |> dplyr::transmute(.data$id_no, syn = low(.data$name)) |> dplyr::distinct() |>
        dplyr::inner_join(tx, by = "id_no") |>
        dplyr::inner_join(w, by = c("syn" = "name"), relationship = "many-to-many") |> dplyr::mutate(step = 3L)) |>
    dplyr::inner_join(acc, by = "worms_id") |>
    dplyr::filter(is.na(.data$kingdom) | is.na(.data$w_kingdom) | .data$kingdom == .data$w_kingdom) |>
    dplyr::mutate(fam_ok = .data$family %in% NA | (.data$family == .data$w_family) %in% TRUE,
                  gen_ok = (.data$genus == .data$w_genus) %in% TRUE)
  best <- cand |>
    dplyr::group_by(.data$id_no) |> dplyr::filter(.data$step == min(.data$step)) |>
    dplyr::filter(.data$fam_ok | !any(.data$fam_ok)) |>
    dplyr::filter(.data$gen_ok | !any(.data$gen_ok)) |>
    dplyr::summarise(n = dplyr::n_distinct(.data$worms_id), step = dplyr::first(.data$step),
                     worms_id = dplyr::first(.data$worms_id), worms_name = dplyr::first(.data$worms_name),
                     family_agrees = dplyr::first(.data$fam_ok), .groups = "drop") |>
    dplyr::mutate(match_type = dplyr::if_else(.data$n > 1L, "ambiguous", c("accepted", "synonym", "iucn_synonym")[.data$step]),
                  worms_id   = dplyr::if_else(.data$n > 1L, NA_real_, .data$worms_id),
                  worms_name = dplyr::if_else(.data$n > 1L, NA_character_, .data$worms_name),
                  family_agrees = dplyr::if_else(.data$n > 1L, NA, .data$family_agrees))
  own  <- best$worms_id[best$match_type %in% c("accepted", "synonym")]
  hit  <- best$match_type == "iucn_synonym" & best$worms_id %in% own
  best$match_type[hit] <- "conflict"; best$worms_id[hit] <- NA_real_
  best$worms_name[hit] <- NA_character_; best$family_agrees[hit] <- NA
  taxa |> dplyr::select("id_no") |>
    dplyr::left_join(best |> dplyr::select("id_no", "worms_id", "worms_name", "match_type", "family_agrees"), by = "id_no") |>
    dplyr::mutate(match_type = dplyr::if_else(is.na(.data$match_type), "none", .data$match_type))
}

#' Is a WoRMS record marine?
#'
#' The one eligibility rule for a non-bird range: WoRMS says `isMarine` is true. Missing and `0` are both no,
#' brackish-only species included. Birds are not judged here (WoRMS does not hold their marine relevance; see
#' `merge_taxon`).
#'
#' @param is_marine the WoRMS `isMarine` value (`1`, `0`, `NA`, or logical)
#' @return logical, never `NA`
#' @export
#' @concept iucn
#' @examples
#' worms_is_marine_ok(c(1, 0, NA))
worms_is_marine_ok <- function(is_marine) is_marine %in% c(1, TRUE)

#' What rank an IUCN taxon is: species, subspecies or subpopulation
#'
#' Red List downloads mix species with separate assessments of subspecies and subpopulations ("Salmo salar
#' Ireland subpopulation"). Only a species makes a range model; the others are recorded, or the same animal
#' would be drawn twice.
#'
#' @param infra_type,infra_name,subpopulation_name columns of the download's `taxonomy.csv`
#' @return `"species"`, `"subspecies"` or `"subpopulation"`
#' @export
#' @concept iucn
iucn_taxon_level <- function(infra_type, infra_name, subpopulation_name) {
  has <- function(x) !is.na(x) & nzchar(trimws(x))
  ifelse(has(subpopulation_name), "subpopulation", ifelse(has(infra_type) | has(infra_name), "subspecies", "species"))
}

# authalic sphere radius (km): polygons and cells are measured on the SAME sphere, so their areas compare
.R_KM <- 6371.0072

#' Area of longitude-latitude polygons on the sphere, by arithmetic
#'
#' Range maps draw straight edges in longitude and latitude. Between two vertices such an edge encloses, against the
#' equator, `R^2 * dlon * sin(mid) * sin(h) / h` with `mid` the mean latitude and `h` half the latitude difference (radians):
#' exact, however long the edge. A ring is the sum over its edges; a polygon is its outer ring less its holes. It shares
#' no code with the rasterizer, which is the point: it is the independent side of [range_check()].
#'
#' @param x `sf` / `sfc` polygons in EPSG:4326
#' @return numeric km2, one per feature
#' @export
#' @concept iucn
range_area_km2 <- function(x) {
  g  <- sf::st_set_crs(sf::st_geometry(x), NA)
  xy <- wk::wk_coords(g)
  if (!nrow(xy)) return(rep(0, length(g)))
  n   <- nrow(xy); i <- seq_len(n - 1L); j <- i + 1L
  id  <- cumsum(c(TRUE, xy$ring_id[j] != xy$ring_id[i] | xy$part_id[j] != xy$part_id[i] | xy$feature_id[j] != xy$feature_id[i]))
  lon <- xy$x * pi / 180; lat <- xy$y * pi / 180
  h   <- (lat[j] - lat[i]) / 2
  e   <- (lon[j] - lon[i]) * sin((lat[i] + lat[j]) / 2) * ifelse(h == 0, 1, sin(h) / h)
  e[id[j] != id[i]] <- 0                                     # not an edge: the step to the next ring
  ring  <- abs(as.numeric(rowsum(c(e, 0), id)))
  at    <- match(seq_along(ring), id)
  part  <- paste(xy$feature_id[at], xy$part_id[at])
  outer <- !duplicated(part)                                 # the first ring of each polygon
  a     <- tapply(ifelse(outer, ring, -ring), factor(xy$feature_id[at], levels = seq_along(g)), sum)
  a[is.na(a)] <- 0
  .R_KM^2 * as.numeric(a)
}

#' Area of every cell of a longitude-latitude grid
#'
#' @param r a `SpatRaster` in degrees
#' @return a one-layer `SpatRaster` of km2 on the same sphere as [range_area_km2()]
#' @export
#' @concept iucn
grid_area_km2 <- function(r) {
  d <- terra::res(r); y <- terra::yFromRow(r, seq_len(terra::nrow(r)))
  a <- .R_KM^2 * (d[1] * pi / 180) * (sin((y + d[2] / 2) * pi / 180) - sin((y - d[2] / 2) * pi / 180))
  o <- terra::rast(r, nlyrs = 1L); names(o) <- "area_km2"
  terra::setValues(o, rep(a, each = terra::ncol(r)))
}

#' Ask the WoRMS web service about names the local WoRMS export lacks
#'
#' The export msens works from has no AlgaeBase species and no seagrass species (its genera are there), so a name it
#' lacks is not a name WoRMS lacks. Answers are kept in a CSV that is committed with the notebook: a render asks only
#' about names it has never asked about, and works offline once the file is complete.
#'
#' @param names scientific names
#' @param cache_csv the CSV of answers (created or extended)
#' @param ask `FALSE` uses the file alone
#' @return the answers for `names`, one row per candidate: `query, match_type, aphia_id, name, status, valid_id,
#'   valid_name, kingdom, family, is_marine, asked`. A name WoRMS does not know has one row with `match_type` `"none"`.
#' @export
#' @concept iucn
worms_lookup <- function(names, cache_csv, ask = TRUE) {
  nms <- unique(names[!is.na(names)])
  old <- if (file.exists(cache_csv)) readr::read_csv(cache_csv, show_col_types = FALSE, col_types = "cccccccccic") else NULL
  new <- setdiff(nms, old$query)
  if (length(new) && ask) {
    if (!requireNamespace("worrms", quietly = TRUE)) stop("package 'worrms' is required to ask WoRMS")
    for (v in split(new, ceiling(seq_along(new) / 50))) {
      r <- NULL
      for (k in 1:3) { r <- tryCatch(worrms::wm_records_taxamatch(v, marine_only = FALSE), error = function(e) e); if (!inherits(r, "error")) break; Sys.sleep(3 * k) }
      if (inherits(r, "error") && !grepl("204|No content", conditionMessage(r))) stop("WoRMS did not answer: ", conditionMessage(r))
      if (inherits(r, "error")) r <- vector("list", length(v))
      stopifnot("WoRMS answered for another number of names" = length(r) == length(v))
      chr <- function(d, f) if (is.null(d[[f]])) NA_character_ else as.character(d[[f]])
      add <- dplyr::bind_rows(Map(function(d, q) {
        if (!NROW(d)) return(tibble::tibble(query = q, match_type = "none"))
        tibble::tibble(query = q, match_type = chr(d, "match_type"), aphia_id = chr(d, "AphiaID"), name = chr(d, "scientificname"),
                       status = chr(d, "status"), valid_id = chr(d, "valid_AphiaID"), valid_name = chr(d, "valid_name"),
                       kingdom = chr(d, "kingdom"), family = chr(d, "family"), is_marine = as.integer(chr(d, "isMarine")))
      }, r, v))
      add$asked <- as.character(Sys.Date())
      old <- dplyr::bind_rows(old, add)
      readr::write_csv(dplyr::arrange(old, .data$query, .data$aphia_id), cache_csv, na = "")
    }
  }
  if (is.null(old)) return(tibble::tibble(query = character(), match_type = character(), valid_id = character()))
  dplyr::filter(old, .data$query %in% nms)
}

#' Take a WoRMS answer only when it is the same name
#'
#' Accepts an exact match, or a phonetic one (a doubled letter, `-i` for `-ii`), in the family IUCN gives, when all such
#' candidates lead to one accepted id. A nearer or looser match is a different spelling that somebody has to look at: it
#' belongs in the notebook's overrides file, and until then the species stays unmatched and is listed.
#'
#' @param q answers of [worms_lookup()]
#' @param taxa data frame `scientific_name, kingdom, family`
#' @return one row per accepted name: `scientific_name, worms_id, worms_name, is_marine, match_type` (`"web_exact"`, `"web_phonetic"`)
#' @export
#' @concept iucn
worms_pick <- function(q, taxa) {
  low <- function(x) tolower(trimws(x))
  q |>
    dplyr::filter(.data$match_type %in% c("exact", "phonetic"), !is.na(.data$valid_id)) |>
    dplyr::inner_join(dplyr::distinct(taxa, .data$scientific_name, t_kingdom = low(.data$kingdom), t_family = low(.data$family)),
                      by = c("query" = "scientific_name")) |>
    dplyr::filter(is.na(.data$t_kingdom) | is.na(.data$kingdom) | low(.data$kingdom) == .data$t_kingdom) |>
    dplyr::mutate(fam = (low(.data$family) == .data$t_family) %in% TRUE) |>
    dplyr::filter(.data$match_type == "exact" | .data$fam) |>
    dplyr::group_by(scientific_name = .data$query) |>
    dplyr::filter(.data$match_type == "exact" | !any(.data$match_type == "exact")) |>
    dplyr::filter(.data$fam | !any(.data$fam)) |>
    dplyr::filter(dplyr::n_distinct(.data$valid_id) == 1L) |>
    dplyr::summarise(worms_id = as.numeric(dplyr::first(.data$valid_id)), worms_name = dplyr::first(.data$valid_name),
                     is_marine = max(c(.data$is_marine, -1L), na.rm = TRUE), match_type = paste0("web_", dplyr::first(.data$match_type)), .groups = "drop") |>
    dplyr::mutate(is_marine = dplyr::if_else(.data$is_marine < 0, NA_integer_, as.integer(.data$is_marine)))
}
