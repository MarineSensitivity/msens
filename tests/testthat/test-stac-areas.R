# sdm:areas and sdm:reviews (sdm extension 1.1.0). msens writes an area only where a release
# records one (dataset.is_mask: the mask layers of the merged model) and otherwise only what a
# workflow hands over in a table; a review always comes from a table. nothing is invented.

areas_fx_ds <- function() rbind(
  stac_golden_ds("ms_merge", "suitability", "static", "MarineSensitivity", "merge", "Merged models", "m"),
  stac_golden_ds("am", "suitability", "static", "AquaMaps", "am", "AquaMaps", "a", is_mask = FALSE),
  stac_golden_ds("rng_iucn", "binary", "static", "IUCN", "iucn", "IUCN Range", "r",
                 citation = "IUCN Red List. Version 2025-2.", is_mask = TRUE),
  stac_golden_ds("zz_new", "binary", "static", "Somebody", "zz short", NA_character_, "z", citation = "", is_mask = TRUE),
  stac_golden_ds("ch_fws", "binary", "static", "USFWS", NA_character_, NA_character_, "c", is_mask = TRUE))

# ---- stac_mask_areas(): the constraint a release records ---------------------------------------

test_that("each dataset flagged is_mask is one mask area of the merged dataset, with what the table records", {
  cfg <- stac_cfg("v11")
  m   <- stac_mask_areas(areas_fx_ds(), cfg)
  expect_equal(m$ds_key, rep("ms_merge", 3)); expect_true(all(is.na(m$mdl_key)))
  expect_equal(m$mask_ds_key, c("rng_iucn", "zz_new", "ch_fws"))                 # in the order of the table
  desc <- paste("Mask layer of the merged model (is_mask in the release's dataset table): the merged surface of a",
                "taxon that has a surface in this dataset is kept only inside the taxon's mask layers.")
  expect_identical(stac_areas(m, "ms_merge"), list(
    # scheme from the key, citation from the dataset, href its own Collection in the catalog
    list(roles = list("mask"), title = "IUCN Range", description = desc, scheme = "iucn_range",
         href = "https://file.marinesensitivity.org/stac/v11/rng_iucn/collection.json",
         citation = "IUCN Red List. Version 2025-2."),
    # a key msens does not know gets no scheme; an empty citation is no citation; title falls back to name_short
    list(roles = list("mask"), title = "zz short", description = desc,
         href = "https://file.marinesensitivity.org/stac/v11/zz_new/collection.json"),
    # ...and then to the key
    list(roles = list("mask"), title = "ch_fws", description = desc, scheme = "critical_habitat",
         href = "https://file.marinesensitivity.org/stac/v11/ch_fws/collection.json")))
  # never a gazetteer reference: the ranges are not entries of one
  expect_true(all(is.na(m$gazetteer))); expect_true(all(lengths(m$ids) == 0))
  # a dataset that is not flagged (FALSE or NA) is not a mask; the mask layers themselves get no area
  expect_null(stac_areas(m, "am")); expect_null(stac_areas(m, "rng_iucn"))
})

test_that("no mask area is invented: no is_mask column, no merged dataset, or nothing flagged", {
  cfg <- stac_cfg("v11"); ds <- areas_fx_ds()
  expect_null(stac_mask_areas(ds[, setdiff(names(ds), "is_mask")], cfg))          # v1: no such column
  expect_null(stac_mask_areas(ds[ds$ds_key != "ms_merge", ], cfg))               # nothing to mask
  none <- ds; none$is_mask <- c(NA, FALSE, FALSE, NA, FALSE)
  expect_null(stac_mask_areas(none, cfg))
  # the merged dataset flagged by mistake does not mask itself
  self <- ds; self$is_mask <- self$ds_key %in% c("ms_merge", "rng_iucn")
  expect_equal(stac_mask_areas(self, cfg)$mask_ds_key, "rng_iucn")
  # the schemes msens knows
  expect_equal(msens:::MASK_SCHEMES[["rng_iucn"]], "iucn_range")
  expect_setequal(names(msens:::MASK_SCHEMES), c("rng_iucn", "bl", "rng_fws", "rng_turtle_swot_dps", "ch_nmfs",
                                                 "ch_fws", "ca_nmfs", "dps_nmfs"))
})

# ---- stac_areas(): what a workflow supplies ---------------------------------------------------

test_that("stac_areas turns the rows of a dataset into Area Objects, blank cells absent", {
  a <- stac_golden_areas()
  expect_identical(stac_areas(a, "am"), list(list(
    roles = list("mask"), title = "FAO major fishing areas of the species", scheme = "fao_areas",
    gazetteer = "https://example.org/places", ids = list(27L, 34L),
    citation = "FAO (2020) Major fishing areas. https://example.org/fao")))
  expect_identical(stac_areas(a, "gm")[[1]]$roles, list("background", "mask"))   # `;` separates roles
  # a row that names a model is that model's only; the dataset's rows come first, in row order
  expect_length(stac_areas(a, "am", mdl_key = "am|Fis-1"), 2)
  expect_equal(stac_areas(a, "am", mdl_key = "am|Fis-1")[[2]]$title, "Regional patch")
  expect_length(stac_areas(a, "am", mdl_key = "am|Fis-2"), 1)
  # nothing for a dataset without a row, and nothing from no table
  expect_null(stac_areas(a, "bl")); expect_null(stac_areas(NULL, "am"))
  expect_null(stac_areas(a[0, ], "am"))
  expect_error(stac_areas(a, c("am", "gm")), "one dataset key")
  expect_error(stac_areas(a, "am", mdl_key = c("a", "b")), "one model key")
})

test_that("ids: text of digits and whole numbers are numbers, anything else strings; list columns pass", {
  one <- function(ids) stac_areas(data.frame(ds_key = "am", roles = "mask", gazetteer = "https://example.org/places",
                                             ids = ids), "am")[[1]]$ids
  expect_identical(one("27; 34"), list(27L, 34L))
  expect_identical(one("marine_realms:3;marine_realms:11"), list("marine_realms:3", "marine_realms:11"))
  expect_identical(one("27;fao:34"), list("27", "fao:34"))                       # mixed: all strings
  expect_identical(one(8364), list(8364L))                                       # a numeric column (MRGID)
  expect_null(one(NA)); expect_null(one(""))
  l <- data.frame(ds_key = "am", gazetteer = "https://example.org/places")
  l$roles <- list(c("background", "mask")); l$ids <- list(c("a", "b"))
  expect_identical(stac_areas(l, "am"), list(list(
    roles = list("background", "mask"), gazetteer = "https://example.org/places", ids = list("a", "b"))))
})

test_that("an areas table without what the specification requires is refused, naming the row", {
  expect_error(stac_areas(data.frame(ds_key = "am", scheme = "fao_areas"), "am"), "needs the columns ds_key and roles")
  expect_error(stac_areas(list(ds_key = "am", roles = "mask"), "am"), "must be a data frame")
  expect_error(stac_areas(data.frame(ds_key = c("am", "am"), roles = c("mask", " ")), "am"), "at least one role")
  expect_error(stac_areas(data.frame(ds_key = NA, roles = "mask"), "am"), "needs a ds_key")
  # identifiers are strings or whole numbers
  expect_error(stac_areas(data.frame(ds_key = "am", mdl_key = "am|1", roles = "mask", ids = 1.5), "am", "am|1"),
               "whole numbers")
})

# ---- stac_reviews() ---------------------------------------------------------------------------

test_that("stac_reviews turns the rows of a dataset into Review Objects", {
  r <- stac_golden_reviews()
  expect_identical(stac_reviews(r, "am"), list(list(
    reviewer = list(id = "https://example.org/reviewers/7", affiliation = "Example Institute"),
    date = "2026-11-20", rating = 4L, comment = "Core range is right.", version = "v11")))
  both <- stac_reviews(r, "am", mdl_key = "am|Fis-1")
  expect_length(both, 2)
  expect_identical(both[[2]], list(reviewer = list(id = "https://example.org/reviewers/8"), date = "2026-11-21",
                                   rating = 2L, comment = "Too far north.", version = "v11"))
  expect_null(stac_reviews(r, "gm")); expect_null(stac_reviews(NULL, "am"))
  # a Date column, and a review that only says the surface was looked at
  seen <- stac_reviews(data.frame(ds_key = "am", reviewer_name = "Reviewer A", date = as.Date("2026-12-01")), "am")
  expect_identical(seen, list(list(reviewer = list(name = "Reviewer A"), date = "2026-12-01")))
})

test_that("a review needs its own date and a reviewer who is not a contact detail", {
  ok <- data.frame(ds_key = "am", reviewer_id = "https://example.org/reviewers/7", date = "2026-11-20")
  expect_length(stac_reviews(ok, "am"), 1)
  # PERMANENT: the day of a review is never filled in with today's date
  expect_error(stac_reviews(transform(ok, date = NA), "am"), "every review needs a date")
  expect_error(stac_reviews(ok[, c("ds_key", "reviewer_id")], "am"), "needs the columns ds_key and date")
  expect_error(stac_reviews(ok[, c("ds_key", "date")], "am"), "reviewer_name, reviewer_id or reviewer_affiliation")
  # a STAC document is public: no email address, and an id is a URL (stacsdm4r's rule, with the row)
  e <- expect_error(stac_reviews(data.frame(ds_key = "am", reviewer_name = "someone@example.org", date = "2026-11-20"), "am"),
                    class = "sdm_contact_detail")
  expect_match(conditionMessage(e), "reviews, row for ds_key 'am'", fixed = TRUE)
  expect_error(stac_reviews(transform(ok, reviewer_id = "reviewer-7"), "am"), class = "sdm_contact_detail")
  expect_error(stac_reviews(transform(ok, rating = 6), "am"), "whole number from 1 to 5")
  # a rating that is not a number is refused, not dropped with a warning
  expect_error(stac_reviews(transform(ok, rating = "good"), "am"), "whole number from 1 to 5")
  expect_error(stac_reviews(transform(ok, date = "20 November"), "am"), "YYYY-MM-DD")
})

# ---- in the nodes and in stac_build() ---------------------------------------------------------

test_that("areas and reviews go on the dataset's Collection and Item under 1.1.0, after the rest of the block", {
  cfg <- stac_cfg("v11"); ds <- stac_golden_ds("am", source_broad = "AquaMaps")
  a <- stac_golden_areas(); r <- stac_golden_reviews()
  p <- stac_sdm_props(ds, areas = a, reviews = r)
  expect_equal(names(p), paste0("sdm:", c("response_type", "method", "source_authority", "temporal_interval",
                                          "value_unit", "value_range", "areas", "reviews")))
  # arrays of an area on one line, as every array msens writes
  expect_identical(p[["sdm:areas"]][[1]]$roles, I("mask")); expect_identical(p[["sdm:areas"]][[1]]$ids, I(c(27L, 34L)))
  for (node in list(stac_dataset_collection(ds, cfg, areas = a, reviews = r),
                    stac_model_cell_item(ds, cfg, areas = a, reviews = r),
                    stac_model_cell_item(ds, cfg, id_field = "mdl_seq", areas = a, reviews = r))) {
    v <- stacsdm4r::sdm_validate(as.character(msens:::.stac_json(node)), advice = FALSE)
    expect_true(v$ok); expect_equal(v$schema, "sdm-1.1.0")
    blk <- if (node$type == "Feature") node$properties else node
    expect_identical(blk[["sdm:areas"]], p[["sdm:areas"]]); expect_identical(blk[["sdm:reviews"]], p[["sdm:reviews"]])
  }
  # a dataset with no row gets neither key
  expect_false(any(c("sdm:areas", "sdm:reviews") %in% names(stac_sdm_props(stac_golden_ds("bl"), areas = a, reviews = r))))
})

test_that("sdm:areas and sdm:reviews came with 1.1.0: a table handed over for 1.0.0 is refused", {
  cfg <- stac_cfg("v11"); ds <- stac_golden_ds("am", source_broad = "AquaMaps")
  a <- stac_golden_areas(); r <- stac_golden_reviews()
  msg <- "need sdm_version = \"1.1.0\""
  expect_error(stac_sdm_props(ds, sdm_version = "1.0.0", areas = a), msg, fixed = TRUE)
  expect_error(stac_sdm_props(ds, sdm_version = "1.0.0", reviews = r), msg, fixed = TRUE)
  expect_error(stac_dataset_collection(ds, cfg, sdm_version = "1.0.0", areas = a), msg, fixed = TRUE)
  expect_error(stac_model_cell_item(ds, cfg, sdm_version = "1.0.0", reviews = r), msg, fixed = TRUE)
  con <- stac_golden_con_v9(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d <- tempfile("stac_"); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_error(stac_build("v9", dir_out = d, con = con, sdm_version = "1.0.0", areas = a), msg, fixed = TRUE)
  expect_false(dir.exists(d))
})

test_that("stac_build writes the recorded mask layers first, then the supplied areas; 1.0.0 writes neither", {
  ds  <- areas_fx_ds()
  mdl <- data.frame(mdl_key = paste0(ds$ds_key, "|1"), ds_key = ds$ds_key, stringsAsFactors = FALSE)
  con <- stac_golden_con(ds, mdl); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d1 <- tempfile("stac_"); d0 <- tempfile("stac_"); on.exit(unlink(c(d1, d0), recursive = TRUE), add = TRUE)
  own <- data.frame(ds_key = c("ms_merge", "am"), roles = "mask", scheme = c("eez", "fao_areas"),
                    title = c("US Exclusive Economic Zone", "FAO areas"))
  suppressMessages(stac_build("v11", dir_out = d1, con = con, areas = own))
  rd <- function(d, k, f = "collection.json") jsonlite::fromJSON(file.path(d, "v11", k, f), simplifyVector = FALSE)
  got <- rd(d1, "ms_merge")[["sdm:areas"]]
  expect_equal(vapply(got, function(a) a$scheme %||% NA_character_, ""), c("iucn_range", NA, "critical_habitat", "eez"))
  expect_identical(rd(d1, "ms_merge", "msens-v11-ms_merge-model_cell.json")$properties[["sdm:areas"]], got)
  expect_equal(rd(d1, "am")[["sdm:areas"]], list(list(roles = list("mask"), title = "FAO areas", scheme = "fao_areas")))
  expect_null(rd(d1, "rng_iucn")[["sdm:areas"]])
  # the same release in 1.0.0: the flag is not written, no document carries the field
  suppressMessages(stac_build("v11", dir_out = d0, con = con, sdm_version = "1.0.0"))
  all0 <- unlist(lapply(list.files(d0, recursive = TRUE, full.names = TRUE), readLines))
  expect_false(any(grepl("sdm:areas|sdm:reviews|sdm:spatial_key|sdm:value_column|oceanmetrics.io/stac-sdm", all0)))
  expect_true(any(grepl("marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json", all0, fixed = TRUE)))
})
