# the IUCN range rules (codes, mask, WoRMS crosswalk) and the areas

test_that("codes label, and an unknown code stops", {
  expect_equal(iucn_code_label(c(1, 3, NA), "presence"), c("Extant", "Possibly Extant", NA))
  expect_equal(iucn_code_label(4, "origin"), "Vagrant")
  expect_equal(iucn_code_label(2:3, "seasonal"), c("Breeding Season", "Non-breeding Season"))
  expect_error(iucn_code_label(9, "presence"), "unknown IUCN presence code: 9")
})

test_that("the mask is presence 1 to 3 of any origin; extinct, uncertain and future areas are out", {
  expect_equal(iucn_in_mask(1:7, 1), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(iucn_in_mask(c(1, 1, 1), c(1, 3, 4)), c(TRUE, TRUE, TRUE))
  expect_equal(iucn_in_mask(c(1, 1), c(1, 4), origin_ok = c(1:3, 5:6)), c(TRUE, FALSE))
  expect_false(iucn_in_mask(NA, 1))
})

worms <- tibble::tribble(
  ~taxonID, ~acceptedNameUsageID, ~scientificName,   ~taxonomicStatus, ~kingdom,   ~family,       ~genus,
  1, 1,  "Gadus morhua",       "accepted",   "Animalia", "Gadidae",     "Gadus",
  2, 1,  "Gadus callarias",    "unaccepted", "Animalia", "Gadidae",     "Gadus",
  3, 3,  "Aus bus",            "accepted",   "Animalia", "Aidae",       "Aus",
  4, 4,  "Aus bus",            "accepted",   "Animalia", "Zeidae",      "Aus",
  5, 5,  "Cus dus",            "accepted",   "Plantae",  "Cidae",       "Cus",
  6, 6,  "Eus fus",            "accepted",   "Animalia", "Eidae",       "Eus",
  7, 7,  "Eus fus",            "accepted",   "Animalia", "Eidae",       "Eus",
  8, NA, "Gus nullus",         "unaccepted", "Animalia", "Gidae",       "Gus")
tax <- function(id, nm, k = "ANIMALIA", f = NA) data.frame(id_no = id, scientific_name = nm, kingdom = k, family = f)

test_that("WoRMS: accepted name, unaccepted name followed, IUCN synonym followed", {
  m <- iucn_match_worms(rbind(tax(10, "Gadus morhua", f = "GADIDAE"), tax(11, "Gadus callarias", f = "GADIDAE")), worms)
  expect_equal(m$worms_id,   c(1, 1))
  expect_equal(m$match_type, c("accepted", "synonym"))
  expect_equal(m$worms_name, rep("Gadus morhua", 2))
  m <- iucn_match_worms(tax(12, "Morhua vulgaris"), worms, synonyms = data.frame(id_no = 12, name = "Gadus callarias"))
  expect_equal(m$worms_id, 1); expect_equal(m$match_type, "iucn_synonym")
})

test_that("WoRMS: a homonym goes to the IUCN family; unresolved it gets NO id; another kingdom never matches", {
  m <- iucn_match_worms(
    rbind(tax(20, "Aus bus", f = "ZEIDAE"), tax(21, "Eus fus", f = "EIDAE"), tax(22, "Cus dus"), tax(23, "Gus nullus"),
          tax(24, "No such")), worms)
  expect_equal(m$worms_id,   c(4, NA, NA, NA, NA))
  expect_equal(m$match_type, c("accepted", "ambiguous", "none", "none", "none"))
  expect_equal(m$id_no, 20:24)
})

test_that("WoRMS: an IUCN synonym never takes an id that another taxon holds by its own name", {
  t2  <- rbind(tax(30, "Gadus morhua", f = "GADIDAE"), tax(31, "Xus yus", f = "GADIDAE"))
  syn <- data.frame(id_no = 31, name = "Gadus callarias")
  m   <- iucn_match_worms(t2, worms, syn)
  expect_equal(m$match_type, c("accepted", "conflict")); expect_equal(m$worms_id, c(1, NA))
  # alone, the same synonym does match
  expect_equal(iucn_match_worms(t2[2, ], worms, syn)$match_type, "iucn_synonym")
  # a species WoRMS itself lumps keeps the shared id
  m   <- iucn_match_worms(rbind(t2[1, ], tax(32, "Gadus callarias", f = "GADIDAE")), worms)
  expect_equal(m$worms_id, c(1, 1))
})

test_that("only WoRMS isMarine true is marine: brackish-only, unknown and freshwater are not", {
  expect_equal(worms_is_marine_ok(c(1, 0, NA)), c(TRUE, FALSE, FALSE))
  expect_equal(worms_is_marine_ok(c(TRUE, FALSE)), c(TRUE, FALSE))
})

test_that("subspecies and subpopulations are told from species", {
  expect_equal(iucn_taxon_level(c(NA, "ssp.", "", NA), c(NA, "manatus", "", NA), c(NA, NA, "", "Ireland subpopulation")),
               c("species", "subspecies", "species", "subpopulation"))
})

test_that("areas: polygon arithmetic equals the grid's cells, at high latitude too", {
  skip_if_not_installed("wk")
  r <- terra::rast(grid10()); a <- terra::values(grid_area_km2(r), mat = FALSE)
  expect_equal(range_area_km2(ply(sq(0, 40, 20, 60))), sum(a), tolerance = 1e-9)
  expect_equal(range_area_km2(ply(sq(0, 59, 1, 60))), a[1], tolerance = 1e-9)
  # the whole sphere
  expect_equal(range_area_km2(ply(sq(-180, -90, 180, 90))), 4 * pi * 6371.0072^2, tolerance = 1e-9)
})

test_that("areas: long slanted edges, holes, several parts and a shared border come out exact", {
  skip_if_not_installed("wk")
  # a triangle with a 60-degree edge, against the same triangle cut into 6,000 steps of its own straight edges
  t1  <- rbind(c(0, 0), c(60, 0), c(60, 60), c(0, 0))
  cut <- function(p) do.call(rbind, lapply(1:3, function(k) cbind(seq(p[k, 1], p[k + 1, 1], length.out = 2001), seq(p[k, 2], p[k + 1, 2], length.out = 2001))[if (k < 3) -2001 else 1:2001, ]))
  expect_equal(range_area_km2(ply(sf::st_polygon(list(t1)))), range_area_km2(ply(sf::st_polygon(list(cut(t1))))), tolerance = 1e-9)
  # analytic: R^2 * integral of (1 - lon-fraction) cos(lat): 60 deg, edge lat = lon
  expect_equal(range_area_km2(ply(sf::st_polygon(list(t1)))), 6371.0072^2 * (1 - cos(pi / 3)), tolerance = 1e-9)
  hole <- sf::st_polygon(list(sq(2, 42, 10, 50)[[1]], sq(4, 44, 6, 46)[[1]][5:1, ]))
  a    <- function(...) range_area_km2(ply(...))
  expect_equal(a(hole), a(sq(2, 42, 10, 50)) - a(sq(4, 44, 6, 46)), tolerance = 1e-9)
  expect_equal(a(sf::st_multipolygon(list(sq(0, 40, 1, 41), sq(5, 45, 6, 46)))), a(sq(0, 40, 1, 41)) + a(sq(5, 45, 6, 46)), tolerance = 1e-9)
  expect_equal(range_area_km2(ply(sq(0, 40, 1, 41), hole)), c(a(sq(0, 40, 1, 41)), a(hole)), tolerance = 1e-9)
})

test_that("a WoRMS web answer counts only when it is the same name in the same family", {
  q <- tibble::tribble(
    ~query,             ~match_type, ~valid_id, ~valid_name,           ~kingdom,   ~family,            ~is_marine,
    "Halophila ovalis", "exact",     "208930",  "Halophila ovalis",    "Plantae",  "Hydrocharitaceae", 1L,
    "Aipysurus eydouxii", "phonetic", "1",      "Aipysurus eydouxi",   "Animalia", "Elapidae",         1L,
    "Fowlea punctulata", "near_2",   "2",       "Fowleria variegata",  "Animalia", "Apogonidae",       1L,
    "Lilaeopsis occ",   "phonetic",  "3",       "Limnadopsis occ",     "Animalia", "Limnadiidae",      NA,
    "Two ids",          "exact",     "4",       "a",                   "Animalia", "Xidae",            1L,
    "Two ids",          "exact",     "5",       "b",                   "Animalia", "Xidae",            1L,
    "Brackish only",    "exact",     "6",       "Brackish only",       "Animalia", "Xidae",            0L)
  tx <- data.frame(scientific_name = c("Halophila ovalis", "Aipysurus eydouxii", "Fowlea punctulata", "Lilaeopsis occ", "Two ids", "Brackish only"),
                   kingdom = c("PLANTAE", "ANIMALIA", "ANIMALIA", "PLANTAE", "ANIMALIA", "ANIMALIA"),
                   family  = c("HYDROCHARITACEAE", "ELAPIDAE", "COLUBRIDAE", "APIACEAE", "XIDAE", "XIDAE"))
  m <- worms_pick(q, tx)
  expect_setequal(m$scientific_name, c("Halophila ovalis", "Aipysurus eydouxii", "Brackish only"))
  expect_equal(worms_is_marine_ok(m$is_marine[match(c("Halophila ovalis", "Brackish only"), m$scientific_name)]), c(TRUE, FALSE))
  expect_equal(m$match_type[m$scientific_name == "Aipysurus eydouxii"], "web_phonetic")
})

test_that("the WoRMS lookup reads its cache without asking again", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("query,match_type,aphia_id,name,status,valid_id,valid_name,kingdom,family,is_marine,asked", "Aus bus,exact,1,Aus bus,accepted,1,Aus bus,Animalia,Aidae,1,2026-12-23"), f)
  expect_equal(worms_lookup(c("Aus bus", "Not asked"), f, ask = FALSE)$query, "Aus bus")
  expect_equal(nrow(worms_lookup("Not asked", tempfile(), ask = FALSE)), 0L)
})
