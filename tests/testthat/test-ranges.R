# range polygons -> checked products: every check has a fixture it must FAIL on

skip_ranges <- function() for (p in c("exactextractr", "wk", "arrow")) testthat::skip_if_not_installed(p)

test_that("the index counts features by type and fingerprints content, not file or order", {
  a <- ranges_index(range_gpkg(), "exported", "id_no")
  expect_equal(a$id, 1:3)
  expect_equal(a$n_feat, c(4L, 1L, 1L)); expect_equal(a$n_polygon, c(2L, 1L, 1L)); expect_equal(a$n_point, c(2L, 0L, 0L)); expect_equal(sum(a$n_other), 0L)
  expect_equal(a$sci_name[2], "Cus, dus")
  b <- ranges_index(range_gpkg(reorder = TRUE), "exported", "id_no")
  expect_identical(b$fp, a$fp)                                        # another file, features in another order
  d <- ranges_index(range_gpkg(edit = TRUE), "exported", "id_no")
  expect_identical(d$fp == a$fp, c(TRUE, FALSE, TRUE))                # one coordinate of species 2 moved
  expect_false(any(ranges_index(range_gpkg(), "exported", "id_no", recipe = "other")$key == a$key))
})

test_that("cells: every overlapped cell, and only those", {
  skip_ranges(); f <- grid10(); a <- grid10_area(f)
  e <- range_cells(ply(sq(2.3, 59.2, 4.1, 59.8)), f, a)
  expect_equal(sort(e$cell_id), 3:5); expect_equal(round(e$cov[order(e$cell_id)], 3), c(0.42, 0.6, 0.06))
  # the same set as terra's touches rule on a general polygon
  x <- ply(sq(2.3, 42.2, 9.7, 51.5)); expect_setequal(range_cells(x, f, a)$cell_id, cells_from_ranges(x, f)$cell_id)
})

test_that("a good range passes; each thing the checks exist to catch fails", {
  skip_ranges(); f <- grid10(); a <- grid10_area(f)
  x <- ply(sq(2.3, 42.2, 9.7, 51.5), sq(12.1, 55.1, 15.9, 58.2)); e <- range_cells(x, f, a)
  k <- range_check(x, e, f)
  expect_true(k$ok); expect_equal(k$n_vertex_out, 0L); expect_equal(k$area_pixel_km2, k$area_km2, tolerance = 1e-3)
  # a polygon whose edges run along cell edges
  g <- ply(sq(2, 42, 9, 51)); expect_true(range_check(g, range_cells(g, f, a), f)$ok)
  # a lost part
  k <- range_check(x, range_cells(x[1, ], f, a), f); expect_false(k$ok_area); expect_false(k$ok_vertex)
  # a stray block of cells
  k <- range_check(x, rbind(e, data.frame(cell_id = 381:400, area_km2 = 9000, cov = 1)), f); expect_false(k$ok_area)
  # no cells at all, and swapped coordinates (the polygon falls off the grid)
  expect_false(range_check(x, e[0, ], f)$ok)
  y <- ply(sq(42.2, 2.3, 51.5, 9.7)); expect_false(range_check(y, e, f)$ok)
  # a repair that turns the delivered ring into another area
  bow <- ply(sf::st_polygon(list(rbind(c(2, 42), c(10, 50), c(10, 42), c(2, 50), c(2, 42)))))
  op  <- sf::sf_use_s2(FALSE); v <- sf::st_make_valid(bow); sf::sf_use_s2(op)      # planar, as range_build() repairs
  k   <- range_check(bow, range_cells(v, f, a), f, x_valid = v); expect_false(k$ok_repair); expect_true(k$ok_area)
})

test_that("a vertex half a metre over a grid line is no missed cell; one ten metres over is", {
  f <- grid10(); a <- terra::rast(grid10_area(f))
  dip <- function(d) ply(sf::st_polygon(list(rbind(c(2, 42), c(9, 42), c(9, 51), c(5.5, 51 + d), c(2, 51), c(2, 42)))))
  e <- range_cells(ply(sq(2, 42, 9, 51)), f, a)                         # the cells without the dip
  k <- range_check(dip(5e-6), e, f); expect_equal(k$n_vertex_out, 0); expect_true(k$ok)
  k <- range_check(dip(1e-4), e, f); expect_equal(k$n_vertex_out, 1); expect_false(k$ok_vertex)
})

test_that("runs of cells give the cells back", {
  r <- cell_runs(c(7, 5, 6, 10, 10))
  expect_equal(r$cell_from, c(5L, 10L)); expect_equal(r$cell_to, c(7L, 10L))
  expect_equal(nrow(cell_runs(integer())), 0L)
})

test_that("a species builds its products; an unchanged source is not rebuilt, an edited or failing one is, a failure is reported", {
  skip_ranges(); f <- grid10(); a <- grid10_area(f); d <- tempfile("store_")
  ix <- ranges_index(range_gpkg(), "exported", "id_no")
  st <- ranges_build(ix, d, "rng_t", f, a, workers = 1, pmtiles = FALSE)
  expect_equal(st$status, rep("built", 3))

  cl <- arrow::read_parquet(range_path(d, 1, ix$key[1], "cell"))
  expect_equal(unique(cl$mdl_key), "rng_t|1")
  expect_setequal(cl$cell_id[cl$in_mask], range_cells(ply(sq(2.3, 42.2, 9.7, 51.5)), f, a)$cell_id)  # not the extinct part, not the points
  expect_setequal(cl$cell_id[cl$presence == 5], range_cells(ply(sq(12.1, 55.1, 15.9, 58.2)), f, a)$cell_id)
  expect_equal(cl$cell_id[cl$from_point], 379L); expect_false(any(cl$in_mask & cl$from_point))
  ck <- arrow::read_parquet(range_path(d, 1, ix$key[1], "check")); expect_true(all(ck$ok)); expect_equal(sum(ck$n_feat), 4)
  c3 <- arrow::read_parquet(range_path(d, 3, ix$key[3], "check")); expect_true(c3$repaired); expect_false(c3$ok)   # recorded, not hidden

  # the GeoParquet holds the delivered features and labels
  con <- .range_con("spatial"); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  g <- DBI::dbGetQuery(con, sprintf("SELECT presence_label, citation, ST_GeometryType(geom)::VARCHAR AS ty FROM '%s'", range_path(d, 1, ix$key[1], "range")))
  expect_equal(sort(unique(g$presence_label)), c("Extant", "Extinct")); expect_equal(sum(g$ty == "POINT"), 2)

  # same content from another file: nothing to do. one coordinate moved: that species only. species 3 is the broken ring,
  # whose stored check never passes, so it alone is tried again each time
  i2 <- ranges_index(range_gpkg(reorder = TRUE), "exported", "id_no")
  expect_equal(ranges_build(i2, d, "rng_t", f, a, workers = 1, pmtiles = FALSE)$status, c("kept", "kept", "built"))
  i3 <- ranges_index(range_gpkg(edit = TRUE), "exported", "id_no")
  expect_equal(ranges_build(i3, d, "rng_t", f, a, workers = 1, pmtiles = FALSE)$status, c("kept", "built", "built"))

  # the index promises a feature the file does not have: a failure with its reason, never a silent gap
  bad <- i3[2, ]; bad$n_feat <- 2L; bad$key <- "bad"
  r   <- ranges_build(bad, d, "rng_t", f, a, workers = 1, pmtiles = FALSE)
  expect_equal(r$status, "failed"); expect_match(r$message, "read 1 of 2 features")
  expect_false(file.exists(range_path(d, 2, "bad", "check")))

  # the database holds exactly the checked cells, and answers by cell
  db <- tempfile(fileext = ".duckdb"); n <- ranges_db(ix[c("id", "key", "sci_name")], d, db)
  expect_equal(n$n_cell, n$n_cell_checked); expect_equal(n$n_species, 3)
  c2 <- DBI::dbConnect(duckdb::duckdb(db, read_only = TRUE)); on.exit(DBI::dbDisconnect(c2, shutdown = TRUE), add = TRUE)
  expect_equal(DBI::dbGetQuery(c2, "SELECT sci_name FROM species_at(379)")$sci_name, "Aus bus")
  expect_error(ranges_db(data.frame(id = 9L, key = "none"), d, tempfile()), "not in the store")
  # a species whose stored check did not pass is built again, the others are kept
  g <- range_path(d, ix$id[1], ix$key[1], "check"); k <- arrow::read_parquet(g); k$ok[1] <- FALSE; arrow::write_parquet(k, g)
  b <- ranges_build(ix[1:2, ], d, "x", f, a, workers = 1); expect_equal(b$status, c("built", "kept"))
  expect_true(all(arrow::read_parquet(g)$ok))
})

test_that("tiles keep every feature and numeric codes, and the tile check fails on a lost one", {
  skip_ranges(); skip_if(!nzchar(Sys.which("tippecanoe")) || !nzchar(Sys.which("pmtiles")))
  f <- grid10(); a <- grid10_area(f); d <- tempfile("store_"); ix <- ranges_index(range_gpkg(), "exported", "id_no")[1, ]
  expect_equal(suppressWarnings(ranges_build(ix, d, "rng_t", f, a, workers = 1, maxzoom = 4))$status, "built")
  p <- range_path(d, 1, ix$key, "pmtiles"); b <- c(2.3, 41.5, 18.6, 58.2)
  expect_true(range_pmtiles_check(p, 4, b, "presence"))
  expect_error(range_pmtiles_check(p, 5, b), "4 of 5 features")
  expect_error(range_pmtiles_check(p, 4, c(2.3, 41.5, 40, 58.2)), "bounds")
  expect_error(range_pmtiles_check(p, 4, b, "presence_label"), "not numeric")
})

test_that("a truncated archive stops; a whole one unpacks once", {
  d <- tempfile("z_"); dir.create(d); f <- file.path(d, "a.txt"); writeLines(rep("range", 5000), f)
  z <- file.path(d, "a.zip"); utils::zip(z, f, flags = "-jq")
  o <- file.path(d, "out")
  expect_equal(unzip_checked(z, o)$status, "unpacked"); expect_equal(unzip_checked(z, o)$status, "kept")
  writeLines("short", file.path(o, "a.txt")); expect_equal(unzip_checked(z, o)$status, "unpacked")     # a damaged copy is redone
  t <- file.path(d, "t.zip"); writeBin(readBin(z, "raw", file.size(z) %/% 2), t)
  expect_error(unzip_checked(t, file.path(d, "o2")), "not a whole zip archive")
})

test_that("the merge input holds the mask only, never overwrites, and compares with itself as equal", {
  skip_ranges(); f <- grid10(); a <- grid10_area(f); d <- tempfile("store_"); o <- tempfile("dist_")
  ix <- ranges_index(range_gpkg(), "exported", "id_no"); ranges_build(ix, d, "rng_t", f, a, workers = 1, pmtiles = FALSE)
  sp <- transform(ix[1:2, ], val = c(5, 1))
  expect_equal(ranges_write_dist(sp, d, o, "rng_t"), 2)
  x  <- arrow::read_parquet(file.path(o, "1.parquet"))
  expect_equal(names(x), c("mdl_key", "cell_id", "val")); expect_equal(unique(x$val), 5); expect_false(379L %in% x$cell_id)
  expect_error(ranges_write_dist(sp, d, o, "rng_t"), "not empty")
  k  <- ranges_compare(sp, d, o, workers = 1); expect_equal(k$jaccard, c(1, 1))
  arrow::write_parquet(x[1:35, ], file.path(o, "1.parquet"))
  expect_equal(ranges_compare(sp[1, ], d, o, workers = 1)$jaccard, 35 / nrow(x))
})
