# Extracted from test-cog-store.R:95

# prequel ----------------------------------------------------------------------
mk_con <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  con
}
seed_surface <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE mc (mdl_seq INTEGER, cell_id BIGINT, val TINYINT)")
  DBI::dbExecute(con, "INSERT INTO mc VALUES
    (1, 10, 5), (1, 11, 7), (1, 12, 9),
    (2, 10, 5), (2, 11, 7), (2, 12, 8),
    (3, 12, 9), (3, 10, 5), (3, 11, 7)")   # same payload as 1, inserted out of order
  con
}

# test -------------------------------------------------------------------------
fake <- withr::local_tempfile(fileext = ".sh")
writeLines(c("#!/bin/sh", "exit 1"), fake)
Sys.chmod(fake, "0755")
expect_equal(cog_store_index("global05", aws = fake), character())
noisy <- withr::local_tempfile(fileext = ".sh")
writeLines(c("#!/bin/sh", "echo 'An error occurred (AccessDenied)' >&2", "exit 1"), noisy)
Sys.chmod(noisy, "0755")
expect_error(cog_store_index("global05", aws = noisy), "failed")
