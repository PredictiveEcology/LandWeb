testthat::local_edition(3)

## The burn summaries' fire-record checks (R/fire_records.R), on tiny .dbf tables and empty files.

skip_if_not_installed("foreign")

fr <- new.env()
sys.source(file.path(test_path("..", ".."), "R", "fire_records.R"), envir = fr)

## The path of a shapefile whose .dbf holds the fire years `year` in column `col`. No .shp is
## written: the check reads only the table.
nfdb_with <- function(year, col = "YEAR", env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  d <- data.frame(year)
  names(d) <- col
  foreign::write.dbf(d, file.path(dir, "NFDB_poly_test.dbf"))
  file.path(dir, "NFDB_poly_test.shp")
}

test_that("a window from 1972 on, or one with an NA, needs no NFDB fire before 1972", {
  shp <- nfdb_with(c(1985, 2001, -9999))
  expect_identical(fr$fire_records_pre1972(shp, c(1972L, 2025L)), shp)
  expect_identical(fr$fire_records_pre1972(shp, c(NA_integer_, NA_integer_)), shp)
  expect_identical(fr$fire_records_pre1972(shp, c(1960L, NA_integer_)), shp)
})

test_that("a window before 1972 passes when the NFDB record reaches back to its first year", {
  shp <- c(nfdb_with(1985), nfdb_with(c(1960, 1965, -9999), col = "FIRE_YEAR"))
  expect_identical(fr$fire_records_pre1972(shp, c(1960L, 2025L)), shp)
  ## a window that ends before 1972
  expect_identical(fr$fire_records_pre1972(shp, c(1960L, 1965L)), shp)
})

test_that("a window before 1972 stops when the NFDB record starts after its first year", {
  ## 1972 is NBAC's, -9999 is undated
  shp <- nfdb_with(c(1965, 1972, -9999))
  expect_error(fr$fire_records_pre1972(shp, c(1960L, 2025L)), "records in .* start in 1965")
  shp <- nfdb_with(c(1980, -9999))
  expect_error(fr$fire_records_pre1972(shp, c(1960L, 2025L)), "hold no fire before 1972")
})

test_that("an NFDB table with no year column stops with that cause", {
  shp <- nfdb_with(1965, col = "FIREYR")
  expect_error(fr$fire_records_pre1972(shp, c(1960L, 2025L)), "no YEAR or FIRE_YEAR column")
})

test_that("the NFDB set leaves out pre-1972 partitions, as fireregimetools' fetch does", {
  dir <- withr::local_tempdir()
  shp <- c(
    "NBAC_1972to2025_20260513.shp",
    "NFDB_poly_20250630.shp",
    "NFDB_poly_pre1972_20250630.shp"
  )
  file.create(file.path(dir, shp))
  sets <- fr$fire_records_sets(dir, full.names = FALSE)
  expect_identical(sets$NBAC, "NBAC_1972to2025_20260513.shp")
  expect_identical(sets$NFDB, "NFDB_poly_20250630.shp")
})

test_that("a pre1972 in the directory's name keeps the NFDB set", {
  dir <- file.path(withr::local_tempdir(), "x_pre1972_y")
  dir.create(dir)
  file.create(file.path(dir, c("NFDB_poly_20250630.shp", "NFDB_poly_pre1972_20250630.shp")))
  expect_identical(fr$fire_records_sets(dir, full.names = FALSE)$NFDB, "NFDB_poly_20250630.shp")
  full <- fr$fire_records_sets(dir)$NFDB
  expect_identical(basename(full), "NFDB_poly_20250630.shp")
})
