testthat::local_edition(3)

## The province-wide pooling of report 04 (R/province_pool.R), on small synthetic inputs.

skip_if_not_installed("data.table")
library(data.table)

root <- test_path("..", "..")
pp <- new.env()
for (f in c("fma_boundary_change.R", "report_data.R", "report04_data.R", "province_pool.R")) {
  sys.source(file.path(root, "R", f), envir = pp)
}
ac <- c("Young", "Immature", "Mature", "Old")

## leadingShare rows as nrvtools::leadingVegByAgeClass() writes them: counts over the forest pixels,
## "All species" the sum over types, every type x age class present
shares_of <- function(counts, keys) {
  n <- sum(counts$px)
  all <- counts[, .(px = sum(px)), by = ageClass][, vegType := "All species"]
  d <- rbind(counts, all, use.names = TRUE)
  d <- CJ(vegType = unique(d$vegType), ageClass = ac)[d, on = c("vegType", "ageClass"), px := i.px]
  d[is.na(px), px := 0]
  d[, value := px / n][, px := NULL]
  cbind(keys, d)
}

test_that(".lw_shares_to_px() recovers the counts, and stops on a wrong forest count", {
  counts <- data.table(
    vegType = c("Pine", "Pine", "Decid"),
    ageClass = c("Young", "Old", "Mature"),
    px = c(3, 4, 7)
  )
  sh <- shares_of(counts, data.table(tenure = "A", rep = 1L, time = 700L))
  x <- pp$.lw_shares_to_px(
    sh,
    data.table(tenure = "A", rep = 1L, time = 700L, n = 14),
    c("tenure", "rep", "time")
  )
  expect_equal(x$px[order(vegType, ageClass), px], c(7, 4, 3))
  expect_lt(x$max_frac, 1e-9)
  ## a count one pixel off makes the products fractional
  expect_error(
    pp$.lw_shares_to_px(
      sh,
      data.table(tenure = "A", rep = 1L, time = 700L, n = 15),
      c("tenure", "rep", "time")
    ),
    "not a whole number"
  )
  ## a landscape without a count
  expect_error(
    pp$.lw_shares_to_px(
      sh,
      data.table(tenure = "A", rep = 2L, time = 700L, n = 14),
      c("tenure", "rep", "time")
    ),
    "not of the same landscapes"
  )
})

test_that(".pool_metrics() weights each tenure by its forest pixels", {
  ## one landscape; tenure A: 10 px, all young pine; tenure B: 30 px, 20 old decid and 10 old pine
  px <- data.table(
    rep = 1L,
    time = 700L,
    vegType = c("Pine", "Decid", "Pine"),
    ageClass = c("Young", "Old", "Old"),
    px = c(10, 20, 10)
  )
  forest <- data.table(rep = 1L, time = 700L, n = c(10, 30))
  patch <- data.table(rep = 1L, time = 700L, min_patch_ha = 100L, value = c(5, 7))
  m <- pp$.pool_metrics(px, forest, patch, c("Decid", "Fir", "Pine"), ac)
  age <- m$age[match(ac, ageClass), value]
  expect_equal(age, c(10, 0, 0, 30) / 40)
  ## shares of forest led, with the set's absent type at 0
  expect_equal(m$share[match(c("Decid", "Fir", "Pine"), vegType), value], c(20, 0, 20) / 40)
  ## a type's own age structure only where it is present
  expect_false("Fir" %in% m$type$vegType)
  expect_equal(m$type[vegType == "Pine"][match(c("Young", "Old"), ageClass), value], c(0.5, 0.5))
  expect_equal(sum(m$type[vegType == "Pine", value]), 1)
  expect_equal(m$patch$value, 12)
})

test_that(".pool_metrics() drops a landscape without forest from the shares", {
  px <- data.table(rep = 1L, time = 700L, vegType = "Pine", ageClass = "Old", px = 4)
  forest <- data.table(rep = 1:2, time = 700L, n = c(4, 0))
  m <- pp$.pool_metrics(px, forest, NULL, "Pine", ac)
  expect_identical(unique(m$age$rep), 1L)
  expect_identical(unique(m$share$rep), 1L)
  expect_null(m$patch)
})

## two groups' parts: AB tenures A (group 1) and B (group 2), SK tenure C (group 2); two landscapes
## in every group, a third only in group 1
make_part <- function(sa, tenures, provinces, lands) {
  ten <- data.table(
    tenure = tenures,
    name = paste("Tenure", tenures),
    province = provinces,
    study_area = sa
  )
  forest_nrv <- CJ(tenure = tenures, rep = lands$rep)[lands, on = "rep"]
  forest_nrv[, n := 10 * match(tenure, LETTERS)]
  ## each tenure: half its forest old pine, half young decid
  px_nrv <- rbind(
    forest_nrv[, .(tenure, vegType = "Pine", ageClass = "Old", rep, time, px = n / 2)],
    forest_nrv[, .(tenure, vegType = "Decid", ageClass = "Young", rep, time, px = n / 2)]
  )
  list(
    study_area = sa,
    tenures = ten,
    forest_nrv = forest_nrv[, .(tenure, rep, time, n)],
    forest_cc = data.table(tenure = tenures, n = 10 * match(tenures, LETTERS)),
    px_nrv = px_nrv,
    px_cc = data.table(
      tenure = tenures,
      vegType = "Pine",
      ageClass = "Old",
      px = 10 * match(tenures, LETTERS)
    ),
    patch_nrv = forest_nrv[, .(tenure, min_patch_ha = 100L, rep, time, value = n)],
    patch_cc = data.table(tenure = tenures, min_patch_ha = 100L, value = 1),
    pixel_ha = 6.25,
    max_frac = 0,
    common_factor = 0L,
    n_landscapes = nrow(forest_nrv) + length(tenures)
  )
}
parts <- list(
  make_part("G1", "A", "AB", data.table(rep = 1:3, time = 700L)),
  make_part("G2", c("B", "C"), c("AB", "SK"), data.table(rep = 1:2, time = 700L))
)
none_v2 <- data.frame(
  province = character(0),
  tenure = character(0),
  run = character(0),
  layer = character(0),
  zone = character(0),
  polygon = character(0),
  pct_of_v3 = numeric(0),
  pct_of_v2 = numeric(0)
)
none_runs <- data.frame(
  province = character(0),
  run = character(0),
  layer = character(0),
  zone = character(0)
)

test_that("pool_provinces() pools each province's tenures over their common landscapes", {
  skip_if_not_installed("LandWebUtils")
  x <- pp$pool_provinces(parts, v2_root = NA, v2_polygons = none_v2, v2_runs = none_runs)
  ab <- x$sets[province == "AB"]
  expect_identical(ab$tenures, 2L)
  ## group 1's third landscape has no group 2 counterpart
  expect_identical(ab$landscapes, 2L)
  expect_identical(ab$landscapes_dropped, 1L)
  expect_equal(ab$forest_cc_ha, (10 + 20) * 6.25)
  ## half old, half young in every landscape
  old <- x$age$long[province == "AB" & ageClass == "Old"]
  expect_equal(c(old$p50, old$n), c(0.5, 2))
  ## today all pine and old
  expect_equal(old$cc, 1)
  ## patches: the tenures' sum, and over the forest area today
  pt <- x$patch$long[province == "AB"]
  expect_equal(c(pt$p50, pt$cc), c(30, 2))
  expect_equal(x$patch_share$long[province == "AB", cc], 2 / (30 * 6.25))
  expect_setequal(x$sets$province, c("AB", "SK"))
  expect_identical(nrow(x$age$delta), 0L)
})

test_that("pool_provinces() keeps each group's simulated species, and stops on a group without them", {
  skip_if_not_installed("LandWebUtils")
  units <- list(
    G1 = data.table(
      unit = c("Pinu_ban", "Abie_bal"),
      group = c("Pinu_spp", "Abie_spp"),
      share = c(60, 2)
    ),
    G2 = data.table(unit = "Pinu_ban", group = "Pinu_spp", share = 90)
  )
  x <- pp$pool_provinces(
    parts,
    v2_root = NA,
    v2_polygons = none_v2,
    v2_runs = none_runs,
    species_units = units
  )
  expect_identical(x$species[group == "Abie_spp", study_area], "G1")
  expect_setequal(x$species$study_area, c("G1", "G2"))
  expect_null(
    pp$pool_provinces(parts, v2_root = NA, v2_polygons = none_v2, v2_runs = none_runs)$species
  )
  expect_error(
    pp$pool_provinces(
      parts,
      v2_root = NA,
      v2_polygons = none_v2,
      v2_runs = none_runs,
      species_units = units["G1"]
    ),
    "no simulated species for G2"
  )
})

test_that("pool_provinces() stops on a tenure in two groups", {
  skip_if_not_installed("LandWebUtils")
  twice <- list(parts[[1L]], make_part("G3", "A", "AB", data.table(rep = 1:2, time = 700L)))
  expect_error(
    pp$pool_provinces(twice, v2_root = NA, v2_polygons = none_v2, v2_runs = none_runs),
    "more than one group"
  )
})

test_that("write_province_csvs() writes one file per province, named for it", {
  skip_if_not_installed("LandWebUtils")
  x <- pp$pool_provinces(parts, v2_root = NA, v2_polygons = none_v2, v2_runs = none_runs)
  out <- withr::local_tempdir()
  f <- pp$write_province_csvs(x, out)
  expect_setequal(basename(f), c("Alberta.csv", "Saskatchewan.csv"))
  d <- fread(file.path(out, "Alberta.csv"))
  expect_true(all(d$province == "Alberta"))
  expect_true(all(c("current", "p50", "landscapes") %in% names(d)))
})

test_that("the v2 provincial-run polygons are one per tenure, overlapping 90% or more both ways, from known runs", {
  p <- pp$v2_province_polygons()
  expect_false(anyDuplicated(p$tenure) > 0L)
  expect_true(all(p$pct_of_v3 >= 90 & p$pct_of_v2 >= 90))
  expect_setequal(unique(p$province), c("AB", "SK", "MB"))
  expect_identical(nrow(p), 25L)
  ## each run is one v2_run_dir() resolves by name, or a dated directory named in a lookup table
  runs <- c(pp$v2_province_polygons()$run, pp$v2_province_runs()$run)
  expect_true(all(
    runs %in%
      c("provAB", "provSK", "LandWeb_full", names(pp$.v2_dated_runs), names(pp$.v2_province_dirs))
  ))
})

test_that(".lw_forest_px() counts the forest nrvtools counts, within each polygon's cells", {
  skip_if_not_installed("terra")
  skip_if_not_installed("nrvtools")
  dir <- withr::local_tempdir()
  ## 4 x 4 grid; the polygon covers the left half (8 cells)
  vtm <- terra::rast(
    nrows = 4,
    ncols = 4,
    xmin = 0,
    xmax = 4,
    ymin = 0,
    ymax = 4,
    crs = "EPSG:3400"
  )
  terra::values(vtm) <- c(1, 1, 2, 2, 0, NA, 2, 2, 3, 3, 2, 2, 3, 1, 2, 2)
  ## code 0: no forest, an empty label
  levels(vtm) <- data.frame(ID = 0:3, VALUE = c("", "Pine", "Decid", "Mixed"))
  tsf <- terra::rast(vtm)
  terra::values(tsf) <- c(10, 50, 0, 0, 130, 10, 0, 0, 90, NA, 0, 0, 30, 41, 0, 0)
  fv <- file.path(dir, "vtm.tif")
  ft <- file.path(dir, "tsf.tif")
  terra::writeRaster(vtm, fv)
  terra::writeRaster(tsf, ft)
  poly <- terra::vect(terra::ext(0, 2, 0, 4), crs = "EPSG:3400")
  poly$Name <- "A"
  cells <- pp$.lw_polygon_cells(terra::rast(fv), poly, "A")
  expect_length(cells$A, 8L)
  n <- pp$.lw_forest_px(fv, ft, cells, terra::rast(fv), c(0, 40, 80, 120), ac)
  ## left half: 8 cells, less the empty label (code 0), the NA type and the NA age
  expect_equal(unname(n), 5)
  ## the same denominator as nrvtools' shares
  r <- terra::rast(fv)
  a <- terra::rast(ft)
  lw <- nrvtools::leadingVegByAgeClass(
    terra::mask(terra::crop(r, poly), poly),
    terra::mask(terra::crop(a, poly), poly),
    c(0, 40, 80, 120),
    ac
  )
  s <- lw$value[lw$metric == "leadingShare" & lw$metric.1 == "All species"]
  expect_equal(sum(round(s * n)), n[[1L]])
  expect_true(all(abs(s * n - round(s * n)) < 1e-9))
})

test_that(".lw_report_polys() clips the tenures to the reporting area, as NRV_summary does", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  ## a tenure reaching 1 unit past the reporting area's right edge
  ten <- sf::st_sf(
    Name = "A",
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(3, 0), c(3, 2), c(0, 2), c(0, 0)))),
      crs = 3400
    )
  )
  sar <- sf::st_sf(
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(2, 0), c(2, 4), c(0, 4), c(0, 0)))),
      crs = 3400
    )
  )
  v <- pp$.lw_report_polys(ten, sar)
  expect_equal(terra::expanse(v, transform = FALSE), 4)
  expect_identical(v$Name, "A")
  ## its cells on a 1-unit grid: the 4 inside the reporting area, not the 6 of the whole polygon
  r <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4, crs = "EPSG:3400")
  expect_length(pp$.lw_polygon_cells(r, v, "A")$A, 4L)
  expect_length(pp$.lw_polygon_cells(r, terra::vect(ten), "A")$A, 6L)
})

test_that(".lw_shares_to_px() counts the landscapes whose counts share a factor", {
  keys <- data.table(tenure = "A", rep = 1L, time = 700L)
  by <- c("tenure", "rep", "time")
  ## 2, 4 and 6 pixels: a count of 12 or any multiple of 6 gives whole products
  even <- data.table(vegType = c("Pine", "Decid", "Mixed"), ageClass = "Old", px = c(2, 4, 6))
  x <- pp$.lw_shares_to_px(shares_of(even, keys), cbind(keys, n = 12), by)
  expect_identical(x$common_factor, 1L)
  ## 3, 4 and 7: only 14 (or a multiple) does
  odd <- data.table(vegType = c("Pine", "Decid", "Mixed"), ageClass = "Old", px = c(3, 4, 7))
  expect_identical(
    pp$.lw_shares_to_px(shares_of(odd, keys), cbind(keys, n = 14), by)$common_factor,
    0L
  )
})

test_that("write_province_csvs() removes the file of a province no longer in the build", {
  skip_if_not_installed("LandWebUtils")
  out <- withr::local_tempdir()
  writeLines("old", file.path(out, "Ontario.csv"))
  writeLines("keep", file.path(out, "notes.csv"))
  x <- pp$pool_provinces(parts, v2_root = NA, v2_polygons = none_v2, v2_runs = none_runs)
  pp$write_province_csvs(x, out)
  expect_false(file.exists(file.path(out, "Ontario.csv")))
  expect_true(file.exists(file.path(out, "notes.csv")))
})

test_that(".lw_shares_to_px() stops where the count and the shares disagree on whether there is forest", {
  keys <- data.table(tenure = "A", rep = 1L, time = 700L)
  by <- c("tenure", "rep", "time")
  counts <- data.table(vegType = "Pine", ageClass = "Old", px = 5)
  ## shares of forest, a count of none
  expect_error(pp$.lw_shares_to_px(shares_of(counts, keys), cbind(keys, n = 0), by), "disagree")
  ## no forest in the shares (nrvtools' zero-filled rows), a count of some
  none <- shares_of(counts, keys)[, value := 0]
  expect_error(pp$.lw_shares_to_px(none, cbind(keys, n = 5), by), "disagree")
  ## no forest in either
  expect_identical(nrow(pp$.lw_shares_to_px(none, cbind(keys, n = 0), by)$px), 0L)
})

test_that(".v2_province_run_dir() finds the Northwest Territories run by its dated directory", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, pp$.v2_province_dirs[["provNWT"]]))
  dir.create(file.path(root, "provAB_highDispersal_logROS"))
  expect_identical(
    basename(pp$.v2_province_run_dir("provNWT", root)),
    pp$.v2_province_dirs[["provNWT"]]
  )
  expect_identical(basename(pp$.v2_province_run_dir("provAB", root)), "provAB_highDispersal_logROS")
  expect_true(is.na(pp$.v2_province_run_dir("provSK", root)))
})

test_that(".v2_cc_check() compares the rows both hold, and stops when they share none", {
  map <- data.table(vegType = "All species", ageClass = ac, value = c(0.4, 0.3, 0.2, 0.1))
  saved <- data.table(
    vegType = c(rep("All species", 3L), "Pine"),
    ageClass = c(ac[1:3], "Old"),
    value = c(0.4, 0.35, 0.2, 0.9)
  )
  expect_equal(pp$.v2_cc_check(map, saved, "Z"), 0.05)
  expect_error(
    pp$.v2_cc_check(map, saved[, ageClass := paste0(ageClass, "_")], "Z"),
    "no age class to compare .* for 'Z'"
  )
})

test_that(".province_name() names known codes and stops on an unknown one", {
  skip_if_not_installed("LandWebUtils")
  expect_identical(pp$.province_name(c("SK", "NT")), c("Saskatchewan", "Northwest Territories"))
  expect_error(pp$.province_name(c("SK", "XX")), "unknown province or territory code: XX")
})
