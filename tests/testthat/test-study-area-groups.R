testthat::local_edition(3)

## The study-area groups read from config/studyAreaGroups.csv (R/study_area_groups.R); base R only.

root <- test_path("..", "..")
sys.source(file.path(root, "R", "study_area_groups.R"), envir = environment())

test_that("the approved table gives 30 groups, the 13 tenured first, largest first", {
  g <- read_study_area_groups(file.path(root, "config", "studyAreaGroups.csv"))
  expect_identical(nrow(g), 30L)
  expect_identical(sum(g$tenured), 13L)
  expect_true(all(g$tenured[1:13]))
  expect_identical(g$group[[1L]], "WabascaLowlandMidBorealUplands")
  expect_identical(g$group[[14L]], "AspenParklandBorealTransitionSK")
})

test_that("a bad table stops and names the problem", {
  ok <- data.frame(
    unit_id = c("u1", "u2"),
    group = c("A", "B"),
    unit_type = c("tenure", "piece"),
    area_km2 = c(2, 1)
  )
  expect_error(summarise_study_area_groups(ok[, -4]), "lacks column\\(s\\): area_km2")
  expect_error(
    summarise_study_area_groups(transform(ok, unit_id = "u1")),
    "duplicated unit_id\\(s\\): u1"
  )
  expect_error(
    summarise_study_area_groups(transform(ok, unit_type = c("tenure", "lake"))),
    "unknown unit_type\\(s\\): lake"
  )
  expect_error(
    summarise_study_area_groups(transform(ok, group = c("A", "1Bad"))),
    "invalid group name\\(s\\): 1Bad"
  )
})

test_that("groups are ordered tenured first, then area descending, then name (C locale)", {
  ## Ten holds a tenure and a piece unit (area 3 + 4 = 7), so it is tenured when ANY unit is a
  ## tenure and its area is the SUM of its units (a max of 4 would put it after TenSolo, 5).
  ## aTie and BTie tie on area; C collation puts the capital first (see the locale test below).
  tb <- data.frame(
    unit_id = paste0("u", 1:8),
    group = c("Small", "Big", "TieB", "TieA", "Ten", "Ten", "TenSolo", "aTie"),
    unit_type = c("piece", "piece", "piece", "piece", "tenure", "piece", "tenure", "piece"),
    area_km2 = c(1, 9, 5, 5, 3, 4, 5, 5)
  )
  tb <- rbind(tb, data.frame(unit_id = "u9", group = "BTie", unit_type = "piece", area_km2 = 5))
  g <- summarise_study_area_groups(tb)
  expect_identical(
    g$group,
    c("Ten", "TenSolo", "Big", "BTie", "TieA", "TieB", "aTie", "Small")
  )
  expect_identical(g$tenured, c(TRUE, TRUE, rep(FALSE, 6)))
  expect_identical(g$area_km2[g$group == "Ten"], 7)
})

test_that("the name tie-break is C collation whatever the session locale", {
  ## testthat runs with LC_COLLATE = "C", which would hide a locale-dependent sort
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old), add = TRUE)
  set <- suppressWarnings(Sys.setlocale("LC_COLLATE", "en_US.UTF-8"))
  skip_if(!nzchar(set), "en_US.UTF-8 locale not installed")
  tb <- data.frame(
    unit_id = c("u1", "u2"),
    group = c("aTie", "BTie"),
    unit_type = "piece",
    area_km2 = 5
  )
  expect_identical(sort(c("aTie", "BTie")), c("aTie", "BTie"))
  expect_identical(summarise_study_area_groups(tb)$group, c("BTie", "aTie"))
})

test_that("select_study_areas() keeps all groups, or the named ones in their order", {
  g <- data.frame(group = c("A", "B", "C"), tenured = c(TRUE, FALSE, FALSE), area_km2 = 3:1)
  expect_identical(select_study_areas(g), c("A", "B", "C"))
  expect_identical(select_study_areas(g, c("C", "A")), c("C", "A"))
  expect_error(
    select_study_areas(g, c("A", "WesternBoreal")),
    "not in the groups table: WesternBoreal"
  )
  expect_error(select_study_areas(g, c("A", "A")), "duplicated study area\\(s\\): A")
})

## ---- the partition, its check, and each group's tile ------------------------------------------

part <- list(
  tiles = data.frame(
    group = c("A", "B"),
    tenured = c(TRUE, FALSE),
    members = c("T1, T2", "")
  )
)
g <- data.frame(group = c("A", "B"), tenured = c(TRUE, FALSE), area_km2 = 2:1)

test_that("a partition matching the table passes", {
  expect_identical(check_partition_groups(part, g), part)
})

test_that("tile and table disagreeing on groups or tenure stop and name them", {
  expect_error(check_partition_groups(part, g[1, ]), "tiles not in the groups table: B")
  expect_error(
    check_partition_groups(part, rbind(g, data.frame(group = "C", tenured = FALSE, area_km2 = 0))),
    "groups with no tile: C"
  )
  g2 <- g
  g2$tenured <- c(TRUE, TRUE)
  expect_error(
    check_partition_groups(part, g2),
    "tenured in the table but not in the partition: B"
  )
  g3 <- g
  g3$tenured <- c(FALSE, FALSE)
  expect_error(
    check_partition_groups(part, g3),
    "tenured in the partition but not in the table: A"
  )
})

test_that("every disagreement is listed in one message", {
  part2 <- part
  part2$tiles$group <- c("A", "X")
  msg <- tryCatch(check_partition_groups(part2, g), error = conditionMessage)
  expect_match(msg, "tiles not in the groups table: X", fixed = TRUE)
  expect_match(msg, "groups with no tile: B", fixed = TRUE)
})

test_that("tile members split on commas, and an untenured tile has none", {
  expect_identical(tile_members(part, "A"), c("T1", "T2"))
  expect_identical(tile_members(part, "B"), character(0))
  expect_error(tile_members(part, "Z"), "no tile 'Z'")
})

test_that("study_area_tile() returns the tile itself (LandWebUtils with the partition)", {
  skip_if_not_installed("LandWebUtils", "1.1.1.9007")
  skip_if_not_installed("sf")
  ## one-tile sf partition: group "A", a 10 km square in the project CRS, members "T1"
  square <- sf::st_polygon(list(rbind(
    c(0, 0),
    c(10000, 0),
    c(10000, 10000),
    c(0, 10000),
    c(0, 0)
  ))) |>
    sf::st_sfc(crs = LandWebUtils::LandWebCRS)
  tiles <- sf::st_sf(
    group = "A",
    tenured = TRUE,
    members = "T1",
    geometry = square
  )
  one <- list(tiles = tiles)
  out <- study_area_tile(one, "A", tempdir())
  expect_named(out, c("tile", "members"))
  expect_s3_class(out$tile, "sf")
  expect_equal(
    as.numeric(sf::st_area(out$tile)),
    as.numeric(sf::st_area(square)),
    tolerance = 1e-9
  )
  expect_equal(as.numeric(sf::st_area(out$tile)), 1e8)
  expect_identical(out$tile$studyAreaName, "A")
  expect_identical(out$members, "T1")
})
