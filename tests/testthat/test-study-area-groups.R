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
