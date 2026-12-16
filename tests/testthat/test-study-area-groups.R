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

test_that("groups are ordered tenured first, then area descending, then name", {
  tb <- data.frame(
    unit_id = paste0("u", 1:5),
    group = c("Small", "Big", "TieB", "TieA", "Ten"),
    unit_type = c("piece", "piece", "piece", "piece", "tenure"),
    area_km2 = c(1, 9, 5, 5, 0.5)
  )
  expect_identical(
    summarise_study_area_groups(tb)$group,
    c("Ten", "Big", "TieA", "TieB", "Small")
  )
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
