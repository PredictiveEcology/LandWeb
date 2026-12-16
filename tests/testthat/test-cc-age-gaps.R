## The current-condition age-gap registry (R/report_data.R) and the preamble limits derived from it.
root <- test_path("..", "..")
source(file.path(root, "R", "report_data.R"), local = TRUE)
table_groups <- unique(utils::read.csv(file.path(root, "config", "studyAreaGroups.csv"))$group)
m <- data.frame(
  study_area = c("A", "B", "C", "D"),
  pct_forest_unaged = c(10, 24.6, 29.3, 59.0),
  pct_biomass_unaged = NA_real_
)

test_that("the registry has one row for each group of the groups table", {
  expect_setequal(cc_age_measured()$study_area, table_groups)
  expect_identical(anyDuplicated(cc_age_measured()$study_area), 0L)
  expect_false(anyNA(cc_age_measured()))
})

test_that("limits rise above the default only, with half a point to spare", {
  expect_identical(cc_age_limits(m, default = 25), c(B = 26, C = 30, D = 60))
})

test_that("the limits of the 30 groups are those the user ruled on", {
  expect_identical(
    cc_age_limits(cc_age_measured()),
    c(
      AspenParklandLakeManitobaPlain = 58,
      SelwynLakeKazanRiverUpland = 26,
      SelwynnMackenzieMountains = 31
    )
  )
})

test_that("report 05 flags gaps of 10% or more", {
  expect_identical(report05_cc_age_gaps(m)$study_area, c("A", "B", "C", "D"))
  expect_identical(report05_cc_age_gaps(m, flag_pct = 25)$study_area, c("C", "D"))
  expect_named(report05_cc_age_gaps(m), c("study_area", "pct_forest_unaged"))
  expect_gt(nrow(report05_cc_age_gaps()), 0L)
})
