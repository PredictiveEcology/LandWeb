## group_words() (R/report_data.R) turns a study-area group's code into words for reports 04-07.

root <- test_path("..", "..")
source(file.path(root, "R", "report_data.R"), local = TRUE)

test_that("group_words() splits a group code at its capitals", {
  expect_identical(
    group_words(c(
      "InterlakePlainMidBorealLowland",
      "ChurchillRiverUplandMB",
      "ContinentalRangesN"
    )),
    c("Interlake Plain Mid Boreal Lowland", "Churchill River Upland MB", "Continental Ranges N")
  )
})

test_that("group_words() reads \"ofthe\" as \" of the \"", {
  expect_identical(
    group_words(c("LacSeulUplandLakeoftheWoods", "LakeoftheWoods")),
    c("Lac Seul Upland Lake of the Woods", "Lake of the Woods")
  )
})

test_that("every group in config/studyAreaGroups.csv only gains spaces, and no \"ofthe\" is left", {
  g <- unique(utils::read.csv(file.path(root, "config", "studyAreaGroups.csv"))$group)
  expect_gt(length(g), 0)
  w <- group_words(g)
  expect_identical(gsub(" ", "", gsub(" of the ", "ofthe", w, fixed = TRUE), fixed = TRUE), g)
  expect_false(any(grepl("ofthe", w, fixed = TRUE)))
})

test_that(".report_group_label() falls back to group_words() when no ecoregion matches", {
  expect_identical(
    .report_group_label("LacSeulUplandLakeoftheWoods", list()),
    "Lac Seul Upland Lake of the Woods"
  )
})
