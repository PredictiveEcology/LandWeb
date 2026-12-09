testthat::local_edition(3)

## The v2 -> v3 crosswalk and the v2 run lookup (R/fma_boundary_change.R), used by reports 04 and 05.
## The crosswalk's rows were checked against the polygons' overlap; these tests hold its structure and
## the matches that names alone would get wrong.

root <- test_path("..", "..")
fbc <- new.env()
sys.source(file.path(root, "R", "fma_boundary_change.R"), envir = fbc)

test_that("the crosswalk has one primary v2 polygon per tenure, and no gaps", {
  cw <- fbc$v2_v3_crosswalk()
  expect_named(
    cw,
    c("tenure", "run", "layer", "zone", "polygon", "map_polygon", "primary", "patch_layer", "basis")
  )
  ## map_polygon is NA where v2's FMA map does not hold the polygon
  expect_false(anyNA(cw[setdiff(names(cw), "map_polygon")]))
  expect_true(all(nzchar(as.matrix(cw[c("tenure", "run", "layer", "zone", "polygon", "patch_layer")]))))
  expect_type(cw$primary, "logical")
  primaries <- cw$tenure[cw$primary]
  expect_false(anyDuplicated(primaries) > 0L)
  expect_setequal(unique(cw$tenure), primaries)
  ## a v2 polygon is one tenure, never two
  expect_false(anyDuplicated(cw[c("run", "layer", "zone")]) > 0L)
})

test_that("each crosswalk row says why it is or is not the run compared", {
  cw <- fbc$v2_v3_crosswalk()
  basis <- fbc$v2_primary_basis()
  expect_true(all(cw$basis %in% names(basis)))
  expect_true(all(cw$basis[!cw$primary] == "alternative"))
  expect_false(any(cw$basis[cw$primary] == "alternative"))
  ## a tenure's only run needs no choice, nor does a provincial run that alone reported on it; a
  ## choice needs an alternative
  n_runs <- table(cw$tenure[!duplicated(cw[c("tenure", "run")])])
  only <- cw$tenure[cw$primary & cw$basis %in% c("only_run", "province_run")]
  expect_true(all(n_runs[only] == 1L))
  chosen <- cw$tenure[cw$primary & !cw$basis %in% c("only_run", "province_run")]
  expect_true(all(n_runs[chosen] > 1L))
})

test_that("each v2 sub-region layer belongs to a compared tenure's primary run", {
  cw <- fbc$v2_v3_crosswalk()
  sl <- fbc$v2_subregion_layers()
  expect_true(all(names(sl) %in% cw$tenure[cw$primary]))
  expect_false(anyDuplicated(names(sl)) > 0L)
  expect_true(all(grepl(" (ANSR|BGCZ)$", sl)))
})

test_that("WF_Edson is compared from the run its 2021 report used", {
  cw <- fbc$v2_v3_crosswalk()
  e <- cw[cw$tenure == "WF_Edson" & cw$primary, ]
  expect_identical(e$run, "WestFraser_S")
  expect_identical(e$basis, "report_2021")
})

test_that("the tenures no 2021 report covers use the run the authors chose", {
  cw <- fbc$v2_v3_crosswalk()
  p <- cw[cw$tenure %in% c("Tolko_Vand_WF_SL", "WF_Tolko") & cw$primary, ]
  expect_identical(sort(p$tenure), c("Tolko_Vand_WF_SL", "WF_Tolko"))
  expect_true(all(p$run == "WestFraser_N"))
  expect_true(all(p$basis == "author_choice"))
  ## the sub-region layer follows the chosen run
  expect_identical(unname(fbc$v2_subregion_layers()["Tolko_Vand_WF_SL"]), "West Fraser N ANSR")
})

test_that("crosswalk codes have the shape of curated NAME_SHORT codes", {
  cw <- fbc$v2_v3_crosswalk()
  expect_true(all(grepl("^[A-Za-z0-9]+(_[A-Za-z0-9]+)*$", cw$tenure)))
  expect_true(all(nchar(cw$tenure) <= 16L))
})

test_that("crosswalk codes are curated LandWebUtils tenure codes", {
  skip_if_not_installed("LandWebUtils")
  expect_true(all(fbc$v2_v3_crosswalk()$tenure %in% LandWebUtils::tenureShortNames()$NAME_SHORT))
})

test_that("every v3 tenure is either compared or says what v2 did with it, once", {
  skip_if_not_installed("LandWebUtils")
  compared <- unique(fbc$v2_v3_crosswalk()$tenure)
  unc <- fbc$v2_uncompared()
  expect_named(unc, c("tenure", "status", "run", "layer", "zone", "pct_of_v3", "pct_of_v2"))
  expect_false(anyDuplicated(unc$tenure) > 0L)
  expect_length(intersect(compared, unc$tenure), 0L)
  expect_setequal(c(compared, unc$tenure), LandWebUtils::tenureShortNames()$NAME_SHORT)
  expect_true(all(unc$status %in% c("own_polygon", "larger_zone", "not_simulated")))
  ## a tenure v2 simulated names the run and polygon; one it did not, none
  sim <- unc$status != "not_simulated"
  expect_false(anyNA(unc[sim, c("run", "layer", "zone")]))
  expect_true(all(is.na(unc$run[!sim])))
})

test_that("every v2 baseline run is matched or explained, and nothing else is", {
  cw <- fbc$v2_v3_crosswalk()
  um <- fbc$v2_unmatched()
  expect_named(um, c("run", "layer", "zone", "reason"))
  expect_setequal(union(cw$run, um$run), fbc$.v2_baseline_runs)
  ## an unmatched polygon is not also matched in the same layer
  key <- function(d) paste(d$run, d$layer, d$zone, sep = "|")
  expect_length(intersect(key(cw), key(um)), 0L)
})

test_that("the crosswalk follows geometry where v2 and v3 names disagree", {
  cw <- fbc$v2_v3_crosswalk()
  zone_of <- function(t) cw$zone[cw$tenure == t & cw$primary]
  expect_identical(zone_of("CanforWhitecourt"), "Millar Western Forest Products Ltd.")
  expect_identical(zone_of("MillarWestern"), "West Fraser Mills Ltd. (Slave Lake)")
  expect_identical(zone_of("SK_MeadowLake"), "Mistik")
  expect_identical(zone_of("SK_BronsonGreen"), "Meadow Lake OSB")
})

test_that("provincial and whole-area runs are compared where they alone match a tenure", {
  cw <- fbc$v2_v3_crosswalk()
  p <- cw[cw$primary, ]
  ## each tenure has one primary row
  expect_false(anyDuplicated(p$tenure) > 0L)
  expect_setequal(
    p$tenure[p$basis == "province_run"],
    c("SK_PrinceAlbert", "SK_NorthEast", "SK_NorthCentral", "SK_Glaslyn", "MB_FML2", "Canfor")
  )
  ## Mercer_E: the whole-area run's polygon matches; the DMI run's covered part of the tenure
  expect_identical(p$run[p$tenure == "Mercer_E"], "LandWeb_full")
  expect_identical(p$basis[p$tenure == "Mercer_E"], "geometry")
  expect_true(all(cw$run[cw$tenure == "Mercer_E" & !cw$primary] == "DMI"))
  ## the map polygon can differ from the summary label, and a polygon not in v2's FMA map has none
  expect_identical(p$polygon[p$tenure == "MB_FML2"], "FML-2 Manitoba")
  expect_identical(p$zone[p$tenure == "MB_FML2"], "FML-2")
  expect_true(is.na(p$map_polygon[p$tenure == "Canfor"]))
  expect_identical(p$map_polygon[p$tenure == "SK_Glaslyn"], "L  M Wood Products")
  expect_identical(p$polygon[p$tenure == "ANC"], p$zone[p$tenure == "ANC"])
  ## every basis is explained
  expect_true(all(cw$basis %in% names(fbc$v2_primary_basis())))
})

test_that("v2_run_dir() takes only the exact baseline run, high dispersal first", {
  v2 <- withr::local_tempdir()
  dirs <- c(
    "ANC_aspenDispersal_logROS",
    "ANC_aspenDispersal_logROS_fri1_res50",
    "ANC_logROS_nosuccession",
    "SprayLake_v3",
    "SprayLake_highDispersal_burnyROS",
    "SprayLake_highDispersal_logROS_lthfc_8c",
    "SprayLake_highDispersal_logROS",
    "FMANWT2_highDispersal_logROS",
    "Both_aspenDispersal_logROS",
    "Both_highDispersal_logROS",
    "Trial_v3"
  )
  for (d in dirs) {
    dir.create(file.path(v2, d))
  }
  rd <- function(run) basename(fbc$v2_run_dir(run, v2))
  expect_identical(rd("ANC"), "ANC_aspenDispersal_logROS")
  expect_identical(rd("SprayLake"), "SprayLake_highDispersal_logROS")
  expect_identical(rd("Both"), "Both_highDispersal_logROS")
  expect_identical(fbc$v2_run_dir("FMANWT", v2), NA_character_)
  ## a run redone later is taken by its dated directory, named in .v2_dated_runs
  dir.create(file.path(v2, "provMB_highDispersal_logROS_2023-03-10"))
  dir.create(file.path(v2, "provMB_highDispersal_2022-10-13"))
  expect_identical(rd("provMB"), "provMB_highDispersal_logROS_2023-03-10")
  expect_identical(fbc$v2_run_dir("Trial", v2), NA_character_)
  expect_identical(fbc$v2_run_dir("ANC", NA_character_), NA_character_)
  expect_identical(fbc$v2_run_dir("ANC", file.path(v2, "missing")), NA_character_)
})
