testthat::local_edition(3)

## Which targets each study-area group gets: every group is simulated; only the tenured groups get
## products (reporting polygons, NRV summaries, reports, uploads). The pipeline is DEFINED, never
## built: tar_manifest() reads names and commands, no store. Compute-node test: defining the pipeline
## fingerprints the modules and the installed packages, so it needs the project's library.

root <- test_path("..", "..")
sys.source(file.path(root, "R", "study_area_groups.R"), envir = environment())

sim_stems <- c(
  "studyAreaTile",
  "preamble",
  "speciesData",
  "sppList",
  "dataPrep",
  "speciesTraits",
  "minRelB",
  "speciesTables",
  "mainSim",
  "summaries_burn"
)
prod_stems <- c("reportingPolygons", "summaries_nrv", "report05Data", "report05")
gated_stems <- c("upload", "uploadBundle", "report04Tenures", "provinceCounts")

## the groups a run covers, as _targets.R derives them from the table and `_local.R`
study_areas <- local({
  wanted <- callr::r(
    function(f) {
      e <- new.env()
      sys.source(f, e)
      e$local$study_areas
    },
    list(file.path(root, "_local.R"))
  )
  groups <- read_study_area_groups(file.path(root, "config", "studyAreaGroups.csv"))
  all <- select_study_areas(groups, wanted)
  list(all = all, tenured = all[all %in% groups$group[groups$tenured]])
})
sa_all <- study_areas$all
sa_tenured <- study_areas$tenured
sa_untenured <- setdiff(sa_all, sa_tenured)

## names and commands of every target, from the project root
manifest <- function(env = character()) {
  skip_if_not_installed("SpaDES.targets")
  skip_if_not_installed("crew")
  withr::with_dir(
    root,
    targets::tar_manifest(
      fields = c("name", "command"),
      callr_arguments = list(env = c(callr::rcmd_safe_env(), env))
    )
  )
}
base_manifest <- local({
  m <- NULL
  function() {
    if (is.null(m)) {
      m <<- manifest()
    }
    m
  }
})

## TRUE where `command` names a target of `stem` for `sa`, or its _files companion, but not one of
## a longer group name that starts with `sa`
names_target <- function(command, stems, sa) {
  grepl(
    paste0("(", paste(stems, collapse = "|"), ")_", sa, "(_files)?(?![A-Za-z0-9])"),
    command,
    perl = TRUE
  )
}

test_that("the groups under test are the 30 of the table, 13 of them tenured", {
  expect_length(sa_all, 30L)
  expect_length(sa_tenured, 13L)
  expect_length(sa_untenured, 17L)
})

test_that("every group gets the simulation targets", {
  man <- base_manifest()
  for (sa in sa_all) {
    expect_true(all(paste0(sim_stems, "_", sa) %in% man$name), info = sa)
  }
})

test_that("only tenured groups get product targets, and no command names an untenured one's", {
  man <- base_manifest()
  for (sa in sa_tenured) {
    expect_true(all(paste0(prod_stems, "_", sa) %in% man$name), info = sa)
  }
  for (sa in sa_untenured) {
    expect_false(any(paste0(prod_stems, "_", sa) %in% man$name), info = sa)
    expect_false(
      any(names_target(man$command, c("reportingPolygons", "summaries_nrv"), sa)),
      info = sa
    )
  }
})

test_that("a product regex does not match a longer group name", {
  expect_true(names_target("x(reportingPolygons_Foo)", "reportingPolygons", "Foo"))
  expect_true(names_target("x(summaries_nrv_Foo_files)", "summaries_nrv", "Foo"))
  expect_false(names_target("x(reportingPolygons_FooBar)", "reportingPolygons", "Foo"))
})

test_that("each preamble takes its own tile; summaries_burn takes no reporting polygons", {
  man <- base_manifest()
  for (sa in sa_all) {
    expect_match(
      man$command[man$name == paste0("preamble_", sa)],
      paste0("studyAreaTile_", sa, "$tile"),
      fixed = TRUE
    )
    expect_no_match(
      man$command[man$name == paste0("summaries_burn_", sa)],
      "reportingPolygons",
      fixed = TRUE
    )
  }
})

test_that("with uploads and extended analyses on, those targets exist for tenured groups only", {
  off <- base_manifest()
  expect_false(any(grepl(paste0("^(", paste(gated_stems, collapse = "|"), ")_"), off$name)))

  man <- manifest(c(LANDWEB_UPLOAD = "dry", LANDWEB_EXTENDED_ANALYSES = "TRUE"))
  for (sa in sa_tenured) {
    expect_true(all(paste0(gated_stems, "_", sa) %in% man$name), info = sa)
  }
  for (sa in sa_untenured) {
    expect_false(any(paste0(gated_stems, "_", sa) %in% man$name), info = sa)
  }
  ## no gated target is for a group outside the tenured set; upload_reports is domain-wide
  expect_true("upload_reports" %in% man$name)
  gated <- grep(paste0("^(", paste(gated_stems, collapse = "|"), ")_"), man$name, value = TRUE)
  expect_setequal(
    setdiff(gated, "upload_reports"),
    as.vector(outer(gated_stems, sa_tenured, paste, sep = "_"))
  )
})

test_that("reporting crossings take the tile's members, not the crosswalk", {
  man <- base_manifest()
  for (sa in sa_tenured) {
    cmd <- man$command[man$name == paste0("reportingPolygons_", sa)]
    expect_length(cmd, 1L)
    expect_match(cmd, paste0("studyAreaTile_", sa, "$members"), fixed = TRUE, info = sa)
    expect_no_match(cmd, "studyAreaCrosswalk", fixed = TRUE, info = sa)
  }
})

test_that("growth curves are fitted over the LandWeb area with v8c's areas added back", {
  man <- base_manifest()
  cmd <- man$command[man$name == "growthCurvesArea"]
  expect_length(cmd, 1L)
  expect_match(cmd, "addBack = TRUE", fixed = TRUE)
  for (sa in sa_all) {
    cmd <- man$command[man$name == paste0("sppList_", sa)]
    expect_length(cmd, 1L)
    ## deparsed commands wrap lines, so allow any whitespace between the arguments
    expect_match(
      cmd,
      paste0("studyArea = sim_objects\\(preamble_", sa, ",\\s+objects = \"studyAreaReporting\""),
      info = sa
    )
  }
})

test_that("report 05's data takes the group's tile, its landscape and the preamble's buffer", {
  man <- base_manifest()
  for (sa in sa_tenured) {
    cmd <- man$command[man$name == paste0("report05Data_", sa)]
    expect_length(cmd, 1L)
    expect_match(cmd, "studyAreaReporting", fixed = TRUE, info = sa)
    expect_match(cmd, "\"studyArea\"", fixed = TRUE, info = sa)
    expect_match(cmd, "buffer_km = 20", fixed = TRUE, info = sa)
  }
})
