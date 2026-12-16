testthat::local_edition(3)

## The pipeline's definition-time check of the LandWeb_preamble module (R/preamble_module.R),
## on fake module directories: only the module file's defineModule() call is read.

root <- test_path("..", "..")
sys.source(file.path(root, "R", "preamble_module.R"), envir = environment())

## A module directory whose LandWeb_preamble.R declares `version` and these input objects.
fake_preamble <- function(version, inputs, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  writeLines(
    c(
      "defineModule(sim, list(",
      "  name = \"LandWeb_preamble\",",
      sprintf("  version = list(LandWeb_preamble = \"%s\"),", version),
      "  reqdPkgs = list(\"terra\"),",
      sprintf("  inputObjects = bindrows(%s),", inputs),
      "  outputObjects = bindrows(createsOutput(\"studyArea\", \"sf\", desc = \"area\"))",
      "))",
      "",
      "doEvent.LandWeb_preamble <- function(sim, eventTime, eventType) sim"
    ),
    file.path(dir, "LandWeb_preamble.R")
  )
  dir
}

tile_input <- "expectsInput(\"studyAreaReporting\", \"sf\", desc = paste(\"the\", \"tile\"))"

test_that("a module that takes the tile, at 1.0.24 or later, passes", {
  expect_true(check_preamble_module(fake_preamble("1.0.24", tile_input)))
  expect_true(check_preamble_module(fake_preamble("1.1.0", tile_input)))
  ## the object name given by name rather than by position
  named <- "expectsInput(objectName = \"studyAreaReporting\", objectClass = \"sf\", desc = \"x\")"
  expect_true(check_preamble_module(fake_preamble("1.0.24", named)))
})

test_that("an older module stops the pipeline, naming its version", {
  ## 1.0.17 is the module the pointer held before (no inputs at all)
  expect_error(check_preamble_module(fake_preamble("1.0.17", "")), "version 1.0.17")
  ## 1.0.23 takes the tile but falls back to the builder's proposal without one
  expect_error(check_preamble_module(fake_preamble("1.0.23", tile_input)), "1.0.24 or later")
})

test_that("a module that does not take the tile stops the pipeline", {
  other <- "expectsInput(\"studyArea\", \"sf\", desc = \"x\")"
  expect_error(check_preamble_module(fake_preamble("1.0.24", other)), "studyAreaReporting")
  expect_error(check_preamble_module(fake_preamble("1.0.24", "")), "studyAreaReporting")
})

test_that("a missing module stops the pipeline", {
  expect_error(
    check_preamble_module(file.path(withr::local_tempdir(), "LandWeb_preamble")),
    "submodule"
  )
})

test_that("the checked-out module passes", {
  path <- file.path(root, "modules", "LandWeb_preamble")
  skip_if_not(file.exists(file.path(path, "LandWeb_preamble.R")), "submodule not checked out")
  expect_true(check_preamble_module(path))
})
