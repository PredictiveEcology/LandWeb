testthat::local_edition(3)

## The private project each report-05 copy is rendered in (R/render_report.R): concurrent renders in
## one project failed in Quarto's walk of the project tree, so each copy gets its own.

root <- test_path("..", "..")
rr <- new.env()
sys.source(file.path(root, "R", "render_report.R"), envir = rr)

## a small project: a config, R/, a directory reached through a symlink (as outputs/ is), and
## reports/ with a template, an include, a filters directory and another render's leftovers
make_project <- function() {
  proj <- withr::local_tempdir(.local_envir = parent.frame())
  data <- withr::local_tempdir(.local_envir = parent.frame())
  writeLines("project: {}", file.path(proj, "_quarto.yml"))
  writeLines("", file.path(proj, ".Rprofile"))
  dir.create(file.path(proj, "R"))
  writeLines("x <- 1", file.path(proj, "R", "helpers.R"))
  writeLines("keep", file.path(data, "result.csv"))
  file.symlink(data, file.path(proj, "outputs"))
  dir.create(file.path(proj, ".quarto"))
  reports <- file.path(proj, "reports")
  dir.create(file.path(reports, "_filters"), recursive = TRUE)
  writeLines("---\n---", file.path(reports, "05-template.qmd"))
  writeLines("appendix", file.path(reports, "_appendix.qmd"))
  writeLines("-- filter", file.path(reports, "_filters", "f.lua"))
  writeLines("other", file.path(reports, "05-Other.render.qmd"))
  dir.create(file.path(reports, "05-Other.render_files"))
  list(proj = proj, data = data)
}

test_that(".render_project() mirrors the project, and leaves out other renders' files", {
  p <- make_project()
  r <- rr$.render_project("05-Mine", p$proj, root = file.path(withr::local_tempdir(), "proj"))
  ## top level: symlinks, except reports/ (real) and .quarto (absent)
  expect_true(all(nzchar(Sys.readlink(file.path(
    r,
    c("_quarto.yml", ".Rprofile", "R", "outputs")
  )))))
  expect_false(nzchar(Sys.readlink(file.path(r, "reports"))))
  expect_false(file.exists(file.path(r, ".quarto")))
  ## paths the report uses resolve as in the project
  expect_identical(readLines(file.path(r, "R", "helpers.R")), "x <- 1")
  expect_identical(readLines(file.path(r, "outputs", "result.csv")), "keep")
  expect_setequal(
    list.files(file.path(r, "reports"), all.files = TRUE, no.. = TRUE),
    c("05-template.qmd", "_appendix.qmd", "_filters")
  )
  expect_identical(readLines(file.path(r, "reports", "_filters", "f.lua")), "-- filter")
})

test_that("removing the private project leaves what its links point to, permissions included", {
  p <- make_project()
  ## the modes a checkout has (664 files, 775 directories), which must survive the removal
  targets <- file.path(
    p$proj,
    c("_quarto.yml", "R", "R/helpers.R", "reports/05-template.qmd", "reports/_filters")
  )
  targets <- c(targets, p$data)
  Sys.chmod(targets, ifelse(dir.exists(targets), "775", "664"), use_umask = FALSE)
  before <- file.mode(targets)
  r <- rr$.render_project("05-Mine", p$proj, root = file.path(withr::local_tempdir(), "proj"))
  ## a render's own transient files, as quarto writes them
  dir.create(file.path(r, "reports", "05-Mine.render_files"))
  writeLines("tex", file.path(r, "reports", "05-Mine.render.tex"))
  rr$.remove_render_project(r)
  expect_false(dir.exists(r))
  expect_identical(file.mode(targets), before)
  expect_true(file.exists(file.path(p$data, "result.csv")))
  expect_true(file.exists(file.path(p$proj, "R", "helpers.R")))
  expect_true(file.exists(file.path(p$proj, "reports", "_filters", "f.lua")))
  expect_true(dir.exists(file.path(p$proj, "reports", "05-Other.render_files")))
})

test_that("render_report_isolated() renders a copy in its own project and leaves nothing behind", {
  skip_if_not_installed("quarto")
  skip_if(!nzchar(Sys.which("quarto")), "the Quarto CLI is not installed")
  p <- make_project()
  writeLines(
    c("project:", "  type: default", "  output-dir: _out"),
    file.path(p$proj, "_quarto.yml")
  )
  writeLines(
    c(
      "---",
      "title: T",
      "format: gfm",
      "---",
      "",
      "Body text.",
      "",
      "{{< include _appendix.qmd >}}"
    ),
    file.path(p$proj, "reports", "05-template.qmd")
  )
  withr::local_dir(p$proj)
  before <- list.files(rr$.render_scratch(), pattern = "^render_05-T_")
  out <- rr$render_report_isolated(
    "reports/05-template.qmd",
    output_file = "05-T.md",
    output_dir = file.path("outputs", "group", "reports"),
    quiet = TRUE
  )
  expect_identical(out, file.path("outputs", "group", "reports", "05-T.md"))
  txt <- readLines(out)
  expect_true(any(grepl("Body text.", txt, fixed = TRUE)))
  expect_true(any(grepl("appendix", txt, fixed = TRUE)))
  ## no copy or leftover in the project's reports/, other renders' files untouched, no private
  ## project left in the scratch directory
  expect_setequal(
    list.files("reports", all.files = TRUE, no.. = TRUE),
    c(
      "05-template.qmd",
      "_appendix.qmd",
      "_filters",
      "05-Other.render.qmd",
      "05-Other.render_files"
    )
  )
  expect_identical(list.files(rr$.render_scratch(), pattern = "^render_05-T_"), before)
  expect_false(dir.exists(file.path("outputs", "group", "reports", "reports")))
})
