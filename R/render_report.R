## Render a per-study-area report from an isolated copy of its template (ported from BC_HRV).
##
## Report 05 is one template rendered once per study-area group, and the renders can run at the same
## time on the crew workers. quarto names its intermediate files after the INPUT basename and writes
## them next to the input (`reports/<input>.tex`, `reports/<input>_files/`), so two concurrent renders
## of one template clobber each other's intermediates; each render therefore runs from a copy of the
## template with a unique name.
##
## The copy is rendered in a private project of its own (.render_project()), not in the project's
## `reports/`: Quarto 1.9 walks the whole project tree on every render that has an output directory
## (projectResourceFiles() expands its ignore globs over the project root), and a walk that meets a
## directory another render is deleting (`reports/<copy>_files/`) fails the render (2026-12-09, report
## 04 and report 05). The private project holds the project's top-level entries as symlinks, which
## the walk does not descend, and a real `reports/` with symlinks to the templates, includes and
## filters beside the copy, so `_quarto.yml` (execute-dir, resource-path, filters), relative includes
## (`{{< include _provenance-appendix.qmd >}}`), `R/`, `outputs/`, `_targets/` and renv resolve as in
## the project. It is removed afterwards, so a worker checkout keeps no stray file.
##
## The PDF goes to `output_dir` (`outputs/<studyArea>/reports`, per the repo layout), which overrides
## the project's `output-dir` (the shared `outputs/_reports/`) for this render only.

## Scratch for the private projects: /var/tmp/<user> where it can be made (on the nodes /tmp may be
## RAM-backed), else the session's temporary directory.
.render_scratch <- function() {
  d <- file.path("/var/tmp", Sys.getenv("USER", "render"))
  if (dir.exists(d) || dir.create(d, recursive = TRUE, showWarnings = FALSE)) d else tempdir()
}

#' A private Quarto project for one render
#'
#' @param stub Name the project directory is made from.
#' @param project The project root.
#' @param reports_dir The templates' directory, relative to `project`.
#' @param root Directory to create.
#'
#' @return `root`: the project's top-level entries (except `reports_dir` and `.quarto`) as symlinks,
#'   and `reports_dir` as a real directory of symlinks to the entries of the project's own, leaving
#'   out other renders' copies and leftovers (`*.render.*`, `*.render_files`).
.render_project <- function(
  stub,
  project = ".",
  reports_dir = "reports",
  root = tempfile(paste0("render_", stub, "_"))
) {
  project <- normalizePath(project, mustWork = TRUE)
  dir.create(file.path(root, reports_dir), recursive = TRUE)
  link <- function(from, to) {
    if (!file.symlink(from, to)) {
      stop("render_report_isolated(): could not link ", from, " to ", to, call. = FALSE)
    }
  }
  top <- setdiff(list.files(project, all.files = TRUE, no.. = TRUE), c(reports_dir, ".quarto"))
  for (e in top) {
    link(file.path(project, e), file.path(root, e))
  }
  rep <- list.files(file.path(project, reports_dir), all.files = TRUE, no.. = TRUE)
  rep <- rep[!grepl("[.]render([._]|$)", rep) & rep != ".quarto"]
  for (e in rep) {
    link(file.path(project, reports_dir, e), file.path(root, reports_dir, e))
  }
  root
}

## Remove a private project made by .render_project(): the symlinks, not what they point to. Never
## with `force = TRUE`: to make entries removable, unlink() then chmods them to 777, following the
## symlinks, so every render made the project's top-level files and directories, its reports/ files,
## and the shared directories its symlinks lead to (outputs/, inputs/, the store) world-writable
## (2026-12-10). Everything in the private project is the render's own, so no chmod is needed.
.remove_render_project <- function(root) {
  unlink(root, recursive = TRUE, force = FALSE)
}

#' Render a per-branch report from an isolated copy of its template
#'
#' @param template Path to the report template, e.g. `"reports/05-study-area-report.qmd"`.
#' @param output_file Final PDF basename, unique per branch (e.g. `"05-WesternAlbertaUpland.pdf"`).
#'   Also names the render copy, so it must differ between branches.
#' @param output_dir Directory, relative to the project root, that receives the PDF.
#' @param execute_params Named list passed to the template's `params`.
#' @param metadata Named list of document metadata (e.g. `title`, `subtitle`), or `NULL`.
#' @param reports_dir Directory holding the templates (default `"reports"`).
#' @param quiet Passed to [quarto::quarto_render()]. `TRUE` hides quarto's error message too.
#'
#' @return Path to the rendered PDF, `file.path(output_dir, output_file)`.
render_report_isolated <- function(
  template,
  output_file,
  output_dir,
  execute_params = list(),
  metadata = NULL,
  reports_dir = "reports",
  quiet = FALSE
) {
  if (!file.exists(template)) {
    stop("render_report_isolated(): template not found: ", template, call. = FALSE)
  }
  stub <- tools::file_path_sans_ext(output_file)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(output_dir, output_file)
  unlink(out) ## a stale PDF must not pass for this render's
  out_dir_abs <- normalizePath(output_dir, mustWork = TRUE)
  log_file <- file.path(out_dir_abs, paste0(stub, ".quarto.log"))

  ## the private project, removed whatever happens, a half-built one included; on local disk, not a
  ## RAM-backed /tmp
  root <- tempfile(paste0("render_", stub, "_"), tmpdir = .render_scratch())
  on.exit(.remove_render_project(root), add = TRUE)
  .render_project(stub, ".", reports_dir, root = root)
  tmp_input <- file.path(reports_dir, paste0(stub, ".render.qmd"))
  if (!file.copy(template, file.path(root, tmp_input), overwrite = TRUE)) {
    stop("render_report_isolated(): could not copy ", template, " to ", root, call. = FALSE)
  }

  ## the real checkout, for the provenance appendix's git calls (reports/_provenance-appendix.qmd)
  old_root <- Sys.getenv("LANDWEB_PROJECT_ROOT", NA_character_)
  Sys.setenv(LANDWEB_PROJECT_ROOT = normalizePath("."))
  on.exit(
    if (is.na(old_root)) {
      Sys.unsetenv("LANDWEB_PROJECT_ROOT")
    } else {
      Sys.setenv(LANDWEB_PROJECT_ROOT = old_root)
    },
    add = TRUE
  )
  owd <- setwd(root)
  on.exit(setwd(owd), add = TRUE, after = FALSE)
  ## quarto::quarto_render() keeps quarto's own message out of its error; the failed processx::run()
  ## under it holds the output (`stderr`). Write it beside the PDF and quote its end. With `quiet`,
  ## the quarto CLI gets `--quiet` and prints nothing, errors included, so the log would be empty.
  tryCatch(
    quarto::quarto_render(
      input = tmp_input,
      output_file = output_file,
      execute_params = execute_params,
      metadata = metadata,
      quarto_args = c("--output-dir", out_dir_abs),
      quiet = quiet
    ),
    error = function(e) {
      p <- e
      while (!is.null(p) && is.null(p$stderr) && is.null(p$stdout)) {
        p <- p$parent
      }
      txt <- if (is.null(p)) conditionMessage(e) else c(p$stdout, p$stderr)
      writeLines(txt, log_file)
      lines <- strsplit(paste(txt, collapse = "\n"), "\n", fixed = TRUE)[[1L]]
      stop(
        "render_report_isolated(): quarto failed on ",
        template,
        " (",
        Sys.info()[["nodename"]],
        "); ",
        "its output is in ",
        log_file,
        ". Last lines:\n",
        paste(utils::tail(lines, 15L), collapse = "\n"),
        call. = FALSE
      )
    }
  )
  setwd(owd)

  ## In project mode quarto mirrors the input's project-relative directory under the output
  ## directory, so the PDF lands in `<output_dir>/reports/`; some versions leave it next to the
  ## input instead. Move it to `out`, the path the target declares.
  alts <- c(
    file.path(out_dir_abs, reports_dir, output_file),
    file.path(root, reports_dir, output_file)
  )
  alt <- alts[file.exists(alts)][1L]
  if (!is.na(alt)) {
    if (!file.copy(alt, out, overwrite = TRUE)) {
      stop("render_report_isolated(): could not move ", alt, " to ", out, call. = FALSE)
    }
    unlink(alt)
    mirror <- file.path(out_dir_abs, reports_dir)
    if (dir.exists(mirror) && !length(list.files(mirror, all.files = TRUE, no.. = TRUE))) {
      unlink(mirror, recursive = TRUE)
    }
  }
  if (!file.exists(out)) {
    stop(
      "render_report_isolated(): rendered PDF not found at ",
      paste(c(out, alts), collapse = " or "),
      call. = FALSE
    )
  }
  out
}

#' Render report 05 for one study-area group
#'
#' Writes `data` (from [build_report05_data()]) to a temporary file that the template reads, renders
#' `reports/05-study-area-report.qmd` into `outputs/<study_area>/reports/`, and returns the PDF and the
#' standalone figure PNGs the template writes next to it (`figures/`).
#'
#' @param study_area Study-area group name.
#' @param data The list from [build_report05_data()].
#' @param template Report template.
#' @param output_dir Output directory (default `outputs/<study_area>/reports`).
#' @param quiet Passed to [quarto::quarto_render()]. `TRUE` hides quarto's error message too.
#'
#' @return Character vector: the PDF path first, then the figure PNGs.
render_report05 <- function(
  study_area,
  data,
  template = "reports/05-study-area-report.qmd",
  output_dir = file.path("outputs", study_area, "reports"),
  quiet = FALSE
) {
  data_file <- tempfile(paste0("report05_", study_area, "_"), fileext = ".rds")
  saveRDS(data, data_file)
  on.exit(unlink(data_file), add = TRUE)
  fig_dir <- file.path(output_dir, "figures")
  unlink(fig_dir, recursive = TRUE) ## only this render's figures are returned
  pdf <- render_report_isolated(
    template = template,
    output_file = paste0("05-", study_area, ".pdf"),
    output_dir = output_dir,
    execute_params = list(study_area = study_area, data_file = data_file, fig_dir = fig_dir),
    metadata = list(subtitle = paste(data$study_area_label, "study-area group")),
    quiet = quiet
  )
  c(pdf, sort(list.files(fig_dir, pattern = "[.]png$", full.names = TRUE)))
}
