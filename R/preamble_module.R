## The LandWeb_preamble module this pipeline needs, checked when the pipeline is defined.
##
## The pipeline passes each group's tile to the preamble as `studyAreaReporting`. A module older than
## 1.0.24 (a submodule pointer left behind) ignores the tile or builds its own from the partition
## builder's proposal, buffers with the convex hull, averages the stand ages and crops off the shared
## lattice, and finishes without an error. So the pipeline stops before anything runs.
##
## The module file is parsed, not run, so the check needs no SpaDES package.

#' Stop unless the preamble module takes the tile and is recent enough
#'
#' @param path the module's directory.
#' @param minVersion the oldest module version this pipeline works with.
#'
#' @return `TRUE`, invisibly.
check_preamble_module <- function(path = "modules/LandWeb_preamble", minVersion = "1.0.24") {
  file <- file.path(path, "LandWeb_preamble.R")
  if (!file.exists(file)) {
    stop(
      "The LandWeb_preamble module is missing (no ",
      file,
      "). Check out the submodule: ",
      "`git submodule update --init ",
      path,
      "`.",
      call. = FALSE
    )
  }
  md <- preamble_metadata(file)
  if (package_version(md$version) < package_version(minVersion)) {
    stop(
      "The LandWeb_preamble module in ",
      path,
      " is version ",
      md$version,
      "; this pipeline needs ",
      minVersion,
      " or later, which takes each group's tile (`studyAreaReporting`) and stops ",
      "without one. Move the submodule to the commit this LandWeb commit pins ",
      "(`git submodule update ",
      path,
      "`).",
      call. = FALSE
    )
  }
  if (!"studyAreaReporting" %in% md$inputs) {
    stop(
      "The LandWeb_preamble module in ",
      path,
      " (version ",
      md$version,
      ") does not declare ",
      "`studyAreaReporting` as an input, so it would not use the tile this pipeline passes.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' The version and input objects a module file declares
#'
#' @param file the module's `.R` file.
#'
#' @return A list: `version` (character) and `inputs` (the `expectsInput()` object names).
preamble_metadata <- function(file) {
  exprs <- as.list(parse(file, keep.source = FALSE))
  isDef <- vapply(
    exprs,
    function(e) is.call(e) && identical(e[[1]], as.name("defineModule")),
    logical(1)
  )
  if (sum(isDef) != 1L) {
    stop(file, " has ", sum(isDef), " defineModule() calls; expected one.", call. = FALSE)
  }
  md <- as.list(exprs[[which(isDef)]][[3]])
  version <- unlist(eval(md[["version", exact = TRUE]], baseenv()), use.names = FALSE)
  if (length(version) != 1L) {
    stop(file, " does not declare one module version.", call. = FALSE)
  }
  list(version = version, inputs = expects_input_names(md[["inputObjects", exact = TRUE]]))
}

## The object names of every expectsInput() call inside `x` (a call), in order.
expects_input_names <- function(x) {
  if (!is.call(x)) {
    return(character())
  }
  here <- character()
  if (identical(x[[1]], as.name("expectsInput")) && length(x) > 1L) {
    args <- as.list(x)[-1]
    nms <- names(args)
    if (is.null(nms)) {
      nms <- rep("", length(args))
    }
    ## by name, or else the first unnamed argument (objectName comes first)
    nm <- if ("objectName" %in% nms) {
      args[[which(nms == "objectName")[1]]]
    } else if (any(nms == "")) {
      args[[which(nms == "")[1]]]
    }
    if (is.character(nm)) {
      here <- nm
    }
  }
  c(here, unlist(lapply(as.list(x)[-1], expects_input_names), use.names = FALSE))
}
