## The study-area groups the pipeline runs, read from the tracked table config/studyAreaGroups.csv.
## Base R only, so the tests run in CI without the spatial packages.

#' Summarise the groups table to one row per group
#'
#' @param table `data.frame` with `unit_id`, `group`, `unit_type` and `area_km2`.
#' @return `data.frame(group, tenured, area_km2)`: `tenured` is TRUE when any unit of the group is a
#'   `tenure`. Rows are ordered tenured first, then `area_km2` descending, then name (C locale), which
#'   is the order the stages are dispatched in.
summarise_study_area_groups <- function(table) {
  need <- c("unit_id", "group", "unit_type", "area_km2")
  miss <- setdiff(need, names(table))
  if (length(miss)) {
    stop("groups table lacks column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  dup <- unique(table$unit_id[duplicated(table$unit_id)])
  if (length(dup)) {
    stop("duplicated unit_id(s): ", paste(dup, collapse = ", "), call. = FALSE)
  }
  bad_type <- setdiff(unique(table$unit_type), c("tenure", "piece", "part"))
  if (length(bad_type)) {
    stop("unknown unit_type(s): ", paste(bad_type, collapse = ", "), call. = FALSE)
  }
  bad_name <- unique(table$group[!grepl("^[A-Za-z][A-Za-z0-9]*$", table$group)])
  if (length(bad_name)) {
    stop("invalid group name(s): ", paste(bad_name, collapse = ", "), call. = FALSE)
  }
  groups <- unique(table$group)
  out <- data.frame(
    group = groups,
    tenured = vapply(
      groups,
      function(g) any(table$unit_type[table$group == g] == "tenure"),
      logical(1L)
    ),
    area_km2 = vapply(groups, function(g) sum(table$area_km2[table$group == g]), numeric(1L)),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  out <- out[order(!out$tenured, -out$area_km2, out$group, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Read the groups table and summarise it
#'
#' @param path CSV of the study-area units and the group each belongs to.
#' @return As [summarise_study_area_groups()].
read_study_area_groups <- function(path = "config/studyAreaGroups.csv") {
  summarise_study_area_groups(utils::read.csv(path, stringsAsFactors = FALSE))
}

#' The group names a run covers
#'
#' @param groups Result of [read_study_area_groups()].
#' @param wanted `NULL` for every group, or a character vector of group names, kept in that order.
#' @return Character vector of group names.
select_study_areas <- function(groups, wanted = NULL) {
  if (is.null(wanted)) {
    return(groups$group)
  }
  unknown <- setdiff(wanted, groups$group)
  if (length(unknown)) {
    stop(
      "study area(s) not in the groups table: ", paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  dup <- unique(wanted[duplicated(wanted)])
  if (length(dup)) {
    stop("duplicated study area(s): ", paste(dup, collapse = ", "), call. = FALSE)
  }
  wanted
}
