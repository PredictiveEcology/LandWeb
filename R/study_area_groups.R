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

#' Check that the partition's tiles are the groups of the table
#'
#' @param partition Result of `LandWebUtils::studyAreaPartition()`: a list whose `tiles` has the
#'   columns `group` and `tenured`.
#' @param groups Result of [summarise_study_area_groups()].
#' @return `partition`, invisibly. Stops when the tiles and the table differ in the groups they
#'   hold, or in which of them hold a tenure, listing each difference.
check_partition_groups <- function(partition, groups) {
  tiles <- partition$tiles
  tile_tenured <- stats::setNames(as.logical(tiles$tenured), tiles$group)
  table_tenured <- stats::setNames(as.logical(groups$tenured), groups$group)
  extra <- setdiff(tiles$group, groups$group)
  missing <- setdiff(groups$group, tiles$group)
  both <- intersect(tiles$group, groups$group)
  in_table_only <- both[table_tenured[both] & !tile_tenured[both]]
  in_part_only <- both[tile_tenured[both] & !table_tenured[both]]
  problems <- c(
    if (length(extra)) paste0("tiles not in the groups table: ", paste(extra, collapse = ", ")),
    if (length(missing)) paste0("groups with no tile: ", paste(missing, collapse = ", ")),
    if (length(in_table_only)) {
      paste0(
        "tenured in the table but not in the partition: ",
        paste(in_table_only, collapse = ", ")
      )
    },
    if (length(in_part_only)) {
      paste0(
        "tenured in the partition but not in the table: ",
        paste(in_part_only, collapse = ", ")
      )
    }
  )
  if (length(problems)) {
    stop(
      "the partition does not match the groups table; ",
      paste(problems, collapse = "; "),
      call. = FALSE
    )
  }
  invisible(partition)
}

#' The tenures (`name_short`) in a group's tile
#'
#' @param partition As for [check_partition_groups()], with the column `members`.
#' @param sa Group name.
#' @return Character vector; `character(0)` for a tile with no tenure.
tile_members <- function(partition, sa) {
  tiles <- partition$tiles
  i <- which(tiles$group == sa)
  if (length(i) != 1L) {
    stop("no tile '", sa, "' in the partition", call. = FALSE)
  }
  members <- tiles$members[[i]]
  if (is.na(members) || !nzchar(members)) {
    return(character(0))
  }
  strsplit(members, ", ", fixed = TRUE)[[1L]]
}

#' A group's tile and its tenures, from the partition built once
#'
#' @param partition Result of `LandWebUtils::studyAreaPartition()`.
#' @param sa Group name.
#' @param destinationPath Input directory, as for `LandWebUtils::prepStudyArea()`.
#' @return `list(tile, members)`: the tile as `sf` polygons (column `studyAreaName`), and
#'   [tile_members()].
study_area_tile <- function(partition, sa, destinationPath) {
  list(
    tile = LandWebUtils::prepStudyArea(sa, destinationPath, partition = partition),
    members = tile_members(partition, sa)
  )
}
