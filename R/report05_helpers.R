## Figures and text helpers for report 05 (reports/05-study-area-report.qmd), which sources this file.
## The figures follow NRV_summary's own: green boxes for the simulated range, the current condition
## as a hollow red circle (a solid dot hid simulated values at the same place) or a red line.

## version 3's green, shared with report 04 (R/report04_helpers.R): darker than NRV_summary's lime
## green (#32cd32, 2.1:1 on white), so thin marks stay visible and the red circles stand out from it
.report05_green <- "#1a9e1a"

## a proportion as a whole percent
report05_pct <- function(x) sprintf("%.0f", 100 * x)

## hectares, with thousands separators
report05_ha <- function(x) formatC(round(x), big.mark = ",", format = "d")

## a project-relative path (memory: never show absolute NFS paths in a report)
report05_relpath <- function(x) sub("^.*?/(outputs|inputs)/", "\\1/", x, perl = TRUE)

## reporting vegetation-type codes (sppEquiv `LandWebReport`) -> report labels
report05_veg_label <- function(x) {
  lab <- c(
    `All species` = "All forest",
    Bl_Spruce = "Black spruce",
    Decid = "Deciduous",
    Fir = "Fir",
    Mixed = "Mixedwood",
    Pine = "Pine",
    Wh_Spruce = "White spruce"
  )
  out <- unname(lab[x])
  out[is.na(out)] <- gsub("_", " ", x[is.na(out)])
  out
}

## where the current condition sits in the simulated range, in words: outside it, against its bounds;
## inside it, as its (mid-rank) percentile among the simulated values
report05_position_phrase <- function(position, min, max, cc_rank, pct = report05_pct) {
  data.table::fcase(
    position == "below" , sprintf("below the simulated range (minimum %s%%)", pct(min))                             ,
    position == "above" , sprintf("above the simulated range (maximum %s%%)", pct(max))                             ,
    !is.na(cc_rank)     , sprintf("at the %s percentile of the simulated values", report05_ordinal(round(cc_rank))) ,
    default = "not available"
  )
}

## short form of the position, for tables
report05_position_short <- function(position) {
  unname(c(
    below = "below range",
    low = "lower quarter",
    mid = "middle half",
    high = "upper quarter",
    above = "above range"
  )[position])
}

## age classes as "Young (0 to 40 years)", "Immature (41 to 80 years)", ..., "Old (over 120 years)",
## from their lower bounds (`cutoffs`, whole years). The classes are closed on the right
## (nrvtools:::.age_class_raster(); findInterval(left.open = TRUE) in .report05_bare_start()), so an
## age equal to a cutoff is in the class below it: each class after the first starts one year above
## its cutoff, and the last has no upper bound.
report05_age_class_labels <- function(classes, cutoffs) {
  n <- length(classes)
  if (n < 2L || length(cutoffs) != n) {
    stop("need at least two age classes, and one cutoff for each", call. = FALSE)
  }
  ages <- sprintf("%d to %d years", c(cutoffs[[1L]], cutoffs[-c(1L, n)] + 1L), cutoffs[-1L])
  sprintf("%s (%s)", classes, c(ages, sprintf("over %d years", cutoffs[[n]])))
}

#' Box plots of the simulated age-class shares, current condition as red circles
#'
#' @param nrv,cc `data.table`s with `panel` (facet label), `ageClass` and `value` (a proportion).
#' @param age_classes Age classes, youngest first.
#' @param xlab X-axis label.
#' @param ncol Facet columns.
report05_boxplot <- function(nrv, cc, age_classes, xlab, ncol = 2L) {
  lv <- rev(age_classes)
  nrv <- data.table::copy(nrv)[, ageClass := factor(ageClass, levels = lv)]
  cc <- data.table::copy(cc)[, ageClass := factor(ageClass, levels = lv)]
  ggplot2::ggplot(nrv, ggplot2::aes(x = 100 * value, y = ageClass)) +
    ggplot2::geom_boxplot(fill = .report05_green, outlier.size = 0.6, linewidth = 0.3) +
    ggplot2::geom_point(
      data = cc,
      ggplot2::aes(x = 100 * value, y = ageClass),
      shape = 21,
      colour = "red",
      fill = NA,
      stroke = 1.1,
      size = 2.6
    ) +
    ggplot2::facet_wrap(~panel, ncol = ncol) +
    ggplot2::coord_cartesian(xlim = c(0, 100)) +
    ggplot2::labs(x = xlab, y = NULL) +
    ggplot2::theme_bw(base_size = 9)
}

#' Histograms of the simulated old-forest area in large patches, current condition as a red line
#'
#' @param nrv,cc `data.table`s with `min_patch_ha` and `value` (ha).
report05_patch_hist <- function(nrv, cc) {
  sizes <- sort(unique(nrv$min_patch_ha))
  lab <- function(s) {
    factor(
      sprintf("Patches of %s ha or more", report05_ha(s)),
      levels = sprintf("Patches of %s ha or more", report05_ha(sizes))
    )
  }
  nrv <- data.table::copy(nrv)[, panel := lab(min_patch_ha)]
  cc <- data.table::copy(cc)[, panel := lab(min_patch_ha)]
  ggplot2::ggplot(nrv, ggplot2::aes(x = value)) +
    ggplot2::geom_histogram(bins = 20, fill = "grey70", colour = "grey35", linewidth = 0.2) +
    ggplot2::geom_vline(
      data = cc,
      ggplot2::aes(xintercept = value),
      colour = "red",
      linewidth = 0.9
    ) +
    ggplot2::facet_wrap(~panel, ncol = 2, scales = "free") +
    ggplot2::scale_x_continuous(
      labels = scales::label_comma(),
      breaks = scales::breaks_extended(n = 4),
      guide = ggplot2::guide_axis(check.overlap = TRUE)
    ) +
    ggplot2::labs(
      x = "Area of old forest in patches of at least this size (ha)",
      y = "Simulated landscapes"
    ) +
    ggplot2::theme_bw(base_size = 9) +
    ggplot2::theme(plot.margin = ggplot2::margin(5.5, 12, 5.5, 5.5))
}

## map furniture for every report map (repo convention): a scale bar, a north arrow pointing to
## true north, and Longitude/Latitude axis titles with at most a few labels per axis
.report05_map_furniture <- function(arrow = "tr", scale = "bl") {
  list(
    ggspatial::annotation_scale(
      location = scale,
      height = ggplot2::unit(0.15, "cm"),
      text_cex = 0.7
    ),
    ggspatial::annotation_north_arrow(
      location = arrow,
      which_north = "true",
      style = ggspatial::north_arrow_fancy_orienteering(text_size = 6),
      height = ggplot2::unit(0.9, "cm"),
      width = ggplot2::unit(0.9, "cm")
    ),
    ggplot2::scale_x_continuous(breaks = scales::breaks_extended(n = 3)),
    ggplot2::labs(x = "Longitude", y = "Latitude")
  )
}

#' Height of a map figure of a given width, from the shape of the area it shows
#'
#' @param x An `sf` layer, or a list of them (`NULL`s dropped), in a projected CRS.
#' @param width Figure width (in).
#' @param extra Height taken by axes, titles and a top or bottom legend (in).
#' @param side Width taken by a legend at the side and the axis labels (in).
#' @param min,max Bounds on the height (in).
report05_map_height <- function(x, width = 6.2, extra = 0.6, side = 0.8, min = 2.5, max = 7.5) {
  if (!inherits(x, "sf")) {
    x <- x[!vapply(x, is.null, logical(1))]
    x <- do.call(rbind, lapply(x, function(g) sf::st_sf(geometry = sf::st_geometry(g))))
  }
  bb <- sf::st_bbox(x)
  asp <- unname((bb[["ymax"]] - bb[["ymin"]]) / (bb[["xmax"]] - bb[["xmin"]]))
  h <- (width - side) * asp + extra
  max(min, min(max, h))
}

#' Map of the study-area group's tile, the landscape simulated for it and its tenures
#'
#' Drawn in this order: the landscape (dashed outline), the tenures (thin outline, filled), the tile
#' (bold outline), then the tenure numbers.
#'
#' @param tile `sf` layer: the group's tile, the area it reports on.
#' @param landscape `sf` layer: the landscape simulated for the group (the tile and its buffer).
#' @param tenures `sf` layer of the group's tenures, with a `label` column.
report05_map <- function(tile, landscape, tenures) {
  ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = landscape,
      fill = NA,
      colour = "grey40",
      linetype = "dashed",
      linewidth = 0.4
    ) +
    ggplot2::geom_sf(data = tenures, fill = "grey85", colour = "grey40", linewidth = 0.25) +
    ggplot2::geom_sf(data = tile, fill = NA, colour = "black", linewidth = 0.9) +
    ggplot2::geom_sf_label(
      data = tenures,
      ggplot2::aes(label = label),
      size = 3,
      linewidth = 0.1,
      fun.geometry = sf::st_point_on_surface
    ) +
    .report05_map_furniture(arrow = "br", scale = "bl") +
    ggplot2::theme_bw(base_size = 9)
}

#' Map of a tenure's v2 and v3 reporting boundaries and the area between them
#'
#' The added and dropped areas are outlined in their own colour as well as filled, so that slivers
#' a few hundred metres wide still show at the printed size.
#'
#' @param geoms The `geoms` list from [fma_boundary_compare()].
report05_boundary_map <- function(geoms) {
  fills <- c(`Added in v3` = "#0072B2", `Dropped from v2` = "#E69F00")
  gg <- ggplot2::ggplot()
  if (!is.null(geoms$added)) {
    gg <- gg +
      ggplot2::geom_sf(
        data = geoms$added,
        ggplot2::aes(fill = "Added in v3", colour = "Added in v3"),
        linewidth = 0.6
      )
  }
  if (!is.null(geoms$dropped)) {
    gg <- gg +
      ggplot2::geom_sf(
        data = geoms$dropped,
        ggplot2::aes(fill = "Dropped from v2", colour = "Dropped from v2"),
        linewidth = 0.6
      )
  }
  gg +
    ggplot2::geom_sf(data = geoms$v2, ggplot2::aes(linetype = "v2"), fill = NA, colour = "grey20") +
    ggplot2::geom_sf(data = geoms$v3, ggplot2::aes(linetype = "v3"), fill = NA, colour = "black") +
    ggplot2::scale_fill_manual(values = fills, name = NULL, aesthetics = c("fill", "colour")) +
    ggplot2::scale_linetype_manual(values = c(v2 = "dashed", v3 = "solid"), name = "Boundary") +
    .report05_map_furniture(arrow = "tr", scale = "bl") +
    ggplot2::theme_bw(base_size = 9) +
    ggplot2::theme(legend.position = "right")
}

#' A LaTeX table that keeps its font size
#'
#' `kable_styling(latex_options = "scale_down")` shrank wide tables to 3-5 pt. Here a column given a
#' width wraps its text, header included, at that width instead, and the table is held where the text
#' puts it.
#'
#' @param x A `data.frame`.
#' @param widths Column widths in em, one per column; `NA` keeps a column at its natural width.
#' @param align Column alignment, one letter per column (`"l"`, `"r"`, `"c"`) or one string.
#' @param font_size Font size (pt).
#' @param long Whether the table may run over several pages (a `longtable`, header repeated).
#' @param ... Passed to [kableExtra::kbl()] (e.g. `linesep`).
#'
#' @return A `kableExtra` table.
report_kbl <- function(x, widths = NULL, align = NULL, font_size = 8, long = FALSE, ...) {
  n <- ncol(x)
  if (is.null(align)) {
    align <- "l"
  }
  if (length(align) == 1L && nchar(align) == n) {
    align <- strsplit(align, "", fixed = TRUE)[[1L]]
  } else if (length(align) == 1L && nchar(align) == 1L) {
    align <- rep(align, n)
  }
  if (length(align) != n) {
    stop("report_kbl(): give one alignment per column, or one for all", call. = FALSE)
  }
  tb <- kableExtra::kbl(x, format = "latex", booktabs = TRUE, align = align, longtable = long, ...)
  tb <- kableExtra::kable_styling(
    tb,
    latex_options = c("HOLD_position", if (long) "repeat_header"),
    font_size = font_size
  )
  if (!is.null(widths)) {
    if (length(widths) != n) {
      stop("report_kbl(): give one width (or NA) per column", call. = FALSE)
    }
    ## kableExtra puts `latex_column_spec` into the table with sub(), whose replacement string eats
    ## one level of backslashes: "\\\\raggedleft" here reaches LaTeX as \raggedleft
    for (i in which(!is.na(widths))) {
      ragged <- switch(
        align[[i]],
        r = "\\\\raggedleft",
        c = "\\\\centering",
        "\\\\raggedright"
      )
      tb <- kableExtra::column_spec(
        tb,
        i,
        latex_column_spec = sprintf(">{%s\\\\arraybackslash}p{%sem}", ragged, widths[[i]])
      )
    }
  }
  tb
}

## tenure names without the companies' legal suffixes ("Ltd.", "Inc."), for tables and axes
report_short_name <- function(x) {
  gsub(" (Ltd\\.|Inc\\.|Limited|Incorporated)(?=[ ,)]|$)", "", x, perl = TRUE)
}

## save a figure as a standalone PNG next to the report (repo convention: reference figures get one)
report05_save_png <- function(p, dir, name, width, height) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0(gsub("[^A-Za-z0-9_.-]+", "_", name), ".png"))
  ggplot2::ggsave(f, p, width = width, height = height, dpi = 200, device = ragg::agg_png)
  invisible(f)
}

## 1 -> "1st", 22 -> "22nd", 13 -> "13th"
report05_ordinal <- function(n) {
  suf <- ifelse(
    n %% 100L %in% 11:13,
    "th",
    c("th", "st", "nd", "rd", rep("th", 6L))[n %% 10L + 1L]
  )
  paste0(n, suf)
}
