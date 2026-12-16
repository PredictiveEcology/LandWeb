## How many independent landscapes the NRV snapshots are worth, by study-area group. Read by report 07
## (reports/07-best-practices.qmd, "Independence of successive landscapes").
##
## The main simulation records a row of landscape scalars every year in each replicate
## (`annualSeries.csv`, NRV_summary `recordAnnualSeries = TRUE`), and NRV_summary's `autocorr` event
## analyses them over the NRV years (`postprocess/csv/autocorrelation/autocorrelation.csv`, from
## nrvtools::autocorr_summary()). This script gathers those tables. Per study-area group, among the
## major series -- the four landscape-wide ones (young, old, mean stand age, biomass) and each
## leading vegetation type that leads at least `major_share` of the forest on average over the NRV
## years -- it keeps:
##   binding_*  the series whose snapshots are worth the fewest independent ones (the lowest
##              effectiveSnapshotsFinite): its share of the forest, phi, tau, its correlation r one
##              summary interval apart, the independent landscapes per replicate, and the replicates
##              needed for 100 independent landscapes
##   slowest_*  the series with the longest autocorrelation time, and that time
## A leading type below `major_share` is left out: it leads almost no forest, so its series is noisy
## and says little about the landscape.
##
## Writes outputs/_extended_analyses/nrv_autocorrelation/{summary.csv, series.csv,
## nrv_autocorrelation.png}. Light (seconds), but it reads every replicate's annualSeries.csv: run it
## from the project root on a compute node,
##   Rscript-4.6.1 scripts/nrv_autocorrelation.R

major_share <- 0.05
landscape_series <- c("propYoung", "propOld", "meanStandAge", "totalBiomassTg")
out_dir <- file.path("outputs", "_extended_analyses", "nrv_autocorrelation")

## the NRV years, as in _targets.R (the summaries' `summaryPeriod`)
period_line <- grep("summaryPeriod = c\\(", readLines("_targets.R"), value = TRUE)[1L]
period <- as.numeric(regmatches(period_line, gregexpr("[0-9]+", period_line))[[1L]])
stopifnot(length(period) == 2L)

## The groups that hold tenures (only they get NRV summaries), from the groups table rather than
## the folders under outputs/, which can hold results of groups no longer in the table.
source("R/study_area_groups.R")
groups <- read_study_area_groups()
study_areas <- sort(groups$group[groups$tenured])
has_csv <- file.exists(file.path(
  "outputs",
  study_areas,
  "postprocess",
  "csv",
  "autocorrelation",
  "autocorrelation.csv"
))
if (!any(has_csv)) {
  stop("no outputs/<studyArea>/postprocess/csv/autocorrelation/autocorrelation.csv found")
}
if (!all(has_csv)) {
  message("no autocorrelation table yet for: ", paste(study_areas[!has_csv], collapse = ", "))
}
study_areas <- study_areas[has_csv]

one_area <- function(sa) {
  fit <- data.table::fread(file.path(
    "outputs",
    sa,
    "postprocess",
    "csv",
    "autocorrelation",
    "autocorrelation.csv"
  ))
  files <- Sys.glob(file.path("outputs", sa, "mainSim", "rep*", "annualSeries.csv"))
  ann <- data.table::rbindlist(lapply(files, data.table::fread), fill = TRUE)
  ann <- ann[time >= period[1L] & time <= period[2L]]
  lead <- grep("^lead_", names(ann), value = TRUE)
  ## a type absent from a replicate's file leads none of its forest
  lead_share <- vapply(lead, function(s) mean(data.table::fcoalesce(ann[[s]], 0)), numeric(1))
  fit[, share := unname(lead_share[series])]
  fit[, major := series %in% landscape_series | (!is.na(share) & share >= major_share)]
  fit[, study_area := sa]
  fit[, n_reps := length(files)]
  fit[, per_rep_finite := effectiveSnapshotsFinite / n_reps]
  fit[]
}

series <- data.table::rbindlist(lapply(study_areas, one_area), fill = TRUE)

summary_dt <- series[
  major == TRUE,
  {
    b <- which.min(effectiveSnapshotsFinite)
    s <- which.max(tau)
    list(
      n_reps = n_reps[[1L]],
      n_snapshots = nSnapshots[[1L]],
      interval = summaryInterval[[1L]],
      n_major = .N,
      binding_series = label[[b]],
      binding_share = share[[b]],
      binding_phi = phi[[b]],
      binding_tau = tau[[b]],
      binding_r = r[[b]],
      binding_effective = effectiveSnapshotsFinite[[b]],
      binding_per_rep = per_rep_finite[[b]],
      binding_reps_for_100 = ceiling(100 / per_rep_finite[[b]]),
      slowest_series = label[[s]],
      slowest_tau = tau[[s]]
    )
  },
  by = study_area
]

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
data.table::fwrite(summary_dt, file.path(out_dir, "summary.csv"))
data.table::fwrite(series, file.path(out_dir, "series.csv"))
writeLines(
  c(
    sprintf("NRV years %d-%d; major_share %.2f", period[1L], period[2L], major_share),
    sprintf(
      "NRV_summary %s",
      system2("git", c("-C", "modules/NRV_summary", "rev-parse", "HEAD"), stdout = TRUE)
    ),
    sprintf("written %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
  ),
  file.path(out_dir, "_provenance.txt")
)

## standalone copy of report 07's figure (the report draws its own from series.csv)
plot_dt <- series[major == TRUE]
plot_dt[, binding := per_rep_finite == min(per_rep_finite), by = study_area]
p <- ggplot2::ggplot(plot_dt, ggplot2::aes(x = per_rep_finite, y = study_area)) +
  ggplot2::geom_point(colour = "grey65", size = 1.4) +
  ggplot2::geom_point(data = plot_dt[binding == TRUE], colour = "black", size = 2.2) +
  ggplot2::geom_vline(
    xintercept = summary_dt$n_snapshots[[1L]] / summary_dt$n_reps[[1L]],
    linetype = "dashed"
  ) +
  ggplot2::scale_y_discrete(limits = rev) +
  ggplot2::labs(
    x = "Independent landscapes per replicate (dashed: snapshots per replicate)",
    y = NULL
  ) +
  ggplot2::theme_bw()
ggplot2::ggsave(file.path(out_dir, "nrv_autocorrelation.png"), p, width = 7, height = 5, dpi = 200)
message("wrote ", out_dir, " (", nrow(summary_dt), " study-area groups)")
