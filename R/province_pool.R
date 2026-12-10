## Province-wide results for report 04: each province's tenures pooled (user decision 2026-12-10).
##
## Version 3 simulates groups of tenures that share an ecoregion and reports by tenure; it made no
## province-wide runs. A province's results here pool its tenures. In each simulated landscape
## (replicate r, year t) every tenure is taken from replicate r of its own group, and the pixels of
## each vegetation type and age class are summed over the tenures, so each tenure counts by its forest
## area. The groups are independent simulations, so pairing them by replicate number draws one
## landscape of each. Old forest in large patches is the sum of the tenures' patch areas: NRV_summary
## measures patches within each tenure, so a patch that crosses a tenure line counts as two.
##
## The pixel counts are NRV_summary's `leadingShare` (nrvtools::leadingVegByAgeClass(): the pixels of a
## type and age class over the tenure's forest pixels, unrounded) times the tenure's forest pixels,
## counted from the same maps as nrvtools counts them. Each product must be a whole number and they
## must add up to the count, which checks the count.
##
## Version 2 is pooled over the same tenures where one of its provincial runs reported each as a
## polygon of its own (v2_province_polygons()), from the pixel counts in its summary files and from its
## current-condition maps. Its whole-province summaries (v2_province_runs()) cover each province's whole
## simulated area, untenured land included, so they are kept apart.

## ---- version 3: one study-area group ----------------------------------------------------------

## The reporting polygons as NRV_summary summarises them (its lw event and .cropToStudyArea(),
## modules/NRV_summary/NRV_summary.R): polygon parts only, clipped to the group's reporting area. The
## tenures already lie within that area, but clipping them again rebuilds their rings (it drops slivers
## of about 0 ha), which moves a few cells in or out of a tenure: 20 of Mackenzie TSA's 234,355, with
## the same area to 0.1 ha. So the cells are taken from the clipped polygons, as NRV_summary takes them.
.lw_report_polys <- function(polys, study_area_reporting) {
  polys <- sf::st_as_sf(polys)
  if (sf::st_geometry_type(polys, by_geometry = FALSE) != "POLYGON") {
    polys <- sf::st_collection_extract(polys, "POLYGON")
  }
  xv <- terra::vect(polys)
  yv <- if (inherits(study_area_reporting, "SpatVector")) {
    study_area_reporting
  } else {
    terra::vect(study_area_reporting)
  }
  if (!terra::same.crs(xv, yv)) {
    yv <- terra::project(yv, terra::crs(xv))
  }
  terra::crop(xv, yv)
}

## Per polygon name, the cell numbers of `template`'s grid that nrvtools::calculateLandWebMetrics()
## summarises: those left by terra::mask(terra::crop(<map>, <polygon>), <polygon>).
.lw_polygon_cells <- function(template, polys, names) {
  idx <- terra::init(terra::rast(template), "cell")
  polys <- terra::project(polys, template)
  out <- lapply(names, function(n) {
    p <- polys[polys$Name == n]
    x <- terra::values(terra::mask(terra::crop(idx, p), p), mat = FALSE)
    x[!is.na(x)]
  })
  stats::setNames(out, names)
}

## Per polygon, the pixels nrvtools::leadingVegByAgeClass() counts as forest in one snapshot: a
## vegetation type (a non-empty label) and an age class, both decoded as nrvtools decodes them.
.lw_forest_px <- function(vtm_file, tsf_file, cells, template, age_cutoffs, age_classes) {
  vtm <- terra::rast(vtm_file)
  tsf <- terra::rast(tsf_file)
  if (!terra::compareGeom(vtm, tsf, stopOnError = FALSE)) {
    stop(vtm_file, " and ", tsf_file, " are not on one grid", call. = FALSE)
  }
  if (!terra::compareGeom(vtm, template, stopOnError = FALSE)) {
    stop(vtm_file, " is not on the group's grid", call. = FALSE)
  }
  veg <- nrvtools:::.cat_labels(vtm)
  age <- nrvtools:::.cat_labels(nrvtools:::.age_class_raster(tsf, age_cutoffs, age_classes))
  forest <- !is.na(veg) & nzchar(veg) & !is.na(age)
  vapply(cells, function(x) sum(forest[x]), numeric(1))
}

## Pixel counts from the shares: `leadingShare` x the polygon's forest pixels, which must be whole
## numbers. Where a landscape's counts have no common factor, that fixes the forest pixels: a share is
## c/N, and c x n / N is whole for every count c only if N divides n, and a count of the same polygon
## cannot be twice the true one. `common_factor` is the number of polygon-landscapes whose counts do
## share a factor, where a count off by a multiple of the share's denominator would also pass.
.lw_shares_to_px <- function(share, forest, by) {
  d <- merge(share, forest, by = by)
  if (nrow(d) != nrow(share) || data.table::uniqueN(d, by = by) != nrow(forest)) {
    stop("the shares and the forest pixel counts are not of the same landscapes", call. = FALSE)
  }
  d[, px := value * n]
  frac <- max(c(0, abs(d$px - round(d$px))))
  if (frac > 1e-6) {
    stop(
      "leadingShare x forest pixels is not a whole number (off by up to ",
      signif(frac, 3),
      "): the forest pixels are not counted as NRV_summary counted them",
      call. = FALSE
    )
  }
  ## a whole product says nothing where the count or every share is 0: all forest's shares must add up
  ## to 1 where the count finds forest, and to 0 where it finds none
  tot <- d[, .(s = sum(value[vegType == "All species"])), by = c(by, "n")]
  n_bad <- tot[abs(s - (n > 0)) > 1e-9, .N]
  if (n_bad) {
    stop(
      "in ",
      n_bad,
      " polygon-landscape(s) the forest pixel count and NRV_summary's shares disagree on whether ",
      "there is forest",
      call. = FALSE
    )
  }
  d[, px := round(px)]
  ## in each age class the types add up to all forest (as nrvtools writes them)
  by_age <- d[,
    .(types = sum(px[vegType != "All species"]), all = sum(px[vegType == "All species"])),
    by = c(by, "ageClass")
  ]
  if (any(by_age$types != by_age$all)) {
    stop("the types' pixel counts do not add up to all forest's", call. = FALSE)
  }
  gcd <- function(x) {
    x <- x[x > 0]
    if (!length(x)) {
      return(1)
    }
    Reduce(function(a, b) if (b == 0) a else Recall(b, a %% b), x)
  }
  common <- d[vegType != "All species", .(g = gcd(px)), by = by][g > 1, .N]
  list(px = d[vegType != "All species" & px > 0], max_frac = frac, common_factor = common)
}

#' Forest pixel counts of a study-area group's tenures, by type, age class and landscape
#'
#' @param study_area Study-area group name.
#' @param reporting_polygons Value of target `reportingPolygons_<sa>`.
#' @param study_area_reporting The group's reporting area (the preamble's `studyAreaReporting`), to
#'   which NRV_summary clips the reporting polygons.
#' @param postprocess_dir NRV_summary's `postprocess/` directory for the group.
#' @param mainsim_dir The group's `mainSim/` directory (time-since-fire maps).
#'
#' @return A list: `tenures` (the group's member tenures: `tenure`, `name`, `province`,
#'   `study_area`); `forest_nrv` (`tenure`, `rep`, `time`, `n` forest pixels) and `forest_cc`
#'   (`tenure`, `n`); `px_nrv` (`tenure`, `vegType`, `ageClass`, `rep`, `time`, `px`) and `px_cc`,
#'   the non-zero pixel counts of each vegetation type and age class; `patch_nrv` (`tenure`,
#'   `min_patch_ha`, `rep`, `time`, `value` ha of old forest in patches of at least that size) and
#'   `patch_cc`; `pixel_ha`; `max_frac`, the largest distance of a share x count from a whole
#'   number; `common_factor`, the number of tenure-landscapes (current conditions included) whose
#'   counts share a factor, for which a whole product does not fix the count; and `n_landscapes`,
#'   the number of tenure-landscapes and current conditions checked.
province_tenure_counts <- function(
  study_area,
  reporting_polygons,
  study_area_reporting,
  postprocess_dir = file.path("outputs", study_area, "postprocess"),
  mainsim_dir = file.path("outputs", study_area, "mainSim")
) {
  rp <- reporting_polygons
  ten <- .report05_tenures(rp)[, .(tenure, name, province)]
  ten[, study_area := study_area]
  age_classes <- LandWebUtils:::.ageClasses
  age_cutoffs <- LandWebUtils:::.ageClassCutOffs

  agg <- file.path(postprocess_dir, "_aggregates")
  lw <- .report05_lw(agg, "FMA", c("leadingShare", .report04_patch_metrics))
  keep <- function(d) d[poly %in% ten$tenure][, tenure := poly][]
  nrv <- keep(lw$nrv)
  cc <- keep(lw$cc)
  snaps <- unique(nrv[metric == "leadingShare", .(rep, time)])
  data.table::setorder(snaps, rep, time)

  ## the tenures' cells, on the grid of the current-condition map
  cc_vtm <- .report05_cc_vtm(postprocess_dir)
  template <- terra::rast(cc_vtm)
  fma <- .lw_report_polys(rp[["FMA"]], study_area_reporting)
  cells <- .lw_polygon_cells(template, fma[fma$Name %in% ten$tenure], ten$tenure)

  map_file <- function(dir, kind, rep, time) {
    file.path(dir, sprintf("rep%02d", rep), sprintf("%s_year%04d.tif", kind, time))
  }
  count <- function(vtm_file, tsf_file) {
    missing <- c(vtm_file, tsf_file)[!file.exists(c(vtm_file, tsf_file))]
    if (length(missing)) {
      stop("map not found: ", paste(missing, collapse = ", "), call. = FALSE)
    }
    .lw_forest_px(vtm_file, tsf_file, cells, template, age_cutoffs, age_classes)
  }
  forest_nrv <- data.table::rbindlist(lapply(seq_len(nrow(snaps)), function(i) {
    r <- snaps$rep[[i]]
    t <- snaps$time[[i]]
    n <- count(
      map_file(file.path(postprocess_dir, "_reportingMaps"), "vegTypeMap", r, t),
      map_file(mainsim_dir, "rstTimeSinceFire", r, t)
    )
    data.table::data.table(tenure = names(n), rep = r, time = t, n = unname(n))
  }))
  ## the current condition's time since fire, beside the year-0 snapshot NRV_summary summarised
  cc_tsf <- file.path(mainsim_dir, c("_cc/rep01", "rep01"), "rstTimeSinceFire_year0000.tif")
  cc_tsf <- cc_tsf[file.exists(cc_tsf)]
  if (!length(cc_tsf)) {
    stop("no current-condition time-since-fire map under ", mainsim_dir, call. = FALSE)
  }
  n_cc <- count(cc_vtm, cc_tsf[[1L]])
  forest_cc <- data.table::data.table(tenure = names(n_cc), n = unname(n_cc))

  share <- function(d) d[metric == "leadingShare", .(tenure, vegType, ageClass, rep, time, value)]
  px_nrv <- .lw_shares_to_px(share(nrv), forest_nrv, c("tenure", "rep", "time"))
  px_cc <- .lw_shares_to_px(
    share(cc)[, .(tenure, vegType, ageClass, value)],
    forest_cc,
    "tenure"
  )
  old_patches <- function(d) {
    d <- d[metric %in% .report04_patch_metrics & ageClass == "Old" & vegType == "All species"]
    d[, min_patch_ha := as.integer(sub("^totalArea_ge([0-9]+)ha$", "\\1", metric))]
    d[]
  }
  list(
    study_area = study_area,
    tenures = ten,
    forest_nrv = forest_nrv,
    forest_cc = forest_cc,
    px_nrv = px_nrv$px[, .(tenure, vegType, ageClass, rep, time, px)],
    px_cc = px_cc$px[, .(tenure, vegType, ageClass, px)],
    patch_nrv = old_patches(nrv)[, .(tenure, min_patch_ha, rep, time, value)],
    patch_cc = old_patches(cc)[, .(tenure, min_patch_ha, value)],
    pixel_ha = prod(terra::res(template)) / 1e4,
    max_frac = max(px_nrv$max_frac, px_cc$max_frac),
    common_factor = px_nrv$common_factor + px_cc$common_factor,
    n_landscapes = nrow(forest_nrv) + nrow(forest_cc)
  )
}

## ---- version 2 ------------------------------------------------------------------------------

## v2 run directories the province code reads that v2_run_dir() does not resolve by name: the Northwest
## Territories run exists only as its run of 2021-03-08. (Kept here, not in .v2_dated_runs, which
## report 05's targets depend on.)
.v2_province_dirs <- c(provNWT = "provNWT_highDispersal_logROS_2021-03-08")

## A v2 run's directory, as v2_run_dir() finds it or from .v2_province_dirs; NA if missing.
.v2_province_run_dir <- function(run, v2_root = "outputs_v2") {
  if (run %in% names(.v2_province_dirs)) {
    d <- file.path(v2_root, .v2_province_dirs[[run]])
    return(if (!is.na(v2_root) && dir.exists(d)) d else NA_character_)
  }
  v2_run_dir(run, v2_root)
}

## A reporting layer of a v2 run's `ml_preamble.rds` (`x`, its map object) as a `SpatVector`, with the
## map's CRS where the layer carries none (as read_v2_fma_boundary() reads its layers).
.v2_ml_layer <- function(x, layer) {
  v <- terra::vect(sf::st_as_sf(get(layer, envir = x@.xData, inherits = FALSE)))
  if (!nzchar(terra::crs(v))) {
    terra::crs(v) <- x@CRS@projargs
  }
  v
}

#' One polygon of a v2 run's reporting layer
#'
#' @param run_dir A v2 run directory.
#' @param layer The reporting layer in the run's `ml_preamble.rds`.
#' @param polygon The polygon's `Name` in that layer.
#'
#' @return The polygon (all features of that name, dissolved) as a one-feature `SpatVector` in the
#'   LandWeb LCC. It is an error for the run, layer or polygon to be missing, or for the polygon to
#'   have no valid geometry.
read_v2_polygon <- function(run_dir, layer, polygon) {
  ml_rds <- file.path(run_dir, "ml_preamble.rds")
  if (!file.exists(ml_rds)) {
    stop("the v2 run saved no reporting polygons: ", ml_rds, call. = FALSE)
  }
  x <- readRDS(ml_rds)
  if (!exists(layer, envir = x@.xData, inherits = FALSE)) {
    stop("No v2 reporting layer '", layer, "' in ", ml_rds, call. = FALSE)
  }
  v <- .v2_ml_layer(x, layer)
  if (!"Name" %in% names(v) || !any(v$Name %in% polygon)) {
    stop(
      "No polygon '",
      polygon,
      "' in v2 reporting layer '",
      layer,
      "' of ",
      ml_rds,
      call. = FALSE
    )
  }
  out <- .fma_dissolve(v[v$Name %in% polygon, ], .fma_target_crs())
  if (is.null(out)) {
    stop(
      "v2 polygon '",
      polygon,
      "' in layer '",
      layer,
      "' of ",
      ml_rds,
      " has no valid geometry",
      call. = FALSE
    )
  }
  out
}

#' The v2 provincial-run polygons that are version 3 tenures
#'
#' The tenures one of v2's provincial runs reported on as a polygon of its own: the polygon that best
#' overlaps the v3 tenure in the run's tenure layer, where it covers at least 90% of the tenure and at
#' least 90% of it lies in the tenure (geometry check of 2026-12-09, as v2_v3_crosswalk()). In Alberta
#' the layer is the forest management units, and AlPac, Crowsnest, SprayLake, Tolko_HP and
#' WeyCo_Pembina have none (WeyCo_Pembina's unit R15 is 89% inside it). v2 made no provincial run of
#' British Columbia or Ontario, and its Northwest Territories run reported on the territory only.
#'
#' @return A `data.frame`, one row per tenure: `province`, `tenure` (v3 code), `run` (see
#'   [v2_run_dir()]), `layer` (as in [v2_v3_crosswalk()]), `zone` (the polygon's name in the summary
#'   files), `polygon` (its `Name` in the run's `ml_preamble.rds`), and the overlaps `pct_of_v3`
#'   (share of the v3 tenure inside the polygon) and `pct_of_v2` (share of the polygon inside the
#'   tenure), in percent.
v2_province_polygons <- function() {
  ab <- data.frame(
    tenure = c(
      "ANC",
      "BlueRidge",
      "Canfor",
      "CanforWhitecourt",
      "Manning",
      "Mercer_E",
      "Mercer_W",
      "MillarWestern",
      "Sundre",
      "Tolko_Norbord_LC",
      "Tolko_Vand_WF_SL",
      "Vanderwell",
      "WF_Edson",
      "WF_Hinton",
      "WF_Tolko",
      "WeyCo_GrandePr"
    ),
    zone = c(
      "W15",
      "W14",
      "G15",
      "W16",
      "P20",
      "P21",
      "P19",
      "S20",
      "R10",
      "F26",
      "S17",
      "S24",
      "R13",
      "E14",
      "S21",
      "G16"
    ),
    pct_of_v3 = c(
      98.83,
      99.36,
      99.27,
      99.28,
      99.33,
      99.63,
      99.43,
      99.34,
      99.27,
      99.77,
      99.54,
      97.87,
      98.89,
      99.3,
      99.2,
      99.36
    ),
    pct_of_v2 = c(
      97.44,
      98.94,
      96.47,
      92.55,
      92.21,
      96.98,
      98.18,
      96.28,
      94.77,
      99.27,
      96.47,
      96.02,
      98.01,
      96.39,
      98.4,
      94.6
    )
  )
  ab$polygon <- ab$zone
  ab$province <- "AB"
  ab$run <- "provAB"
  ab$layer <- "AB FMU Boundaries"
  sk <- data.frame(
    tenure = c(
      "SK_BronsonGreen",
      "SK_Glaslyn",
      "SK_MeadowLake",
      "SK_NorthCentral",
      "SK_NorthEast",
      "SK_PasquiaPorc",
      "SK_PrinceAlbert"
    ),
    zone = paste(
      c(
        "Meadow Lake OSB",
        "L  M Wood Products",
        "Mistik",
        "Kitsaki Zelensky",
        "Mee-Toos",
        "Pasquia-Porcupine",
        "Prince Albert FMA"
      ),
      "Saskatchewan"
    ),
    pct_of_v3 = c(98.02, 96.96, 99.02, 98.55, 99.73, 98.24, 99.56),
    pct_of_v2 = c(98.34, 96.78, 99.21, 98.48, 99.45, 98.6, 99.35)
  )
  sk$polygon <- sk$zone
  sk$province <- "SK"
  sk$run <- "provSK"
  sk$layer <- "SK FMAs"
  mb <- data.frame(
    tenure = c("MB_FML2", "MB_FML3"),
    zone = c("FML-2", "FML-3"),
    pct_of_v3 = c(99.72, 99.79),
    pct_of_v2 = c(99.82, 99.83)
  )
  mb$polygon <- paste(mb$zone, "Manitoba")
  mb$province <- "MB"
  mb$run <- "provMB"
  mb$layer <- "MB FMLA"
  cols <- c("province", "tenure", "run", "layer", "zone", "polygon", "pct_of_v3", "pct_of_v2")
  x <- rbind(ab[, cols], sk[, cols], mb[, cols])
  rownames(x) <- NULL
  x
}

#' v2's whole-province summaries
#'
#' The provincial runs' summaries of the whole province or territory each simulated; British Columbia
#' and Ontario, which v2 ran no provincial run for, from its whole-area run (`LandWeb_full`), which
#' summarised the part of each province in the LandWeb area.
#'
#' @return A `data.frame`: `province`, `run` (see [v2_run_dir()]; `provNWT` is resolved by
#'   `.v2_province_run_dir()`), `layer` and `zone` of the summary, and `kind` (`"provincial"` or
#'   `"whole area"`).
v2_province_runs <- function() {
  data.frame(
    province = c("AB", "SK", "MB", "NT", "BC", "ON"),
    run = c("provAB", "provSK", "provMB", "provNWT", "LandWeb_full", "LandWeb_full"),
    layer = c("AB", "SK", "MB", "NWT", "LandWeb Provinces", "LandWeb Provinces"),
    zone = c(
      "Alberta",
      "Saskatchewan",
      "Manitoba",
      "Northwest Territories",
      "British Columbia",
      "Ontario"
    ),
    kind = c(rep("provincial", 4L), rep("whole area", 2L))
  )
}

## One v2 provincial-run polygon: its pixel counts per type, age class and landscape (from the
## summary files' NPixels), today's (from the run's current-condition maps), its old-forest patch areas
## and how closely the maps reproduce the current share of all forest in each age class that v2 saved.
## (A rare type's share by age class can differ by tens of points: in provAB's forest management
## units, a type of 8 to 60 pixels, where one pixel moves the share by several points.)
.v2_province_polygon <- function(run_dir, layer, zone, polygon, age_classes, age_cutoffs) {
  lead <- read_v2_leading(run_dir, layer, zone)
  types <- lead$nrv[vegType != "All species"]
  px_nrv <- types[, .(px = sum(n_pixels)), by = .(vegType, ageClass, rep, time)]
  all <- lead$nrv[vegType == "All species", .(all = sum(n_pixels)), by = .(rep, time)]
  chk <- merge(
    px_nrv[, .(types = sum(px)), by = .(rep, time)],
    all,
    by = c("rep", "time"),
    all = TRUE
  )
  if (any(is.na(chk$types) | is.na(chk$all) | chk$types != chk$all)) {
    stop(
      "the types' pixels do not add up to all forest for '",
      zone,
      "' in ",
      run_dir,
      call. = FALSE
    )
  }
  forest_nrv <- merge(lead$landscapes, all, by = c("rep", "time"), all.x = TRUE)
  forest_nrv[is.na(all), all := 0]
  data.table::setnames(forest_nrv, "all", "n")
  pat <- read_v2_patches(run_dir, layer, zone, n_snapshots = nrow(lead$landscapes))
  geom <- read_v2_polygon(run_dir, layer, polygon)
  comp <- v2_cc_composition(run_dir, geom, age_classes, age_cutoffs)
  list(
    forest_nrv = forest_nrv,
    px_nrv = px_nrv,
    px_cc = comp$by_age[vegType != "All species", .(vegType, ageClass, px = n_pixels)],
    forest_cc = sum(comp$share$n_pixels),
    patch_nrv = pat$nrv,
    patch_cc = pat$cc,
    cc_check = .v2_cc_check(comp$by_age[vegType == "All species"], lead$cc, zone)
  )
}

## The largest difference between v2's current-condition maps (`map`) and the current shares it saved
## (`saved`), over the rows (vegType, ageClass) both hold. Stops when they share none, where max()
## would return -Inf, which reads as a pass.
.v2_cc_check <- function(map, saved, zone) {
  cmp <- merge(map, saved, by = c("vegType", "ageClass"), suffixes = c("_map", "_saved"))
  d <- abs(cmp$value_map - cmp$value_saved)
  if (all(is.na(d))) {
    stop(
      "no age class to compare between v2's current-condition maps and its saved shares for '",
      zone,
      "'",
      call. = FALSE
    )
  }
  max(d, na.rm = TRUE)
}

## a province's or territory's English name, from its two-letter code; stops on a code it does not
## know, which would otherwise name a CSV "NA.csv"
.province_name <- function(code) {
  codes <- LandWebUtils:::.canadaJurisdictionCodes()
  out <- unname(names(codes)[match(code, codes)])
  bad <- unique(code[is.na(out)])
  if (length(bad)) {
    stop("unknown province or territory code: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  out
}

## ---- pooling ------------------------------------------------------------------------------------

## The pooled metrics of one set of tenures (or v2 polygons), from summed pixel counts, per landscape
## (`rep`, `time`; the current condition is one landscape, `rep` and `time` 0): `px` (`vegType`,
## `ageClass`, `px`), `forest` (`n` forest pixels) and `patch` (`min_patch_ha`, `value` ha), each with
## `rep` and `time`; `types`, the set's vegetation types. Returns, per landscape:
##   age    share of all forest in each age class (vegType "All species")
##   share  share of forest each type leads, 0 where a type of the set is absent
##   type   share of each type's forest in each age class, only where the type is present
##   patch  ha of old forest in patches of at least `min_patch_ha` (NULL without `patch`)
## A landscape without forest has no shares.
.pool_metrics <- function(px, forest, patch, types, age_classes) {
  land <- c("rep", "time")
  px <- px[, .(px = sum(px)), by = c(land, "vegType", "ageClass")]
  forest <- forest[, .(n = sum(n)), by = land]
  ## every type and age class of the set in every landscape, so that absent ones count as 0
  combos <- data.table::CJ(vegType = types, ageClass = age_classes)
  grid <- forest[rep(seq_len(nrow(forest)), each = nrow(combos))]
  grid[, `:=`(
    vegType = rep(combos$vegType, nrow(forest)),
    ageClass = rep(combos$ageClass, nrow(forest))
  )]
  d <- merge(grid, px, by = c(land, "vegType", "ageClass"), all.x = TRUE)
  d[is.na(px), px := 0]
  d <- d[n > 0]
  age <- d[, .(vegType = "All species", value = sum(px) / n[[1L]]), by = c(land, "ageClass")]
  share <- d[, .(value = sum(px) / n[[1L]]), by = c(land, "vegType")]
  d[, type_px := sum(px), by = c(land, "vegType")]
  type <- d[type_px > 0, .(vegType, ageClass, value = px / type_px), by = land]
  list(
    age = age,
    share = share,
    type = type,
    patch = if (!is.null(patch)) patch[, .(value = sum(value)), by = c(land, "min_patch_ha")]
  )
}

## the current condition as one landscape, for .pool_metrics()
.cc_land <- function(d) data.table::copy(d)[, `:=`(rep = 0L, time = 0L)][]

#' Pool the study-area groups' tenures by province, with version 2 over the same tenures
#'
#' @param parts A list of [province_tenure_counts()] results.
#' @param v2_root Directory holding the v2 runs.
#' @param v2_polygons [v2_province_polygons()].
#' @param v2_runs [v2_province_runs()].
#' @param species_units Named list, one element per study-area group: the `units` table of target
#'   `sppList_<group>` ([LandWebUtils::landweb_species_units()]), the species the group simulates; or
#'   `NULL`.
#'
#' @return A list: `tenures` (every tenure pooled, with `in_v2`, whether its v2 polygon is pooled
#'   too); `sets` (per province and set, `"all"` tenures or `"v2"` those with a v2 polygon, and
#'   version: tenures, landscapes, area simulated as forest today in ha); the percentile tables of
#'   [report04_compare()] by province and set, `age` (share of all forest by age class), `share`
#'   (share of forest each type leads), `type` (share of a type's forest by age class), `patch` (ha
#'   of old forest in large patches) and `patch_share` (the same over the area simulated as forest
#'   today); `v2_whole` (v2's whole-province share of all forest by age class, percentiles, with the
#'   run and its `kind`); `v2_runs` (each pooled v2 run's settings: `province`, `run_dir`, `setting`,
#'   `value`, as report 04's `runs`); `species` (each group's simulated units: `study_area`, `unit`,
#'   LandWeb `group`, `share` of tree cover; `NULL` without `species_units`); and
#'   `checks` (largest share x count distance from a whole number, v3; largest difference between
#'   v2's current-condition maps and the current share of all forest by age class it saved).
pool_provinces <- function(
  parts,
  v2_root = "outputs_v2",
  v2_polygons = v2_province_polygons(),
  v2_runs = v2_province_runs(),
  species_units = NULL
) {
  rb <- function(k) {
    data.table::rbindlist(lapply(parts, function(p) p[[k]]), use.names = TRUE)
  }
  ## the species each group pooled simulates
  species <- NULL
  if (!is.null(species_units)) {
    sas <- vapply(parts, `[[`, character(1), "study_area")
    ok <- vapply(
      sas,
      function(sa) all(c("unit", "group", "share") %in% names(species_units[[sa]])),
      logical(1)
    )
    if (!all(ok)) {
      stop("no simulated species for ", paste(sas[!ok], collapse = ", "), call. = FALSE)
    }
    species <- data.table::rbindlist(lapply(sas, function(sa) {
      data.table::as.data.table(species_units[[sa]])[, .(study_area = sa, unit, group, share)]
    }))
  }
  tenures <- rb("tenures")
  dup <- tenures$tenure[duplicated(tenures$tenure)]
  if (length(dup)) {
    stop("tenures in more than one group: ", paste(unique(dup), collapse = ", "), call. = FALSE)
  }
  if (anyNA(tenures$province)) {
    stop(
      "tenures without a province: ",
      paste(tenures[is.na(province), tenure], collapse = ", "),
      call. = FALSE
    )
  }
  pix <- unique(vapply(parts, `[[`, numeric(1), "pixel_ha"))
  if (length(pix) != 1L) {
    stop("the groups' pixel sizes differ", call. = FALSE)
  }
  v2p <- data.table::as.data.table(v2_polygons)[tenure %in% tenures$tenure]
  tenures[, in_v2 := tenure %in% v2p$tenure]
  age_classes <- LandWebUtils:::.ageClasses
  age_cutoffs <- LandWebUtils:::.ageClassCutOffs

  forest_nrv <- rb("forest_nrv")
  forest_cc <- .cc_land(rb("forest_cc"))
  px_nrv <- rb("px_nrv")
  px_cc <- .cc_land(rb("px_cc"))
  patch_nrv <- rb("patch_nrv")
  patch_cc <- .cc_land(rb("patch_cc"))

  ## v3: one set of tenures; the landscapes every tenure has
  v3_set <- function(prov, set, ten) {
    lands <- forest_nrv[tenure %in% ten, .(k = .N), by = .(rep, time)][
      k == length(ten),
      .(rep, time)
    ]
    in_set <- function(d) d[tenure %in% ten][lands, on = c("rep", "time"), nomatch = NULL]
    types <- sort(unique(c(px_nrv[tenure %in% ten, vegType], px_cc[tenure %in% ten, vegType])))
    nrv <- .pool_metrics(in_set(px_nrv), in_set(forest_nrv), in_set(patch_nrv), types, age_classes)
    cc <- .pool_metrics(
      px_cc[tenure %in% ten],
      forest_cc[tenure %in% ten],
      patch_cc[tenure %in% ten],
      types,
      age_classes
    )
    list(
      nrv = nrv,
      cc = cc,
      info = data.table::data.table(
        province = prov,
        set = set,
        version = "v3",
        tenures = length(ten),
        landscapes = nrow(lands),
        landscapes_dropped = data.table::uniqueN(forest_nrv[tenure %in% ten, .(rep, time)]) -
          nrow(lands),
        forest_cc_ha = sum(forest_cc[tenure %in% ten, n]) * pix
      )
    )
  }
  ## v2: the polygons of one provincial run, pooled landscape by landscape
  v2_set <- function(prov) {
    p <- v2p[province == prov]
    run_dir <- .v2_province_run_dir(p$run[[1L]], v2_root)
    if (is.na(run_dir)) {
      stop("v2 run not found under '", v2_root, "': ", p$run[[1L]], call. = FALSE)
    }
    one <- lapply(seq_len(nrow(p)), function(i) {
      .v2_province_polygon(
        run_dir,
        p$layer[[i]],
        p$zone[[i]],
        p$polygon[[i]],
        age_classes,
        age_cutoffs
      )
    })
    lands <- unique(one[[1L]]$forest_nrv[, .(rep, time)])
    same <- vapply(
      one,
      function(o) data.table::fsetequal(unique(o$forest_nrv[, .(rep, time)]), lands),
      logical(1)
    )
    if (!all(same)) {
      stop("the polygons of ", basename(run_dir), " have different landscapes", call. = FALSE)
    }
    b <- function(k) data.table::rbindlist(lapply(one, `[[`, k), use.names = TRUE)
    types <- sort(unique(c(b("px_nrv")$vegType, b("px_cc")$vegType)))
    settings <- read_v2_run_settings(run_dir)
    pix_v2 <- as.numeric(settings[["pixel_m"]])^2 / 1e4
    nrv <- .pool_metrics(b("px_nrv"), b("forest_nrv"), NULL, types, age_classes)
    ## v2's patch files number the landscapes 1, 2, ... in the same order in every polygon
    nrv$patch <- b("patch_nrv")[, .(value = sum(value)), by = .(snapshot, min_patch_ha)]
    cc <- .pool_metrics(
      .cc_land(b("px_cc")),
      .cc_land(data.table::data.table(n = sum(vapply(one, `[[`, numeric(1), "forest_cc")))),
      .cc_land(b("patch_cc")),
      types,
      age_classes
    )
    list(
      nrv = nrv,
      cc = cc,
      info = data.table::data.table(
        province = prov,
        set = "v2",
        version = "v2",
        tenures = nrow(p),
        landscapes = nrow(lands),
        landscapes_dropped = 0L,
        forest_cc_ha = sum(vapply(one, `[[`, numeric(1), "forest_cc")) * pix_v2
      ),
      check = data.table::data.table(
        province = prov,
        run = basename(run_dir),
        v2_cc_map_vs_saved = max(vapply(one, `[[`, numeric(1), "cc_check"))
      ),
      ## the run's settings, regeneration included, as report 04 keeps them per tenure
      run = .v2_add_regeneration(data.table::data.table(
        tenure = prov,
        run_dir = basename(run_dir),
        setting = names(settings),
        value = unname(settings)
      ))[, .(province = tenure, run_dir, setting, value)]
    )
  }

  provs <- sort(unique(tenures$province))
  sets <- list()
  for (p in provs) {
    sets[[length(sets) + 1L]] <- c(v3_set(p, "all", tenures[province == p, tenure]), set = "all")
    if (any(v2p$province == p)) {
      sets[[length(sets) + 1L]] <- c(v3_set(p, "v2", v2p[province == p, tenure]), set = "v2")
      sets[[length(sets) + 1L]] <- c(v2_set(p), set = "v2")
    }
  }
  info <- data.table::rbindlist(lapply(sets, `[[`, "info"))
  collect <- function(kind, metric) {
    data.table::rbindlist(
      lapply(sets, function(s) {
        d <- data.table::copy(s[[kind]][[metric]])
        d[, `:=`(province = s$info$province, set = s$set, version = s$info$version)]
      }),
      use.names = TRUE,
      fill = TRUE
    )
  }
  cmp <- function(metric, by) {
    report04_compare(collect("nrv", metric), collect("cc", metric), c("province", "set", by))
  }
  ## the patch areas over the area simulated as forest today, per set and version
  patch_share <- function(kind) {
    d <- collect(kind, "patch")
    d <- merge(
      d,
      info[, .(province, set, version, forest_cc_ha)],
      by = c("province", "set", "version")
    )
    d[, value := value / forest_cc_ha][, forest_cc_ha := NULL][]
  }

  ## v2's whole-province summaries: all forest by age class
  v2_whole <- data.table::rbindlist(lapply(seq_len(nrow(v2_runs)), function(i) {
    r <- v2_runs[i, ]
    if (!r$province %in% provs) {
      return(NULL)
    }
    run_dir <- .v2_province_run_dir(r$run, v2_root)
    if (is.na(run_dir)) {
      stop("v2 run not found under '", v2_root, "': ", r$run, call. = FALSE)
    }
    lead <- read_v2_leading(run_dir, r$layer, r$zone)
    report05_percentiles(
      lead$nrv[vegType == "All species"],
      lead$cc[vegType == "All species"],
      c("vegType", "ageClass")
    )[, `:=`(province = r$province, run = basename(run_dir), kind = r$kind)]
  }))

  list(
    built = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
    tenures = tenures,
    v2_polygons = v2p,
    sets = info,
    age = cmp("age", c("vegType", "ageClass")),
    share = cmp("share", "vegType"),
    type = cmp("type", c("vegType", "ageClass")),
    patch = cmp("patch", "min_patch_ha"),
    patch_share = report04_compare(
      patch_share("nrv"),
      patch_share("cc"),
      c("province", "set", "min_patch_ha")
    ),
    v2_whole = v2_whole,
    v2_runs = data.table::rbindlist(lapply(sets, `[[`, "run")),
    species = species,
    checks = list(
      v3_max_frac = max(vapply(parts, `[[`, numeric(1), "max_frac")),
      v3_common_factor = sum(vapply(parts, function(x) as.numeric(x$common_factor), numeric(1))),
      v3_landscapes = sum(vapply(parts, function(x) as.numeric(x$n_landscapes), numeric(1))),
      v2 = data.table::rbindlist(lapply(sets, `[[`, "check"))
    ),
    age_classes = age_classes,
    age_cutoffs = age_cutoffs
  )
}

#' Write the province-wide percentile tables, one CSV per province
#'
#' @param pooled The list from [pool_provinces()].
#' @param out_dir Directory to write (`outputs/_provinces`).
#'
#' @return The paths written, for a `format = "file"` target.
write_province_csvs <- function(pooled, out_dir = file.path("outputs", "_provinces")) {
  pcols <- c("min", "p12.5", "p25", "p50", "p75", "p87.5", "max")
  one <- function(d, metric, unit, scale) {
    d <- data.table::copy(data.table::as.data.table(d))
    for (k in c("vegType", "ageClass")) {
      if (!k %in% names(d)) d[, (k) := NA_character_]
    }
    if (!"min_patch_ha" %in% names(d)) {
      d[, min_patch_ha := NA_integer_]
    }
    places <- if (unit == "ha") 0L else 2L
    d[,
      (c("cc", pcols)) := lapply(.SD, function(x) round(scale * x, places)),
      .SDcols = c("cc", pcols)
    ]
    d[, .(
      province = .province_name(province),
      tenures = data.table::fifelse(
        set == "all",
        "all tenures",
        "tenures with a version 2 polygon"
      ),
      version,
      metric = metric,
      vegetation_type = vegType,
      age_class = ageClass,
      min_patch_ha,
      unit = unit,
      current = cc,
      landscapes = n,
      min,
      p12_5 = p12.5,
      p25,
      p50,
      p75,
      p87_5 = p87.5,
      max
    )]
  }
  out <- data.table::rbindlist(list(
    one(pooled$age$long, "share of all forest in the age class", "%", 100),
    one(pooled$share$long, "share of forest the type leads", "%", 100),
    one(pooled$type$long, "share of the type's forest in the age class", "%", 100),
    one(pooled$patch$long, "old forest in patches of at least min_patch_ha", "ha", 1),
    one(
      pooled$patch_share$long,
      "old forest in patches of at least min_patch_ha",
      "% of forest",
      100
    )
  ))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  files <- vapply(
    unique(out$province),
    function(p) {
      f <- file.path(out_dir, paste0(gsub(" ", "", p), ".csv"))
      data.table::fwrite(out[province == p], f)
      f
    },
    character(1)
  )
  ## a province no longer in the build leaves no file behind
  known <- file.path(
    out_dir,
    paste0(gsub(" ", "", names(LandWebUtils:::.canadaJurisdictionCodes())), ".csv")
  )
  stale <- setdiff(known[file.exists(known)], files)
  if (length(stale)) {
    unlink(stale)
  }
  unname(files)
}
