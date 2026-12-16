## Data for report 05, the per-study-area report (reports/05-study-area-report.qmd).
##
## build_report05_data() gathers, for one study-area group, everything the template shows, so the
## render only draws: the member tenures (the reporting units) and their areas, the area simulated as
## forest by vegetation type from the current-condition map and the share of it that LCC 2020 maps as
## forest, the per-replicate NRV values and the current condition from NRV_summary's parquet
## datasets, the v2 -> v3 boundary comparison, and where each simulated species' growth traits came
## from. Target `report05Data_<sa>` (R/targets_reports.R) calls it on a worker; the template reads
## the result from the file render_report05() writes.
##
## "Forest" in report 05 is the area simulated as forest: every pixel with a vegetation type, i.e.
## the land SCANFI 2025 maps as treed (or as forest land that recently lost its trees), including
## land that LCC 2020 calls shrubland, grassland or wetland (LandWebUtils::lcc2020_remap_table() lets
## SCANFI decide forest extent). The model burns and regrows all of it as forest.

## ---- registries: measured caveats the run's outputs do not record --------------------------------

#' Share of forest without a current-condition stand age, for each study-area group
#'
#' The preamble measures this at 30 m (LandWebUtils::cc_age_pct_missing()) and stops above
#' `ccAgeMaxMissing`, but saves no record of the value, so it is kept here as a literal.
#'
#' Measured 2026-12-15 on the 30 group tiles of config/studyAreaGroups.csv, over the area the
#' preamble checks (`studyArea_biomassParam`: the group's tile buffered 50 km, no convex hull), on
#' LCC 2020 forest cells at 30 m. The age is the November 2026 current-condition composite
#' (`forest_age_in2025.tif`) filled from the NTEMS 2022 forest age (+3 years), as
#' LandWebUtils::cc_age_composite() builds it. `pct_forest_unaged` is the share of those cells
#' without an age; `pct_biomass_unaged` is the same share among cells with SCANFI 2025 biomass > 0.
#' Unaged pixels stay NA at 240 m and Biomass_borealDataPrep imputes their ages.
#'
#' @return A data.frame with one row per group: `study_area`, `pct_forest_unaged` and
#'   `pct_biomass_unaged` (percent), in the order of config/studyAreaGroups.csv.
cc_age_measured <- function() {
  data.frame(
    study_area = c(
      "AspenParklandBorealTransitionSK",
      "AspenParklandBorealTransitionAB",
      "AspenParklandLakeManitobaPlain",
      "AthabascaPlain",
      "CentralCanadianRockyMountains",
      "ChurchillRiverUpland",
      "ChurchillRiverUplandMB",
      "ChurchillRiverUplandSK",
      "ClearHillsUpland",
      "ContinentalRangesN",
      "ContinentalRangesS",
      "GreatSlaveKellerLakePlain",
      "HayRiverLowland",
      "HayRiverLowlandNorthernAlbertaUplands",
      "HayesRiverUpland",
      "HudsonBayLowland",
      "InterlakePlainMidBorealLowland",
      "LacSeulUplandLakeoftheWoods",
      "MidBorealUplands",
      "WabascaLowlandMidBorealUplands",
      "NormanRangePeelRiverPlateau",
      "NorthernAlbertaUplands",
      "NorthernCanadianRockyMountains",
      "SelwynLakeKazanRiverUpland",
      "SelwynLakeUpland",
      "SelwynTazinLakeUpland",
      "SelwynnMackenzieMountains",
      "SlaveRiverLowland",
      "TazinLakeCoppermineRiverUpland",
      "WesternAlbertaUplandPeaceLowland"
    ),
    pct_forest_unaged = c(
      19.133,
      9.768,
      57.342,
      3.589,
      1.666,
      11.29,
      14.882,
      4.368,
      1.179,
      1.46,
      2.433,
      11.01,
      3.812,
      8.612,
      11.269,
      21.487,
      24.338,
      15.725,
      4.416,
      2.634,
      16.22,
      1.628,
      3.279,
      24.882,
      8.637,
      5.645,
      30.263,
      9.163,
      7.321,
      2.003
    ),
    pct_biomass_unaged = c(
      18.924,
      9.523,
      57.094,
      3.517,
      1.242,
      11.149,
      14.743,
      4.307,
      1.108,
      1.001,
      1.91,
      10.725,
      3.741,
      8.322,
      11.03,
      21.218,
      24.168,
      15.625,
      4.311,
      2.551,
      15.936,
      1.288,
      1.824,
      24.678,
      8.273,
      5.494,
      29.606,
      9.029,
      6.889,
      1.883
    ),
    stringsAsFactors = FALSE
  )
}

#' The `ccAgeMaxMissing` limit for each group whose gap exceeds the default
#'
#' The preamble's default limit is 25%. A group whose measured gap plus half a point goes past it
#' gets `ceiling(pct_forest_unaged + 0.5)`; the other groups get no entry and keep the default, so
#' their preamble commands do not change.
#'
#' @param measured A data.frame as returned by `cc_age_measured()`.
#' @param default The preamble's default limit, in percent.
#' @return A named numeric vector (names are groups, in the order of `measured`), possibly empty.
cc_age_limits <- function(measured, default = 25) {
  limit <- ceiling(measured$pct_forest_unaged + 0.5)
  keep <- limit > default
  stats::setNames(limit[keep], measured$study_area[keep])
}

#' Groups whose share of forest without an age is large enough to report
#'
#' @param measured A data.frame as returned by `cc_age_measured()`.
#' @param flag_pct Report the groups at or over this share, in percent.
#' @return A data.frame of `study_area` and `pct_forest_unaged`.
report05_cc_age_gaps <- function(measured = cc_age_measured(), flag_pct = 10) {
  out <- measured[
    measured$pct_forest_unaged >= flag_pct,
    c("study_area", "pct_forest_unaged"),
    drop = FALSE
  ]
  rownames(out) <- NULL
  out
}

#' Known bias of the BC current-condition ages, in years
#'
#' The age layer's BC step counts the years since the inventory photo twice (`2025 - REFERENCE_YEAR +
#' PROJ_AGE_1`, where `PROJ_AGE_1` is already projected to 2025), so BC stands read about this many
#' years too old (found 2026-10-26; the corrected layer is pending). Current-condition numbers for BC
#' tenures are provisional until it arrives.
report05_bc_age_bias_years <- function() 20L

## ---- labels -----------------------------------------------------------------------------------

## the kind of sub-region a crossed reporting layer splits a tenure into
.report05_subregion_kinds <- c(
  ANSR = "natural subregion",
  BEC = "biogeoclimatic zone",
  NT_Ecoregion = "ecoregion",
  Ecoregion = "ecoregion"
)

## a species code (LandR) -> a common name from the species table, else the code
.report05_spp_name <- function(code, sppEquiv) {
  eq <- data.table::as.data.table(sppEquiv)
  i <- match(code, eq[["LandR"]])
  nm <- if ("PSP" %in% names(eq)) eq[["PSP"]][i] else NA_character_
  alt <- if ("EN_generic_full" %in% names(eq)) eq[["EN_generic_full"]][i] else NA_character_
  nm[is.na(nm) | !nzchar(nm)] <- alt[is.na(nm) | !nzchar(nm)]
  nm[is.na(nm) | !nzchar(nm)] <- code[is.na(nm) | !nzchar(nm)]
  paste0(toupper(substr(nm, 1, 1)), substring(nm, 2))
}

## ---- pieces -----------------------------------------------------------------------------------

## A study-area group's readable name (reports 04 and 05): the AAFC ecoregion it is named after,
## from the group's `Ecoregion` reporting layer ("Mid-Boreal Uplands", "Lake of the Woods"), else the
## code split at its capitals.
.report_group_label <- function(study_area, rp) {
  eco <- rp[["Ecoregion"]]
  eco_names <- if (!is.null(eco) && "REGION_NAM" %in% names(eco)) {
    unique(as.character(eco$REGION_NAM))
  } else {
    character(0)
  }
  hit <- eco_names[gsub("[^A-Za-z]", "", eco_names) == study_area]
  if (length(hit)) hit[[1L]] else gsub("([a-z])([A-Z])", "\\1 \\2", study_area)
}

## The tenures the report covers: the FMA-layer polygons that NRV_summary also crossed with the
## sub-region layers. The tenure layer is clipped to the group boundary, which also catches slivers
## of neighbouring tenures that belong to another group; LandWebUtils::buildCrossedReportingPolygons()
## crosses only the group's members, so a tenure with a crossed layer is a member.
.report05_tenures <- function(rp) {
  fma <- spatialutils::repair_geoms(terra::vect(rp[["FMA"]]))
  codes <- sort(unique(fma$Name))
  members <- codes[vapply(
    codes,
    function(t) any(startsWith(names(rp), paste0(t, " "))),
    logical(1)
  )]
  att <- data.table::as.data.table(terra::values(fma))
  ## each province's tenure name (as LandWebUtils::build_studyarea_crosswalk() reads them)
  name_cols <- intersect(
    c("FMA_NAME", "FML_NAME", "FMU_NAME", "TSA_NUMB_1", "FOREST_NAM"),
    names(att)
  )
  full_name <- vapply(
    members,
    function(t) {
      a <- att[att$Name == t]
      v <- unlist(a[, name_cols, with = FALSE], use.names = FALSE)
      v <- trimws(as.character(v[!is.na(v) & nzchar(trimws(as.character(v)))]))
      if (length(v)) v[[1L]] else NA_character_
    },
    character(1)
  )
  ## a tenure that fills none of those fields (the NWT areas): its name from the curated codes
  curated <- LandWebUtils::tenureShortNames()
  miss <- is.na(full_name)
  full_name[miss] <- curated$fma_name[match(members[miss], curated$NAME_SHORT)]
  full_name[is.na(full_name)] <- members[is.na(full_name)]
  ## The jurisdiction, from which jurisdiction's name field the tenure fills, as
  ## LandWebUtils::studyAreaCrosswalk() derives it: each field taken from whichever of the tenure's
  ## polygons fills it, blank fields counting as missing, and `Name` (here the code) given the full
  ## name, by which the NWT areas are recognised. Without any of those fields the identity function
  ## would call every tenure "AB", so that is an error.
  if (!length(name_cols)) {
    stop(
      "the FMA reporting layer has none of the jurisdictions' name fields (",
      "FMA_NAME, FML_NAME, FMU_NAME, TSA_NUMB_1, FOREST_NAM), so the tenures' jurisdictions are unknown",
      call. = FALSE
    )
  }
  province <- vapply(
    members,
    function(t) {
      a <- as.data.frame(att[att$Name == t])
      a <- as.data.frame(lapply(a, function(v) {
        v <- trimws(as.character(v))
        v <- v[!is.na(v) & nzchar(v)]
        if (length(v)) v[[1L]] else NA_character_
      }))
      a$Name <- full_name[[t]]
      LandWebUtils:::.fmaMemberIdentity(a)$province
    },
    character(1)
  )
  diss <- terra::aggregate(fma[fma$Name %in% members, "Name"], by = "Name")
  area <- stats::setNames(terra::expanse(diss, unit = "ha", transform = FALSE), diss$Name)
  data.table::data.table(
    tenure = members,
    name = unname(full_name),
    province = unname(province),
    bc = unname(province == "BC"),
    area_ha = unname(area[members])
  )
}

## Per tenure, the crossed layer that splits it into ecological sub-regions, by order of preference
## among the kinds present, skipping a layer that covers only part of the tenure (a tenure near a border
## can carry a sliver crossing with the neighbouring jurisdiction's layer). NA if none.
.report05_subregion_layer <- function(rp, tenure) {
  cand <- paste(tenure, names(.report05_subregion_kinds))
  cand <- cand[cand %in% names(rp)]
  if (!length(cand)) {
    return(NA_character_)
  }
  a <- vapply(
    cand,
    function(l) {
      v <- spatialutils::repair_geoms(terra::vect(rp[[l]]))
      sum(terra::expanse(v, unit = "ha", transform = FALSE))
    },
    numeric(1)
  )
  ## the first kind, in .report05_subregion_kinds' order of preference, that covers at least half as
  ## much as the best-covering one (ANSR and Ecoregion both cover an Alberta tenure; ANSR is wanted)
  cand[[which(a >= 0.5 * max(a))[[1L]]]]
}

## The current-condition vegetation-type map NRV_summary summarised: the urban-masked copy when the
## run had an urban mask, else rep01's year-0 map.
.report05_cc_vtm <- function(postprocess_dir) {
  f <- file.path(
    postprocess_dir,
    "_reportingMaps",
    c("_cc/rep01", "rep01"),
    "vegTypeMap_year0000.tif"
  )
  f <- f[file.exists(f)]
  if (!length(f)) {
    stop("no current-condition vegetation-type map under ", postprocess_dir, call. = FALSE)
  }
  f[[1L]]
}

## Area simulated as forest (ha) per polygon name and vegetation type in the current condition.
.report05_forest_area <- function(vtm, polys, layer) {
  a <- nrvtools::subregion_forested_area(vtm, polys, "Name")
  data.table::data.table(
    layer = layer,
    poly = a$poly,
    vegType = a$vegCover,
    area_ha = a$area_ha
  )
}

## Per polygon name, the pixels simulated as forest in the current condition (those with a vegetation
## type, counted as nrvtools::subregion_forested_area() counts them) and the share of them that LCC
## 2020 maps as forest. `lcc` is the preamble's `LandTypeCC_reporting`: LCC 2020 codes on the
## simulation grid (the most common 30 m class in each pixel), urban kept.
.report05_lcc2020_forest <- function(vtm, lcc, polys) {
  if (!terra::compareGeom(vtm, lcc, stopOnError = FALSE)) {
    stop("the LCC 2020 layer is not on the vegetation-type map's grid", call. = FALSE)
  }
  polys <- terra::project(polys, vtm)
  ext <- terra::extract(vtm, polys, cells = TRUE)
  vcol <- setdiff(names(ext), c("ID", "cell"))[[1L]]
  d <- data.table::data.table(
    poly = as.character(polys[["Name"]][[1L]])[ext[["ID"]]],
    veg = !is.na(as.character(ext[[vcol]])),
    ## raw codes, never the active category (labels can be lost on a file round trip)
    lcc = terra::values(lcc, mat = FALSE)[ext[["cell"]]]
  )
  d[
    veg & !is.na(poly),
    .(
      n_pixels = .N,
      lcc2020_forest = mean(lcc %in% LandWebUtils::lcc2020_classes()[["forest"]])
    ),
    by = poly
  ]
}

## Land that starts without trees: land-base pixels (`rtm`) that Biomass_borealDataPrep gave no
## cohorts (pixelGroup 0 in `pgm`, year 0), so they have no vegetation type in the current condition
## and are left out of it; mostly sparse stands (every species at or below `minCoverThreshold`) and
## recently disturbed forest. Per polygon name: land-base and bare pixels, and pixels counted in the
## current condition's age classes (a vegetation type and an age class), all forest and bare, by age
## class of the current-condition time since fire (`tsf`), binned as nrvtools:::.age_class_raster()
## bins it (intervals closed on the right).
.report05_bare_start <- function(vtm, rtm, pgm, tsf, polys, age_classes, age_cutoffs) {
  for (r in list(rtm, pgm, tsf)) {
    if (!terra::compareGeom(vtm, r, stopOnError = FALSE)) {
      stop("a year-0 layer is not on the vegetation-type map's grid", call. = FALSE)
    }
  }
  polys <- terra::project(polys, vtm)
  ext <- terra::extract(vtm, polys, cells = TRUE)
  vcol <- setdiff(names(ext), c("ID", "cell"))[[1L]]
  a <- terra::values(tsf, mat = FALSE)[ext[["cell"]]]
  ac <- findInterval(a, age_cutoffs[-1L], left.open = TRUE) + 1L
  ac[is.na(a) | a <= age_cutoffs[[1L]] - 0.1] <- NA_integer_
  pg <- terra::values(pgm, mat = FALSE)[ext[["cell"]]]
  d <- data.table::data.table(
    poly = as.character(polys[["Name"]][[1L]])[ext[["ID"]]],
    veg = !is.na(as.character(ext[[vcol]])),
    landbase = !is.na(terra::values(rtm, mat = FALSE)[ext[["cell"]]]),
    ageClass = age_classes[ac]
  )
  d[, bare := landbase & !veg & !is.na(pg) & pg == 0]
  d <- d[!is.na(poly)]
  counts <- d[, .(n_landbase = sum(landbase), n_bare = sum(bare)), by = poly]
  by_ac <- d[
    !is.na(ageClass),
    .(n_forest = sum(veg), n_bare = sum(bare)),
    by = .(poly, ageClass)
  ]
  list(counts = counts, by_age_class = by_ac)
}

## NRV_summary's file of zero rows for the vegetation types a polygon shows but lacks in a snapshot
## (`.fillLeadingZeros()`, its default `zerosFile`), one per `replicate=<id>/` of a dataset.
.report05_lw_zeros_file <- "lw_zeros.parquet"

## One reporting layer's per-replicate values and current condition, for the given metrics and
## vegetation types, from NRV_summary's `lw` parquet datasets. `zero_fill` marks the rows NRV_summary
## wrote as 0 for a vegetation type absent from that snapshot.
.report05_lw <- function(agg_dir, layer, metrics, vegTypes = NULL) {
  ref <- LandWebUtils::refCodeFor("lw", layer)
  lyr <- layer ## the datasets have a `layer` column of their own
  read_files <- function(files, zero_fill) {
    ds <- nrvtools::open_nrv_dataset(files)
    if (is.null(ds)) {
      return(NULL)
    }
    d <- data.table::as.data.table(dplyr::collect(dplyr::filter(ds, .data$metric %in% metrics)))
    if (!is.null(vegTypes)) {
      d <- d[d[["metric.1"]] %in% vegTypes]
    }
    d[, .(
      layer = lyr,
      poly = poly,
      metric = metric,
      vegType = metric.1,
      ageClass = class,
      rep = rep,
      time = time,
      value = value,
      zero_fill = zero_fill
    )]
  }
  read <- function(root) {
    f <- list.files(root, "[.]parquet$", recursive = TRUE, full.names = TRUE)
    zero <- basename(f) == .report05_lw_zeros_file
    d <- data.table::rbindlist(
      list(read_files(f[!zero], FALSE), read_files(f[zero], TRUE)),
      use.names = TRUE
    )
    if (nrow(d)) d else NULL
  }
  list(
    nrv = read(file.path(agg_dir, ref)),
    cc = read(file.path(agg_dir, paste0(ref, "_CC")))
  )
}

## `leadingProp` is the share of a vegetation type's own forest in each age class, so a snapshot
## without the type has no value (0 of 0 ha), not 0 in every age class: drop NRV_summary's zero rows
## for it. Area metrics (`leadingShare`, `totalArea_ge*ha`) keep theirs: 0 ha is a real value.
.report05_drop_absent <- function(d) {
  if (is.null(d)) {
    return(d)
  }
  d[!(metric == "leadingProp" & zero_fill)]
}

#' Percentiles of the simulated values, with the current condition's place among them
#'
#' @param nrv Per-replicate values (`value`), one row per replicate and snapshot.
#' @param cc Current-condition values (`value`), one row per group.
#' @param by Grouping columns, present in both.
#'
#' @return One row per group: the minimum, 12.5th, 25th, 50th, 75th and 87.5th percentiles and the
#'   maximum of the simulated values (`min`, `p12.5`, ..., `max`), their number `n`, the current
#'   condition `cc`, its mid-rank percentile among the simulated values `cc_rank` (0-100), and its
#'   `position`: `"below"` / `"above"` the simulated range, in its lower (`"low"`) or upper
#'   (`"high"`) quarter, or in its middle half (`"mid"`). A group with a current condition but no
#'   simulated value (a vegetation type that never leads in the simulations) has `n = 0` and `NA`
#'   percentiles, rank and position.
report05_percentiles <- function(nrv, cc, by) {
  probs <- c(0, 0.125, 0.25, 0.5, 0.75, 0.875, 1)
  qn <- c("min", "p12.5", "p25", "p50", "p75", "p87.5", "max")
  nrv <- data.table::as.data.table(nrv)
  cc <- data.table::as.data.table(cc)[, c(by, "value"), with = FALSE]
  data.table::setnames(cc, "value", "cc")
  q <- nrv[,
    c(
      stats::setNames(as.list(stats::quantile(value, probs, names = FALSE, type = 7)), qn),
      list(n = .N)
    ),
    by = by
  ]
  q <- merge(q, cc, by = by, all = TRUE)
  q[is.na(n), n := 0L]
  rk <- merge(nrv[, c(by, "value"), with = FALSE], cc, by = by)[,
    .(cc_rank = 100 * (mean(value < cc) + mean(value <= cc)) / 2),
    by = by
  ]
  q <- merge(q, rk, by = by, all.x = TRUE)
  q[,
    position := data.table::fcase(
      is.na(cc) | n == 0L , NA_character_ ,
      cc < min            , "below"       ,
      cc > max            , "above"       ,
      cc < p25            , "low"         ,
      cc > p75            , "high"        ,
      default = "mid"
    )
  ]
  q[]
}

## The species units of the area and where each unit's growth-curve traits came from, read from
## `growthTraitSource` (LandWebUtils::landweb_unit_growth_traits(): "<growthCurveSource> (<member>)",
## where growthCurveSource is "estimated" for a curve fitted to plot data and "imputed" for one given
## the hardwood or softwood mean).
.report05_growth_sources <- function(species, spp_list) {
  sp <- data.table::as.data.table(species)
  src <- as.character(sp[["growthTraitSource"]])
  kind <- sub(" [(].*$", "", src)
  from <- ifelse(grepl("[(].*[)]$", src), sub("^.*[(](.*)[)]$", "\\1", src), NA_character_)
  eq <- spp_list[["sppEquiv"]]
  units <- data.table::as.data.table(spp_list[["units"]])
  members <- units[["members"]][match(sp[["species"]], units[["unit"]])]
  members_lab <- vapply(
    strsplit(ifelse(is.na(members), sp[["species"]], members), "+", fixed = TRUE),
    function(m) paste(.report05_spp_name(m, eq), collapse = ", "),
    character(1)
  )
  share <- units[["share"]][match(sp[["species"]], units[["unit"]])]
  out <- data.table::data.table(
    unit = as.character(sp[["species"]]),
    members = members_lab,
    share = share,
    source = data.table::fcase(
      kind == "estimated" , "fitted"  ,
      kind == "imputed"   , "imputed" ,
      default = kind
    ),
    traits_from = ifelse(is.na(from), NA_character_, .report05_spp_name(from, eq)),
    growthTraitSource = src
  )
  out[order(-share, unit)]
}

## ---- main builder -------------------------------------------------------------------------------

#' Gather the data for one study-area group's report 05
#'
#' The map shows the group's `tile`, its `landscape` and its tenures. The group-wide numbers
#' (`group_area_ha` and the like) are still those of the union of the tenures.
#'
#' @param study_area Study-area group name.
#' @param reporting_polygons Value of target `reportingPolygons_<sa>`: a named list of `sf` layers.
#' @param species_traits Value of target `speciesTraits_<sa>` (with `species$growthTraitSource`).
#' @param spp_list Value of target `sppList_<sa>` (`sppEquiv`, `units`).
#' @param postprocess_dir NRV_summary's `postprocess/` directory for the study area.
#' @param v2_root Directory holding the v2 baseline runs, or `NA` to skip the v2 comparison.
#' @param veg_leading_prop The run's `vegLeadingProportion`, reported as the leading-type threshold.
#' @param lcc2020_file The preamble's LCC 2020 layer on the simulation grid (`LandTypeCC_reporting`),
#'   in the `preamble/` directory next to `postprocess_dir`.
#' @param tile The group's tile (the preamble's `studyAreaReporting`), an `sf` or `SpatVector` layer.
#' @param landscape The landscape simulated for the group (the preamble's `studyArea`: the tile and
#'   its buffer), an `sf` or `SpatVector` layer.
#' @param buffer_km The buffer the preamble adds around the tile (km), for the map caption.
#'
#' @return A named list; see the template for its use.
build_report05_data <- function(
  study_area,
  reporting_polygons,
  species_traits,
  spp_list,
  tile,
  landscape,
  buffer_km,
  postprocess_dir = file.path("outputs", study_area, "postprocess"),
  v2_root = "outputs_v2",
  veg_leading_prop = NA_real_,
  lcc2020_file = file.path(dirname(postprocess_dir), "preamble", "LandTypeCC_reporting_year1.tif")
) {
  for (nm in c("tile", "landscape")) {
    x <- get(nm)
    n <- if (is.null(x)) 0L else if (inherits(x, "SpatVector")) nrow(x) else NROW(x)
    if (n == 0L) stop("no ", nm, " for ", study_area, call. = FALSE)
  }
  rp <- reporting_polygons
  agg <- file.path(postprocess_dir, "_aggregates")
  tenures <- .report05_tenures(rp)
  if (!nrow(tenures)) {
    stop("no member tenures in the FMA reporting layer of ", study_area, call. = FALSE)
  }
  tenures[,
    sub_layer := vapply(tenure, function(t) .report05_subregion_layer(rp, t), character(1))
  ]
  ## the layer's kind is what follows the tenure code ("WF_Edson ANSR" -> "ANSR")
  tenures[, sub_kind := unname(.report05_subregion_kinds[sub("^[^ ]+ ", "", sub_layer)])]

  ## area simulated as forest by type, current condition, over repaired polygons
  vtm_file <- .report05_cc_vtm(postprocess_dir)
  vtm <- terra::rast(vtm_file)
  repaired <- function(x) spatialutils::repair_geoms(terra::vect(x))
  fma <- repaired(rp[["FMA"]][rp[["FMA"]]$Name %in% tenures$tenure, ])
  forest <- .report05_forest_area(vtm, fma, "FMA")
  sub_layers <- unique(stats::na.omit(tenures$sub_layer))
  forest_sub <- data.table::rbindlist(lapply(sub_layers, function(l) {
    .report05_forest_area(vtm, repaired(rp[[l]]), l)
  }))
  all_forest <- forest[vegType == "All species"]
  tenures[, forest_ha := all_forest$area_ha[match(tenure, all_forest$poly)]]
  tenures[is.na(forest_ha), forest_ha := 0]

  ## group outline and area
  grp <- terra::aggregate(fma)
  terra::values(grp) <- data.frame(Name = study_area)
  group_area_ha <- sum(terra::expanse(grp, unit = "ha", transform = FALSE))
  group_forest <- .report05_forest_area(vtm, grp, "group")
  group_forest_ha <- sum(group_forest[vegType == "All species"]$area_ha)

  ## share of the area simulated as forest that LCC 2020 maps as forest, per tenure and group
  if (!file.exists(lcc2020_file)) {
    stop("no LCC 2020 layer at ", lcc2020_file, call. = FALSE)
  }
  lcc <- terra::rast(lcc2020_file)
  lcc_t <- .report05_lcc2020_forest(vtm, lcc, fma)
  lcc_g <- .report05_lcc2020_forest(vtm, lcc, grp)
  ## the same pixels as the area simulated as forest, or the share describes another area
  cell_ha <- prod(terra::res(vtm)) / 1e4
  n_t <- lcc_t$n_pixels[match(tenures$tenure, lcc_t$poly)]
  n_t[is.na(n_t)] <- 0L
  n_ok <- isTRUE(all.equal(n_t * cell_ha, tenures$forest_ha)) &&
    isTRUE(all.equal(sum(lcc_g$n_pixels) * cell_ha, group_forest_ha))
  if (!n_ok) {
    stop("LCC 2020 share: pixel counts differ from the area simulated as forest", call. = FALSE)
  }
  tenures[, lcc2020_forest := lcc_t$lcc2020_forest[match(tenure, lcc_t$poly)]]
  group_lcc2020_forest <- sum(lcc_g$lcc2020_forest * lcc_g$n_pixels) / sum(lcc_g$n_pixels)

  ## NRV values: age-class shares by vegetation type per tenure, all-forest shares per sub-region,
  ## and old-forest area in large patches per tenure
  patch_metrics <- paste0("totalArea_ge", c(100L, 500L, 1000L, 5000L), "ha")
  lw_fma <- .report05_lw(agg, "FMA", c("leadingProp", patch_metrics))
  keep_t <- function(d) d[poly %in% tenures$tenure]
  ## every snapshot, before the absent types' rows are dropped
  snapshots <- unique(lw_fma$nrv[metric == "leadingProp", .(rep, time)])
  lw_fma <- lapply(lw_fma, .report05_drop_absent)
  type_nrv <- keep_t(lw_fma$nrv[metric == "leadingProp"])
  type_cc <- keep_t(lw_fma$cc[metric == "leadingProp"])
  old_patches <- function(d) {
    d <- keep_t(d[metric %in% patch_metrics & ageClass == "Old" & vegType == "All species"])
    d[, min_patch_ha := as.integer(sub("^totalArea_ge([0-9]+)ha$", "\\1", metric))]
    d[]
  }
  patch_nrv <- old_patches(lw_fma$nrv)
  patch_cc <- old_patches(lw_fma$cc)

  ## the crossed polygons are named "<sub-region> <tenure>", their layers "<tenure> <kind>"
  by_subregion <- function(d) {
    if (!nrow(d)) {
      return(d)
    }
    d[, tenure := sub(" [^ ]+$", "", layer)]
    d[, subregion := sub(paste0(" ", tenure[[1L]], "$"), "", poly), by = tenure]
    d[]
  }
  sub_lw <- lapply(sub_layers, function(l) {
    lapply(.report05_lw(agg, l, "leadingProp", "All species"), .report05_drop_absent)
  })
  sub_nrv <- by_subregion(data.table::rbindlist(lapply(sub_lw, `[[`, "nrv")))
  sub_cc <- by_subregion(data.table::rbindlist(lapply(sub_lw, `[[`, "cc")))
  forest_sub <- by_subregion(forest_sub)

  pct_type <- report05_percentiles(type_nrv, type_cc, c("poly", "vegType", "ageClass"))
  data.table::setnames(pct_type, "poly", "tenure")
  ## in how many snapshots each type leads some of the tenure's forest (the snapshots its
  ## age-class shares summarise), for every type with forest today or in any snapshot
  type_presence <- merge(
    unique(type_nrv[, .(tenure = poly, vegType, rep, time)])[,
      .(n_present = .N),
      by = .(tenure, vegType)
    ],
    unique(forest[area_ha > 0, .(tenure = poly, vegType)]),
    by = c("tenure", "vegType"),
    all = TRUE
  )
  type_presence[is.na(n_present), n_present := 0L]
  type_presence[, n_snapshots := nrow(snapshots)]
  pct_sub <- if (nrow(sub_nrv)) {
    report05_percentiles(sub_nrv, sub_cc, c("tenure", "subregion", "ageClass"))
  } else {
    NULL
  }
  pct_patch <- report05_percentiles(patch_nrv, patch_cc, c("poly", "min_patch_ha"))
  data.table::setnames(pct_patch, "poly", "tenure")

  ## v2 -> v3 boundary change; the map layers are simplified to 100 m, for drawing only
  simplify <- function(x) {
    if (is.null(x)) NULL else sf::st_simplify(x, preserveTopology = TRUE, dTolerance = 100)
  }
  boundary <- lapply(tenures$tenure, function(t) {
    cmp <- fma_boundary_compare(t, fma, v2_root)
    if (!is.null(cmp$geoms)) {
      cmp$geoms <- lapply(cmp$geoms, simplify)
    }
    cmp
  })
  names(boundary) <- tenures$tenure

  label <- .report_group_label(study_area, rp)

  age_gaps <- report05_cc_age_gaps()
  ## NRV_summary's `ageClasses` / `ageClassCutOffs` defaults, which _targets.R does not override
  age_classes <- LandWebUtils:::.ageClasses
  age_cutoffs <- LandWebUtils:::.ageClassCutOffs

  ## land that starts without trees (left out of the current condition), from the year-0 maps
  sa_dir <- dirname(postprocess_dir)
  tsf0 <- file.path(sa_dir, "mainSim", c("_cc/rep01", "rep01"), "rstTimeSinceFire_year0000.tif")
  year0 <- c(
    rtm = file.path(sa_dir, "preamble", "rasterToMatch_year1.tif"),
    pgm = file.path(sa_dir, "mainSim", "rep01", "pixelGroupMap_year0000.tif"),
    tsf = tsf0[file.exists(tsf0)][1L] ## the urban-masked copy, as for the vegetation-type map
  )
  if (anyNA(year0) || !all(file.exists(year0))) {
    stop("missing year-0 maps under ", sa_dir, call. = FALSE)
  }
  bs <- .report05_bare_start(
    vtm,
    terra::rast(year0[["rtm"]]),
    terra::rast(year0[["pgm"]]),
    terra::rast(year0[["tsf"]]),
    fma,
    age_classes,
    age_cutoffs
  )
  at <- match(tenures$tenure, bs$counts$poly)
  tenures[, bare := bs$counts$n_bare[at] / bs$counts$n_landbase[at]]
  ## the current all-forest age-class shares with that land counted by its time since fire: the
  ## bare pixels added to the forest pixels behind each share (NRV_summary's share, our counts)
  cc_with_bare <- merge(
    bs$by_age_class[, .(tenure = poly, ageClass, n_forest, n_bare)],
    pct_type[vegType == "All species", .(tenure, ageClass, cc)],
    by = c("tenure", "ageClass")
  )
  cc_with_bare[,
    cc_with_bare := (cc * sum(n_forest) + n_bare) / (sum(n_forest) + sum(n_bare)),
    by = tenure
  ]

  list(
    study_area = study_area,
    study_area_label = label,
    built = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
    tenures = tenures,
    group_area_ha = group_area_ha,
    group_forest_ha = group_forest_ha,
    group_lcc2020_forest = group_lcc2020_forest,
    group_forest = group_forest,
    map = list(
      tile = simplify(sf::st_as_sf(tile)),
      landscape = simplify(sf::st_as_sf(landscape)),
      tenures = simplify(sf::st_as_sf(terra::aggregate(fma[, "Name"], by = "Name")))
    ),
    forest = forest,
    forest_sub = forest_sub,
    type_nrv = type_nrv,
    type_cc = type_cc,
    sub_nrv = sub_nrv,
    sub_cc = sub_cc,
    patch_nrv = patch_nrv,
    patch_cc = patch_cc,
    pct_type = pct_type,
    cc_with_bare = cc_with_bare,
    type_presence = type_presence,
    pct_sub = pct_sub,
    pct_patch = pct_patch,
    boundary = boundary,
    ## how many of v3's tenures report 04 compares (the crosswalk, R/fma_boundary_change.R)
    v2_coverage = c(
      v2 = length(unique(v2_v3_crosswalk()$tenure)),
      v3 = nrow(LandWebUtils::tenureShortNames())
    ),
    ## what v2 did with the tenures it does not compare, all of them and this group's, by geometry
    v2_uncompared = data.table::as.data.table(v2_uncompared()),
    growth = .report05_growth_sources(species_traits$species, spp_list),
    design = list(
      reps = sort(unique(snapshots$rep)),
      times = sort(unique(snapshots$time)),
      pixel_ha = prod(terra::res(vtm)) / 1e4,
      pixel_m = terra::res(vtm)[[1L]],
      age_classes = age_classes,
      age_cutoffs = age_cutoffs,
      veg_leading_prop = veg_leading_prop,
      buffer_km = buffer_km,
      patch_sizes_ha = sort(unique(patch_nrv$min_patch_ha))
    ),
    caveats = list(
      cc_age_gap = age_gaps$pct_forest_unaged[match(study_area, age_gaps$study_area)],
      bc_tenures = tenures$tenure[tenures$bc],
      bc_age_bias_years = report05_bc_age_bias_years()
    ),
    ## project-relative paths, for the data appendix
    sources = list(
      postprocess_dir = postprocess_dir,
      cc_vtm = vtm_file,
      lcc2020 = lcc2020_file,
      lcc2020_forest_classes = LandWebUtils::lcc2020_classes()[["forest"]],
      lw_zeros_file = .report05_lw_zeros_file,
      year0 = year0,
      sub_layers = sub_layers
    )
  )
}

#' Build report 05's data from the targets store (for a render outside the pipeline)
#'
#' @param study_area Study-area group name.
#' @param buffer_km The preamble's buffer around the tile (km); see [build_report05_data()].
#' @param ... Passed to [build_report05_data()].
build_report05_data_from_store <- function(study_area, buffer_km, ...) {
  rd <- function(stem) targets::tar_read_raw(paste0(stem, "_", study_area))
  pre <- SpaDES.targets::sim_objects(
    rd("preamble"),
    objects = c("studyAreaReporting", "studyArea"),
    files = targets::tar_read_raw(paste0("preamble_", study_area, "_files"))
  )
  build_report05_data(
    study_area,
    reporting_polygons = rd("reportingPolygons"),
    species_traits = rd("speciesTraits"),
    spp_list = rd("sppList"),
    tile = pre[["studyAreaReporting"]],
    landscape = pre[["studyArea"]],
    buffer_km = buffer_km,
    ...
  )
}
