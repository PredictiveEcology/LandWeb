## Build the study-area PARTITION of the LandWeb area (regional groups) and its review artifacts:
##   outputs/_reference/studyAreaPartition.gpkg  -- tiles / units / members / ecoregions / area /
##                                                  buffer_only / grassland
##   outputs/_reference/studyAreaPartition.csv   -- one row per group (id, sizes, members, was)
##   outputs/_reference/studyAreaPartition_droppedTenures.csv -- tenures the crosswalk dropped
##   outputs/_reference/studyAreaPartition.png   -- STANDALONE map (title + legend; shareable)
##   outputs/_reference/studyAreaPartition_NWT.png -- the same map, zoomed on NW NWT and the YT border
##   outputs/_reference/studyAreaPartition_checks.txt -- the checks and the build's log
##
## The groups come from two tracked, hand-edited tables in config/:
##   studyAreaGroups.csv     -- unit_id -> group. If absent, the builder's proposal is written there.
##   studyAreaGroupPairs.csv -- ecoregions of different ecozones allowed in one group
##                              (ecoregion_a, ecoregion_b, note). If absent, the starting pairs are
##                              written there.
## See ?LandWebUtils::build_studyarea_partition for the units, the proposal and the checks.
##
## Study-area-INDEPENDENT, so it lives at the outputs/ root under `_reference/` (see CLAUDE.md).
## The partition itself is cached by `LandWebUtils::studyAreaPartition()` under INPUT_PATH; a cache
## hit skips the build, but its log (splits, merges, small groups left alone) is kept in the cache.
##
## RUN ON A COMPUTE NODE (it reads national layers):  Rscript-4.6.1 scripts/make_partition_reference.R
## Settings, all optional environment variables:
##   LWU_PATH    LandWebUtils source to load with pkgload (default: none, so the installed package,
##               which must have build_studyarea_partition())
##   INPUT_PATH  where the layers are downloaded  (default "inputs")
##   OUT_DIR     where the artifacts are written  (default "outputs/_reference")
##   CONFIG_DIR  where the two tables live         (default "config")
suppressMessages({
  library(sf)
  library(ggplot2)
})
lwu <- Sys.getenv("LWU_PATH", "")
inputPath <- Sys.getenv("INPUT_PATH", "inputs")
outDir <- Sys.getenv("OUT_DIR", "outputs/_reference")
cfgDir <- Sys.getenv("CONFIG_DIR", "config")
dir.create(outDir, recursive = TRUE, showWarnings = FALSE)
dir.create(cfgDir, recursive = TRUE, showWarnings = FALSE)
## LWU_PATH unset: the installed package (the packages/LandWebUtils submodule can lag behind it)
if (nzchar(lwu)) {
  suppressMessages(pkgload::load_all(lwu, quiet = TRUE))
} else {
  suppressMessages(library(LandWebUtils))
}
if (!exists("build_studyarea_partition", envir = asNamespace("LandWebUtils"), inherits = FALSE)) {
  stop(
    "LandWebUtils ",
    utils::packageVersion("LandWebUtils"),
    " has no build_studyarea_partition(): install a version with the study-area partition, ",
    "or set LWU_PATH to its source.",
    call. = FALSE
  )
}

crs <- LandWebCRS
jurisdictions <- c("AB", "BC", "SK", "MB", "NT")
bufferM <- 20000 ## the simulated landscape: the tile and a 20 km buffer
cellM <- 240 ## simulation pixel
## measured fit of mainSim RAM per replicate (GB) on the million cells of the buffered tile's bounding box
gbFit <- c(intercept = 11.0, slope = 0.38)
km2 <- function(x) sum(terra::expanse(x, unit = "km"))
bare <- function(x) {
  terra::values(x) <- NULL
  x
}
## a terra vector of `x` in `crs`, repaired with terra (sf::st_make_valid() drops tenures whose rings
## are stored the wrong way round)
repaired <- function(x) {
  v <- terra::vect(sf::st_as_sf(x))
  if (!terra::same.crs(v, crs)) {
    v <- terra::project(v, crs)
  }
  spatialutils::repair_geoms(v)
}
## run `code` with everything printed also going to `file`; on.exit() closes the file, and gives the
## console back, when a step fails too
withChecksFile <- function(file, code) {
  sink(file, split = TRUE)
  on.exit(sink(), add = TRUE)
  code
}

withChecksFile(file.path(outDir, "studyAreaPartition_checks.txt"), {
  cat(
    "Study-area partition of the LandWeb area, built",
    format(Sys.time(), "%Y-%m-%d %H:%M"),
    "\n\n"
  )

  ## ---- the tables -------------------------------------------------------------------------------------
  pairsFile <- file.path(cfgDir, "studyAreaGroupPairs.csv")
  groupsFile <- file.path(cfgDir, "studyAreaGroups.csv")
  if (!file.exists(pairsFile)) {
    write.csv(LandWebUtils:::.defaultGroupPairs(), pairsFile, row.names = FALSE)
    cat("wrote the starting pairs to", pairsFile, "\n")
  }
  haveGroups <- file.exists(groupsFile)
  cat(
    "pairs:",
    pairsFile,
    "\ngroups:",
    if (haveGroups) groupsFile else "the builder's proposal (no groups table yet)",
    "\n"
  )

  ## ---- the partition --------------------------------------------------------------------------------
  msgs <- character()
  warns <- character()
  t0 <- Sys.time()
  part <- withCallingHandlers(
    studyAreaPartition(
      inputPath,
      crs,
      jurisdictions = jurisdictions,
      groups = if (haveGroups) groupsFile else NULL,
      pairs = pairsFile
    ),
    message = function(m) {
      msgs <<- c(msgs, trimws(conditionMessage(m)))
      invokeRestart("muffleMessage")
    },
    ## a groups table that breaks the rules is warned about: keep the warning for the checks
    warning = function(w) {
      warns <<- c(warns, trimws(conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  buildMin <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  tiles <- part$tiles
  cwJur <- part$crosswalk
  dropped <- attr(part, "dropped_members")
  proposal <- attr(part, "proposal")
  buildLog <- attr(part, "log")
  if (!haveGroups) {
    prop <- proposal
    prop$area_km2 <- round(prop$area_km2, 1)
    write.csv(prop, groupsFile, row.names = FALSE, na = "")
    cat("wrote the proposal to", groupsFile, "\n")
  }
  cat(sprintf("build or cache read: %.1f min (%d messages)\n", buildMin, length(msgs)))
  if (length(msgs)) {
    writeLines(paste0("  message: ", msgs))
  }
  if (length(warns)) {
    writeLines(paste0("  warning: ", warns))
  }

  ## ---- the inputs, again, for the checks and the map --------------------------------------------------
  inp <- LandWebUtils:::.partitionInputs(inputPath, crs, jurisdictions)
  cwAll <- studyAreaCrosswalk(inputPath, crs)
  exclude <- eval(formals(build_studyarea_partition)$exclude)
  areaFull <- landweb_area(polygonClean(landweb_lthfc(inputPath, crs), type = "LandWeb"))
  ## the provinces and territories the whole LTHFC area touches
  provLayer <- nationalReportingLayers()
  provLayer <- provLayer[provLayer$NAME_SHORT == "Province", ]
  provAll <- buildReportingPolygons(
    terra::vect(areaFull),
    inputPath,
    crs,
    layers = provLayer,
    min_area_km2 = 0
  )[["Province"]]

  dom <- repaired(inp$area)
  tilesV <- terra::vect(tiles)
  ecoV <- repaired(inp$eco)
  members <- LandWebUtils:::.tenureMembers(inp$tenures, inp$crosswalk, terra::crs(dom))
  tenU <- bare(terra::aggregate(members))
  tileU <- terra::aggregate(tilesV)

  ## ---- checks -------------------------------------------------------------------------------------------
  cat("\n== CHECKS ==\n")
  ## 1. coverage: the area in an ecoregion, less the grassland ecoregions' untenured land, plus every tenure
  grass <- terra::intersect(ecoV[ecoV$REGION_NAM %in% exclude, ], dom)
  grassUntenured <- terra::erase(terra::aggregate(grass), tenU)
  inEco <- bare(terra::intersect(dom, terra::aggregate(ecoV)))
  target <- terra::aggregate(rbind(terra::erase(inEco, grassUntenured), tenU))
  cat(sprintf(
    "1. target not covered by any tile: %.4f km2 (target %.0f km2, tiles' union %.0f km2)\n",
    km2(terra::erase(target, tileU)),
    km2(target),
    km2(tileU)
  ))
  cat(sprintf(
    "   tile land outside the target: %.4f km2\n",
    km2(terra::erase(tileU, target))
  ))
  cat(sprintf(
    "   land of the area in no ecoregion: %.2f km2 (in no tile)\n",
    km2(terra::erase(dom, terra::aggregate(ecoV)))
  ))
  cat(sprintf(
    "   untenured land of the %d excluded grassland ecoregions: %.0f km2\n",
    length(exclude),
    km2(grassUntenured)
  ))

  ## 2. overlaps between tiles are only where tenures of different groups overlap
  pairs <- terra::intersect(tilesV[, "group"], tilesV[, "group"])
  names(pairs) <- c("a", "b")
  pairs <- pairs[pairs$a < pairs$b, ]
  pairs$km2 <- terra::expanse(pairs, unit = "km")
  pairs <- pairs[pairs$km2 > 0.01, ]
  mi <- terra::intersect(members[, "fma_name"], members[, "fma_name"])
  names(mi) <- c("m1", "m2")
  tenOverlap <- terra::aggregate(mi[mi$m1 < mi$m2, ])
  overlapOutside <- if (nrow(pairs)) {
    terra::erase(terra::aggregate(pairs), tenOverlap)
  } else {
    pairs
  }
  cat(sprintf(
    "2. tile overlaps: %d pair(s), %.2f km2 in all; outside tenure overlaps: %.4f km2\n",
    nrow(pairs),
    sum(pairs$km2),
    if (nrow(overlapOutside)) km2(overlapOutside) else 0
  ))
  if (nrow(pairs)) {
    print(
      as.data.frame(pairs)[order(-pairs$km2), c("a", "b", "km2")],
      row.names = FALSE,
      digits = 4
    )
  }

  ## 3. every partner tenure is whole in its tile: the builder stops otherwise (so it passed)
  cat(sprintf(
    "3. every partner tenure whole in its tile: the builder's check passed (%d tenures, %d in the crosswalk, %d dropped)\n",
    nrow(members),
    sum(!members$dropped),
    sum(members$dropped)
  ))

  ## 4. the current tenure sets: names kept, or changed (old -> new)
  sets <- split(cwJur$name_short, cwJur$group)
  tileMembers <- strsplit(tiles$members, ", ", fixed = TRUE)
  setTiles <- lapply(sets, function(s) {
    sort(tiles$group[vapply(tileMembers, function(m) any(s %in% m), logical(1))], method = "radix")
  })
  kept <- names(sets)[vapply(names(sets), function(g) identical(setTiles[[g]], g), logical(1))]
  changed <- setdiff(names(sets), kept)
  cat(sprintf(
    "4. current tenure sets in the jurisdictions: %d; names kept: %d, changed: %d\n",
    length(sets),
    length(kept),
    length(changed)
  ))
  cat("   kept:", if (length(kept)) paste(kept, collapse = ", ") else "none", "\n")
  for (g in changed) {
    cat(sprintf(
      "   %s -> %s%s\n",
      g,
      paste(setTiles[[g]], collapse = ", "),
      if (length(setTiles[[g]]) > 1L) " (split)" else ""
    ))
  }
  lost <- setdiff(unique(cwAll$group), names(sets))
  cat(
    "   current groups with no tenure set here (all tenures outside the jurisdictions): ",
    if (length(lost)) paste(lost, collapse = ", ") else "none",
    "\n",
    sep = ""
  )

  ## 5. groups over a limit
  lim <- formals(build_studyarea_partition)
  over <- tiles[tiles$group %in% attr(part, "over_limits"), ]
  cat(sprintf(
    "5. groups over max_km2 (%s) or max_hull_ratio (%s): %d\n",
    format(eval(lim$max_km2), big.mark = ","),
    eval(lim$max_hull_ratio),
    nrow(over)
  ))
  if (nrow(over)) {
    writeLines(sprintf(
      "   %s: %.0f km2, hull ratio %.2f",
      over$group,
      over$area_km2,
      over$hull_ratio
    ))
  }

  ## 6. the tenures the crosswalk dropped, kept whole
  cat(sprintf("6. dropped members (%d), kept whole:\n", nrow(dropped)))
  if (nrow(dropped)) {
    print(dropped, row.names = FALSE)
  }

  ## 7. the build log: splits, merges, groups left under small_km2 and why, rule breaks
  logPart <- function(pattern) grep(pattern, buildLog, value = TRUE)
  say <- function(x) if (length(x)) writeLines(paste0("   ", x))
  splits <- logPart("^(not )?split ")
  merges <- logPart("^merge ")
  alone <- logPart(" left alone: ")
  breaks <- logPart("^breaks the rules: ")
  cat(sprintf("7. splits (%d):\n", length(splits)))
  say(splits)
  cat(sprintf("   merges (%d):\n", length(merges)))
  say(merges)
  cat(sprintf(
    "   groups left under small_km2 (%s km2) (%d):\n",
    format(eval(lim$small_km2), big.mark = ","),
    length(alone)
  ))
  say(alone)
  cat(sprintf(
    "   %s breaking the rules (%d):\n",
    if (haveGroups) "groups of the table" else "proposed groups",
    length(breaks)
  ))
  say(breaks)
  if (haveGroups) {
    used <- read.csv(groupsFile, colClasses = "character")
    diff <- sum(used$group[match(proposal$unit_id, used$unit_id)] != proposal$group, na.rm = TRUE)
    cat(sprintf(
      "   the groups table differs from the proposal in %d of %d units\n",
      diff,
      nrow(proposal)
    ))
  }

  ## 8. untenured tiles named after a current tenured group
  clash <- tiles$group[!tiles$tenured & tiles$group %in% cwAll$group]
  cat(
    "8. untenured tiles named after a current tenured group: ",
    if (length(clash)) paste(clash, collapse = ", ") else "none",
    "\n",
    sep = ""
  )

  ## 9. the units
  cat(sprintf(
    "9. units: %d (%d tenures, %d pieces, %d split parts)\n",
    nrow(proposal),
    sum(proposal$unit_type == "tenure"),
    sum(proposal$unit_type == "piece"),
    sum(proposal$unit_type == "part")
  ))

  ## ---- the table ----------------------------------------------------------------------------------------
  tiles <- tiles[order(tiles$group, method = "radix"), ]
  tilesV <- terra::vect(tiles)
  n <- nrow(tiles)
  ## provinces a tile touches: those holding at least 2% of its land
  ov <- terra::intersect(tilesV[, "group"], provAll[, "Name"])
  ov$km2 <- terra::expanse(ov, unit = "km")
  provOf <- vapply(
    tiles$group,
    function(g) {
      x <- ov[ov$group == g, ]
      paste(sort(x$Name[x$km2 / sum(x$km2) >= 0.02], method = "radix"), collapse = "/")
    },
    character(1)
  )
  buf <- terra::buffer(tilesV, bufferM)
  e <- lapply(seq_len(n), function(i) as.vector(terra::ext(buf[i, ])))
  bboxM <- vapply(
    e,
    function(x) {
      ceiling((x[["xmax"]] - x[["xmin"]]) / cellM) *
        ceiling((x[["ymax"]] - x[["ymin"]]) / cellM) /
        1e6
    },
    numeric(1)
  )
  tenureOf <- function(g) {
    d <- dropped$fma_name[dropped$tile == g]
    s <- strsplit(tiles$members[tiles$group == g], ", ", fixed = TRUE)[[1]]
    mem <- members[members$fma_name %in% c(cwJur$fma_name[cwJur$name_short %in% s], d), ]
    if (nrow(mem)) km2(terra::aggregate(mem)) else 0
  }
  was <- vapply(
    tiles$members,
    function(m) {
      s <- strsplit(m, ", ", fixed = TRUE)[[1]]
      paste(sort(unique(cwAll$group[cwAll$name_short %in% s]), method = "radix"), collapse = ", ")
    },
    character(1),
    USE.NAMES = FALSE
  )
  tab <- data.frame(
    id = seq_len(n),
    group = tiles$group,
    eco_unit = tiles$eco_unit,
    ecoprovince = tiles$ecoprovince,
    ecoregions = tiles$ecoregions,
    tenured = tiles$tenured,
    province = provOf,
    provinces = tiles$provinces,
    units = tiles$units,
    hull_ratio = round(tiles$hull_ratio, 2),
    area_km2 = round(tiles$area_km2),
    tenure_km2 = round(vapply(tiles$group, tenureOf, numeric(1))),
    sim_km2 = round(terra::expanse(buf, unit = "km")),
    bbox_mcells = round(bboxM, 2),
    mainsim_gb_per_rep = round(gbFit[["intercept"]] + gbFit[["slope"]] * bboxM, 1),
    members = tiles$members,
    was = was,
    stringsAsFactors = FALSE
  )
  write.csv(tab, file.path(outDir, "studyAreaPartition.csv"), row.names = FALSE)
  write.csv(dropped, file.path(outDir, "studyAreaPartition_droppedTenures.csv"), row.names = FALSE)

  cat(sprintf(
    "10. largest sim_km2: %.0f km2 (%s); largest bbox_mcells: %.2f (%s), about %.1f GB per replicate\n",
    max(tab$sim_km2),
    tab$group[which.max(tab$sim_km2)],
    max(tab$bbox_mcells),
    tab$group[which.max(tab$bbox_mcells)],
    max(tab$mainsim_gb_per_rep)
  ))
  cat(sprintf(
    "11. groups: %d (%d tenured, %d untenured); largest %.0f km2 (%s); build or cache read %.1f min\n",
    n,
    sum(tab$tenured),
    sum(!tab$tenured),
    max(tab$area_km2),
    tab$group[which.max(tab$area_km2)],
    buildMin
  ))
  cat("\n== TABLE ==\n")
  cat(
    "province: provinces holding at least 2% of the group's land; provinces: those of its units\n"
  )
  print(
    tab[, c(
      "id",
      "group",
      "tenured",
      "province",
      "units",
      "area_km2",
      "tenure_km2",
      "hull_ratio",
      "sim_km2",
      "bbox_mcells",
      "mainsim_gb_per_rep"
    )],
    row.names = FALSE
  )
  cat("\n== ECOREGIONS AND FORMER GROUPS ==\n")
  writeLines(sprintf(
    "%2d %s: %s%s",
    tab$id,
    tab$group,
    tab$ecoregions,
    ifelse(nzchar(tab$was), paste0("  [was ", tab$was, "]"), "")
  ))

  ## ---- the geopackage -----------------------------------------------------------------------------------
  gpkg <- file.path(outDir, "studyAreaPartition.gpkg")
  tilesOut <- sf::st_as_sf(tilesV)
  tilesOut$id <- tab$id
  membersOut <- sf::st_as_sf(members[, c("fma_name", "set", "dropped")])
  membersOut$tile <- ifelse(
    membersOut$dropped,
    dropped$tile[match(membersOut$fma_name, dropped$fma_name)],
    tiles$group[vapply(
      cwJur$name_short[match(membersOut$fma_name, cwJur$fma_name)],
      function(s) which(vapply(tileMembers, function(m) s %in% m, logical(1)))[1],
      integer(1)
    )]
  )
  ## each group's land in each ecoregion, for the dotted lines inside groups
  ecoIn <- terra::intersect(tilesV[, "group"], ecoV[, "REGION_NAM"])
  ecoIn$km2 <- terra::expanse(ecoIn, unit = "km")
  ecoIn <- ecoIn[ecoIn$km2 >= 0.01, ]
  ## land of the LTHFC area in the provinces and territories that get no group (ON, NU, YT): cut by
  ## their polygons, not erased by the groups' area, which also left a strip along the US border;
  ## pieces under 1 km2 are linework differences
  bufferJur <- sort(setdiff(provAll$Name, jurisdictions), method = "radix")
  bufferOnly <- terra::disagg(terra::intersect(
    repaired(areaFull),
    terra::aggregate(provAll[provAll$Name %in% bufferJur, ])
  ))
  bufferOnly <- bufferOnly[terra::expanse(bufferOnly, unit = "km") >= 1, ]
  write <- function(x, layer, first = FALSE) {
    if (!nrow(x)) {
      return(invisible())
    }
    sf::st_write(sf::st_as_sf(x), gpkg, layer = layer, delete_dsn = first, quiet = TRUE)
  }
  write(tilesOut, "tiles", first = TRUE)
  write(membersOut, "members")
  write(ecoIn, "group_ecoregions")
  write(terra::aggregate(dom), "area")
  write(terra::aggregate(bufferOnly), "buffer_only")
  write(grassUntenured, "grassland")
})

## ---- the maps -----------------------------------------------------------------------------------------
simp <- function(x, tol = 1000) sf::st_as_sf(terra::simplifyGeom(x, tol))
gs <- simp(tilesV)
gs$id <- tab$id
es <- simp(ecoIn)
ts <- simp(members[, "fma_name"])
bo <- simp(terra::aggregate(bufferOnly), 2000)
gr <- simp(grassUntenured, 2000)
ps <- simp(provAll[, "Name"], 2000)
## colours: groups sharing a border never share one; where possible, neither do groups within
## 100 km of any piece of a group, so a group's separate pieces stand out from what surrounds them.
## The labels carry each group's identity (numbers on every piece of 500 km2 or more).
others <- function(x) lapply(seq_along(x), function(i) setdiff(x[[i]], i))
touch <- others(sf::st_is_within_distance(gs, dist = 2000))
near <- others(sf::st_is_within_distance(gs, dist = 100000))
PAL <- c(
  "#2a78d6",
  "#eb6834",
  "#1baf7a",
  "#4a3aa7",
  "#d4a514",
  "#c2185b",
  "#26c6da",
  "#a0522d",
  "#e07bd0"
)
col <- rep(NA_integer_, nrow(gs))
for (i in order(lengths(touch), lengths(near), decreasing = TRUE)) {
  cnt <- tabulate(col[!is.na(col)], nbins = length(PAL))
  free <- setdiff(seq_along(PAL), stats::na.omit(col[touch[[i]]]))
  apart <- setdiff(free, stats::na.omit(col[near[[i]]]))
  pool <- if (length(apart)) apart else free
  col[i] <- pool[which.min(cnt[pool])]
}
stopifnot(!anyNA(col))
gs$fill <- PAL[col]
## ecoregions by their initials (capitalised words), with a key; those holding at least 5% of a
## group's land are named on its label
ecoNames <- sort(unique(ecoIn$REGION_NAM), method = "radix")
initials <- vapply(
  strsplit(ecoNames, "[ -]+"),
  function(w) paste(substr(w[grepl("^[A-Z]", w)], 1, 1), collapse = ""),
  character(1)
)
initials <- make.unique(initials, sep = "")
names(initials) <- ecoNames
ecoShort <- vapply(
  tab$group,
  function(g) {
    x <- as.data.frame(ecoIn[ecoIn$group == g, ])
    a <- tapply(x$km2, x$REGION_NAM, sum)
    a <- sort(a[a / sum(a) >= 0.05], decreasing = TRUE)
    paste(initials[names(a)], collapse = "+")
  },
  character(1)
)
## the full label (number, name, ecoregions) on each group's largest piece; the number alone on
## each of its other pieces of 500 km2 or more
sf::st_agr(gs) <- "constant"
pieces <- sf::st_cast(sf::st_cast(gs[, c("group", "id")], "MULTIPOLYGON"), "POLYGON")
pieces$km2 <- as.numeric(sf::st_area(pieces)) / 1e6
pieces <- pieces[order(pieces$id, -pieces$km2), ]
largest <- !duplicated(pieces$id)
pieces <- pieces[largest | pieces$km2 >= 500, ]
lab <- cbind(
  sf::st_drop_geometry(pieces),
  sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(pieces)))
)
lab$full <- !duplicated(lab$id)
lab$label <- ifelse(
  lab$full,
  paste0(lab$id, " ", lab$group, "\n", ecoShort[match(lab$id, tab$id)]),
  as.character(lab$id)
)
## the key to the initials on the labels shown, wrapped to the figure's width (in characters)
ecoKey <- function(labs, width) {
  shown <- unique(unlist(strsplit(sub("^[^\n]*\n", "", labs$label), "+", fixed = TRUE)))
  k <- initials[initials %in% shown]
  wrapText(paste0("Ecoregions: ", paste(k, names(k), sep = " ", collapse = "; "), "."), width)
}
wrapText <- function(x, width) paste(strwrap(x, width = width), collapse = "\n")
keyOutline <- stats::setNames(
  c("black", "grey20", "grey15", "firebrick"),
  c(
    "Study-area group",
    "Ecoregion boundary inside a group",
    "Tenure (kept whole in its group)",
    paste0("LandWeb area in ", paste(bufferJur, collapse = ", "), ": buffer only, no group")
  )
)
keyLine <- c("solid", "dotted", "solid", "42")
names(keyLine) <- names(keyOutline)
keyWidth <- c(0.6, 0.3, 0.15, 0.5)
names(keyWidth) <- names(keyOutline)
nm <- names(keyOutline)
drawMap <- function(xlim, ylim, labs, title, labelSize, width) {
  ggplot() +
    geom_sf(data = ps, fill = "grey96", colour = "grey80", linewidth = 0.3) +
    geom_sf(data = gr, aes(fill = "Excluded grassland ecoregions (not simulated)"), colour = NA) +
    geom_sf(data = gs, aes(fill = I(fill)), alpha = 0.55, colour = NA) +
    geom_sf(data = es, aes(colour = nm[2], linetype = nm[2], linewidth = nm[2]), fill = NA) +
    geom_sf(data = ts, aes(colour = nm[3], linetype = nm[3], linewidth = nm[3]), fill = NA) +
    geom_sf(data = gs, aes(colour = nm[1], linetype = nm[1], linewidth = nm[1]), fill = NA) +
    geom_sf(data = bo, aes(colour = nm[4], linetype = nm[4], linewidth = nm[4]), fill = NA) +
    ggrepel::geom_label_repel(
      data = labs,
      aes(X, Y, label = label, size = ifelse(full, labelSize, labelSize * 0.85)),
      lineheight = 0.85,
      fontface = "bold",
      label.padding = unit(0.1, "lines"),
      label.size = 0.15,
      fill = "white",
      alpha = 0.9,
      box.padding = 0.2,
      point.padding = 0,
      force = 2,
      max.overlaps = Inf,
      min.segment.length = 0.2,
      segment.size = 0.25,
      seed = 1
    ) +
    scale_fill_manual(
      values = c("Excluded grassland ecoregions (not simulated)" = "grey75"),
      name = NULL
    ) +
    scale_colour_manual(values = keyOutline, name = NULL) +
    scale_linetype_manual(values = keyLine, name = NULL) +
    scale_linewidth_manual(values = keyWidth, name = NULL) +
    scale_size_identity() +
    guides(
      colour = guide_legend(order = 1, override.aes = list(fill = NA)),
      linetype = guide_legend(order = 1),
      linewidth = guide_legend(order = 1),
      fill = guide_legend(order = 2)
    ) +
    coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(
      title = title,
      subtitle = paste0(
        "Numbers on separate pieces show which group they belong to.\n",
        wrapText(
          paste(
            "Each bold outline is one group; dotted lines are the ecoregions inside it.",
            "Colours only tell neighbours apart; numbers key to the table, letters to the",
            "ecoregions below (those holding at least 5% of the group's land)."
          ),
          width * 0.75
        )
      ),
      caption = ecoKey(labs, width),
      x = NULL,
      y = NULL
    ) +
    theme_bw(base_size = 9) +
    theme(
      panel.grid = element_blank(),
      legend.position = "bottom",
      legend.direction = "vertical",
      plot.caption = element_text(hjust = 0, size = 6.5),
      plot.title.position = "plot",
      plot.caption.position = "plot"
    )
}
bb <- sf::st_bbox(gs)
p <- drawMap(
  unname(bb[c("xmin", "xmax")]) + c(-5e4, 5e4),
  unname(bb[c("ymin", "ymax")]) + c(-5e4, 5e4),
  lab,
  sprintf(
    "LandWeb v3 study-area groups covering the LandWeb area in AB, BC, SK, MB and NT (%d groups)",
    n
  ),
  2.1,
  200
)
ggsave(file.path(outDir, "studyAreaPartition.png"), p, width = 11, height = 11.5, dpi = 200)

## zoom: northwestern NWT and the Yukon border (141-116 W, 60-69 N)
win <- sf::st_transform(
  sf::st_as_sfc(sf::st_bbox(c(xmin = -141, ymin = 60, xmax = -116, ymax = 69), crs = 4326)),
  crs
)
wb <- sf::st_bbox(sf::st_intersection(sf::st_union(gs), win))
inWin <- lab$X >= wb[["xmin"]] &
  lab$X <= wb[["xmax"]] &
  lab$Y >= wb[["ymin"]] &
  lab$Y <= wb[["ymax"]]
pz <- drawMap(
  unname(wb[c("xmin", "xmax")]) + c(-3e4, 3e4),
  unname(wb[c("ymin", "ymax")]) + c(-3e4, 3e4),
  lab[inWin, ],
  "LandWeb v3 study-area groups: northwestern Northwest Territories and the Yukon border",
  3,
  155
)
ggsave(file.path(outDir, "studyAreaPartition_NWT.png"), pz, width = 10, height = 10, dpi = 200)
cat("PARTITION REFERENCE OK\n")
