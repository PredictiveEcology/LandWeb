## Build the study-area PARTITION of the LandWeb area and its review artifacts:
##   outputs/_reference/studyAreaPartition.gpkg  -- tiles / members / area / buffer_only / grassland
##   outputs/_reference/studyAreaPartition.csv   -- one row per tile (id, sizes, members, was)
##   outputs/_reference/studyAreaPartition_droppedTenures.csv -- tenures the crosswalk dropped
##   outputs/_reference/studyAreaPartition.png   -- STANDALONE map (title + legend; shareable)
##   outputs/_reference/studyAreaPartition_checks.txt -- the checks and the build's messages
##
## Study-area-INDEPENDENT, so it lives at the outputs/ root under `_reference/` (see CLAUDE.md).
## The partition itself is cached by `LandWebUtils::studyAreaPartition()` under INPUT_PATH; a cache
## hit skips the build, so the build's messages (merges, small parts kept alone) are not repeated.
##
## RUN ON A COMPUTE NODE (it reads national layers):  Rscript scripts/make_partition_reference.R
## Settings, all optional environment variables:
##   LWU_PATH    LandWebUtils source to load      (default "packages/LandWebUtils")
##   INPUT_PATH  where the layers are downloaded  (default "inputs")
##   OUT_DIR     where the artifacts are written  (default "outputs/_reference")
suppressMessages({
  library(sf)
  library(ggplot2)
})
lwu <- Sys.getenv("LWU_PATH", "packages/LandWebUtils")
inputPath <- Sys.getenv("INPUT_PATH", "inputs")
outDir <- Sys.getenv("OUT_DIR", "outputs/_reference")
dir.create(outDir, recursive = TRUE, showWarnings = FALSE)
suppressMessages(pkgload::load_all(lwu, quiet = TRUE))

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

sink(file.path(outDir, "studyAreaPartition_checks.txt"), split = TRUE)
cat("Study-area partition of the LandWeb area, built", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

## ---- the partition --------------------------------------------------------------------------------
msgs <- character()
t0 <- Sys.time()
part <- withCallingHandlers(
  studyAreaPartition(inputPath, crs, jurisdictions = jurisdictions),
  message = function(m) {
    msgs <<- c(msgs, trimws(conditionMessage(m)))
    invokeRestart("muffleMessage")
  }
)
buildMin <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
tiles <- part$tiles
cwJur <- part$crosswalk
dropped <- attr(part, "dropped_members")
cat(sprintf("build or cache read: %.1f min (%d messages)\n", buildMin, length(msgs)))

## ---- the inputs, again, for the checks and the map --------------------------------------------------
inp <- LandWebUtils:::.partitionInputs(inputPath, crs, jurisdictions)
cwAll <- studyAreaCrosswalk(inputPath, crs)
exclude <- eval(formals(build_studyarea_partition)$exclude)
areaFull <- landweb_area(polygonClean(landweb_lthfc(inputPath, crs), type = "LandWeb"))
provAll <- LandWebUtils:::.prepJurisdictions(areaFull, inputPath, crs)

dom <- LandWebUtils:::.asRepairedVect(inp$area, crs)
tilesV <- terra::vect(tiles)
ecoV <- LandWebUtils:::.asRepairedVect(inp$eco, crs)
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
  print(as.data.frame(pairs)[order(-pairs$km2), c("a", "b", "km2")], row.names = FALSE, digits = 4)
}

## 3. every partner tenure is whole in its tile: the builder stops otherwise (so it passed)
cat(sprintf(
  "3. every partner tenure whole in its tile: the builder's check passed (%d tenures, %d in the crosswalk, %d dropped)\n",
  nrow(members),
  sum(!members$dropped),
  sum(members$dropped)
))

## 4. each current non-Ontario tenure set in exactly one tile, under its current name
sets <- split(cwJur$name_short, cwJur$group)
badSets <- character()
for (g in names(sets)) {
  i <- which(tiles$group == g)
  want <- paste(sort(sets[[g]], method = "radix"), collapse = ", ")
  ok <- length(i) == 1L && tiles$tenured[i] && identical(tiles$members[i], want)
  if (ok) {
    mem <- members[members$set %in% g, ]
    ok <- km2(terra::erase(terra::aggregate(mem), tilesV[i, ])) <= 0.01
  }
  if (!ok) badSets <- c(badSets, g)
}
cat(sprintf(
  "4. current tenure sets in the jurisdictions: %d; each in exactly one tile with its name: %s\n",
  length(sets),
  if (length(badSets)) paste("NO:", paste(badSets, collapse = ", ")) else "yes"
))
lost <- setdiff(unique(cwAll$group), names(sets))
cat(
  "   current groups with no tenure set here (all tenures outside the jurisdictions): ",
  if (length(lost)) paste(lost, collapse = ", ") else "none",
  "\n",
  sep = ""
)

## 5. tiles over the cap
cat(
  "5. over_cap (expected none): ",
  if (length(attr(part, "over_cap"))) paste(attr(part, "over_cap"), collapse = ", ") else "none",
  "\n",
  sep = ""
)

## 6. the tenures the crosswalk dropped, kept whole
cat(sprintf("6. dropped members (%d), kept whole:\n", nrow(dropped)))
if (nrow(dropped)) {
  print(dropped, row.names = FALSE)
}

## 7. small parts left alone
kept <- grep("kept: no neighbour", msgs, value = TRUE)
cat(sprintf("7. small parts kept alone (no neighbour in their ecoprovince): %d\n", length(kept)))
writeLines(paste0("   ", kept))
merged <- grep("->", msgs, value = TRUE)
merged <- merged[!grepl("kept", merged) & !grepl("^tenure", merged)]
cat(sprintf("   merges: %d\n", length(merged)))
writeLines(paste0("   ", merged))

## 8. untenured tiles named after a current tenured group
clash <- tiles$group[!tiles$tenured & tiles$group %in% cwAll$group]
cat(
  "8. untenured tiles named after a current tenured group: ",
  if (length(clash)) paste(clash, collapse = ", ") else "none",
  "\n",
  sep = ""
)

## 9. the largest untenured unit and the grid cut (the builder's message)
cat(
  "9. ",
  paste(grep("largest untenured unit", msgs, value = TRUE), collapse = "; "),
  "\n",
  sep = ""
)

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
  mem <- members[members$set %in% g | members$fma_name %in% d, ]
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
  "11. tiles: %d (%d tenured, %d untenured); largest tile %.0f km2 (%s); build or cache read %.1f min\n",
  n,
  sum(tab$tenured),
  sum(!tab$tenured),
  max(tab$area_km2),
  tab$group[which.max(tab$area_km2)],
  buildMin
))
cat("\n== TABLE ==\n")
print(
  tab[, c(
    "id",
    "group",
    "tenured",
    "province",
    "area_km2",
    "tenure_km2",
    "sim_km2",
    "bbox_mcells",
    "mainsim_gb_per_rep"
  )],
  row.names = FALSE
)

## ---- the geopackage -----------------------------------------------------------------------------------
gpkg <- file.path(outDir, "studyAreaPartition.gpkg")
tilesOut <- sf::st_as_sf(tilesV)
tilesOut$id <- tab$id
membersOut <- sf::st_as_sf(members[, c("fma_name", "set", "dropped")])
membersOut$tile <- ifelse(
  membersOut$dropped,
  dropped$tile[match(membersOut$fma_name, dropped$fma_name)],
  membersOut$set
)
## land of the LTHFC area outside the jurisdictions; pieces under 1 km2 are linework differences
bufferOnly <- terra::disagg(terra::erase(LandWebUtils:::.asRepairedVect(areaFull, crs), dom))
bufferOnly <- bufferOnly[terra::expanse(bufferOnly, unit = "km") >= 1, ]
write <- function(x, layer, first = FALSE) {
  if (!nrow(x)) {
    return(invisible())
  }
  sf::st_write(sf::st_as_sf(x), gpkg, layer = layer, delete_dsn = first, quiet = TRUE)
}
write(tilesOut, "tiles", first = TRUE)
write(membersOut, "members")
write(terra::aggregate(dom), "area")
write(terra::aggregate(bufferOnly), "buffer_only")
write(grassUntenured, "grassland")
sink()

## ---- the map ------------------------------------------------------------------------------------------
simp <- function(x, tol = 1000) sf::st_as_sf(terra::simplifyGeom(x, tol))
gs <- simp(tilesV)
gs$id <- tab$id
ts <- simp(members[, "fma_name"])
bo <- simp(terra::aggregate(bufferOnly), 2000)
gr <- simp(grassUntenured, 2000)
ps <- simp(provAll[, "Name"], 2000)
adj <- sf::st_is_within_distance(gs, dist = 2000)
adj <- lapply(seq_along(adj), function(i) setdiff(adj[[i]], i))
PAL <- c("#2a78d6", "#eb6834", "#1baf7a", "#4a3aa7", "#d4a514", "#c2185b")
col <- rep(NA_integer_, nrow(gs))
for (i in order(lengths(adj), decreasing = TRUE)) {
  cnt <- tabulate(col[!is.na(col)], nbins = length(PAL))
  free <- setdiff(seq_along(PAL), stats::na.omit(col[adj[[i]]]))
  col[i] <- free[which.min(cnt[free])]
}
stopifnot(!anyNA(col))
gs$fill <- PAL[col]
lab <- cbind(
  sf::st_drop_geometry(gs),
  sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(gs)))
)
lab$label <- paste(tab$id, tab$group)
bb <- sf::st_bbox(gs)
keyOutline <- c(
  "Study-area group (tile)" = "black",
  "Tenure (kept whole in its tile)" = "grey15",
  "LandWeb area in ON, NU, YT: buffer only, no tile" = "firebrick"
)
keyLine <- c("solid", "solid", "42")
names(keyLine) <- names(keyOutline)
keyWidth <- c(0.5, 0.15, 0.5)
names(keyWidth) <- names(keyOutline)
nm <- names(keyOutline)
p <- ggplot() +
  geom_sf(data = ps, fill = "grey96", colour = "grey80", linewidth = 0.3) +
  geom_sf(data = gr, aes(fill = "Excluded grassland ecoregions (not simulated)"), colour = NA) +
  geom_sf(data = gs, aes(fill = I(fill)), alpha = 0.45, colour = NA) +
  geom_sf(data = ts, aes(colour = nm[2], linetype = nm[2], linewidth = nm[2]), fill = NA) +
  geom_sf(data = gs, aes(colour = nm[1], linetype = nm[1], linewidth = nm[1]), fill = NA) +
  geom_sf(data = bo, aes(colour = nm[3], linetype = nm[3], linewidth = nm[3]), fill = NA) +
  ggrepel::geom_label_repel(
    data = lab,
    aes(X, Y, label = label),
    size = 2.2,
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
  guides(
    colour = guide_legend(order = 1, override.aes = list(fill = NA)),
    linetype = guide_legend(order = 1),
    linewidth = guide_legend(order = 1),
    fill = guide_legend(order = 2)
  ) +
  coord_sf(
    xlim = unname(bb[c("xmin", "xmax")]) + c(-5e4, 5e4),
    ylim = unname(bb[c("ymin", "ymax")]) + c(-5e4, 5e4),
    expand = FALSE
  ) +
  labs(
    title = sprintf(
      "LandWeb v3 study-area groups covering the LandWeb area in AB, BC, SK, MB and NT (%d groups)",
      n
    ),
    subtitle = paste0(
      "Each bold outline is one group: an ecoregion's land plus the tenures assigned to it. ",
      "Colours only tell neighbours apart; numbers key to the table."
    ),
    x = NULL,
    y = NULL
  ) +
  theme_bw(base_size = 9) +
  theme(panel.grid = element_blank(), legend.position = "bottom", legend.direction = "vertical")
ggsave(file.path(outDir, "studyAreaPartition.png"), p, width = 11, height = 10.5, dpi = 200)
cat("PARTITION REFERENCE OK\n")
