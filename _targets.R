# _targets.R -- LandWeb pipeline (per-study-area STATIC branching; N replicates via map(rep_index)).
#
# Proves the outputs-manifest pattern: each stage
# runs simInitAndSpades in-process, declares what to save via outputs_spec()
# (simInit `outputs`), and emits (a) a primary target holding the manifest of
# files the run saved -- discovered dynamically from outputs(sim), so per-stage
# saves, module registerOutputs() dumps, and Plots() figures are all captured --
# plus any small in-memory `plain` objects, and (b) a companion `<name>_files`
# `format = "file"` target that hashes every saved file. Downstream stages reload
# the files via sim_inputs() (simInit `inputs`) and read plain objects as
# `<name>$obj`. No simList crosses a target boundary.
#
# Module params are ported from the v2 scripts 00-main.R / 03-main-sim.R and
# box/landweb.R, removed in #157 (last present at 9f2a56f3). The
# mainSim module set is the v3 5-module set; the NRV_summary consolidation has
# retired timeSinceFire, LandWeb_output, AND LandWeb_summary (all three submodules
# removed). burnSummaries owns rstTimeSinceFire; NRV_summary owns the per-year veg
# dumps, the Leading + LargePatches analyses (via nrvtools), and the stand-age
# animation -- fully superseding LandWeb_summary.
#
# STUDY-AREA BRANCHING (static): study areas are a known, finite set at definition
# time, so the study-area-specific stages are branched STATICALLY -- we loop over
# the study-area groups (sa_all) and emit a per-area copy of each stage with an "_<sa>"-suffixed
# target name writing under outputs/<sa>/. This is preferred over dynamic
# `pattern = map(study_areas)` because (1) it keeps the nested rep-branch clean --
# each mainSim_<sa> maps over rep_index on its own, with NO study_area x rep
# cross-product and NO group-by reduction for the summaries; (2) per-branch output
# dirs are baked at definition time (trivial isolation); (3) branches carry stable,
# inspectable names (tar_read(dataPrep_Edson)); and (4) multiple areas coexist in
# the _targets store. The single shared `factorial` target is study-area-INDEPENDENT
# (the `_factorial_` sentinel) and is defined ONCE outside the loop -- adding a study
# area never rebuilds it. See suffix_refs() below for the cross-stage ref rewrite.

source("_local.R") # per-user/host knobs, BEFORE tar_source()

library(targets)
library(SpaDES.targets)

## Terra per-process memory cap -- applied ONLY to the concurrent stage (mainSim). With N
## crew workers sharing a node, terra's default per-process memfrac (0.6 of RAM, no
## cross-worker coordination) lets concurrent workers collectively OOM the node -- this
## SIGKILLed concurrent mainSim reps in LandMine fire-spread. Only mainSim runs its stages
## concurrently (5 reps/node via map(rep_index)); preamble/speciesData/factorial/dataPrep run
## sequentially or singly (<=2 concurrent), so they don't need the cap. Crucially, mem_workers
## is a RUNTIME resource knob but tar_simspades() bakes it into the target's command hash, so
## a global option would tie the expensive cached factorial (~2.2h) to local_workers and
## needlessly rebuild it whenever the worker count changes. So the cap is passed explicitly to
## the mainSim tar_simspades() call below (mem_workers = local$local_workers) and NOT set as a
## global option -- the cached stages stay immune to worker-count changes.

## Gated "extended analyses" (SCANFI study-area vegetation summary + report).
## These define functions only; R/ also holds standalone scripts, so source the
## specific files rather than tar_source()-ing the whole dir.
source("R/scanfi_veg_summary.R")
source("R/knn_veg_summary.R")
source("R/lthfc_summary.R")
source("R/module_changelog.R")
source("R/publish_pdf.R")
source("R/targets_extended_analyses.R")
source("R/growth_uncertainty.R")
source("R/fire_records.R")
## Report 05, the per-study-area report: its data, render and targets (R/targets_reports.R)
source("R/fma_boundary_change.R")
source("R/report_data.R")
source("R/render_report.R")
source("R/targets_reports.R")
## Report 04, v2 vs v3 output differences (gated with the domain-wide reports below)
source("R/report04_data.R")
source("R/province_pool.R")
source("R/targets_report04.R")
## Uploads to the "LandWeb Results" shared drive, gated by landweb.upload (R/targets_upload.R)
source("R/drive_sync.R")
source("R/upload_bundle.R")
source("R/targets_upload.R")
## The definition-time check of the LandWeb_preamble module
source("R/preamble_module.R")
## The study-area groups, read from config/studyAreaGroups.csv
source("R/study_area_groups.R")

## Optional multi-node SSH cluster (CONTROL NODE ONLY). When _hosts.R defines crew.ssh.nodes,
## heavy module execution (preamble/speciesData/dataPrep/mainSim) is dispatched to the compute
## nodes via crew.ssh; otherwise a local crew pool is used. _hosts.R is gitignored and lives
## only on the control node -- it holds the real hostnames + per-node worker caps, never committed.
if (file.exists("_hosts.R")) {
  source("_hosts.R")
}

primary_controller <- if (length(getOption("crew.ssh.nodes"))) {
  crew.ssh::crew_controller_ssh(
    name = "primary",
    nodes = getOption("crew.ssh.nodes"),
    projdir = getOption("crew.ssh.projdir"),
    ## reverse SSH tunnel by default: dispatcher binds 127.0.0.1, no inbound port
    tunnel = getOption("crew.ssh.tunnel", TRUE),
    ## NULL -> this session's Rscript path (homogeneous installs); override via crew.ssh.rscript
    rscript = getOption("crew.ssh.rscript"),
    seconds_idle = Inf,
    ## per-task and CONSECUTIVE (crew clears a task's count as soon as it returns a
    ## non-crash outcome), so this is "how many times may one rep restart". See the
    ## note on the local controller below for why it is no longer 25.
    crashes_max = 2L,
    ## tasks a worker runs before a new one replaces it: unlimited unless _hosts.R sets it
    tasks_max = getOption("crew.ssh.tasks_max", Inf),
    ## a worker that dies takes its rep's progress with it, so keep its output:
    ## the ssh client's streams carry both the remote R's messages and ssh's own
    ## ("Timeout, server ... not responding"), which is the only evidence of why
    ## a mass worker loss happened. Matches the local fallback's log directory.
    log_directory = file.path("logs", "crew")
  )
} else {
  ## local fallback -- a pool sized by local$local_workers on whatever machine runs tar_make (e.g.
  ## running directly on a compute node with no _hosts.R present); set it >= n_reps so all mainSim
  ## branches run in one wave. Still capped by availableCores. seconds_idle = Inf keeps workers for
  ## the whole run.
  ##
  ## crashes_max MUST be set here to match the crew.ssh controller above. It counts CONSECUTIVE
  ## crashes PER TASK -- crew clears a task's count as soon as that task returns a non-crash
  ## outcome -- so it means "how many times may one rep restart from year 0", not a budget for
  ## the run as a whole. It was 25 to ride out worker deaths that looked random and unattributable;
  ## they turned out to be crew.ssh tearing a tunnel down after 90 s of silence, whereupon mirai's
  ## autoexit killed the worker (fixed in crew.ssh 0.0.6). With the cause gone the tolerance is
  ## not needed, and its cost is real: a rep is ~14 h, so every retry discards that much, and 25
  ## would let a single rep churn for weeks before the pipeline admitted failure. 2 absorbs a
  ## genuine transient -- a reboot, an OOM kill -- while surfacing a systematic fault in about a
  ## day rather than a fortnight.
  crew::crew_controller_local(
    name = "primary",
    workers = min(parallelly::availableCores(omit = 1), local$local_workers),
    seconds_idle = Inf,
    crashes_max = 2L,
    options_local = crew::crew_options_local(log_directory = file.path("logs", "crew"))
  )
}

## Workers load their upstream values from the shared store. Left at "auto", targets loads them in
## the controller for a target that branches over a stem and sends a copy with every branch. For
## mainSim_<sa> (over rep_index) that is dataPrep's cohortData, 40-130 MB per task, and a burst of
## 38 queued tasks took the controller to its 4 GB cap; for the growth refits (over growth_resample)
## the plot data and BEC zones sent to ~30 concurrent refits filled 32 GB.
tar_option_set(
  packages = "SpaDES.targets", # for unqualified sim_inputs()/outputs_spec() in target commands
  format = "rds",
  retrieval = "worker",
  controller = primary_controller,
  workspace_on_error = TRUE ## save a workspace on error (tar_traceback()/tar_workspace()) while the pipeline is under active development
)

## Re-run a stage when its CODE changes, not only its params. Without this, a tar_simspades()
## command names its modules only as strings, so module edits never invalidate a stage:
## tar_make() reported preamble_WesternAlbertaUpland up to date across LandWeb_preamble
## 1.0.2 -> 1.0.7, including a switch of the current-condition age source. With it, each stage's
## command carries its modules' git commits (+ any uncommitted diff) and the commit of every
## GitHub-installed package in their reqdPkgs (SpaDES.targets::stage_fingerprint()).
##
## Consequences worth knowing:
##  - Every stage, factorial included, rebuilt once when this was turned on (2026-09-16).
##  - factorial (~2 h) rebuilds whenever Biomass_speciesFactorial, the Biomass_core it runs
##    (fingerprint_modules), or a package either lists changes.
##  - The fingerprint reads the packages INSTALLED in the session that sources this file. The shared
##    `_targets` store is only consistent if every host that runs tar_make()/tar_outdated() has a
##    library matching renv.lock -- a drifted controller library reports everything as outdated.
## Must be set before any tar_simspades() call below.
options(
  SpaDES.targets.fingerprint = TRUE,
  SpaDES.targets.fingerprint_packages = "remote"
)

res <- local$res

## The study-area groups: every group in config/studyAreaGroups.csv, or the subset local$study_areas
## names. sa_tenured keeps the groups that hold tenure units.
sa_groups <- read_study_area_groups()
sa_all <- select_study_areas(sa_groups, local$study_areas)
sa_tenured <- sa_all[sa_all %in% sa_groups$group[sa_groups$tenured]]

## Stop now if the preamble module is older than the one these groups need (R/preamble_module.R):
## an old module ignores the tile it is passed and runs to the end without an error.
check_preamble_module("modules/LandWeb_preamble")

## ---- per-study-area static-branching helper -----------------------------------
## Cross-stage references inside the quoted objects/inputs/outputs blocks name their
## upstream targets by BARE symbol (e.g. `preamble`, `dataPrep_files`). suffix_refs()
## rewrites those symbols to their per-area names via substitute(). SHARED targets
## (`factorial`, `rep_index`) and string literals are NOT in `sa_syms`, so they are
## left untouched and remain shared across areas. NB: tar_simspades names each stage's
## file-manifest companion `<stage>_<sa>_files` (the "_<sa>" goes BEFORE "_files"), so a
## `<stage>_files` symbol must map to `<stage>_<sa>_files`, NOT `<stage>_files_<sa>` --
## otherwise the file-dependency edge is silently dropped and Phase-2 summaries could
## run before Phase-1 finishes.
## Installed identity (Version@RemoteSha) of co-developed packages that a PLAIN target calls.
## targets hashes a command but not the package code it runs, and the stage fingerprint covers
## only tar_simspades() stages, so installing LandWebUtils 1.0.3.9039 left reportingPolygons "up to
## date" and the 2026-09-25 rebuild summarised the old, unmerged slivers. Baking this into the
## command reads the INSTALLED library, as the stage fingerprint does.
pkg_fingerprint <- function(pkgs) {
  vapply(pkgs, function(p) {
    d <- utils::packageDescription(p)
    paste0(d$Version, "@", if (is.null(d$RemoteSha)) "" else d$RemoteSha)
  }, character(1))
}

sa_syms <- c(
  "preamble", "preamble_files", "speciesData", "speciesData_files",
  "dataPrep", "dataPrep_files", "mainSim_files", "minRelB", "reportingPolygons", "sppList",
  "speciesTraits", "studyAreaTile"
)
suffix_refs <- function(expr, sa, syms = sa_syms) {
  target_name <- function(s) {
    if (grepl("_files$", s)) paste0(sub("_files$", "", s), "_", sa, "_files") else paste0(s, "_", sa)
  }
  repl <- stats::setNames(lapply(syms, function(s) as.name(target_name(s))), syms)
  do.call("substitute", list(expr, repl))
}

## ---- shared (.globals) template -----------------------------------------------
## Base globals shared by every study-area stage. `.studyAreaName` is a PLACEHOLDER
## here -- it is ALWAYS overridden per context: to the per-area name inside
## globals_for(), and to the `_factorial_` sentinel for the
## shared factorial (globals_factorial). No target ever consumes this base directly.
globals <- list(
  ## SCANFI v2 year of dataPrep's biomass, species cover and maxB-fit stand age, and of the
  ## preamble's land cover (LandWeb_preamble >= 1.0.15); also the latest fire in dataPrep's fire
  ## raster. 2025 is the year of the current-condition stand age (fRI's `age_in2025`).
  dataYear = 2025L,
  fireTimestep = 1L,
  initialB = 10,
  sppEquivCol = "LandWeb",
  successionTimestep = 10L,
  summaryInterval = 50L,
  summaryPeriod = c(700, 1000),
  ## 0.75, NOT the historical 0.8: this is the threshold NTEMS/SCANFI themselves used when
  ## building the land cover we read, so classifying our own stands at 0.8 would disagree with
  ## the labels in the input data. It also matches LandR's `LandR.mixedwoodProp` default since
  ## PredictiveEcology/LandR#234. Pinned here rather than left to the modules because their
  ## defaults disagree (0.8 in LandMine/NRV_summary, `LandR::leadingSpeciesProp()`
  ## in the Biomass_* ones) and `paramCheckOtherMods()` errors if two modules differ.
  vegLeadingProportion = 0.75,
  .plotInitialTime = 0,
  .plots = "png",
  .sslVerify = 0L,
  .studyAreaName = NA_character_, # placeholder; always overridden per context
  .useParallel = local$dt_threads
)

## ---- shared, study-area-INDEPENDENT factorial ---------------------------------
## Biomass_speciesFactorial is a GENERIC trait-space lookup table: it fabricates its own synthetic
## single-ecoregion studyArea and synthetic (trait-combination) species, and reads `.studyAreaName`
## nowhere (confirmed by module audit). Its output depends only on `factorialSize` + the numeric
## params -- NOT on the study area or the real species (those enter downstream in
## Biomass_speciesParameters via PSP matching). So pin `.studyAreaName` to a fixed sentinel here:
## tar_simspades bakes the `params` VALUE into the factorial command, and `.studyAreaName` is the
## only study-area-coupled entry in `globals`, so this decouples the factorial from the study area.
## It is built ONCE (outside the per-area loop) and reused across areas; it still rebuilds on its
## true inputs (factorialSize, initialB, maxBInFactorial, minCohortBiomass) or a module change.
## `dataYear` stays at the value the factorial was built with: the module reads none, and a new
## value in its command would rebuild it (~3 h) for nothing.
globals_factorial <- modifyList(globals, list(.studyAreaName = "_factorial_", dataYear = 2020L))

p_factorial <- list(
  .globals = globals_factorial,
  ## maxBInFactorial pins the factorial's maxB to the value the module used before it gained a
  ## meanEcoMaxB default; it no longer depends on a cached maxBFactorial_<digest>.rds.
  Biomass_speciesFactorial = list(factorialSize = "large", maxBInFactorial = 5000L)
)

## ---- shared, study-area-INDEPENDENT growth curves ------------------------------
## Growth-curve traits (growthcurve, mortalityshape, mANPPproportion, inflationFactor, longevity) are
## fitted ONCE, for every species LandWeb maps from SCANFI, from the NFI plots and the BC, Alberta and
## Saskatchewan provincial plots in the ecoprovinces that touch the LandWeb area; each study area's
## units then take the traits of their best-covered fitted member (speciesTraits_<sa>). Fitted per
## study area, as before, a species' curve depended on the few plots that area's ecozones held, and
## differed between areas. Like the factorial, the stage is pinned to a sentinel `.studyAreaName`,
## and its settings live here rather than in `globals`, whose every change would rebuild the factorial.
## Shared with the per-area stages, so that the fit's species table and fitting area are built as theirs:
lthfc_minFRI <- 25L ## LandWeb_preamble's minFRI, for the LandWeb area
species_table_areas <- c("BSW", "BP", "MC") ## Biomass_borealDataPrep's speciesTableAreas
## `dataYear` as for the factorial: Biomass_speciesParameters reads none.
globals_growthCurves <- modifyList(
  globals,
  list(.studyAreaName = "_growthCurves_", dataYear = 2020L)
)
p_growthCurves <- list(
  .globals = globals_growthCurves,
  Biomass_speciesParameters = list(
    ## Counts the fitted species' own plot-years (Biomass_speciesParameters >= 3.0.2.9005; the module
    ## counted a plot-year again for each co-dominant species before: black spruce's "42" on
    ## WesternAlbertaUpland was 25 plot-years on 17 plots). 25 is about the module default of 50 on its
    ## old count.
    minimumPlots = 25,
    ## the plot data come in through `objects` (target growthPSP); this names them for the module
    PSPdataTypes = c("NFI", "BC", "AB", "SK"),
    ## trees of 9 cm DBH and up, NFI's threshold: the provincial plots also record smaller trees (AB
    ## from 0.1 cm, BC 2 cm, SK 5.9 cm), whose biomass the NFI plots would not count
    minDBH = 9L,
    quantileAgeSubset = 98L,
    speciesFittingApproach = "focal",
    ## explicit: the module's default reads an R option, which targets does not track
    mergeHybridSprucePSP = "engelmann",
    balanceGrowth = FALSE,
    ## caching off, as in every stage: the module default caches .inputObjects and init, and with
    ## reproducible.useCache = FALSE SpaDES.core >= 3.2.1.9040 then errors "argument is of length zero"
    .useCache = FALSE
  )
)
## The fit repeated on bootstrap samples of whole plots, to show how much each species' traits depend
## on which plots were measured (growthCurvesResampled). Plotting is off: the module's figures for
## every refit would show nothing that growthTraitsUncertainty does not.
growth_resamples <- 200L
p_growthCurvesResampled <- modifyList(
  p_growthCurves,
  list(.globals = modifyList(globals_growthCurves, list(.plots = NA_character_)))
)
## The traits only, so that a re-fit giving the same traits re-runs nothing downstream. A CSV of them
## (growthTraits' columns) named by LANDWEB_GROWTH_TRAITS_FILE (see _local.R) replaces the fit's, for a
## test run with traits estimated another way: the per-area traits, simulations and summaries re-run,
## and unsetting it restores the fit's traits. Unset, the target is as before.
growth_traits_target <- function(file) {
  if (is.na(file)) {
    return(tar_target_raw("growthTraits", bquote({
      pkgs <- .(pkg_fingerprint("LandWebUtils"))
      LandWebUtils::landweb_growth_traits(growthCurves$species)
    })))
  }
  list(
    tar_target_raw("growthTraits_file", file, format = "file"),
    tar_target_raw("growthTraits", quote(
      LandWebUtils::landweb_growth_traits(data.table::fread(growthTraits_file))
    ))
  )
}

## ---- shared, study-area-INDEPENDENT fire records ------------------------------
## burnSummaries (mode = "multi") fetches the national fire records into its inputPath and reads
## them there: NBAC perimeters, and NFDB polygons to backfill the years NBAC lacks. Every
## summaries_burn_<sa> takes this directory as that inputPath, and target fireRecords fetches the
## records into it once, before any summaries_burn runs. Records already there are never replaced,
## not even when fireregimetools pins a new NBAC release, so newer records need a new, empty
## directory on storage the controller and every worker see.
##
## The directory is new (fire_records_2025) because records already in a directory are read as-is:
## an old one holds the NBAC release pinned when it was filled, and that pin is never replaced
## there. A new, empty directory receives the releases fireregimetools fetches by default.
##
## The NFDB polygons count only before 1972, the years NBAC lacks, and only inside historic_years.
## From 1972 on they add nothing. A window that starts before 1972 needs NFDB fires from its first
## year, and fireRecords stops without them (fire_records_pre1972()). The current NFDB release keeps
## them in NFDB_poly_pre1972.zip, which fireregimetools fetches only with include_pre1972 = TRUE,
## and which the burnSummaries pinned here never asks for; a pre-1972 partition copied in here is
## left out by its fetch and by fire_records_sets() alike.
fire_records_dir <- file.path(local$paths$inputPath, "fire_records_2025")

## The years of the observed fire record that every summaries_burn_<sa> compares the simulation
## with (burnSummaries' historicYears), and that fireRecords checks the records against: the NBAC
## era, one satellite record for every area (user 2026-11-10). Unset, the span would run from the
## first dated fire on the study area's grid (burnSummaries >= 1.1.0.9010), which starts late where
## a province's NFDB record does.
historic_years <- c(1972L, 2025L)

## ---- shared, study-area-INDEPENDENT fire perimeters for data preparation -----
## dataPrep_<sa> rasterizes these into one fire-year raster per study area, the latest fire at or
## before dataYear in each pixel from 1950 (earliestFireYear): Biomass_borealDataPrep's
## `firePerimeters`, and the time since fire in standAgeMapForMaxB. NBAC (1972-2025), and for the
## years before NBAC begins the NFDB's pre-1972 archive, as burnSummaries combines them; the
## NFDB's own record from 1972 ends in 2024 (release 20250630). For the NFDB alone, to 2024, use
## dir "nfdb_20250630" and url .../nfdb/fire_poly/current_version/NFDB_poly.zip (the same
## urlPre1972). LandR reads every shapefile it extracts here, so the directory holds only these
## two archives; target firePerimeterRecords fetches and extracts them once.
fire_perimeters <- list(
  dir = file.path(local$paths$inputPath, "fire_perimeters_2025"),
  url = "https://cwfis.cfs.nrcan.gc.ca/downloads/nbac/NBAC_1972to2025_20260513_shp.zip",
  urlPre1972 = paste0(
    "https://cwfis.cfs.nrcan.gc.ca/downloads/nfdb/fire_poly/current_version/",
    "NFDB_poly_pre1972.zip"
  )
)

## The preamble stops when more than `ccAgeMaxMissing` (25%) of an area's forest has no current-condition
## age. The limits come from cc_age_limits(cc_age_measured()) in R/report_data.R, the gap measured on
## each group's tile, and are raised only where the measured gap plus half a point exceeds that default.
## Unaged pixels are imputed by dataPrep. Other groups keep the default, so their preamble commands do
## not change.
cc_age_max_missing <- cc_age_limits(cc_age_measured())

## ---- per-study-area stage factories ------------------------------------------
## Every group is simulated (study_area_sim_targets: preamble through mainSim, plus the burn summary);
## only the tenured groups get products (study_area_product_targets: reporting polygons and the NRV
## summaries). Both return lists of targets with "_<sa>"-suffixed names and outputs/<sa>/ output dirs,
## and every cross-stage reference is rewritten to the corresponding per-area target via suffix_refs().
## targets flattens the nested lists when they are spliced into the pipeline below.

## per-area globals: bake THIS study area's name into `.studyAreaName`
globals_for <- function(sa) modifyList(globals, list(.studyAreaName = sa))

## The buffer (m) the preamble adds around each group's tile; report 05 states it in km.
preamble_buffer_m <- 20000

study_area_sim_targets <- function(sa) {
  globals_sa <- globals_for(sa)

  p_preamble <- list(
    .globals = globals_sa,
    LandWeb_preamble = list(
      bufferDist = preamble_buffer_m, bufferDistLarge = 50000,
      ## studyAreaANPP (the ecozones the study area touches) no longer feeds the growth curves, which
      ## are fitted once for all of LandWeb (growthCurves); kept as a record of the area's own pool.
      anppEcoLevel = "ecozone",
      friMultiple = 1L, pixelSize = res, mergeSlivers = FALSE, minFRI = lthfc_minFRI,
      ROStype = "default", treeClassesLCC = c(81, 210, 220, 230, 240),
      .plotInitialTime = 0, .useCache = FALSE
    )
  )
  if (sa %in% names(cc_age_max_missing)) {
    p_preamble$LandWeb_preamble$ccAgeMaxMissing <- cc_age_max_missing[[sa]]
  }

  p_speciesData <- list(
    .globals = globals_sa,
    ## .useParallel = 1 (serial): the within-module parallel cluster (PSOCK) spawns
    ## fresh R sessions that carry neither the in-memory googledrive SA token nor the
    ## absolute GOOGLEDRIVE_AUTH (no .Rprofile from a scratch cwd), so the SCANFI Drive
    ## download fails auth in a sub-process. crew already parallelizes across stages.
    Biomass_speciesData = list(types = "SCANFI", .plots = "png", .useCache = FALSE, .useParallel = 1)
  )

  p_dataPrep <- list(
    .globals = globals_sa,
    Biomass_borealDataPrep = list(
      ## OFF, matching the module default. This rewrites every species' `longevity` from the
      ## observed age raster (`quantile(age, 0.99) * 1.3`) and caps cohort ages at a hard-coded
      ## 0.9 of it. On WesternAlbertaUpland it moved all 7 species, by -37% to +94% -- Abie_spp
      ## 200 -> 388 and Pinu_spp 150 -> 283 are not credible as life-history traits, and the
      ## age layer's upper tail is exactly where its known problems live.
      ##
      ## It has also never actually applied here: LandWeb sets LCCClassesToReplaceNN = 240, and
      ## upstream PR #116 records that the rebuild that path used to run "re-ran age imputation,
      ## skipped `adjustAgeAndLongevity`". So no LandWeb result to date has used it, and turning
      ## it on now would be a new, unvalidated behaviour rather than a restoration.
      ##
      ## The feature carries no documented rationale anywhere -- no NEWS, manual, or PR text
      ## explains when to enable it -- its originating PR was closed unmerged, it has never
      ## reached upstream `main`, and it is still producing bugs (PredictiveEcology/LandR#245).
      adjustAgeAndLongevity = FALSE,
      biomassModel = quote(lme4::lmer(
        B ~ logAge * speciesCode + cover * speciesCode + (logAge + cover | ecoregionGroup)
      )),
      dataSource = "SCANFI", earliestFireYear = 1950L, ecoregionLayerField = "ECOREGION",
      exportModels = "none", fixModelBiomass = TRUE,
      forestedLCCClasses = c(81, 210, 220, 230, 240), LCCClassesToReplaceNN = 240,
      ## deterministic + seed-free, and a grid-aligned crop matches the full extent,
      ## so a small dev subset agrees with the scaled-up run (LandR >= 1.2.0.9005)
      LCCClassesToReplaceNNMethod = "nearestWeighted",
      ## OFF, not the module's 0.07 default (set from BC ELFs). On WesternAlbertaUpland 0.07
      ## removes 31 of 200 species x ecoregion combinations (8% of starting cohorts), including
      ## all Douglas-fir; whether it suits Alberta's ecoregions is still open.
      minSpeciesEcoregionShare = 0,
      ## OFF, not the module default: its spin-up regrows young stands in post-1950 burns with
      ## traits not yet fitted to the plot data, losing their spruce; they keep SCANFI's biomass.
      ## Ages up to 75 (dataYear - earliestFireYear) stay exact either way from
      ## Biomass_borealDataPrep 1.8.0.9004; before it, OFF rounded them to the nearest 20 y like
      ## older ones, so 1-9 became 0, which Biomass_core does not advance until its year-10 age
      ## reclassification sets it to 11.
      overrideBiomassInFires = FALSE,
      ## 100 g/m2, the module default, not LandWeb v2's 1000 / (250 / res)^2 (921.6 at 240 m). Cohort
      ## B is rounded to this class before pixel grouping and before the maxB/maxANPP fit. 921.6
      ## rounded co-occurring species to equal biomass, so a name-order tie-break chose the leading
      ## group on 5.5% of pixels (1.3% at 100), and dropped cohorts under 461 g/m2. At 100, maxB is
      ## x1.02 biomass-weighted (fir -11%, jack pine -9%, black spruce +5%); pixel groups x3.9.
      pixelGroupAgeClass = 20L, pixelGroupBiomassClass = 100,
      speciesTableAreas = species_table_areas,
      ## ecoregion x site x composition, so a species on upland and on wet ground gets its own
      ## maxB/maxANPP/SEP. Needs `rstWetland`, which defaults to CWIM v3A (`wetlandSource`).
      ## NOT the module default, which is the single land-cover axis.
      stratumType = "siteComposition",
      ## subsetDataAgeModel/subsetDataBiomassModel are deliberately NOT pinned: they track
      ## `LandR::subsetDataSize()` (500/group), which upstream raised from 50 for better-
      ## conditioned fits. We previously pinned 100.
      useCloudCacheForStats = FALSE, .plotInitialTime = 0, .useCache = FALSE
      ## speciesUpdateFunction and minRelativeBFunction keep Biomass_borealDataPrep's defaults
      ## (decided 2026-11-25), but mainSim replaces the minRelativeB thresholds (minRelB_<sa>).
      ## v2 set both itself (box/landweb.R:358-366, 00-main.R:282-301 at 9f2a56f3), and its
      ## settings varied by run vintage. Its 2020+ code set minRelativeB to 0.15-0.55 (LandR's
      ## default since 2025), used v3's fir/white spruce/black spruce shade tolerances (3/2/3) and
      ## made every group resprout after fire. The 2019 runs saved D. Cyr's minRelativeB
      ## (0.2/0.4/0.5/0.7/0.9) and shade tolerances 4/3/4, and the 2019 aspen-dispersal runs no
      ## post-fire regeneration. See report 03.
    )
  )

  ## minRelativeB: the relative biomass (B / maxB) at which a site reaches shade classes 1-5.
  ## mainSim uses LANDIS-II's values (Biomass Succession 5.0-7.0 test inputs), not LandR's
  ## default (0.15-0.55), whose classes 3-5 were lowered from 0.50/0.75/0.85 (LandR b261cc91)
  ## in an attempt to get conifers established under deciduous and old shade-tolerant stands.
  ## v3's sufficientLight table lets a shade-tolerance-3 conifer (fir, black spruce) establish
  ## up to shade class 2: B/maxB < 0.35 with LandR's values, < 0.56 with these. Decided
  ## 2026-11-26, after table changes tested in two study areas.
  minRelativeB_landis <- c(X1 = 0.25, X2 = 0.45, X3 = 0.56, X4 = 0.70, X5 = 0.90)

  p_mainSim <- list(
    .globals = globals_sa,
    Biomass_core = list(
      growthInitialTime = 0, initialBiomassSource = "cohortData", mixedType = 2L,
      seedingAlgorithm = "wardDispersal", .plotInitialTime = 0, .plotInterval = 100L,
      ## Biomass_core-only param (no other pipeline module uses it): keep it OUT of the
      ## shared `globals` so it doesn't invalidate the cached factorial/dataPrep. Biomass_core's
      ## plots are per simulated unit (`LandWeb`); default "LandR" maps one unit to several
      ## codes (e.g. Abie_spp <- Abie_bal/Abie_las), which fails plotSummaryBySpecies' assertion.
      sppEquivPlotCol = "LandWeb",
      ## vegetation-transition plots, built natively by Biomass_core (supersedes the
      ## former standalone transition-plot script). Times mirror the NRV summary outputs
      ## (year 0 + `summaryPeriod` at `summaryInterval`); `.plotTransitionField = NA`
      ## dissolves `studyAreaReporting` into a single zone per study area.
      .plotTransitionTimes = as.integer(c(0, seq(globals$summaryPeriod[1L], globals$summaryPeriod[2L],
                                                 by = globals$summaryInterval))),
      .plotTransitionField = NA_character_,
      .useCache = FALSE
    ),
    Biomass_regeneration = list(
      calibrate = FALSE, fireInitialTime = 1, .plotInitialTime = 0, .useCache = FALSE
    ),
    LandMine = list(
      ## species run one by one where common enough; fuel comes from the leading REPORTING group
      ## (biomass summed within it), as when the merged groups were simulated
      sppEquivColFuel = "LandWebReport",
      ## fire-size shape, fitted once so every replicate shares it: set.seed(1L);
      ## LandWebUtils::landmine_estimate_kBest(3e5). Refit if biggestPossibleFireSizeHa changes.
      kBest = 0.65580339012603162,
      biggestPossibleFireSizeHa = 3e5, burnInitialTime = 1L, maxReburns = c(1L, 20L),
      maxRetriesPerID = 9L, minPropBurn = 0.90, mode = "single", ROSother = 30L,
      ROStype = "default", useSeed = NULL, .plotInitialTime = 1, .plotInterval = 100,
      .studyAreaName = sa, .unitTest = FALSE, .useCache = FALSE
    ),
    ## burnSummaries + NRV_summary run IN the sim in mode="single" (two-phase Phase 1):
    ## they generate + save the per-summary-year files (into out_dir = .../rep%02d) that
    ## the mode="multi" summaries targets later aggregate across reps. burnSummaries owns
    ## rstTimeSinceFire (increments yearly, resets on burn) + fire summaries -> supersedes
    ## timeSinceFire; NRV_summary generates the vegTypeMap/standAgeMap per-year dumps ->
    ## supersedes LandWeb_output. So both retired modules drop out of the module set below.
    burnSummaries = list(mode = "single", .useCache = FALSE),
    ## recordAnnualSeries: one row of landscape scalars per simulated year (annualSeries.csv),
    ## for the "autocorr" analysis in the summaries; adds ~8% to a replicate (user, 2026-11-25).
    NRV_summary = list(mode = "single", recordAnnualSeries = TRUE, .useCache = FALSE)
  )

  list(
    ## Stage 1: preamble. Saves its spatial handoff objects (so they appear in
    ## outputs(sim)) and exposes small tables in-memory via `plain`.
    ## The group's tile of the partition (studyAreaPartition, built once) and its tenures. A plain
    ## target, so that a change to the groups table re-runs only the groups it changes.
    tar_target_raw(
      paste0("studyAreaTile_", sa),
      bquote({
        pkgs <- .(pkg_fingerprint("LandWebUtils")) ## re-run when it changes: prepStudyArea()
        study_area_tile(studyAreaPartition, .(sa), .(local$paths$inputPath))
      })
    ),

    tar_simspades(
      paste0("preamble_", sa),
      modules = "LandWeb_preamble",
      params = p_preamble,
      paths = local$paths,
      out_dir = file.path("outputs", sa, "preamble"),
      log_file = file.path("outputs", sa, "logs", "preamble.log"),
      objects = suffix_refs(quote(list(studyAreaReporting = studyAreaTile$tile)), sa),
      plain = c("sppEquiv", "sppColorVect", "speciesTable", "ROSTable"),
      outputs = quote(outputs_spec(
        raster = c(
          "rasterToMatch", "rasterToMatch_biomassParam",
          "rstLCC", "standAgeMap", "flammableMap", "fireReturnInterval",
          ## current-conditions land cover with urban RETAINED; NRV_summary (mode="multi")
          ## reads it from disk to correct the year-0 current-condition snapshot.
          "LandTypeCC_reporting"
        ),
        vect = c("studyArea", "studyArea_biomassParam", "studyAreaReporting", "studyAreaANPP")
      ))
    ),

    ## Stage 2: speciesData. Loads upstream files via sim_inputs() and small
    ## tables via `objects`; saves speciesLayers.
    tar_simspades(
      paste0("speciesData_", sa),
      modules = "Biomass_speciesData",
      params = p_speciesData,
      paths = local$paths,
      out_dir = file.path("outputs", sa, "speciesData"),
      log_file = file.path("outputs", sa, "logs", "speciesData.log"),
      objects = suffix_refs(quote(list(
        sppEquiv = preamble$sppEquiv,
        sppColorVect = preamble$sppColorVect
      )), sa),
      inputs = suffix_refs(quote(sim_inputs(
        preamble,
        objects = c(
          "rasterToMatch", "rasterToMatch_biomassParam",
          "studyArea", "studyArea_biomassParam", "studyAreaReporting"
        ),
        files = preamble_files
      )), sa),
      outputs = quote(outputs_spec(raster = "speciesLayers"))
    ),

    ## The species this study area simulates (LandWebUtils::landweb_species_units()): each species runs
    ## on its own where it holds at least 1% of the tree cover over the group's tile (the preamble's
    ## studyAreaReporting), measured as dataPrep will see it (after its 5% per-cohort floor); the rest
    ## of its LandWeb group stays together, joins the group's largest member, or is dropped. Hybrid
    ## spruce joins its dominant parent; cedar and hemlock stay with the firs. Data only: the species
    ## table, colours, and which species layers make up
    ## each unit (dataPrep sums them; a SpatRaster cannot be stored as a plain target).
    tar_target_raw(
      paste0("sppList_", sa),
      suffix_refs(bquote({
        pkgs <- .(pkg_fingerprint(c("LandWebUtils", "LandR"))) ## re-run when either changes
        LandWebUtils::landweb_species_units(
          preamble$sppEquiv,
          sim_objects(speciesData, objects = "speciesLayers", files = speciesData_files)[["speciesLayers"]],
          studyArea = sim_objects(preamble, objects = "studyAreaReporting", files = preamble_files)[["studyAreaReporting"]],
          threshold = .(1), ## percent of tree cover
          floor = .(5) ## Biomass_borealDataPrep's minCoverThreshold
        )
      }), sa)
    ),

    ## Stage 3b: dataPrep -- Biomass_borealDataPrep. The growth-curve traits are applied after it,
    ## from the shared fit, by speciesTraits_<sa>.
    tar_simspades(
      paste0("dataPrep_", sa),
      modules = "Biomass_borealDataPrep",
      params = p_dataPrep,
      paths = local$paths,
      out_dir = file.path("outputs", sa, "dataPrep"),
      log_file = file.path("outputs", sa, "logs", "dataPrep.log"),
      ## seeded since Biomass_speciesParameters ran here (its fits drew random starts); kept so
      ## that any random draw in data preparation repeats.
      seed = 1L,
      ## Spatial handoff objects pass in-memory via sim_objects() (loaded on the worker),
      ## NOT as file inputs: Biomass_borealDataPrep reads several
      ## (studyArea, rasterToMatch, ...) in .inputObjects(), which runs during simInit() --
      ## before inputs= load. terra layers load lazily, so this stays cheap.
      objects = suffix_refs(bquote({
        pkgs <- .(pkg_fingerprint("LandWebUtils")) ## re-run when it changes: landweb_sum_layers()
        firePerimeterRecords # dependency anchor: the fire archives, fetched once for all areas
        pre <- sim_objects(
          preamble,
          objects = c(
            "rstLCC", "rasterToMatch", "rasterToMatch_biomassParam", "standAgeMap",
            "studyArea", "studyArea_biomassParam", "studyAreaReporting"
          ),
          files = preamble_files
        )
        ## The latest fire at or before dataYear in each pixel, from earliestFireYear, on the
        ## biomass-parameter grid (fire_perimeters). Passed to Biomass_borealDataPrep, which
        ## otherwise builds its own from the NFDB in `inputs` (the 20210707 release, to 2020), and
        ## used as the time since fire of standAgeMapForMaxB. Random stream saved and restored, as
        ## below.
        fires <- withr::with_preserve_seed(LandR::prepInputsFireYear(
          url = .(fire_perimeters$url),
          urlPre1972 = .(fire_perimeters$urlPre1972),
          destinationPath = .(fire_perimeters$dir),
          rasterToMatch = pre$rasterToMatch_biomassParam,
          fireField = "YEAR",
          earliestYear = .(p_dataPrep$Biomass_borealDataPrep$earliestFireYear),
          latestYear = .(globals$dataYear)
        ))
        c(
          list(
            speciesTable = preamble$speciesTable,
            sppColorVect = sppList$sppColorVect,
            sppEquiv = sppList$sppEquiv,
            firePerimeters = fires
          ),
          pre,
          ## SCANFI's own stand age, as Biomass_borealDataPrep builds it when given none: SCANFI v2
          ## for dataYear, bilinear onto the biomass-parameter grid, with `fires` as time since
          ## fire. Used ONLY as the age covariate of dataPrep's maxB/maxANPP fit, whose biomass is
          ## SCANFI's; the cohorts keep LandWeb's stand age (standAgeMap). SCANFI is read as a
          ## window of the remote COG. Built with the random stream saved and restored: building it
          ## draws random numbers, which would otherwise shift dataPrep's seeded age imputation.
          list(standAgeMapForMaxB = withr::with_preserve_seed(LandR::prepInputsStandAgeMap(
            rasterToMatch = pre$rasterToMatch_biomassParam,
            dataSource = "SCANFI",
            dataYear = .(globals$dataYear),
            destinationPath = .(local$paths$inputPath),
            firePerimeters = fires
          ))),
          ## the species layers summed into the study area's units; empty layers would otherwise pass
          ## as a valid "no tree species" run upstream
          LandWebUtils::landweb_require_species(
            list(speciesLayers = LandWebUtils::landweb_sum_layers(
              sim_objects(speciesData, objects = "speciesLayers", files = speciesData_files)[["speciesLayers"]],
              sppList$layerMap
            )),
            "speciesLayers"
          )
        )
      }), sa),
      plain = c(
        "cohortData", "species", "speciesEcoregion", "ecoregion", "minRelativeB",
        "sufficientLight", "sppEquiv", "sppColorVect", "speciesTable"
      ),
      outputs = quote(outputs_spec(
        raster = c(
          "biomassMap", "rawBiomassMap", "ecoregionMap", "pixelGroupMap", "rstLCC",
          "standAgeMap", "speciesLayers", "rasterToMatch", "rasterToMatch_biomassParam",
          "firePerimeters" ## the fire years dataPrep used, for checking a run
        ),
        vect = c("studyArea", "studyArea_biomassParam")
      ))
    ),

    ## Stage 3c: each unit takes the growth-curve traits of its best-covered member that the shared fit
    ## estimated (its dominant species' imputed traits if none was), and maxB and maxANPP follow them,
    ## as Biomass_speciesParameters did inside dataPrep. A plain target, so a new fit re-runs this step
    ## and the simulations, not data preparation.
    tar_target_raw(
      paste0("speciesTraits_", sa),
      suffix_refs(bquote({
        pkgs <- .(pkg_fingerprint(c("LandWebUtils", "LandR")))
        sp <- LandWebUtils::landweb_unit_growth_traits(dataPrep$species, growthTraits, sppList$units)
        tabs <- LandR::modifySpeciesAndSpeciesEcoregionTable(
          speciesEcoregion = dataPrep$speciesEcoregion,
          speciesTable = sp
        )
        list(species = tabs$newSpeciesTable, speciesEcoregion = tabs$newSpeciesEcoregion)
      }), sa)
    ),

    ## mainSim's minRelativeB: dataPrep's table (one row per ecoregion group) with the thresholds
    ## set to minRelativeB_landis. A plain target, so changing them re-runs the simulations, not
    ## data preparation.
    tar_target_raw(
      paste0("minRelB_", sa),
      suffix_refs(bquote({
        mrb <- dataPrep$minRelativeB
        thresholds <- .(minRelativeB_landis)
        for (x in names(thresholds)) mrb[[x]] <- unname(thresholds[[x]])
        mrb
      }), sa)
    ),

    ## The species tables mainSim runs with, saved as CSV beside its replicates (as BC_HRV saves
    ## them) so that a run's outputs, and its archive, show the parameters it used. Nothing empties
    ## outputs/<sa>/mainSim itself: a mainSim branch clears only its own rep dir, and the summaries
    ## run with clean_out_dir = FALSE.
    tar_target_raw(
      paste0("speciesTables_", sa),
      suffix_refs(bquote({
        tabs <- list(
          species = speciesTraits$species,
          speciesEcoregion = speciesTraits$speciesEcoregion,
          minRelativeB = minRelB,
          sufficientLight = dataPrep$sufficientLight,
          ecoregion = dataPrep$ecoregion
        )
        out <- file.path("outputs", .(sa), "mainSim")
        dir.create(out, recursive = TRUE, showWarnings = FALSE)
        files <- file.path(out, paste0(names(tabs), ".csv"))
        for (i in seq_along(tabs)) data.table::fwrite(tabs[[i]], files[i])
        files
      }), sa),
      format = "file"
    ),

    ## Stage 4: mainSim (two-phase Phase 1). burnSummaries + NRV_summary run here in
    ## mode="single" (params above), replacing timeSinceFire (burnSummaries owns
    ## rstTimeSinceFire -- increments yearly, resets on burn) and LandWeb_output
    ## (NRV_summary owns the per-year veg dumps). Branched over rep_index via
    ## pattern = map(rep_index): each stochastic replicate runs as its own branch with
    ## a per-rep deterministic seed, writing its outputs into outputs/<sa>/mainSim/rep%02d/
    ## so the mode="multi" summaries targets aggregate across all rep dirs.
    ## iteration = "list" because each branch returns a run_simspades() list.
    tar_simspades(
      paste0("mainSim_", sa),
      modules = c("Biomass_core", "LandMine", "Biomass_regeneration", "burnSummaries", "NRV_summary"),
      ## explicit load order; it meets every module's metadata constraints. SpaDES.core 3.2.1.9035
      ## can infer one, but the inference draws random numbers inside simInit() and would change
      ## every replicate's random stream, so the order stays explicit for reproducibility.
      loadOrder = c("Biomass_core", "LandMine", "Biomass_regeneration", "burnSummaries", "NRV_summary"),
      pattern = quote(map(rep_index)),
      iteration = "list",
      out_dir = bquote(file.path("outputs", .(sa), "mainSim", sprintf("rep%02d", rep_index))),
      log_file = bquote(file.path("outputs", .(sa), "logs", sprintf("mainSim_rep%02d.log", rep_index))),
      params = p_mainSim,
      times = list(start = 0, end = local$sim_end),
      paths = local$paths,
      ## terra memory cap: mainSim is the ONLY concurrent stage (5 reps/node), so it alone
      ## needs the per-worker cap (mem_frac * node RAM / mem_workers) to avoid collective OOM
      ## in LandMine fire-spread. Passed here (not as a global option) so the cached upstream
      ## stages stay immune to worker-count changes -- see the note near the top of this file.
      mem_workers = local$local_workers,
      objects = suffix_refs(quote(c(
        list(
          cohortData = LandWebUtils::landweb_require_species(dataPrep$cohortData, "cohortData"),
          species = speciesTraits$species,
          speciesEcoregion = speciesTraits$speciesEcoregion,
          ecoregion = dataPrep$ecoregion,
          minRelativeB = minRelB,
          sufficientLight = dataPrep$sufficientLight,
          sppEquiv = LandWebUtils::landweb_require_species(dataPrep$sppEquiv, "sppEquiv"),
          sppColorVect = dataPrep$sppColorVect,
          ROSTable = preamble$ROSTable
        ),
        ## Fire layers + reporting polygon, in-memory via sim_objects() (loaded lazily on the
        ## worker) as in the dataPrep stage, so that they are present in .inputObjects(), which
        ## runs during simInit() -- before inputs= load.
        sim_objects(
          preamble,
          objects = c("flammableMap", "fireReturnInterval", "studyAreaReporting"),
          files = preamble_files
        ),
        ## Year-0 time since fire: the current-condition stand age (dataPrep's standAgeMap), the
        ## layer that also sets the cohorts' ages, as v2 used its current-condition age layer. Left
        ## out, burnSummaries' .inputObjects() builds it from SCANFI's dataYear stand age (truncated
        ## to whole years, NFDB fires to 2020), which the preamble rejects as a current-condition
        ## age.
        ## LandMine reads it for rate of spread (age classes split at 40 and 120 years) from year 1.
        ## NRV_summary's current-condition age classes read the saved year-0 file, which is this
        ## value + 1: burnSummaries ages it at time 0 before saving. Cropped from the
        ## biomass-parameter grid to the simulation's; NA where not flammable, as burnSummaries
        ## does; rounded half up, as LandR::asInteger() rounds dataPrep's pixel ages.
        list(rstTimeSinceFire = {
          dp <- sim_objects(
            dataPrep, objects = c("standAgeMap", "rasterToMatch"), files = dataPrep_files
          )
          flam <- sim_objects(
            preamble, objects = "flammableMap", files = preamble_files
          )[["flammableMap"]]
          age <- terra::crop(dp[["standAgeMap"]], dp[["rasterToMatch"]], mask = TRUE)
          tsf <- terra::as.int(floor(terra::ifel(flam == 1L, age, NA) + 0.5))
          names(tsf) <- "rstTimeSinceFire"
          tsf
        }),
        ## studyArea + rasterToMatch are ALSO touched in Biomass_core's .inputObjects()
        ## (it CRS-compares studyArea vs rasterToMatch and vs studyAreaReporting, e.g.
        ## Biomass_core.R:2539/2555) -- which runs during simInit() BEFORE inputs= load.
        ## Supplying them via inputs= leaves them NULL at that point, so the compare sees
        ## an NA-CRS studyArea vs the loaded studyAreaReporting and spuriously reprojects
        ## (modifies) studyAreaReporting. Pass them in-memory too, matching studyAreaReporting.
        sim_objects(
          dataPrep,
          objects = c("studyArea", "rasterToMatch"),
          files = dataPrep_files
        )
      )), sa),
      inputs = suffix_refs(quote(
        sim_inputs(
          dataPrep,
          objects = c(
            "biomassMap", "rawBiomassMap", "ecoregionMap", "pixelGroupMap", "rstLCC",
            "standAgeMap", "speciesLayers", "rasterToMatch_biomassParam",
            "studyArea_biomassParam"
          ),
          files = dataPrep_files
        )
      ), sa),
      seed = quote(rep_index), # per-rep deterministic seed (rep 1 -> 1L, matches the validated single rep)
      plain = c("cohortData", "simulationOutput")
      ## NO outputs_spec here: in the two-phase design NRV_summary + burnSummaries
      ## (mode="single") OWN all per-rep raster saves -- pixelGroupMap/standAgeMap/
      ## vegTypeMap/flammableMap (NRV_summary save_single), rstTimeSinceFire/burnMap/
      ## flammableMap (burnSummaries save_single), vegTypeMap (Biomass_core buildVTM) --
      ## and registerOutputs() them. A redundant outputs= would make SpaDES saveFiles()
      ## re-writeRaster the same paths at end(sim) WITHOUT overwrite=TRUE ->
      ## "[writeRaster] file exists" (the 3h32m crash). mainSim_files still captures
      ## every saved file via the modules' registerOutputs().
    ),

    ## burnSummaries (mode="multi"): mean-annual cumulative burn maps + across-rep
    ## fire-size distribution (fireregimetools' arrow-native open_burn_dataset /
    ## fire_size_histogram). Reads per-rep burnMap/flammableMap + the fire-size
    ## parquet partitions from outputs/<sa>/mainSim/rep%02d/, and the NBAC + NFDB polygons
    ## that fireRecords fetched into fire_records_dir (the module's own fetch there then only
    ## reads them). Both burn maps, historic and simulated, cover only the cells where LandMine
    ## ignites fires: inside its studyArea, with a fire return interval (burnSummaries 1.1.0.9003).
    tar_simspades(
      paste0("summaries_burn_", sa),
      modules = "burnSummaries",
      out_dir = file.path("outputs", sa, "mainSim"),
      clean_out_dir = FALSE,
      log_file = file.path("outputs", sa, "logs", "summaries_burn.log"),
      params = list(
        .globals = globals_sa,
        burnSummaries = list(
          mode = "multi",
          reps = seq_len(local$n_reps),
          simTimes = c(0, local$sim_end),
          ## the historic burn rate over the NBAC era (see historic_years)
          historicYears = historic_years,
          .useCache = FALSE
        )
      ),
      times = list(start = 0, end = local$sim_end),
      ## the module fetches the fire records into its inputPath: where fireRecords put them
      paths = modifyList(local$paths, list(inputPath = fire_records_dir)),
      ## studyArea and fireReturnInterval come from where mainSim takes LandMine's; left out, the burn
      ## maps would cover every flammable cell of the grid. No reportingPolygons: burnSummaries never
      ## read it, and stopped requiring it in 7f05106. mainSim_files is the Phase-1 dependency anchor.
      objects = suffix_refs(quote({
        mainSim_files # dependency anchor: Phase-1 per-rep burn/flammable maps first
        fireRecords # dependency anchor: the fire records, fetched once for every study area
        c(
          sim_objects(preamble, objects = "fireReturnInterval", files = preamble_files),
          sim_objects(dataPrep, objects = "studyArea", files = dataPrep_files)
        )
      }), sa)
    )
  )
}

## The products of a tenured group: its reporting polygons and the NRV summaries over them. An
## untenured group has no tenures to report, so it gets neither.
study_area_product_targets <- function(sa) {
  globals_sa <- globals_for(sa)

  list(
    ## ---- Stage 5: post-processing (NRV_summary) ------------------------------

    ## Reporting polygons: candidate FMA/ANSR/Caribou/Parks/ecoregion layers
    ## (LandWebUtils::reportingPolygonLayers()) fetched from Drive/URL, clipped to the
    ## study area, kept only where they intersect -- the polygon sets NRV_summary
    ## summarizes metrics over. Stored as a named list of `sf` (serializable;
    ## NRV_summary st_as_sf()-es each element anyway), so a plain cached target. No
    ## "CC SAM"/"CC TSF" layers: NRV_summary reads current-condition stand age and time since
    ## fire from rep01's year-0 rasters. NOTE: swapping the reporting datasets later is a
    ## light edit to LandWebUtils::reportingPolygonLayers(); this wiring is unaffected.
    ##
    ## Each layer is keyed by its curated NAME_SHORT (= what `refCode` is slugged from), and
    ## the study-area-clipped BASE layers are joined by the per-TENURE crossings that restore
    ## the v2 reporting units (LandWeb#118): a study area is now an ecoregion group unioning
    ## several tenures, so a layer clipped only to the group pools every tenure's share of a
    ## sub-region into one number. buildCrossedReportingPolygons() crosses first, then the
    ## downstream name-grouping aggregates correctly.
    tar_target_raw(
      paste0("reportingPolygons_", sa),
      suffix_refs(bquote({
        pkgs <- .(pkg_fingerprint(c("LandWebUtils", "spatialutils"))) ## re-run when either changes
        ## studyAreaREPORTING, not studyArea: the latter is BUFFERED, and clipping the tenure layer
        ## to it pulls in neighbouring tenures that are not members of this group, each of which
        ## would mint its own crossed reporting units from a buffer-edge sliver. studyAreaReporting
        ## is the group's tile, so the base layers are clipped to the tile. NRV_summary crops every
        ## layer to studyAreaReporting anyway, so this changes no reported number for a genuine unit.
        saPoly <- sim_objects(
          preamble, objects = "studyAreaReporting", files = preamble_files
        )[["studyAreaReporting"]]
        polys <- LandWebUtils::buildReportingPolygons(
          studyArea = saPoly,
          destinationPath = file.path(.(local$paths$inputPath), "reportingPolygons"),
          targetCRS = LandWebUtils::LandWebCRS
        )
        ## active/passive landbase-status sub-zones -- gated by the TENURES actually present
        ## in this study area (not the study-area name, which no longer names a company), so
        ## only relevant (multi-GB) landbase coverages are fetched; non-applicable /
        ## non-intersecting sources are skipped.
        landbase <- LandWebUtils::buildLandbasePolygons(
          studyArea = saPoly,
          tenures = polys[["FMA"]]$Name,
          destinationPath = file.path(.(local$paths$inputPath), "landbase"),
          targetCRS = LandWebUtils::LandWebCRS
        )
        ## tenure x sub-region (and tenure x landbase, and the tenure x landbase x Caribou
        ## triples). NB: `crossed` already contains the tenure-crossed landbases, so the raw
        ## `landbase` list is NOT appended -- its features are labelled only by status
        ## ("ACTIVE"/"PASSIVE"), which would collide across tenures once several are present.
        ##
        ## `members` restricts the crossings to the tenures that belong to this group's tile
        ## (studyAreaTile$members). Tenure polygons overlap, so the FMA layer clipped to the tile can
        ## still hold slivers of other groups' tenures (7.7 km2 in all, across the partition); they
        ## are never crossed, so no crossed unit is made for them and the reports keep only members.
        crossed <- LandWebUtils::buildCrossedReportingPolygons(
          polys, landbase,
          members = studyAreaTile$members
        )
        lapply(c(polys, crossed), sf::st_as_sf)
      }), sa)
    ),

    ## ---- Stage 5b: post-processing summaries (mode="multi") ------------------
    ## Phase 2 of the two-phase design: NRV_summary + burnSummaries re-run as their
    ## OWN targets in mode="multi", aggregating the per-rep files Phase 1 (mainSim)
    ## saved under outputs/<sa>/mainSim/rep%02d/ into the NRV envelopes + fire summaries.
    ##
    ## out_dir = outputs/<sa>/mainSim -- the PARENT of the rep dirs: both modules read
    ## outputPath(sim)/rep%02d/ and write their aggregates back into outputPath(sim)
    ## (the v2 postprocess pattern from box/landweb.R at 9f2a56f3, where the summary outputPath
    ## is the per-study-area parent, not a per-rep subdir). clean_out_dir = FALSE so
    ## run_simspades does NOT wipe outputs/<sa>/mainSim first -- that would delete the rep
    ## outputs being aggregated. The bare `mainSim_files` reference is a dependency
    ## anchor: the modules discover the per-rep files via dir_ls() at run time (not
    ## sim_inputs), so referencing it forces Phase 1 to run first and re-runs the
    ## summaries whenever a rep output changes.

    ## NRV_summary (mode="multi"): landscape (lm) + patch (pm) metric envelopes per
    ## reporting polygon, via nrvtools' arrow-native summarize_nrv() path.
    tar_simspades(
      paste0("summaries_nrv_", sa),
      modules = "NRV_summary",
      out_dir = file.path("outputs", sa, "mainSim"),
      clean_out_dir = FALSE,
      log_file = file.path("outputs", sa, "logs", "summaries_nrv.log"),
      params = list(
        .globals = globals_sa,
        NRV_summary = list(
          mode = "multi",
          ## leading types and large patches by the original LandWeb groups, not by simulated unit:
          ## the maps are rebuilt from the saved cohorts with species recoded to their group
          sppEquivColReporting = "LandWebReport",
          ## reuse a complete _aggregates parquet dataset (skip the ~2h landscape-metric recompute) to
          ## iterate on plots/CSVs only. Off by default; opt in per-run via the env var (evaluated here
          ## on the controller, so the flag is baked into the target). MUST be FALSE for a fresh run.
          reuseAggregates = isTRUE(as.logical(Sys.getenv("LANDWEB_REUSE_NRV_AGGREGATES", "FALSE"))),
          ## hard cap on parallel plot-render workers (RAM-aware below it); env-overridable per run.
          plotWorkers = as.integer(Sys.getenv("LANDWEB_PLOT_WORKERS", "8")),
          ## local workers computing each reporting layer's replicates in parallel: 25 divides the 50
          ## reps into 2 full waves. A worker peaks near 3.5 GB on the largest layers (2026-12-01
          ## measurement), so slots x (25 x 3.5 + 5) GB must fit each node's cap (_hosts.R).
          nrvWorkers = as.integer(Sys.getenv("LANDWEB_NRV_WORKERS", "25")),
          reps = seq_len(local$n_reps),
          simTimes = c(0, local$sim_end),
          ## "am" = stand-age time-series animation (GIF via gifski; no ImageMagick). Full set by
          ## default; scope a replot to a subset per-run via a comma-separated env var (e.g.
          ## LANDWEB_POSTPROCESS_EVENTS=pm) -- evaluated here on the controller so it bakes into the
          ## target. Pairs with LANDWEB_REUSE_NRV_AGGREGATES for a fast, focused figure re-render.
          postprocessEvents = local({
            e <- Sys.getenv("LANDWEB_POSTPROCESS_EVENTS", "")
            if (nzchar(e)) trimws(strsplit(e, ",")[[1L]]) else c("lm", "pm", "lw", "am", "autocorr")
          }),
          ## lw large-patch connectivity: 4 = rook (4-connected, matches v2's GDAL polygonize);
          ## 8 = queen (8-connected) is a v3-only departure. See NRV_summary `patchDirections`.
          patchDirections = 4L,
          .useCache = FALSE
        )
      ),
      times = list(start = 0, end = local$sim_end),
      paths = local$paths,
      ## reportingPolygons (geographic layers) and studyAreaReporting, read by the lm/pm/lw
      ## events; sppEquiv and sppColorVectReporting, read by InitMulti for the reporting-group
      ## maps. sppColorVect and speciesLayers (via inputs) are read only in mode = "single". The
      ## current-condition stand age and time since fire are rep01's year-0 rasters, which
      ## NRV_summary reads itself; "ecoregionLayer" is read only by its BC seral-stage event
      ## ("bc"), which LandWeb does not run.
      objects = suffix_refs(quote({
        mainSim_files # dependency anchor: Phase-1 per-rep files must exist first
        c(
          list(
            reportingPolygons = reportingPolygons,
            sppEquiv = LandWebUtils::landweb_require_species(dataPrep$sppEquiv, "sppEquiv"),
            sppColorVect = dataPrep$sppColorVect,
            sppColorVectReporting = sppList$sppColorVectReport
          ),
          sim_objects(preamble, objects = "studyAreaReporting", files = preamble_files)
        )
      }), sa),
      ## LandTypeCC_reporting (urban retained) corrects the current-condition snapshot; without it
      ## NRV_summary warns and reports year-0 state, counting urban imputed to forest as forest.
      inputs = suffix_refs(quote(rbind(
        sim_inputs(dataPrep, objects = "speciesLayers", files = dataPrep_files),
        sim_inputs(preamble, objects = "LandTypeCC_reporting", files = preamble_files)
      )), sa)
    )
  )
}

## ---- gated extended analyses --------------------------------------------------
## SCANFI per-species cover over the full LTHFC domain + a study-area vegetation
## report. Multi-hour scan, but cache-aware + pre-seeded so it is normally a
## no-op. Off by default; enable with options(landweb.extended_analyses = TRUE)
## in _local.R (workers do not source _local.R, so the gate + the quarto
## inspection only fire on the control node).
extended_targets <- list()
if (isTRUE(getOption("landweb.extended_analyses", FALSE))) {
  extended_targets <- c(
    get_targets_extended_analyses(local),
    ## report 04, v2 vs v3 output differences (R/targets_report04.R): one domain-wide PDF
    report04_targets(
      sa_tenured,
      pkg_fp = pkg_fingerprint(c("LandWebUtils", "nrvtools", "spatialutils"))
    )
  )
}

## ---- opt-in growth-curve uncertainty ------------------------------------------
## The shared fit repeated on growth_resamples bootstrap samples of whole plots, each refit its own
## branch with its own seed, as mainSim's replicates are. The sample is drawn inside the branch, so no
## resampled plot data are stored, and nothing downstream reads the refits: the simulations use the
## fit to all plots. At ~1 h and ~80 GB each they would hold workers the simulations need, so they
## are off by default: build them on their own with LANDWEB_GROWTH_UNCERTAINTY=TRUE (see _local.R)
## and tar_make(names = growthTraitsUncertainty). For that run, _hosts.R sets the node caps and
## crew.ssh.tasks_max = 1L (crew.ssh >= 0.0.8): a refit peaks at ~80 GB in a fresh worker, and a
## worker kept ~30 GB from one refit to the next. With the gate off they are not in the pipeline:
## tar_prune() would delete their results.
growth_uncertainty_targets <- list()
if (isTRUE(getOption("landweb.growth_uncertainty", FALSE))) {
  ## retrieval = "worker" (set with the other options above) keeps the refits' inputs out of the
  ## controller.
  growth_uncertainty_targets <- list(
    tar_target(growth_resample, seq_len(growth_resamples), iteration = "vector"),
    tar_simspades(
      "growthCurvesResampled",
      modules = "Biomass_speciesParameters",
      params = p_growthCurvesResampled,
      paths = local$paths,
      pattern = quote(map(growth_resample)),
      iteration = "list",
      out_dir = quote(
        file.path("outputs", "_growthCurves", "resamples", sprintf("r%03d", growth_resample))
      ),
      log_file = quote(file.path("outputs", "_growthCurves", "logs", sprintf("resample%03d.log", growth_resample))),
      seed = quote(growth_resample),
      objects = bquote({
        factorial_files ## re-fit when the factorial's files change, not only its paths
        pkgs <- .(pkg_fingerprint("LandWebUtils"))
        psp <- LandWebUtils::landweb_resample_psp(growthPSP, growthCurvesArea, seed = growth_resample)
        list(
          sppEquiv = growthSppEquiv,
          species = growthSpeciesTable,
          studyAreaANPP = growthCurvesArea,
          PSPmeasure_sppParams = psp$PSPmeasure,
          PSPplot_sppParams = psp$PSPplot,
          PSPgis_sppParams = psp$PSPgis,
          BECzonesBC = growthBECzones,
          cohortDataFactorial_path = factorial$cohortDataFactorial_path,
          speciesTableFactorial_path = factorial$speciesTableFactorial_path
        )
      }),
      plain = "species"
    ),
    tar_target_raw(
      "growthTraitsResampled",
      bquote({
        pkgs <- .(pkg_fingerprint("LandWebUtils"))
        cbind(
          resample = growth_resample,
          LandWebUtils::landweb_growth_traits(growthCurvesResampled$species)
        )
      }),
      pattern = quote(map(growthCurvesResampled, growth_resample))
    ),
    ## per species and trait: the spread over the refits that fitted the species, against the fit to
    ## all plots (R/growth_uncertainty.R)
    tar_target(growthTraitsUncertainty, growth_trait_spread(growthTraitsResampled, growthTraits))
  )
}

## ---- opt-in uploads to Drive --------------------------------------------------
## Empty unless LANDWEB_UPLOAD (_local.R) is dry or TRUE: then a bundle and an upload per study-area
## group, plus the domain-wide reports when the extended analyses are on too (R/targets_upload.R).
upload_targets_list <- upload_targets(
  landweb_upload_mode(getOption("landweb.upload", "FALSE")),
  study_areas = sa_tenured,
  extended = isTRUE(getOption("landweb.extended_analyses", FALSE)),
  n_reps = local$n_reps,
  sim_end = local$sim_end
)

## ---- pipeline -----------------------------------------------------------------
list(
  ## record target: the study areas this pipeline covers (for inspection / reports)
  tar_target(study_areas, c(!!!sa_all)),
  ## the groups that hold tenure units: these also get the products (reporting polygons, NRV
  ## summaries, report 05, report 04, uploads)
  tar_target(study_areas_tenured, c(!!!sa_tenured)),
  ## shared rep-branch source (each mainSim_<sa> maps over this)
  tar_target(rep_index, seq_len(!!local$n_reps), iteration = "vector"),

  ## The study-area partition -- SHARED: the tiles of the LandWeb area, built once from the groups
  ## table and handed to each group's studyAreaTile_<sa>. The tables are read on the controller
  ## (deployment = "main"), so that workers use its copy, not their checkout's; format = "file"
  ## re-runs the partition when either table is edited. error = "abridge" on the partition: every
  ## group needs it, so a failure stops the run there, with its message, before other stages start.
  tar_target_raw(
    "studyAreaGroupsFile",
    "config/studyAreaGroups.csv",
    format = "file",
    deployment = "main"
  ),
  tar_target_raw(
    "studyAreaGroupPairsFile",
    "config/studyAreaGroupPairs.csv",
    format = "file",
    deployment = "main"
  ),
  tar_target_raw(
    "studyAreaGroups",
    quote(utils::read.csv(studyAreaGroupsFile, stringsAsFactors = FALSE)),
    deployment = "main"
  ),
  tar_target_raw(
    "studyAreaGroupPairs",
    quote(utils::read.csv(studyAreaGroupPairsFile, stringsAsFactors = FALSE)),
    deployment = "main"
  ),
  tar_target_raw(
    "studyAreaPartition",
    bquote({
      pkgs <- .(pkg_fingerprint(c("LandWebUtils", "spatialutils", "workflowtools")))
      part <- LandWebUtils::studyAreaPartition(
        .(local$paths$inputPath),
        LandWebUtils::LandWebCRS,
        jurisdictions = c("AB", "BC", "SK", "MB", "NT"),
        groups = studyAreaGroups,
        pairs = studyAreaGroupPairs
      )
      check_partition_groups(part, summarise_study_area_groups(studyAreaGroups))
    }),
    error = "abridge"
  ),

  ## Stage 3a: factorial -- SHARED, study-area-independent, built ONCE. Its only input,
  ## argsForFactorial, is defaulted via `factorialSize`. Split into its own target so the
  ## heavy "large" build runs ONCE and is cached by targets: iterating on dataPrep (e.g. the
  ## borealDataPrep code-235) does NOT re-run it -- the firewall sets reproducible.useCache =
  ## FALSE, so a bundled factorial would rebuild on every dataPrep run. Biomass_speciesFactorial
  ## writes its arrow datasets under outputPath (the shared-NFS `outputs` symlink) and emits the
  ## paths, which persist across the target boundary and across compute nodes.
  ## SHARED, study-area-independent -> underscore-prefixed dir at the outputs/ root (NOT nested
  ## per study area): built once with the `_factorial_` sentinel and reused across areas.
  tar_simspades(
    "factorial",
    modules = "Biomass_speciesFactorial",
    ## it runs Biomass_core inside it, so Biomass_core's code is fingerprinted too
    fingerprint_modules = "Biomass_core",
    params = p_factorial,
    paths = local$paths,
    out_dir = file.path("outputs", "_factorial"),
    log_file = file.path("outputs", "_factorial", "logs", "factorial.log"),
    plain = c("cohortDataFactorial_path", "speciesTableFactorial_path")
  ),

  ## Stage 3a': growth curves -- SHARED, study-area-independent, fitted once for every species and
  ## reused by every study area (see p_growthCurves). The fitting area, the plot data and BC's BEC
  ## zones are targets of their own, so that a change in any of them is tracked.
  tar_target_raw("growthCurvesArea", bquote({
    pkgs <- .(pkg_fingerprint(c("LandWebUtils", "reproducible", "workflowtools")))
    LandWebUtils::landweb_anpp_area(
      LandWebUtils::landweb_area(LandWebUtils::polygonClean(
        LandWebUtils::landweb_lthfc(.(local$paths$inputPath), addBack = TRUE),
        type = "LandWeb",
        minFRI = .(lthfc_minFRI)
      )),
      ecoLevel = "ecoprovince",
      destinationPath = .(local$paths$inputPath)
    )
  })),
  tar_target_raw("growthPSP", bquote({
    pkgs <- .(pkg_fingerprint(c("PSPclean", "LandWebUtils")))
    ## without the trees recorded as damaged or killed by bark beetles or defoliators: LandWeb simulates
    ## neither, and the fit would read their losses as senescence
    PSPclean::getPSP(
      PSPdataTypes = .(p_growthCurves$Biomass_speciesParameters$PSPdataTypes),
      destinationPath = .(local$paths$inputPath),
      forGMCS = FALSE,
      codesToExclude = LandWebUtils::landweb_damage_codes()
    )
  })),
  tar_target_raw("growthBECzones", bquote({
    pkgs <- .(pkg_fingerprint("LandWebUtils"))
    LandWebUtils::landweb_bec_zones(growthPSP$PSPgis, growthPSP$PSPmeasure, growthCurvesArea)
  })),
  tar_target_raw("growthSppEquiv", bquote({
    pkgs <- .(pkg_fingerprint(c("LandWebUtils", "LandR")))
    LandWebUtils::landweb_growth_sppEquiv(LandWebUtils::landweb_species_sppEquiv(LandR::sppEquivalencies_CA))
  })),
  ## the species table as Biomass_borealDataPrep builds it, one row per species
  tar_target_raw("growthSpeciesTable", bquote({
    pkgs <- .(pkg_fingerprint("LandR"))
    speciesTable <- LandR::getSpeciesTable(dPath = .(local$paths$inputPath))
    species <- LandR::prepSpeciesTable(
      speciesTable = speciesTable,
      sppEquiv = growthSppEquiv,
      areas = .(species_table_areas),
      sppEquivCol = "LandWeb"
    )
    LandR::speciesTableUpdate(species, speciesTable, growthSppEquiv, "LandWeb")
  })),
  tar_simspades(
    "growthCurves",
    modules = "Biomass_speciesParameters",
    params = p_growthCurves,
    paths = local$paths,
    out_dir = file.path("outputs", "_growthCurves"),
    log_file = file.path("outputs", "_growthCurves", "logs", "growthCurves.log"),
    ## the fits draw random starts on jittered plot data
    seed = 1L,
    objects = quote({
      factorial_files ## re-fit when the factorial's files change, not only its paths
      list(
        sppEquiv = growthSppEquiv,
        species = growthSpeciesTable,
        studyAreaANPP = growthCurvesArea,
        PSPmeasure_sppParams = growthPSP$PSPmeasure,
        PSPplot_sppParams = growthPSP$PSPplot,
        PSPgis_sppParams = growthPSP$PSPgis,
        BECzonesBC = growthBECzones,
        cohortDataFactorial_path = factorial$cohortDataFactorial_path,
        speciesTableFactorial_path = factorial$speciesTableFactorial_path
      )
    }),
    plain = "species"
  ),
  growth_traits_target(getOption("landweb.growth_traits_file", NA_character_)),
  ## growth-curve uncertainty, opt-in: an empty list unless landweb.growth_uncertainty is set
  growth_uncertainty_targets,

  ## Fire perimeters for data preparation -- SHARED, study-area-independent: the archives every
  ## dataPrep_<sa> rasterizes (fire_perimeters), downloaded and extracted once, before any of them
  ## runs, so that 30 branches do not extract them into one directory at once; after it LandR finds
  ## them verified and only reads them. Through the same LandR call as dataPrep's, on a 1 km square
  ## (LandR reads each file whole, then crops). error = "abridge" and format = "file" as for
  ## fireRecords below.
  tar_target_raw(
    "firePerimeterRecords",
    bquote({
      ## prepInputsFireYear() is forestInputs' code, re-exported by LandR; no stage fingerprint
      ## covers this plain target
      pkgs <- .(pkg_fingerprint(c("LandR", "forestInputs"))) ## re-run when either changes
      probe <- terra::rast(
        terra::ext(0, 1000, 0, 1000),
        resolution = 1000,
        crs = "EPSG:3978",
        vals = 1L
      )
      LandR::prepInputsFireYear(
        url = .(fire_perimeters$url),
        urlPre1972 = .(fire_perimeters$urlPre1972),
        destinationPath = .(fire_perimeters$dir),
        rasterToMatch = probe,
        fireField = "YEAR"
      )
      files <- list.files(
        .(fire_perimeters$dir),
        pattern = "[.](shp|shx|dbf|prj)$",
        full.names = TRUE
      )
      sort(files, method = "radix")
    }),
    format = "file",
    error = "abridge"
  ),

  ## Fire records -- SHARED, study-area-independent: the NBAC + NFDB polygons that every
  ## summaries_burn_<sa> reads, fetched into fire_records_dir once, before any of them runs
  ## (R/fire_records.R). Without it, when the records are not yet in place (a new directory, or an
  ## unstamped extraction that falls short of its archive), up to 30 branches fetch at once, and
  ## fireregimetools' lock holds the others back only while its holder runs: if the holder fails
  ## with an R error the lock goes at once and they all fetch together; if it is killed, they wait
  ## an hour first. A damaged extraction that has its stamp is read as-is by every branch, and
  ## fire_records_fetch() stops on it. error = "abridge": it has no upstream targets, so it runs
  ## first, and a failure stops the run there, with its message, before other stages start. format
  ## = "file": the summaries read these files, not this value, so their content is what re-runs the
  ## summaries when the records change.
  tar_target_raw(
    "fireRecords",
    bquote({
      ## a new NBAC release pinned in fireregimetools still needs a new fire_records_dir
      pkgs <- .(pkg_fingerprint("fireregimetools")) ## re-run when it changes
      ## the shapefiles fire_records_fetch() checks, as listed when this file is sourced: adding or
      ## removing one re-runs the checks
      shp <- .(sort(
        unlist(fire_records_sets(fire_records_dir, full.names = FALSE), use.names = FALSE),
        method = "radix"
      ))
      fire_records_fetch(.(fire_records_dir), .(historic_years))
    }),
    format = "file",
    error = "abridge"
  ),

  ## per-study-area stages, branched statically. targets flattens these nested lists. Every group
  ## (sa_all) contributes studyAreaTile/preamble/speciesData/sppList/dataPrep/speciesTraits/minRelB/
  ## speciesTables/mainSim/summaries_burn; only the tenured groups (sa_tenured) also contribute
  ## reportingPolygons/summaries_nrv. All "_<sa>"-suffixed.
  lapply(sa_all, study_area_sim_targets),
  lapply(sa_tenured, study_area_product_targets),

  ## Report 05, one PDF per study-area group, results by tenure (R/targets_reports.R): its data and
  ## its render on a worker, then the copy into reports/pdf/. Its template files are one shared target.
  report05_template_target(),
  lapply(
    sa_tenured,
    report05_targets,
    pkg_fp = pkg_fingerprint(c("LandWebUtils", "nrvtools", "spatialutils")),
    veg_leading_prop = globals$vegLeadingProportion,
    buffer_km = preamble_buffer_m / 1000
  ),

  ## Gated extended analyses (empty list unless landweb.extended_analyses is set
  ## in _local.R). targets flattens nested lists, so this splices in cleanly.
  extended_targets,

  ## Gated uploads (empty list unless landweb.upload is dry or TRUE in _local.R)
  upload_targets_list
)
