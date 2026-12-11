# _local.R -- per-user/host knobs for the targets pipeline.
#
# Sourced FIRST in `_targets.R`, BEFORE tar_source(), so values read at pipeline
# DEFINITION time are set. Crew workers do NOT source this file: anything needed
# at RUN time inside a worker must be passed explicitly into a target (or set in
# .Rprofile). Do not set the same value in two places.

local <- list(
  ## Study areas = ecoregion GROUPS from the LandWebUtils crosswalk (build_studyarea_crosswalk /
  ## studyAreaCrosswalk.rds): each unions the v10 FMA/TSA/FML tenure polygons within one ecoregion
  ## so studyAreaANPP captures enough PSP data -- a lone small FMA (e.g. Edson) starved
  ## Biomass_speciesParameters. mainSim branches over rep_index (pattern = map(rep_index)).
  ## Bring groups in incrementally during development.
  ## all 18 groups, largest first so the longest replicates are ready to dispatch early; mainSim only
  ## for now (10-23; postprocess waits on an NRV_summary figure fix)
  ## 2026-12-11: the three Ontario-only groups removed (no Ontario partners; user)
  study_areas = c(
    "ChurchillRiverUpland", "NorthernAlbertaUplands", "WesternAlbertaUpland", "ClearHillsUpland",
    "MidBorealUplands", "WabascaLowland", "CentralCanadianRockyMountains", "HayRiverLowland",
    "InterlakePlain", "WesternContinentalRanges", "MidBorealLowland", "PeaceLowland",
    "NorthernContinentalDivide", "SlaveRiverLowland", "WesternBoreal"
  ),
  ## ALL 18 groups, largest -> smallest by pixel count (~0.04-1.85 Mpix @240m). Uncomment (or
  ## subset) to scale up; keep the single-area line above active while testing:
  # study_areas = c(
  #   "ChurchillRiverUpland", "NorthernAlbertaUplands", "WesternAlbertaUpland", "ClearHillsUpland",
  #   "MidBorealUplands", "WabascaLowland", "CentralCanadianRockyMountains", "LacSeulUpland",
  #   "HayRiverLowland", "LakeoftheWoods", "InterlakePlain", "WesternContinentalRanges",
  #   "MidBorealLowland", "PeaceLowland", "NorthernContinentalDivide", "BigTroutLake",
  #   "SlaveRiverLowland", "WesternBoreal"
  # ),
  ## 50 reps (user, 2026-11-25): successive NRV snapshots within a rep are strongly correlated, so
  ## 15 reps gave only ~18-31 effective samples per area for leading-type shares; 50 give ~59-104
  ## (outputs/_extended_analyses/nrv_autocorrelation/). The terra per-worker cap is sized by
  ## `local_workers` per node, not by n_reps.
  n_reps = 50L,

  ## SpaDES paths. Heavy IO belongs on docker-visible NVMe scratch, not /home or NFS.
  ## `inputs` and `outputs` are symlinks into the shared NFS project directory, so
  ## inputPath(sim) reports the resolved NFS path; scratch is node-local (scratchPath).
  paths = list(
    modulePath = "modules",
    inputPath = "inputs",
    outputPath = "outputs",
    ## FIXED (deterministic) compute-node NVMe scratch base, NOT file.path(tempdir(), ...): tempdir()
    ## changes every R session, baking a fresh path into every tar_simspades command and invalidating
    ## the WHOLE pipeline each run. The nodes have dedicated /mnt/scratch; run_simspades isolates +
    ## cleans up a per-run subdir under this base after each phase. (The control node has no
    ## /mnt/scratch but runs no modules, so it never uses this.)
    scratchPath = file.path("/mnt/scratch", Sys.info()[["user"]], "LandWeb")
  ),

  ## within-rep data.table threads (pinned per worker; workers don't source this file)
  dt_threads = 2L,

  ## crew workers for the LOCAL fallback controller (used when tar_make runs directly on a
  ## compute node, i.e. no _hosts.R). Sized >= n_reps so all mainSim branches run in ONE wave.
  ## The 8-wide one-wave run previously OOM-crashed in LandMine fire-spread because terra's
  ## per-process memfrac let concurrent workers collectively exceed RAM; now safe because
  ## tar_simspades caps terra memory at mem_frac * node RAM / local_workers (SpaDES.targets
  ## reads SpaDES.targets.mem_workers, set from this value in _targets.R). Capped by
  ## availableCores; ignored on the control node (crew.ssh across _hosts.R nodes).
  ##
  ## This is workers-per-node, so the right value depends on where tar_make runs: 8 matched
  ## the per-node crew.ssh cap when the controller fanned 15 reps across two nodes. Running
  ## node-hosted on a single large node instead, 15 puts every rep in one wave and sizes the
  ## terra cap to match (mem_frac * node RAM / 15). It is baked into the mainSim command hash
  ## (mem_workers below), so changing it invalidates mainSim -- and only mainSim.
  local_workers = 15L,

  ## raster resolution / pixel size (m); LandWeb default 240 (also supports 120)
  ## TODO: evaluate whether running at 120 m is an improvement and practical
  ## (output quality vs ~4x RAM/scratch/runtime). Must be applied GLOBALLY (all
  ## study areas at the same resolution) so results are comparable -- an
  ## all-or-nothing fleet-wide choice, not per-area.
  res = 240L,

  ## simulation length (years)
  sim_end = 1000L
)

## Gated "extended analyses" -- opt-in, OFF by default. When TRUE, the pipeline
## adds the SCANFI study-area vegetation summary (a cache-aware, pre-seeded
## format="file" target -- it does NOT re-run the multi-hour domain scan) and its
## Quarto report. Workers do not source this file, so the gate (and the quarto
## inspection in tar_quarto) only fires on the control node. Enable for a single
## run via the LANDWEB_EXTENDED_ANALYSES env var, or flip the default below.
options(
  landweb.extended_analyses = isTRUE(as.logical(Sys.getenv("LANDWEB_EXTENDED_ANALYSES", "FALSE")))
)

## Opt-in growth-curve uncertainty -- OFF by default. When TRUE, the pipeline adds the refits of the
## shared growth-curve fit on bootstrap samples of plots (~1 h and ~80 GB each) and their summary,
## growthTraitsUncertainty. Build them on their own: LANDWEB_GROWTH_UNCERTAINTY=TRUE and
## tar_make(names = growthTraitsUncertainty). Read on the control node only, like the gate above.
options(
  landweb.growth_uncertainty = isTRUE(as.logical(Sys.getenv("LANDWEB_GROWTH_UNCERTAINTY", "FALSE")))
)

## Opt-in uploads to the "LandWeb Results" shared drive -- OFF by default. LANDWEB_UPLOAD=dry builds
## each study area's bundle in outputs/<sa>/upload/ and plans its upload without writing to Drive;
## LANDWEB_UPLOAD=TRUE uploads. Run them on their own, on a finished run (R/targets_upload.R):
## tar_make(names = tidyselect::starts_with("upload"), shortcut = TRUE). Read on the control node
## only, like the gates above.
options(landweb.upload = Sys.getenv("LANDWEB_UPLOAD", "FALSE"))

## Optional growth-trait table -- unset by default. LANDWEB_GROWTH_TRAITS_FILE names a CSV of the shared
## fit's traits (target growthTraits' columns) that replaces the fit's own, for a test run with traits
## estimated another way; the fit itself is not re-run. Read on the control node only, like the gates above.
options(
  landweb.growth_traits_file = if (nzchar(Sys.getenv("LANDWEB_GROWTH_TRAITS_FILE"))) {
    Sys.getenv("LANDWEB_GROWTH_TRAITS_FILE")
  } else {
    NA_character_
  }
)
