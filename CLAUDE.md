# LandWeb — repository conventions

Guidance for contributors and coding agents working in this repo. Keep changes consistent
with the conventions below.

## Output directory layout — **one directory per run, keyed by study area**

All simulation outputs are organized so that **multiple study areas never collide** and a human
can easily review a run's files (especially figures). This mirrors the historical `outputs_v2/`
one-dir-per-run layout.

```
outputs/
  <studyArea>/          # e.g. SprayLake/ — ALL study-area-specific outputs for a run
    preamble/           # data-prep stages, each with figures/<module>/
    speciesData/        #   (incl. the SCANFI_*.tif species layers)
    dataPrep/
    mainSim/            # per-replicate sim outputs + the burnSummaries mode="multi" outputs
      rep01/ … repNN/   # per-replicate sim outputs + figures/
      figures/{Biomass_core,LandMine,burnSummaries}/   # aggregate + burn-summary figures
      *.csv / *.tif     # burnSummaries_fireSizes_allReps.csv, meanAnnualCumulBurnMap*.tif
    postprocess/        # NRV_summary mode="multi" outputs (out_dir is mainSim; the module
      _aggregates/      #   writes its own postprocess/ subdir under the study area)
        <refCode>/replicate=repNN/part-0.parquet   # per-refCode NRV aggregates
      figures/{lm,pm,boxplots,histograms}/
    reports/            # rendered per-study-area Quarto reports (04, 05)
    logs/               # stage logs (shared storage; not the local logs/ below)
    upload/             # the files upload_<sa> sends to Drive v3/<studyArea>/ (gated, LANDWEB_UPLOAD):
                        #   report 05, figures loose + zipped, stand-age GIF, tables zip, burn
                        #   CSVs, RUN_INFO.md
  _factorial/           # SHARED, study-area-INDEPENDENT — DO NOT nest per study area (own logs/ too)
  _growthCurves/        # SHARED, study-area-INDEPENDENT growth-curve fit (every species, once)
    resamples/r001/ …   #   the fit repeated on bootstrap samples of plots (uncertainty)
    logs/               #   growth-curve fit + refit logs (shared storage)
  _extended_analyses/   # SHARED, LTHFC domain-wide analyses
  _provinces/           # SHARED, each province's tenures pooled across study areas (report 04 CSVs)
  _reference/           # shared reference layers
  _reports/             # SHARED, domain-wide Quarto reports (00-03, 06)
logs/                   # run + crew worker logs, local to each host (stage logs: <studyArea>/logs/, _factorial/logs/, _growthCurves/logs/ above)
```

### Rules (please preserve these)

- **Study-area-specific** stages (`preamble`, `speciesData`, `dataPrep`, `mainSim`, the
  `mode="multi"` summaries, rendered `reports`) write under `outputs/<studyArea>/…`.
- **Study-area-INDEPENDENT** outputs stay at the `outputs/` root with an **underscore prefix**
  (so they sort/read apart from the per-study-area run dirs):
  - `_factorial` — the `Biomass_speciesFactorial` trait table is built with a fixed
    `.studyAreaName = "_factorial_"` sentinel so it is built **once and reused across study
    areas**. Nesting it per-area would defeat that and force a costly (~2 h) rebuild per area.
  - `_extended_analyses` — LTHFC domain-wide, not per-FMA.
  - `_provinces` — each province's tenures pooled across the study-area groups
    (`provinceCsvs`, R/province_pool.R), one CSV per province.
  - `_growthCurves` — the growth-curve traits, fitted once for every species from the plots in
    the ecoprovinces touching the LandWeb area, and applied to each study area's units
    (`speciesTraits_<sa>`). `resamples/rNNN/` holds the refits on bootstrap samples of whole plots
    (`growthCurvesResampled`; logs in `outputs/_growthCurves/logs/`), which only `growthTraitsUncertainty`
    reads. The refits are opt-in (`LANDWEB_GROWTH_UNCERTAINTY=TRUE`; see `_local.R`).
- **Stage logs live under `outputs/`**, beside the stage's outputs: `outputs/<studyArea>/logs/` and
  `outputs/_factorial/logs/`, `outputs/_growthCurves/logs/` (shared storage, so every host's logs are in one place). `logs/` holds
  run and crew-worker logs; it is a separate
  local directory on each host, so don't send stage logs there. Both `outputs/` and `logs/` are git-ignored.
- **Only study-area groups that hold tenures get `postprocess/`, `reports/` and `upload/`.** The
  others (no tenure to report on) stop at `mainSim/`.
- Figures are **stage-based**: they land under each stage's `out_dir/figures/<module>/`
  (SpaDES `figurePath` follows `outputPath`), so everything for a study area is under
  `outputs/<studyArea>/…`.
- **Reference figures also get a standalone `.png`.** A figure that exists only inside a rendered
  report can't be inspected or shared without rebuilding the report, and these get passed around on
  their own. So a reference figure's producer script writes the PNG alongside its data artifacts,
  and the report renders its own copy of the same figure at render time — e.g.
  `scripts/make_sa_reference.R` → `outputs/_reference/studyAreaGroups.{gpkg,csv,png}` plus a
  report-sized copy and a paginated per-group plate, consumed by report 00's `fig-sa-groups` /
  `fig-sa-facets`. Use `ggplot2` for these (see the reporting conventions).

### Where this is wired

- The study-area groups come from `config/studyAreaGroups.csv` (`read_study_area_groups()`), or the
  subset `local$study_areas` names. `_targets.R` makes `sa_all` (every group) and `sa_tenured` (the
  groups that hold tenure units). Every group is simulated: `study_area_sim_targets(sa)` makes its
  tile, preamble, speciesData, sppList, dataPrep, speciesTraits, minRelB, speciesTables, mainSim and
  summaries_burn targets. Only the tenured groups get products: `study_area_product_targets(sa)`
  (reporting polygons, NRV summaries), report 05, report 04 and the uploads.
- Both factories pass `out_dir = file.path("outputs", sa, "<stage>")` to each study-area-specific
  `tar_simspades()` call (the branched `mainSim` uses `bquote(... .(sa) ...)` so the study area is
  baked into the per-replicate path). `_factorial`/`_extended_analyses` omit the `sa` prefix.
- `_quarto.yml` `project.output-dir` points at the shared `outputs/_reports/`; a per-study-area
  report overrides it per render with `--output-dir outputs/<studyArea>/reports`.
- The local-fallback crew controller logs to `logs/crew/`.

When adding a new output-producing stage, decide whether it is study-area-specific (→ nest
under `outputs/<studyArea>/`) or independent (→ `outputs/` root), and set `out_dir` accordingly.

## Stage invalidation — code changes re-run stages

`_targets.R` sets `options(SpaDES.targets.fingerprint = TRUE)`, so every `tar_simspades()` stage
re-runs when its **code** changes, not only its params: an md5 over each module's tracked files,
uncommitted edits included, and the commits of GitHub-installed packages in their `reqdPkgs` are
part of the stage command (`SpaDES.targets::stage_fingerprint()`). Documentation is left out of the
module md5 (`.Rmd`, `.md`, `figures/`, `tests/`, `docs/`), so a docs-only commit re-runs nothing.

- A code change to a module (any `.R` edit, comments included), or bumping a GitHub-installed
  companion package in `renv.lock`, marks every stage that uses it outdated. That includes the
  ~2 h `_factorial` stage when its modules change.
- The fingerprint reads the packages **installed** in the session that sources `_targets.R`. Run
  `tar_make()`/`tar_outdated()` only on hosts whose library matches `renv.lock` (sync first), or
  the shared `_targets` store will look outdated from that host.

## Reports — prose is written one sentence per line

Every `reports/*.qmd` keeps **one sentence per line**, with no hard wrap at a column. A reworded
sentence then shows up as a one-line diff instead of reflowing its whole paragraph, which keeps
review and `git blame` usable on prose.

`scripts/reflow_sentences.py` applies the convention (`--check` reports without writing). It leaves
code chunks, YAML, tables, captions and div fences alone, and refuses to write a file whose pandoc
AST the rewrite would change, so structure cannot break silently.

Page breaks are `{{< pagebreak >}}`, never raw `\newpage` or `\clearpage`. In PDF output,
`reports/_filters/clearpage.lua` (registered in `_quarto.yml`) makes the shortcode a `\clearpage`,
which places pending figures first. `tests/testthat/test-report-conventions.R` checks both; run it
with `Rscript-4.6.1 scripts/run-tests.R` (CI: `.github/workflows/tests.yaml`).
