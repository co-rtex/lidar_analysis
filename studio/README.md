# LiDAR Research Studio: prototype (Option D, R-first)

A working R Shiny + bslib prototype for exploring the pipeline's results: one shell, six
linked views, and session-local linked selection. **It is a proof of concept on branch
`studio-poc`, not production.** Nothing here changes the Python pipeline, Web-P1D or the offline
HTML reports (`lidar_results/*_template.html` and their JavaScript statistics).

It uses only synthetic data and the repository's three-plant fixture. Every page shows which one is
loaded: a banner on every view, captions on every figure, and a `data_origin` column in every export.

## Install and start

R packages come from conda-forge through a fully pinned explicit lock (194 packages, R 4.3.3,
shiny 1.11.1, bslib 0.9.0, ggplot2 3.5.2, ggiraph 0.8.12, plotly 4.11.0, DT 0.34.0, testthat 3.2.3).
CRAN was not reachable from the build machine (proxy 403), so `renv` + CRAN was not an option here.
The same lock can be used on Central, but that requires approval (see the end of this file).

```bash
micromamba create -y -p ./studio-env --file studio/environment/conda-linux-64.lock.txt
```

```bash
export PATH="$PWD/studio-env/bin:$PATH" LANG=C.UTF-8 LC_ALL=C.UTF-8
```

```bash
Rscript -e 'shiny::runApp("studio", host = "127.0.0.1", port = 8787, launch.browser = FALSE)'
```

Then open http://127.0.0.1:8787. All commands run from the repository root.

- `STUDIO_DATA_ROOT=/a:/b`: one or more `:`-separated folders searched for experiments laid out like
  Central's `raw_mirror`. The default is `studio/data` (synthetic + fixture only). Data are only read.
- `STUDIO_SVG_POINT_LIMIT` (default 15000): above this, the Explorer draws a static raster and the
  QC view draws only flagged and selected points.

To regenerate data (deterministic):

```bash
Rscript studio/data-raw/make_synthetic.R
```

```bash
Rscript studio/data-raw/make_synthetic.R --scale studio/bench/data
```

```bash
PYTHON=/path/to/python bash studio/data-raw/make_fixture_dataset.sh
```

The fixture script runs the **unchanged** Python pipeline on `lidar_analysis/example_data/2026_04_28_1`.
Its calibration is assumed (the example has no `cart_config.yaml`), so its values check the
schema, not the science.

## Walkthrough (screenshots from the automated end-to-end run)

| | |
|---|---|
| ![Overview](docs/screenshots/01_overview.png) | **Overview**: dataset counts, dates (click a date to make it the focus date), config differences between dates (grouped A/B…), data issues, and trait list with units and "status not set (awaiting approval)". |
| ![Explorer](docs/screenshots/02_explorer_selected.png) | **Explorer**: scatter, histogram or box; any trait on X/Y; grouping; focus date or all dates in scope. Clicking or lassoing points selects **observations**. The stats table uses the same quantiles, SD, CV and Tukey fences as the HTML report. Exports: filtered CSV with provenance and `studio_selected`/`studio_outlier_flag`, and PNG/SVG/PDF figures. |
| ![Field map](docs/screenshots/03_field_map_selected.png) | **Field map**: row × position tiles split into left and right halves, coloured by trait or QC status. Missing and unmapped targets have their own tables; duplicates are stacked, not merged. The outlier selected in the Explorer is ringed here. |
| ![Measurements](docs/screenshots/04_measurements.png) | **Selection bar**: "Measurements" lists every selected row. "Extend to whole series" adds the same target + side on all dates. Selection is per browser session. |
| ![Time course](docs/screenshots/05_time_course_selected.png) | **Time course**: group trends (each side counted), individual series (target + side) that never bridge gaps, a cohort choice, a per-date state table for selected series, and paired date comparison that excludes and counts ambiguous series. |
| ![Ground truth](docs/screenshots/06_ground_truth_selected.png) | **Ground truth**: reference on X, LiDAR on Y. The association mode is scored and chosen explicitly; ambiguous records are excluded and listed, never resolved; a date mismatch must be opted into. Fits are per side and pooled (the pooled fit is the report's). Paired CSV carries provenance. |
| ![QC](docs/screenshots/07_qc.png) | **QC**: coverage per date (expected two sides kept apart from identity duplicates), per-observation flags (outlier/missing/non-finite/duplicate/unmapped; **flags only, nothing removed**), paired-pass balance, processing state. |
| ![Analyses](docs/screenshots/08_analyses_violin.png) | **Analyses**: add-on analyses, here "Violin by row", linked to the same selection. |
| ![Fixture](docs/screenshots/09_fixture_overview.png) | The real three-plant fixture loaded through the same code path. |

## Adding an analysis without touching the core app

Drop one file into `studio/analyses/`. `studio/analyses/violin_by_row.R` is the complete example
(about 50 lines):

```r
register_analysis(
  id = "violin_by_row", title = "Violin by row", description = "...",
  controls = function(ns, ctx) shiny::tagList(...),   # inputs, namespaced
  compute  = function(obs, input, ctx) list(...),      # pure R on the filtered observations
  plot     = function(res, input, ctx) ggplot(...),    # use data_id = .obs_id for linked selection
  table    = function(res) data.frame(...))            # optional
```

The Analyses tab gives it the current filters, focus date, trait and selection. Points drawn with
`data_id = .obs_id` join the shared selection automatically. `app.R` and the modules were not
edited to add the violin analysis.

## Design notes

- **Layout.** Non-reactive, tested functions live in `studio/R/` (identity, loading, stats, QC, time course,
  ground truth, export, plots). Shiny modules in `studio/modules/` only wire inputs to them.
  This keeps a later R package extraction mechanical, but none was extracted.
- **Identity (provisional adapter, `R/identity.R`).** An observation is
  experiment|date|scan_name|scan_number|plot|side. Repeats get `#2` and are counted, never merged.
  A target is experiment|row|position parsed from `target_id`. A series is target|side.
  These definitions await approval (A1/A2).
- **No silent aggregation.** Trends say they count observations. Paired comparisons exclude
  duplicates and count them. Ground-truth associations with more than one candidate are excluded
  and listed.
- **Statistics parity with the reports.** `calc`, `pairCorrelation`, the regression, `pointBalance`
  and `pairedPassCoverage` are ported to R. `tests/testthat/test-js-agreement.R` extracts the
  original functions from `lidar_results/within_day_template.html`, runs them in Node, and
  compares the results on the same inputs. The report's JavaScript was not removed or modified.
- **ggiraph vs Plotly.** ggiraph is the default: the same ggplot object gives the screen,
  PNG/SVG/PDF and the linked selection, and selection maps cleanly to `.obs_id`. Plotly is offered
  for the Explorer scatter only. It scales better past about 15k points (WebGL), but its figures
  don't match the ggplot exports and selection needs separate event plumbing.
- **Styling.** A restrained palette checked for colour-vision deficiency (sides are blue circle /
  orange triangle; one-hue sequential scale; "not observed" is neutral grey). Selection is shown as a
  dark ring, and everything else fades.

## Tests (all executed in this environment)

| Suite | Command | Result |
|---|---|---|
| R unit + Shiny server tests | `Rscript studio/tests/testthat.R` | 295 passed, 0 failed |
| End-to-end linked workflow (Playwright, headless Chromium) | `node studio/tests/e2e/linked_workflow.js http://127.0.0.1:8787 studio/docs/screenshots` | all assertions passed |
| Reproducible install | fresh prefix from the lock with an empty package cache, then the R suite | 194 packages installed; 295 passed |

The R tests cover:
- missing, `nan` and `inf` values, kept distinct and written back unchanged in CSV
- duplicate keys
- sides
- ambiguous ground-truth mappings and ambiguous paired series
- JavaScript numerical agreement
- linked-selection merge rules
- selection propagation and isolation between two sessions (`shiny::testServer`)
- filtered-CSV provenance
- generator determinism

The end-to-end run:
1. Picks the true height outlier in the Explorer (R6-P9, right side, 2026-06-18).
2. Checks it is ringed in the Field map and listed in Measurements.
3. Extends the selection to its series and checks the Time course.
4. Checks Ground truth row 109 (6_plant_9, 55.9 cm, matched).
5. Opens a second browser session and checks its selection is empty.
6. Loads the fixture.

## Benchmarks (executed; `studio/docs/benchmarks/`)

Datasets: the normal synthetic set has 1,596 rows, 6 dates and 13 traits. The scale set has 100,450 rows, 25 dates and 32 traits.

**Server only** (`Rscript studio/bench/bench_server.R`, median of 3–5):

| | normal | 100k |
|---|---|---|
| load experiment | 0.25 s | 2.65 s |
| observations in memory | 1.1 MB | 78 MB |
| R process RSS after load | 70 MB | 298 MB |
| focus-date scatter SVG payload | 132 KB | 1,879 KB |
| coverage by date | 11 ms | 391 ms |
| trajectory segments | 7 ms | 964 ms |
| plot build (scatter / field map / trends) | 213 / 153 / 157 ms | 255 / 326 / 228 ms |

**Browser, end to end** (`node studio/bench/bench_browser.js <url> <label> <pid>`; from the user action to the result on screen, median of 3):

| | normal | 100k |
|---|---|---|
| first load to Overview | 1,553 ms | 2,360 ms |
| Explorer (focus date) | 387 ms | 771 ms |
| click a point → selection bar | 295 ms | 834 ms |
| Field map tab | 441 ms | 975 ms |
| Time course tab | 596 ms | 1,021 ms |
| QC tab | 874 ms | 2,431 ms |
| Explorer, all dates | 463 ms (SVG) | 3,046 ms (static raster) |
| Plotly, all dates | 946 ms | 4,028 ms |
| browser JS heap | 43 MB | 133 MB |
| R server RSS after 3 sessions | ~310 MB | 1.3–1.45 GB |

## Limitations

- **CRAN blocked here**: the environment is conda-forge only. The lock is linux-64 only. `shinytest2` is not
  on conda-forge, so UI tests use `testServer` + Playwright instead.
- **Identity, trait status and units are provisional** (A1/A2/A4). Units are inferred from column-name
  suffixes.
- **Scale**: at 100k rows the Explorer's all-dates view becomes a static image (or Plotly).
  Trajectories cost about 1 s, and individual series are hidden by default. Each R process holds every
  loaded experiment (process cache), and RSS grows to about 1.4 GB with three sessions at 100k.
- Plotly is wired for the Explorer scatter only. In the QC flags table, clicking rows adds to the
  selection; it does not remove. ggiraph does not send an event for an empty lasso, so clearing is done with
  "Clear selection".
- Config comparability across dates is shown (A/B groups and differences), not judged (A6).
- Not tested: real Central data, multiple concurrent users on one server, Windows/macOS.

## Approvals and decisions still open (for Matt)

- A1/A2: observation, target and series identity; whether side is part of the target.
- A4: trait status (approved/experimental) and units.
- A6: which config differences make dates non-comparable.
- M3/M4: ray_box defaults for new editor documents; editor handling of partial ray_box. See
  `docs/compat/M3_M4_investigation.md` on branch `compat-remediation`.
- M2: blocked on M3 (branch `compat-m2-validate-saved`).
- Deployment: installing the conda lock on Central, port/proxy, and access control. Not done.

## Branches (local only, nothing pushed or merged)

| Branch | Base | Content |
|---|---|---|
| `studio-poc` | 2f0f20e | this prototype (all changes under `studio/`) |
| `compat-remediation` | 2f0f20e | M1, M5, M6, M7, M11 + M3/M4 notes; separate from the prototype |
| `compat-m2-validate-saved` | `compat-remediation` @ M5 (d30a339) | M2 (604a4cc), blocked on M3 |
