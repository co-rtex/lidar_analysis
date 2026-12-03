# LiDAR Research Studio: prototype (Option D, R-first)

A working R Shiny + bslib prototype for exploring the pipeline's results: one shell, six
linked views, and session-local linked selection. **It is a proof of concept on branch
`studio-poc`, not production.** Nothing here changes the Python pipeline, Web-P1D or the offline
HTML reports (`lidar_results/*_template.html` and their JavaScript statistics).

It uses only synthetic data and the repository's three-plant fixture. Every page shows which one is
loaded: a banner on every view, captions on every figure, and a `data_origin` column in every export.

## Install and start

R packages come from conda-forge through fully pinned explicit locks, one per platform, with the same
R package versions on both (R 4.3.3, shiny 1.11.1, bslib 0.9.0, ggplot2 3.5.2, ggiraph 0.8.12,
plotly 4.11.0, DT 0.34.0, testthat 3.2.3). CRAN was not reachable from the original build machine
(proxy 403), so `renv` + CRAN was not an option there. Using a lock on Central requires approval
(see the end of this file).

| Platform | Lock | Status |
|---|---|---|
| macOS, Apple Silicon (osx-arm64) | `studio/environment/conda-osx-arm64.lock.txt` (208 packages) | verified 2026-12-03, macOS 26.6 |
| Linux x86-64 (linux-64) | `studio/environment/conda-linux-64.lock.txt` (194 packages) | verified on the original build machine |
| Intel Mac, Windows, Linux arm64 | none | not built, not tested |

All commands run from the repository root.

### macOS (Apple Silicon)

Prerequisites: [Miniforge](https://github.com/conda-forge/miniforge) (provides `mamba`/`conda`, conda-forge
only). Node ≥ 20 (required by Playwright 1.65) is needed only for the browser test.

```bash
studio/dev.sh setup     # creates conda env "lidar-studio" from the osx-arm64 lock; installs Playwright + Chromium
studio/dev.sh start     # then open http://127.0.0.1:8787  (Ctrl-C stops it)
```

The same, without the script:

```bash
mamba create -y -n lidar-studio --file studio/environment/conda-osx-arm64.lock.txt
export PATH="$HOME/miniforge3/envs/lidar-studio/bin:$PATH" LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8
Rscript -e 'shiny::runApp("studio", host = "127.0.0.1", port = 8787, launch.browser = FALSE)'
```

macOS notes:

- The env lives in Miniforge's `envs/`, outside the repository, so the working tree stays clean.
- Use `en_US.UTF-8`. `C.UTF-8`, used on Linux below, is not a macOS locale.
- The osx-arm64 lock pins the same R package versions as the Linux lock. It has more packages
  because the macOS builds pull in their own compiler-runtime and graphics libraries.
  `r-bench` is the one exception: conda-forge has no osx-arm64 build, and no Studio code uses it.
- `studio/environment/osx-arm64.pins.txt` is the solve input. Regenerate the lock from it only when
  deliberately changing versions; the commands are in that file.
- Reproducibility check: a fresh prefix built from the lock with an empty package cache downloaded
  and checksum-verified all 208 packages, and the R suite passed in it.

### Linux (x86-64)

```bash
micromamba create -y -p ./studio-env --file studio/environment/conda-linux-64.lock.txt
export PATH="$PWD/studio-env/bin:$PATH" LANG=C.UTF-8 LC_ALL=C.UTF-8
Rscript -e 'shiny::runApp("studio", host = "127.0.0.1", port = 8787, launch.browser = FALSE)'
```

`studio/dev.sh` also works on Linux: it picks the linux-64 lock and finds either an env named
`lidar-studio` or `./studio-env`.

### Development commands

`studio/dev.sh` (bash 3.2+, so macOS's built-in bash works) resolves paths from its own location,
so it can be run from any directory.

| Command | What it does |
|---|---|
| `studio/dev.sh setup` | Creates the R env from this platform's lock if it is missing, then `npm ci --prefix studio` and `playwright install chromium`. Safe to rerun. |
| `studio/dev.sh start [PORT]` | Starts the Studio (default port 8787). |
| `studio/dev.sh test` | R unit + Shiny server tests (`Rscript studio/tests/testthat.R`). |
| `studio/dev.sh e2e [URL]` | Browser end-to-end test. With no URL it starts its own Studio on port 8790 (`STUDIO_E2E_PORT`), runs the test, stops the server and reports any R warnings from the server log. With a URL it tests that running instance. |
| `studio/dev.sh check` | `test`, then `e2e`. |
| `studio/dev.sh doctor` | Shows the platform, lock, R env, package versions, Node and Playwright that would be used. |

- The R env is found from `STUDIO_ENV` (a prefix), otherwise an env named `lidar-studio` (or
  `STUDIO_ENV_NAME`) under Miniforge/Mambaforge/Miniconda/micromamba, otherwise `./studio-env`.
- E2E screenshots and the server log go to `studio/.dev-output/e2e-<timestamp>/`, which is gitignored.
  The committed walkthrough images in `studio/docs/screenshots/` are never overwritten.

Browser-test tooling: Playwright is pinned exactly (`1.65.2`) in `studio/package.json` and
`studio/package-lock.json`, and installed into `studio/node_modules/` (gitignored) with
`npm ci --prefix studio`. `studio/tests/e2e/` and `studio/bench/` both resolve it from there, so no
`NODE_PATH` is needed. Chromium goes to Playwright's per-user cache (`~/Library/Caches/ms-playwright` on
macOS).

App settings:

- `STUDIO_DATA_ROOT=/a:/b`: one or more `:`-separated folders searched for experiments laid out like
  Central's `raw_mirror`. The default is `studio/data` (synthetic + fixture only). Data are only read.
- `STUDIO_SVG_POINT_LIMIT` (default 15000): above this, the Explorer draws a static raster and the
  QC view draws only flagged and selected points.

### Regenerating data (deterministic)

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

The Python used to verify it on macOS is pinned in `studio/environment/fixture-python-requirements.txt`
(Python 3.12.16; setup commands are in the file's header). This pin set covers Studio tooling only; the
pipeline's `requirements.txt` stays unpinned. On macOS, both generators reproduced the committed
`studio/data/` byte for byte.

## Walkthrough (screenshots from the automated end-to-end run)

Captured on the Linux build machine. The macOS run shows identical data; only font hinting differs.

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

## Tests

| Suite | Command | Linux x86-64 (original build) | macOS Apple Silicon (2026-12-03) |
|---|---|---|---|
| R unit + Shiny server tests | `studio/dev.sh test` | 295 passed, 0 failed | 299 passed, 0 failed |
| End-to-end linked workflow (Playwright, headless Chromium) | `studio/dev.sh e2e` | all assertions passed | all assertions passed; 0 server warnings |
| Reproducible install | fresh prefix from the platform lock with an empty package cache, then the R suite | 194 packages installed; 295 passed | 208 packages downloaded; 299 passed |
| Data generators | rerun both, compare with committed `studio/data/` | deterministic | byte-identical |

The Linux results are from before the violin empty-state test was added (4 new assertions, see below).
The e2e command used to regenerate the walkthrough images is
`node studio/tests/e2e/linked_workflow.js http://127.0.0.1:8787 studio/docs/screenshots`.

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
- add-on empty states: the violin analysis shows a validation message when nothing is plottable,
  instead of passing an empty plot to ggplot2. Before this guard, the manual side-colour scale warned
  "No shared levels found between `names(values)` of the manual scale and the data's fill values"
  once per e2e run. That happened while the experiment changed and the previous focus date was still
  selected. The same message now appears when a trait has no finite value on the focus date. Only the
  empty state changed; computations did not.

The end-to-end run:
1. Picks the true height outlier in the Explorer (R6-P9, right side, 2026-06-18).
2. Checks it is ringed in the Field map and listed in Measurements.
3. Extends the selection to its series and checks the Time course.
4. Checks Ground truth row 109 (6_plant_9, 55.9 cm, matched).
5. Opens a second browser session and checks its selection is empty.
6. Loads the fixture.

## Benchmarks (executed; `studio/docs/benchmarks/`)

The figures below were measured on the original Linux build machine. The scripts also run on macOS:
memory is read from `/proc` on Linux and from `ps` elsewhere. Memory figures are not comparable across
platforms (after loading the normal set, the R process measured 171 MB on macOS and 70 MB on Linux), so
compare runs only within one platform.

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

- **conda-forge only**: CRAN was blocked on the original build machine. Locks exist for linux-64 and
  osx-arm64 only (see "Install and start"). `shinytest2` is not on conda-forge, so UI tests use
  `testServer` + Playwright instead.
- **Identity, trait status and units are provisional** (A1/A2/A4). Units are inferred from column-name
  suffixes.
- **Scale**: at 100k rows the Explorer's all-dates view becomes a static image (or Plotly).
  Trajectories cost about 1 s, and individual series are hidden by default. Each R process holds every
  loaded experiment (process cache), and RSS grows to about 1.4 GB with three sessions at 100k.
- Plotly is wired for the Explorer scatter only. In the QC flags table, clicking rows adds to the
  selection; it does not remove. ggiraph does not send an event for an empty lasso, so clearing is done with
  "Clear selection".
- Config comparability across dates is shown (A/B groups and differences), not judged (A6).
- Platforms: tested on Linux x86-64 and on macOS 26 / Apple Silicon (R and e2e suites, install from
  lock, data generators). Not tested on Windows, Intel Macs or Linux arm64, with real Central data, or with
  multiple concurrent users on one server.

## Approvals and decisions still open (for Matt)

- A1/A2: observation, target and series identity; whether side is part of the target.
- A4: trait status (approved/experimental) and units.
- A6: which config differences make dates non-comparable.
- M3/M4: ray_box defaults for new editor documents; editor handling of partial ray_box. See
  `docs/compat/M3_M4_investigation.md` on branch `compat-remediation`.
- M2: blocked on M3 (branch `compat-m2-validate-saved`).
- Deployment: installing the conda lock on Central, port/proxy, and access control. Not done.

## Branches (status as of 2026-12-03)

All three branches are pushed to the development fork `co-rtex/lidar_analysis`. None has been merged,
and nothing has been opened against upstream `Msiebers/lidar_analysis`, whose `main` is still 2f0f20e.

| Branch | Base | Content | Status |
|---|---|---|---|
| `studio-poc` | 2f0f20e | this prototype (all changes under `studio/`) | on the fork; under review |
| `compat-remediation` | 2f0f20e | M1, M5, M6, M7, M11 + M3/M4 notes; separate from the prototype | on the fork; full pytest suite passes (644 passed, 2 skipped) |
| `compat-m2-validate-saved` | `compat-remediation` @ M5 (d30a339) | M2 (604a4cc) | on the fork; experimental, do not merge (blocked on M3) |

On `main` and `studio-poc`, which contain no compat fixes, the Python suite has 4 failures. They are
existing upstream failures in `tests/webapp/` (config editor: saved-file parity, ray_box flattening, UI
metadata coverage), not platform issues, and `compat-remediation` fixes all of them.
`studio-poc` does not touch Python code.
