# M3 / M4 investigation: partial `ray_box` from the config editor

Status: **investigation only. No defaults, validation rules or editor behaviour were changed.**
These notes list options for Matt to decide. Branch `compat-remediation`, base 2f0f20e.

## The contract today (2f0f20e)

`central_runner.build_config` treats `ray_box` geometry as all-or-nothing:

- If **any** of the seven geometry keys (`ground_mode`, `bottom_agl_m`, `x_near_m`,
  `height_percentile`, `height_buffer_m`, `grubbs_alpha`, `layer_thickness_m`) is present
  under `ray_box:`, then all seven must be present and non-null. Otherwise the config is rejected with
  "ray_box geometry must be complete".
- Complete `ray_box` geometry cannot be combined with legacy `fad_*` / `pai_*` geometry
  keys (B11; `scripts/check_configs.py` reports these).
- With **no** geometry keys, the pipeline uses legacy geometry. `pipeline_core._ray_box_bottom_m`,
  `_ray_box_x_near_m` and `_ray_box_value` fall back to `fad_*` when `run_fad` or `run_mta`
  is set, and to `pai_*` otherwise. `ground_mode` falls back to `global_y`.

## M3: a new editor document saves a config the pipeline rejects

Reproduced (Python, compat worktree):

```python
from lidar_analysis.webapp import experiment_document as ed
ed.render_document_yaml(ed.new_document("X"))
# analysis.ray_box = {ground_mode: global_y, bottom_agl_m: null, x_near_m: null,
#   height_percentile: null, height_buffer_m: null, grubbs_alpha: null,
#   layer_thickness_m: null, diagnostic: false}
# build_config -> ValueError: ray_box geometry must be complete; missing: bottom_agl_m, ...
```

Cause: `default_analysis_yaml_dict()` comes from the `AnalysisConfig` dataclass, where
`ray_box_ground_mode = "global_y"` and the other six fields are `None`.
`config_service.from_ui_representation` then nests every `ray_box_*` field that is present,
nulls included, under `ray_box:`.

Opening and re-saving existing configs is **not** affected. `experiment_config.yaml` and the full
template (complete `ray_box`) and `premerge_pai_biomass.yaml` (no `ray_box`, legacy keys)
all re-render and are accepted by `build_config`.

Why "omit nulls" alone is not enough: dropping the six `None` values still leaves
`ground_mode: global_y` under `ray_box:`. That is a geometry key, so the config is still a partial
`ray_box` and is still rejected.

M2 (validate the document as saved) is blocked on this. Once M2 validates what is
actually written, four existing tests that build a new document fail, because that
document is invalid as saved (see branch `compat-m2-validate-saved`, commit 42f3ca3).

### Options (decision needed)

| | Change | Effect on a new experiment | Risk |
|---|---|---|---|
| **M3-A** | When nesting, omit the whole geometry group if all six numeric values are `None` and `ground_mode` is the dataclass default. Keep `ray_box.diagnostic`. | Same as a hand-written config with no `ray_box`: legacy geometry (`fad_*` or `pai_*`, chosen by run flags), `global_y`. | Small and local to `config_service`. New experiments keep **legacy** geometry, which may not be what Matt wants for new work. |
| **M3-B** | Seed `new_document` with a complete `ray_box` (for example the values in `experiment_config.yaml` or the template). | New experiments use the shared ray box. | Changes a scientific processing default for new experiments. Needs Matt's choice of values. |
| **M3-C** | Relax `build_config` so `ground_mode` alone (other six null) counts as "not configured". | As M3-A. | Changes the validation contract that M5's tests now pin. It also accepts hand-written partial blocks that are rejected today. |

Recommendation: decide first whether new experiments should start on legacy geometry or on
`ray_box` geometry (a scientific default, so Matt's call). Then use M3-A for legacy, or
M3-B with approved values for `ray_box`. Avoid M3-C. Either choice unblocks M2.

## M4: the editor cannot undo a partial `ray_box`

Reproduced on `premerge_pai_biomass.yaml`, a legacy-geometry config that is accepted as loaded:

| Step (form submit) | Saved `ray_box` | `build_config` |
|---|---|---|
| loaded | absent | accepted |
| set `bottom_agl_m = 0.1` | `{bottom_agl_m: 0.1}` | **rejected** (partial) |
| clear `bottom_agl_m` | `{bottom_agl_m: null}` | **rejected**: clearing writes `None` and keeps the key |
| set `ground_mode = global_y` | `{ground_mode: global_y, bottom_agl_m: null}` | rejected |
| clear `ground_mode` | unchanged | form error: "Ray-box ground mode is required and cannot be left blank" |

Cause: `form_handling.resolve_submitted` turns a blank submission for a set optional field
into `(changed=True, value=None)`. `apply_field_form` then stores `None` rather than removing the key.
`ray_box_ground_mode` is a non-Optional `str`, so it is marked required and can never be
cleared. Once any `ray_box` field is touched, the only way back to an accepted config is to edit
the YAML by hand.

A complete `ray_box` entered in the form would still be rejected for this file, because
it keeps its legacy `fad_*`/`pai_*` keys (B11). The editor has no way to migrate a legacy
config to `ray_box` geometry.

### Options (decision needed)

- **M4-A**: Clearing an optional field removes the key instead of storing `None`. This is generic,
  but alone it doesn't help `ground_mode`.
- **M4-B**: Treat `ray_box` geometry as one group in the editor ("not set (legacy geometry)" vs
  "set: all seven values"). Add an explicit "remove ray_box geometry" action, and an explicit
  migration that removes the legacy `fad_*`/`pai_*` geometry keys and shows which values change.
- **M4-C**: On form apply, refuse a change that would leave a partial `ray_box`, and say why
  (prevent rather than repair).

These options change the editor (GUI code), which this task did not authorise. They also touch the
legacy-to-`ray_box` migration, which must not silently drop legacy geometry. Suggested order
once approved: M4-C (stops new invalid files), then M4-B.

## Related item noticed while verifying M7 (not changed)

`lidar_results/time_course_summary.R` stops with "Duplicate result for <date>, row R plant P"
when the within-day `results.csv` has both a left and a right row for the same target on one
date: its duplicate check (L93-97) keys on date + row + position, not side. Seen with the Studio's
synthetic two-sided dataset; whether real Central within-day output ever has one row per side
was not checked here. If it does, such datasets cannot get a time-course report without
dropping a side first. Whether side should be part of the time-course key is a
target-identity decision (A1/A2).
