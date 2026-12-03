# EXPERIMENTAL: DO NOT MERGE (branch `compat-m2-validate-saved`)

This branch holds a proposed fix for **M2** (validate the analysis section exactly as it
would be saved). It is **blocked on the M3 decision** and must not be merged.

- Branch base: `compat-remediation` at d30a339 (M1 + M5), which is on top of `main` at 2f0f20e.
  It does not contain M6, M7, M11 or the M3/M4 notes from `compat-remediation`.
- M2 commit: 604a4cc.
- **Known failing tests (expected until M3 is decided): 4 failed, 631 passed, 1 skipped:**
  - `tests/webapp/test_experiment_document.py::test_new_document_is_itself_valid`
  - `tests/webapp/test_experiment_document.py::test_document_validation_catches_invalid_processing_block`
  - `tests/webapp/test_app_pipeline.py::test_added_op_appears_in_the_rendered_yaml_and_still_validates`
  - `tests/webapp/test_app_save.py::test_saving_an_invalid_document_is_allowed_but_reported`

Why they fail: M2 now validates what is actually written. A new editor document is written
with a partial `ray_box` (`ground_mode: global_y` plus six nulls), and the pipeline's
`build_config` rejects that. The old validation hid this. The tests are correct to fail. The fix
belongs in M3 (a decision on defaults for new documents), not in these tests.

See `docs/compat/M3_M4_investigation.md` on branch `compat-remediation` for the options.
