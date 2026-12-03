"""M11: scripts/check_configs.py reports config compatibility and writes nothing."""
import hashlib
import importlib.util
import os
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "scripts" / "check_configs.py"

_spec = importlib.util.spec_from_file_location("check_configs", SCRIPT)
check_configs = importlib.util.module_from_spec(_spec)
sys.modules["check_configs"] = check_configs
_spec.loader.exec_module(check_configs)

COMPLETE_RAY_BOX = """\
ray_box:
  ground_mode: global_y
  bottom_agl_m: 0.0
  x_near_m: 0.1
  height_percentile: 99.0
  height_buffer_m: 0.05
  grubbs_alpha: 0.05
  layer_thickness_m: 0.05
"""


def _git_show(rev_path: str) -> str | None:
    try:
        return subprocess.run(["git", "-C", str(ROOT), "show", rev_path], check=True,
                              capture_output=True, text=True).stdout
    except (OSError, subprocess.CalledProcessError):
        return None


def _snapshot(root: Path) -> dict:
    return {
        str(p.relative_to(root)): (p.stat().st_mtime_ns, hashlib.sha256(p.read_bytes()).hexdigest())
        for p in sorted(root.rglob("*")) if p.is_file()
    } | {"__dirs__": sorted(str(p.relative_to(root)) for p in root.rglob("*") if p.is_dir())}


def test_current_repository_configs_are_accepted():
    paths = [ROOT / "experiment_config.yaml", ROOT / "lidar_analysis" / "example_configs" / "full_experiment_config_template.yaml"]
    for p in paths:
        r = check_configs.check_config(p)
        assert r.status in {"ok", "ok+notes"}, (p, r.reason)


@pytest.mark.parametrize("rev_path", [
    "2f0f20e~1:experiment_config.yaml",
    "2f0f20e~1:lidar_analysis/example_configs/full_experiment_config_template.yaml",
])
def test_pre_2f0f20e_configs_are_reported_rejected_with_legacy_reason(tmp_path, rev_path):
    text = _git_show(rev_path)
    if text is None:
        pytest.skip("git history for 2f0f20e~1 not available")
    p = tmp_path / "experiment_config.yaml"
    p.write_text(text, encoding="utf-8")
    r = check_configs.check_config(p)
    assert r.status == "rejected"
    assert "cannot be combined with legacy FAD/PAI geometry" in r.reason


def test_partial_ray_box_is_rejected_not_completed(tmp_path):
    p = tmp_path / "experiment_config.yaml"
    p.write_text("analysis:\n  ray_box:\n    ground_mode: global_y\n    bottom_agl_m: null\n", encoding="utf-8")
    r = check_configs.check_config(p)
    assert r.status == "rejected"
    assert "ray_box geometry must be complete" in r.reason


def test_complete_ray_box_is_ok_and_legacy_only_is_ok_with_note(tmp_path):
    a = tmp_path / "a" / "experiment_config.yaml"; a.parent.mkdir()
    a.write_text("analysis:\n" + "".join("  " + l + "\n" for l in COMPLETE_RAY_BOX.splitlines()), encoding="utf-8")
    b = tmp_path / "b" / "experiment_config.yaml"; b.parent.mkdir()
    b.write_text("analysis:\n  fad_height_percentile: 99\n", encoding="utf-8")
    assert check_configs.check_config(a).status == "ok"
    rb = check_configs.check_config(b)
    assert rb.status == "ok+notes" and "fad_height_percentile" in rb.notes[0]


def test_unreadable_and_non_mapping_files(tmp_path):
    bad = tmp_path / "bad.yaml"; bad.write_text("analysis: [unclosed\n", encoding="utf-8")
    lst = tmp_path / "list.yaml"; lst.write_text("- 1\n- 2\n", encoding="utf-8")
    assert check_configs.check_config(bad).status == "unreadable"
    assert check_configs.check_config(lst).status == "unreadable"


def test_directory_discovery(tmp_path):
    (tmp_path / "Exp" / "2026_05_01").mkdir(parents=True)
    (tmp_path / "Exp" / "2026_05_01" / "experiment_config.yaml").write_text("{}\n", encoding="utf-8")
    (tmp_path / "Exp" / "2026_05_01" / "cart_config.yaml").write_text("{}\n", encoding="utf-8")
    (tmp_path / "config_templates").mkdir()
    (tmp_path / "config_templates" / "alfalfa.yml").write_text("{}\n", encoding="utf-8")
    names = sorted(p.name for p in check_configs.find_configs([tmp_path]))
    assert names == ["alfalfa.yml", "experiment_config.yaml"]


def test_cli_writes_nothing_and_sets_exit_status(tmp_path):
    good = tmp_path / "Exp" / "2026_05_01"; good.mkdir(parents=True)
    (good / "experiment_config.yaml").write_text("analysis: {}\n", encoding="utf-8")
    bad = tmp_path / "Old" / "2025_09_01"; bad.mkdir(parents=True)
    (bad / "experiment_config.yaml").write_text(
        "analysis:\n  fad_height_percentile: 99\n" + "".join("  " + l + "\n" for l in COMPLETE_RAY_BOX.splitlines()),
        encoding="utf-8")
    for p in tmp_path.rglob("*"):
        if p.is_file():
            os.chmod(p, 0o444)
    before = _snapshot(tmp_path)
    run = subprocess.run([sys.executable, str(SCRIPT), str(tmp_path), "--csv"], capture_output=True, text=True,
                         cwd=tmp_path)
    assert _snapshot(tmp_path) == before
    assert run.returncode == 1, run.stderr
    lines = run.stdout.strip().splitlines()
    assert lines[0] == "path,status,reason,notes" and len(lines) == 3
    assert "Old/2025_09_01" in [l for l in lines if ",rejected," in l][0]

    (bad / "experiment_config.yaml").chmod(0o644); (bad / "experiment_config.yaml").unlink()
    run_ok = subprocess.run([sys.executable, str(SCRIPT), str(tmp_path)], capture_output=True, text=True)
    assert run_ok.returncode == 0, run_ok.stdout + run_ok.stderr
