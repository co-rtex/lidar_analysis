#!/usr/bin/env python3
"""Read-only compatibility check for experiment configs (M11).

Reports, for each experiment config, whether the current pipeline would accept it.
It parses each file and runs the same steps the Central runner uses
(extract_analysis_cfg -> build_config, plus resolve_parallel_scans), then prints one
line per file:

  ok         build_config accepts it
  ok+notes   accepted, with notes (legacy FAD/PAI geometry keys, deprecation warnings)
  rejected   build_config raises; the reason is its error message (e.g. B11: a
             pre-2f0f20e config that combines ray_box with legacy FAD/PAI geometry,
             or an incomplete ray_box)
  unreadable not valid YAML, or not a mapping

This tool never writes, renames or deletes anything: files are only opened for
reading and results go to stdout. It does not change or fix any config.

Usage:
  python3 scripts/check_configs.py PATH [PATH ...] [--csv]

A PATH may be a file or a directory. Directories are searched recursively for files
named experiment_config.yaml, and for any *.yaml/*.yml inside a directory named
config_templates or example_configs. Exit status is 1 if any file is rejected or
unreadable, else 0.
"""
from __future__ import annotations

import argparse
import csv
import sys
import warnings
from dataclasses import dataclass, field
from pathlib import Path

import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from lidar_analysis.central_runner import (  # noqa: E402
    build_config,
    extract_analysis_cfg,
    resolve_parallel_scans,
)

TEMPLATE_DIR_NAMES = {"config_templates", "example_configs"}
LEGACY_GEOMETRY_PREFIXES = ("fad_", "pai_")
LEGACY_GEOMETRY_SUFFIXES = (
    "height_percentile", "x_near_m", "y_min_m", "height_buffer_m", "grubbs_alpha",
    "layer_thickness_m",
)


@dataclass
class ConfigCheck:
    path: Path
    status: str
    reason: str = ""
    notes: list[str] = field(default_factory=list)


def find_configs(paths: list[Path]) -> list[Path]:
    found: list[Path] = []
    for p in paths:
        if p.is_file():
            found.append(p)
        elif p.is_dir():
            for f in sorted(p.rglob("*")):
                if not f.is_file():
                    continue
                if f.name == "experiment_config.yaml":
                    found.append(f)
                elif f.suffix in {".yaml", ".yml"} and TEMPLATE_DIR_NAMES.intersection(f.parent.parts):
                    found.append(f)
    seen, out = set(), []
    for f in found:
        key = f.resolve()
        if key not in seen:
            seen.add(key)
            out.append(f)
    return out


def _legacy_geometry_keys(analysis: dict) -> list[str]:
    return sorted(
        k for k in analysis
        if k.startswith(LEGACY_GEOMETRY_PREFIXES) and k.endswith(LEGACY_GEOMETRY_SUFFIXES)
    )


def check_config(path: Path) -> ConfigCheck:
    try:
        with open(path, "r", encoding="utf-8") as fh:
            data = yaml.safe_load(fh)
    except (OSError, UnicodeDecodeError, yaml.YAMLError) as exc:
        return ConfigCheck(path, "unreadable", f"{type(exc).__name__}: {exc}".splitlines()[0])
    if data is None:
        data = {}
    if not isinstance(data, dict):
        return ConfigCheck(path, "unreadable", f"top level is {type(data).__name__}, not a mapping")

    analysis = extract_analysis_cfg(data)
    notes: list[str] = []
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        try:
            resolve_parallel_scans(data)
            # data_dir/cart_id are placeholders: build_config only stores them.
            build_config(analysis, False, cart_id="config-check", data_dir=path.parent)
        except Exception as exc:  # report every rejection, whatever its type
            return ConfigCheck(path, "rejected", f"{type(exc).__name__}: {exc}")
    legacy = _legacy_geometry_keys(analysis)
    if legacy:
        notes.append("uses legacy FAD/PAI geometry keys: " + ", ".join(legacy))
    notes.extend(sorted({str(w.message) for w in caught}))
    return ConfigCheck(path, "ok+notes" if notes else "ok", notes=notes)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Read-only check: does the current pipeline accept these configs?")
    ap.add_argument("paths", nargs="+", type=Path, help="config files or directories to search")
    ap.add_argument("--csv", action="store_true", help="print CSV to stdout instead of a text listing")
    args = ap.parse_args(argv)

    missing = [p for p in args.paths if not p.exists()]
    for p in missing:
        print(f"not found: {p}", file=sys.stderr)
    results = [check_config(p) for p in find_configs([p for p in args.paths if p.exists()])]

    if args.csv:
        w = csv.writer(sys.stdout)
        w.writerow(["path", "status", "reason", "notes"])
        for r in results:
            w.writerow([str(r.path), r.status, r.reason, " | ".join(r.notes)])
    else:
        for r in results:
            detail = r.reason or " | ".join(r.notes)
            print(f"{r.status:<10}  {r.path}" + (f"\n            {detail}" if detail else ""))
        counts = {s: sum(r.status == s for r in results) for s in ("ok", "ok+notes", "rejected", "unreadable")}
        print(f"\n{len(results)} config(s): " + ", ".join(f"{n} {s}" for s, n in counts.items()))
    return 1 if missing or any(r.status in {"rejected", "unreadable"} for r in results) else 0


if __name__ == "__main__":
    sys.exit(main())
