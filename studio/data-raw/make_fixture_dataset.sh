#!/usr/bin/env bash
# Rebuilds studio/data/fixture/ by running the UNCHANGED Python pipeline on the repository's
# three-plant example (lidar_analysis/example_data/2026_04_28_1).
#
# The example has no cart_config.yaml, so calibration below is ASSUMED. The resulting trait
# values are useful for checking the real results.csv schema, not as research measurements.
#
# Usage (from the repository root):  PYTHON=/path/to/python bash studio/data-raw/make_fixture_dataset.sh
set -euo pipefail
REPO="$(cd "$(dirname "$0")/../.." && pwd)"
PY="${PYTHON:-python3}"
EXP="FIXTURE_Vetch_2026"
DATE="2026_04_28"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

mkdir -p "$TMP/in" "$TMP/work" "$TMP/out"
cp "$REPO"/lidar_analysis/example_data/2026_04_28_1/*.csv "$TMP/in/"
cp -r "$REPO"/lidar_analysis/example_data/2026_04_28_1/markers "$TMP/in/"
cat > "$TMP/in/cart_config.yaml" <<'YAML'
# ASSUMED calibration for the repository fixture (no real cart_config.yaml is shipped).
cart_id: fixture_assumed
m_per_click: 0.0001
lidar_height_m: 1.0
lidar_wheel_offset_m: 0.0
YAML

PYTHONPATH="$REPO" "$PY" -m lidar_analysis.run_experiment_date \
  --experiment "$EXP" --date "$DATE" \
  --input "$TMP/in" --working "$TMP/work" --output "$TMP/out" \
  --config "$REPO/studio/data-raw/fixture_experiment_config.yaml"

DEST="$REPO/studio/data/fixture/$EXP"
rm -rf "$DEST"
mkdir -p "$DEST/$DATE/scan_metadata"
cp "$TMP/out/results.csv" "$DEST/$DATE/results.csv"
cp "$REPO/studio/data-raw/fixture_experiment_config.yaml" "$DEST/$DATE/scan_metadata/experiment_config.snapshot.yaml"
cat > "$DEST/dataset.yaml" <<YAML
origin: fixture
label: "REPOSITORY FIXTURE - real scan, ASSUMED calibration, not research values"
generator: studio/data-raw/make_fixture_dataset.sh
source: lidar_analysis/example_data/2026_04_28_1
description: >-
  Output of the unchanged pipeline on the repository's three-plant example scan, with an
  assumed cart calibration (m_per_click 0.0001, lidar_height_m 1.0). No plot key exists for
  this scan, so every target is unmapped; the field map falls back to LiDAR row x position.
YAML
echo "Fixture dataset written to $DEST"
