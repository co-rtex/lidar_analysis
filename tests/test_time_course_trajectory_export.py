"""M7: the time-course "Export selected CSV" must carry a day-of-year value.

time_course_summary.R renames the per-record day column to `day_of_year` (matching
time_course/results.csv), so the old export column `doy` was always blank. The export
now writes `day_of_year` and keeps the `doy` header (filled with the same value) so
existing readers of that header keep working.
"""
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1] / "lidar_results"


def test_summary_records_carry_day_of_year_not_doy():
    src = (ROOT / "time_course_summary.R").read_text(encoding="utf-8")
    assert "merged$day_of_year <- merged$doy" in src
    assert "merged$doy <- NULL" in src


def test_trajectory_export_writes_day_of_year_and_keeps_doy():
    html = (ROOT / "time_course_template.html").read_text(encoding="utf-8")
    line = next(l for l in html.splitlines() if "$('exportIndividualCSV')" in l)
    cols = re.search(r"\['date',[^\]]*\]", line).group(0)
    assert "'day_of_year'" in cols and "'doy'" in cols
    assert "doy:d.day_of_year" in line
