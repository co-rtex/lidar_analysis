"""Every <button id=...> in the offline HTML report templates must have a handler.

Regression for M6: the within-day "Export missing positions CSV" and "Export pass QC
CSV" buttons rendered but did nothing because their click listeners were never attached.
This is a static check; a browser check is described in the M6 commit message.
"""
import re
from pathlib import Path

import pytest

TEMPLATES = sorted((Path(__file__).resolve().parents[1] / "lidar_results").glob("*_template.html"))


@pytest.mark.parametrize("template", TEMPLATES, ids=lambda p: p.name)
def test_every_button_with_an_id_has_a_handler(template):
    html = template.read_text(encoding="utf-8")
    ids = re.findall(r'<button[^>]*\bid="([^"]+)"', html)
    assert ids, f"no buttons found in {template.name}"
    unwired = [
        i for i in ids
        if not re.search(rf"""\$\(['"]{re.escape(i)}['"]\)\.(addEventListener|onclick)"""
                         rf"""|getElementById\(['"]{re.escape(i)}['"]\)""", html)
    ]
    assert not unwired, f"buttons without a handler in {template.name}: {unwired}"


def test_within_day_export_buttons_call_their_exporters():
    html = (Path(__file__).resolve().parents[1] / "lidar_results" / "within_day_template.html").read_text(encoding="utf-8")
    assert "$('exportMissing').addEventListener('click',exportMissingCSV)" in html
    assert "$('downloadPassQC').addEventListener('click',exportPassQC)" in html
