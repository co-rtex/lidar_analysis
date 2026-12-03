// End-to-end check of the linked-selection workflow, run against a live Studio instance.
//   node studio/tests/e2e/linked_workflow.js http://127.0.0.1:8787 studio/docs/screenshots
// Exits non-zero on the first failed assertion. Screenshots are written for the walkthrough.
const { chromium } = require('playwright');
const assert = require('assert');

const URL = process.argv[2] || 'http://127.0.0.1:8787';
const OUT = process.argv[3] || '.';
const FOCUS = '2026_06_18';

async function idle(page, extra = 600) {
  await page.waitForFunction(() => window.Shiny && !document.documentElement.classList.contains('shiny-busy'), null, { timeout: 60000 });
  await page.waitForTimeout(extra);
}
async function tab(page, name) { await page.getByRole('tab', { name }).click(); await idle(page, 1500); }
async function shot(page, name, el) {
  await page.evaluate(() => { window.scrollTo(0, 0); document.querySelectorAll('main, .main, .bslib-page-main, .html-fill-container').forEach(e => { e.scrollTop = 0; }); }); await page.waitForTimeout(300);
  const opts = { path: `${OUT}/${name}.png` };
  if (el) await page.locator(el).first().screenshot(opts); else await page.screenshot({ ...opts, fullPage: false });
}
async function selectize(page, inputId, value) {
  await page.evaluate(([id, v]) => { const el = document.getElementById(id); el.selectize ? el.selectize.setValue(v) : (el.value = v, el.dispatchEvent(new Event('change', { bubbles: true }))); $(el).trigger('change'); }, [inputId, value]);
  await idle(page, 1200);
}
async function selectionText(page) { return (await page.locator('#selbar-summary').innerText()).trim(); }

(async () => {
  const browser = await chromium.launch();
  const page = await browser.newPage({ viewport: { width: 1600, height: 1000 }, deviceScaleFactor: 2 });
  const errors = [];
  page.on('pageerror', e => errors.push(String(e)));
  page.on('console', m => { if (m.type() === 'error') errors.push(m.text()); });
  await page.goto(URL); await idle(page, 3000);
  await selectize(page, 'focus_date', FOCUS);

  // 1. Overview
  await shot(page, '01_overview');

  // 2. Explorer: find the most unusual height on the focus date (largest x) and click it.
  await tab(page, 'Explorer');
  const target = await page.evaluate(() => {
    // Points are circles (left) or triangles (right): rank every interactive mark by its centre x.
    const cx = e => { const b = e.getBBox(); return b.x + b.width / 2; };
    const pts = [...document.querySelectorAll('#explorer-plot svg [data-id]')];
    pts.sort((a, b) => cx(b) - cx(a));
    return pts.length ? pts[0].getAttribute('data-id') : null;
  });
  assert(target, 'no interactive points in the explorer scatter');
  console.log('unusual observation:', target);
  await page.locator(`#explorer-plot svg [data-id="${target}"]`).first().click({ force: true });
  await idle(page, 2000);
  let sel = await selectionText(page);
  assert(/^1 selected observation/.test(sel), `selection bar after click: ${sel}`);
  await shot(page, '02_explorer_selected');

  // Explorer table "Selected only" shows exactly this observation.
  await page.locator('#explorer-table_mode input[value="sel"]').check(); await idle(page, 1500);
  const rows = await page.locator('#explorer-table tbody tr').count();
  assert.strictEqual(rows, 1, `selected-only table rows = ${rows}`);
  await page.locator('#explorer-table_mode input[value="all"]').check(); await idle(page, 800);

  // 3. Field map highlights the same observation (fill tile + selection ring share the data-id).
  await tab(page, 'Field map');
  const onMap = await page.locator(`#fieldmap-map svg [data-id="${target}"]`).count();
  assert(onMap >= 2, `field map elements for selected id = ${onMap} (expected tile + ring)`);
  const selCount = await page.locator('#fieldmap-counts').innerText();
  assert(/Selected on this date\s*1/.test(selCount), `field map count: ${selCount}`);
  await shot(page, '03_field_map_selected');

  // 4. Measurement table (selection bar -> Measurements).
  await page.locator('#selbar-details').click(); await idle(page, 1500);
  const modalRows = await page.locator('.modal #selbar-table tbody tr').count();
  assert.strictEqual(modalRows, 1, `measurement modal rows = ${modalRows}`);
  await shot(page, '04_measurements', '.modal-content');
  await page.locator('.modal button:has-text("Close")').click(); await page.waitForTimeout(600);

  // 5. Time course: trajectory of the selected series highlighted, per-date states listed.
  await page.locator('#selbar-series').click(); await idle(page, 1500);
  sel = await selectionText(page);
  assert(/1 series/.test(sel), `after extending to series: ${sel}`);
  await tab(page, 'Time course');
  const covRows = await page.locator('#timecourse-sel_cov table tbody tr').count();
  assert.strictEqual(covRows, 1, `selected-series coverage rows = ${covRows}`);
  const hl = await page.locator(`#timecourse-plot svg [data-id="${target}"]`).count();
  assert(hl >= 1, 'selected observation not drawn in time course');
  await shot(page, '05_time_course_selected');

  // 6. Ground truth: reference records for the selected target (same-day file).
  await tab(page, 'Ground truth');
  await page.evaluate(() => { const s = document.getElementById('groundtruth-file').selectize; const o = Object.values(s.options).find(o => /2026_06_18/.test(o.label)); s.setValue(o.value); });
  await idle(page, 2500);
  const refTxt = await page.locator('#groundtruth-sel_refs').innerText();
  console.log('reference records for selection:\n' + refTxt);
  assert(/matched|ambiguous_gt|missing_value_gt/.test(refTxt), 'no reference record shown for selection');
  await shot(page, '06_ground_truth_selected');

  // 7. Session isolation: a second browser context starts with an empty selection.
  const ctx2 = await browser.newContext(); const p2 = await ctx2.newPage();
  await p2.goto(URL);
  await p2.waitForFunction(() => /selection/i.test(document.querySelector('#selbar-summary')?.innerText || ''), null, { timeout: 60000 });
  const sel2 = (await p2.locator('#selbar-summary').innerText()).trim();
  assert(/^No selection/.test(sel2), `second session saw: ${sel2}`);
  await ctx2.close();

  // 8. Remaining views for the walkthrough.
  await tab(page, 'QC'); await shot(page, '07_qc');
  await tab(page, 'Analyses'); await shot(page, '08_analyses_violin');
  await page.locator('#selbar-clear').click(); await idle(page, 800);
  assert(/^No selection/.test(await selectionText(page)), 'clear selection failed');

  // 9. Fixture dataset loads and shows unmapped state.
  await page.evaluate(() => { const s = document.getElementById('experiment').selectize; const o = Object.values(s.options).find(o => /FIXTURE/.test(o.label)); s.setValue(o.value); });
  await idle(page, 2500);
  await tab(page, 'Overview'); await shot(page, '09_fixture_overview');
  const banner = await page.locator('.origin-banner').innerText();
  assert(/FIXTURE/.test(banner), `fixture banner: ${banner}`);

  assert.deepStrictEqual(errors, [], 'browser errors: ' + errors.join('\n'));
  console.log('LINKED WORKFLOW: ALL ASSERTIONS PASSED');
  await browser.close();
})().catch(e => { console.error('FAILED:', e.message); process.exit(1); });
