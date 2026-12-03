// Browser responsiveness benchmark against a running Studio instance (headless Chromium).
//   node studio/bench/bench_browser.js <url> <label> <r_server_pid> [reps]
// Wall-clock times include server computation + transfer + browser rendering, measured from the
// user action to the moment the result is visible. Server-only times: bench_server.R.
const { chromium } = require('playwright');
const fs = require('fs');
const [URL, LABEL, PID, REPS = '3'] = process.argv.slice(2);

// R server RSS in MB: /proc on Linux, `ps` elsewhere (macOS has no /proc). null if the PID is unknown.
const rssMb = pid => {
  try { const s = fs.readFileSync(`/proc/${pid}/status`, 'utf8'); return Math.round(+s.match(/VmRSS:\s+(\d+)/)[1] / 1024); } catch { /* not Linux */ }
  try { const kb = +require('child_process').execFileSync('ps', ['-o', 'rss=', '-p', String(pid)], { encoding: 'utf8' }).trim(); return Number.isFinite(kb) && kb > 0 ? Math.round(kb / 1024) : null; } catch { return null; }
};
const idle = page => page.waitForFunction(() => window.Shiny && !document.documentElement.classList.contains('shiny-busy'), null, { timeout: 180000 });
async function timed(page, action, until) {
  const t0 = Date.now(); await action(); await page.waitForFunction(until, null, { timeout: 180000 }); await idle(page); return Date.now() - t0;
}
const median = a => { const s = [...a].sort((x, y) => x - y); return s[Math.floor(s.length / 2)]; };

(async () => {
  const browser = await chromium.launch();
  const runs = [];
  for (let rep = 0; rep < +REPS; rep++) {
    const page = await browser.newPage({ viewport: { width: 1600, height: 1000 } });
    const r = {};
    r.initial_overview_ms = await timed(page, () => page.goto(URL), () => document.querySelectorAll('.kpi').length >= 6);
    const tab = name => page.getByRole('tab', { name }).click();
    r.explorer_scatter_focus_ms = await timed(page, () => tab('Explorer'), () => document.querySelectorAll('#explorer-plot svg [data-id]').length > 10);
    r.explorer_points = await page.evaluate(() => document.querySelectorAll('#explorer-plot svg [data-id]').length);
    const id = await page.evaluate(() => document.querySelector('#explorer-plot svg [data-id]').getAttribute('data-id'));
    r.select_click_to_bar_ms = await timed(page, () => page.locator(`#explorer-plot svg [data-id="${id}"]`).first().click({ force: true }),
      () => /selected observation/.test(document.querySelector('#selbar-summary').innerText));
    r.fieldmap_tab_ms = await timed(page, () => tab('Field map'), () => document.querySelectorAll('#fieldmap-map svg [data-id]').length > 10);
    r.timecourse_tab_ms = await timed(page, () => tab('Time course'), () => !!document.querySelector('#timecourse-plot svg'));
    r.qc_tab_ms = await timed(page, () => tab('QC'), () => !!document.querySelector('#qc-dist svg'));
    await tab('Explorer'); await idle(page);
    await page.evaluate(() => { window.__rendered = false; $(document).on('shiny:value', e => { if (['explorer-plot', 'explorer-static'].includes(e.name)) window.__rendered = true; }); });
    r.explorer_all_dates_ms = await timed(page, () => page.locator('#explorer-scope input[value="scope"]').check(),
      () => window.__rendered === true);
    await page.waitForTimeout(300);
    r.explorer_all_dates_mode = await page.evaluate(() => document.querySelector('#explorer-static img') ? 'static raster (over SVG limit)' : 'interactive SVG');
    r.plotly_all_dates_ms = await timed(page, () => page.locator('#explorer-engine input[value="plotly"]').check(),
      () => !!document.querySelector('#explorer-ply .gl-container canvas, #explorer-ply .scatterlayer'));
    r.js_heap_mb = await page.evaluate(() => performance.memory ? Math.round(performance.memory.usedJSHeapSize / 2 ** 20) : null);
    r.dom_nodes = await page.evaluate(() => document.getElementsByTagName('*').length);
    r.r_server_rss_mb = rssMb(PID);
    runs.push(r); await page.close();
  }
  const keys = Object.keys(runs[0]);
  const out = { dataset: LABEL, reps: runs.length };
  for (const k of keys) out[k] = typeof runs[0][k] === 'number' ? median(runs.map(r => r[k])) : runs[0][k];
  out.r_server_rss_mb_max = Math.max(...runs.map(r => r.r_server_rss_mb || 0));
  console.log(JSON.stringify(out, null, 1));
  await browser.close();
})().catch(e => { console.error('FAILED:', e.message); process.exit(1); });
