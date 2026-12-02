// compares the figure theme computed by the page (core.js figTheme) with R's fig_set_theme for several settings
const fs = require('fs'); const cp = require('child_process');
globalThis.SCHEMA = JSON.parse(fs.readFileSync('/home/claude/gui/schema.json')); globalThis.ExcelJS = require('/tmp/ejs/package');
require('/home/claude/gui/core.js'); const R = globalThis.RGUI;
const cases = [{}, { 'Figure color preset': 'Color-blind safe', 'Figure background': 'dark' }, { 'Figure color preset': 'Grayscale', 'Figure background': 'dark', 'Figure font': 'mono' },
  { 'Figure main color': '#e7298a', 'Figure accent color': '#112233', 'Figure background': 'light gray', 'Figure text size': 'Large', 'Figure shape': 'Wide', 'Figure resolution (dpi)': '300', 'Figure legend': 'none' },
  { 'Figure background': 'transparent', 'Figure color preset': 'Grayscale' },
  { 'Figure color preset': 'RGB (screen)', 'Figure native date distributions': 'hide', 'Figure date panels': 'one per date with model', 'Figure date panels layout': 'both' }, { 'Figure date panels': 'one per date', 'Figure native date distributions': 'bogus' }, { 'Figure color preset': 'CMYK (print)', 'Figure background': 'dark' }, { 'Figure width (cm)': '8.4' }, { 'Figure width (cm)': '5' }, { 'Figure width (cm)': 'abc' }, { 'Figure width (cm)': '17.5', 'Figure shape': 'Tall' }];
let bad = 0;
for (const c of cases) {
  const S = R.newSettings(); Object.assign(S, c); const t = R.figTheme(S);
  const lines = Object.entries(c).map(([k, v]) => `"${k}" = "${v}"`).join(', ');
  const rc = `source("/home/claude/rwrap/rgui_common.R"); fig_set_theme(list(${lines})); hx <- function(x) toupper(sapply(x, function(c) { z <- grDevices::col2rgb(c); sprintf("#%02X%02X%02X", z[1], z[2], z[3]) })); cat(jsonlite::toJSON(list(cols = lapply(FIG$cols, hx), pal = unname(hx(FIG$pal)), font = FIG$font, size = FIG$size, shape = FIG$shape, width_cm = FIG$width_cm, dpi = FIG$dpi, legend = FIG$legend, native = FIG$native_dist, panels = FIG$panels, panelLayout = FIG$panel_layout, bg = FIG$bg), auto_unbox = TRUE, digits = NA))`;
  const out = JSON.parse(cp.execFileSync('Rscript', ['-e', rc], { env: { ...process.env, R_LIBS: '/tmp/fakelib4' } }).toString());
  for (const k of Object.keys(t.cols)) { const a = String(t.cols[k]).toUpperCase(); const b = String(out.cols[k]).toUpperCase(); const near = (x, y) => /^#[0-9A-F]{6}$/.test(x) && /^#[0-9A-F]{6}$/.test(y) && [1, 3, 5].every((i) => Math.abs(parseInt(x.substr(i, 2), 16) - parseInt(y.substr(i, 2), 16)) <= 1);
    if (a !== b && !near(a, b)) { console.log('DIFF', JSON.stringify(c), k, a, b); bad++; } }
  if (JSON.stringify(t.pal) !== JSON.stringify(out.pal.map((x) => x.toUpperCase()))) { console.log('DIFF pal', JSON.stringify(c)); bad++; }
  for (const k of ['font', 'size', 'dpi', 'legend', 'native', 'panels', 'panelLayout']) if (t[k] !== out[k]) { console.log('DIFF', k, t[k], out[k]); bad++; }
  if (JSON.stringify(t.shape) !== JSON.stringify(out.shape)) { console.log('DIFF shape'); bad++; }
  if ((t.widthCm === null ? null : t.widthCm) !== (out.width_cm === undefined || out.width_cm === 'NA' ? null : out.width_cm)) { console.log('DIFF width', JSON.stringify(c), t.widthCm, out.width_cm); bad++; }
}
console.log(bad ? bad + ' difference(s)' : 'figure theme: page and R agree on ' + cases.length + ' settings sets'); process.exit(bad ? 1 : 0);
