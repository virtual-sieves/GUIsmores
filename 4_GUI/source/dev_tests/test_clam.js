// clam curve type: checks on type/smooth rows (mirrors the R wrapper), sketch maths, defaults
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
const lake = EXAMPLES.find((e) => e.id === 'lake');
function mk(type, smooth, nDates) {
  const st = R.newState(); for (const t of R.TOOLS) st.settings[t.run] = 'No'; R.applyToolExample(st, lake, R.TOOLS.find((t) => t.key === 'clam'));
  st.sheets['Model_options'] = st.sheets['Model_options'].filter((r) => !(String(r[0]).trim() === 'clam' && ['type', 'smooth'].includes(String(r[1]).trim())));
  const put = (p, v) => { const e = st.sheets['Model_options'].findIndex((r) => r.every((x) => R.isBlank(x))); const rr = ['clam', p, v, '', '']; if (e >= 0) st.sheets['Model_options'][e] = rr; else st.sheets['Model_options'].push(rr); };
  if (type !== null) put('type', type); if (smooth !== null) put('smooth', smooth);
  if (nDates) { const di = R.colIdx('Dates', 'Include in model'); let k = 0; for (const { r } of R.entryRows('Dates', st.sheets['Dates'])) { r[di] = k++ < nDates ? 'Yes' : 'No'; } }
  return R.checkAll(st).filter((i) => i.kind === 'error').map((i) => i.msg);
}
const has = (errs, re) => errs.some((m) => re.test(m));
let e;
e = mk('interpolation', null); say(e.length === 0, 'interpolation, no smooth: ' + e.join('|'));
e = mk('cubic spline', '2'); say(has(e, /not used by model type 3/), 'cubic spline + smooth refused');
e = mk('polynomial', '2'); say(e.length === 0, 'polynomial degree 2 ok: ' + e.join('|'));
e = mk('polynomial', '1.5'); say(has(e, /whole number/), 'polynomial 1.5 refused');
e = mk('polynomial', '9'); say(has(e, /too high/), 'polynomial degree 9 refused');
e = mk('smooth spline', '0.3'); say(e.length === 0, 'smooth spline 0.3 ok: ' + e.join('|'));
e = mk('smooth spline', '2'); say(has(e, /spar/), 'spar 2 refused');
e = mk('smooth spline', '0.3', 3); say(has(e, /at least 4 dates/), 'smooth spline with 3 dates refused');
e = mk('loess', '0.75'); say(e.length === 0, 'loess 0.75 ok: ' + e.join('|'));
e = mk('loess', '1.2'); say(has(e, /loess span/), 'loess span 1.2 refused');
e = mk(null, null); say(has(e, /Parameter = type/), 'no type row refused: ' + e.filter((m) => /type/.test(m)).join('|'));
say(R.clamTypeNum('Loess') === 5 && R.clamTypeNum('3') === 3 && R.clamTypeNum('') === null && R.clamTypeNum(null) === null && R.clamTypeNum('spline') === null, 'clamTypeNum');
say(R.CLAM_CURVES.map((c) => c.name).join() === 'interpolation,polynomial,cubic spline,smooth spline,loess', 'type names match the R wrapper');
say(R.CLAM_SMOOTH[2].def === '1' && R.CLAM_SMOOTH[4].def === '0.3' && R.CLAM_SMOOTH[5].def === '0.75' && !R.CLAM_SMOOTH[1] && !R.CLAM_SMOOTH[3], 'smoothness defaults are clam\'s own');
for (const t of [1, 2, 3, 4, 5]) { const s = R.clamSketch(t); say(s.curve.length > 10 && s.curve.every((p) => isFinite(p[0]) && isFinite(p[1])), 'sketch ' + t + ' finite'); }
const a = R.clamSketch(2, 1).curve, b = R.clamSketch(2, 4).curve; say(a.some((p, i) => Math.abs(p[0] - b[i][0]) > 50), 'polynomial sketch changes with degree');
console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
