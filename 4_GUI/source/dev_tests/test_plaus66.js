// deploy66b: plausibility warnings (they warn, never block)
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
const fresh = (id) => R.exampleState(EXAMPLES.find((e) => e.id === id));
const warns = (st) => R.checkAll(st).filter((i) => i.kind === 'warning').map((i) => i.msg);
const hasW = (st, re) => warns(st).some((m) => re.test(m)); const noErr = (st) => !R.checkAll(st).some((i) => i.kind === 'error');
const set = (st, sheet, col, row, v) => { st.sheets[sheet][row][R.colIdx(sheet, col)] = String(v); };
for (const e of EXAMPLES) { const st = R.exampleState(e); const w = warns(st).filter((m) => /beyond the practical limit|in the future|unusually large|very large|thickness over|deeper than almost|impossible for sediment|only .* cm deep|very small/.test(m)); say(w.length === 0, `example ${e.id}: no plausibility warning (${w.length})`); }
let st = fresh('lake'); set(st, 'Dates', 'Age', 3, 60000); say(hasW(st, /beyond the practical limit/) && noErr(st), '14C age 60000 warns, does not block');
st = fresh('lake'); set(st, 'Dates', 'Error', 3, 5000); say(hasW(st, /unusually large/) && noErr(st), 'error 5000 warns');
st = fresh('lake'); st.settings['Default reservoir offset (yr)'] = '99999'; say(hasW(st, /default reservoir offset/) && noErr(st), 'default offset 99999 warns');
st = fresh('lake'); set(st, 'Dates', 'Thickness', 3, 500); say(hasW(st, /thickness over 50 cm/) && noErr(st), 'thickness 500 cm warns');
st = fresh('lake'); set(st, 'Dates', 'Depth', 3, 9000); say(hasW(st, /deeper than almost any sediment core/), 'depth 9000 cm warns');
st = fresh('pond'); set(st, 'Pb210', 'Dry bulk density (g/cm3)', 2, 120); say(hasW(st, /above 5 g\/cm3/) && noErr(st), 'density 120 warns');
st = fresh('pond'); st.settings['Depth unit'] = 'mm'; say(hasW(st, /whole profile is only/), 'Pb profile of 4 cm because the unit is mm warns');
console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
