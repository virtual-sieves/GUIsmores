// deploy69: silent-wrong-number checks (round 3 group A) and Core ID length
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
const fresh = (id) => R.exampleState(EXAMPLES.find((e) => e.id === id));
const iss = (st, kind) => R.checkAll(st).filter((i) => i.kind === kind).map((i) => i.msg);
const hasW = (st, re) => iss(st, 'warning').some((m) => re.test(m)); const hasE = (st, re) => iss(st, 'error').some((m) => re.test(m)); const noErr = (st) => iss(st, 'error').length === 0;
const set = (st, sheet, col, row, v) => { st.sheets[sheet][row][R.colIdx(sheet, col)] = String(v); };
const NEW = /swapped|thousands separator|older than a date below|in the future|equivalent to/;
for (const e of EXAMPLES) { const w = iss(R.exampleState(e), 'warning').filter((m) => NEW.test(m)); say(w.length === 0, `example ${e.id}: none of the new warnings (${w.length})`); }
let st = fresh('lake'); set(st, 'Dates', 'Age type', 1, 'F14C'); set(st, 'Dates', 'Age', 1, 0); say(hasE(st, /F14C of 0/), 'F14C 0 is an error');
st = fresh('lake'); set(st, 'Dates', 'Age type', 1, 'pMC'); set(st, 'Dates', 'Age', 1, 0); say(hasE(st, /pMC of 0/), 'pMC 0 is an error');
st = fresh('lake'); set(st, 'Dates', 'Age type', 1, 'F14C'); set(st, 'Dates', 'Age', 1, 0.001); set(st, 'Dates', 'Error', 1, 0.0003); set(st, 'Dates', 'Reservoir offset (yr)', 1, ''); say(hasW(st, /equivalent to a 14C age of 55\d{3} BP/) && hasW(st, /equivalent to \d+ 14C years/), 'F14C 0.001 warns on age and on converted error');
st = fresh('lake'); set(st, 'Dates', 'Age type', 1, 'pMC'); set(st, 'Dates', 'Age', 1, 0.1); set(st, 'Dates', 'Error', 1, 0.05); say(hasW(st, /equivalent to a 14C age of/), 'pMC 0.1 warns');
st = fresh('lake'); set(st, 'Dates', 'Age', 1, 35); set(st, 'Dates', 'Error', 1, 327); say(hasW(st, /Age and Error columns swapped/) && noErr(st), 'age 35 error 327 warns (swapped)');
st = fresh('lake'); set(st, 'Dates', 'Age', 1, '1.250'); say(hasW(st, /read as 1.25, not 1250/), "age typed '1.250' warns");
st = fresh('lake'); say(!hasW(st, /thousands separator/), 'normal ages: no thousands warning');
st = fresh('lake'); set(st, 'Dates', 'Age', 0, 2027); say(hasW(st, /C\.E\. year 2027 is in the future/), 'C.E. 2027 warns');
st = fresh('lake'); set(st, 'Dates', 'Age', 0, 2018); say(!hasW(st, /in the future/), 'C.E. 2018 does not warn');
st = fresh('lake'); set(st, 'Dates', 'Age', 0, 0); say(hasE(st, /no year 0/), 'C.E. 0 is an error');
st = fresh('lake'); set(st, 'Dates', 'Age type', 1, 'cal BP'); set(st, 'Dates', 'Age', 1, -500); set(st, 'Dates', 'Calibration curve', 1, ''); set(st, 'Dates', 'Reservoir offset (yr)', 1, ''); set(st, 'Dates', 'Reservoir offset SD (yr)', 1, ''); say(hasW(st, /-500 cal BP is a date in the future/), 'cal BP -500 warns');
st = fresh('lake'); set(st, 'Dates', 'Age', 0, 1000); say(hasW(st, /date at the core surface .* is older than a date below it/), 'core-top C.E. 1000 older than the dates below warns');
st = fresh('lake'); set(st, 'Dates', 'Age', 0, 2018); say(!hasW(st, /older than a date below it/), 'normal core-top does not warn');
st = fresh('lake'); st.settings['Core ID'] = 'A'.repeat(41); say(hasE(st, /41 characters long; the longest allowed is 40/), 'Core ID of 41 characters is an error');
st = fresh('lake'); st.settings['Core ID'] = 'A'.repeat(40); say(!hasE(st, /characters long/), 'Core ID of 40 characters is fine');
st = fresh('lake'); set(st, 'Dates', 'Age', 1, 0); set(st, 'Dates', 'Error', 1, 30); say(!hasW(st, /swapped/), 'a modern date, age 0 error 30, does not warn');
console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
