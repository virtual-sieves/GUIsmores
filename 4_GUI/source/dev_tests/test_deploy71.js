// deploy71: Pb-210 sampling date limit (any date in next year is fine)
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
const fresh = (id) => R.exampleState(EXAMPLES.find((e) => e.id === id));
const has = (st, re) => R.checkAll(st).some((i) => i.kind === 'error' && re.test(i.msg));
const Y = new Date().getFullYear();
let st = fresh('pond'); st.settings['Pb-210 sampling date (C.E.)'] = String(Y + 1.9); say(!has(st, /outside 1900/), `sampling date ${Y + 1.9} (next year) accepted`);
st = fresh('pond'); st.settings['Pb-210 sampling date (C.E.)'] = String(Y + 2); say(has(st, /outside 1900 to the end of next year/), `sampling date ${Y + 2} refused`);
st = fresh('pond'); st.settings['Pb-210 sampling date (C.E.)'] = String(Y + 0.5); say(!has(st, /outside 1900/), 'this year accepted');
console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
