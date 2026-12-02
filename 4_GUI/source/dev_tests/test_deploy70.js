// deploy70: round 3 groups A8-A13 and C (page side)
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
const fresh = (id) => R.exampleState(EXAMPLES.find((e) => e.id === id));
const iss = (st, kind) => R.checkAll(st).filter((i) => i.kind === kind).map((i) => i.msg);
const hasW = (st, re) => iss(st, 'warning').some((m) => re.test(m)); const hasE = (st, re) => iss(st, 'error').some((m) => re.test(m));
const set = (st, sheet, col, row, v) => { st.sheets[sheet][row][R.colIdx(sheet, col)] = String(v); };
const NEW = /Pb-210 SD is larger|every total Pb-210|higher than the total Pb-210|SD of .* is larger than its value|no supported Pb-210|very small for Bq\/kg|all total Pb-210 activities are the same|does not decrease with depth|calendar scale, so the value|lies inside the Slump|is listed twice|overlaps the Slump/;
for (const e of EXAMPLES) { const w = iss(R.exampleState(e), 'warning').filter((m) => NEW.test(m)); say(w.length === 0, `example ${e.id}: none of the new warnings (${w.length})`); }
let st = fresh('pond'); set(st, 'Pb210', 'Pb-210 SD', 2, 500); say(hasW(st, /Pb-210 SD is larger than the activity in row\(s\) 4/), 'Pb-210 SD above activity warns');
st = fresh('pond'); for (let i = 0; i < st.sheets.Pb210.length; i++) if (st.sheets.Pb210[i][0]) { set(st, 'Pb210', 'Pb-210 activity', i, (parseFloat(st.sheets.Pb210[i][4]) / 1000).toFixed(5)); set(st, 'Pb210', 'Pb-210 SD', i, (parseFloat(st.sheets.Pb210[i][5]) / 1000).toFixed(6)); } say(hasW(st, /every total Pb-210 activity is below 1/), 'activities divided by 1000 warn');
st = fresh('pond'); set(st, 'Pb210', 'Ra-226 activity', 1, 500); say(hasW(st, /higher than the total Pb-210/), 'Ra-226 above total warns');
const setSup = (v, sd) => { const s = fresh('pond'); for (let i = 0; i < s.sheets.Pb210.length; i++) { set(s, 'Pb210', 'Ra-226 activity', i, ''); set(s, 'Pb210', 'Ra-226 SD', i, ''); } s.settings['Supported Pb-210 (Bq/kg)'] = String(v); s.settings['Supported Pb-210 SD (Bq/kg)'] = String(sd); return s; };
say(!hasW(setSup(11, 1), /supported Pb-210 given in Settings|higher than the total|very small/), 'a sensible supported Pb-210 does not warn');
say(hasW(setSup(500, 10), /supported Pb-210 given in Settings \(500 Bq\/kg\) is higher than the total/), 'supported 500 above every total warns');
say(hasW(setSup(5, 10), /SD of the supported Pb-210 given in Settings \(10\) is larger than its value \(5\)/), 'supported SD above value warns');
say(hasW(setSup(0.011, 0.001), /very small for Bq\/kg/), 'supported 0.011 looks like Bq/g');
st = fresh('pond'); for (let i = 0; i < st.sheets.Pb210.length; i++) set(st, 'Pb210', 'Pb-210 activity', i, 50); say(hasW(st, /all total Pb-210 activities are the same/), 'flat profile warns');
st = fresh('pond'); { let v = 20; for (let i = 0; i < st.sheets.Pb210.length; i++) { if (st.sheets.Pb210[i][0]) { set(st, 'Pb210', 'Pb-210 activity', i, v); v += 10; } } } say(hasW(st, /does not decrease with depth/), 'profile increasing with depth warns');
st = fresh('lake'); set(st, 'Dates', 'Reservoir offset (yr)', 0, 25); say(hasW(st, /age type is C\.E\., a calendar scale, so the value\(s\) in Reservoir offset \(yr\) are ignored/), 'reservoir offset on a C.E. row warns');
st = fresh('lake'); st.sheets.Structure.push(['Slump', '128', '134', ''], ['Hiatus', '130', '', '']); say(hasE(st, /Slump at 128 to 134 is listed twice/), 'identical slump rows error');
st = fresh('lake'); st.sheets.Structure.push(['Slump', '130', '140', '']); say(hasE(st, /overlaps the Slump/), 'overlapping slumps error');
st = fresh('lake'); st.sheets.Structure.push(['Hiatus', '130', '', '']); say(hasW(st, /Hiatus at 130 lies inside the Slump/), 'hiatus inside a slump warns');
st = fresh('lake'); st.sheets.Structure.length = 0; st.sheets.Structure.push(['Hiatus', '70', '', ''], ['Hiatus', '70', '', '']); say(hasE(st, /Hiatus at 70 is listed twice/), 'identical hiatus rows error');
st = fresh('lake'); st.settings['Age model output depth minimum'] = '200'; say(hasE(st, /Age model output depth minimum \(200\) must be smaller than Age model output depth maximum/), 'minimum 200 with blank maximum errors');
st = fresh('lake'); st.settings['Age model output depth minimum'] = '10'; say(!hasE(st, /must be smaller than Age model output depth maximum/), 'minimum 10 is fine');
st = fresh('lake'); st.settings['Depth position'] = 'bottom'; set(st, 'Dates', 'Depth', 1, 0.2); set(st, 'Dates', 'Thickness', 1, 1); say(hasE(st, /gives a negative sample midpoint/), 'bottom position with depth less than half the thickness errors');
st = fresh('pond'); st.settings['Age model output depth minimum'] = '5'; say(hasE(st, /below the top of the first Pb-210 slice/), 'rplum output minimum 5 errors');
(async () => {
  const st0 = fresh('lake'); const buf = await R.workbookBuffer(st0); const wb = new ExcelJS.Workbook(); await wb.xlsx.load(buf);
  wb.getWorksheet('Dates').getRow(4).hidden = true; wb.getWorksheet('Structure').state = 'hidden'; wb.addWorksheet('My notes').getCell('A1').value = 'x';
  const ws = wb.getWorksheet('Settings'); let rr = 0; ws.eachRow((row, rn) => { if (String(row.getCell(1).value) === 'Depth position') rr = rn; }); ws.spliceRows(rr, 1);
  const out = await wb.xlsx.writeBuffer(); const st1 = await R.readWorkbook(out); const n = st1.notes.join(' | ');
  say(/Row 4 of sheet Dates is hidden/.test(n), 'hidden row is noted'); say(/'Structure' is hidden/.test(n), 'hidden sheet is noted'); say(/'My notes' is not part of the GUIsmores template/.test(n), 'extra sheet is noted');
  say(/no row for 'Depth position'/.test(n), 'deleted Settings row is noted');
  console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
})();
