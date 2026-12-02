// deploy73: workbooks made before the rename (Settings rows 'Output depth minimum/maximum/step') still open; values land in the new rows
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
(async () => {
  const wb = new ExcelJS.Workbook(); await wb.xlsx.readFile(path.join(__dirname, 'examples_src', 'Example1_Lake_fictional.xlsx'));
  const ws = wb.getWorksheet('Settings'); const old = { 'Age model output depth minimum': 'Output depth minimum', 'Age model output depth maximum': 'Output depth maximum', 'Age model output depth step': 'Output depth step' };
  ws.eachRow((row, rn) => { const k = String(row.getCell(1).value || '').trim(); if (old[k]) { row.getCell(1).value = old[k]; if (old[k] === 'Output depth minimum') row.getCell(2).value = 7; if (old[k] === 'Output depth maximum') row.getCell(2).value = 123; if (old[k] === 'Output depth step') row.getCell(2).value = 2; } });
  const st = await R.readWorkbook(Buffer.from(await wb.xlsx.writeBuffer()));
  const S = st.settings;
  say(S['Age model output depth minimum'] === '7' && S['Age model output depth maximum'] === '123' && S['Age model output depth step'] === '2', 'old row names are read into the new rows');
  say(!('Output depth minimum' in S), 'no old key is left in the settings');
  say(!(st.notes || []).some((n) => /not used by this version/.test(n)), 'no "not used by this version" note for the old names');
  const e = R.checkAll(st).filter((i) => i.kind === 'error').map((i) => i.msg);
  say(!e.some((m) => /output depth/i.test(m)), 'no output-depth error');
  console.log(bad ? 'FAILED ' + bad : 'all passed');
})();
