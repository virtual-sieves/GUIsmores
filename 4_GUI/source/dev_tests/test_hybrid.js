const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
(async () => {
  // 1. settings and options set in the "GUI" (Bacon + Calibrate chosen, example options), data sheets empty
  const st = R.newState(); for (const t of R.TOOLS) st.settings[t.run] = 'No';
  const lake = EXAMPLES.find((e) => e.id === 'lake'); R.applyToolExample(st, lake, R.TOOLS.find((t) => t.key === 'Bacon'));
  st.settings['Core ID'] = 'My_Hybrid'; st.settings['Depth unit'] = 'mm'; st.sheets['Dates'] = [];
  const sheets = ['Dates', 'Structure', 'Model_options'];
  const buf = await R.workbookBuffer(st, { blank: true, keep: ['Model_options'], sheets, note: 'Hybrid template' });
  const t1 = await R.readWorkbook(Buffer.from(buf));
  say(t1.found.join() === 'Settings,Model_options,Dates,Structure'.split(',').sort().join() || t1.found.includes('Settings') && !t1.found.includes('Pb210') && t1.found.includes('Dates'), 'template sheets: ' + t1.found.join(','));
  say(JSON.stringify(t1.settings) === JSON.stringify(st.settings), 'settings carried into the template');
  say(JSON.stringify(R.entryRows('Model_options', t1.sheets.Model_options).map((x) => x.r)) === JSON.stringify(R.entryRows('Model_options', st.sheets.Model_options).map((x) => x.r)), 'Model_options carried');
  say(R.entryRows('Dates', t1.sheets.Dates).length === 0, 'Dates empty in the template');
  // 2. user fills Dates in Excel (simulate with ExcelJS), then the page merges the data back keeping its own settings
  const wb = new ExcelJS.Workbook(); await wb.xlsx.load(Buffer.from(buf)); const ws = wb.getWorksheet('Dates');
  const hdr = {}; ws.getRow(1).eachCell((c, n) => { hdr[String(c.value).trim()] = n; });
  const rows = [['L-1', 10, '14C BP', 1000, 30, 'Yes'], ['L-2', 20, '14C BP', 2000, 30, 'Yes'], ['L-3', 30, '14C BP', 3000, 40, 'Yes']];
  rows.forEach((r, i) => { const row = ws.getRow(i + 2); row.getCell(hdr['Lab ID']).value = r[0]; row.getCell(hdr['Depth']).value = r[1]; row.getCell(hdr['Age type']).value = r[2]; row.getCell(hdr['Age']).value = r[3]; row.getCell(hdr['Error']).value = r[4]; row.getCell(hdr['Include in model']).value = r[5]; });
  wb.getWorksheet('Settings').eachRow((row) => { if (String(row.getCell(1).value) === 'Depth unit') row.getCell(2).value = 'cm'; });
  const filled = Buffer.from(await wb.xlsx.writeBuffer()); const st2 = await R.readWorkbook(filled);
  const rep = R.mergeData(st, st2);
  say(rep.sheets.join() === 'Dates' && rep.rows === 3, 'merged ' + rep.sheets.join() + ' ' + rep.rows + ' rows');
  say(st.settings['Depth unit'] === 'mm' && rep.settingsDiffer.includes('Depth unit'), 'GUI settings kept; difference reported: ' + rep.settingsDiffer.join());
  const errs = R.checkAll(st).filter((i) => i.kind === 'error'); say(errs.length === 0, 'checks after merge: ' + errs.length + ' problems ' + errs.map((e) => e.msg).join(' | '));
  console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
})();
