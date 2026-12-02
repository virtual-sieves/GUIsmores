const fs = require('fs'); globalThis.SCHEMA = JSON.parse(fs.readFileSync('/home/claude/gui/schema.json')); globalThis.ExcelJS = require('/tmp/ejs/package');
require('/home/claude/gui/core.js'); const R = globalThis.RGUI;
(async () => {
  const buf = fs.readFileSync(process.argv[2]); const st = await R.readWorkbook(buf);
  console.log('found', st.found, 'notes', st.notes);
  console.log('Calibrate rows', st.sheets.Tool_Calibrate.length, st.sheets.Tool_Calibrate[0]);
  console.log('Settings', st.settings['Core ID'], st.settings['Run tool Calibrate']);
  const issues = R.checkAll(st); console.log('issues', issues.length); for (const i of issues.slice(0, 25)) console.log(' ', i.kind, i.sheet, i.col, i.row, i.msg);
  const out = await R.workbookBuffer(st); fs.writeFileSync('/tmp/gui_roundtrip.xlsx', Buffer.from(out));
  const st2 = await R.readWorkbook(fs.readFileSync('/tmp/gui_roundtrip.xlsx'));
  let diff = 0; for (const n of Object.keys(st.sheets)) { const a = JSON.stringify(st.sheets[n]), b = JSON.stringify(st2.sheets[n]); if (a !== b) { diff++; console.log('DIFF sheet', n); } } console.log('settings equal', JSON.stringify(st.settings) === JSON.stringify(st2.settings), 'sheet diffs', diff);
  fs.writeFileSync('/tmp/gui_blank.xlsx', Buffer.from(await R.workbookBuffer(R.newState(), { blank: true })));
  fs.writeFileSync('/tmp/gui_blank_cal.xlsx', Buffer.from(await R.workbookBuffer(R.newState(), { blank: true, only: 'Tool_Calibrate' })));
})();
