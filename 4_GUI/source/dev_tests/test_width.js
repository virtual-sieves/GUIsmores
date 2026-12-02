// "Figure width (cm)": the page's checks, theme and field placement
const fs = require('fs'); globalThis.SCHEMA = JSON.parse(fs.readFileSync('/home/claude/gui/schema.json')); globalThis.ExcelJS = require('/tmp/ejs/package');
require('/home/claude/gui/core.js'); const R = globalThis.RGUI; let bad = 0;
const ok = (n, c) => { console.log((c ? 'ok   ' : 'FAIL ') + n); if (!c) bad++; };
ok('schema has the row', JSON.stringify(SCHEMA).includes('Figure width (cm)'));
const probe = (v) => { const S = R.newSettings(); S['Figure width (cm)'] = v; const iss = R.newIssues ? R.newIssues() : null; return { S, t: R.figTheme(S) }; };
ok('blank = null', probe('').t.widthCm === null);
ok('8.4 -> 8.4', probe('8.4').t.widthCm === 8.4);
ok('5 -> null (refused)', probe('5').t.widthCm === null);
ok('abc -> null', probe('abc').t.widthCm === null);
ok('150 -> null', probe('150').t.widthCm === null);
(async () => {
  const st = await R.readWorkbook(fs.readFileSync('/home/claude/gui/examples_src/Example1_Lake_fictional.xlsx'));
  const run = (v) => { st.settings['Figure width (cm)'] = v; return R.checkAll(st).filter((i) => i.col === 'Figure width (cm)'); };
  ok('example row exists and is blank', st.settings['Figure width (cm)'] === undefined || st.settings['Figure width (cm)'] === null || String(st.settings['Figure width (cm)']).trim() === '');
  ok('blank: no problem', run('').length === 0);
  ok('8.4: no problem', run('8.4').length === 0);
  ok('17.5: no problem', run('17.5').length === 0);
  ok('5: error', run('5').length === 1);
  ok('abc: error', run('abc').length === 1);
  ok('0: error', run('0').length === 1);
  ok('-3: error', run('-3').length === 1);
  ok('150: error', run('150').length === 1);
  console.log(bad ? bad + ' failed' : 'all passed'); process.exit(bad ? 1 : 0);
})();
