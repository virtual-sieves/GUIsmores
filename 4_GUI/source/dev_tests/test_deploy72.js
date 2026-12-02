// deploy72 (task 4): wording items - quoted allowed values, Ra-226 case list, thickness/output-depth hints, Figure width row present
const fs = require('fs'); globalThis.SCHEMA = JSON.parse(fs.readFileSync('/home/claude/gui/schema.json')); globalThis.ExcelJS = require('/tmp/ejs/package');
require('/home/claude/gui/core.js'); const R = globalThis.RGUI; let bad = 0;
const ok = (n, c) => { console.log((c ? 'ok   ' : 'FAIL ') + n); if (!c) bad++; };
(async () => {
  const st = await R.readWorkbook(fs.readFileSync('/home/claude/gui/examples_src/Example1_Lake_fictional.xlsx'));
  st.settings['Figure age-depth axes'] = 'sideways';
  const e = R.checkAll(st).find((i) => i.col === 'Figure age-depth axes');
  ok('axes message quotes each allowed value', !!e && e.msg.includes("'depth on y, age on x', 'age on y, depth on x'"));
  const j = JSON.stringify(SCHEMA);
  ok('Output depth hint names the unit as "in your Depth unit"', j.includes('number (in your Depth unit), or blank') && !j.includes('number, Depth unit, or blank'));
  ok('Ra-226 case allowed text is 0 or 2', j.includes('"0 or 2"'));
  ok('Thickness hint says when it is required', j.includes('Optional when Depth position (Settings) is mid; required when it is top or bottom'));
  console.log(bad ? bad + ' failed' : 'all passed'); process.exit(bad ? 1 : 0);
})();
