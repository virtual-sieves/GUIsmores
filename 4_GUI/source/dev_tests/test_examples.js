const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
for (const ex of EXAMPLES) { const st = R.exampleState(ex); const errs = R.checkAll(st).filter((i) => i.kind === 'error'); say(errs.length === 0, `whole example ${ex.id}: ${errs.length} problems ${errs.slice(0, 2).map((e) => e.msg).join(' | ')}`); }
for (const t of R.TOOLS) {
  const exs = R.examplesFor(t); if (!exs.length) { say(false, `tool ${t.key} has no example`); continue; }
  for (const ex of exs) {
    const st = R.newState(); st.settings['Core ID'] = ''; for (const x of R.TOOLS) st.settings[x.run] = 'No';
    const rep = R.applyToolExample(st, ex, t); const errs = R.checkAll(st).filter((i) => i.kind === 'error');
    say(errs.length === 0 && rep.sheets.length > 0, `tool ${t.key} + example ${ex.id}: sheets ${rep.sheets.join(',')} options ${rep.options} settings ${rep.settings.length} problems ${errs.length} ${errs.slice(0, 2).map((e) => e.sheet + ': ' + e.msg).join(' | ')}`);
  }
}
console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
