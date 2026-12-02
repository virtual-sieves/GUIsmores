// loading a second worked example into a tool replaces the first one's entries (data, options, core ID/name) without asking when the first is untouched
const fs = require('fs'); globalThis.SCHEMA = JSON.parse(fs.readFileSync(__dirname + '/schema.json')); globalThis.ExcelJS = require('/tmp/ejs/package');
globalThis.EXAMPLES = JSON.parse(fs.readFileSync(__dirname + '/examples.json'));
require('./core.js'); const R = globalThis.RGUI; let bad = 0; const ok = (c, m) => { console.log((c ? 'ok   ' : 'FAIL ') + m); if (!c) bad++; };
const tool = R.TOOLS.find((t) => t.key === 'Bacon'); const exs = R.examplesFor(tool); ok(exs.length >= 2, 'at least two examples for Bacon: ' + exs.map((e) => e.id).join(', '));
const [A, B] = exs; const S = R.newState(); const loaded = {};
const remember = (rep) => { for (const s of rep.sheets) loaded[s] = R.sheetSnap(S, s); return { 'Core ID': S.settings['Core ID'], 'Core name': S.settings['Core name'] }; };
let core = remember(R.applyToolExample(S, A, tool, null));
ok(S.settings['Core ID'] === A.settings['Core ID'], 'first example sets Core ID ' + S.settings['Core ID']);
ok(R.exampleOverwrites(S, B, tool, loaded).length === 0, 'untouched first example: no confirmation needed');
R.applyToolExample(S, B, tool, core);
ok(S.settings['Core ID'] === B.settings['Core ID'] && S.settings['Core name'] === B.settings['Core name'], 'Core ID/name now the second example\'s: ' + S.settings['Core ID']);
const optRows = (st) => st.sheets['Model_options'].filter((r) => String(r[0]).trim() === 'Bacon').map((r) => r.slice(0, 3).join('|')).sort();
const exp = (e) => e.sheets['Model_options'].filter((r) => String(r[0]).trim() === 'Bacon').map((r) => r.slice(0, 3).join('|')).sort();
ok(JSON.stringify(optRows(S)) === JSON.stringify(exp(B)), 'Bacon options are exactly the second example\'s (' + optRows(S).length + ' rows)');
for (const s of tool.sheets) if (B.sheets[s]) ok(JSON.stringify(R.entryRows(s, S.sheets[s])) === JSON.stringify(R.entryRows(s, B.sheets[s])), 'sheet ' + s + ' equals the second example');
// user edits after loading -> a confirmation is still needed
S.sheets['Dates'][0][0] = 'MY-OWN'; loaded['Dates'] = loaded['Dates'];
ok(R.exampleOverwrites(S, A, tool, loaded).includes('Dates'), 'edited data still asks before replacing');
// user typed their own Core ID -> kept
const S2 = R.newState(); const c2 = remember2 = null; S2.settings['Core ID'] = 'MINE'; R.applyToolExample(S2, A, tool, { 'Core ID': 'other', 'Core name': 'other' });
ok(S2.settings['Core ID'] === 'MINE', 'a Core ID the user typed is kept');
console.log(bad ? bad + ' failed' : 'all passed'); process.exit(bad ? 1 : 0);
