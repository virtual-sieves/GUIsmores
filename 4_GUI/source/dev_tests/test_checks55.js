// deploy55: the page's checks mirror R for model-level problems found in the blind test
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json'))); globalThis.EXAMPLES = JSON.parse(fs.readFileSync(path.join(__dirname, 'examples.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package'); require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
let bad = 0; const say = (ok, m) => { console.log((ok ? 'ok   ' : 'FAIL ') + m); if (!ok) bad++; };
const fresh = (id) => R.exampleState(EXAMPLES.find((e) => e.id === id));
const has = (st, re, kind) => R.checkAll(st).some((i) => (!kind || i.kind === kind) && re.test(i.msg));
const lake = () => fresh('lake');
let st = lake(); say(!has(st, /output depth|lies outside|at least two|Ra-226|beside/i), 'Lake example: no new problems');
st = lake(); st.settings['Age model output depth step'] = '0'; say(has(st, /step must be greater than 0/, 'error'), 'step 0 is an error');
st = lake(); st.settings['Age model output depth minimum'] = '100'; st.settings['Age model output depth maximum'] = '50'; say(has(st, /minimum \(100\) must be smaller/, 'error'), 'min above max is an error');
st = lake(); { const rows = st.sheets['Dates']; const ci = R.colIdx('Dates', 'Include in model'); let k = 0; for (const r of rows) if (r[R.colIdx('Dates', 'Lab ID')] && k++ > 0) r[ci] = 'No'; for (const r of rows) if (r[ci] === 'No') r[R.colIdx('Dates', 'Reason if excluded')] = 'test'; } say(has(st, /at least two dates/, 'error'), 'fewer than two included dates is an error');
st = lake(); st.sheets['Structure'] = [['Hiatus', '9999', '', '']]; say(has(st, /Hiatus at 9999 lies outside/, 'error'), 'hiatus outside the core is an error');
st = lake(); st.settings['Figure date panels'] = 'one per date'; st.settings['Figure date panels layout'] = 'beside the age-depth plot'; st.settings['Figure age-depth axes'] = 'age on y, depth on x'; say(has(st, /needs depth on the vertical axis/, 'warning'), 'age on y + beside gives a warning');
const pond = EXAMPLES.find((e) => e.id === 'pond'); if (pond) {
  st = fresh(pond.id); st.settings['Ra-226 case'] = '0'; const hasRa = R.entryRows('Pb210', st.sheets['Pb210']).every(({ r }) => !R.isBlank(r[R.colIdx('Pb210', 'Ra-226 activity')]));
  say(!hasRa || has(st, /Ra-226 case is 0 but/, 'error'), 'Pond: Ra-226 case 0 with Ra-226 data is an error (if the example has Ra-226 data)');
  st = fresh(pond.id); st.settings['Ra-226 case'] = '1'; if (hasRa) say(has(st, /case 1 cannot be used/, 'error'), 'Pond: case 1 with data is an error');
}

// deploy65: a known supported Pb-210 given once in Settings
if (pond) {
  const clearRa = (st) => { for (const r of st.sheets['Pb210']) { r[R.colIdx('Pb210', 'Ra-226 activity')] = ''; r[R.colIdx('Pb210', 'Ra-226 SD')] = ''; } };
  const SK = 'Supported Pb-210 (Bq/kg)', SD = 'Supported Pb-210 SD (Bq/kg)';
  st = fresh(pond.id); clearRa(st); st.settings[SK] = '10.5'; st.settings[SD] = '1.2'; say(!has(st, /supported Pb-210|Ra-226/i, 'error'), 'supported value + SD, Ra-226 columns clear, case 2: no problem');
  st = fresh(pond.id); clearRa(st); st.settings[SK] = '10.5'; say(has(st, /its SD is blank/, 'error'), 'value without SD is an error');
  st = fresh(pond.id); clearRa(st); st.settings[SD] = '1.2'; say(has(st, /SD is filled but the supported Pb-210 value is blank/, 'error'), 'SD without value is an error');
  st = fresh(pond.id); clearRa(st); st.settings[SK] = '-3'; st.settings[SD] = '1'; say(has(st, /not a number greater than 0/, 'error'), 'negative value is an error');
  st = fresh(pond.id); st.settings[SK] = '10.5'; st.settings[SD] = '1.2'; say(has(st, /also has Ra-226 values/, 'error'), 'value and Ra-226 columns together is an error');
  st = fresh(pond.id); clearRa(st); st.settings[SK] = '10.5'; st.settings[SD] = '1.2'; st.settings['Ra-226 case'] = '0'; say(has(st, /case is 0 but a supported Pb-210 is given/, 'error'), 'case 0 with a supported value is an error');
  st = fresh(pond.id); clearRa(st); st.settings[SK] = '10.5'; st.settings[SD] = '1.2'; st.settings['Ra-226 case'] = '1'; say(has(st, /case 1 cannot be used with a supported Pb-210/, 'error'), 'case 1 with a supported value is an error');
  st = fresh(pond.id); clearRa(st); say(has(st, /no supported Pb-210 value and the Pb210 sheet has no/, 'error'), 'case 2 with nothing is an error');
}
console.log(bad ? bad + ' FAILED' : 'all passed'); process.exit(bad ? 1 : 0);
