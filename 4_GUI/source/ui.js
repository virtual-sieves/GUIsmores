/* GUIsmores screens. Needs window.SCHEMA, window.RGUI (core.js) and window.ExcelJS. */
(function () {
'use strict';
const R = window.RGUI, SC = window.SCHEMA;
const $ = (s, el) => (el || document).querySelector(s);
function h(tag, attrs, ...kids) {
  const el = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs || {})) {
    if (v === null || v === undefined || v === false) continue;
    if (k === 'class') el.className = v; else if (k === 'text') el.textContent = v;
    else if (k.startsWith('on')) el.addEventListener(k.slice(2), v);
    else if (k === 'value') el.value = v; else if (k === 'checked' || k === 'disabled' || k === 'selected') el[k] = !!v;
    else el.setAttribute(k, v === true ? '' : v);
  }
  for (const c of kids.flat()) { if (c === null || c === undefined || c === false) continue; el.appendChild(typeof c === 'string' || typeof c === 'number' ? document.createTextNode(String(c)) : c); }
  return el;
}
const toolBy = (k) => R.TOOLS.find((t) => t.key === k);
const INFO = Object.fromEntries(SC.readme.info);
const SETTING = Object.fromEntries(SC.settings.map(([k, d, a, n]) => [k, { def: d, allowed: a, note: n }]));

// ------------------------------------------------------------------ state
let S = R.newState();
const ui = { mode: 'welcome', step: 0, view: { kind: 'settings' }, sheetTab: null, fileName: '', issues: [], dirty: false, help: false, wrap: '..\\2_R_Wrappers', msg: '', msgKind: 'info', savedTo: '', confirmClear: null, started: false, prevMode: null, goalsOpen: {}, exampleNote: '', pendingExample: null, runDir: null, runDirStored: false, wrongFolder: null, overwriteAsk: null, lastSaved: '', surf: null };
try { const w = localStorage.getItem('rgui_wrap'); if (w) ui.wrap = w; } catch (e) { /* storage not available */ }
function startFresh(allNo) { S = R.newState(); S.settings['Core ID'] = ''; S.settings['Core name'] = ''; if (allNo) for (const t of R.TOOLS) S.settings[t.run] = 'No'; ui.fileName = ''; ui.saveName = ''; ui.openedName = ''; ui.dirty = false; ui.lastSavedAt = null; ui.savedTo = ''; ui.started = true; ui.goalsOpen = {}; ui.exampleNote = ''; ui.pendingExample = null; ui.prevMode = null; }
const chosen = () => R.runsOn(S.settings);
const markDirty = () => { ui.dirty = true; updateSaveStat(); };
// the pill beside the Save button: unsaved edits live only in this page; the launcher runs the saved workbook
function updateSaveStat() {
  const b = document.getElementById('savestat'), sb = document.getElementById('savebtn'); if (!b) return;
  const hhmm = (d) => d.toLocaleTimeString([], { hour: '2-digit', minute: '2-digit' });
  if (ui.dirty) { b.textContent = 'Unsaved changes: click Save'; b.className = 'savestat warn'; b.title = 'Your edits are only in this page. The launcher runs the workbook that was saved, so click Save (then run) to use these changes.'; }
  else if (ui.lastSavedAt) { b.textContent = 'Saved ' + hhmm(ui.lastSavedAt); b.className = 'savestat ok'; b.title = 'Saved in ' + (ui.savedTo || 'the chosen folder') + '. No edits since.'; }
  else if (ui.fileName) { b.textContent = 'Opened: no changes yet'; b.className = 'savestat'; b.title = 'Nothing has been changed since this workbook was opened.'; }
  else { b.textContent = ''; b.className = 'savestat'; b.title = ''; }
  if (sb) sb.className = 'btn small' + (ui.dirty ? ' primary' : '');
}
window.addEventListener('beforeunload', (e) => { if (ui.dirty) { e.preventDefault(); e.returnValue = ''; } });
window.addEventListener('beforeunload', (e) => { if (ui.dirty) { e.preventDefault(); e.returnValue = ''; return ''; } });   // reloading or going Back would lose edits that are not saved yet
function toast(msg, kind) { ui.msg = msg; ui.msgKind = kind || 'info'; ui.msgAt = Date.now(); const el = $('#toast'); if (el) { el.textContent = msg; el.className = 'toast show ' + ui.msgKind; clearTimeout(toast.t); toast.t = setTimeout(() => { el.className = 'toast'; }, 6000); } }

// ------------------------------------------------------------------ files
function download(name, data, type) {
  const blob = new Blob([data], { type: type || 'application/octet-stream' }); const a = h('a', { href: URL.createObjectURL(blob), download: name });
  document.body.appendChild(a); a.click(); setTimeout(() => { URL.revokeObjectURL(a.href); a.remove(); }, 500);
}
const XLSX_TYPE = 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet';
// File name used for Save: what the user typed in the Save step, else the name of the workbook opened from disk, else the Core ID (so it follows the Core ID until one of the first two applies)
function baseName() { let b = ui.saveName ? ui.saveName : (ui.openedName ? ui.openedName : (S.settings['Core ID'] || 'GUIsmores_inputs')); b = String(b).replace(/\.xlsx$/i, ''); return b.replace(/[^A-Za-z0-9_\-]/g, '_') || 'GUIsmores_inputs'; }
function nameSource() { return ui.saveName ? 'typed' : (ui.openedName ? 'opened' : 'core'); }
// ---- the run folder ("My_Runs" in the package): chosen once, remembered by the browser
const MARKER = '_RUN_FOLDER_MARKER.txt';
const idb = {
  open() { return new Promise((res, rej) => { const r = indexedDB.open('rgui', 1); r.onupgradeneeded = () => r.result.createObjectStore('kv'); r.onsuccess = () => res(r.result); r.onerror = () => rej(r.error); }); },
  async get(k) { try { const db = await this.open(); return await new Promise((res) => { const q = db.transaction('kv').objectStore('kv').get(k); q.onsuccess = () => res(q.result || null); q.onerror = () => res(null); }); } catch (e) { return null; } },
  async set(k, v) { try { const db = await this.open(); return await new Promise((res) => { const t = db.transaction('kv', 'readwrite'); t.objectStore('kv').put(v, k); t.oncomplete = () => res(true); t.onerror = () => res(false); t.onabort = () => res(false); }); } catch (e) { return false; } },
  async del(k) { try { const db = await this.open(); return await new Promise((res) => { const t = db.transaction('kv', 'readwrite'); t.objectStore('kv').delete(k); t.oncomplete = () => res(true); t.onerror = () => res(false); }); } catch (e) { return false; } },
};
async function hasMarker(dir) { try { await dir.getFileHandle(MARKER); return true; } catch (e) { return false; } }
async function rememberRunDir(dir) { ui.runDir = dir; ui.wrongFolder = null; const ok = await idb.set('runDir', dir); ui.runDirStored = ok; }
async function loadRunDir() { const h = await idb.get('runDir'); if (h && h.kind === 'directory') { ui.runDir = h; ui.runDirStored = true; if (ui.mode !== 'welcome') render(); } }
async function runDirReady(interactive) {
  const h = ui.runDir; if (!h) return null;
  try { let p = await h.queryPermission({ mode: 'readwrite' }); if (p !== 'granted' && interactive) p = await h.requestPermission({ mode: 'readwrite' }); return p === 'granted' ? h : null; } catch (e) { return null; }
}
async function chooseRunDir() {
  if (!window.showDirectoryPicker) { toast('This browser cannot remember a folder. Use Chrome or Edge, or move the downloaded files into the My_Runs folder yourself.', 'warn'); return; }
  try { const dir = await window.showDirectoryPicker({ id: 'rgui-runs', mode: 'readwrite' }); if (await hasMarker(dir)) { await rememberRunDir(dir); toast('Run folder set: ' + dir.name + '. The page will use it for every save.', 'ok'); } else ui.wrongFolder = dir; render(); } catch (e) { if (!(e && e.name === 'AbortError')) toast('Could not open that folder: ' + (e && e.message ? e.message : e), 'bad'); }
}
async function forgetRunDir() { ui.runDir = null; ui.runDirStored = false; ui.wrongFolder = null; await idb.del('runDir'); render(); }
const stamp = () => { const d = new Date(), p = (n) => String(n).padStart(2, '0'); return d.getFullYear() + p(d.getMonth() + 1) + p(d.getDate()) + '_' + p(d.getHours()) + p(d.getMinutes()); };
async function fileExists(dir, name) { try { await dir.getFileHandle(name); return true; } catch (e) { return false; } }
async function writeInto(dir, files) { for (const [fn, data] of files) { const fh = await dir.getFileHandle(fn, { create: true }); const w = await fh.createWritable(); await w.write(data); await w.close(); } }
// opts: { oneOff: pick any folder for this save only, dir: a folder already chosen, overwrite: replace an existing file, copy: save under a new dated name }
// In the run folder (My_Runs) every workbook gets its own subfolder named like the workbook, holding the .xlsx, its launcher and (after a run) Results\.
const RUN_WRAP = '..\\..\\2_R_Wrappers';
async function saveAll(opts) {
  opts = (opts && opts.constructor === Object) ? opts : {};
  const check = R.checkAll(S); const errs = check.filter((i) => i.kind === 'error').length;
  let base = baseName(); if (opts.copy) base = base + '_' + stamp();
  const name = base + '.xlsx', bat = 'Run_' + base + '.bat';
  let dir = opts.dir || null, where = '', usedRun = false;
  if (window.showDirectoryPicker) {
    try {
      if (!dir && !opts.oneOff) { dir = await runDirReady(true); usedRun = !!dir; }
      else if (dir && opts.usedRun) usedRun = true;
      if (!dir) { dir = await window.showDirectoryPicker({ id: opts.oneOff ? 'rgui-save' : 'rgui-runs', mode: 'readwrite' }); if (!opts.oneOff && await hasMarker(dir)) { await rememberRunDir(dir); usedRun = true; } }
      const target = usedRun ? await dir.getDirectoryHandle(base, { create: true }) : dir;
      if (!opts.overwrite && !opts.copy && name !== ui.lastSaved && await fileExists(target, name)) { ui.overwriteAsk = { dir, usedRun, oneOff: !!opts.oneOff, name: (usedRun ? base + '\\' : '') + name }; render(); return; }
      ui.overwriteAsk = null;
      await writeInto(target, [[name, await R.workbookBuffer(S)], [bat, R.launcherText(name, usedRun ? RUN_WRAP : ui.wrap)]]);
      where = usedRun ? 'the folder "' + dir.name + '\\' + base + '" (your run folder; results will appear in its Results folder)' : 'the folder "' + dir.name + '"';
      if (!usedRun && !(await hasMarker(dir))) where += '. This is not the package\'s My_Runs folder, so the launcher may ask you where RUN_MODEL.bat is';
    } catch (e) { if (e && e.name === 'AbortError') { toast('Save cancelled: nothing was saved. Click Save again and choose the folder (or use "Save in a different folder...").', 'warn'); return; } where = ''; dir = null; }
  }
  if (!where) { download(name, await R.workbookBuffer(S), XLSX_TYPE); download(bat, R.launcherText(name, RUN_WRAP), 'text/plain'); where = 'your Downloads folder. In the My_Runs folder of the package, make a folder named ' + base + ' and move BOTH files into it'; }
  S.notes = []; ui.dirty = false; ui.savedTo = where; ui.fileName = name; ui.lastSaved = name; ui.lastSavedAt = new Date();
  toast('Saved ' + name + ' and ' + bat + ' in ' + where + (errs ? '. Note: ' + errs + ' problem(s) remain; the run will stop and list them.' : '.'), errs ? 'warn' : 'ok'); render();
}
async function openFile(file, opts) {
  try {
    const st = await R.readWorkbook(await file.arrayBuffer());
    if (!st.found.length) { toast('That file has none of the expected sheets. Is it an input workbook made by this tool?', 'bad'); return false; }
    if (opts && opts.sheet) { const sh = st.sheets[opts.sheet]; if (!st.found.includes(opts.sheet)) { toast('The sheet ' + opts.sheet + ' was not found in that file.', 'bad'); return false; } S.sheets[opts.sheet] = sh; markDirty(); toast('Imported ' + opts.sheet + ' (' + R.entryRows(opts.sheet, sh).length + ' rows).', 'ok'); return true; }
    S = st; ui.fileName = file.name; ui.openedName = file.name.replace(/\.xlsx$/i, ''); ui.saveName = ''; ui.dirty = false; ui.lastSavedAt = null; ui.lastSaved = ''; ui.started = true; ui.savedTo = ''; ui.exampleNote = ''; ui.pendingExample = null; ui.prevMode = null;
    toast('Opened ' + file.name + (st.notes.length ? '. ' + st.notes.join(' ') : '.'), st.notes.length ? 'warn' : 'ok'); return true;
  } catch (e) { if (e && /comments/.test(String(e.message))) { toast("'" + file.name + "' has cell comments (notes) that this page cannot read, so it was not opened. Nothing is wrong with the file: the R tools read it fine. To open it here, delete the comments in Excel (Review > Delete), save, and open it again.", 'bad'); return false; }
    toast("'" + file.name + "' could not be opened as an Excel workbook. It must be a real .xlsx file (not .csv, .xls or .ods, and not just renamed) made from the template, and not damaged. Technical detail: " + (e && e.message ? String(e.message).split('.')[0] : e), 'bad'); return false; }
}
function pickFile(cb) { const inp = h('input', { type: 'file', accept: '.xlsx', style: 'display:none', onchange: async () => { if (inp.files[0]) await cb(inp.files[0]); inp.remove(); } }); document.body.appendChild(inp); inp.click(); }
async function blankTemplate(sheet) { const buf = await R.workbookBuffer(R.newState(), sheet ? { blank: true, only: sheet } : { blank: true }); download(sheet ? 'Template_' + sheet + '.xlsx' : 'GUIsmores_input_TEMPLATE.xlsx', buf, XLSX_TYPE); }

// ------------------------------------------------------------------ live checks
let checkTimer = null;
function scheduleChecks() { clearTimeout(checkTimer); checkTimer = setTimeout(refreshChecks, 120); }
function updateCounts() {   // the row counters (sheet title and tabs) follow every edit, not only the next full redraw
  document.querySelectorAll('.tabs .tab[data-sheet]').forEach((b) => { const sh = b.getAttribute('data-sheet'), c = b.querySelector('.cnt'); if (c && S.sheets[sh]) c.textContent = String(R.entryRows(sh, S.sheets[sh]).length); });
  document.querySelectorAll('.sheethead .count[data-sheet]').forEach((c) => { const sh = c.getAttribute('data-sheet'); if (S.sheets[sh]) { const n = R.entryRows(sh, S.sheets[sh]).length; c.textContent = n + ' row' + (n === 1 ? '' : 's') + ' entered'; } });
}
function refreshChecks() {
  ui.issues = R.checkAll(S, null); updateCounts();
  paintMarks(); const e = ui.issues.filter((i) => i.kind === 'error').length, w = ui.issues.length - e;
  const b = $('#badge'); if (b) { b.textContent = e ? e + ' problem' + (e > 1 ? 's' : '') : (w ? 'no problems, ' + w + ' warning' + (w > 1 ? 's' : '') : 'no problems found'); b.className = 'badge ' + (e ? 'bad' : (w ? 'warn' : 'ok')); }
  const p = $('#checkpanel'); if (p) fillCheckPanel(p);
}
function sheetIssues(sheet) { return R.checkSheet(S, sheet).concat(ui.issues.filter((i) => i.sheet === sheet && !R.checkSheet(S, sheet).some((j) => j.msg === i.msg))); }
function paintMarks() {
  const g = $('#grid'); if (g) {
    const sheet = g.dataset.sheet; const list = sheetIssues(sheet); const cols = R.colInfo(sheet);
    g.querySelectorAll('.bad,.warncell').forEach((el) => { el.classList.remove('bad', 'warncell'); el.removeAttribute('title'); });
    const msgs = new Map();
    for (const i of list) {
      if (i.row === null || i.row === undefined) continue; const ri = i.row - 2; const ci = i.col ? cols.findIndex((c) => c.name === i.col) : -1;
      const el = ci >= 0 ? g.querySelector(`[data-r="${ri}"][data-c="${ci}"]`) : g.querySelector(`.rn[data-r="${ri}"]`); if (!el) continue;
      const key = ri + ':' + ci; msgs.set(key, (msgs.get(key) ? msgs.get(key) + '\n' : '') + i.msg + (i.fix ? ' (' + i.fix + ')' : ''));
      el.classList.add(i.kind === 'error' ? 'bad' : 'warncell'); el.title = msgs.get(key);
    }
    const sl = $('#sheetissues'); if (sl) { sl.innerHTML = ''; for (const i of list.filter((x) => x.row === null || x.row === undefined)) sl.appendChild(h('div', { class: 'note ' + (i.kind === 'error' ? 'bad' : 'warn') }, i.msg, i.fix ? ' (' + i.fix + ')' : '')); }
  }
  document.querySelectorAll('[data-setting]').forEach((el) => { const k = el.dataset.setting; const is = ui.issues.filter((i) => i.sheet === 'Settings' && i.col === k); el.classList.toggle('bad', is.length > 0); el.title = is.map((i) => i.msg + (i.fix ? ' (' + i.fix + ')' : '')).join('\n'); });
  document.querySelectorAll('[data-fb]').forEach((el) => { const k = el.dataset.fb; const is = ui.issues.filter((i) => i.sheet === 'Settings' && i.col === k); el.textContent = is.map((i) => i.msg + (i.fix ? ' (' + i.fix + ')' : '')).join(' '); });
}
// a few plain-language lines about the data and depth range as the run will see them, so a student can see whether they match what was meant
function checkSummary() {
  const on = chosen(); if (!on.length) return null; const st = S.settings, val = (k) => (R.isBlank(st[k]) ? '' : String(st[k]).trim()), bits = [];
  const ageTools = on.filter((t) => ['clam', 'Bacon', 'rplum'].includes(t.key));
  if (on.some((t) => t.sheets.includes('Dates'))) {
    const rows = R.entryRows('Dates', S.sheets['Dates']).map((x) => x.r), ci = (n) => R.colIdx('Dates', n);
    const cal = rows.filter((r) => ['cal BP', 'b2k', 'C.E.', 'B.C.E.'].includes(String(r[ci('Age type')]).trim())).length, ex = rows.filter((r) => String(r[ci('Include in model')]).trim() === 'No').length;
    const n14 = rows.length - cal; const parts = [n14 + ' radiocarbon or other measured date' + (n14 === 1 ? '' : 's')]; if (cal) parts.push(cal + ' calendar-age anchor' + (cal === 1 ? '' : 's') + ' (for example the core top)');
    bits.push(h('div', null, h('b', null, 'Dates: '), parts.join(' + ') + (ex ? '; ' + ex + ' excluded from the model but still drawn' : '; all included') + '.'));
  }
  if (ageTools.length) {
    const tn = on.some((t) => t.key === 'clam') ? R.clamTypeNum(getOpt('clam', 'type')) : null; const cv = val('Default calibration curve') || 'curve not set', pbc = val('Post-bomb curve');
    const nm = ageTools.map((t) => t.key === 'clam' ? 'clam (' + (tn ? 'curve type ' + tn + ', ' + R.CLAM_CURVES[tn - 1].name : 'curve type not chosen yet') + ')' : t.label);
    bits.push(h('div', null, h('b', null, 'Age models: '), nm.join(', ') + '. Calibration curve for the dates: ' + cv + (pbc && pbc !== 'none' ? '; post-bomb curve ' + pbc : '; no post-bomb curve') + ' (a date row can use its own curve).'));
    const sr = R.entryRows('Structure', S.sheets['Structure'] || []), ti = R.colIdx('Structure', 'Type'), de = R.colIdx('Structure', 'Depth'), bi = R.colIdx('Structure', 'Depth bottom');
    const by = { Hiatus: [], Boundary: [], Slump: [] };
    for (const { r } of sr) { const ty = String(r[ti] ?? '').trim(); if (by[ty]) by[ty].push(ty === 'Slump' ? String(r[de]).trim() + ' to ' + String(r[bi]).trim() : String(r[de]).trim()); }
    const u = val('Depth unit') || 'unit not set', sp = [];
    if (by.Hiatus.length) sp.push((by.Hiatus.length === 1 ? 'a hiatus' : by.Hiatus.length + ' hiatuses') + ' at ' + by.Hiatus.join(', ') + ' ' + u + ' (a gap in deposition; ' + ageTools.map((t) => t.label).join(', ') + ' use it)');
    if (by.Boundary.length) sp.push((by.Boundary.length === 1 ? 'a boundary' : by.Boundary.length + ' boundaries') + ' at ' + by.Boundary.join(', ') + ' ' + u + ' (Bacon and rplum only: sections with their own accumulation rate, no gap)');
    if (by.Slump.length) sp.push((by.Slump.length === 1 ? 'a slump' : by.Slump.length + ' slumps') + ' at ' + by.Slump.join('; ') + ' ' + u + ' (taken out of the model; Bacon and clam only)');
    bits.push(h('div', null, h('b', null, 'Structure: '), sp.length ? sp.join('; ') + '. They are marked on the summary figure.' : 'none (no hiatus, boundary or slump: one continuous section).'));
  }
  if (on.some((t) => t.key === 'rplum')) bits.push(h('div', null, h('b', null, 'Pb-210: '), R.entryRows('Pb210', S.sheets['Pb210']).length + ' slices; supported Pb-210 from ' + (!R.isBlank(st['Supported Pb-210 (Bq/kg)']) ? 'the value given in Settings (' + val('Supported Pb-210 (Bq/kg)') + ' Bq/kg)' : (val('Ra-226 case') === '2' ? 'the Ra-226 columns' : 'the deepest points of the profile')) + '.'));
  if (ageTools.length) { const u = val('Depth unit') || 'unit not set'; bits.push(h('div', null, h('b', null, 'Output depths: '), (val('Age model output depth minimum') ? 'from ' + val('Age model output depth minimum') + ' ' + u : (on.some((t) => t.key === 'rplum') ? (ageTools.length > 1 ? 'from the shallowest date (Bacon, clam) or the core surface, 0 (rplum)' : 'from the core surface, 0') : 'from the shallowest date')) + (val('Age model output depth maximum') ? ' to ' + val('Age model output depth maximum') + ' ' + u : (on.some((t) => t.key === 'rplum') ? ' to the deepest date or Pb-210 slice' : ' to the deepest date')) + ', every ' + (val('Age model output depth step') || '1') + ' ' + u + (val('Age model output depth step') ? '' : ' (the step is blank, so 1 is used)') + '.')); }
  return h('div', { class: 'chksum' }, bits);
}
function fillCheckPanel(p) {
  p.innerHTML = ''; const list = ui.issues; const rs = checkSummary(); if (rs) p.appendChild(rs);
  if (!list.length) { p.appendChild(h('div', { class: 'okline' }, chosen().length ? 'No problems found by the checks this page can do. R repeats those checks strictly, and a few more, when you run it.' : 'Nothing is set to run yet. Choose what you want to do first.')); return; }
  for (const i of list) {
    p.appendChild(h('div', { class: 'issue ' + i.kind }, h('span', { class: 'tag' }, i.kind === 'error' ? 'Problem' : 'Warning'),
      h('span', { class: 'where' }, i.sheet + (i.col ? ' / ' + i.col : '') + (i.row ? ' / row ' + i.row : '')), ' ', i.msg, i.fix ? h('span', { class: 'fix' }, ' How to fix: ' + i.fix) : null,
      h('button', { class: 'link', onclick: () => gotoIssue(i) }, 'go to')));
  }
}
function gotoIssue(i) {
  if (i.sheet === 'Settings') { if (ui.mode === 'wizard') ui.step = 2; else ui.view = { kind: 'settings' }; }
  else { const t = R.TOOLS.find((x) => x.sheets.includes(i.sheet)); if (ui.mode === 'wizard') { ui.step = 1; ui.sheetTab = i.sheet; } else { ui.view = i.sheet === 'Model_options' ? { kind: 'sheet', sheet: 'Model_options' } : { kind: 'sheet', sheet: i.sheet, tool: t ? t.key : null }; } }
  render(); setTimeout(() => { const el = i.sheet === 'Settings' ? $('[data-setting="' + i.col + '"]') : $(`#grid [data-r="${(i.row || 2) - 2}"][data-c="${Math.max(0, R.colIdx(i.sheet, i.col))}"]`); if (el) { el.scrollIntoView({ block: 'center' }); el.focus && el.focus(); } }, 50);
}

// ------------------------------------------------------------------ hybrid: settings in the page, long data lists in Excel
function chosenSheets() {
  const on = chosen(); if (!on.length) return null; const sh = [];
  for (const t of on) for (const x of t.sheets) if (!sh.includes(x)) sh.push(x); if (!sh.includes('Model_options')) sh.push('Model_options'); return sh;
}
async function hybridTemplate() {
  const sheets = chosenSheets();
  const buf = await R.workbookBuffer(S, { blank: true, keep: ['Model_options'], sheets: sheets || undefined, note: 'Made by GUIsmores: the Settings and Model_options sheets already hold the choices made on the page. Enter your data in the sheets with yellow headers, save, then run it with the launcher (or open it in the workbench to check it first).' });
  download(baseName() + '_template_for_Excel.xlsx', buf, XLSX_TYPE);
  toast('Downloaded ' + baseName() + '_template_for_Excel.xlsx: your Settings and options are filled in; the data sheets are empty. Fill them in Excel, then use "Import data from Excel" or run it directly.', 'ok');
}
async function importDataKeep(file) {
  try {
    const st2 = await R.readWorkbook(await file.arrayBuffer()); if (!st2.found.length) { toast('That file has none of the expected sheets.', 'bad'); return; }
    const rep = R.mergeData(S, st2); markDirty();
    const diff = rep.settingsDiffer.length ? ' The file\'s Settings were NOT used (your page settings were kept); they differ in: ' + rep.settingsDiffer.slice(0, 6).join(', ') + (rep.settingsDiffer.length > 6 ? ', and ' + (rep.settingsDiffer.length - 6) + ' more' : '') + '.' : '';
    toast(rep.sheets.length ? 'Imported ' + rep.rows + ' row(s) into ' + rep.sheets.join(', ') + '.' + diff : 'No data rows were found in the data sheets of that file.' + diff, rep.sheets.length ? (diff ? 'warn' : 'ok') : 'warn');
    ui.exampleNote = ''; render();
  } catch (e) { toast('Could not read that file: ' + (e && e.message ? e.message : e), 'bad'); }
}
function hybridBar() {
  return h('details', { class: 'hybrid' }, h('summary', null, 'Long list of samples? Enter the data in Excel instead'),
    h('div', { class: 'hybridbody' },
      h('p', null, 'Set the models, options and Settings on this page, then do the long data lists in Excel, where pasting thousands of rows is easier. Nothing is lost either way.'),
      h('ol', null, h('li', null, 'Make your choices here: the strip above, the options on this step and the Settings step that follows it.'), h('li', null, 'Download the template: it already holds your Settings and options, with empty data sheets for the tools you chose.'), h('li', null, 'Fill the yellow-headed sheets in Excel and save the file.'), h('li', null, 'Either run it straight away with the launcher (use "Save and run" once to get a launcher), or click "Import data from Excel" to bring the data back here and check it. Your page Settings are kept; any differences in the file are listed.')),
      h('div', { class: 'btnrow' },
        h('button', { class: 'btn small primary', onclick: hybridTemplate }, 'Download Excel template with my settings'),
        h('button', { class: 'btn small', onclick: () => pickFile(importDataKeep) }, 'Import data from Excel (keep my settings)'),
        h('button', { class: 'btn small', onclick: async () => { const buf = await R.workbookBuffer(S); download(baseName() + '.xlsx', buf, XLSX_TYPE); } }, 'Download everything so far (.xlsx)'))));
}

// ------------------------------------------------------------------ worked examples
const EX = window.EXAMPLES || [];
const EX_GROUPS = [['fictional', 'Fictional teaching examples', 'Made up to show every column and feature.'], ['package', 'Example cores from the R packages', 'The datasets that come with rbacon, clam, rplum and coffee. These are the cores used to check GUIsmores against plain R, so you can compare your results with the package documentation.']];
ui.exLoaded = {}; ui.exCore = null;   // what the last worked example put in (to tell untouched example data from the user's own)
function rememberExample(ex, sheets) { for (const s of sheets) ui.exLoaded[s] = R.sheetSnap(S, s); ui.exCore = { 'Core ID': S.settings['Core ID'], 'Core name': S.settings['Core name'] }; }
function startFromExample(ex) {
  S = R.exampleState(ex); ui.exLoaded = {}; rememberExample(ex, Object.keys(ex.sheets)); ui.prevMode = null; ui.fileName = ''; ui.saveName = ''; ui.openedName = ''; ui.started = true; ui.goalsOpen = {}; ui.savedTo = ''; ui.dirty = true; ui.pendingExample = null;
  ui.exampleNote = ex.label + '. ' + ex.blurb; ui.mode = 'wizard'; ui.step = 1;
  const first = R.TOOLS.find((t) => ex.tools.includes(t.key)); ui.sheetTab = first ? first.sheets[0] : null; ui.view = first ? { kind: 'sheet', sheet: first.sheets[0], tool: first.key } : { kind: 'settings' };
  render(); toast('Loaded the example dataset "' + ex.label + '". Save it under your own name before changing it.', 'ok');
}
function loadToolExample(ex, tool) {
  const rep = R.applyToolExample(S, ex, tool, ui.exCore); rememberExample(ex, rep.sheets); ui.pendingExample = null; ui.exampleNote = ex.label + '. ' + ex.blurb; markDirty();
  toast('Loaded "' + ex.label + '" for ' + tool.label + ': ' + rep.sheets.join(', ') + (rep.options ? ', ' + rep.options + ' option row(s)' : '') + '. ' + (rep.settings.length ? 'Settings changed to match the example: ' + rep.settings.slice(0, 6).join('; ') + (rep.settings.length > 6 ? '; and ' + (rep.settings.length - 6) + ' more' : '') + '.' : 'Your Settings already matched.'), 'ok');
  render();
}
function exampleMenu(toolKey) {
  const tool = toolBy(toolKey); if (!tool) return null; const exs = R.examplesFor(tool); if (!exs.length) return null;
  const sel = h('select', { class: 'exsel', title: 'Fill this tool with an example dataset (fictional, or from an R package)' }, h('option', { value: '' }, 'Load example data...'), exs.map((e) => h('option', { value: e.id }, e.label)));
  sel.addEventListener('change', () => { const ex = exs.find((e) => e.id === sel.value); if (!ex) return; const hit = R.exampleOverwrites(S, ex, tool, ui.exLoaded); if (hit.length) { ui.pendingExample = { id: ex.id, tool: tool.key, hit }; render(); } else loadToolExample(ex, tool); });
  return sel;
}
function pendingBar(toolKey) {
  const p = ui.pendingExample; if (!p || p.tool !== toolKey) return null; const ex = EX.find((e) => e.id === p.id); const tool = toolBy(p.tool); if (!ex || !tool) return null;
  return h('div', { class: 'note warn pend' }, 'You already have data in ' + p.hit.join(', ') + '. Replace it with the example "' + ex.label + '"? Your Settings will also be adjusted to match.', h('button', { class: 'btn small danger', onclick: () => loadToolExample(ex, tool) }, 'Replace with example'), h('button', { class: 'btn small', onclick: () => { ui.pendingExample = null; render(); } }, 'Cancel'));
}
const exBanner = () => (ui.exampleNote ? h('div', { class: 'note ok exb' }, h('b', null, 'Example dataset: '), ui.exampleNote + ' These data are for learning (fictional, or an example core from an R package). Change the Core ID and Core name before using the file for real work.') : null);

// ------------------------------------------------------------------ grid (one worksheet)
function ensureRows(sheet, n) { const rows = S.sheets[sheet]; const w = R.colInfo(sheet).length; while (rows.length < n) rows.push(new Array(w).fill('')); for (const r of rows) while (r.length < w) r.push(''); }
function setCell(sheet, ri, ci, v) { ensureRows(sheet, ri + 1); S.sheets[sheet][ri][ci] = v; markDirty(); }
function gridLists(sheet) { return SC.sheets[sheet].lists || {}; }
// ---- Model_options: Model -> Parameter -> Value/Unit dropdowns driven by SC.options (same table as the contract)
const optModel = (m) => (SC.options || []).find((x) => x.model === String(m || '').trim());
const optParam = (m, p) => { const o = optModel(m); return o ? o.params.find((x) => x.name === String(p || '').trim()) : null; };
function optionCell(sheet, ri, ci, c, v, td) {
  const row = S.sheets[sheet][ri]; const model = row[0], param = row[1]; const pd = optParam(model, param); const md = optModel(model);
  const mk = (list, cur, placeholder) => { const sel = h('select', { 'data-r': ri, 'data-c': ci }, h('option', { value: '' }, placeholder || ''), list.filter((o) => o !== '').map((o) => h('option', { value: o }, o))); if (cur && !list.includes(cur)) sel.appendChild(h('option', { value: cur }, cur)); sel.value = cur || ''; return sel; };
  let ctl;
  if (ci === 0) {
    const mine = new Set(chosen().map((t) => t.key)); const first = SC.options.filter((o) => mine.has(o.tool)), rest = SC.options.filter((o) => !mine.has(o.tool));
    ctl = h('select', { 'data-r': ri, 'data-c': ci }, h('option', { value: '' }, ''), first.length ? h('optgroup', { label: 'For your chosen tools' }, first.map((o) => h('option', { value: o.model }, o.model))) : null, h('optgroup', { label: first.length ? 'Other models and tools' : 'Models and tools' }, rest.map((o) => h('option', { value: o.model }, o.model))));
    if (v && !optModel(v)) ctl.appendChild(h('option', { value: v }, v)); ctl.value = v;
    ctl.addEventListener('change', () => { cellEdited(sheet, ri, ci, ctl.value); const m = optModel(ctl.value); if (!m || !m.params.some((x) => x.name === String(row[1] || '').trim())) { row[1] = ''; row[2] = ''; row[3] = ''; } render(); });
  } else if (ci === 1) {
    ctl = md ? mk(md.params.map((x) => x.name), v, '(choose)') : h('select', { 'data-r': ri, 'data-c': ci, disabled: !v }, h('option', { value: '' }, '(Model first)'), v ? h('option', { value: v, selected: true }, v) : null);
    ctl.addEventListener('change', () => { cellEdited(sheet, ri, ci, ctl.value); const np = optParam(row[0], ctl.value); if (np) { if (!np.units.includes(String(row[3] || '').trim())) row[3] = np.units.includes('') ? '' : np.units[0]; if (np.choices.length && !np.choices.includes(String(row[2] || '').trim())) row[2] = ''; } render(); });
  } else if (ci === 2 && pd && pd.choices.length) {
    ctl = mk(pd.choices, v, '(choose)'); ctl.addEventListener('change', () => cellEdited(sheet, ri, ci, ctl.value));
  } else if (ci === 3 && pd) {
    ctl = mk(pd.units.length > 1 || pd.units[0] !== '' ? pd.units : [], v, pd.units.length === 1 && pd.units[0] === '' ? '(no unit)' : ''); if (pd.units.length === 1 && pd.units[0] === '' && !v) ctl.disabled = true;
    ctl.addEventListener('change', () => cellEdited(sheet, ri, ci, ctl.value));
  } else {
    ctl = h('input', { type: 'text', value: v, 'data-r': ri, 'data-c': ci, autocomplete: 'off', spellcheck: 'false', placeholder: ci === 2 && pd ? pd.hint : '' });
    ctl.addEventListener('input', () => cellEdited(sheet, ri, ci, ctl.value));
  }
  td.appendChild(ctl);
}
function optionsRef() {
  const rows = S.sheets['Model_options'].filter((r) => optParam(r[0], r[1]));
  const one = (m, p) => h('tr', null, h('td', null, h('b', null, p.name), p.req ? h('span', { class: 'rq' }, ' required') : null), h('td', null, p.definition), h('td', null, p.units.filter((u) => u).join(' / ') || '-'), h('td', null, p.choices.length ? p.choices.join(' / ') : p.hint || '-'), h('td', null, p.default || '-'));
  const head = h('tr', null, ['Parameter', 'What it does', 'Unit', 'Allowed values', 'Default'].map((t) => h('th', null, t)));
  return h('div', { class: 'optref' },
    rows.length ? h('div', null, h('h4', null, 'What your rows mean'), h('table', { class: 'helptab' }, h('tr', null, ['Row', 'What it does', 'Unit', 'Allowed values', 'Default'].map((t) => h('th', null, t))),
      rows.map((r) => { const m = optModel(r[0]), p = optParam(r[0], r[1]); return h('tr', null, h('td', null, h('b', null, m.model + ' \u00b7 ' + p.name), h('div', { class: 'sub' }, m.r)), h('td', null, p.definition), h('td', null, p.units.filter((u) => u).join(' / ') || '-'), h('td', null, p.choices.length ? p.choices.join(' / ') : p.hint || '-'), h('td', null, p.default || '-')); }))) : h('p', { class: 'hint' }, 'Pick a Model and a Parameter in the table; what the option does appears here.'),
    h('details', null, h('summary', null, 'All options for every model and tool'), SC.options.map((m) => h('div', { class: 'optmodel' }, h('h4', null, m.model, h('span', { class: 'sub' }, ' \u2013 ' + m.r)), h('table', { class: 'helptab' }, head.cloneNode(true), m.params.map((p) => one(m, p)))))));
}
function renderGrid(sheet) {
  const cols = R.colInfo(sheet); const lists = gridLists(sheet);
  const used = S.sheets[sheet].reduce((n, r, i) => (r.some((v) => !R.isBlank(v)) ? i + 1 : n), 0);
  ensureRows(sheet, Math.max(used + 5, 12));
  const rows = S.sheets[sheet]; const table = h('table', { class: 'grid', id: 'grid', 'data-sheet': sheet });
  const head = h('tr', null, h('th', { class: 'rn' }, '#'));
  cols.forEach((c) => head.appendChild(h('th', { class: c.req ? 'req' : 'opt', title: (c.req ? 'REQUIRED. ' : 'Optional. ') + (c.note || ''), style: 'min-width:' + Math.max(70, c.width * 7 + 14) + 'px' }, c.name.replace(' (calculated)', ''), c.req ? ' *' : '', h('button', { type: 'button', class: 'info', 'aria-label': 'About the column ' + c.name, title: 'What does this column do?', onclick: (e) => { e.stopPropagation(); showColHelp(e.currentTarget, sheet, c); } }, 'i'))));
  head.appendChild(h('th', { class: 'rn' }, ''));
  table.appendChild(h('thead', null, head));
  const body = h('tbody', null);
  rows.forEach((r, ri) => {
    const tr = h('tr', null, h('td', { class: 'rn', 'data-r': ri }, String(ri + 2)));
    cols.forEach((c, ci) => {
      const td = h('td', null); const v = r[ci] === undefined ? '' : r[ci];
      if (R.isCalc(c)) { td.appendChild(h('span', { class: 'calc', 'data-r': ri, 'data-c': ci, 'data-calc': '1' }, R.calcCalBP(r[R.colIdx(sheet, 'Age type')], r[R.colIdx(sheet, 'Age')]))); }
      else if (sheet === 'Model_options' && ci < 4) optionCell(sheet, ri, ci, c, v, td);
      else if (lists[c.name]) {
        const sel = h('select', { 'data-r': ri, 'data-c': ci }, h('option', { value: '' }, ''), lists[c.name].map((o) => h('option', { value: o, selected: o === v }, o)));
        if (v && !lists[c.name].includes(v)) sel.appendChild(h('option', { value: v, selected: true }, v)); sel.value = v;
        sel.addEventListener('change', () => cellEdited(sheet, ri, ci, sel.value)); td.appendChild(sel);
      } else {
        const inp = h('input', { type: 'text', value: v, 'data-r': ri, 'data-c': ci, autocomplete: 'off', spellcheck: 'false' });
        inp.addEventListener('input', () => cellEdited(sheet, ri, ci, inp.value));
        inp.addEventListener('keydown', (e) => { if (e.key === 'Enter' || e.key === 'ArrowDown') { e.preventDefault(); const n = $(`#grid [data-r="${ri + 1}"][data-c="${ci}"]`); if (n) n.focus(); } else if (e.key === 'ArrowUp') { e.preventDefault(); const n = $(`#grid [data-r="${ri - 1}"][data-c="${ci}"]`); if (n) n.focus(); } });
        td.appendChild(inp);
      }
      tr.appendChild(td);
    });
    tr.appendChild(h('td', { class: 'rn' }, h('button', { class: 'x', title: 'Delete this row', onclick: () => { S.sheets[sheet].splice(ri, 1); markDirty(); render(); } }, '×')));
    body.appendChild(tr);
  });
  body.addEventListener('paste', (e) => {
    const t = e.target; if (!t || t.dataset.r === undefined) return; const text = (e.clipboardData || window.clipboardData).getData('text');
    if (!/[\t\n]/.test(text.replace(/\r?\n$/, ''))) return; e.preventDefault();
    const lines = text.replace(/\r\n/g, '\n').replace(/\n$/, '').split('\n'); const r0 = +t.dataset.r, c0 = +t.dataset.c;
    ensureRows(sheet, r0 + lines.length + 3);
    lines.forEach((ln, dr) => ln.split('\t').forEach((val, dc) => { const ci = c0 + dc; if (ci >= cols.length || R.isCalc(cols[ci])) return; S.sheets[sheet][r0 + dr][ci] = val.trim(); }));
    markDirty(); render(); toast('Pasted ' + lines.length + ' row(s).', 'ok');
  });
  table.appendChild(body); return table;
}
// (i) popup beside a grid header: the full description, required/optional and the allowed choices
function closeColHelp() { const o = document.getElementById('colpop'); if (o) o.remove(); }
function showColHelp(anchor, sheet, c) {
  const was = document.getElementById('colpop'); closeColHelp(); if (was && was.dataset.key === sheet + '|' + c.name) return;
  const lst = gridLists(sheet)[c.name]; const calc = R.isCalc(c);
  const box = h('div', { id: 'colpop', class: 'colpop', 'data-key': sheet + '|' + c.name, role: 'dialog' },
    h('div', { class: 'cp-h' }, h('b', null, c.name.replace(' (calculated)', '')), h('span', { class: 'cp-tag ' + (c.req ? 'rq' : 'op') }, calc ? 'calculated' : c.req ? 'required' : 'optional'), h('button', { type: 'button', class: 'x', 'aria-label': 'Close', onclick: closeColHelp }, '\u00d7')),
    h('p', null, c.note || 'No further note.'),
    lst ? h('p', { class: 'cp-ch' }, h('b', null, 'Choices: '), lst.join(', ')) : null,
    calc ? h('p', { class: 'cp-ch' }, 'Filled in by the page; you cannot type here.') : null);
  document.body.appendChild(box);
  const r = anchor.getBoundingClientRect(); const bw = box.offsetWidth; box.style.left = Math.max(8, Math.min(window.innerWidth - bw - 8, r.left - 10)) + 'px'; box.style.top = Math.min(window.innerHeight - box.offsetHeight - 8, r.bottom + 6) + 'px';
}
document.addEventListener('keydown', (e) => { if (e.key === 'Escape') closeColHelp(); });
document.addEventListener('click', (e) => { const o = document.getElementById('colpop'); if (o && !o.contains(e.target) && !(e.target.classList && e.target.classList.contains('info'))) closeColHelp(); });
function cellEdited(sheet, ri, ci, v) {
  setCell(sheet, ri, ci, v); const cols = R.colInfo(sheet);
  if (['Age type', 'Age'].includes(cols[ci].name)) { const calc = $(`#grid [data-r="${ri}"][data-calc]`); const r = S.sheets[sheet][ri]; if (calc) calc.textContent = R.calcCalBP(r[R.colIdx(sheet, 'Age type')], r[R.colIdx(sheet, 'Age')]); }
  scheduleChecks();
}
// ---- core-top (surface) date: the year the core was collected, entered as a calendar-age row so nobody has to guess how
function surfaceRowIdx() { const rows = S.sheets['Dates'] || [], iT = R.colIdx('Dates', 'Material detail'), iD = R.colIdx('Dates', 'Depth'), iA = R.colIdx('Dates', 'Age type'); return rows.findIndex((r) => String(r[iT] || '').toLowerCase().startsWith('core top') && String(r[iA] || '').trim() === 'C.E.' && Number(r[iD]) === 0); }
function addSurfaceDate() {
  const f = ui.surf; if (!f) return; const yr = Number(String(f.year).trim()), er = Number(String(f.err).trim());
  const thisYear = new Date().getFullYear();
  if (!String(f.year).trim() || !Number.isFinite(yr)) { f.msg = 'Type the year the core was collected as a number, for example 2019 (or 2019.5 if you know it was mid-year).'; render(); return; }
  if (yr < 1000 || yr > thisYear) { f.msg = yr + ' is not a possible collection year: it must be a year from 1000 up to ' + thisYear + ' (a core cannot have been collected in the future).'; render(); return; }
  if (!String(f.err).trim() || !Number.isFinite(er) || er <= 0) { f.msg = 'Type how many years the collection year could be off, as a number above 0 (1 is fine if you know the date well).'; render(); return; }
  ensureRows('Dates', 1); const cols = R.colInfo('Dates'), w = cols.length, col = (n) => R.colIdx('Dates', n);
  const row = new Array(w).fill(''); row[col('Lab ID')] = 'Surface'; row[col('Depth')] = '0'; row[col('Age type')] = 'C.E.'; row[col('Age')] = String(yr); row[col('Error')] = String(er); row[col('Include in model')] = 'Yes'; row[col('Material')] = 'other'; row[col('Material detail')] = 'core top (coring year)'; row[col('Notes')] = 'Calendar anchor: the year the core was collected; no 14C columns apply';
  const at = surfaceRowIdx(); let msg;
  if (at >= 0) { for (const n of ['Age', 'Error']) S.sheets['Dates'][at][col(n)] = row[col(n)]; msg = 'The core-top row (row ' + (at + 2) + ') was updated to ' + yr + ' C.E., error ' + er + ' yr.'; }
  else { S.sheets['Dates'].unshift(row); msg = 'Added a core-top row at the top of the table: Surface, depth 0, ' + yr + ' C.E., error ' + er + ' yr.'; }
  ui.surf = null; markDirty(); render(); toast(msg, 'ok');
}
function surfaceForm() {
  const f = ui.surf; if (!f) return null; const at = surfaceRowIdx();
  const yin = h('input', { type: 'text', value: f.year, inputmode: 'decimal', placeholder: 'e.g. 2019', style: 'max-width:110px', oninput: () => { f.year = yin.value; } });
  const ein = h('input', { type: 'text', value: f.err, inputmode: 'decimal', placeholder: 'e.g. 1', style: 'max-width:90px', oninput: () => { f.err = ein.value; } });
  return h('div', { class: 'note surf' },
    h('b', null, 'Core-top (surface) date. '), 'This adds one row that tells the model the age of the sediment surface: depth 0, age type C.E., the year you collected the core. ' + (at >= 0 ? 'The table already has a core-top row (row ' + (at + 2) + '); adding again updates it.' : ''),
    h('div', { class: 'surfrow' }, h('label', null, 'Year the core was collected (C.E.) '), yin, h('label', null, ' Error (years) '), ein, h('span', { class: 'hint' }, ' The error is how far off that year could be: 1 if you know the date well, a few years if you are unsure.'),
      h('button', { class: 'btn small primary', type: 'button', onclick: addSurfaceDate }, at >= 0 ? 'Update the row' : 'Add the row'), h('button', { class: 'btn small', type: 'button', onclick: () => { ui.surf = null; render(); } }, 'Cancel')),
    f.msg ? h('div', { class: 'surfmsg' }, f.msg) : null);
}
function sheetPanel(sheet, tool) {
  const cols = R.colInfo(sheet); const n = R.entryRows(sheet, S.sheets[sheet]).length;
  const intro = sheet === 'Structure' ? 'Optional. Hiatus: a gap in deposition at one depth (used by clam, Bacon and rplum). Boundary: a depth where the accumulation rate may change abruptly with no gap (Bacon and rplum, not clam). Slump: a section that was deposited at once and is taken out of the model; give its top (Depth) and bottom (Depth bottom) (Bacon and clam, not rplum). Depths are in the Depth unit of Settings. The summary figure marks each one.' : sheet === 'Model_options' ? 'Settings of the models and tools that go beyond the Settings page (one row per value). Only list values you want to set; anything not listed uses the package default, except where a tool says a value is required.' : String(INFO[sheet] || '').replace(/^DATE TOOL\.\s*/, '').replace(/\s*\(only if Run tool [^)]*\)/, '');
  const bl = tool && toolBy(tool) && sheet !== 'Structure' ? toolBy(tool).blurb : '';
  const top = h('div', { class: 'sheethead' },
    h('h3', null, sheet.replace(/_/g, ' '), h('span', { class: 'count', 'data-sheet': sheet }, n + ' row' + (n === 1 ? '' : 's') + ' entered')),
    bl && !intro.startsWith(bl.slice(0, 30)) ? h('p', { class: 'blurb' }, bl) : null,
    intro ? h('p', { class: 'intro' }, intro) : null,
    h('div', { class: 'btnrow' },
      h('button', { class: 'btn small', onclick: () => blankTemplate(sheet) }, 'Download blank template for this sheet'),
      h('button', { class: 'btn small', onclick: async () => pickFile(async (f) => { if (await openFile(f, { sheet })) render(); }) }, 'Import this sheet from a template'),
      h('button', { class: 'btn small', onclick: () => { ensureRows(sheet, S.sheets[sheet].length + 10); render(); } }, 'Add 10 rows'),
      sheet === 'Dates' ? h('button', { class: 'btn small', title: 'Adds the row that gives the age of the sediment surface (the year the core was collected)', onclick: () => { ui.surf = ui.surf ? null : { year: '', err: '', msg: '' }; render(); } }, 'Add core-top (surface) date') : null,
      exampleMenu(tool),
      sheet === 'Model_options' ? h('button', { class: 'btn small primary', onclick: addRequiredOptions }, 'Add the required options for my tools') : null,
      h('button', { class: 'btn small' + (ui.confirmClear === sheet ? ' danger' : ''), onclick: () => { if (ui.confirmClear === sheet) { S.sheets[sheet] = []; ui.confirmClear = null; markDirty(); render(); } else { ui.confirmClear = sheet; render(); } } }, ui.confirmClear === sheet ? 'Click again to clear every row' : 'Clear sheet'),
      h('button', { class: 'btn small', onclick: () => { ui.help = !ui.help; render(); } }, ui.help ? 'Hide column help' : 'Column help')),
    ui.help ? h('table', { class: 'helptab' }, h('tr', null, h('th', null, 'Column'), h('th', null, ''), h('th', null, 'What to enter')), cols.map((c) => h('tr', null, h('td', null, c.name), h('td', { class: c.req ? 'rq' : '' }, c.req ? 'required' : 'optional'), h('td', null, (c.note || '') + (gridLists(sheet)[c.name] ? ' Choices: ' + gridLists(sheet)[c.name].join(', ') + '.' : ''))))) : null,
    pendingBar(tool), sheet === 'Dates' ? surfaceForm() : null,
    h('div', { id: 'sheetissues' }),
    h('div', { class: 'hint' }, 'Type in a cell, or copy cells from Excel and paste them here. Yellow headers (*) are required. Click the (i) in a header for what the column does, and hover over a red cell for the problem.'));
  const wrap = h('div', { class: 'gridwrap' }, renderGrid(sheet));
  return h('div', null, top, wrap, sheet === 'Model_options' ? optionsRef() : null);
}
function addRequiredOptions() {
  const rows = S.sheets['Model_options']; let added = 0;
  for (const t of chosen()) for (const row of (R.OPTION_DEFAULTS[t.key] || [])) {
    if (rows.some((r) => String(r[0]).trim() === row[0] && String(r[1]).trim() === row[1])) continue;
    const empty = rows.findIndex((r) => r.every((v) => R.isBlank(v))); const rr = row.slice(); if (empty >= 0) rows[empty] = rr; else rows.push(rr); added++;
  }
  if (chosen().some((t) => t.key === 'clam') && !rows.some((r) => String(r[0]).trim() === 'clam' && String(r[1]).trim() === 'type')) { const rr = ['clam', 'type', '', '', 'REQUIRED, no default: 1 interpolation, 2 polynomial, 3 cubic spline, 4 smooth spline, 5 loess.']; const empty = rows.findIndex((r) => r.every((v) => R.isBlank(v))); if (empty >= 0) rows[empty] = rr; else rows.push(rr); added++; }
  markDirty(); render(); toast(added ? 'Added ' + added + ' row(s). They are visible in the grid; change any value you like. For clam you must choose the type yourself.' : 'Nothing to add: the required rows are already there.', 'ok');
}

// ------------------------------------------------------------------ settings form
const SET_GROUPS = [
  { title: 'The core or data set', keys: ['Core ID', 'Core name'] },
  { title: 'Depths', keys: ['Depth unit', 'Depth position', '|', 'Age model output depth minimum', 'Age model output depth maximum', 'Age model output depth step'], note: 'Only age models use depths.' },
  { title: 'Calibration and dates', keys: ['Default calibration curve', 'Post-bomb curve', '|', 'Default reservoir offset (yr)', 'Default reservoir offset SD (yr)', '|', 'Confidence interval (probability)', '14C age basis', 'Date summary error model'] },
  { title: 'Figures (colors, font, size, layout, axes)', keys: [], fig: true, note: 'Optional. Colors, font, size, shape, width, resolution and legend apply to every figure the R tools draw (the PNG and the PDF); the tick, minor-tick and grid rows apply to the age-depth figures (Bacon, clam, rplum, coffee strat) and to the date-tool figures with an age axis; the age axis limits and tick intervals (major and minor) apply to the age-depth figures and the cal BP date-tool figures (Calibrate, Combine as one, Overlap, Older or younger, Push normal), not to Pool, Sim date (14C BP) or Time span (years); the depth rows apply to Bacon, clam and rplum. The last two rows deal with needle-like date distributions on long cores: the native-distribution row (Bacon, rplum) hides the distributions drawn on the native Bacon or rplum age-depth figure, and the date-panels row (Bacon, clam, rplum) adds a companion figure with one panel per date, optionally with the age the model gives at that depth, in a separate figure or in a column beside the age-depth plot. They are written to the workbook like any other setting, and the values used are listed in Run info. The picture below is only a sketch of the choices.' },
  { title: 'Pb-210 (rplum only)', keys: ['Pb-210 sampling date (C.E.)', 'Pb-210 activity unit', 'Pb-210 tail points for supported activity', 'Supported Pb-210 (Bq/kg)', 'Supported Pb-210 SD (Bq/kg)', 'Ra-226 case'], only: 'rplum' },
];
const SET_LISTS = { ...RGUI.figLists(), 'Depth unit': ['cm', 'mm'], 'Depth position': ['top', 'mid', 'bottom'], 'Default calibration curve': SC.lists.CURVES, 'Post-bomb curve': SC.lists.POSTBOMB, '14C age basis': SC.lists.AGE_BASIS, 'Date summary error model': ['Normal', 'Student-t'], 'Ra-226 case': ['0', '2'], 'Pb-210 activity unit': ['Bq/kg'] };
const FIG_OPT_NOTE = ' Optional: if this row is missing the default is used; the values used are written to Run info.';
const FIG_KEYS = ['Figure color preset', 'Figure main color', 'Figure accent color', 'Figure background', 'Figure font', 'Figure text size', 'Figure shape', 'Figure width (cm)', 'Figure resolution (dpi)', 'Figure legend', 'Figure age-depth axes', ...SC.fig.axkeys, 'Figure tick marks', 'Figure minor tick marks', 'Figure grid lines', 'Figure native date distributions', 'Figure date panels', 'Figure date panels layout'];
function figChanged() {
  const old = document.getElementById('figpreview'); if (old) old.replaceWith(figPreview());
  const T = RGUI.figTheme(S.settings);   // a color picker with a blank box shows the preset's color
  for (const [k, slot] of [['Figure main color', 'main'], ['Figure accent color', 'accent']]) { const t = document.querySelector(`input[data-setting="${k}"]`); if (t && RGUI.isBlank(t.value)) { const p = t.parentElement.querySelector('input[type=color]'); if (p) p.value = T.cols[slot].toLowerCase().slice(0, 7); } }
}
function colorField(k) {
  const meta = SETTING[k]; const v = S.settings[k] === undefined ? '' : S.settings[k]; const slot = k === 'Figure main color' ? 'main' : 'accent';
  const txt = h('input', { type: 'text', value: v, 'data-setting': k, autocomplete: 'off', spellcheck: 'false', placeholder: 'blank = preset color', style: 'max-width:170px' });
  const pick = h('input', { type: 'color', title: 'Pick a color', style: 'width:46px;padding:0;height:34px;margin-left:8px;vertical-align:middle', value: RGUI.FIG_HEX.test(v) ? v : RGUI.figTheme(S).cols[slot].toLowerCase().replace(/^(#[0-9a-f]{6}).*$/, '$1') });
  const set = (val) => { S.settings[k] = val; markDirty(); scheduleChecks(); figChanged(); };
  txt.addEventListener('input', () => { set(txt.value); if (RGUI.FIG_HEX.test(txt.value.trim())) pick.value = txt.value.trim().toLowerCase(); });
  pick.addEventListener('input', () => { txt.value = pick.value; set(pick.value); });
  const clear = h('button', { class: 'btn small', type: 'button', style: 'margin-left:8px', onclick: () => { txt.value = ''; set(''); pick.value = RGUI.figTheme(S).cols[slot].toLowerCase().replace(/^(#[0-9a-f]{6}).*$/, '$1'); } }, 'Use the preset color');
  return h('div', { class: 'field' }, h('label', null, k), h('div', null, txt, pick, clear), h('div', { class: 'fb', 'data-fb': k }));
}
// ---- the Figures group is split into sub-groups; rows that only matter when another row is on are offered only then (their values stay in the workbook)
const FIG_DEP_KEYS = ['Figure tick marks', 'Figure minor tick marks', 'Figure date panels'];
// rows everyone already understands (colors, font, size, resolution, ticks, grid, axis limits): no description or allowed-values line under them (the workbook still carries the notes)
const QUIET_ROWS = new Set(['Figure color preset', 'Figure main color', 'Figure accent color', 'Figure background', 'Figure font', 'Figure text size', 'Figure shape', 'Figure width (cm)', 'Figure resolution (dpi)', 'Figure tick marks', 'Figure minor tick marks', 'Figure grid lines', 'Figure age axis minimum (cal BP)', 'Figure age axis maximum (cal BP)', 'Figure age axis major tick interval (yr)', 'Figure age axis minor tick interval (yr)', 'Figure depth axis minimum (cm)', 'Figure depth axis maximum (cm)', 'Figure depth axis major tick interval (cm)', 'Figure depth axis minor tick interval (cm)']);
function figFields() {
  const st = S.settings, val = (k, d) => (RGUI.isBlank(st[k]) ? d : String(st[k]).trim());
  const ticksOn = val('Figure tick marks', 'outside') !== 'none', minorOn = ticksOn && val('Figure minor tick marks', 'No') === 'Yes', panelsOn = val('Figure date panels', 'none') !== 'none';
  for (const k of Object.keys(FIELD_OVR)) delete FIELD_OVR[k];
  if (!ticksOn) {   // tick marks are none: the major interval only spaces the numbers on the axis (and grid lines)
    FIELD_OVR['Figure age axis major tick interval (yr)'] = { label: 'Figure age axis label interval (yr)', note: 'Distance between the numbers on the age axis, in years (for example 500). Blank = automatic. Tick marks are none, so this only spaces the numbers (and grid lines). Same cells as the major tick interval row in the workbook.' };
    FIELD_OVR['Figure depth axis major tick interval (cm)'] = { label: 'Figure depth axis label interval (cm)', note: 'Distance between the numbers on the depth axis, in cm (for example 25). Blank = automatic. Tick marks are none, so this only spaces the numbers (and grid lines). Same cells as the major tick interval row in the workbook.' };
  }
  const kept = (keys) => keys.filter((k) => !RGUI.isBlank(st[k]));
  const sub = (title, keys, hint) => h('div', { class: 'figsub' }, h('h5', null, title), fieldRows(keys.includes('|') ? keys : keys.concat('|')), hint ? h('p', { class: 'hint' }, hint) : null);
  const minorKeys = ['Figure minor tick marks', 'Figure age axis minor tick interval (yr)', 'Figure depth axis minor tick interval (cm)'];
  const hiddenNote = (keys, why) => { const k = kept(keys); return k.length ? ' Typed values are kept in the workbook but not used: ' + k.join('; ') + '. (' + why + ')' : ''; };
  return h('div', { id: 'figfields' },
    sub('Colors and background', ['Figure color preset', 'Figure main color', 'Figure accent color', 'Figure background']),
    sub('Text, shape, width, resolution and legend', ['Figure font', 'Figure text size', 'Figure shape', 'Figure width (cm)', 'Figure resolution (dpi)', '|', 'Figure legend']),
    sub('Age-depth axes', ['Figure age-depth axes']),
    sub('Tick marks and grid', ['Figure tick marks'].concat(ticksOn ? ['Figure minor tick marks'] : [], ['Figure grid lines']),
      !ticksOn ? 'Tick marks are off, so minor tick marks and the minor tick intervals are not offered. The numbers on the axes remain, and the label intervals below (the major tick interval rows) still set where they fall.' + hiddenNote(minorKeys, 'tick marks = none')
        : !minorOn ? 'The minor tick intervals (age and depth axes below) are offered when Figure minor tick marks = Yes.' + hiddenNote(minorKeys.slice(1), 'minor tick marks are not Yes') : null),
    sub('Age axis (cal BP)', ['Figure age axis minimum (cal BP)', 'Figure age axis maximum (cal BP)', 'Figure age axis major tick interval (yr)'].concat(minorOn ? ['Figure age axis minor tick interval (yr)'] : [])),
    sub('Depth axis (cm)', ['Figure depth axis minimum (cm)', 'Figure depth axis maximum (cm)', 'Figure depth axis major tick interval (cm)'].concat(minorOn ? ['Figure depth axis minor tick interval (cm)'] : [])),
    sub('Date distributions and date panels', ['Figure native date distributions', 'Figure date panels'].concat(panelsOn ? ['Figure date panels layout'] : []),
      !panelsOn ? 'The layout row is offered when Figure date panels is not none.' + hiddenNote(['Figure date panels layout'], 'date panels = none') : null));
}
function refreshFigFields() { const old = document.getElementById('figfields'); if (old) old.replaceWith(figFields()); }
const FIELD_OVR = {};   // display label/note overrides for the current view (e.g. a major tick interval is a label interval when tick marks are off)
function settingField(k) {
  if (k === 'Figure main color' || k === 'Figure accent color') return colorField(k);
  const meta = SETTING[k]; const list = SET_LISTS[k]; const v = S.settings[k] === undefined ? '' : S.settings[k];
  let ctl;
  if (list) { ctl = h('select', { 'data-setting': k }, h('option', { value: '' }, ''), list.map((o) => h('option', { value: o, selected: o === v }, o))); if (v && !list.includes(v)) ctl.appendChild(h('option', { value: v, selected: true }, v)); ctl.value = v; ctl.addEventListener('change', () => { S.settings[k] = ctl.value; markDirty(); scheduleChecks(); if (FIG_KEYS.includes(k)) figChanged(); if (FIG_DEP_KEYS.includes(k)) refreshFigFields(); if (k === 'Depth position') refreshDepthPos(); }); }
  else { ctl = h('input', { type: 'text', value: v, 'data-setting': k, autocomplete: 'off', spellcheck: 'false' }); ctl.addEventListener('input', () => { S.settings[k] = ctl.value; markDirty(); scheduleChecks(); if (FIG_KEYS.includes(k)) figChanged(); }); }
  const ov = FIELD_OVR[k] || {};
  const quiet = QUIET_ROWS.has(k);
  return h('div', { class: 'field' }, h('label', null, ov.label || k), ctl, quiet ? null : h('div', { class: 'allowed' }, meta.allowed || ''), quiet && !ov.note ? null : h('div', { class: 'fnote' }, ov.note || (meta.note || '').replace(FIG_OPT_NOTE, '')), h('div', { class: 'fb', 'data-fb': k }));
}
const SVGNS = 'http://www.w3.org/2000/svg';
function sv(tag, attrs, ...kids) { const el = document.createElementNS(SVGNS, tag); for (const [k, v] of Object.entries(attrs || {})) if (v !== null && v !== undefined && v !== false) el.setAttribute(k, v); for (const c of kids.flat()) if (c !== null && c !== undefined && c !== false) el.appendChild(typeof c === 'string' ? document.createTextNode(c) : c); return el; }
// a sketch of the figure choices (colors, background, font, text size, shape, legend); the real figures are drawn by R
function figPreview() {
  const T = RGUI.figTheme(S.settings); const C = T.cols; const W = 560; const H = Math.round(364 * T.shape[1] / T.shape[0]);
  const fam = { sans: 'Helvetica, Arial, sans-serif', serif: '"Times New Roman", Times, serif', mono: '"Courier New", Courier, monospace' }[T.font];
  const fs = (px) => (px * T.size).toFixed(1);
  const below = T.legend === 'under the plot'; const stripH = below ? 26 : 0; const top = 34; const bot = H - 34 - stripH; const L = 56; const R = W - 14;
  const AX = T.ax; const amin = AX['Figure age axis minimum (cal BP)'] ?? 0, amax = AX['Figure age axis maximum (cal BP)'] ?? 4000, dmin = AX['Figure depth axis minimum (cm)'] ?? 0, dmax = AX['Figure depth axis maximum (cm)'] ?? 100;
  const axOK = amax > amin && dmax > dmin; const a0 = axOK ? amin : 0, a1 = axOK ? amax : 4000, d0 = axOK ? dmin : 0, d1 = axOK ? dmax : 100;
  const sw = T.swap;   // age on y, depth on x
  const ageX0 = (a) => L + (R - L) * a / 100; const depY0 = (d) => top + (bot - top) * d / 100;   // fixed sketch coordinates (the inset)
  const xv = sw ? { lo: d0, hi: d1, by: AX['Figure depth axis major tick interval (cm)'], mby: AX['Figure depth axis minor tick interval (cm)'], label: 'Depth (cm)' } : { lo: a0, hi: a1, by: AX['Figure age axis major tick interval (yr)'], mby: AX['Figure age axis minor tick interval (yr)'], label: 'Age (cal BP)' };
  const yv = sw ? { lo: a0, hi: a1, by: AX['Figure age axis major tick interval (yr)'], mby: AX['Figure age axis minor tick interval (yr)'], label: 'Age (cal BP)' } : { lo: d0, hi: d1, by: AX['Figure depth axis major tick interval (cm)'], mby: AX['Figure depth axis minor tick interval (cm)'], label: 'Depth (cm)' };
  const xPix = (v) => L + (R - L) * (v - xv.lo) / (xv.hi - xv.lo);
  const yPix = (v) => sw ? bot - (bot - top) * (v - yv.lo) / (yv.hi - yv.lo) : top + (bot - top) * (v - yv.lo) / (yv.hi - yv.lo);   // depth runs downward, age upward
  const P = (a, d) => (sw ? [xPix(d), yPix(a * 40)] : [xPix(a * 40), yPix(d)]);   // sketch data (age 0-4000, depth 0-100) on the chosen axes
  const g = [];
  const bgFill = T.bg === 'transparent' ? 'url(#chk)' : T.bg;
  g.push(sv('defs', null, sv('clipPath', { id: 'plotclip' }, sv('rect', { x: L, y: top, width: R - L, height: bot - top })), sv('pattern', { id: 'chk', width: 12, height: 12, patternUnits: 'userSpaceOnUse' }, sv('rect', { width: 12, height: 12, fill: '#ffffff' }), sv('rect', { width: 6, height: 6, fill: '#d9d9d9' }), sv('rect', { x: 6, y: 6, width: 6, height: 6, fill: '#d9d9d9' }))));
  g.push(sv('rect', { width: W, height: H, fill: bgFill }));
  g.push(sv('text', { x: W / 2, y: 20, 'text-anchor': 'middle', 'font-weight': 700, 'font-size': fs(13), 'font-family': fam, fill: C.fg }, 'Example core - age-depth model'));
  const nice = (lo, hi) => { const span = hi - lo; const raw = span / 5; const p10 = Math.pow(10, Math.floor(Math.log10(raw))); const f = raw / p10; const st = (f < 1.5 ? 1 : f < 3.5 ? 2 : f < 7.5 ? 5 : 10) * p10; const o = []; for (let v = Math.ceil(lo / st - 1e-9) * st; v <= hi + 1e-9; v += st) o.push(Math.round(v * 1e9) / 1e9); return o; };
  const tickList = (lo, hi, by) => { if (by && by > 0) { const o = []; for (let v = Math.ceil(lo / by - 1e-9) * by; v <= hi + 1e-9 && o.length < 60; v += by) o.push(Math.round(v * 1e9) / 1e9); return o; } return nice(lo, hi); };
  const xt = tickList(xv.lo, xv.hi, xv.by), yt = tickList(yv.lo, yv.hi, yv.by);
  const tl = T.ticks === 'outside' ? 5 : T.ticks === 'inside' ? -5 : 0;
  if (T.grid === 'light') { for (const v of xt) g.push(sv('line', { x1: xPix(v), x2: xPix(v), y1: top, y2: bot, stroke: C.light, 'stroke-width': 0.7 })); for (const v of yt) g.push(sv('line', { x1: L, x2: R, y1: yPix(v), y2: yPix(v), stroke: C.light, 'stroke-width': 0.7 })); }
  g.push(sv('path', { d: `M${L},${top} V${bot} H${R}`, fill: 'none', stroke: C.fg, 'stroke-width': 1 }));
  const minor = (t, lo, hi, pix, horiz, by) => { if (T.minor !== 'Yes' || tl === 0) return; const at = (v) => g.push(horiz ? sv('line', { x1: L, x2: L - tl / 2, y1: pix(v), y2: pix(v), stroke: C.fg, 'stroke-width': 0.8 }) : sv('line', { x1: pix(v), x2: pix(v), y1: bot, y2: bot + tl / 2, stroke: C.fg, 'stroke-width': 0.8 }));
    if (by && by > 0) { if ((hi - lo) / by > 400) return; for (let v = Math.ceil(lo / by - 1e-9) * by; v <= hi + 1e-9; v += by) if (v > lo + 1e-9 && v < hi - 1e-9 && !t.some((x) => Math.abs(x - v) < 1e-9 * Math.max(1, Math.abs(v)))) at(v); return; }
    if (t.length < 2) return; const st = t[1] - t[0]; for (let v = t[0] - st / 2; v <= hi + 1e-9; v += st) { if (v > lo + 1e-9 && v < hi - 1e-9) at(v); if (v > t[t.length - 1] + st) break; } };
  for (const v of yt) { if (tl) g.push(sv('line', { x1: L, x2: L - tl, y1: yPix(v), y2: yPix(v), stroke: C.fg, 'stroke-width': 1 })); g.push(sv('text', { x: L - 6, y: yPix(v) + 4, 'text-anchor': 'end', 'font-size': fs(10), 'font-family': fam, fill: C.fg }, String(v))); }
  for (const v of xt) { if (tl) g.push(sv('line', { x1: xPix(v), x2: xPix(v), y1: bot, y2: bot + tl, stroke: C.fg, 'stroke-width': 1 })); g.push(sv('text', { x: xPix(v), y: bot + 14, 'text-anchor': 'middle', 'font-size': fs(10), 'font-family': fam, fill: C.fg }, String(v))); }
  minor(xt, xv.lo, xv.hi, xPix, false, xv.mby); minor(yt, yv.lo, yv.hi, yPix, true, yv.mby);
  g.push(sv('text', { x: (L + R) / 2, y: bot + 27, 'text-anchor': 'middle', 'font-size': fs(10.5), 'font-family': fam, fill: C.fg }, xv.label));
  g.push(sv('text', { x: 12, y: (top + bot) / 2, 'text-anchor': 'middle', 'font-size': fs(10.5), 'font-family': fam, fill: C.fg, transform: `rotate(-90 12 ${(top + bot) / 2})` }, yv.label));
  // model band, median, dates, excluded date, Pb bar
  const dat = [];
  const pts = [[2, 0], [12, 20], [30, 45], [48, 62], [62, 78], [80, 100]];
  const xy = ([x, y]) => `${x},${y}`;
  const upper = pts.map(([a, d]) => xy(P(a - 5 - d * 0.04, d))); const lower = pts.slice().reverse().map(([a, d]) => xy(P(a + 5 + d * 0.04, d)));
  dat.push(sv('polygon', { points: upper.concat(lower).join(' '), fill: C.fill, 'fill-opacity': 0.5 }));
  dat.push(sv('polyline', { points: pts.map(([a, d]) => xy(P(a, d))).join(' '), fill: 'none', stroke: C.fg, 'stroke-width': 2 }));
  const bar = (a0_, a1_, d, col) => { const [x0, y0] = P(a0_, d), [x1, y1] = P(a1_, d); dat.push(sv('line', { x1: x0, x2: x1, y1: y0, y2: y1, stroke: col, 'stroke-width': 4 })); };
  for (const [a, d] of [[12, 20], [30, 45], [62, 78]]) bar(a - 6, a + 6, d, C.good);
  bar(34, 52, 62, C.bad);
  { const [tx, ty] = sw ? P(52, 62) : P(54, 62); dat.push(sv('text', { x: sw ? tx - 18 : tx, y: sw ? ty - 8 : ty + 4, 'font-size': fs(9), 'font-family': fam, fill: C.bad }, 'excluded')); }
  if (sw) dat.push(sv('rect', { x: xPix(d0), y: bot - 7, width: Math.max(2, xPix(d0 + (d1 - d0) * 0.3) - xPix(d0)), height: 5, fill: C.main })); else dat.push(sv('rect', { x: L + 2, y: yPix(d0), width: 5, height: Math.max(2, yPix(d0 + (d1 - d0) * 0.3) - yPix(d0)), fill: C.main }));
  g.push(sv('g', { 'clip-path': 'url(#plotclip)' }, dat));
  // a date-tool style inset: two distributions, their overlap and a range bar (uses main, accent and the deep shade)
  const ix = ageX0(58), iy = sw ? depY0(66) : depY0(2), iw = ageX0(97) - ix, ih = depY0(30) - depY0(2); const curve = (c, w, a) => { const p = []; for (let i = 0; i <= 24; i++) { const x = i / 24; const y = Math.exp(-Math.pow((x - c) / w, 2) / 2); p.push(`${(ix + iw * x).toFixed(1)},${(iy + ih * (1 - 0.9 * y)).toFixed(1)}`); } return `${ix},${iy + ih} ${p.join(' ')} ${ix + iw},${iy + ih}`; };
  g.push(sv('polygon', { points: curve(0.4, 0.14), fill: C.main, 'fill-opacity': 0.55 })); g.push(sv('polygon', { points: curve(0.62, 0.14), fill: C.accent, 'fill-opacity': 0.55 }));
  g.push(sv('line', { x1: ix + iw * 0.2, x2: ix + iw * 0.8, y1: iy + ih + 2, y2: iy + ih + 2, stroke: C.good, 'stroke-width': 3 }));
  // legend
  const items = [[C.fg, 'model median and interval'], [C.good, 'included dates'], [C.bad, 'excluded dates (' + T.badName + ')']];
  if (T.legend === 'in the plot') items.forEach(([c, t], i) => { const y = (sw ? depY0(8) : depY0(78)) + 16 * i; g.push(sv('line', { x1: L + 8, x2: L + 26, y1: y, y2: y, stroke: c, 'stroke-width': 3 })); g.push(sv('text', { x: L + 32, y: y + 3.5, 'font-size': fs(9), 'font-family': fam, fill: C.fg }, t)); });
  if (below) { let x = L; items.forEach(([c, t]) => { g.push(sv('line', { x1: x, x2: x + 16, y1: H - 12, y2: H - 12, stroke: c, 'stroke-width': 3 })); g.push(sv('text', { x: x + 20, y: H - 8.5, 'font-size': fs(8.5), 'font-family': fam, fill: C.fg }, t)); x += 20 + t.length * 5.2 * T.size + 14; }); }
  const svg = sv('svg', { viewBox: `0 0 ${W} ${H}`, width: '100%', style: 'max-width:560px;border:1px solid var(--line);border-radius:6px;display:block' }, g);
  return h('div', { id: 'figpreview', class: 'figprev' }, h('div', { class: 'hint' }, 'Sketch of your choices: ' + T.preset + ' colors, ' + T.bgname + ' background, ' + T.font + ' font, text ' + T.sizeName.toLowerCase() + ', ' + T.shapeName.toLowerCase() + ' shape' + (T.widthCm ? ', ' + T.widthCm + ' cm wide' : '') + ', ' + T.dpi + ' dpi PNG, legend ' + T.legend + '.'), svg);
}
function settingsPanel() {
  const on = chosen(); const hasRplum = on.some((t) => t.key === 'rplum');
  const box = h('div', { class: 'settings' }, h('h3', null, 'Settings'), h('p', { class: 'intro' }, INFO['Settings'] + ' Every value below is written to the workbook, so you can always see what was used. To see a complete set of example values, load an example dataset from the welcome page or from the "Load example data" menu on any data sheet.'));
  for (const g of SET_GROUPS) {
    const dim = g.only && !hasRplum; const sec = h('section', { class: 'sgroup' + (dim ? ' dim' : '') }, h('h4', null, g.title, dim ? h('span', { class: 'sub' }, ' (not needed unless rplum is selected)') : null), g.note ? h('p', { class: 'hint' }, g.note) : null, g.fig ? figFields() : fieldRows(g.keys), g.keys.includes('Depth position') ? depthPosHelp() : null, g.fig ? figPreview() : null);
    box.appendChild(sec);
  }
  box.appendChild(h('div', { class: 'fixed' }, h('b', null, 'Fixed in this version: '), 'ages are years before 1950 C.E. (cal BP and 14C BP), and 1 B.C.E. = 1950 cal BP with no year 0. Data referenced to 2000 C.E. (b2k) are converted by the tool.'));
  return box;
}

// ------------------------------------------------------------------ welcome
// the logo: a gooey s'more whose layers stand for the tools (hover a layer to see which)
const LOGO_SVG = `<svg xmlns="http://www.w3.org/2000/svg" focusable="false" viewBox="0 0 260 236" role="img" aria-labelledby="t">
<title id="t">GUIsmores logo: a gooey s'more whose layers stand for the tools</title>
<defs>
<linearGradient id="mal" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#E9B15B"/><stop offset=".28" stop-color="#F6DDA6"/><stop offset="1" stop-color="#FFF8EA"/></linearGradient>
<linearGradient id="grh" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#E2B066"/><stop offset="1" stop-color="#C98E45"/></linearGradient>
<linearGradient id="cho" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#6B3F27"/><stop offset="1" stop-color="#4A2818"/></linearGradient>
</defs>
<!-- plate shadow and rice grains -->
<ellipse cx="130" cy="224" rx="112" ry="9" fill="#000" opacity=".12"/>
<g><title>rice: the date tools (grains on the plate)</title><g fill="#FBF3DE" stroke="#B9A57A" stroke-width="1">
<ellipse cx="26" cy="220" rx="7" ry="2.6" transform="rotate(-12 26 210)"/><ellipse cx="40" cy="226" rx="7" ry="2.6" transform="rotate(14 40 216)"/>
<ellipse cx="226" cy="222" rx="7" ry="2.6" transform="rotate(10 226 212)"/><ellipse cx="240" cy="227" rx="7" ry="2.6" transform="rotate(-16 240 217)"/><ellipse cx="214" cy="229" rx="7" ry="2.6" transform="rotate(-4 214 219)"/>
</g>
<g><title>Clam: the bottom cracker (clam age-depth models)</title></g>
<!-- bottom graham cracker with a clam shell -->
<rect x="34" y="186" width="192" height="26" rx="5" fill="url(#grh)" stroke="#9C6A2E" stroke-width="2"/>
<g fill="#9C6A2E" opacity=".55"><circle cx="52" cy="194" r="1.6"/><circle cx="66" cy="194" r="1.6"/><circle cx="80" cy="194" r="1.6"/><circle cx="52" cy="204" r="1.6"/><circle cx="66" cy="204" r="1.6"/><circle cx="80" cy="204" r="1.6"/><circle cx="180" cy="194" r="1.6"/><circle cx="194" cy="194" r="1.6"/><circle cx="208" cy="194" r="1.6"/><circle cx="180" cy="204" r="1.6"/><circle cx="194" cy="204" r="1.6"/><circle cx="208" cy="204" r="1.6"/></g>
<g transform="translate(130 199) scale(1 -1)"><path d="M-17 7 A17 15 0 0 1 17 7 Z" fill="#F4E6CF" stroke="#7A4F22" stroke-width="1.8"/><path d="M0 7 L0 -7 M-8 7 L-11 -3 M8 7 L11 -3 M-13 7 L-15 2 M13 7 L15 2" stroke="#7A4F22" stroke-width="1.3" fill="none"/></g>
</g>
<g><title>Coffee: chocolate with coffee beans (coffee strat and rings)</title><!-- chocolate with coffee beans -->
<rect x="42" y="152" width="176" height="36" rx="4" fill="url(#cho)" stroke="#2F1608" stroke-width="2"/>
<g stroke="#8A5A3C" stroke-width="1.2" opacity=".8"><path d="M86 154V186M130 154V186M174 154V186"/></g>
<g transform="translate(94 174) rotate(-25)"><ellipse rx="9" ry="6.4" fill="#2B140A" stroke="#B07A52" stroke-width="1.2"/><path d="M-9 0 C-3 -3.4 3 3.4 9 0" stroke="#B07A52" stroke-width="1.4" fill="none"/></g>
<g transform="translate(166 174) rotate(20)"><ellipse rx="9" ry="6.4" fill="#2B140A" stroke="#B07A52" stroke-width="1.2"/><path d="M-9 0 C-3 -3.4 3 3.4 9 0" stroke="#B07A52" stroke-width="1.4" fill="none"/></g>
</g>
<g><title>Bacon: the strip (Bacon age-depth models)</title><!-- bacon strip -->
<path d="M28 146 C42 136 58 156 74 146 C90 136 104 156 120 146 C136 136 150 156 166 146 C182 136 196 156 212 146 C222 140 232 146 242 142 L242 156 C232 160 222 154 212 160 C196 170 182 150 166 160 C150 170 136 150 120 160 C104 170 90 150 74 160 C58 170 42 150 28 160 Z" fill="#D95A45" stroke="#8E2A1D" stroke-width="2" stroke-linejoin="round"/>
<path d="M30 152 C44 142 60 162 76 152 C92 142 106 162 122 152 C138 142 152 162 168 152 C184 142 198 162 214 152 C224 146 232 152 240 149" fill="none" stroke="#F6C5B5" stroke-width="3.2" stroke-linecap="round"/>
</g>
<!-- marshmallow: body and drips drawn twice (outline, then fill) so they merge into one gooey shape -->
<defs><linearGradient id="mal2" gradientUnits="userSpaceOnUse" x1="0" y1="76" x2="0" y2="190"><stop offset="0" stop-color="#E9B15B"/><stop offset=".16" stop-color="#F6DDA6"/><stop offset=".5" stop-color="#FFF8EA"/><stop offset="1" stop-color="#FFF8EA"/></linearGradient>
<g id="mm"><path d="M38 118 C38 88 58 76 130 76 C202 76 222 88 222 118 C222 130 218 138 212 142 C170 148 90 148 48 142 C42 138 38 130 38 118 Z"/><path d="M46 137 C44.5 139 43.5 149.32 47.3 167.8 C49.5 181.8 48.8 186.4 49.4 190.4 A2.6 2.6 0 0 0 54.6 190.4 C55.2 186.4 54.5 181.8 56.7 167.8 C60.5 149.32 59.5 139 67.5 137 Z M75 137 C83 139 82 140.52 84.7 145.8 C86.2 149.8 84.8 146.4 85.4 150.4 A2.6 2.6 0 0 0 90.6 150.4 C91.2 146.4 89.8 149.8 91.3 145.8 C94 140.52 93 139 101 137 Z M113 137 C121 139 120 144.26 123.4 155.15 C125.2 163.4 124.3 163.4 124.9 167.4 A2.6 2.6 0 0 0 130.1 167.4 C130.7 163.4 129.8 163.4 131.6 155.15 C135 144.26 134 139 142 137 Z M153.5 137 C161.5 139 160.5 139.42 163 143.05 C164.3 145.8 162.8 141.4 163.4 145.4 A2.6 2.6 0 0 0 168.6 145.4 C169.2 141.4 167.7 145.8 169 143.05 C171.5 139.42 170.5 139 178.5 137 Z M187.5 137 C195.5 139 194.5 146.9 198.1 161.75 C200.1 173.0 199.3 175.4 199.9 179.4 A2.6 2.6 0 0 0 205.1 179.4 C205.7 175.4 204.9 173.0 206.9 161.75 C210.5 146.9 209.5 139 217.5 137 Z"/></g></defs>
<title>The gooey GUI that holds it all together</title>
<use href="#mm" fill="#CDB78C" stroke="#CDB78C" stroke-width="5" stroke-linejoin="round"/>
<use href="#mm" fill="url(#mal2)"/>
<!-- a drop falling away -->
<path d="M240 168 C240 160 246 153 246 153 C246 153 252 160 252 168 C252 175 240 175 240 168 Z" fill="#FFF8EA" stroke="#CDB78C" stroke-width="2"/>
<!-- highlight -->
<path d="M62 100 C70 90 92 86 112 86" stroke="#fff" stroke-width="5" stroke-linecap="round" fill="none" opacity=".85"/>
<g><title>rplum: the plum (Pb-210 and radiocarbon models)</title><!-- plum -->
<g transform="translate(190 80)"><circle r="15" fill="#6A2C70" stroke="#3E1442" stroke-width="2"/><path d="M0 -15 C-4 -7 -4 7 0 15" stroke="#3E1442" stroke-width="1.4" fill="none" opacity=".6"/><ellipse cx="-5" cy="-6" rx="4" ry="2.6" fill="#fff" opacity=".35" transform="rotate(-35 -5 -6)"/><path d="M0 -15 C2 -23 8 -25 12 -24 C10 -18 5 -15 0 -15 Z" fill="#4E9A3E" stroke="#2D6425" stroke-width="1.4"/></g>
</g>
<g><title>rintcal: the calibration curve on the top cracker</title><!-- top graham cracker with a calibration curve -->
<g transform="rotate(-7 120 56)"><rect x="42" y="30" width="146" height="30" rx="5" fill="url(#grh)" stroke="#9C6A2E" stroke-width="2"/>
<path d="M54 52 C66 50 70 44 78 42 C86 40 88 46 96 44 C106 42 108 36 118 38 C128 40 130 46 140 42 C152 38 156 40 176 40" fill="none" stroke="#7A4F22" stroke-width="2.2" stroke-linecap="round"/>
<path d="M54 56 C66 55 70 50 78 48 C86 46 88 52 96 50 C106 48 108 42 118 44 C128 46 130 52 140 48 C152 44 156 46 176 46" fill="none" stroke="#7A4F22" stroke-width="1" opacity=".5"/>
<g fill="#9C6A2E" opacity=".5"><circle cx="54" cy="38" r="1.5"/><circle cx="66" cy="38" r="1.5"/><circle cx="178" cy="54" r="1.5"/><circle cx="166" cy="54" r="1.5"/></g></g>
</g>
</svg>`;
function logoEl(cls) { const sp = document.createElement('span'); sp.className = cls; sp.innerHTML = LOGO_SVG; return sp; }
function welcome() {
  return h('div', { class: 'welcome' },
    ui.prevMode && ui.started ? h('div', { class: 'note ok contbar' }, h('div', { class: 'contmsg' }, h('b', null, 'Work in progress' + (ui.fileName ? ': ' + ui.fileName : '') + '. '), 'Nothing was lost by coming here.'), h('button', { class: 'btn big primary', onclick: () => { ui.mode = ui.prevMode; ui.prevMode = null; render(); } }, 'Continue where I was'), h('div', { class: 'hint' }, 'Starting something new below replaces it, so save first if you want to keep it.')) : null,
    h('div', { class: 'hero' }, logoEl('logo big'), h('div', null, h('h1', null, 'GUIsmores'),
      h('p', { class: 'lead' }, h('b', null, 'GUI Simplification for Models Of Radioisotope-dated Environmental Samples'), ' (pronounced "gooey s\'mores"), in tribute to the food themed naming of the existing calibration and age-depth models produced by Blaauw and colleagues.'),
      h('p', { class: 'hint logokey' }, 'The layers of the s\'more are the tools: clam (bottom cracker), coffee (chocolate and beans), Bacon (the strip), rplum (the plum), rintcal (the calibration curve on the top cracker) and rice (the grains on the plate). The gooey marshmallow is this page, holding them together.'))),
    h('p', { class: 'lead' }, 'Prepare, check and save the input workbook for the R tools (clam, Bacon, rplum, coffee and the rice date tools). Nothing leaves your computer: this page works offline.'),
    h('div', { class: 'cards3' },
      h('button', { class: 'bigcard', onclick: () => { startFresh(true); ui.mode = 'wizard'; ui.step = 0; render(); } }, h('b', null, 'Start here: new model'), h('span', null, 'A few plain-language steps: what you want to do, your data, settings, check, save and run.')),
      h('button', { class: 'bigcard', onclick: () => pickFile(async (f) => { if (await openFile(f)) { ui.mode = 'wizard'; ui.step = 3; } render(); }) }, h('b', null, 'Open a workbook'), h('span', null, 'Continue with an input workbook you made earlier (.xlsx), from this page or from the Excel template. It opens at the Check step; go back to any step from the list at the top.')),
      h('button', { class: 'bigcard', onclick: goResults }, h('b', null, 'View results'), h('span', null, 'See the status, warnings, figures and tables of a finished run without opening Excel.'))),
    h('details', { class: 'firsttime' }, h('summary', null, 'First time on this computer? Installing R, and keeping versions steady'),
      h('p', null, 'This page only prepares your workbook. To run the models you need R, a free program that works in the background; you never type R code. The package folder holds a step-by-step guide called ', h('b', null, 'QUICKSTART.txt'), ' (also START_HERE.txt for the short version).'),
      h('ol', null,
        h('li', null, h('b', null, 'Install R once. '), 'Go to cran.r-project.org, click Download R for Windows, then base, then the large Download link. Run it and accept every default. You do not need RStudio or Rtools.'),
        h('li', null, h('b', null, 'Run the check once. '), 'In the package folder open 0_Check_R and double-click 0_CHECK_R.bat. It installs the radiocarbon packages (clam, rbacon, rplum, coffee, rice, rintcal) into your own user folder, tests them and writes a report. It takes 5 to 15 minutes the first time.'),
        h('li', null, h('b', null, 'Then use this page. '), 'Fill in your workbook, save it into My_Runs, double-click the Run_ launcher, and open the Results.')),
      h('p', null, h('b', null, 'Versions. '), 'GUIsmores was tested with R 4.6, rbacon 4.0.1, clam 2.6.3, rplum 1.0.0, coffee 0.4.3, rice 2.3.0 and rintcal 1.4.2. Newer versions usually work, and every run shows your versions at the top of its window and records them in the Run_info sheet. The check never updates a package that is already installed. For a thesis or paper, stay on one set of versions until you finish; QUICKSTART.txt explains how to back up your packages, use more than one R on the same computer, and update safely.')),
    EX.length ? h('div', { class: 'exgrid' }, h('h3', null, 'Use Example Dataset'), h('p', { class: 'hint' }, 'One click fills in a complete, valid set of settings and data. The groups say whether the data are fictional or example cores that come with the R packages.'),
      EX_GROUPS.filter(([g]) => EX.some((e) => (e.group || 'fictional') === g)).map(([g, title, note]) => h('div', { class: 'exgroup' }, h('h4', null, title), h('p', { class: 'hint' }, note),
        h('div', { class: 'excards' }, EX.filter((e) => (e.group || 'fictional') === g).map((e) => h('button', { class: 'excard', onclick: () => startFromExample(e) }, h('b', null, e.label), h('span', null, e.blurb))))))) : null,
    h('div', { class: 'btnrow center' }, h('button', { class: 'btn', onclick: () => blankTemplate() }, 'Download the blank Excel template (all sheets)'), h('span', { class: 'hint' }, 'Prefer Excel? Fill the template there, then open it here to check it.')),
    h('p', { class: 'foot' }, 'Version 0 prototype: checks here are a first pass; R repeats every check strictly when you run. Packages by Maarten Blaauw and colleagues; this page is an independent helper.'));
}

// ------------------------------------------------------------------ wizard
// a group's keys may contain '|' markers: each marked row is laid out on its own line, side by side (all of its fields in one row)
// what "Depth position" means: a small diagram of one dated sample, with the choice made so far highlighted
function depthPosSvg() {
  const cur = String(S.settings['Depth position'] || '').trim();
  const marks = [['top', 60, "top: the depth of the sample's top edge"], ['mid', 90, "mid: the depth of the sample's middle (usual)"], ['bottom', 120, "bottom: the depth of the sample's bottom edge"]];
  const kids = [
    sv('rect', { x: 100, y: 20, width: 90, height: 150, fill: 'currentColor', opacity: 0.08, stroke: 'currentColor', 'stroke-opacity': 0.35 }),
    sv('rect', { x: 100, y: 60, width: 90, height: 60, fill: 'var(--acc)', 'fill-opacity': 0.3, stroke: 'var(--acc)', 'stroke-width': 1.5 }),
    sv('line', { x1: 70, y1: 20, x2: 205, y2: 20, stroke: 'currentColor', 'stroke-width': 1.5 }),
    sv('text', { x: 212, y: 24, 'font-size': 12, fill: 'currentColor' }, 'Core surface (depth 0)'),
    sv('text', { x: 145, y: 94, 'font-size': 11, fill: 'currentColor', 'text-anchor': 'middle', opacity: 0.85 }, 'dated sample'),
    sv('path', { d: 'M94 60H88V120H94', fill: 'none', stroke: 'currentColor', 'stroke-width': 1.2 }),
    sv('text', { x: 78, y: 90, 'font-size': 12, fill: 'currentColor', 'text-anchor': 'middle', transform: 'rotate(-90 78 90)' }, 'Thickness'),
    sv('text', { x: 145, y: 186, 'font-size': 11, fill: 'currentColor', 'text-anchor': 'middle', opacity: 0.75 }, 'Depth increases downward ↓'),
  ];
  for (const [k, y, label] of marks) {
    const on = cur === k;
    kids.push(sv('line', { x1: 190, y1: y, x2: 210, y2: y, stroke: 'var(--acc)', 'stroke-width': on ? 2 : 1, opacity: on || !cur ? 1 : 0.5 }));
    kids.push(sv('circle', { cx: 190, cy: y, r: on ? 5.5 : 4, fill: on ? 'var(--acc)' : 'var(--panel)', stroke: 'var(--acc)', 'stroke-width': 1.5 }));
    kids.push(sv('text', { x: 216, y: y + 4, 'font-size': 12, fill: 'currentColor', 'font-weight': on ? 700 : 400, opacity: on || !cur ? 1 : 0.7 }, label));
  }
  return sv('svg', { viewBox: '0 0 500 192', width: '100%', role: 'img', class: 'dpsvg', style: 'max-width:520px;display:block', 'aria-label': 'Diagram of one dated sample, such as a slice of sediment or a large macrofossil, with marks at its top, middle and bottom showing where the depth can be measured' }, kids);
}
function depthPosHelp() {
  return h('div', { class: 'dphelp' },
    h('p', { class: 'hint' }, h('b', null, 'Depth position. '), 'Each date comes from a sample that reaches over a range of depths: a slice of sediment, or a large macrofossil that stretches across several depths. Depth position says where in that range the Depth you typed was measured: at its top edge, its middle, or its bottom edge. The tool always works from the middle of the sample, so for top or bottom it also needs the sample\'s Thickness (how far it reaches in depth). If you have a single depth for a date and are not sure, choose mid.'),
    h('div', { class: 'dpfig' }, depthPosSvg()));
}
function refreshDepthPos() { for (const old of document.querySelectorAll('.dpfig')) old.replaceChildren(depthPosSvg()); }
function fieldRows(keys) {
  if (!keys.includes('|')) return h('div', { class: 'fields' }, keys.map(settingField));
  const rows = [[]]; keys.forEach((k) => (k === '|' ? rows.push([]) : rows[rows.length - 1].push(k)));
  return h('div', { class: 'frows' }, rows.filter((r) => r.length).map((r) => h('div', { class: 'fields frow', style: 'grid-template-columns:repeat(' + Math.min(r.length, 4) + ',minmax(0,1fr))' }, r.map(settingField))));
}
const STEPS = ['What do you want to do?', 'Your data', 'Settings', 'Check', 'Save and run'];
function stepper() { return h('ol', { class: 'stepper' }, STEPS.map((t, i) => h('li', { class: (i === ui.step ? 'cur ' : '') + (i < ui.step ? 'done' : ''), onclick: () => { ui.step = i; render(); } }, h('span', null, String(i + 1)), t))); }
const rLine = (t) => { const f = t.r.fns; return (f.length ? f.join(', ') : 'calculated by this tool') + (f.length && t.r.note ? ' (' + t.r.note + ')' : ''); };
function rBadge(tools) {
  const fns = []; for (const t of tools) for (const f of t.r.fns) if (!fns.includes(f)) fns.push(f);
  return h('p', { class: 'rline' }, h('b', null, 'R function that does the work: '), fns.length ? fns.join(', ') : 'calculated by this tool', tools.length === 1 && tools[0].r.note && fns.length ? h('span', { class: 'sub' }, ' (' + tools[0].r.note + ')') : (tools.length === 1 && tools[0].r.note && !fns.length ? h('span', { class: 'sub' }, ' (' + tools[0].r.note + ')') : null));
}
const AGE_HELP = {
  clam: { title: 'clam', tag: 'Classical age-depth model (Blaauw 2010)', what: 'Calibrates each date, then draws many curves through random picks from the calibrated dates. You choose the shape of the curve: straight lines between dates (interpolation), a polynomial, a cubic or smooth spline, or loess.',
    when: ['You want a quick first look, or a simple curve you choose yourself.', 'You are comparing with a published clam model, or teaching the classical approach.', 'You have a few dates and no reason to model accumulation rate.'],
    watch: ['The model knows nothing about accumulation rate, so the uncertainty between dates can look too small (interpolation) or too uniform (regression and splines).', 'Bad dates have to be left out by hand (Include in model = No).', 'In this tool clam cannot take more than one calibration curve, a reservoir offset SD above 0, or Boundary rows. You must choose the curve type yourself (there is no default).'] },
  Bacon: { title: 'Bacon', tag: 'Bayesian age-depth model (Blaauw and Christen 2011)', what: 'Cuts the core into thin sections and learns the accumulation rate of each section, with a memory so that neighboring sections behave alike. Uses MCMC, so the age uncertainty grows between dates and dates that disagree are down-weighted.',
    when: ['You want realistic uncertainty between dates and a model of changing accumulation rate.', 'Your dates scatter, or some may be outliers.', 'You need hiatuses, more than one calibration curve, or a reservoir offset with an uncertainty.', 'This is the usual modern choice for a lake, peat or marine core with several dates.'],
    watch: ['The result depends on prior settings (accumulation rate and memory); check the prior against the result in the figure.', 'With very few dates the answer is mostly the prior.', 'It takes seconds to many minutes, and the section thickness matters.'] },
};

// ---- clam curve type (wizard): stored in Model_options exactly like a hand-typed row, so the workbook contract is unchanged
const optIdx = (model, param) => S.sheets['Model_options'].findIndex((r) => String(r[0]).trim() === model && String(r[1]).trim() === param);
const getOpt = (model, param) => { const i = optIdx(model, param); return i < 0 ? null : String(S.sheets['Model_options'][i][2] ?? '').trim(); };
function setOpt(model, param, value, note) {
  const rows = S.sheets['Model_options']; const i = optIdx(model, param);
  if (i >= 0) { rows[i][2] = value; return; }
  const rr = [model, param, value, '', note || '']; const e = rows.findIndex((r) => r.every((v) => R.isBlank(v))); if (e >= 0) rows[e] = rr; else rows.push(rr);
}
function delOpt(model, param) { const i = optIdx(model, param); if (i >= 0) S.sheets['Model_options'].splice(i, 1); }
function chooseClamType(c) {
  setOpt('clam', 'type', c.name, 'Chosen with the curve cards.');
  const sm = R.CLAM_SMOOTH[c.n];
  if (sm) setOpt('clam', 'smooth', sm.def, 'Chosen with the curve cards: ' + sm.label + '. clam\'s own default; change it if you like.'); else delOpt('clam', 'smooth');
  markDirty(); render();
}
function clamSketchSvg(c, smooth) {
  const sk = R.clamSketch(c.n, smooth); const W = 120, H = 88, L = 8, T = 6, Rr = 6, B = 8;
  const px = (a) => L + (a / 4000) * (W - L - Rr), py = (d) => T + (d / 100) * (H - T - B); // depth down, 0 at top
  const NS = 'http://www.w3.org/2000/svg'; const el = (t, a) => { const e = document.createElementNS(NS, t); for (const [k, v] of Object.entries(a)) e.setAttribute(k, v); return e; };
  const svg = el('svg', { viewBox: `0 0 ${W} ${H}`, width: W, height: H, class: 'clamsk', role: 'img', 'aria-label': 'Sketch of the ' + c.name + ' curve through five invented dates' });
  svg.appendChild(el('path', { d: `M${L} ${T}V${H - B}H${W - Rr}`, fill: 'none', stroke: 'currentColor', 'stroke-width': 1, opacity: 0.4 }));
  svg.appendChild(el('path', { d: 'M' + sk.curve.map((q) => px(q[0]).toFixed(1) + ' ' + py(q[1]).toFixed(1)).join('L'), fill: 'none', stroke: 'var(--acc)', 'stroke-width': 2 }));
  for (const q of sk.pts) svg.appendChild(el('circle', { cx: px(q[0]).toFixed(1), cy: py(q[1]).toFixed(1), r: 3, fill: 'currentColor' }));
  return svg;
}
function clamTypeSafe() { const v = getOpt('clam', 'type'); return v ? R.clamTypeNum(v) : null; }
function clamChooser() {
  const cur = getOpt('clam', 'type'); const tn = cur ? R.clamTypeNum(cur) : null; const sel = tn ? R.CLAM_CURVES[tn - 1] : null; const sm = tn ? R.CLAM_SMOOTH[tn] : null;
  const smv = getOpt('clam', 'smooth');
  const card = (c) => h('button', { type: 'button', class: 'curvecard' + (sel && sel.n === c.n ? ' on' : ''), 'aria-pressed': sel && sel.n === c.n ? 'true' : 'false', onclick: () => chooseClamType(c) },
    clamSketchSvg(c, sel && sel.n === c.n ? smv : null),
    h('span', { class: 'cctext' }, h('b', null, c.title), h('span', { class: 'sub' }, ' (clam type ' + c.n + ')'), h('span', { class: 'ccline' }, c.line),
      h('span', { class: 'ccrow' }, h('i', null, 'Choose it when: '), c.when), h('span', { class: 'ccrow' }, h('i', null, 'Watch out for: '), c.watch)));
  return h('div', { class: 'clamchoose' },
    h('h4', null, 'clam: choose the curve type'),
    h('p', { class: 'intro' }, 'clam has no default curve: you choose it. The sketches show the general shape each type draws through five invented dates (dots), with depth down and age across. Your own data will look different.'),
    h('div', { class: 'curvecards' }, R.CLAM_CURVES.map(card)),
    sel ? null : h('p', { class: 'note warn' }, 'Choose a curve type. It is written to the Model_options sheet, and the run will not start without one.'),
    sel && sm ? h('div', { class: 'field clamsmooth' }, h('label', null, sm.label + ' (written to Model_options as clam, smooth)'),
      h('input', { type: 'text', value: smv === null ? '' : smv, onchange: (ev) => { const v = ev.target.value.trim(); if (v === '') { setOpt('clam', 'smooth', R.CLAM_SMOOTH[tn].def, ''); } else setOpt('clam', 'smooth', v, 'Chosen with the curve cards.'); markDirty(); render(); } }),
      h('div', { class: 'fnote' }, sm.help)) : null,
    sel && !sm ? h('p', { class: 'hint' }, sel.title + ' has no smoothness value.') : null);
}
function ageModelPanel() {
  const col = (k) => { const a = AGE_HELP[k]; const t = toolBy(k); const on = S.settings[t.run] === 'Yes';
    return h('div', { class: 'amcol' + (on ? ' on' : '') },
      h('label', { class: 'goalhead' }, h('input', { type: 'checkbox', checked: on, onchange: (e) => { S.settings[t.run] = e.target.checked ? 'Yes' : 'No'; markDirty(); render(); } }), h('b', null, 'Use ' + a.title), h('span', { class: 'sub' }, ' ' + a.tag)),
      h('p', null, a.what), h('h5', null, 'Choose it when'), h('ul', null, a.when.map((x) => h('li', null, x))), h('h5', null, 'Watch out for'), h('ul', null, a.watch.map((x) => h('li', null, x))),
      h('p', { class: 'rline' }, h('b', null, 'R function that does the work: '), t.r.fns.join(', ')));
  };
  const none = !['clam', 'Bacon'].some((k) => S.settings[toolBy(k).run] === 'Yes');
  return h('div', { class: 'ampanel' },
    h('p', { class: 'intro' }, 'Both build an age-depth model from the same Dates sheet, so you can tick both and compare the results. Tick at least one:'),
    h('div', { class: 'amcols' }, col('clam'), col('Bacon')),
    S.settings[toolBy('clam').run] === 'Yes' ? clamChooser() : null,
    h('div', { class: 'rule' }, h('b', null, 'Rule of thumb: '), 'for a typical core with several dates, start with Bacon. Add clam when you want a quick look, a simple curve of your own choosing, or a comparison with an older clam-based study. If your dates are few and you are unsure, run both and see whether they tell the same story.'),
    none ? h('p', { class: 'note warn' }, 'Choose clam, Bacon or both to continue.') : null);
}
function goalStep() {
  const box = h('div', null, h('h3', null, 'What do you want to do?'), h('p', { class: 'intro' }, 'Tick everything that applies. Each card says which R function does the work. You can change this later.'));
  const grid = h('div', { class: 'goals' });
  for (const g of R.GOALS) {
    const tools = g.tools.map(toolBy); const anyOn = tools.some((t) => S.settings[t.run] === 'Yes'); const open = anyOn || !!ui.goalsOpen[g.id];
    const setOpen = (v) => { ui.goalsOpen[g.id] = v; if (!v) for (const t of tools) S.settings[t.run] = 'No'; else if (!g.pick) for (const t of tools) S.settings[t.run] = 'Yes'; markDirty(); render(); };
    grid.appendChild(h('div', { class: 'goal' + (open ? ' on' : '') + (g.pick && open ? ' wide' : '') },
      h('label', { class: 'goalhead' }, h('input', { type: 'checkbox', checked: open, onchange: (e) => setOpen(e.target.checked) }), h('b', null, g.title)),
      h('p', null, g.text),
      open && g.pick ? ageModelPanel() : null,
      open && !g.pick && tools.length > 1 ? h('div', { class: 'subtools' }, tools.map((t) => h('label', { title: t.blurb }, h('input', { type: 'checkbox', checked: S.settings[t.run] === 'Yes', onchange: (e) => { S.settings[t.run] = e.target.checked ? 'Yes' : 'No'; markDirty(); render(); } }), h('span', null, h('b', null, t.label), ' ', t.blurb, h('span', { class: 'rline inl' }, ' R: ' + rLine(t)))))) : null,
      open && !g.pick && tools.length === 1 ? h('p', { class: 'toolblurb' }, tools[0].blurb) : null,
      !(open && g.pick) && !(open && tools.length > 1) ? rBadge(tools) : null));
  }
  box.appendChild(grid); return box;
}
// the few settings that say how the data below are recorded; the rest of the Settings come in the next step
function dataStrip(on) {
  const ageModel = on.some((t) => t.group === 'Age models' && t.key !== 'coffee (rings)');
  const keys = [...(ageModel ? ['Depth unit', 'Depth position'] : []), '14C age basis'];
  return h('section', { class: 'sgroup datastrip' }, h('h4', null, 'How are your data recorded?'), h('p', { class: 'hint' }, 'These ' + (keys.length === 3 ? 'three' : 'one') + ' choice' + (keys.length === 3 ? 's tell' : ' tells') + ' the check how to read the data below. Each is explained in full on the Settings step, which comes next together with all the other settings (the values you pick here are the same ones).'), fieldRows(keys), keys.includes('Depth position') ? depthPosHelp() : null, h('p', { class: 'hint' }, h('b', null, '14C age basis. '), h('i', null, 'conventional'), ' = the 14C ages are the ones your lab reported, already corrected for isotopic fractionation (the usual case). ', h('i', null, 'measured'), ' = the ages are not yet corrected: the tool corrects each one using that sample\'s d13C, so every date then needs a d13C value in the Dates sheet.'));
}
function dataStep() {
  const on = chosen(); const sheets = [];
  for (const t of on) for (const s of t.sheets) if (!sheets.includes(s)) sheets.push(s);
  if (!sheets.includes('Model_options')) sheets.push('Model_options');
  if (!on.length) return h('div', null, h('p', { class: 'note warn' }, 'Nothing is selected yet. Go back to step 1 and tick what you want to do.'));
  if (!sheets.includes(ui.sheetTab)) ui.sheetTab = sheets[0];
  const tabs = h('div', { class: 'tabs' }, sheets.map((s) => { const n = R.entryRows(s, S.sheets[s]).length; return h('button', { 'data-sheet': s, class: 'tab' + (s === ui.sheetTab ? ' cur' : ''), onclick: () => { ui.sheetTab = s; ui.help = false; render(); } }, s.replace(/_/g, ' '), h('span', { class: 'cnt' }, String(n))); }));
  const t = on.find((x) => x.sheets.includes(ui.sheetTab));
  const strip = dataStrip(on);
  return h('div', null, h('p', { class: 'intro' }, 'Enter your data below, or paste it from Excel. If you would rather work in Excel, download a blank template for any sheet, fill it in, and import it with the button.'), strip, hybridBar(), tabs, sheetPanel(ui.sheetTab, t ? t.key : null));
}
function checkStep() {
  refreshIssuesNow(); const e = ui.issues.filter((i) => i.kind === 'error').length;
  return h('div', null, h('h3', null, 'Check'), h('p', { class: 'intro' }, e ? 'Please fix the problems below. "Go to" takes you to the cell.' : 'The first-pass check found no problems. R repeats every check strictly when you run, and stops with a list if it finds one.'), h('div', { id: 'checkpanel', class: 'checkpanel' }));
}
function refreshIssuesNow() { ui.issues = R.checkAll(S, null); }
function runSummary() {
  const on = chosen(); if (!on.length) return null; const pk = new Set();
  for (const t of on) for (const f of t.r.fns) pk.add(f.split('::')[0]); if (on.some((t) => t.key === 'tool Calibrate' || t.group === 'Age models')) pk.add('rintcal'); pk.add('openxlsx');
  return h('div', { class: 'runsum' }, h('h4', null, 'What will run'),
    h('table', { class: 'helptab' }, h('tr', null, h('th', null, 'You chose'), h('th', null, 'R function(s) doing the work'), h('th', null, 'Sheets read')),
      on.map((t) => h('tr', null, h('td', null, t.label), h('td', null, rLine(t)), h('td', null, t.sheets.concat(['Model_options']).filter((x, i, a) => a.indexOf(x) === i).join(', '))))),
    h('p', { class: 'hint' }, 'R packages needed on the computer that runs it: ' + Array.from(pk).join(', ') + '. The launcher tells you if one is missing.'));
}
function runFolderBox() {
  const has = !!ui.runDir; const picker = !!window.showDirectoryPicker;
  return h('div', { class: 'runbox' }, h('b', null, 'Run folder: '),
    has ? h('span', { class: 'pill yes' }, ui.runDir.name) : h('span', { class: 'pill' }, picker ? 'not set yet' : 'this browser cannot remember a folder'),
    h('span', { class: 'hint' }, has ? (ui.runDirStored ? ' remembered by this browser; the page may ask you to allow access once per session.' : ' for this session only.') : ' Choose the My_Runs folder of the package once. Each workbook then gets its own subfolder there, named like the workbook, holding the workbook, its launcher and its Results.'),
    h('div', { class: 'btnrow' }, picker ? h('button', { class: 'btn small', onclick: chooseRunDir }, has ? 'Choose a different run folder' : 'Choose the My_Runs folder') : null, has ? h('button', { class: 'btn small', onclick: forgetRunDir }, 'Forget it') : null),
    ui.wrongFolder ? h('div', { class: 'note warn pend' }, 'The folder "' + ui.wrongFolder.name + '" does not contain ' + MARKER + ', so it does not look like the package\'s My_Runs folder. A launcher saved there may not find the R tools.', h('button', { class: 'btn small', onclick: async () => { await rememberRunDir(ui.wrongFolder); render(); } }, 'Use it anyway'), h('button', { class: 'btn small', onclick: chooseRunDir }, 'Choose another'), h('button', { class: 'btn small', onclick: () => { ui.wrongFolder = null; render(); } }, 'Cancel')) : null);
}
function saveStep() {
  refreshIssuesNow(); const e = ui.issues.filter((i) => i.kind === 'error').length;
  const name = baseName();
  return h('div', null, h('h3', null, 'Save and run'),
    e ? h('p', { class: 'note bad' }, e + ' problem(s) are still open. You can save anyway, but the run will stop and list them. Go back to "Check" first.') : null,
    ui.dirty ? h('p', { class: 'note warn' }, 'You have changes that are not saved yet. The launcher runs the saved workbook, so click "Save workbook and launcher" below before you run.') : null,
    runSummary(),
    h('div', { class: 'field wide' }, h('label', null, 'Where is the R tools folder (RUN_MODEL.bat), relative to the folder you save into? (Only used when you save outside the My_Runs folder.)'), h('input', { type: 'text', value: ui.wrap, onchange: (ev) => { ui.wrap = ev.target.value.trim() || '..\\2_R_Wrappers'; try { localStorage.setItem('rgui_wrap', ui.wrap); } catch (x) { /* ignore */ } render(); } }), h('div', { class: 'fnote' }, 'The default fits the project folders: save into a folder that sits beside 2_R_Wrappers (for example 1_Input_Contract). If the launcher cannot find RUN_MODEL.bat it asks you for its location once, then remembers it.')),
    runFolderBox(),
    h('div', { class: 'field wide' }, h('label', null, 'File name for this workbook (without .xlsx)'),
      h('input', { type: 'text', value: ui.saveName || '', placeholder: baseName(), onchange: (ev) => { ui.saveName = ev.target.value.trim(); render(); } }),
      h('div', { class: 'fnote' }, 'It will be saved as ', h('code', null, name + '.xlsx'), ' with the launcher ', h('code', null, 'Run_' + name + '.bat'), ' (letters, digits, - and _ only; anything else becomes _). ',
        nameSource() === 'core' ? 'Right now the name follows the Core ID in Settings. Type a name above to use a different one.' : (nameSource() === 'opened' ? 'Right now the name is the one of the workbook you opened, so a changed Core ID does not rename the file. Type a new name above, or ' : 'You typed this name, so a changed Core ID does not rename the file. '),
        nameSource() !== 'core' ? h('button', { class: 'btn small', onclick: () => { ui.saveName = ''; ui.openedName = ''; render(); } }, 'Use the Core ID instead') : null)),
    ui.overwriteAsk ? h('div', { class: 'note warn pend' }, 'A workbook named ' + ui.overwriteAsk.name + ' is already in that folder.', h('button', { class: 'btn small danger', onclick: () => saveAll({ dir: ui.overwriteAsk.dir, usedRun: ui.overwriteAsk.usedRun, overwrite: true }) }, 'Replace it'), h('button', { class: 'btn small', onclick: () => saveAll({ dir: ui.overwriteAsk.dir, usedRun: ui.overwriteAsk.usedRun, copy: true }) }, 'Save as a new dated copy'), h('button', { class: 'btn small', onclick: () => { ui.overwriteAsk = null; render(); } }, 'Cancel')) : null,
    h('div', { class: 'btnrow' }, h('button', { class: 'btn primary big', onclick: () => saveAll() }, 'Save workbook and launcher'), h('button', { class: 'btn small', title: 'Save into some other folder, this time only', onclick: () => saveAll({ oneOff: true }) }, 'Save in a different folder...')),
    ui.savedTo ? h('p', { class: 'note ok' }, 'Saved in ' + ui.savedTo + '.') : null,
    h('ol', { class: 'howto' },
      h('li', null, 'Click "Save workbook and launcher". The first time, choose the My_Runs folder of the package (it is remembered after that). A subfolder named after your workbook is created inside it, and two files are written there: ', h('code', null, name + '.xlsx'), ' (your inputs) and ', h('code', null, 'Run_' + name + '.bat'), ' (the launcher).'),
      h('li', null, 'Double-click ', h('code', null, 'Run_' + name + '.bat'), '. A black window opens and runs everything you set to Yes. Leave it open until it says Finished.'),
      h('li', null, 'Results (workbook, figures and Run info) appear in a folder named ', h('code', null, 'Results'), ' inside that same subfolder, so everything for one workbook stays together. If something goes wrong, the window text and run_log.txt show what happened.'),
      h('li', null, 'To change something, open the workbook here again (Open), edit, and save.')),
    h('p', { class: 'note ok' }, h('b', null, 'Large data set? '), 'Save here (settings and options go into the workbook), open the .xlsx in Excel, enter or paste your data in the yellow-headed sheets, save it, then double-click the launcher. You can also bring the filled workbook back here with "Import data from Excel" to check it first.'),
    h('p', { class: 'hint' }, 'If your browser cannot save into a folder, two files are downloaded instead; put them in the same folder. The launcher needs R installed on the computer that runs it.'));
}
function wizard() {
  const body = [goalStep, dataStep, settingsPanel, checkStep, saveStep][ui.step]();
  const nav = h('div', { class: 'wiznav' }, h('button', { class: 'btn', disabled: ui.step === 0, onclick: () => { ui.step--; render(); } }, 'Back'), h('span', { class: 'sp' }), ui.step < 4 ? h('button', { class: 'btn primary', onclick: () => { if (ui.step === 0 && S.settings[toolBy('clam').run] === 'Yes' && R.clamTypeNum(getOpt('clam', 'type')) === null) { toast('Choose the clam curve type (the cards under the age-depth model card).', 'warn'); return; } if (ui.step === 0 && !chosen().length) { toast(ui.goalsOpen.agemodel ? 'Choose clam, Bacon or both under the age-depth model card.' : 'Tick at least one thing you want to do.', 'warn'); return; } ui.step++; render(); } }, 'Next') : null);
  return h('div', { class: 'wiz' }, stepper(), h('div', { class: 'wizbody' }, exBanner(), body, nav));
}

// ------------------------------------------------------------------ expert view
function expert() {
  const side = h('nav', { class: 'side' });
  const item = (label, active, onclick, extra) => h('div', { class: 'sitem' + (active ? ' act' : '') }, h('button', { class: 'slink', onclick }, label), extra);
  side.appendChild(item('Settings', ui.view.kind === 'settings', () => { ui.view = { kind: 'settings' }; render(); }));
  side.appendChild(item('Model options', ui.view.kind === 'sheet' && ui.view.sheet === 'Model_options', () => { ui.view = { kind: 'sheet', sheet: 'Model_options' }; render(); }));
  for (const grp of ['Age models', 'Date tools']) {
    side.appendChild(h('div', { class: 'sgrp' }, grp));
    for (const t of R.TOOLS.filter((x) => x.group === grp)) {
      const yes = S.settings[t.run] === 'Yes';
      const tog = h('label', { class: 'tog', title: 'Run ' + t.label + ': ' + (yes ? 'Yes' : 'No') }, h('input', { type: 'checkbox', checked: yes, onchange: (e) => { S.settings[t.run] = e.target.checked ? 'Yes' : 'No'; markDirty(); scheduleChecks(); const row = e.target.closest('.sitem'); if (row) row.classList.toggle('yes', e.target.checked); const l = e.target.parentElement.querySelector('i'); if (l) l.textContent = e.target.checked ? 'Yes' : 'No'; } }), h('i', null, yes ? 'Yes' : 'No'));
      const it = item(t.label, ui.view.kind === 'sheet' && ui.view.tool === t.key, () => { ui.view = { kind: 'sheet', sheet: t.sheets[0], tool: t.key }; ui.help = false; render(); }, tog); if (yes) it.classList.add('yes'); side.appendChild(it);
    }
  }
  let main;
  if (ui.view.kind === 'settings') main = settingsPanel();
  else {
    const t = ui.view.tool ? toolBy(ui.view.tool) : null; const sheets = t ? t.sheets : [ui.view.sheet];
    const tabs = sheets.length > 1 ? h('div', { class: 'tabs' }, sheets.map((s) => h('button', { 'data-sheet': s, class: 'tab' + (s === ui.view.sheet ? ' cur' : ''), onclick: () => { ui.view = { kind: 'sheet', sheet: s, tool: ui.view.tool }; ui.help = false; render(); } }, s.replace(/_/g, ' '), h('span', { class: 'cnt' }, String(R.entryRows(s, S.sheets[s]).length))))) : null;
    main = h('div', null, hybridBar(), t ? h('div', { class: 'runline' }, 'Run ', h('b', null, t.label), ': ', S.settings[t.run] === 'Yes' ? h('span', { class: 'pill yes' }, 'Yes') : h('span', { class: 'pill' }, 'No (switch it on in the list on the left)')) : null,
      t ? h('div', { class: 'rline' }, h('b', null, 'R function that does the work: '), rLine(t)) : null, t && t.key === 'clam' && S.settings[t.run] === 'Yes' ? h('details', { class: 'clamdet', open: ui.clamDetOpen !== false, ontoggle: (e) => { ui.clamDetOpen = e.target.open; } }, h('summary', null, 'Curve type (required for clam)', clamTypeSafe() === null ? h('span', { class: 'pill', style: 'margin-left:8px;color:var(--bad,#b00020)' }, 'not chosen yet') : h('span', { class: 'pill yes', style: 'margin-left:8px' }, 'type ' + clamTypeSafe())), clamChooser()) : null, tabs, sheetPanel(ui.view.sheet, ui.view.tool));
  }
  return h('div', { class: 'exp' }, side, h('div', { class: 'expmain' }, exBanner(), main, h('details', { class: 'checks', open: true }, h('summary', null, 'Checks ', h('button', { class: 'btn small', onclick: (e) => { e.preventDefault(); ui.mode = 'wizard'; ui.step = 4; render(); } }, 'Save and run...')), h('div', { id: 'checkpanel', class: 'checkpanel' }))));
}

/*@@VIEWER@@*/

// ------------------------------------------------------------------ shell
function goHome() { if (ui.mode !== 'welcome') { ui.prevMode = ui.mode; ui.mode = 'welcome'; } window.scrollTo(0, 0); render(); }
function topbar() {
  return h('header', { class: 'top' }, h('div', { class: 'brand', title: 'Back to the opening page', onclick: goHome }, logoEl('logo mini'), 'GUIsmores ', h('small', null, 'prototype v0.1 · build ' + (window.RGUI_BUILD || '?') + ' UTC')),
    ui.mode !== 'welcome' ? h('button', { class: 'btn small home', title: 'Back to the opening page (your work is kept)', onclick: goHome }, '⌂ Home') : null,
    h('button', { class: 'btn small' + (ui.mode === 'results' ? ' cur' : ''), title: 'See the status, figures and tables of a finished run', onclick: goResults }, 'Results'),
    ui.mode !== 'welcome' ? h('div', { class: 'tools' },
      h('button', { class: 'btn small' + (ui.mode === 'wizard' ? ' cur' : ''), onclick: () => { ui.mode = 'wizard'; render(); } }, 'Guided'),
      h('button', { class: 'btn small' + (ui.mode === 'expert' ? ' cur' : ''), onclick: () => { ui.mode = 'expert'; ui.view = ui.view || { kind: 'settings' }; render(); } }, 'All sheets'),
      h('span', { class: 'sep' }),
      h('button', { class: 'btn small', onclick: () => pickFile(async (f) => { await openFile(f); render(); }) }, 'Open'),
      h('button', { id: 'savebtn', class: 'btn small', title: 'Goes to the Save and run page, where the workbook and launcher are written', onclick: () => { ui.mode = 'wizard'; ui.step = 4; render(); } }, 'Go to Save and run'),
      h('button', { id: 'savestat', class: 'savestat', title: '', onclick: () => { ui.mode = 'wizard'; ui.step = 4; render(); } }, ''),
      h('button', { class: 'btn small', onclick: () => blankTemplate() }, 'Blank template'),
      h('button', { id: 'badge', class: 'badge', title: 'Click to see the list of problems (the Check step)', style: 'cursor:pointer', onclick: () => { ui.mode = 'wizard'; ui.step = 3; render(); } }, '')) : null,
    h('button', { class: 'btn small', title: 'Switch light and dark', onclick: toggleTheme }, 'Light/dark'));
}
function toggleTheme() { const cur = document.documentElement.dataset.theme || (window.matchMedia && matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light'); const nx = cur === 'dark' ? 'light' : 'dark'; document.documentElement.dataset.theme = nx; try { localStorage.setItem('rgui_theme', nx); } catch (e) { /* ignore */ } }
function render() {
  const app = $('#app'); const sy = window.scrollY; app.innerHTML = '';
  app.appendChild(topbar());
  const main = h('main', null);
  if (ui.mode === 'welcome') main.appendChild(welcome()); else if (ui.mode === 'wizard') main.appendChild(wizard()); else if (ui.mode === 'results') main.appendChild(resultsPage()); else main.appendChild(expert());
  app.appendChild(main); app.appendChild(h('div', { id: 'toast', class: 'toast' }));
  if (ui.msg && Date.now() - (ui.msgAt || 0) >= 6000) ui.msg = '';   // a message is shown for 6 seconds in total, however many times the page redraws
  if (ui.msg && (ui.mode !== 'welcome' || (ui.msgKind === 'bad' || ui.msgKind === 'warn'))) { const el = $('#toast'); el.textContent = ui.msg; el.className = 'toast show ' + ui.msgKind; clearTimeout(toast.t); toast.t = setTimeout(() => { el.className = 'toast'; ui.msg = ''; }, Math.max(300, 6000 - (Date.now() - (ui.msgAt || 0)))); }
  updateSaveStat(); if (ui.mode === 'wizard' || ui.mode === 'expert') refreshChecks(); window.scrollTo(0, sy);
}
try { const th = localStorage.getItem('rgui_theme'); if (th) document.documentElement.dataset.theme = th; } catch (e) { /* ignore */ }
window.RGUI_UI = { loadRunDir,  startFromExample,  render, ui, get state() { return S; }, set state(v) { S = v; }, openFile, saveAll, startFresh };
render();
if (window.indexedDB) loadRunDir();
})();
