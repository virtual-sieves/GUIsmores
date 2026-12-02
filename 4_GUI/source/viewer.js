// ================================================================== results viewer (included into ui.js by build_gui.py)
// Looks at the output of an R run: the status and warnings, the figures, and every sheet of the results workbook.
// Nothing is uploaded. Files are read in the browser, from a folder the user picks (or from a folder chosen with the browser's file dialog).
const RES_SKIP_DIRS = /^(bacon_files|clam_files|Cores|coffee_files|\.|__)/i;
const resFresh = () => ({ vf: null, from: '', runs: [], run: null, tab: 'overview', sheet: null, tables: null, log: '', problems: '', busy: '', err: '', filter: '', sort: null, urls: [], lightbox: null, scanned: false });
ui.res = resFresh();
const pad2 = (n) => String(n).padStart(2, '0');

// ---- a "virtual folder": a flat list of {path, name, getFile()} whether it came from a folder handle or from a file dialog
async function walkHandle(dir, prefix, out, depth) {
  if (depth > 5 || out.length > 6000) return;
  for await (const [name, hd] of dir.entries()) {
    if (hd.kind === 'directory') { if (!RES_SKIP_DIRS.test(name)) await walkHandle(hd, prefix + name + '/', out, depth + 1); }
    else out.push({ path: prefix + name, name, getFile: () => hd.getFile() });
  }
}
const vfFromFiles = (list) => [...list].map((f) => ({ path: f.webkitRelativePath || f.name, name: f.name, mtime: f.lastModified, getFile: async () => f }));
const parentOf = (p) => (p.lastIndexOf('/') < 0 ? '' : p.slice(0, p.lastIndexOf('/')));
const lastSeg = (p) => p.slice(p.lastIndexOf('/') + 1);
function parseStamp(name) { const m = /(\d{4})(\d{2})(\d{2})_(\d{2})(\d{2})(\d{2})/.exec(name); return m ? new Date(+m[1], +m[2] - 1, +m[3], +m[4], +m[5], +m[6]) : null; }
const fmtWhen = (d) => (d ? d.getFullYear() + '-' + pad2(d.getMonth() + 1) + '-' + pad2(d.getDate()) + ' ' + pad2(d.getHours()) + ':' + pad2(d.getMinutes()) : '');
function findRuns(vf) {
  const byDir = new Map(); for (const f of vf) { const d = parentOf(f.path); if (!byDir.has(d)) byDir.set(d, []); byDir.get(d).push(f); }
  const runs = [];
  for (const [dir, files] of byDir) {
    const rx = files.find((f) => /_results\.xlsx$/i.test(f.name) && !/^~\$/.test(f.name));
    if (rx) {
      const segs = dir.split('/'); const loose = !dir;   // loose = files picked one by one, not a folder: there is no folder name to read the run from
      const nm = loose ? rx.name.replace(/_results\.xlsx$/i, '') : segs[segs.length - 1]; const ri = segs.lastIndexOf('Results');
      const wbName = loose ? '(the files you chose)' : (ri > 0 ? segs[ri - 1] : (ri === 0 ? '(the folder you chose is the Results folder)' : (segs.length > 1 ? segs[segs.length - 2] : '')));   // a run found inside the Results folder you picked: its workbook folder is above your selection
      const tool = nm.replace(/_\d{8}_\d{6}$/, '');
      runs.push({ kind: 'run', dir, name: nm, label: tool, workbook: wbName, when: parseStamp(nm) || (loose && rx.mtime ? new Date(rx.mtime) : null), files, results: rx });
    }
    for (const f of files) if (/_PROBLEMS_\d{8}_\d{6}\.txt$/i.test(f.name)) runs.push({ kind: 'stopped', dir, name: f.name, label: f.name.replace(/_PROBLEMS_.*$/, ''), workbook: ((dir.split('/').slice(-2, -1)[0] || '') === 'Results' && dir.split('/').length === 2 ? '(the folder you chose is the Results folder)' : (dir.split('/').slice(-2, -1)[0] || '')), when: parseStamp(f.name), files: [f], problemsFile: f });
  }
  runs.sort((a, b) => (b.when ? b.when.getTime() : 0) - (a.when ? a.when.getTime() : 0) || a.name.localeCompare(b.name));
  return runs;
}
async function resScan(vf, from) {
  const r = ui.res; r.vf = vf; r.from = from; r.runs = findRuns(vf); r.scanned = true; r.busy = ''; r.err = '';
  if (!r.runs.length) r.err = 'No results were found in "' + from + '". Look for a folder that holds a file ending in _results.xlsx (it is inside Results, inside the subfolder of your workbook in My_Runs). You can choose My_Runs, a workbook\'s subfolder, the Results folder or one run folder.';
  render();
}
async function resFromRunDir() {
  const dir = await runDirReady(true); if (!dir) { toast('The page needs your permission to look at the run folder. Click again and choose Allow.', 'warn'); return; }
  ui.res.busy = 'Looking through ' + dir.name + '...'; render();
  try { const out = []; await walkHandle(dir, dir.name + '/', out, 0); await resScan(out, dir.name); } catch (e) { ui.res.busy = ''; ui.res.err = 'Could not read the folder: ' + (e && e.message ? e.message : e); render(); }
}
async function resPickFolder() {
  if (!window.showDirectoryPicker) { $('#resdir').click(); return; }
  try { const dir = await window.showDirectoryPicker({ id: 'rgui-results', mode: 'read' }); ui.res.busy = 'Looking through ' + dir.name + '...'; render(); const out = []; await walkHandle(dir, dir.name + '/', out, 0); await resScan(out, dir.name); }
  catch (e) { ui.res.busy = ''; if (!(e && e.name === 'AbortError')) ui.res.err = 'Could not read the folder: ' + (e && e.message ? e.message : e); render(); }
}
async function resFromInput(list, label) { if (!list || !list.length) return; ui.res.busy = 'Looking through the files...'; render(); await resScan(vfFromFiles(list), label || (list[0].webkitRelativePath ? list[0].webkitRelativePath.split('/')[0] : 'the chosen files')); }

// ---- reading a results workbook into plain tables
function cellValue(c) {
  let v = c.value; if (v === null || v === undefined) return '';
  if (typeof v === 'object') {
    if (v instanceof Date) return v.toISOString().slice(0, 19).replace('T', ' ');
    if (v.richText) return v.richText.map((x) => x.text).join('');
    if ('result' in v) { v = v.result; if (v === null || v === undefined) return ''; if (v instanceof Date) return v.toISOString().slice(0, 19).replace('T', ' '); if (typeof v === 'object') return v.error ? String(v.error) : ''; return v; }
    if (v.text !== undefined) return String(v.text);
    if (v.error) return String(v.error);
    return '';
  }
  return v;
}
async function readTables(file) {
  const wb = new ExcelJS.Workbook(); await wb.xlsx.load(await (await file.getFile()).arrayBuffer());
  const tables = [];
  wb.eachSheet((ws) => { const rows = []; const nc = ws.columnCount; ws.eachRow({ includeEmpty: false }, (row, rn) => { const r = []; for (let c = 1; c <= nc; c++) r.push(cellValue(row.getCell(c))); rows.push(r); }); // sentences typed under a table (footnotes) are not data rows: keep them apart so the counts and the copy/CSV buttons only see the data
    const notes = []; const isNote = (r) => nc > 1 && typeof r[0] === 'string' && r[0].length > 30 && r.slice(1).every((v) => v === '' || v === null || v === undefined);
    while (rows.length > 2 && isNote(rows[rows.length - 1])) notes.unshift(rows.pop()[0]);
    tables.push({ name: ws.name, rows, cols: nc, notes }); });
  return tables;
}
const fmtCell = (v) => (typeof v === 'number' ? String(Number(v.toPrecision(10))) : v === null || v === undefined ? '' : String(v));
async function readText(f) { try { return await (await f.getFile()).text(); } catch (e) { return ''; } }

async function openRun(run) {
  const r = ui.res; closeRunUrls(); r.run = run; r.tab = 'overview'; r.tables = null; r.sheet = null; r.log = ''; r.problems = ''; r.filter = ''; r.sort = null; r.err = ''; r.busy = 'Opening ' + run.name + '...'; render();
  try {
    if (run.kind === 'stopped') r.problems = await readText(run.problemsFile);
    else {
      r.tables = await readTables(run.results); r.sheet = (r.tables.find((t) => t.name === 'Date_summary') || r.tables[0] || {}).name || null;
      const lg = run.files.find((f) => /^run_log\.txt$/i.test(f.name)); r.log = lg ? await readText(lg) : '';
      for (const f of run.files.filter((x) => /\.png$/i.test(x.name))) { const file = await f.getFile(); const url = URL.createObjectURL(file); r.urls.push(url); f.url = url; }
    }
  } catch (e) { r.err = 'Could not read this run: ' + (e && e.message ? e.message : e); }
  r.busy = ''; render();
}
function closeRunUrls() { for (const u of ui.res.urls) URL.revokeObjectURL(u); ui.res.urls = []; }
function closeRun() { closeRunUrls(); const r = ui.res; r.run = null; r.tables = null; r.err = ''; render(); }
async function saveEntry(f) { const file = await f.getFile(); const url = URL.createObjectURL(file); const a = h('a', { href: url, download: f.name }); document.body.appendChild(a); a.click(); a.remove(); setTimeout(() => URL.revokeObjectURL(url), 4000); }
async function openPdf(f) { const file = await f.getFile(); const url = URL.createObjectURL(new Blob([await file.arrayBuffer()], { type: 'application/pdf' })); window.open(url, '_blank'); setTimeout(() => URL.revokeObjectURL(url), 60000); }

// ---- table view (filter, sort, copy, CSV) that updates itself without redrawing the whole page
function tsv(rows) { return rows.map((r) => r.map((v) => fmtCell(v).replace(/[\t\r\n]+/g, ' ')).join('\t')).join('\n'); }
function csv(rows) { return rows.map((r) => r.map((v) => { const s = fmtCell(v); return /[",\r\n]/.test(s) ? '"' + s.replace(/"/g, '""') + '"' : s; }).join(',')).join('\r\n'); }
async function copyText(text) { try { await navigator.clipboard.writeText(text); return true; } catch (e) { const ta = h('textarea', { style: 'position:fixed;left:-999px' }, text); document.body.appendChild(ta); ta.select(); let ok = false; try { ok = document.execCommand('copy'); } catch (x) { /* ignore */ } ta.remove(); return ok; } }
function tableView(t) {
  const r = ui.res; const head = t.rows[0] || []; const body = t.rows.slice(1); const LIMIT = 3000;
  const wrap = h('div', { class: 'rtab' }); const info = h('span', { class: 'hint' }); const tb = h('div', { class: 'rtabwrap' });
  const visible = () => {
    let rows = body; const q = r.filter.trim().toLowerCase();
    if (q) { const num = /^-?[0-9][0-9.,]*$/.test(q); const re = num ? new RegExp('(^|[^0-9.,])' + q.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')) : null;   // a number matches from the start of a number or word (20 finds 20 and 20.5, not 120 or 1620)
      rows = rows.filter((row) => row.some((v) => { const t = fmtCell(v).toLowerCase(); return num ? re.test(t) : t.includes(q); })); }
    if (r.sort && r.sort.sheet === t.name) { const { col, dir } = r.sort; rows = rows.slice().sort((a, b) => { const x = a[col], y = b[col]; const nx = typeof x === 'number', ny = typeof y === 'number'; const c = nx && ny ? x - y : (x === '' ? 1 : y === '' ? -1 : fmtCell(x).localeCompare(fmtCell(y), undefined, { numeric: true })); return dir * c; }); }
    return rows;
  };
  const draw = () => {
    const rows = visible(); tb.innerHTML = '';
    const th = head.map((c, j) => h('th', { onclick: () => { r.sort = r.sort && r.sort.sheet === t.name && r.sort.col === j ? { sheet: t.name, col: j, dir: -r.sort.dir } : { sheet: t.name, col: j, dir: 1 }; draw(); }, title: 'Click to sort' }, fmtCell(c), r.sort && r.sort.sheet === t.name && r.sort.col === j ? (r.sort.dir > 0 ? ' ▲' : ' ▼') : ''));
    tb.appendChild(h('table', { class: 'rt' }, h('thead', null, h('tr', null, th)), h('tbody', null, rows.slice(0, LIMIT).map((row) => h('tr', null, head.map((_, j) => h('td', { class: typeof row[j] === 'number' ? 'num' : '' }, fmtCell(row[j]))))))));
    info.textContent = rows.length + ' of ' + body.length + ' row' + (body.length === 1 ? '' : 's') + (rows.length > LIMIT ? ' (the first ' + LIMIT + ' are shown; copy or save the table to get all of them)' : '');
  };
  const filt = h('input', { type: 'search', placeholder: 'Filter rows (a number matches from its start)...', value: r.filter, 'aria-label': 'Filter rows' }); filt.addEventListener('input', () => { r.filter = filt.value; draw(); });
  wrap.appendChild(h('div', { class: 'btnrow' }, filt, info,
    h('button', { class: 'btn small', onclick: async () => toast((await copyText(tsv([head].concat(visible())))) ? 'Copied ' + visible().length + ' row(s). Paste into Excel with Ctrl+V.' : 'The browser would not copy. Use Save as CSV instead.', 'ok') }, 'Copy table (paste into Excel)'),
    h('button', { class: 'btn small', onclick: () => download(t.name + '.csv', '﻿' + csv([head].concat(visible())), 'text/csv') }, 'Save as CSV')));
  draw(); wrap.appendChild(tb); if (t.notes && t.notes.length) wrap.appendChild(h('div', { class: 'hint rnotes' }, t.notes.map((n) => h('p', { style: 'margin:.25em 0' }, n)))); return wrap;
}

// ---- screens
function logSummary(log) {
  const done = /\bDONE\b/.test(log); const warn = []; let on = false;
  for (const ln of log.split(/\r?\n/)) { if (/^WARNINGS/i.test(ln)) { on = true; continue; } if (on) { if (/^\s*-\s/.test(ln)) warn.push(ln.replace(/^\s*-\s*/, '')); else if (ln.trim() && !/^\s/.test(ln)) on = false; } }
  return { done, warn };
}
function overviewTab(run) {
  const r = ui.res; if (run.kind === 'stopped') return h('div', null, h('p', { class: 'note bad' }, 'This run stopped before it started: the workbook has problems that must be fixed first. Nothing was calculated.'), h('pre', { class: 'logbox' }, r.problems || '(empty)'), h('p', { class: 'hint' }, 'Fix the listed cells in the workbook (open it in this page to see them with "Go to"), save, and run again.'));
  const ls = logSummary(r.log); const wsheet = (r.tables || []).find((t) => t.name === 'Warnings'); const wrows = wsheet ? wsheet.rows.slice(1).map((x) => x.map(fmtCell).filter(Boolean).join(' ')).filter(Boolean) : [];
  const warns = wrows.length ? wrows : ls.warn;
  const figs = run.files.filter((f) => /\.(png|pdf)$/i.test(f.name)); const other = run.files.filter((f) => !/\.(png|pdf)$/i.test(f.name) && !/^~\$/.test(f.name));
  const fileRow = (f) => h('tr', null, h('td', null, f.name), h('td', null, h('button', { class: 'btn small', onclick: () => (/\.pdf$/i.test(f.name) ? openPdf(f) : saveEntry(f)) }, /\.pdf$/i.test(f.name) ? 'Open' : 'Save a copy')));
  return h('div', null,
    h('div', { class: 'note ' + (ls.done || !r.log ? 'ok' : 'warn') }, h('b', null, ls.done ? 'The run finished. ' : (r.log ? 'The log does not say the run finished. ' : 'Results found. ')), warns.length ? warns.length + ' warning' + (warns.length === 1 ? '' : 's') + ' (below).' : 'No warnings were recorded.'),
    warns.length ? h('div', null, h('h4', null, 'Warnings'), h('ul', { class: 'warnlist' }, warns.map((w) => h('li', null, w)))) : null,
    h('h4', null, 'Files in this run'), h('table', { class: 'helptab' }, figs.concat(other).map(fileRow)),
    r.log ? h('details', null, h('summary', null, 'The run log (run_log.txt)'), h('pre', { class: 'logbox' }, r.log)) : null);
}
function figuresTab(run) {
  const r = ui.res; const pngs = run.files.filter((f) => /\.png$/i.test(f.name)); const pdfs = run.files.filter((f) => /\.pdf$/i.test(f.name));
  if (!pngs.length && !pdfs.length) return h('p', { class: 'hint' }, 'This run has no figure files.');
  return h('div', null, h('p', { class: 'hint' }, 'Click a picture to enlarge it. The PNG is for slides and documents; the PDF stays sharp at any size.'),
    h('div', { class: 'figgrid' }, pngs.map((f) => { const pdf = pdfs.find((p) => p.name.replace(/\.pdf$/i, '') === f.name.replace(/\.png$/i, ''));
      return h('figure', null, h('img', { src: f.url, alt: f.name, onclick: () => { r.lightbox = f; render(); } }), h('figcaption', null, h('span', null, f.name), h('span', { class: 'btnrow' }, h('button', { class: 'btn small', onclick: () => saveEntry(f) }, 'Save PNG'), pdf ? h('button', { class: 'btn small', onclick: () => openPdf(pdf) }, 'Open PDF') : null))); })),
    pdfs.filter((p) => !pngs.some((f) => f.name.replace(/\.png$/i, '') === p.name.replace(/\.pdf$/i, ''))).length ? h('p', null, 'PDF only: ', pdfs.filter((p) => !pngs.some((f) => f.name.replace(/\.png$/i, '') === p.name.replace(/\.pdf$/i, ''))).map((p) => h('button', { class: 'btn small', onclick: () => openPdf(p) }, p.name))) : null);
}
function tablesTab(run) {
  const r = ui.res; const ts = r.tables || []; if (!ts.length) return h('p', { class: 'hint' }, 'The results workbook has no sheets.');
  const t = ts.find((x) => x.name === r.sheet) || ts[0];
  const tabs = h('div', { class: 'tabs' }, ts.map((x) => h('button', { class: 'tab' + (x.name === t.name ? ' cur' : ''), onclick: () => { r.sheet = x.name; r.filter = ''; r.sort = null; render(); } }, x.name.replace(/_/g, ' '), h('span', { class: 'cnt' }, String(Math.max(0, x.rows.length - 1))))));
  const text = t.cols === 1 ? h('div', { class: 'guide' }, t.rows.slice(/^(Text|Warning)$/i.test(fmtCell((t.rows[0] || [])[0])) ? 1 : 0).map((x) => h('p', null, fmtCell(x[0])))) : tableView(t);
  return h('div', null, h('p', { class: 'hint' }, 'The sheets of ' + run.results.name + '. Click a column title to sort; type in the box to filter. "Copy table" puts the rows on the clipboard so you can paste them into Excel.'), tabs, text,
    h('div', { class: 'btnrow' }, h('button', { class: 'btn small', onclick: () => saveEntry(run.results) }, 'Save a copy of the whole results workbook')));
}
function resultsRunView() {
  const r = ui.res; const run = r.run;
  const tabs = run.kind === 'stopped' ? [['overview', 'What went wrong']] : [['overview', 'Overview'], ['figures', 'Figures'], ['tables', 'Tables']];
  return h('div', { class: 'resrun' },
    h('div', { class: 'btnrow' }, h('button', { class: 'btn small', onclick: closeRun }, '← All runs'), h('b', null, run.name), run.when ? h('span', { class: 'hint' }, fmtWhen(run.when)) : null),
    h('div', { class: 'tabs' }, tabs.map(([k, label]) => h('button', { class: 'tab' + (r.tab === k ? ' cur' : ''), onclick: () => { r.tab = k; render(); } }, label))),
    r.err ? h('p', { class: 'note bad' }, r.err) : null,
    r.busy ? h('p', { class: 'note ok' }, r.busy) : null,
    r.tab === 'figures' ? figuresTab(run) : r.tab === 'tables' ? tablesTab(run) : overviewTab(run),
    r.lightbox ? h('div', { class: 'lightbox', onclick: () => { r.lightbox = null; render(); } }, h('img', { src: r.lightbox.url, alt: r.lightbox.name }), h('div', { class: 'hint' }, r.lightbox.name + ' (click anywhere to close)')) : null);
}
function resultsPage() {
  const r = ui.res; const picker = !!window.showDirectoryPicker; const has = !!ui.runDir;
  if (r.run) return resultsRunView();
  const finder = h('div', { class: 'resfind' },
    h('p', { class: 'lead' }, 'Look at the results of a run: status and warnings, the figures, and every table, without opening Excel. Nothing is uploaded; the page reads the files from your computer.'),
    h('div', { class: 'btnrow' },
      has ? h('button', { class: 'btn primary', onclick: resFromRunDir }, 'Look in my run folder (' + ui.runDir.name + ')') : null,
      h('button', { class: has ? 'btn' : 'btn primary', onclick: resPickFolder }, 'Choose a folder...'),
      h('button', { class: 'btn', onclick: () => $('#resfiles').click() }, 'Choose files instead...')),
    h('input', { type: 'file', id: 'resdir', style: 'display:none', webkitdirectory: true, directory: true, multiple: true, onchange: (e) => resFromInput(e.target.files) }),
    h('input', { type: 'file', id: 'resfiles', style: 'display:none', multiple: true, accept: '.xlsx,.png,.pdf,.txt,.csv', onchange: (e) => resFromInput(e.target.files, 'the chosen files') }),
    h('p', { class: 'hint' }, picker ? '' : 'This browser asks you to confirm an "upload" when you choose a folder; nothing leaves your computer, the files are only read here. ', 'Pick My_Runs (all your runs), the subfolder of one workbook, its Results folder, or a single run folder. With "Choose files", select the results .xlsx together with the .png, .pdf and run_log.txt files from the same run.'),
    r.busy ? h('p', { class: 'note ok' }, r.busy) : null, r.err ? h('p', { class: 'note warn' }, r.err) : null);
  const list = r.runs.length ? h('div', null, h('h3', null, r.runs.length + ' run' + (r.runs.length === 1 ? '' : 's') + ' found in ' + r.from),
    h('table', { class: 'helptab runs' }, h('thead', null, h('tr', null, ['When', 'Run', 'Workbook', ''].map((t) => h('th', null, t)))),
      h('tbody', null, r.runs.map((run) => h('tr', null, h('td', null, fmtWhen(run.when)), h('td', null, run.kind === 'stopped' ? h('span', null, run.label, ' ', h('span', { class: 'pill bad' }, 'stopped: problems')) : run.label), h('td', null, run.workbook), h('td', null, h('button', { class: 'btn small primary', onclick: () => openRun(run) }, run.kind === 'stopped' ? 'See the problems' : 'Open'))))))) : null;
  return h('div', { class: 'resv' }, h('h2', null, 'Results'), finder, list);
}
document.addEventListener('keydown', (e) => { if (e.key === 'Escape' && ui.res && ui.res.lightbox) { ui.res.lightbox = null; render(); } });
function goResults() { if (ui.mode !== 'results') ui.prevMode = ui.mode === 'welcome' ? ui.prevMode : ui.mode; ui.mode = 'results'; window.scrollTo(0, 0); render(); }
