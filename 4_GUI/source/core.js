/* GUIsmores core: workbook layout, checks, reading and writing the input workbook. No DOM here (tested in Node). */
(function (root) {
'use strict';
const SC = root.SCHEMA;

// ------------------------------------------------------------------ tools and goals
const TOOLS = [
  { key: 'clam', run: 'Run clam', label: 'clam', group: 'Age models', sheets: ['Dates', 'Structure'], blurb: 'Age-depth model by classical interpolation or regression through calibrated dates (Blaauw 2010).' },
  { key: 'Bacon', run: 'Run Bacon', label: 'Bacon', group: 'Age models', sheets: ['Dates', 'Structure'], blurb: 'Bayesian age-depth model: accumulation rate and memory are learned from the dates (Blaauw and Christen 2011).' },
  { key: 'rplum', run: 'Run rplum', label: 'rplum', group: 'Age models', sheets: ['Dates', 'Pb210', 'Structure'], blurb: 'Bayesian age-depth model that combines Pb-210 data with radiocarbon dates, for recent sediments (Aquino-Lopez et al.).' },
  { key: 'coffee (strat)', run: 'Run coffee (strat)', label: 'coffee (sequence)', group: 'Age models', sheets: ['Strat'], blurb: 'Dates in a known order (stratigraphic sequence), with undated levels and gaps of exact or normally distributed length allowed (Blaauw et al.).' },
  { key: 'coffee (rings)', run: 'Run coffee (rings)', label: 'coffee (tree rings)', group: 'Age models', sheets: ['Rings'], blurb: 'Wiggle-matching of radiocarbon dates on tree rings of known spacing.' },
  { key: 'tool Calibrate', run: 'Run tool Calibrate', label: 'Calibrate', group: 'Date tools', sheets: ['Tool_Calibrate'], blurb: 'Calibrate any list of radiocarbon dates; no depths needed.' },
  { key: 'tool Convert', run: 'Run tool Convert', label: 'Convert', group: 'Date tools', sheets: ['Tool_Convert'], blurb: 'Convert between 14C BP, F14C, pMC, D14C and the calendar scales, or look up the calibration curve.' },
  { key: 'tool Pool', run: 'Run tool Pool', label: 'Pool replicates', group: 'Date tools', sheets: ['Tool_Pool'], blurb: 'Chi-square test and pooled age for replicate dates of the SAME sample.' },
  { key: 'tool Weighted mean', run: 'Run tool Weighted mean', label: 'Weighted mean', group: 'Date tools', sheets: ['Tool_Weighted_mean'], blurb: 'Weighted mean and error of several 14C ages, by group.' },
  { key: 'tool Overlap', run: 'Run tool Overlap', label: 'Overlap', group: 'Date tools', sheets: ['Tool_Overlap'], blurb: 'How much do the calibrated distributions of two or more dates overlap?' },
  { key: 'tool Older or younger', run: 'Run tool Older or younger', label: 'Older or younger', group: 'Date tools', sheets: ['Tool_Older_younger'], blurb: 'Probability that each date is older, or younger, than a calendar year you name.' },
  { key: 'tool Time span', run: 'Run tool Time span', label: 'Time span', group: 'Date tools', sheets: ['Tool_Time_span'], blurb: 'Time span between two dates, with both uncertainties.' },
  { key: 'tool Combine as one', run: 'Run tool Combine as one', label: 'Combine as one', group: 'Date tools', sheets: ['Tool_Combine'], blurb: 'Combine dates of ONE short-lived event into a single distribution (use with care).' },
  { key: 'tool Contaminate', run: 'Run tool Contaminate', label: 'Contaminate', group: 'Date tools', sheets: ['Tool_Contaminate'], blurb: 'What age would a sample of known true age show if it were contaminated with carbon of known F14C?' },
  { key: 'tool Muck', run: 'Run tool Muck', label: 'Muck', group: 'Date tools', sheets: ['Tool_Muck'], blurb: 'Working backwards: how much contamination turns a target age into the observed age?' },
  { key: 'tool Push normal', run: 'Run tool Push normal', label: 'Push normal', group: 'Date tools', sheets: ['Tool_Push_normal'], blurb: 'Calibrate a date, then push it older or younger by a normally distributed number of years (for example an old-wood offset).' },
  { key: 'tool Reservoir', run: 'Run tool Reservoir', label: 'Reservoir lookup', group: 'Date tools', sheets: ['Tool_Reservoir'], blurb: 'Marine reservoir offset (delta R) around a site, from the nearest shells in the marine database that ships with rice.' },
  { key: 'tool Sim date', run: 'Run tool Sim date', label: 'Simulate dates', group: 'Date tools', sheets: ['Tool_Sim_date'], blurb: 'Simulate radiocarbon dates for a known calendar age.' },
  { key: 'tool howmuchC14', run: 'Run tool howmuchC14', label: 'howmuchC14', group: 'Date tools', sheets: ['Tool_howmuchC14'], blurb: 'How many 14C atoms are left in a sample of a given age and carbon weight, and how many an AMS would count.' },
];
// the R functions behind each tool (what the wrappers call); 'own' = arithmetic done by this tool's wrapper
const RUSES = {
  'clam': { fns: ['clam::clam()'], cite: 'Blaauw 2010' },
  'Bacon': { fns: ['rbacon::Bacon()', 'rbacon::agedepth()'], cite: 'Blaauw and Christen 2011' },
  'rplum': { fns: ['rplum::Plum()'], cite: 'Aquino-Lopez et al.' },
  'coffee (strat)': { fns: ['coffee::strat()'], cite: 'Blaauw et al.' },
  'coffee (rings)': { fns: ['coffee::rings()'], cite: 'Blaauw et al.' },
  'tool Calibrate': { fns: ['rice::caldist()', 'rice::hpd()'], note: 'curves read with rintcal::ccurve()' },
  'tool Convert': { fns: ['rice::calBPtoC14()', 'rice::C14tocalBP()'], note: 'F14C, pMC, D14C and calendar-scale conversions are calculated by the tool' },
  'tool Pool': { fns: [], note: 'calculated by the tool (chi-square test of Ward and Wilson 1978; no R package function)' },
  'tool Weighted mean': { fns: [], note: 'calculated by the tool (inverse-variance weights; no R package function)' },
  'tool Overlap': { fns: ['rice::caldist()', 'rice::hpd.overlap()'], note: 'the overlap percentage is calculated by the tool and checked against rice' },
  'tool Older or younger': { fns: ['rice::older()', 'rice::younger()'] },
  'tool Time span': { fns: ['rice::caldist()'], note: 'the span is calculated exactly by the tool (rice::span estimates the same thing by simulation)' },
  'tool Combine as one': { fns: ['rice::as.one()'] },
  'tool Contaminate': { fns: ['rice::contaminate()'], note: 'monte_carlo = No uses a plain formula in the tool' },
  'tool Muck': { fns: ['rice::muck()'], note: 'monte_carlo = No uses a plain formula in the tool' },
  'tool Push normal': { fns: ['rice::push.normal()'] },
  'tool Reservoir': { fns: ['rice::find.shells()', 'rice::shells.mean()'] },
  'tool Sim date': { fns: ['rice::sim.date()'] },
  'tool howmuchC14': { fns: ['rice::howmuchC14()'] },
};
TOOLS.forEach((t) => { t.r = RUSES[t.key] || { fns: [] }; });
const GOALS = [
  { id: 'agemodel', pick: true, title: 'Build an age-depth model for a sediment core', text: 'You have radiocarbon dates at known depths and want an age for every depth.', tools: ['clam', 'Bacon'] },
  { id: 'pb210', title: 'Age-depth model for a recent core with Pb-210', text: 'Your core has Pb-210 measurements (and maybe a few radiocarbon dates) covering roughly the last 150 years.', tools: ['rplum'] },
  { id: 'sequence', title: 'Date a sequence in a known order', text: 'Dates come from layers in a known order (stratigraphy), possibly with undated layers or gaps of known (exact or approximate) length.', tools: ['coffee (strat)'] },
  { id: 'rings', title: 'Wiggle-match dates from tree rings', text: 'Dates come from tree rings with a known number of years between them.', tools: ['coffee (rings)'] },
  { id: 'calibrate', title: 'Calibrate a list of radiocarbon dates', text: 'You just want calendar ages for some radiocarbon dates; no depths needed.', tools: ['tool Calibrate'] },
  { id: 'convert', title: 'Convert between age scales', text: '14C BP, F14C, pMC, D14C, cal BP, C.E./B.C.E. and b2k; or look up the calibration curve.', tools: ['tool Convert'] },
  { id: 'agree', title: 'Test whether dates agree, or combine them', text: 'Replicates of one sample, several dates on one event, or how much calibrated dates overlap.', tools: ['tool Pool', 'tool Weighted mean', 'tool Overlap', 'tool Combine as one'] },
  { id: 'compare', title: 'Compare dates with one another or with a year', text: 'Is this date older or younger than a known year? How long was the time between two dates?', tools: ['tool Older or younger', 'tool Time span'] },
  { id: 'contam', title: 'Contamination and old-wood offsets', text: 'See what contamination does to an age, work backwards from an observed age, or shift a date by an old-wood offset.', tools: ['tool Contaminate', 'tool Muck', 'tool Push normal'] },
  { id: 'reservoir', title: 'Find the marine reservoir offset for a site', text: 'Look up delta R from the marine shells nearest to your site.', tools: ['tool Reservoir'] },
  { id: 'simulate', title: 'Simulate dates, or count 14C atoms', text: 'Teaching and planning: simulated dates for a known age, or how much 14C a sample holds.', tools: ['tool Sim date', 'tool howmuchC14'] },
];
// rows the options sheet needs for a tool (shown to the user, never added silently)
const OPTION_DEFAULTS = {
  'tool Contaminate': [['Contaminate', 'monte_carlo', 'Yes', '', "Yes = rice's Monte Carlo (random draws); No = plain formula calculated by the tool."], ['Contaminate', 'iterations', '10000', 'draws', 'Number of Monte Carlo draws (100 or more).'], ['Contaminate', 'seed', '123', '', 'A whole number makes the draws repeatable; none = different every time.']],
  'tool Muck': [['Muck', 'monte_carlo', 'Yes', '', "Yes = rice's Monte Carlo; No = plain formula calculated by the tool."], ['Muck', 'iterations', '10000', 'draws', 'Required when monte_carlo = Yes.'], ['Muck', 'seed', '123', '', 'Required when monte_carlo = Yes.']],
  'tool Push normal': [['Push normal', 'draws', '100000', 'draws', 'Number of random draws per date (1000 or more).'], ['Push normal', 'seed', '123', '', 'A whole number makes a run repeatable; none = different every time.']],
  'tool Sim date': [['Sim date', 'seed', '123', '', 'A whole number makes the simulated dates repeatable; none = different every time.']],
};

// ---- clam curve types (wizard chooser): text, defaults, sketch maths. The R wrapper stays the final authority.
const CLAM_CURVES = [
  { n: 1, name: 'interpolation', title: 'Interpolation', line: 'Straight lines between neighboring dates.',
    when: 'You want a quick first look, or you trust every date and want the curve to pass through each one.', watch: 'No smoothing at all: one bad date bends the curve, and the spread between dates can look too small.' },
  { n: 2, name: 'polynomial', title: 'Polynomial', line: 'One smooth curve fit through all dates (a regression).',
    when: 'Your dates scatter a little around a simple trend, and you want to choose how bendy it is.', watch: 'High degrees wiggle, especially near the ends. The degree can be at most two fewer than the number of dates in the model.' },
  { n: 3, name: 'cubic spline', title: 'Cubic spline', line: 'A smooth curve that passes through every date.',
    when: 'Your dates are good and you want a smooth curve instead of straight lines.', watch: 'It can overshoot between dates and run into age reversals when the dates are unevenly spaced.' },
  { n: 4, name: 'smooth spline', title: 'Smooth spline', line: 'A flexible curve that need not touch each date.',
    when: 'Your dates scatter around a smooth curve, and you want the curve to follow the general trend.', watch: 'Needs at least 4 dates. Too smooth hides real changes in accumulation; too loose follows the scatter.' },
  { n: 5, name: 'loess', title: 'Loess', line: 'A local fit that follows the trend near each depth.',
    when: 'You have many dates and the trend changes along the core.', watch: 'Cannot extend beyond the dated depths and cannot be combined with a hiatus. Needs plenty of dates.' },
];
const CLAM_SMOOTH = {
  2: { label: 'Polynomial degree', def: '1', help: 'A whole number of 1 or more. 1 = a straight line, 2 = a quadratic curve, and so on. clam\'s own default is 1.' },
  4: { label: 'Smoothing spline: spar', def: '0.3', help: 'Greater than 0, at most 1.5. Larger = smoother. clam\'s own default is 0.3.' },
  5: { label: 'Loess: span', def: '0.75', help: 'Greater than 0, at most 1. Larger = smoother. clam\'s own default is 0.75.' },
};
const clamTypeNum = (v) => { const t = String(v ?? '').trim().toLowerCase(); const c = CLAM_CURVES.find((x) => x.name === t || String(x.n) === t); return c ? c.n : null; };
// tiny worked sketch: five invented dates, the curve each type would draw through them (age as a function of depth)
const CLAM_DEMO = { depth: [10, 30, 50, 70, 90], age: [300, 1500, 1700, 3200, 3400] };
function clamSketch(type, smooth) {
  const X = CLAM_DEMO.depth, Y = CLAM_DEMO.age, n = X.length; const grid = []; for (let d = 10; d <= 90; d += 2) grid.push(d);
  const lin = (d) => { let i = 0; while (i < n - 2 && d > X[i + 1]) i++; return Y[i] + (Y[i + 1] - Y[i]) * (d - X[i]) / (X[i + 1] - X[i]); };
  const poly = (deg) => { deg = Math.max(1, Math.min(n - 1, Math.round(deg))); const m = deg + 1; const sc = (d) => (d - 50) / 40;
    const A = Array.from({ length: m }, () => new Array(m + 1).fill(0));
    for (let k = 0; k < n; k++) for (let i = 0; i < m; i++) { for (let j = 0; j < m; j++) A[i][j] += Math.pow(sc(X[k]), i + j); A[i][m] += Math.pow(sc(X[k]), i) * Y[k]; }
    for (let i = 0; i < m; i++) { let p = i; for (let r = i + 1; r < m; r++) if (Math.abs(A[r][i]) > Math.abs(A[p][i])) p = r; [A[i], A[p]] = [A[p], A[i]]; for (let r = i + 1; r < m; r++) { const f = A[r][i] / A[i][i]; for (let c = i; c <= m; c++) A[r][c] -= f * A[i][c]; } }
    const b = new Array(m).fill(0); for (let i = m - 1; i >= 0; i--) { let t = A[i][m]; for (let j = i + 1; j < m; j++) t -= A[i][j] * b[j]; b[i] = t / A[i][i]; }
    return (d) => b.reduce((a, c, i) => a + c * Math.pow(sc(d), i), 0); };
  const spline = () => { const h = []; for (let i = 0; i < n - 1; i++) h.push(X[i + 1] - X[i]); const M = new Array(n).fill(0);
    const a = [], bb = [], c = [], r = []; for (let i = 1; i < n - 1; i++) { a.push(h[i - 1]); bb.push(2 * (h[i - 1] + h[i])); c.push(h[i]); r.push(6 * ((Y[i + 1] - Y[i]) / h[i] - (Y[i] - Y[i - 1]) / h[i - 1])); }
    for (let i = 1; i < r.length; i++) { const w = a[i] / bb[i - 1]; bb[i] -= w * c[i - 1]; r[i] -= w * r[i - 1]; }
    const mm = new Array(r.length).fill(0); for (let i = r.length - 1; i >= 0; i--) mm[i] = (r[i] - (i < r.length - 1 ? c[i] * mm[i + 1] : 0)) / bb[i]; for (let i = 0; i < mm.length; i++) M[i + 1] = mm[i];
    return (d) => { let i = 0; while (i < n - 2 && d > X[i + 1]) i++; const t1 = X[i + 1] - d, t0 = d - X[i]; return M[i] * t1 * t1 * t1 / (6 * h[i]) + M[i + 1] * t0 * t0 * t0 / (6 * h[i]) + (Y[i] / h[i] - M[i] * h[i] / 6) * t1 + (Y[i + 1] / h[i] - M[i + 1] * h[i] / 6) * t0; }; };
  const loess = (span) => { const k = Math.max(3, Math.min(n, Math.ceil(span * n))); return (d) => { const dist = X.map((x, i) => ({ i, a: Math.abs(x - d) })).sort((p, q) => p.a - q.a).slice(0, k); const hmax = Math.max(dist[k - 1].a, 1e-9) * 1.0001;
    let sw = 0, sx = 0, sy = 0, sxx = 0, sxy = 0; for (const { i, a } of dist) { const w = Math.pow(1 - Math.pow(a / hmax, 3), 3); sw += w; sx += w * X[i]; sy += w * Y[i]; sxx += w * X[i] * X[i]; sxy += w * X[i] * Y[i]; }
    const den = sw * sxx - sx * sx; if (Math.abs(den) < 1e-9) return sy / sw; const b1 = (sw * sxy - sx * sy) / den; return (sy - b1 * sx) / sw + b1 * d; }; };
  const num_ = (v, dflt) => { const x = Number(String(v ?? '').replace(',', '.')); return isFinite(x) && String(v ?? '').trim() !== '' ? x : dflt; };
  let f;
  if (type === 1) f = lin; else if (type === 2) f = poly(num_(smooth, 1)); else if (type === 3) f = spline();
  else if (type === 4) { const sp = spline(), p2 = poly(2); const w = Math.max(0.15, Math.min(1, num_(smooth, 0.3) / 0.6)); f = (d) => (1 - w) * sp(d) + w * p2(d); }
  else f = loess(Math.max(0.3, Math.min(1, num_(smooth, 0.75))));
  return { pts: X.map((d, i) => [Y[i], d]), curve: grid.map((d) => [f(d), d]) };
}
const MODEL_OF = { 'clam': 'clam', 'tool Contaminate': 'Contaminate', 'tool Muck': 'Muck', 'tool Push normal': 'Push normal', 'tool Sim date': 'Sim date' };

// ------------------------------------------------------------------ small helpers
const isBlank = (x) => x === null || x === undefined || String(x).trim() === '';
const num = (x) => { if (isBlank(x)) return NaN; const t = String(x).trim(); const v = Number(t); return (isFinite(v) && !/^0x/i.test(t)) ? v : NaN; };
const NUMERIC_TEXT = new Set(['Lab ID', 'Group', 'Site ID', 'Row ID', 'Notes', 'Material', 'Material detail', 'Age type', 'Age basis', 'Calibration curve', 'Reason if excluded', 'Include in model', 'Include', 'Row type', 'Order', 'Direction', 'Solve for', 'From scale', 'To scale', 'Year scale', 'Age scale', 'Feeding', 'Type', 'Model', 'Parameter', 'Value', 'Units', 'Note']);
const colInfo = (sheet) => SC.sheets[sheet].cols;
const colIdx = (sheet, name) => colInfo(sheet).findIndex((c) => c.name === name);
const isCalc = (c) => /\(calculated\)$/.test(c.name);
const isNumericCol = (sheet, c) => !NUMERIC_TEXT.has(c.name) && !isCalc(c) && sheet !== 'Model_options';
const FIXED_SETTINGS = ['Schema version', 'Reference year for BP (fixed)', 'B.C.E. year convention (fixed)'];

function toCalBP(type, age) { if (type === 'C.E.') return 1950 - age; if (type === 'B.C.E.') return 1949 + age; if (type === 'b2k') return age - 50; if (type === 'cal BP') return age; return NaN; }
function calcCalBP(type, age) { if (isBlank(type) || isBlank(age)) return ''; const a = num(age); if (isNaN(a)) return ''; const v = toCalBP(String(type).trim(), a); return isNaN(v) ? '' : String(v); }

function newSettings() { const S = {}; for (const [k, v] of SC.settings) S[k] = (v === null || v === undefined) ? '' : String(v); return S; }
function newSheets() { const R = {}; for (const n of SC.order) R[n] = []; return R; }
function newState() { return { settings: newSettings(), sheets: newSheets(), notes: [] }; }
const entryRows = (sheet, rows) => rows.map((r, i) => ({ r, i })).filter(({ r }) => r.some((v, j) => !isBlank(v) && !isCalc(colInfo(sheet)[j])));

// ------------------------------------------------------------------ checks (same rules as the R wrappers)
function mkIssues() { const a = []; return { list: a, err(sheet, col, row, msg, fix) { a.push({ kind: 'error', sheet, col, row, msg, fix }); }, warn(sheet, row, msg) { a.push({ kind: 'warning', sheet, col: null, row, msg }); } }; }
const FIG_HEX = /^#[0-9A-Fa-f]{6}$/;
function figLists() { const F = SC.fig; return { 'Figure color preset': Object.keys(F.presets), 'Figure background': Object.keys(F.bg), 'Figure font': F.fonts, 'Figure text size': Object.keys(F.sizes), 'Figure shape': Object.keys(F.shapes), 'Figure resolution (dpi)': F.dpis, 'Figure legend': F.legends, 'Figure tick marks': F.ticks, 'Figure minor tick marks': F.minor, 'Figure grid lines': F.grid, 'Figure age-depth axes': F.orient, 'Figure native date distributions': F.native, 'Figure date panels': F.panels, 'Figure date panels layout': F.layout }; }
// ---- figure theme: the same derivation as fig_set_theme() in rgui_common.R (test_figs.js compares the two)
function hexRgb(h) { const m = /^#?([0-9a-f]{6})$/i.exec(h); const n = parseInt(m[1], 16); return [(n >> 16) & 255, (n >> 8) & 255, n & 255]; }
function rgbHex(a) { return '#' + a.map((v) => Math.max(0, Math.min(255, Math.round(v))).toString(16).padStart(2, '0')).join('').toUpperCase(); }
function figMix(c1, c2, w) { const a = hexRgb(c1), b = hexRgb(c2); return rgbHex(a.map((v, i) => Math.floor((1 - w) * v + w * b[i] + 0.5))); }
// axis rows of the age-depth figures: numbers, or null for automatic (invalid entries are reported by checkSettings)
function figAxis(S) { const r = {}; for (const k of SC.fig.axkeys) { const v = S[k]; const n = isBlank(v) ? NaN : num(v); r[k] = isNaN(n) ? null : n; } return r; }
function figTheme(S) {
  const F = SC.fig; const g = (k, d) => { const v = S[k]; return isBlank(v) ? d : String(v).trim(); };
  const pick = (v, list, d) => (list.includes(v) ? v : d);
  const preset = pick(g('Figure color preset', 'Default'), Object.keys(F.presets), 'Default'); const P = F.presets[preset];
  const mc = g('Figure main color', ''); const main = FIG_HEX.test(mc) ? mc.toUpperCase() : P.main.toUpperCase();
  const ac = g('Figure accent color', ''); const accent = FIG_HEX.test(ac) ? ac.toUpperCase() : P.accent.toUpperCase();
  const bgname = pick(g('Figure background', 'white'), Object.keys(F.bg), 'white'); const bg = F.bg[bgname]; const dark = bgname === 'dark';
  const fg = dark ? '#F2F2F2' : '#000000'; const bgs = bg === 'transparent' ? '#FFFFFF' : bg;
  let good = P.good.toUpperCase(), bad = P.bad.toUpperCase();
  if (dark) { good = figMix(good, '#ffffff', 0.45); bad = figMix(bad, '#ffffff', 0.25); }
  const cols = { main, accent, good, bad, fg, edge: figMix(fg, bgs, 0.25), mid: figMix(fg, bgs, 0.5), fill: figMix(fg, bgs, 0.6), light: figMix(fg, bgs, 0.8), deep: dark ? figMix(main, '#ffffff', 0.45) : figMix(main, '#000000', 0.55), tint: figMix(main, bgs, 0.92) };
  let pal = P.pal.map((c) => c.toUpperCase());
  if (dark && preset === 'Grayscale') { Object.assign(cols, { main: '#D9D9D9', accent: '#8C8C8C', good: '#FFFFFF', bad: '#A6A6A6' }); pal = pal.slice().reverse(); }
  const sizeName = pick(g('Figure text size', 'Normal'), Object.keys(F.sizes), 'Normal'); const shapeName = pick(g('Figure shape', 'Standard'), Object.keys(F.shapes), 'Standard');
  return { preset, bgname, bg, dark, fg, cols, pal, badName: P.bad_name, font: pick(g('Figure font', 'sans'), F.fonts, 'sans'), sizeName, size: F.sizes[sizeName], shapeName, shape: F.shapes[shapeName], widthCm: (() => { const w = num(g('Figure width (cm)', '')); return isNaN(w) || w < 6 || w > 100 ? null : w; })(), dpi: Number(pick(g('Figure resolution (dpi)', '180'), F.dpis, '180')), legend: pick(g('Figure legend', 'in the plot'), F.legends, 'in the plot'), ticks: pick(g('Figure tick marks', 'outside'), F.ticks, 'outside'), minor: pick(g('Figure minor tick marks', 'No'), F.minor, 'No'), grid: pick(g('Figure grid lines', 'none'), F.grid, 'none'), native: pick(g('Figure native date distributions', 'show'), F.native, 'show'), orient: pick(g('Figure age-depth axes', 'depth on y, age on x'), F.orient, 'depth on y, age on x'), swap: pick(g('Figure age-depth axes', 'depth on y, age on x'), F.orient, 'depth on y, age on x') === 'age on y, depth on x', panels: pick(g('Figure date panels', 'none'), F.panels, 'none'), panelLayout: pick(g('Figure date panels layout', 'separate figure'), F.layout, 'separate figure'), ax: figAxis(S) };
}
function checkSettings(S, iss, anyCurve) {
  const H = 'Settings'; const E = (k, msg, fix) => iss.err(H, k, null, msg, fix);
  const req = (k) => { const v = S[k]; if (isBlank(v)) { E(k, `'${k}' is required but blank`, 'fill in a value (see the help beside the box)'); return null; } return String(v).trim(); };
  { const sv = S['Schema version']; if (!isBlank(sv) && String(sv).trim() !== SC.schema) E('Schema version', `schema version '${String(sv).trim()}' is not '${SC.schema}'`, 'use the matching template; do not edit this cell'); }
  let v = req('Core ID'); if (v && !/^[A-Za-z0-9_]+$/.test(v)) E('Core ID', `Core ID '${v}' contains characters other than letters, digits and underscore`, 'remove spaces and punctuation');
  if (v && String(v).length > 40) E('Core ID', `Core ID is ${String(v).length} characters long; the longest allowed is 40 (the Core ID is part of every folder and file name, and Windows refuses very long paths)`, 'shorten the Core ID (the full title can go in Core name)');
  v = req('Depth unit'); if (v && !['cm', 'mm'].includes(v)) E('Depth unit', `depth unit '${v}' is not cm or mm`, 'choose cm or mm');
  v = req('Depth position'); if (v && !['top', 'mid', 'bottom'].includes(v)) E('Depth position', `depth position '${v}' is not top, mid or bottom`, 'choose top, mid or bottom');
  v = req('Post-bomb curve'); if (v && !SC.lists.POSTBOMB.includes(v)) E('Post-bomb curve', `post-bomb curve '${v}' is not in the list`, 'choose from the list');
  if (anyCurve) { v = req('Default calibration curve'); if (v && !SC.lists.CURVES.includes(v)) E('Default calibration curve', `curve '${v}' is not in the list`, 'choose from the list'); }
  v = req('Default reservoir offset (yr)'); if (v && isNaN(num(v))) E('Default reservoir offset (yr)', `'${v}' is not a number`, 'enter a number of years (0 for none)');
  { const dro = num(S['Default reservoir offset (yr)']); if (!isNaN(dro) && Math.abs(dro) > 2500) iss.warn(H, null, `a default reservoir offset of ${dro} years is very large (marine offsets are about 400 and hard-water offsets rarely pass 2000); please check it.`); const drs = num(S['Default reservoir offset SD (yr)']); if (!isNaN(drs) && drs > 1000) iss.warn(H, null, `a default reservoir offset SD of ${drs} years is very large; please check it.`); }
  v = req('Default reservoir offset SD (yr)'); if (v && (isNaN(num(v)) || num(v) < 0)) E('Default reservoir offset SD (yr)', `'${v}' is not a number >= 0`, 'enter a number of years >= 0 (0 for none)');
  v = req('Confidence interval (probability)'); if (v && (isNaN(num(v)) || num(v) <= 0 || num(v) >= 1)) E('Confidence interval (probability)', `'${v}' is not a number between 0 and 1`, 'for example 0.95');
  v = req('14C age basis'); if (v && !SC.lists.AGE_BASIS.includes(v)) E('14C age basis', `'${v}' is not conventional or measured`, 'choose from the list');
  v = req('Date summary error model'); if (v && !['Normal', 'Student-t'].includes(v)) E('Date summary error model', `'${v}' is not Normal or Student-t`, 'choose Normal or Student-t');
  for (const k of ['Age model output depth minimum', 'Age model output depth maximum', 'Age model output depth step']) if (!isBlank(S[k]) && isNaN(num(S[k]))) E(k, `'${S[k]}' is not a number`, 'enter a number or leave blank');
  const FL = figLists();   // the Figure rows are optional (blank = default) but must be valid when filled
  for (const [k, list] of Object.entries(FL)) if (!isBlank(S[k]) && !list.includes(String(S[k]).trim())) E(k, `'${S[k]}' is not one of: ${list.map((x) => `'${x}'`).join(', ')}`, 'choose from the list or leave blank for the default');
  if (!isBlank(S['Figure width (cm)'])) {   // blank = standard size
    const w = num(S['Figure width (cm)']), raw = S['Figure width (cm)'];
    if (isNaN(w) || w <= 0) E('Figure width (cm)', `'${raw}' is not a width in cm greater than 0`, 'enter a width such as 8.4 or 17.5 (centimeters), or leave blank for the standard size');
    else if (w < 6) E('Figure width (cm)', `'${raw}' cm is too narrow for these figures`, 'use 6 cm or more, or leave blank for the standard size');
    else if (w > 100) E('Figure width (cm)', `'${raw}' cm is wider than 100 cm`, 'use 100 cm or less, or leave blank for the standard size');
  }
  for (const k of SC.fig.axkeys) {   // axis limits and tick intervals: numbers, or blank for automatic
    if (isBlank(S[k])) continue;
    if (isNaN(num(S[k]))) E(k, `'${S[k]}' is not a number`, 'enter a number or leave blank for an automatic axis');
    else if (/tick interval/.test(k) && num(S[k]) <= 0) E(k, `'${S[k]}' must be greater than 0`, 'enter a positive interval or leave blank for automatic ticks');
  }
  for (const ax of ['age', 'depth']) {
    const kmin = SC.fig.axkeys.find((k) => k.startsWith(`Figure ${ax} axis minimum`)), kmax = SC.fig.axkeys.find((k) => k.startsWith(`Figure ${ax} axis maximum`));
    if (!isBlank(S[kmin]) && !isBlank(S[kmax]) && !isNaN(num(S[kmin])) && !isNaN(num(S[kmax])) && num(S[kmin]) >= num(S[kmax])) E(kmax, `the ${ax} axis maximum (${num(S[kmax])}) must be greater than the minimum (${num(S[kmin])})`, 'check both values or leave them blank for automatic limits');
  }
  for (const k of ['Figure main color', 'Figure accent color']) if (!isBlank(S[k]) && !FIG_HEX.test(String(S[k]).trim())) E(k, `'${S[k]}' is not a color written as #RRGGBB`, 'for example #2171b5, or leave blank to use the preset color');
  for (const t of TOOLS) { const x = S[t.run]; if (isBlank(x) || !['Yes', 'No'].includes(String(x).trim())) E(t.run, `'${t.run}' must be Yes or No`, 'choose Yes or No'); }
}

function checkDates(rows, S, sheet, tool, iss) {
  const cols = colInfo(sheet); const ix = (n) => colIdx(sheet, n);
  const g = (r, n) => { const j = ix(n); return j < 0 ? '' : (r[j] === undefined || r[j] === null ? '' : r[j]); };
  const ent = rows.map((r, i) => ({ r, i })).filter(({ r }) => ['Lab ID', 'Depth', 'Age type', 'Age', 'Error', 'Include in model'].some((n) => !isBlank(g(r, n))));
  if (!ent.length) { return; }
  const pos = S['Depth position'] || 'mid'; const pb = S['Post-bomb curve'] || 'none';
  const AGE_TYPES = SC.lists.AGE_TYPES; const T14 = ['14C BP', 'F14C', 'pMC'];
  const seen = new Set(); const thickMissing = [];
  for (const { r, i } of ent) {
    const row = i + 2; const E = (name, msg, fix) => iss.err(sheet, name, row, msg, fix); const lab = String(g(r, 'Lab ID')).trim();
    if (!lab) E('Lab ID', 'Lab ID is blank', 'give every date a unique Lab ID');
    else { if (seen.has(lab)) E('Lab ID', `duplicate Lab ID '${lab}'`, 'Lab IDs must be unique'); if (/[,"]/.test(lab)) E('Lab ID', `Lab ID '${lab}' contains a comma or quotation mark`, 'remove them (they break the model input file)'); seen.add(lab); }
    if (!tool) {
      if (isBlank(g(r, 'Depth'))) E('Depth', 'Depth is blank', 'enter the depth');
      else { const d = num(g(r, 'Depth')); if (isNaN(d) || d < 0) E('Depth', `'${g(r, 'Depth')}' is not a number >= 0`, 'enter a depth of 0 or more'); }
      if (!isBlank(g(r, 'Thickness'))) { const t = num(g(r, 'Thickness')); if (isNaN(t) || t < 0) E('Thickness', `'${g(r, 'Thickness')}' is not a number >= 0`, 'enter a thickness or leave blank'); }
    }
    const th = num(g(r, 'Thickness')); if (!tool && pos !== 'mid' && (isNaN(th) || th <= 0)) thickMissing.push(row);
    const at = String(g(r, 'Age type')).trim(); const okTypes = tool ? T14 : AGE_TYPES;
    if (!at || !okTypes.includes(at)) E('Age type', `'${at}' is not an allowed age type` + (tool && at && AGE_TYPES.includes(at) ? ' for calibration (calendar ages are not calibrated)' : ''), 'choose one of: ' + okTypes.join(', ') + (tool ? ' (use the Convert tool for calendar scales)' : ''));
    const age = num(g(r, 'Age')); if (isBlank(g(r, 'Age')) || isNaN(age)) E('Age', `'${g(r, 'Age')}' is not a number`, 'enter the age value');
    const er = num(g(r, 'Error')); if (isBlank(g(r, 'Error')) || isNaN(er)) E('Error', 'Error is blank or not a number', 'enter the 1 standard deviation error'); else if (er <= 0) E('Error', 'Error must be greater than 0', 'enter the reported 1 standard deviation error');
    if (AGE_TYPES.includes(at) && !isNaN(age)) {
      if (at === 'B.C.E.' && age <= 0) E('Age', 'B.C.E. ages are entered as positive numbers', 'for example 700 for 700 B.C.E.');
      if (at === 'F14C' && age < 0) E('Age', 'F14C cannot be negative', 'check the value');
      if (at === 'pMC' && age < 0) E('Age', 'pMC cannot be negative', 'check the value');
      if (at === 'F14C' && age === 0) E('Age', 'F14C of 0 means no radiocarbon is left, so the sample has no calibratable age', 'enter the measured F14C above 0, or leave this date out (Include = No)');
      if (at === 'pMC' && age === 0) E('Age', 'pMC of 0 means no radiocarbon is left, so the sample has no calibratable age', 'enter the measured pMC above 0, or leave this date out (Include = No)');
      if (at === 'C.E.' && age === 0) E('Age', 'there is no year 0 (1 B.C.E. is followed by 1 C.E.)', 'enter the C.E. year as 1 or more, or the B.C.E. year with age type B.C.E.');
      { const fEq = (at === 'F14C' && age > 0) ? age : (at === 'pMC' && age > 0) ? age / 100 : NaN;
        if (!isNaN(fEq)) {
          const aEq = -8033 * Math.log(fEq), eEq = isNaN(er) ? NaN : 8033 * er / age;
          if (aEq > 50000) iss.warn(sheet, row, `${age} ${at} is equivalent to a 14C age of ${Math.round(aEq)} BP, beyond the practical limit of radiocarbon dating (about 50,000 BP); please check the value (${lab}).`);
          if (eEq > 1000) iss.warn(sheet, row, `the error of ${er} ${at} is equivalent to ${Math.round(eEq)} 14C years, which is unusually large; please check it (${lab}).`);
        }
        if (['14C BP', 'cal BP', 'b2k'].includes(at) && !isNaN(er) && age >= 0 && er > age && er > 100) iss.warn(sheet, row, `the error (${er}) is larger than the age (${age}); are the Age and Error columns swapped? (${lab})`);
        const rawAge = String(g(r, 'Age')).trim();
        if (at !== 'C.E.' && /^[0-9]{1,3}\.[0-9]{3}$/.test(rawAge) && age < 1000) iss.warn(sheet, row, `the age was typed as '${rawAge}' and is read as ${age}, not ${age * 1000}; if the dot is a thousands separator, type ${age * 1000} without it (${lab}).`);
        const nowY = new Date().getFullYear();
        if (['cal BP', 'b2k'].includes(at) && (at === 'cal BP' ? age : age - 50) < 1950 - nowY) iss.warn(sheet, row, `${age} ${at} is a date in the future (after ${nowY} C.E.); please check the value (${lab}).`); }
      if (at === 'F14C' && age > 3) iss.warn(sheet, row, `F14C above 3 is unusual; please check (${lab}).`);
      if (at === 'pMC' && age > 300) iss.warn(sheet, row, `pMC above 300 is unusual; please check (${lab}).`);
      if (at === '14C BP' && age > 50000) iss.warn(sheet, row, `a 14C age of ${age} BP is beyond the practical limit of radiocarbon dating (about 50,000 BP); please check the value (${lab}).`);
      if (at === 'C.E.' && age > new Date().getFullYear()) iss.warn(sheet, row, `the C.E. year ${age} is in the future; please check the value (${lab}).`);
      if (at === '14C BP' && age < 0 && pb === 'none') E('Age', "negative 14C age (post-bomb) but Post-bomb curve is 'none'", 'choose a post-bomb curve in Settings');
      if ((at === 'F14C' && age > 1 || at === 'pMC' && age > 100) && pb === 'none') E('Age', `${at} above modern (post-bomb) but Post-bomb curve is 'none'`, 'choose a post-bomb curve in Settings');
    }
    if (!isNaN(er) && er > 1000) iss.warn(sheet, row, `an error of ${er} is unusually large (laboratory 1 sd errors are mostly 15 to 500 years); please check that it is the 1 standard deviation error in years (${lab}).`);
    { const ro = num(g(r, 'Reservoir offset (yr)')), rs = num(g(r, 'Reservoir offset SD (yr)'));
      if (!isNaN(ro) && Math.abs(ro) > 2500) iss.warn(sheet, row, `a reservoir offset of ${ro} years is very large (marine offsets are about 400 and hard-water offsets rarely pass 2000); please check it (${lab}).`);
      if (!isNaN(rs) && rs > 1000) iss.warn(sheet, row, `a reservoir offset SD of ${rs} years is very large; please check it (${lab}).`); }
    const d13 = g(r, 'd13C (per mil)'); const d13n = num(d13);
    if (!isBlank(d13)) { if (isNaN(d13n)) E('d13C (per mil)', `'${d13}' is not a number`, 'enter the value in per mil (for example -27.3) or leave blank'); else if (d13n < -60 || d13n > 10) iss.warn(sheet, row, `d13C of ${d13n} per mil is outside the usual range (-60 to +10); please check the sign and units (${lab}).`); }
    const bs = String(g(r, 'Age basis')).trim(); const bsDef = S['14C age basis'];
    if (!isBlank(bs) && !SC.lists.AGE_BASIS.includes(bs)) E('Age basis', `'${bs}' is not conventional or measured`, 'choose from the list or leave blank for the Settings value');
    else {
      const eff = isBlank(bs) ? bsDef : bs;
      if (!isBlank(bs) && bs === 'measured' && at && at !== '14C BP') E('Age basis', `'measured' only applies to 14C BP rows, but the age type is ${at}`, 'leave Age basis blank');
      if (eff === 'measured' && at === '14C BP' && isNaN(d13n)) E('d13C (per mil)', 'the age basis is measured, so the d13C correction needs this value', 'enter the IRMS d13C in per mil, or set Age basis to conventional if the age is already corrected');
    }
    if (!tool && ['cal BP', 'b2k', 'C.E.', 'B.C.E.'].includes(at)) {   // values typed on a calendar-age row are not used
      const ign = [['Reservoir offset (yr)'], ['Reservoir offset SD (yr)'], ['d13C (per mil)']].map((x) => x[0]).filter((n) => !isBlank(g(r, n)));
      if (!isBlank(bs) && bs !== 'measured') ign.push('Age basis');
      if (ign.length) iss.warn(sheet, row, `the age type is ${at}, a calendar scale, so the value(s) in ${ign.join(', ')} are ignored (they apply only to 14C BP, F14C and pMC rows) (${lab}).`);
    }
    const cv = String(g(r, 'Calibration curve')).trim();
    if (cv) { if (at && !T14.includes(at)) E('Calibration curve', `a curve is given but age type '${at}' is a calendar scale`, 'leave the curve blank for cal BP, b2k, C.E. and B.C.E. rows'); else if (!SC.lists.CURVES.includes(cv)) E('Calibration curve', `'${cv}' is not in the curve list`, 'choose from the list or leave blank for the default'); }
    if (!isBlank(g(r, 'Reservoir offset (yr)')) && isNaN(num(g(r, 'Reservoir offset (yr)')))) E('Reservoir offset (yr)', 'not a number', 'enter years or leave blank');
    if (!isBlank(g(r, 'Reservoir offset SD (yr)')) && (isNaN(num(g(r, 'Reservoir offset SD (yr)'))) || num(g(r, 'Reservoir offset SD (yr)')) < 0)) E('Reservoir offset SD (yr)', 'not a number >= 0', 'enter years or leave blank');
    if (!tool) {
      const inc = String(g(r, 'Include in model')).trim();
      if (!['Yes', 'No'].includes(inc)) E('Include in model', `'${inc}' is not Yes or No`, 'every row needs Yes or No');
      else if (inc === 'No' && isBlank(g(r, 'Reason if excluded'))) E('Reason if excluded', 'a reason is required when Include in model is No', 'for example: reworked, contaminated');
    }
    const mt = String(g(r, 'Material')).trim(); if (mt && !SC.lists.MATERIALS.includes(mt)) E('Material', `'${mt}' is not in the pick-list`, 'choose from the list, or choose other and describe it in Material detail');
  }
  if (!tool) {   // a calendar-age date at the core surface that is older than dates below it (typically a mistyped core-top year)
    const fD = String(S['Depth unit'] || '').trim() === 'mm' ? 0.1 : 1;
    const A = ent.map(({ r, i }) => {
      const at = String(g(r, 'Age type')).trim(), a = num(g(r, 'Age')), e = num(g(r, 'Error')); let ab = NaN, eb = e;
      if (at === '14C BP') ab = a; else if (at === 'F14C' && a > 0) { ab = -8033 * Math.log(a); eb = 8033 * e / a; } else if (at === 'pMC' && a > 0) { ab = -8033 * Math.log(a / 100); eb = 8033 * e / a; }
      else if (at === 'cal BP') ab = a; else if (at === 'C.E.') ab = 1950 - a; else if (at === 'B.C.E.') ab = 1949 + a; else if (at === 'b2k') ab = a - 50;
      return { row: i + 2, lab: String(g(r, 'Lab ID')).trim(), cal: ['cal BP', 'b2k', 'C.E.', 'B.C.E.'].includes(at), inc: String(g(r, 'Include in model')).trim() === 'Yes', d: num(g(r, 'Depth')) * fD, a: ab, e: isNaN(eb) ? 0 : eb };
    }).filter((x) => x.inc && !isNaN(x.a) && !isNaN(x.d));
    for (const t of A.filter((x) => x.cal && x.d <= 1)) {
      const older = A.filter((x) => x.d > t.d + 1 && x.a < t.a - 3 * Math.max(x.e, 1) - 3 * Math.max(t.e, 1));
      if (older.length) iss.warn(sheet, t.row, `the date at the core surface (${Math.round(t.a)} cal BP) is older than a date below it (${older.map((x) => x.lab).join(', ')}); please check the core-top year and its age type (${t.lab}).`);
    }
  }
  if (!tool) {
    const fU = String(S['Depth unit'] || '').trim() === 'mm' ? 0.1 : 1, uT = fU === 0.1 ? 'mm' : 'cm';
    const th = ent.filter(({ r }) => num(g(r, 'Thickness')) * fU > 50); if (th.length) iss.warn(sheet, null, `row(s) ${th.map((x) => x.i + 2).join(', ')}: a thickness over 50 cm (${th.map((x) => num(g(x.r, 'Thickness'))).join(', ')} ${uT}) is unusual for one dated sample; please check the value and the Depth unit.`);
    const dp = Math.max(...ent.map(({ r }) => num(g(r, 'Depth')) * fU).filter((x) => !isNaN(x)), -Infinity); if (isFinite(dp) && dp > 3000) iss.warn(sheet, null, `the deepest date is at ${dp} cm (${dp / 100} m), deeper than almost any sediment core; if the depths are in mm, set Depth unit to mm in Settings.`);
  }
  if (!tool && pos === 'bottom') { const fN = String(S['Depth unit'] || '').trim() === 'mm' ? 0.1 : 1;   // Depth position bottom with a thickness above the depth: the middle of the sample would be above the core surface
    for (const { r, i } of ent) { const d = num(g(r, 'Depth')), t = num(g(r, 'Thickness')); if (!isNaN(d) && !isNaN(t) && t > 0 && d - t / 2 < 0) iss.err(sheet, 'Depth', i + 2, `depth ${d} ${fN === 0.1 ? 'mm' : 'cm'} (bottom) with a thickness of ${t} gives a negative sample midpoint`, 'check Depth, Thickness and Depth position'); } }
  if (thickMissing.length) iss.err(sheet, 'Thickness', null, `thickness is required because Depth position is '${pos}' (needed to find the middle of the sample); missing or not above 0 in row(s) ${thickMissing.join(', ')}`, 'enter the sample thickness (the depth range it covers), or change Depth position to mid in Settings');
}

// one Model_options row against the option table (SC.options): parameter belongs to the model, unit and value are allowed
function checkOptionRow(r, row, iss) {
  const H = 'Model_options'; const m = (SC.options || []).find((x) => x.model === String(r[0] || '').trim()); if (!m) return;
  const pn = String(r[1] || '').trim(); if (!pn) return; const p = m.params.find((x) => x.name === pn);
  if (!p) { iss.err(H, 'Parameter', row, `'${pn}' is not an option of ${m.model}`, 'choose one of: ' + m.params.map((x) => x.name).join(', ')); return; }
  const u = String(r[3] ?? '').trim(); if (!p.units.includes(u)) iss.err(H, 'Unit', row, `unit '${u || '(blank)'}' is not allowed for ${pn}`, p.units.includes('') ? 'leave it blank or use ' + p.units.filter((x) => x).join(' / ') : 'choose ' + p.units.join(' or '));
  const v = String(r[2] ?? '').trim(); if (!v) return;
  if (p.choices.length) { if (!p.choices.some((c) => c.toLowerCase() === v.toLowerCase()) && !(pn === 'type' && /^[1-5]$/.test(v))) iss.err(H, 'Value', row, `'${v}' is not an allowed value for ${pn}`, 'choose one of: ' + p.choices.join(', ')); }
  else if (isNaN(num(v)) && !(/or none/.test(p.hint) && v.toLowerCase() === 'none')) iss.err(H, 'Value', row, `'${v}' is not a number`, p.hint ? 'enter a ' + p.hint : 'enter a number');
  else if (!isNaN(num(v))) {   // range rules, read from the hint of the option (the same limits R applies)
    const x = num(v), rl = hintRule(p.hint); const bad = (msg, fix) => iss.err(H, 'Value', row, `${pn}: ${msg}`, fix);
    if (rl.int && x !== Math.round(x)) bad('must be a whole number', 'enter a whole number');
    else if (rl.gt !== undefined && rl.lt !== undefined && !(x > rl.gt && x < rl.lt)) bad(`must be between ${rl.gt} and ${rl.lt}`, 'for example ' + (pn === 'mem.mean' ? '0.5' : '0.05'));
    else if (rl.gt !== undefined && !(x > rl.gt)) bad(`must be greater than ${rl.gt}`, 'enter a positive number');
    else if (rl.ge !== undefined && x < rl.ge) bad(rl.ge === 0 ? 'must be 0 or more' : `must be at least ${rl.ge}`, rl.int ? `enter a whole number of ${rl.ge} or more` : `enter ${rl.ge} or more`);
  }
}
function hintRule(hint) {
  const h = String(hint || ''), r = {};
  if (/^(positive number|above 0)/.test(h)) r.gt = 0; else if (/^between 0 and 1/.test(h)) { r.gt = 0; r.lt = 1; } else if (/^0 or more/.test(h)) r.ge = 0;
  const m = /whole number(?:, (\d+) or more)?/.exec(h); if (m) { r.int = true; if (m[1]) r.ge = +m[1]; }
  return r;
}
function checkGeneric(sheet, rows, S, iss) {
  const cols = colInfo(sheet); const ent = entryRows(sheet, rows); const idCol = ['Lab ID', 'Site ID', 'Row ID'].find((n) => colIdx(sheet, n) >= 0); const seen = new Set(); const seenOpt = new Map();
  const lists = SC.sheets[sheet].lists || {};
  for (const { r, i } of ent) {
    const row = i + 2;
    cols.forEach((c, j) => {
      if (isCalc(c)) return; const v = r[j]; const E = (msg, fix) => iss.err(sheet, c.name, row, msg, fix);
      if (sheet === 'Tool_Time_span' && c.name === 'Order') return;
      if (c.req && isBlank(v)) { E(`${c.name} is blank`, 'this column is required (yellow header)'); return; }
      if (isBlank(v)) return;
      if (lists[c.name] && !lists[c.name].includes(String(v).trim())) E(`'${v}' is not an allowed value`, 'choose one of: ' + lists[c.name].join(', '));
      else if (isNumericCol(sheet, c) && isNaN(num(v))) E(`'${v}' is not a number`, 'enter a number');
    });
    if (sheet === 'Tool_Time_span') { const gi = colIdx(sheet, 'Group'), oi = colIdx(sheet, 'Order'); const g = String(r[gi] || '').trim(); const mates = ent.filter((e) => String(e.r[gi] || '').trim() === g); const first = mates[0] && mates[0].i === i; const ov = String(r[oi] || '').trim(); const OK = SC.sheets[sheet].lists.Order || []; if (first && (!ov || !OK.includes(ov))) iss.err(sheet, 'Order', row, `the first row of group '${g}' needs the Order choice` + (ov ? ` ('${ov}' is not allowed)` : ' (blank)'), 'choose one of: ' + OK.join(', ')); if (!first && ov && ov !== String(mates[0].r[oi] || '').trim()) iss.err(sheet, 'Order', row, `the second row of group '${g}' has a different Order from the first row`, 'leave it blank or copy the first row'); }
    if (idCol) { const j = colIdx(sheet, idCol); const gi = colIdx(sheet, 'Group'); const id = (gi >= 0 ? String(r[gi] || '').trim() + '|' : '') + String(r[j] || '').trim(); if (String(r[j] || '').trim() && seen.has(id)) iss.err(sheet, idCol, row, `duplicate ${idCol} '${r[j]}'`, `${idCol}s must be unique`); seen.add(id); }
    if (sheet === 'Tool_Contaminate') { const pc = num(r[colIdx(sheet, 'Contamination (%)')]); if (!isNaN(pc) && pc > 0 && pc < 0.1) iss.warn(sheet, row, `a contamination of ${pc} % is very small; the column is a PERCENT of the carbon (5 means 5%), so if you typed a fraction such as 0.05 for 5%, multiply it by 100.`); }
    if (sheet === 'Model_options') {
      checkOptionRow(r, row, iss);
      const key = String(r[0] || '').trim() + ' / ' + String(r[1] || '').trim(); if (String(r[0] || '').trim() && String(r[1] || '').trim()) { const prev = seenOpt.get(key); if (prev) iss.err(sheet, 'Parameter', row, `${key} is listed twice (rows ${prev} and ${row})`, 'keep one row so it is clear which value is meant'); else seenOpt.set(key, row); }
    }
    const ie = colIdx(sheet, 'Error'); if (ie >= 0 && !isBlank(r[ie]) && num(r[ie]) <= 0) iss.err(sheet, 'Error', row, 'Error must be greater than 0', 'enter the 1 standard deviation error');
  }
}

function optionValue(rows, model, param) { const r = rows.find((x) => String(x[0]).trim() === model && String(x[1]).trim() === param); return r ? String(r[2] ?? '').trim() : null; }
function checkOptions(state, tools, iss) {
  const rows = state.sheets['Model_options']; const H = 'Model_options';
  const need = (model, param, fix) => { const v = optionValue(rows, model, param); if (v === '') return null; /* row exists, blank Value is flagged by the sheet check */ if (v === null) { iss.err(H, 'Parameter', null, `there is no row with Model = ${model} and Parameter = ${param}`, fix || 'add it (nothing is assumed for this tool)'); return null; } return v; };
  for (const t of tools) {
    if (t === 'clam') {
      const ty = need('clam', 'type', 'choose the curve type in the wizard (step 1, under the clam tick) or on the clam page of the All sheets view, or add the row: 1 interpolation, 2 polynomial, 3 cubic spline, 4 smooth spline, 5 loess');
      const tn = ty ? clamTypeNum(ty) : null; const sm = optionValue(rows, 'clam', 'smooth');
      const di = colIdx('Dates', 'Include in model'); const nInc = entryRows('Dates', state.sheets['Dates'] || []).filter(({ r }) => di < 0 || String(r[di] ?? '').trim().toLowerCase() !== 'no').length;
      if (tn && sm !== null && sm !== '') {
        const v = num(sm); const nm = CLAM_CURVES[tn - 1].name;
        if (!CLAM_SMOOTH[tn]) iss.err(H, 'Parameter', null, `smooth is not used by model type ${tn} (${nm})`, 'delete the smooth row');
        else if (isNaN(v)) iss.err(H, 'Value', null, `clam smooth '${sm}' is not a number`, CLAM_SMOOTH[tn].help);
        else if (tn === 2 && (v !== Math.round(v) || v < 1)) iss.err(H, 'Value', null, 'the polynomial degree must be a whole number of 1 or more', 'for example 2 for a quadratic');
        else if (tn === 2 && nInc >= 3 && v > nInc - 2) iss.err(H, 'Value', null, `degree ${v} is too high for ${nInc} dates`, `use a degree of at most ${Math.max(1, nInc - 2)}, or add dates`);
        else if (tn === 4 && (v <= 0 || v > 1.5)) iss.err(H, 'Value', null, 'spar must be greater than 0 and at most 1.5', 'clam\'s own default is 0.3; larger = smoother');
        else if (tn === 5 && (v <= 0 || v > 1)) iss.err(H, 'Value', null, 'the loess span must be greater than 0 and at most 1', 'clam\'s own default is 0.75; larger = smoother');
      }
      if (tn === 4 && nInc > 0 && nInc < 4) iss.err('Dates', 'Include in model', null, 'a smoothing spline (clam type 4) needs at least 4 dates with Include in model = Yes', 'add dates or choose another curve type');
    }
    if (t === 'tool Contaminate' || t === 'tool Muck') { const m = MODEL_OF[t]; const mc = need(m, 'monte_carlo', 'add it: Yes or No'); if (mc && !['Yes', 'No'].includes(mc)) iss.err(H, 'Value', null, `${m} monte_carlo must be Yes or No`, 'choose Yes or No'); if (mc === 'Yes') { const it = need(m, 'iterations', 'a whole number, 100 or more'); if (it && (isNaN(num(it)) || num(it) < 100 || num(it) !== Math.round(num(it)))) iss.err(H, 'Value', null, `${m} iterations must be a whole number of 100 or more`, 'for example 10000'); need(m, 'seed', 'a whole number, or none'); } }
    if (t === 'tool Push normal') { const d = need('Push normal', 'draws', 'a whole number, 1000 or more'); if (d && (isNaN(num(d)) || num(d) < 1000)) iss.err(H, 'Value', null, 'Push normal draws must be a whole number of 1000 or more', 'for example 100000'); need('Push normal', 'seed', 'a whole number, or none'); }
    if (t === 'tool Sim date') need('Sim date', 'seed', 'a whole number, or none');
  }
}
const PRIMARY = { 'clam': 'Dates', 'Bacon': 'Dates', 'rplum': 'Pb210', 'coffee (strat)': 'Strat', 'coffee (rings)': 'Rings' };
function runsOn(S) { return TOOLS.filter((t) => String(S[t.run] || '').trim() === 'Yes'); }
// model-level checks that R makes and the per-sheet checks above cannot: output depth range, hiatus/boundary range, number of included dates, Ra-226 case, swapped axes + beside panels
function checkModels(state, on, S, iss) {
  const keys = new Set(on.map((t) => t.key)); const dm = ['Bacon', 'clam', 'rplum'].filter((k) => keys.has(k));
  const dRows = entryRows('Dates', state.sheets['Dates'] || []); const di = (n) => colIdx('Dates', n);
  const inc = dRows.filter(({ r }) => String(r[di('Include in model')] ?? '').trim() === 'Yes');
  const incDepth = inc.map(({ r }) => num(r[di('Depth')])).filter((x) => !isNaN(x));
  if (dm.length) {
    const dmin = num(S['Age model output depth minimum']), dmax = num(S['Age model output depth maximum']), dby = num(S['Age model output depth step']);
    if (!isNaN(dby) && dby <= 0) iss.err('Settings', 'Age model output depth step', null, 'Age model output depth step must be greater than 0', 'enter a positive step or leave blank');
    if (!isNaN(dmin) && !isNaN(dmax) && dmin >= dmax) iss.err('Settings', 'Age model output depth maximum', null, `Age model output depth minimum (${dmin}) must be smaller than Age model output depth maximum (${dmax})`, 'check both values or leave them blank for the defaults');
    if ((keys.has('Bacon') || keys.has('clam')) && !isNaN(dmin) && isNaN(dmax) && incDepth.length && dmin >= Math.max(...incDepth)) iss.err('Settings', 'Age model output depth minimum', null, `Age model output depth minimum (${dmin}) must be smaller than Age model output depth maximum, which is blank and so defaults to the deepest included date (${Math.max(...incDepth)})`, 'lower the minimum, or type the Age model output depth maximum (for example the core bottom depth)');
    if ((keys.has('Bacon') || keys.has('clam')) && dRows.length && inc.length < 2) iss.err('Dates', 'Include in model', null, `${keys.has('Bacon') ? 'Bacon' : 'clam'} needs at least two dates with Include in model = Yes (this sheet has ${inc.length})`, 'set Include in model to Yes for at least two dates');
    // hiatus / boundary depth must lie inside the output depth range (Bacon and clam; the default range is the shallowest to the deepest included date)
    if ((keys.has('Bacon') || keys.has('clam')) && incDepth.length >= 2) {
      const lo = isNaN(dmin) ? Math.min(...incDepth) : dmin, hi = isNaN(dmax) ? Math.max(...incDepth) : dmax;
      const sr = entryRows('Structure', state.sheets['Structure'] || []); const ti = colIdx('Structure', 'Type'), de = colIdx('Structure', 'Depth');
      for (const { r, i } of sr) { const ty = String(r[ti] ?? '').trim(); const d = num(r[de]); if ((ty === 'Hiatus' || ty === 'Boundary') && !isNaN(d) && (d <= lo || d >= hi)) iss.err('Structure', 'Depth', i + 2, `a ${ty} at ${d} lies outside the output depth range (${lo} to ${hi})`, 'adjust the depth or the output depth range in Settings'); }
    }
  }
  if (keys.has('rplum')) {
    const pr = entryRows('Pb210', state.sheets['Pb210'] || []); const ai = colIdx('Pb210', 'Ra-226 activity'), si = colIdx('Pb210', 'Ra-226 SD');
    const has = pr.map(({ r }) => !isBlank(r[ai]) && !isBlank(r[si])); const anyRa = pr.some(({ r }) => !isBlank(r[ai]) || !isBlank(r[si])); const allRa = has.length > 0 && has.every(Boolean);
    if (anyRa && !allRa) iss.err('Pb210', 'Ra-226 activity', null, `Ra-226 is filled for only some rows (blank in row(s) ${pr.filter((_, k) => !has[k]).map(({ i }) => i + 2).join(', ')})`, 'fill Ra-226 activity and SD for every row, or clear both columns');
    // a known supported Pb-210 given once in Settings (value + SD): used as the Ra-226 of every slice
    const SK = 'Supported Pb-210 (Bq/kg)', SKSD = 'Supported Pb-210 SD (Bq/kg)'; const setGiven = !isBlank(S[SK]) || !isBlank(S[SKSD]); let setOk = false;
    if (setGiven) {
      setOk = true;
      if (isBlank(S[SK])) { iss.err('Settings', SK, null, 'the supported Pb-210 SD is filled but the supported Pb-210 value is blank', 'enter the value (Bq/kg) or clear the SD'); setOk = false; }
      else if (!(num(S[SK]) > 0)) { iss.err('Settings', SK, null, `'${S[SK]}' is not a number greater than 0`, 'enter the supported Pb-210 in Bq/kg'); setOk = false; }
      if (isBlank(S[SKSD])) { iss.err('Settings', SKSD, null, 'the supported Pb-210 is given but its SD is blank', 'enter the 1 standard deviation in Bq/kg'); setOk = false; }
      else if (!(num(S[SKSD]) > 0)) { iss.err('Settings', SKSD, null, `'${S[SKSD]}' is not a number greater than 0`, 'enter the 1 standard deviation in Bq/kg'); setOk = false; }
      if (anyRa) { iss.err('Settings', SK, null, 'a supported Pb-210 is given here and the Pb210 sheet also has Ra-226 values', "use one place only: clear the two 'Supported Pb-210' rows or clear the Ra-226 columns of the Pb210 sheet"); setOk = false; }
    }
    const haveSup = allRa || setOk;
    const rc = num(S['Ra-226 case']);
    if (!isNaN(rc) && pr.length) {
      if (rc === 0 && haveSup) iss.err('Settings', 'Ra-226 case', null, setOk ? 'Ra-226 case is 0 but a supported Pb-210 is given in Settings' : 'Ra-226 case is 0 but the Pb210 sheet has Ra-226 data', setOk ? "use 2, or clear the two 'Supported Pb-210' rows to take the supported Pb-210 from the deepest points" : 'use 2 (a Ra-226 value on every row; case 1 is refused with that data) or clear the Ra-226 columns');
      if (rc === 1 && haveSup) iss.err('Settings', 'Ra-226 case', null, setOk ? 'Ra-226 case 1 cannot be used with a supported Pb-210 given in Settings in this version' : 'Ra-226 case 1 cannot be used with Ra-226 values on every row in this version', 'use 2, or clear the Ra-226 values (and the Supported Pb-210 rows) and give tail points instead');
      if (rc > 0 && !haveSup && !anyRa && !setGiven) iss.err('Settings', 'Ra-226 case', null, `Ra-226 case is ${rc} but there is no supported Pb-210 value and the Pb210 sheet has no (complete) Ra-226 data`, 'use 0, or fill the Ra-226 columns for every row, or give the supported Pb-210 and its SD in Settings');
      if (rc > 0 && !haveSup && anyRa && !setGiven) iss.err('Settings', 'Ra-226 case', null, `Ra-226 case is ${rc} but the Pb210 sheet has no (complete) Ra-226 data`, 'use 0, or fill the Ra-226 columns for every row, or give the supported Pb-210 and its SD in Settings');
    }
  }
  // swapped axes: the beside layout needs depth vertical (R skips it); say so before the run
  const panels = String(S['Figure date panels'] ?? 'none').trim(), lay = String(S['Figure date panels layout'] ?? '').trim(), ori = String(S['Figure age-depth axes'] ?? '').trim();
  if (dm.length && ori === 'age on y, depth on x' && panels && panels !== 'none' && /beside/.test(lay)) iss.warn('Settings', null, "Figure date panels layout 'beside the age-depth plot' needs depth on the vertical axis, so R will skip it because 'Figure age-depth axes' puts age on y. Use 'separate figure' or the default axes.");
}
// deploy65: checks that R makes on the Structure sheet, the Pb210 sheet and its Settings, the calibration curves and reserved Core IDs,
// copied here so the Check step finds them before the run (R repeats them strictly).
function checkMirror(state, on, S, iss) {
  const keys = new Set(on.map((t) => t.key)); const dm = ['Bacon', 'clam', 'rplum'].filter((k) => keys.has(k));
  const f = String(S['Depth unit'] || '').trim() === 'mm' ? 0.1 : 1; const fmt = (x) => String(Math.round(x * 1e6) / 1e6);
  // ---- Structure (read by Bacon, clam and rplum)
  if (dm.length) {
    const H = 'Structure'; const sr = entryRows('Structure', state.sheets['Structure'] || []); const ti = colIdx(H, 'Type'), de = colIdx(H, 'Depth'), bi = colIdx(H, 'Depth bottom');
    const types = []; const items = [];
    for (const { r, i } of sr) {
      const row = i + 2, ty = String(r[ti] ?? '').trim(), d = num(r[de]), b = bi >= 0 ? num(r[bi]) : NaN;
      if (!['Hiatus', 'Boundary', 'Slump'].includes(ty)) { iss.err(H, 'Type', row, `'${ty || '(blank)'}' is not Hiatus, Boundary or Slump`, 'choose from the drop-down (type it exactly, with a capital first letter)'); continue; }
      if (isNaN(d) || d < 0) { iss.err(H, 'Depth', row, 'not a number >= 0', 'enter a depth'); continue; }
      if (ty === 'Slump' && (isNaN(b) || b <= d)) { iss.err(H, 'Depth bottom', row, 'a Slump needs a bottom depth greater than its top', 'fill Depth bottom'); continue; }
      types.push(ty); items.push({ ty, d, b, row });
    }
    { const sk = (x) => x.ty + '|' + fmt(x.d * f) + '|' + (x.ty === 'Slump' ? fmt(x.b * f) : ''); const seenS = {};
      for (const x of items) (seenS[sk(x)] = seenS[sk(x)] || []).push(x);
      for (const g of Object.values(seenS)) if (g.length > 1) iss.err(H, 'Depth', g[1].row, `the ${g[0].ty} at ${fmt(g[0].d)}${g[0].ty === 'Slump' ? ' to ' + fmt(g[0].b) : ''} is listed twice (rows ${g.map((x) => x.row).join(' and ')})`, 'keep one of the rows');
      const sls = items.filter((x) => x.ty === 'Slump').sort((a, b2) => a.d - b2.d);
      for (let k = 0; k < sls.length - 1; k++) if (sls[k + 1].d < sls[k].b - 1e-9 && !(sls[k + 1].d === sls[k].d && sls[k + 1].b === sls[k].b)) iss.err(H, null, null, `the Slump from ${fmt(sls[k].d)} to ${fmt(sls[k].b)} overlaps the Slump from ${fmt(sls[k + 1].d)} to ${fmt(sls[k + 1].b)}`, 'merge them into one Slump row');
      for (const h of items.filter((x) => x.ty !== 'Slump')) for (const m of sls) if (h.d >= m.d - 1e-9 && h.d <= m.b + 1e-9) iss.warn(H, h.row, `the ${h.ty} at ${fmt(h.d)} lies inside the Slump from ${fmt(m.d)} to ${fmt(m.b)}; the slump is taken out of the model, so the ${h.ty.toLowerCase()} position is unclear. Move it to the slump's top or bottom.`); }
    if (keys.has('clam') && types.includes('Boundary')) iss.err(H, 'Type', null, 'Boundary rows are used by Bacon only; clam has no boundaries', 'delete them for a clam run (use Hiatus for a gap in deposition)');
    if (keys.has('rplum') && types.includes('Slump')) iss.err(H, 'Type', null, 'Slump rows are not supported for rplum in this version', 'remove them');
    if (keys.has('rplum') && types.includes('Hiatus') && types.includes('Boundary')) iss.err(H, 'Type', null, 'rplum cannot use Hiatus and Boundary rows together in this version', 'keep one kind');
  }
  // ---- calibration curves of the radiocarbon dates
  if (dm.length) {
    const di = (n) => colIdx('Dates', n); const rows = entryRows('Dates', state.sheets['Dates'] || []); const def = String(S['Default calibration curve'] || '').trim();
    const is14 = (r) => ['14C BP', 'F14C', 'pMC'].includes(String(r[di('Age type')] ?? '').trim());
    const cu = (r) => { const c = String(r[di('Calibration curve')] ?? '').trim(); return c || def; };
    if (keys.has('clam')) { const r14 = rows.filter(({ r }) => is14(r)); const set = [...new Set(r14.map(({ r }) => cu(r)).filter(Boolean))]; if (set.length > 1) iss.err('Dates', 'Calibration curve', null, `clam can use only one calibration curve per run, but this workbook uses ${set.join(' and ')}`, 'give every 14C date the same curve (Settings default and blank curve cells), or run Bacon, which accepts mixed curves'); }
    if (keys.has('rplum')) { const ok = ['IntCal20', 'Marine20', 'SHCal20']; const inc = rows.filter(({ r }) => String(r[di('Include in model')] ?? '').trim() === 'Yes' && is14(r)); const other = [...new Set(inc.map(({ r }) => cu(r)).filter((c) => c && !ok.includes(c)))]; if (other.length) iss.err('Dates', 'Calibration curve', null, `rplum can use only IntCal20, Marine20 and SHCal20 in this version, but the Dates sheet uses ${other.join(', ')}`, 'change those curve cells'); }
  }
  // ---- reserved Core IDs
  const cid = String(S['Core ID'] || '').trim();
  if (keys.has('rplum') && (cid === 'HP1C' || cid === 'LL14')) iss.err('Settings', 'Core ID', null, "Core ID 'HP1C' and 'LL14' are the names of rplum's own example cores (rplum would swap in its example files)", 'choose another Core ID');
  if ((keys.has('coffee (strat)') || keys.has('coffee (rings)')) && (cid === 'mystrat' || /_example$/.test(cid))) iss.err('Settings', 'Core ID', null, "Core ID matches the name of one of coffee's own example sites (coffee would copy its example file over yours)", 'choose another Core ID');
  // ---- Pb210 sheet and its Settings (rplum)
  if (keys.has('rplum')) {
    const H = 'Pb210'; const pr = entryRows(H, state.sheets[H] || []); const ix = (n) => colIdx(H, n); const SH = 'Settings';
    const col = { depth: 'Depth', th: 'Thickness', dens: 'Dry bulk density (g/cm3)', pb: 'Pb-210 activity', sd: 'Pb-210 SD' };
    let rowErr = false; const geo = [];
    for (const { r, i } of pr) {
      const row = i + 2; const v = {}; for (const k of Object.keys(col)) v[k] = num(r[ix(col[k])]);
      const E = (name, msg, fix) => { iss.err(H, name, row, msg, fix); rowErr = true; };
      if (!isNaN(v.depth) && v.depth < 0) E(col.depth, 'depth must be 0 or more', 'enter a depth of 0 or more');
      if (!isNaN(v.th) && v.th <= 0) E(col.th, 'thickness must be greater than 0', 'enter the slice thickness (needed to find the slice bottom, which rplum requires)');
      if (!isNaN(v.dens) && v.dens <= 0) E(col.dens, 'density must be greater than 0', 'enter the dry bulk density in g/cm3');
      if (!isNaN(v.pb) && v.pb <= 0) E(col.pb, 'activity must be greater than 0', 'enter total Pb-210 in Bq/kg');
      if (!isNaN(v.sd) && v.sd <= 0) E(col.sd, 'SD must be greater than 0', 'enter the 1 standard deviation');
      const ra = num(r[ix('Ra-226 activity')]); if (!isNaN(ra) && ra < 0) E('Ra-226 activity', 'Ra-226 activity cannot be negative', 'check the value');
      const rs = r[ix('Ra-226 SD')]; if (!isBlank(rs) && !(num(rs) > 0)) E('Ra-226 SD', 'not a number greater than 0', 'enter the 1 standard deviation or leave blank');
      if (Object.values(v).every((x) => !isNaN(x))) geo.push({ row, depth: v.depth, th: v.th });
    }
    const dn = pr.filter(({ r }) => num(r[ix(col.dens)]) > 5); if (dn.length) iss.warn(H, null, `dry bulk density above 5 g/cm3 in row(s) ${dn.map((x) => x.i + 2).join(', ')} (${dn.map((x) => num(x.r[ix(col.dens)])).join(', ')}) is impossible for sediment (usual values are 0.1 to 2); if the values are in kg/m3, divide them by 1000.`);
    // plausibility of the activities (warnings only; the same limits as R)
    if (!rowErr && pr.length) {
      const P = pr.map(({ r, i }) => ({ row: i + 2, depth: num(r[ix(col.depth)]), th: num(r[ix(col.th)]), pb: num(r[ix(col.pb)]), sd: num(r[ix(col.sd)]), ra: num(r[ix('Ra-226 activity')]), rs: num(r[ix('Ra-226 SD')]) }));
      const okp = P.every((x) => !isNaN(x.pb) && !isNaN(x.sd));
      const SK = 'Supported Pb-210 (Bq/kg)', SKSD = 'Supported Pb-210 SD (Bq/kg)'; const anyRa2 = P.some((x) => !isNaN(x.ra));
      const fromSet = !anyRa2 && num(S[SK]) > 0 && num(S[SKSD]) > 0;
      if (fromSet) for (const x of P) { x.ra = num(S[SK]); x.rs = num(S[SKSD]); }
      const src = fromSet ? 'the supported Pb-210 given in Settings' : 'Ra-226';
      const rows = (a) => a.slice(0, 8).map((x) => x.row).join(', ') + (a.length > 8 ? ', ...' : '');
      let w = P.filter((x) => !isNaN(x.pb) && !isNaN(x.sd) && x.sd > x.pb);
      if (w.length) iss.warn(H, null, `the Pb-210 SD is larger than the activity in row(s) ${rows(w)}; please check that the SD is the 1 standard deviation in Bq/kg (and not, for example, in different units).`);
      const pbs = P.map((x) => x.pb).filter((x) => !isNaN(x)); if (pbs.length && Math.max(...pbs) < 1) iss.warn(H, null, `every total Pb-210 activity is below 1 (largest ${fmt(Math.max(...pbs))}). This version needs Bq/kg; values like these look like Bq/g or have been divided by 1000.`);
      if (P.some((x) => !isNaN(x.ra)) && P.every((x) => !isNaN(x.ra))) {
        w = P.filter((x) => x.ra - 2 * x.rs > x.pb + 2 * x.sd); if (w.length) iss.warn(H, null, `${src} (${fmt(w[0].ra)} Bq/kg) is higher than the total Pb-210 in ${w.length} slice(s) (row(s) ${rows(w)}); supported Pb-210 is part of the total and cannot be larger. Please check the values and the unit.`);
        w = P.filter((x) => x.rs > x.ra && x.ra > 0); if (w.length) iss.warn(H, null, `the SD of ${src} (${fmt(w[0].rs)}) is larger than its value (${fmt(w[0].ra)})${w.length > 1 && !fromSet ? ' in row(s) ' + rows(w) : ''}; please check it.`);
        w = P.filter((x) => x.ra === 0); if (w.length) iss.warn(H, null, `${src} is 0 in row(s) ${rows(w)}, which means no supported Pb-210; leave the Ra-226 columns blank and use Ra-226 case 0 instead if that is what you mean.`);
        if (fromSet && P[0].ra < 0.1) iss.warn(H, null, `the supported Pb-210 given in Settings (${fmt(P[0].ra)}) is very small for Bq/kg (typical values are 5 to 100); it looks like Bq/g.`);
      }
      if (P.length >= 4 && okp && P.every((x) => !isNaN(x.depth) && !isNaN(x.th))) {
        const o = P.slice().sort((a, b) => (a.depth - a.th * 0) - (b.depth - b.th * 0)).map((x) => x.pb);
        if (new Set(o.map((v) => Math.round(v * 1e6))).size === 1) iss.warn(H, null, 'all total Pb-210 activities are the same; rplum needs a profile that declines with depth.');
        else if (o.every((v, k) => k === 0 || v >= o[k - 1])) iss.warn(H, null, 'total Pb-210 does not decrease with depth (it never falls from one slice to the next deeper one); rplum models radioactive decay, so please check the depths and the order of the rows.');
      }
    }
    // the same slice bottom twice, and slices above the core surface (positions are converted as R does)
    if (!rowErr && geo.length === pr.length) {
      const pos = String(S['Depth position'] || 'mid').trim(); const posOk = ['top', 'mid', 'bottom'].includes(pos) ? pos : 'mid';
      const sl = geo.map((g) => { const th = g.th * f; const top = posOk === 'mid' ? g.depth * f - th / 2 : posOk === 'top' ? g.depth * f : g.depth * f - th; return { row: g.row, top, bottom: top + th }; });
      if (sl.length > 1 && sl.some((x, k) => k > 0 && x.bottom < sl[k - 1].bottom - 1e-9)) iss.warn(H, null, 'the rows were not listed from shallowest to deepest, so the tool sorts them by depth before running the model. This is harmless and your workbook is not changed.');
      const maxB = Math.max(...sl.map((x) => x.bottom)); if (maxB < 5) iss.warn(H, null, `the whole profile is only ${fmt(maxB)} cm deep (the Depth unit in Settings is ${f === 0.1 ? 'mm' : 'cm'}); Pb-210 profiles usually reach at least 10 cm. If your depths are in cm, set Depth unit to cm; if they are in mm, check the values.`);
      { const dm0 = num(S['Age model output depth minimum']) * f, topMin = Math.min(...sl.map((x) => x.top)); if (!isNaN(dm0) && dm0 > topMin + 1e-9) iss.err('Settings', 'Age model output depth minimum', null, `Age model output depth minimum (${fmt(dm0)} cm) is below the top of the first Pb-210 slice (${fmt(topMin)} cm); rplum needs the model to start at or above the first slice`, 'use 0 (the core surface) or leave the minimum blank'); }
      const neg = sl.filter((x) => x.top < -1e-9); if (neg.length) iss.err(H, null, null, `row(s) ${neg.map((x) => x.row).join(', ')} give a slice top above the core surface (negative)`, 'check Depth, Thickness and Depth position');
      else { const b = sl.map((x) => fmt(x.bottom)); if (new Set(b).size < b.length) iss.err(H, null, null, 'two rows have the same slice bottom depth', 'each slice needs its own depth'); }
    }
    // Settings
    const sd = S['Pb-210 sampling date (C.E.)'], un = S['Pb-210 activity unit'], rcRaw = S['Ra-226 case'], ts = S['Pb-210 tail points for supported activity'];
    if (!isBlank(sd)) { const y = num(sd); if (isNaN(y)) iss.err(SH, 'Pb-210 sampling date (C.E.)', null, 'the Pb-210 sampling date is required for rplum and must be a number', 'enter a decimal year such as 2018.5'); else if (y < 1900 || y >= new Date().getFullYear() + 2) iss.err(SH, 'Pb-210 sampling date (C.E.)', null, `sampling date ${y} is outside 1900 to the end of next year`, 'enter the decimal year (C.E.) when the Pb-210 samples were measured, for example 2018.5'); }
    if (!isBlank(un) && String(un).trim() !== 'Bq/kg') iss.err(SH, 'Pb-210 activity unit', null, `Pb-210 activity unit '${String(un).trim()}' is not supported in this version`, 'use Bq/kg');
    const rc = num(rcRaw); if (!isBlank(rcRaw) && ![0, 1, 2].includes(rc)) iss.err(SH, 'Ra-226 case', null, 'Ra-226 case must be 0, 1 or 2', '0 = no Ra-226 data; 1 = constant supported Pb-210; 2 = varying (much slower)');
    if (!isBlank(ts)) {
      const n = num(ts);
      if (isNaN(n) || n < 0 || n !== Math.round(n)) iss.err(SH, 'Pb-210 tail points for supported activity', null, `'${String(ts).trim()}' is not a whole number >= 0`, 'enter a whole number or leave blank');
      else {
        if (rc === 2 && n !== 0) iss.err(SH, 'Pb-210 tail points for supported activity', null, 'tail points cannot be used together with Ra-226 case 2', 'leave blank or enter 0 (tail points are used only with Ra-226 case 0)');
        if (rc === 0 && n < 1) iss.err(SH, 'Pb-210 tail points for supported activity', null, 'without Ra-226 data at least 1 tail point is needed to estimate the supported Pb-210', 'enter 1 or more, or leave blank');
        if (rc !== 2 && n > pr.length - 4) iss.err(SH, 'Pb-210 tail points for supported activity', null, `${n} tail points would leave fewer than 4 Pb-210 rows for the model (the core has ${pr.length})`, 'use fewer tail points');
      }
    } else if (rc === 0 && pr.length > 0 && pr.length < 8) iss.err(SH, 'Pb-210 tail points for supported activity', null, "this core has fewer than 8 Pb-210 rows, too few for rplum's automatic estimate", 'enter the number of deepest rows to treat as supported Pb-210');
  }
}
function checkAll(state, scope) {
  const iss = mkIssues(); const S = state.settings; const on = scope ? TOOLS.filter((t) => scope.includes(t.key)) : runsOn(S);
  const anyCurve = on.some((t) => t.key !== 'tool Convert' || true);
  checkSettings(S, iss, on.length > 0);
  const done = new Set();
  for (const t of on) {
    const prim = PRIMARY[t.key] || t.sheets[0];
    if (!done.has(prim)) {
      done.add(prim); const rows = state.sheets[prim] || [];
      const nrows = entryRows(prim, rows).length;
      if (!nrows) { iss.err(prim, null, null, `'${t.label}' is set to Yes but the sheet ${prim} has no data rows`, prim === 'Dates' ? 'enter at least two dates' : prim === 'Pb210' ? 'enter the Pb-210 measurements (at least 4 rows)' : 'enter at least one row'); }
      else if (prim === 'Pb210' && nrows < 4) iss.err(prim, null, null, `rplum needs at least 4 Pb-210 rows (the sheet Pb210 has ${nrows}): it needs points to estimate the supported activity`, 'enter the Pb-210 measurements (at least 4 rows)');
      if (t.key === 'rplum' && !done.has('Dates') && entryRows('Dates', state.sheets['Dates'] || []).length) { done.add('Dates'); checkDates(state.sheets['Dates'], S, 'Dates', false, iss); }   // rplum: radiocarbon dates are optional (Pb-210 only is allowed)
      if (!nrows) continue;
      if (prim === 'Dates') checkDates(rows, S, 'Dates', false, iss); else if (prim === 'Tool_Calibrate') checkDates(rows, S, 'Tool_Calibrate', true, iss); else checkGeneric(prim, rows, S, iss);
    }
    for (const s of t.sheets.slice(1)) if (!done.has(s) && s !== 'Structure') { done.add(s); checkGeneric(s, state.sheets[s] || [], S, iss); }
  }
  checkGeneric('Model_options', state.sheets['Model_options'] || [], S, iss);
  checkOptions(state, on.map((t) => t.key), iss);
  checkModels(state, on, S, iss);
  checkMirror(state, on, S, iss);
  for (const n of (state.notes || [])) iss.warn('Settings', null, 'When the file was opened: ' + n);
  if (done.has('Pb210')) { /* rplum settings */ for (const k of ['Pb-210 sampling date (C.E.)', 'Pb-210 activity unit', 'Ra-226 case']) if (isBlank(S[k])) iss.err('Settings', k, null, `'${k}' is required because rplum is set to Yes`, 'fill in a value'); }
  return iss.list;
}
// single-sheet check, used for live feedback in the grid
function checkSheet(state, sheet) {
  const iss = mkIssues(); const rows = state.sheets[sheet] || []; const S = state.settings;
  if (sheet === 'Dates') checkDates(rows, S, 'Dates', false, iss); else if (sheet === 'Tool_Calibrate') checkDates(rows, S, 'Tool_Calibrate', true, iss); else checkGeneric(sheet, rows, S, iss);
  return iss.list;
}
const FULL_CHECK = new Set(['Dates', 'Tool_Calibrate']);

// ------------------------------------------------------------------ reading and writing .xlsx (ExcelJS)
function cellText(v) {
  if (v === null || v === undefined) return '';
  if (typeof v === 'number') return String(v);
  if (typeof v === 'string') return v;
  if (typeof v === 'boolean') return v ? 'TRUE' : 'FALSE';
  if (v instanceof Date) return v.toISOString().slice(0, 10);
  if (typeof v === 'object') { if (v.richText) return v.richText.map((x) => x.text).join(''); if ('result' in v) return cellText(v.result); if ('text' in v) return String(v.text); if ('error' in v) return ''; if ('formula' in v) return ''; }
  return String(v);
}
// Settings rows renamed in this version: workbooks made earlier still open (the old name is read as the new one)
const OLD_SETTING_NAMES = { 'Output depth minimum': 'Age model output depth minimum', 'Output depth maximum': 'Age model output depth maximum', 'Output depth step': 'Age model output depth step' };
async function readWorkbook(buffer) {
  const wb = new ExcelJS.Workbook(); await wb.xlsx.load(buffer);
  const st = newState(); const notes = []; const found = []; const seenKeys = new Set(); const extraSheets = [], hiddenSheets = [], hiddenRows = {};
  for (const ws of wb.worksheets) {
    const name = ws.name;
    if ((name === 'Settings' || SC.sheets[name]) && ws.state && ws.state !== 'visible') hiddenSheets.push(name);
    if (name === 'Settings') {
      let n = 0; ws.eachRow({ includeEmpty: false }, (row, rn) => { if (rn === 1) return; let k = cellText(row.getCell(1).value).trim(); if (!k) return; k = OLD_SETTING_NAMES[k] || k; let val = cellText(row.getCell(2).value).trim(); if (/^Figure /.test(k)) { k = k.replace('colour', 'color').replace('axis tick interval', 'axis major tick interval'); val = ({ 'Colour-blind safe': 'Color-blind safe', 'Greyscale': 'Grayscale', 'light grey': 'light gray' })[val] || val; } if (seenKeys.has(k)) notes.push(`Settings: the row '${k}' appears more than once. This page used the last one; R will stop and ask you to delete the extra row.`); seenKeys.add(k); if (k in st.settings) { st.settings[k] = val; n++; } else notes.push(`Settings: the row '${k}' is not used by this version and was ignored.`); });
      found.push('Settings'); continue;
    }
    if (!SC.sheets[name]) { if (name !== 'README') extraSheets.push(name); continue; }
    const cols = colInfo(name); const hdr = {}; const hrow = ws.getRow(1);
    hrow.eachCell({ includeEmpty: false }, (c, cn) => { hdr[cellText(c.value).trim()] = cn; });
    const miss = cols.filter((c) => c.req && !(c.name in hdr)).map((c) => c.name);
    if (miss.length) notes.push(`Sheet ${name}: required column(s) not found: ${miss.join(', ')}. The sheet was read anyway; those cells are blank.`);
    const rows = [];
    for (let rn = 2; rn <= ws.rowCount; rn++) { const row = ws.getRow(rn); const r = cols.map((c) => (c.name in hdr && !isCalc(c)) ? cellText(row.getCell(hdr[c.name]).value) : ''); if (r.some((v) => v !== '') && row.hidden) (hiddenRows[name] = hiddenRows[name] || []).push(rn); if (r.some((v) => v !== '')) { while (rows.length < rn - 2) rows.push(cols.map(() => '')); rows[rn - 2] = r; } }
    if (name === 'Model_options') { const k = rows.findIndex((r) => r.every((v) => v === '')); if (k >= 0) rows.length = k; }
    st.sheets[name] = rows; found.push(name);
  }
  if (extraSheets.length) notes.push(`The sheet${extraSheets.length > 1 ? 's' : ''} ${extraSheets.map((n) => "'" + n + "'").join(', ')} ${extraSheets.length > 1 ? 'are' : 'is'} not part of the GUIsmores template. R ignores ${extraSheets.length > 1 ? 'them' : 'it'}, and this page does not keep ${extraSheets.length > 1 ? 'them' : 'it'} when you save.`);
  if (hiddenSheets.length) notes.push(`The sheet${hiddenSheets.length > 1 ? 's' : ''} ${hiddenSheets.map((n) => "'" + n + "'").join(', ')} ${hiddenSheets.length > 1 ? 'are' : 'is'} hidden in your file. R reads hidden sheets like any other, and this page shows ${hiddenSheets.length > 1 ? 'them' : 'it'} and saves ${hiddenSheets.length > 1 ? 'them' : 'it'} visible.`);
  for (const [n, rs] of Object.entries(hiddenRows)) notes.push(`Row${rs.length > 1 ? 's' : ''} ${rs.slice(0, 12).join(', ')}${rs.length > 12 ? ', ...' : ''} of sheet ${n} ${rs.length > 1 ? 'are' : 'is'} hidden in your file. Hidden rows are used like any other row (R reads them too); to leave a date out, set Include in model to No. This page shows them and saves them visible.`);
  const sv = st.settings['Schema version']; if (found.includes('Settings') && sv && sv !== SC.schema) notes.push(`This workbook has schema version '${sv}'; this GUI is for '${SC.schema}'. Check the result carefully.`);
  if (!found.includes('Settings')) notes.push('No Settings sheet was found, so the Settings were left at their defaults. R would stop on a file like this; this page writes a complete Settings sheet when you save.');
  else {
    const CORE_RUN = ['Run clam', 'Run Bacon', 'Run rplum', 'Run coffee (strat)', 'Run coffee (rings)'];
    const missRun = CORE_RUN.filter((k) => !seenKeys.has(k)); if (missRun.length) notes.push(`Settings: the file has no row for ${missRun.map((k) => "'" + k + "'").join(', ')} (R would stop and name it). This page set ${missRun.length === 1 ? 'it' : 'them'} to No and writes the row${missRun.length === 1 ? '' : 's'} when you save.`);
    const NEEDED = ['Core ID', 'Depth unit', 'Depth position', 'Post-bomb curve', 'Default calibration curve', 'Default reservoir offset (yr)', 'Default reservoir offset SD (yr)', 'Confidence interval (probability)', '14C age basis', 'Date summary error model'];
    const missSet = NEEDED.filter((k) => !seenKeys.has(k)); if (missSet.length) notes.push(`Settings: the file has no row for ${missSet.map((k) => "'" + k + "'").join(', ')} (R would stop and name ${missSet.length === 1 ? 'it' : 'them'}). This page set ${missSet.length === 1 ? 'it' : 'them'} to the default and writes the row${missSet.length === 1 ? '' : 's'} when you save.`);
    if (!seenKeys.has('Schema version')) notes.push("Settings: the file has no 'Schema version' row (R would stop and name it). This page writes it when you save.");
  }
  st.notes = notes; st.found = found; return st;
}

const THIN = { style: 'thin', color: { argb: 'FFBFBFBF' } }; const BORDER = { top: THIN, left: THIN, bottom: THIN, right: THIN };
function letter(n) { let s = ''; while (n > 0) { const m = (n - 1) % 26; s = String.fromCharCode(65 + m) + s; n = Math.floor((n - 1) / 26); } return s; }
function addSheet(wb, name, rows, opts) {
  const sh = SC.sheets[name]; const cols = sh.cols; const ws = wb.addWorksheet(name, { views: [{ state: 'frozen', ySplit: 1 }] });
  cols.forEach((c, j) => { const cell = ws.getCell(1, j + 1); cell.value = c.name; cell.font = { name: 'Arial', bold: true, size: 10 }; cell.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: c.req ? 'FFFFE699' : 'FFD9D9D9' } }; cell.alignment = { wrapText: true, vertical: 'middle', horizontal: 'center' }; cell.border = BORDER; ws.getColumn(j + 1).width = Math.max(c.width, 10); if (c.note) cell.note = { texts: [{ text: c.note.length > 900 ? c.note.slice(0, 900) + '...' : c.note }], margins: { insetmode: 'auto' } }; });
  ws.getRow(1).height = 32;
  (rows || []).forEach((r, i) => { if (!r.some((v) => !isBlank(v))) return; cols.forEach((c, j) => { if (isCalc(c)) return; const v = r[j]; if (isBlank(v)) return; const cell = ws.getCell(i + 2, j + 1); cell.value = (isNumericCol(name, c) && !isNaN(num(v))) ? num(v) : String(v); cell.font = { name: 'Arial', size: 10 }; cell.border = BORDER; }); });
  const lists = sh.lists || {};
  for (const [cn, vals] of Object.entries(lists)) { const j = colIdx(name, cn); if (j < 0) continue; const L = letter(j + 1); for (let r0 = 2; r0 <= 500; r0 += 499) { /* one range */ } ws.dataValidations.add(`${L}2:${L}500`, { type: 'list', allowBlank: true, formulae: ['"' + vals.join(',') + '"'], showErrorMessage: true, errorTitle: 'Not an allowed value', error: 'Choose one of: ' + vals.join(', ') }); }
  const calc = cols.findIndex(isCalc);
  if (calc >= 0) { const t = letter(colIdx(name, 'Age type') + 1), a = letter(colIdx(name, 'Age') + 1), L = letter(calc + 1); for (let r = 2; r <= 201; r++) { const cell = ws.getCell(`${L}${r}`); cell.value = { formula: `IF(OR(${t}${r}="",${a}${r}=""),"",IF(${t}${r}="C.E.",1950-${a}${r},IF(${t}${r}="B.C.E.",1949+${a}${r},IF(${t}${r}="b2k",${a}${r}-50,IF(${t}${r}="cal BP",${a}${r},"")))))` }; cell.font = { name: 'Arial', size: 10, italic: true, color: { argb: 'FF595959' } }; cell.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: 'FFEDEDED' } }; cell.border = BORDER; } }
  return ws;
}
const SETTING_LISTS = { 'Depth unit': ['cm', 'mm'], 'Depth position': ['top', 'mid', 'bottom'], 'Default calibration curve': null, 'Post-bomb curve': null, 'Date summary error model': ['Normal', 'Student-t'], '14C age basis': null };
function addSettings(wb, S) {
  const ws = wb.addWorksheet('Settings', { views: [{ state: 'frozen', ySplit: 1 }] }); const hdr = [['Setting', 34], ['Value', 26], ['Allowed values / unit', 46], ['Notes', 70]];
  hdr.forEach(([h, w], j) => { const c = ws.getCell(1, j + 1); c.value = h; c.font = { name: 'Arial', bold: true, size: 10 }; c.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: j < 2 ? 'FFFFE699' : 'FFD9D9D9' } }; c.alignment = { wrapText: true, vertical: 'middle', horizontal: 'center' }; c.border = BORDER; ws.getColumn(j + 1).width = w; }); ws.getRow(1).height = 32;
  SC.settings.forEach(([k, def, allowed, note], i) => {
    const r = i + 2; let v = S[k]; const textOnly = ['Core ID', 'Core name', 'Schema version'].includes(k);
    const cells = [k, (v === undefined || v === '') ? null : (!textOnly && !isNaN(num(v)) ? num(v) : v), allowed, note];
    cells.forEach((val, j) => { const c = ws.getCell(r, j + 1); c.value = val; c.font = { name: 'Arial', size: 10, bold: j === 0 }; c.border = BORDER; c.alignment = { wrapText: true, vertical: 'top' }; if (j === 1) c.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: 'FFFFF2CC' } }; });
    let vals = SETTING_LISTS[k]; if (k === 'Default calibration curve') vals = SC.lists.CURVES; if (k === 'Post-bomb curve') vals = SC.lists.POSTBOMB; if (k === '14C age basis') vals = SC.lists.AGE_BASIS; if (k.startsWith('Run ')) vals = ['Yes', 'No']; if (k.startsWith('Figure ')) vals = figLists()[k] || null;
    if (vals) ws.dataValidations.add(`B${r}`, { type: 'list', allowBlank: false, formulae: ['"' + vals.join(',') + '"'], showErrorMessage: true, error: 'Choose one of: ' + vals.join(', ') });
  });
}
function buildWorkbook(state, opts) {
  opts = opts || {}; const wb = new ExcelJS.Workbook(); wb.creator = 'GUIsmores'; const only = opts.only || null;
  const rd = wb.addWorksheet('README'); rd.getColumn(1).width = 26; rd.getColumn(2).width = 110;
  let r = 1; const put = (a, b, bold) => { rd.getCell(r, 1).value = a; rd.getCell(r, 1).font = { name: 'Arial', bold: !!bold, size: bold ? 12 : 10 }; if (b !== undefined) { rd.getCell(r, 2).value = b; rd.getCell(r, 2).font = { name: 'Arial', size: 10 }; rd.getCell(r, 2).alignment = { wrapText: true, vertical: 'top' }; } r++; };
  put(only ? `GUIsmores - blank template for the sheet ${only}` : (opts.blank ? 'GUIsmores - input workbook TEMPLATE' : 'GUIsmores - input workbook'), undefined, true);
  put(`Schema version ${SC.schema}  |  made by GUIsmores`); r++;
  put('Yellow header = required column.  Gray header = optional column. Hover over a header cell to read its note.'); put('Blank required cells are errors, not guesses. Only the models and tools set to Yes in Settings are read.'); r++;
  if (opts.note) { put(opts.note); r++; }
  const inSel = (n) => !opts.sheets || opts.sheets.includes(n);
  for (const [sname, text] of SC.readme.info) { if (only && sname !== only && sname !== 'Settings') continue; if (SC.sheets[sname] && !inSel(sname)) continue; if (sname !== 'Settings' && !SC.sheets[sname]) continue; put(sname, text, true); if (SC.sheets[sname]) for (const c of SC.sheets[sname].cols) put('  ' + c.name + (c.req ? ' *' : ''), c.note); r++; }
  if (!only) addSettings(wb, state.settings);
  const names = only ? [only] : SC.order.filter(inSel);
  for (const n of names) addSheet(wb, n, (opts.blank && !(opts.keep || []).includes(n)) ? [] : (state.sheets[n] || []), opts);
  return wb;
}
async function workbookBuffer(state, opts) { const wb = buildWorkbook(state, opts); return await wb.xlsx.writeBuffer(); }

function launcherText(fileName, relFolder) {
  const rel = (relFolder || '..\\2_R_Wrappers').replace(/\//g, '\\').replace(/\\+$/, '');
  const cands = [rel, '..\\2_R_Wrappers', '..\\..\\2_R_Wrappers'].filter((c, i, a) => a.indexOf(c) === i);
  const L = [
    '@echo off', 'setlocal', 'title GUIsmores launcher',
    'rem Made by GUIsmores. Double-click to run the models and tools set to Yes in the workbook:', 'rem   ' + fileName,
    'rem Keep this file and the workbook together in one folder. RUN_MODEL.bat is looked for in: ' + cands.join('  or  '),
    'set "HERE=%~dp0"', 'set "WB=%HERE%' + fileName + '"', 'set "MEMO=%LOCALAPPDATA%\\GUIsmores_runner_path.txt"',
    'echo.', 'echo  GUIsmores launcher', 'echo  Workbook: %WB%',
    'if not exist "%WB%" goto nowb']
    .concat(cands.reduce((a, c) => a.concat(['set "RUNNER=%HERE%' + c + '\\RUN_MODEL.bat"', 'if exist "%RUNNER%" goto run']), []))
    .concat(['if not exist "%MEMO%" goto ask',
    'set /p RUNNER=<"%MEMO%"', 'if exist "%RUNNER%" goto run',
    ':ask', 'echo.', 'echo  Could not find RUN_MODEL.bat in the expected place:', 'echo    %HERE%' + rel + '\\RUN_MODEL.bat (and the usual alternatives)',
    'echo  Type the full path of RUN_MODEL.bat (it is in the 2_R_Wrappers folder), or drag that file onto this window, then press Enter.',
    'set "RUNNER="', 'set /p RUNNER=  Path: ', 'if not defined RUNNER goto norunner', 'set "RUNNER=%RUNNER:"=%"', 'if not exist "%RUNNER%" goto norunner',
    'echo %RUNNER%>"%MEMO%"',
    ':run', 'echo  Using: %RUNNER%', 'echo.', 'call "%RUNNER%" "%WB%"', 'if errorlevel 1 pause', 'exit /b',
    ':nowb', 'echo.', 'echo  The workbook was not found next to this launcher:', 'echo    %WB%', 'echo  Keep the .xlsx and this .bat together in the same folder.', 'echo.', 'pause', 'exit /b 1',
    ':norunner', 'echo.', 'echo  RUN_MODEL.bat was not found, so nothing was run.', 'echo  It is in the 2_R_Wrappers folder of the project.', 'echo.', 'pause', 'exit /b 1', '']);
  return L.join('\r\n');
}


// take the data sheets of a workbook that was just read (st2) and put them into the page's state, keeping the page's Settings and options
const DATA_SHEETS = () => SC.order.filter((n) => n !== 'Model_options');
function mergeData(state, st2, opts) {
  opts = opts || {}; const rep = { sheets: [], rows: 0, settingsDiffer: [], skipped: [] };
  for (const n of DATA_SHEETS()) {
    if (!st2.found.includes(n)) continue; const ent = entryRows(n, st2.sheets[n]).length;
    if (!ent) continue; state.sheets[n] = cloneRows(st2.sheets[n]); rep.sheets.push(n); rep.rows += ent;
  }
  if (opts.options && st2.found.includes('Model_options')) state.sheets['Model_options'] = cloneRows(st2.sheets['Model_options']);
  if (st2.found.includes('Settings')) for (const k of Object.keys(st2.settings)) { if (FIXED_SETTINGS.includes(k)) continue; if (String(st2.settings[k] ?? '').trim() !== String(state.settings[k] ?? '').trim()) rep.settingsDiffer.push(k); }
  return rep;
}

// ------------------------------------------------------------------ worked examples (examples.json, built from the example workbooks)
const OPT_MODELS = { 'clam': ['clam'], 'Bacon': ['Bacon'], 'rplum': ['rplum'], 'coffee (strat)': ['coffee (strat)'], 'coffee (rings)': ['coffee (rings)'], 'tool Calibrate': ['Calibrate'], 'tool Pool': ['Pool'], 'tool Weighted mean': ['Weighted mean'], 'tool Combine as one': ['Combine as one'], 'tool Contaminate': ['Contaminate'], 'tool Muck': ['Muck'], 'tool Push normal': ['Push normal'], 'tool Sim date': ['Sim date'] };
function cloneRows(rows) { return rows.map((r) => r.slice()); }
// a whole example as a new state (every Run flag as the example has it)
function exampleState(ex) {
  const st = newState(); for (const t of TOOLS) st.settings[t.run] = 'No';
  for (const [k, v] of Object.entries(ex.settings)) st.settings[k] = v;
  for (const [n, rows] of Object.entries(ex.sheets)) st.sheets[n] = cloneRows(rows);
  return st;
}
// examples that can fill the sheets of a tool
function examplesFor(tool) { return (root.EXAMPLES || []).filter((e) => e.tools.includes(tool.key)); }
// would loading this example overwrite something the user typed? `loaded` = {sheet: snapshot} of what an earlier example put there;
// a sheet that still equals that snapshot is untouched example data and is replaced without asking.
const sheetSnap = (state, s) => JSON.stringify(entryRows(s, state.sheets[s] || []));
function exampleOverwrites(state, ex, tool, loaded) {
  const hit = []; for (const s of tool.sheets) if (ex.sheets[s] && entryRows(s, state.sheets[s] || []).length && !(loaded && loaded[s] === sheetSnap(state, s))) hit.push(s); return hit;
}
// put the example's rows for ONE tool into the state; Model_options rows are merged, Settings are copied (non-blank values only) and reported
function applyToolExample(state, ex, tool, prevCore) {
  const report = { sheets: [], options: 0, settings: [] };
  for (const s of tool.sheets) if (ex.sheets[s]) { state.sheets[s] = cloneRows(ex.sheets[s]); report.sheets.push(s); }
  const models = OPT_MODELS[tool.key] || []; const mo = state.sheets['Model_options'];
  // the tool's option rows from an earlier example (or typed) are replaced by the example's, not mixed with them
  for (let i = 0; i < mo.length; i++) if (models.includes(String(mo[i][0]).trim())) mo[i] = new Array(mo[i].length).fill('');
  for (const row of (ex.sheets['Model_options'] || [])) {
    if (!models.includes(String(row[0]).trim())) continue;
    const i = mo.findIndex((r) => String(r[0]).trim() === String(row[0]).trim() && String(r[1]).trim() === String(row[1]).trim());
    if (i >= 0) mo[i] = row.slice(); else { const e = mo.findIndex((r) => r.every((v) => isBlank(v))); if (e >= 0) mo[e] = row.slice(); else mo.push(row.slice()); }
    report.options++;
  }
  for (const [k, v] of Object.entries(ex.settings)) {
    if (k.startsWith('Run ')) continue; if ((k === 'Core ID' || k === 'Core name') && !isBlank(state.settings[k]) && !(prevCore && String(prevCore[k] ?? '') === String(state.settings[k])) && String(newSettings()[k] ?? '') !== String(state.settings[k])) continue;
    if (String(state.settings[k] ?? '').trim() !== String(v).trim()) { report.settings.push(`${k}: ${isBlank(state.settings[k]) ? '(blank)' : state.settings[k]} -> ${v}`); state.settings[k] = v; }
  }
  state.settings[tool.run] = 'Yes';
  return report;
}
root.RGUI = { CLAM_CURVES, CLAM_SMOOTH, clamTypeNum, clamSketch, optionValue, figTheme, figLists, FIG_HEX, TOOLS, GOALS, OPTION_DEFAULTS, PRIMARY, isBlank, num, calcCalBP, newState, newSettings, entryRows, checkAll, checkSheet, checkSettings, FULL_CHECK, readWorkbook, buildWorkbook, workbookBuffer, launcherText, colInfo, colIdx, isCalc, isNumericCol, runsOn, FIXED_SETTINGS, SETTING_LISTS, cellText, OPT_MODELS, exampleState, examplesFor, exampleOverwrites, applyToolExample, sheetSnap, mergeData };
})(typeof window !== 'undefined' ? window : globalThis);
