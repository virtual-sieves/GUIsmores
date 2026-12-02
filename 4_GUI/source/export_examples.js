// Reads the example workbooks in examples_src/ and writes examples.json (used by the page for one-click examples).
const fs = require('fs'); const path = require('path');
globalThis.SCHEMA = JSON.parse(fs.readFileSync(path.join(__dirname, 'schema.json')));
globalThis.ExcelJS = require(process.env.EXCELJS_DIR || '/tmp/ejs/package');
require(path.join(__dirname, 'core.js')); const R = globalThis.RGUI;
const LIST = [
  ['Example1_Lake_fictional.xlsx', 'lake', 'Example Lake (fictional)', 'Eleven radiocarbon dates in a lake core (one excluded, two calendar anchors, a slump), with every optional column filled, for clam and Bacon.', 'fictional'],
  ['Example2_Bay_marine_fictional.xlsx', 'bay', 'Example Bay, marine (fictional)', 'Marine and wood dates with reservoir offsets, an excluded date, a hiatus and a slump, with every optional column filled, for Bacon.', 'fictional'],
  ['Example3_Pond_Pb210_fictional.xlsx', 'pond', 'Example Pond, Pb-210 (fictional)', 'Pb-210 profile plus a few radiocarbon dates, for rplum.', 'fictional'],
  ['Example4_Strat_and_Rings_fictional.xlsx', 'strat_rings', 'Example sequence and tree rings (fictional)', 'Dates in a known order, and tree-ring dates with known spacing, for coffee.', 'fictional'],
  ['Example4b_Strat_exact_gap_fictional.xlsx', 'strat_gap', 'Example sequence with an exact gap (fictional)', 'A coffee sequence with an undated gap of known length.', 'fictional'],
  ['Example4c_Strat_normal_gap_fictional.xlsx', 'strat_normal_gap', 'Example sequence with a normal gap (fictional)', 'A coffee sequence with a gap of about known length (mean and standard deviation).', 'fictional'],
  ['Example7_Date_tools.xlsx', 'datetools', 'Date tools (clam example dates, the rest fictional)', 'One small example for every date tool: Calibrate, Convert, Pool and the rest.', 'fictional'],
  ['Example08_Bacon_MSB2K_rbacon.xlsx', 'msb2k', 'MSB2K (rbacon example core)', 'The MSB2K core that comes with rbacon, set up as in the GUIsmores check against plain R. For Bacon.', 'package'],
  ['Example09_Bacon_RLGH3_rbacon.xlsx', 'rlgh3', 'RLGH3 (rbacon example core)', 'The RLGH3 core that comes with rbacon, set up as in the GUIsmores check against plain R. For Bacon.', 'package'],
  ['Example10_clam_Example_clam.xlsx', 'clam_example', 'Example core (clam example core)', 'The example core that comes with clam, with a cubic spline (type 3) and 1000 iterations. On this core the cubic spline overshoots between about 300 and 440 cm and clam reports age reversals: change the type option to try the other four curves (for example linear interpolation, type 1). The first date (95 +/- 37 14C BP) reaches past the young end of the calibration curve, so its distribution is cut off at 0 cal BP, as clam does. For clam.', 'package'],
  ['Example11_rplum_HP1C_rplum.xlsx', 'hp1c', 'HP1C (rplum example core)', 'A simulated Pb-210 profile that comes with rplum, with no radiocarbon dates. For rplum.', 'package'],
  ['Example12_rplum_LL14_rplum.xlsx', 'll14', 'LL14 (rplum example core)', 'The core LL14 that comes with rplum: a Pb-210 profile, a Cs-137 marker and radiocarbon dates, sampled in mid-2018. For rplum.', 'package'],
  ['Example13_coffee_mystrat.xlsx', 'mystrat', 'mystrat (coffee example)', 'Five radiocarbon dates in a known order, from the coffee package. For coffee (strat).', 'package'],
  ['Example14_coffee_undated_example.xlsx', 'undated', 'undated_example (coffee example)', 'Radiocarbon dates in a known order with one undated level between them, from the coffee package. For coffee (strat).', 'package'],
  ['Example15_coffee_gaps_example.xlsx', 'gaps_example', 'gaps_example (coffee example)', 'Radiocarbon dates in a known order with an exact gap and a normal gap, from the coffee package. The package also has a gamma-distributed gap, which this version leaves out. For coffee (strat).', 'package'],
  ['Example16_coffee_block_example.xlsx', 'block_example', 'block_example (coffee example)', 'Ten radiocarbon dates in a known order, from the coffee package. For coffee (strat).', 'package'],
  ['Example17_coffee_rings_mytree.xlsx', 'mytree', 'mytree (coffee tree-ring example)', 'The tree-ring example that comes with coffee, with no post-bomb curve. For coffee (rings).', 'package'],
  ['Example18_coffee_rings_Ulandryk.xlsx', 'ulandryk', 'Ulandryk (coffee tree-ring example)', 'The Ulandryk tree-ring example that comes with coffee. For coffee (rings).', 'package'],
];
(async () => {
  const out = [];
  for (const [file, id, label, blurb, group] of LIST) {
    const st = await R.readWorkbook(fs.readFileSync(path.join(__dirname, 'examples_src', file)));
    const settings = {}; for (const [k, v] of Object.entries(st.settings)) if (!R.FIXED_SETTINGS.includes(k) && String(v).trim() !== '') settings[k] = v;
    const sheets = {}; for (const [n, rows] of Object.entries(st.sheets)) { const keep = rows.filter((r) => r.some((v) => v !== '')); if (keep.length) sheets[n] = rows.slice(0, Math.max(...keep.map((r) => rows.indexOf(r))) + 1); }
    const tools = R.runsOn(st.settings).map((t) => t.key);
    out.push({ id, label, blurb, group, tools, settings, sheets });
  }
  fs.writeFileSync(path.join(__dirname, 'examples.json'), JSON.stringify(out));
  console.log('examples.json', out.length, 'examples,', fs.statSync(path.join(__dirname, 'examples.json')).size, 'bytes');
})();
