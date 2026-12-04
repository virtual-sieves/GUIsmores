GUIsmores - run a model (version 0.1)
GUI Simplification for Models Of Radioisotope-dated Environmental Samples
======================================================

WHAT THIS DOES
Reads an input workbook (.xlsx made from the template in 1_Input_Contract), checks it strictly,
runs the models set to Yes in the workbook's Settings sheet, and writes a Results folder beside
the workbook. Version 0.1 runs Bacon, clam, rplum and coffee (sequence and tree rings), plus fourteen date tools:
Calibrate, Convert, Pool, Weighted mean, Overlap, Older or younger, Time span, Combine as one, Contaminate, Muck, Push normal,
Reservoir, Sim date and howmuchC14.

HOW TO RUN (Windows)
1. Double-click RUN_MODEL.bat.
2. A window opens: choose your input workbook (for example a workbook saved from the page; the page
   can save any of its worked examples, such as Example Lake). If the picker does not appear, drag the .xlsx onto the black window and press Enter.
   You can also drag the .xlsx file straight onto RUN_MODEL.bat.
3. Wait. Bacon can take seconds to many minutes (clam is usually faster). Leave the window open until it says Finished.

SECOND WAY: THE RUN FOLDER (My_Runs) AND Run_<name>.bat
The web page (4_GUI\GUIsmores.html, Save and run step) can save your workbook together with its own launcher, Run_<name>.bat,
into the My_Runs folder of the package: it makes My_Runs\<name>\ holding <name>.xlsx and Run_<name>.bat. Double-click Run_<name>.bat
to run that workbook; Results\ appears in the same subfolder. RUN_MODEL.bat (above) and RUN_ANY_WORKBOOK.bat (package folder) run any
workbook you choose. If your browser cannot save into a folder, the page downloads both files instead: make a folder named like the
workbook inside My_Runs and move BOTH files into it. If a launcher cannot find the R tools it asks for RUN_MODEL.bat once and remembers.

WHEN SEVERAL MODELS ARE SET TO YES
Each model is checked and run in turn. Every row in the Settings sheet that starts with "Run" must be Yes or No (a blank cell is read as No and
the window says so; anything else stops the run with a message naming the row). At the end the window prints a SUMMARY: for each model set to Yes,
whether it ran (and where its results are) or was not run because of problems in the workbook.

WHAT YOU GET (in Results\<CoreID>_Bacon_<date_time>\, _clam_, _rplum_, _coffee_strat_ or _coffee_rings_ beside your workbook)
- <CoreID>_Bacon_results.xlsx (or _clam_results.xlsx) : sheets Run_info, Date_summary, Age_depth, Dates_used, Warnings, Guide_draft
- <CoreID>_Bacon_age_depth_summary.png / .pdf (or _clam_): median or best age, interval, included dates, excluded dates in red
- <CoreID>_Bacon_age_depth.csv : the Age_depth table as plain text
- bacon_files\ (or clam_files\, plum_files\) : the package's own files; Bacon's native figure PDF is in there, clam's and rplum's native figures are <CoreID>_clam_native_figure.pdf / <CoreID>_rplum_native_figure.pdf (plus _rplum_native_data_and_priors.pdf) in the results folder
- input_copy_*.xlsx : the workbook as it was when the run started
- run_log.txt : everything the window showed
If the workbook has problems, nothing is run; the list of problems (sheet, column, row, how to fix)
is shown and saved as *_PROBLEMS_*.txt in the Results folder.

FIGURE OPTIONS (optional rows at the end of the Settings sheet)
Every figure this tool draws (PNG and PDF) follows these optional Settings rows: Figure color preset (Default, Color-blind
safe, RGB (screen), CMYK (print), Grayscale), Figure main color and Figure accent color (#RRGGBB or blank), Figure background (white, light gray, dark,
transparent), Figure font (sans, serif, mono), Figure text size (Small, Normal, Large, Extra large), Figure shape (Standard,
Wide, Square, Tall), Figure width (cm) (blank = each figure's standard size; 6 to 100; height follows and
text scales with the square root of the width ratio), Figure resolution (dpi) (150, 180, 300, 600; PNG only) and Figure legend (in the plot, under the plot,
none). Nine further optional rows control the axes of the age-depth figures (Bacon, clam, rplum and coffee strat): Figure age axis
minimum / maximum (cal BP) and tick interval (yr), Figure depth axis minimum / maximum (cm) and tick interval (cm) (Bacon, clam
and rplum; the coffee strat position axis keeps automatic limits and ticks), Figure tick marks (outside, inside, none), Figure
minor tick marks (No, Yes) and Figure grid lines (none, light). A blank limit or interval is automatic, exactly as before;
a maximum must be greater than the minimum; an interval must be greater than 0. A range that cuts off data is allowed and is
noted in Run_info (Figures, Axis notes). The age-axis rows (min, max, interval) also apply to the cal BP figures of the date tools
(Calibrate, Combine as one, Overlap, Older or younger, Push normal; every panel gets the same limits), but not to Pool and Sim date (14C BP)
or Time span (years). Tick marks, minor tick marks and grid lines apply to all of those figures plus Pool, Time span and Sim date;
the Contaminate, Muck, Reservoir and howmuchC14 figures are unchanged.
NEEDLE-LIKE DATE DISTRIBUTIONS ON LONG CORES: on a long core the age axis of the age-depth figure is compressed, so each date's
calibrated distribution is squeezed into a needle. Two further optional rows deal with it. Figure native date distributions
(show, hide; Bacon and rplum only): hide = the package's own age-depth figure is drawn without the calibrated-date distributions
(the model envelope, best-age line and axes stay); show = as before. Figure date panels (none, one per date, one per date with model;
Bacon, clam and rplum): an extra figure, files ending _date_panels (_p1, _p2, ... when there are more than 8 dates), with one panel per
date and its own age axis: the calibrated distribution, its 95% range bar and weighted mean (excluded dates in the excluded
color, with no model overlay). 'with model' adds the model's own age at the date's depth: for Bacon and rplum the model's age
distribution and its 95% interval, for clam its 95% interval and best age (clam gives no distribution). Heights are probability
density (area = 1) so a date and the model compare honestly; when the model is much wider than a very precise date the date can
still look narrow in 'with model' panels, and 'one per date' alone avoids that. If you type Figure age axis limits they apply to
every panel, which makes the axis shared again; leave them blank to keep each panel on its own axis. Figure date panels layout (separate figure, beside the age-depth plot, both; used only when Figure date panels is not none): 'beside the age-depth plot' makes one wide figure
(files ending _age_depth_with_date_panels) with the age-depth figure on the left and a column of the same panels on the right, each panel as
near its date's depth as the others allow and joined to the date on the curve by a thin dotted line; dates close together in depth are spread
apart (the line still marks the true depth). More than 12 dates are split by depth over several figures (_p1, _p2, ...). 'both' writes both
kinds of file. The native-distribution
row does not change the panel figure or the summary figure. RGB (screen) uses the pure screen primaries; CMYK (print) uses the process-ink colors
(cyan, magenta and a matching blue and green) as their on-screen RGB equivalents: the files are still RGB, so a print shop
converts them. A workbook without these rows still runs: the defaults (which reproduce the earlier look) are used. The values
actually used are listed in Run_info (section Figures). Wrong values are reported as problems before anything runs.
Notes: Bacon's and rplum's own figure (the age-depth plot with the prior/posterior histograms in the upper right) follows the
color preset, or your own main/accent colors, whenever the preset is not Default: calibrated dates take the main and accent
colors, and the histograms, prior curves and mean line take the same colors instead of Bacon's green and red. With the Default
preset and no colors of your own it is left exactly as the package draws it. Run_info (Figures) says which was done. Their native
PDFs always keep a white background and the package's own fonts. clam's and coffee's own PDFs cannot be restyled and are saved
as they come. The Color-blind safe preset shows included dates in blue and excluded dates in orange (no red or green). Excluded dates, probability ranges and similar meaning-carrying colors come from the preset (the
figure footnotes name the color used for excluded dates). Titles and labels that would run off the figure at a large text
size are shrunk automatically. 'under the plot' moves the legend of the age-depth figures into a strip below the figure; the
date-tool figures already carry their legend in a strip under the panels. PNG fonts use the computer's own sans, serif or
mono font, so they differ slightly between Windows and Mac; PDFs use Helvetica, Times or Courier.

IF SOMETHING GOES WRONG
Send run_log.txt (or the text of the window) to the person who is helping you.

NOTES AND LIMITS OF VERSION 0.1 (checked against the real R packages on one Windows computer; not yet tested on other computers or on a wide range of real research cores)
- clam: Model_options needs a row Model = clam, Parameter = type (1 interpolation, 2 polynomial, 3 cubic
  spline, 4 smooth spline, 5 loess; the names also work). There is no default. Optional: smooth, its, seed.
- clam refuses: more than one calibration curve, any reservoir offset SD above 0, Boundary rows, loess with a
  Hiatus. These are limits of clam itself; Bacon accepts them. clam has been run through the wrapper on the real clam package (the clam example core, all five curve types match plain R; see 3_Validation).
- Calibration curves: Bacon uses IntCal20, Marine20 and SHCal20 together, plus at most ONE older curve
  (IntCal13, Marine13, SHCal13, IntCal09, ... read from the rintcal package; Bacon's compiled engine allows
  only one custom curve). clam uses one curve per run, any of the listed ones. Post-bomb: NH1-3, SH1-2, SH3
  only (Kure, Levin-Kromer_2004 and Santos are not supported). With Bacon the post-bomb curve is attached to
  IntCal20/SHCal20 only, so post-bomb dates cannot be on an older curve. The older curves are untested on real runs.
- Model_options for Bacon: thick, acc.shape, acc.mean, mem.strength, mem.mean, hiatus.mean,
  hiatus.shape, ssize, burnin, seed. Units are required and never guessed.
- Calibrated ranges per date use the rice package separately from Bacon's own calibration.
- The Bacon seed is recorded; with the same seed, inputs and package versions the GUIsmores table matched plain R exactly (3_Validation).
- rplum (Pb-210): needs the Pb210 sheet and four Settings rows (sampling date, activity unit Bq/kg, tail points,
  Ra-226 case). The Dates sheet may be empty (Pb-210 only). Pb-210 depths are converted to the slice BOTTOM, which
  rplum requires. Blank tail points = the tool applies rplum's own regression rule (written to Run_info). The
  output depth minimum defaults to 0 (core surface). Extra sheets: Pb210_used, Pb210_results. Limits: only IntCal20,
  Marine20, SHCal20; no Slump rows; Core ID must not be HP1C or LL14; Model_options: thick, acc.shape, acc.mean,
  mem.strength, mem.mean, phi.shape, phi.mean, s.shape, s.mean, Al, hiatus.max, ssize, burnin, seed.
  rplum ran to the end once on the real package (Example 3, Ra-226 case 2, 2 cm sections, about 1 minute); the packages' own cores HP1C (Pb-210 only, with tail points) and LL14 match plain R; a
  hiatus has not been run for real. Ra-226 case 1 is refused when Ra-226 is
  on every row (rplum 1.0.0/1.1.0 would drop every slice from the model). rplum figures: <CoreID>_rplum_native_figure.pdf
  is rplum's own age-depth figure; <CoreID>_rplum_native_data_and_priors.pdf has its data preview and prior/posterior
  panels. To draw the modeled Pb-210 with depth vertical, the tool corrects one plotting step in rbacon for that
  run only (recorded in Run_info). If your rplum and rbacon versions do not match, the wrapper bridges one known
  mismatch (reading the dates file) and says so in Warnings.
- coffee (strat) = dates in stratigraphic order; coffee (rings) = a tree with radiocarbon dates at known ring spacing
  (wiggle-match). They are two separate Yes/No rows in Settings and use the Strat and Rings sheets (no Dates sheet is
  needed). Results: <CoreID>_coffee_strat_results.xlsx (Run_info, Date_summary, Modeled_ages, Rows_used, Gaps, Warnings,
  Guide_draft) or <CoreID>_coffee_rings_results.xlsx (Run_info, Date_summary, Match_summary, Rows_used, Ring_ages,
  Posterior, Warnings, Guide_draft), plus a summary figure (.png/.pdf), coffee's own figure as a PDF, and the csv.
  Ages are in cal BP with a C.E./B.C.E. label. Position (Strat) is an order number, taken as entered (smallest = top).
  Intervals are computed by the tool from coffee's stored iterations, because coffee 0.4.3's own _ages.txt labels the
  47.5th percentile as the upper 95% limit (a defect in its save.summaries function). Limits: only IntCal20, Marine20
  and SHCal20; the Settings reservoir offset applies to every 14C row; the Strat sheet takes exact gaps and normal
  gaps (Age = mean length, Error = standard deviation; no gamma/uniform gaps); Date rows may share a position (a block) but not at the top or bottom or beside a gap;
  the first and last row used must be Dates; the tree must use one curve, at least three rings, no post-bomb ring ages. A post-bomb curve chosen in Settings is not used for tree rings (coffee 0.4.3 with rintcal 1.4.2 would replace the whole calibration curve by the bomb curve); a warning says so.
  Model_options: coffee (strat): its, burnin, thinning, seed; coffee (rings): age.steps, cutoff, times. coffee's
  sampler is slow, especially with gaps. Example 4 sets 300,000 iterations (about a minute; effective sample sizes
  adequate). Example 4b (exact gap) is MEANT to end with a small effective-sample-size warning: even 1,000,000
  iterations (about 3 minutes) left the smallest effective sample size near 140, so a gap needs a very long run and the
  result should be treated with caution. Example 4c (normal gap, mean 150, SD 40) behaves similarly; a normal gap is a prior, so
  the Gaps sheet shows how far the dates moved the modeled length from the one entered. With coffee's default of 50,000 iterations a run finishes in seconds but warns.
  Tested on the real rice, rintcal and coffee packages (Windows, R 4.6.0) for Examples 4 and 4b (Example 4c and normal gaps: tested with coffee's own code and stand-in rice/rintcal, then compared on the real packages in 3_Validation). coffee's progress bar shows on the
  screen but is not copied into run_log.txt.
- DATE TOOLS (round 1 of the "one stop shop"; run on the real rice and rintcal with the 'Date tools' example). One workbook, one sheet per tool, and one
  "Run tool ..." Yes/No row per tool in Settings (Tool_Calibrate, Tool_Convert, Tool_Pool, Tool_Weighted_mean). They need no
  Dates, Strat or Rings sheet and no Depth. Results go to Results\<CoreID>_calibrate_<date_time>\ (also _convert_, _pool_,
  _weighted_mean_): <CoreID>_<tool>_results.xlsx (Run_info, the tool's tables - Date_summary, Calibrated, Distributions /
  Converted / Pooled_ages / Weighted_means - then Rows_used, Warnings, Guide_draft), a summary figure (.png/.pdf), the csv,
  run_log.txt and an input copy. Problems in the sheet are listed (sheet, column, row, fix) and nothing is run.
  Calibrate: one calibrated distribution per row (rice), ranges in cal BP plus C.E./B.C.E., weighted mean, Date_summary in the
  standard date-table layout (without the depth column), the whole distributions on a 1-year grid.
  Calibrate figure layout: Model_options row Model = Calibrate, Parameter = figure_layout, Value = 'shared axis' (all dates on one
  age axis; the default if no row) or 'one panel per date' (each date has its own age axis; best when the dates are far apart in
  age). The choice is written to Run_info. The whole distributions are also saved in the Distributions sheet, so a figure can be
  redrawn later from the results workbook.
  Convert: row by row, 14C BP / F14C / pMC / D14C and cal BP / C.E. / B.C.E. / b2k. The errors are asymmetric where the
  conversion is not linear: lower and upper are both given, and Error is the larger one (the one rice reports). D14C rows need
  the calendar age. "14C age on the curve" and the outdated "cal BP (curve intercept)" (every crossing listed, with a warning
  that the intercept method ignores the width of the calibration) need a curve; blank = the Settings default.
  Pool: Ward & Wilson (1978) chi-square test per group; the pooled mean is given only if the p-value is at or above the threshold
  (Model_options: Pool, threshold; default 0.05 is written to Run_info). Rows can be left out with Include = No and a reason.
  Weighted mean: the weighted mean and error without the test.
- DATE TOOLS, ROUND 2 (Overlap, Older or younger, Time span, Combine as one; checked against the real rice on 2026-10-13: results agreed). Sheets Tool_Overlap, Tool_Older_younger, Tool_Time_span, Tool_Combine (same
  date columns as Tool_Calibrate, plus a Group column; Tool_Older_younger has Year of interest and Year scale instead; Tool_Time_span has
  Order) and the Settings rows "Run tool Overlap", "Run tool Older or younger", "Run tool Time span", "Run tool Combine as one".
  Every date is calibrated with rice (curve, reservoir offset, error model and post-bomb curve as for Calibrate) and compared on a
  one-year grid. Results folders: Results\<CoreID>_overlap_ / _older_younger_ / _time_span_ / _combine_<date_time>\.
  Overlap: per group, the overlap of all dates (sum over years of the lowest probability, 0 to 100%) and every pair (overlap %, whether
  the probability ranges overlap by rice::hpd.overlap, the common range(s)). Older or younger: for each date and a year you name
  (cal BP, C.E., B.C.E. or b2k), the probability that the date is older, and that it is that year or younger.
  Time span: exactly two dates per group; span = age of date 1 minus age of date 2 (positive when date 1 is older; rice::span gives date 2 minus date 1, so its sign is opposite), computed exactly (no random draws; agrees with rice::span's simulation to within 1 yr). Order, required
  on the first row of each group: 'first row is older' (cases where date 2 is older are removed, as rice's default, and the share removed is
  reported) or 'order unknown' (nothing removed; probabilities of each order given).
  Combine as one: for dates of ONE short-lived event, the combined curve comes from rice::as.one (the product of the calibrated
  probabilities). A Ward and Wilson chi-square test on the reservoir-corrected 14C ages is always run first (Model_options: Combine as
  one, threshold; default 0.05). A group that fails is flagged in red and in the warnings, but the combined distribution is still shown
  (the suck-in effect: for material that accumulated over a longer time the product is too narrow). If the dates share no probable age
  on the one-year grid there is no combined distribution (rice::as.one would still draw a curve, so the tool does its own check). rice::as.one
  always uses one curve and the normal error model, so for a group on different curves, or with the t error model, the exact product of
  the calibrated distributions is used instead and a warning says so. The column 'Combined curve from' shows which was used.
- DATE TOOLS, ROUND 3 (Contaminate, Muck, Push normal; checked against the real rice on 2026-10-13: results agreed). Sheets Tool_Contaminate, Tool_Muck, Tool_Push_normal and the Settings rows "Run tool Contaminate",
  "Run tool Muck", "Run tool Push normal". Results folders: Results\<CoreID>_contaminate_ / _muck_ / _push_normal_<date_time>\.
  Model_options are REQUIRED and nothing is assumed: Contaminate and Muck need monte_carlo (Yes/No); with Yes also iterations (a
  whole number, 100 or more) and seed (a whole number, or none = a different draw every time). With No, iterations and seed are
  ignored (a warning says so). Push normal needs draws (a whole number, 1000 or more) and seed. Row k uses seed + k - 1, so rows are
  independent but a run is repeatable. Contamination is entered as a PERCENT (0 to 100) and its error in percentage points.
  Contaminate: a true age and error, a contamination and a contaminant F14C (with error) -> the observed F14C and 14C age
  (observed F14C = (1 - f) x true F14C + f x contaminant F14C; F14C = exp(-age/8033)), the apparent shift, and a figure
  (F14C on the left axis, 14C age on the right).
  Muck: the reverse. An observed and a target age, and either the contaminant F14C (Solve for = contamination %) or the contamination
  (Solve for = contaminant F14C). With Monte Carlo the result is the median of the possible draws with a 95% interval, plus the number
  and share of draws kept (a draw is possible only for 0-100% contamination and F14C of 0 or more). A negative or impossible answer
  (for example a contaminant older than the target) is reported in Notes, not hidden. MK-4 in Example7 is that case on purpose.
  monte_carlo = No: rice 2.3.0's own no-Monte-Carlo mode is broken (contaminate returns no error; muck returns nothing or treats the
  percent as a fraction), so the tool uses the plain formula and first-order error propagation, and says so in Run_info.
  Other rice 2.3.0 workarounds: a contamination error of exactly 0 makes rice draw a single value and report error 0, so 0.0001
  percentage points is passed instead (Notes says so); a row with 0% contamination uses the plain formula.
  Push normal: the date columns are those of Tool_Calibrate (no Group), plus Shift mean (years, 0 or more), Shift SD (years, above 0)
  and Direction (older or younger). rice::push.normal draws random calendar ages from the calibrated date and adds ("older") or
  subtracts ("younger") a normal shift in calendar years. Results: ranges and weighted mean before, ranges after (with the share of
  probability in each), weighted mean, median and most probable year after, all in cal BP plus C.E./B.C.E.; Distributions has the
  before and after curves on a 1-year grid. rice 2.3.0 returns the curve on its own 512-point grid; the tool keeps that.
  Examples: the page's 'Date tools' example has all eleven tools (CT-1..4, MK-1..4, PN-1..2).
- DATE TOOLS, ROUND 4 (Reservoir, Sim date, howmuchC14; checked against the real rice on 2026-10-13: results agreed). Sheets Tool_Reservoir, Tool_Sim_date, Tool_howmuchC14 and the Settings rows "Run tool Reservoir",
  "Run tool Sim date", "Run tool howmuchC14". Results folders: Results\<CoreID>_reservoir_ / _sim_date_ / _howmuchc14_<date_time>\.
  Reservoir: the marine reservoir offset (delta R) around a site. One row per site: longitude (degrees east, west negative), latitude
  (degrees north), how many of the nearest shells to use, and optionally a feeding category (pick-list of the 16 categories in the data).
  The data are the marine reservoir database of calib.org/marine AS SHIPPED IN rice (data set 'shells', 2060 shells; a snapshot, not
  the live website). Shells without an error are left out first. The nearest shells are found by great-circle distance (the formula
  inside rice::find.shells, done in the tool because rice 2.3.0's find.shells reads the data from the global workspace and draws a map
  that can need extra packages). The weighted mean and error come from rice::shells.mean: the error is the LARGER of the weighted
  uncertainty and the weighted spread; both are listed. "Reservoir offset to enter" and "SD to enter" are the rounded values for
  Settings or Tool_Calibrate. Feeding: the tool applies ANY of the 16 categories exactly. (rice::find.shells itself only applies eight
  of them, suspension, unknown, carnivore, browser, deposit, scavenger, commensalism and omnivore, and quietly ignores the others, for
  example "filter".) Small categories can reach very far: "filter" has only 12 shells in the whole world, so ten of them can be 15,000 km
  away; the distance warning says so. Sheets: Reservoir, Shells_used (every shell, with distance, taxon, lab code and reference), Rows_used.
  The figure has a map and a delta R against distance plot per site (the map uses the R package 'maps' if it is installed, plain
  axes otherwise). NOT checked: which marine curve (Marine13 or Marine20) the database values refer to; check the entries at
  calib.org/marine before using a value with a curve. A warning appears when the farthest shell is more than 1000 km away.
  Sim date: simulated radiocarbon dates for a known calendar age (rice::sim.date), one row per batch: a true calendar age with its scale
  (cal BP, C.E., B.C.E., b2k), the number of dates (1 to 1000), the lab error in PER MIL of F14C (2 = 0.002), optionally a curve and a
  reservoir offset. Model_options REQUIRES seed (a whole number, or none); scatter, error_multiplier and curve_error are optional. rice has
  no seed argument, so the tool calls set.seed before each row (row k uses seed + k - 1). The first nine columns of the Simulated_dates
  sheet match the first columns of Tool_Calibrate, so they can be pasted there and calibrated. Batch_summary gives the expected 14C age
  (no scatter), the mean and spread of the simulated ages.
  howmuchC14: how many 14C atoms are left in the carbon of a sample (rice::howmuchC14), one row per sample: age and age type (cal BP,
  C.E., B.C.E., b2k, 14C BP or F14C), carbon weight (mg) and the AMS 12C current (microamps; rice assumes 25 for graphite, gas targets
  give a current 4 to 5 times lower). Results: F14C used, atoms left, the rate counted per second, and the minutes needed to count
  10,000 atoms (1% counting precision). A note appears when fewer than 10,000 (or 100) atoms are left. Losses inside the AMS are not
  included.
  Examples: the page's 'Date tools' example has all fourteen tools (four reservoir sites; SD-1..3; HM-1..4). The coordinates are approximate.
- Mac launcher not written yet.
- The text in Guide_draft is a placeholder.
