# Input workbook contract — v0.1 DRAFT (2026-10-12)

Status: draft layout, now read by the GUIsmores page and the R tools (the page and the R wrappers repeat the same checks). Built from the Phase 0 source reading and the Phase 1 decisions. Files: `GUIsmores_Input_TEMPLATE_v0.1.xlsx` and the example workbooks, in `GUIsmores\1_Input_Contract\`.

## Idea
One Excel workbook describes one core or site. The HTML GUI builds and checks it; the R launchers read it and call the packages. The workbook is the only interface between GUI and R.

## Sheets
| Sheet | Needed when | Contents |
|---|---|---|
| README | always | Column guide (in the workbook itself) |
| Settings | always | Key/value list: schema version, Core ID, depth unit and position, default curve, post-bomb curve, default reservoir offset and SD, interval probability, output depth range/step, Run Yes/No for each model, Pb-210 settings |
| Dates | clam, Bacon, rplum (its 14C dates) | One row per dated depth |
| Structure | optional | Hiatus, Boundary, Slump rows |
| Model_options | optional | Long-form list: Model, Parameter, Value, Unit, Notes (package argument names) |
| Pb210 | rplum | Depth, thickness, density, Pb-210 and SD, optional Ra-226 and SD |
| Strat | coffee (strat) | Position-ordered dates, undated levels, gaps (exact or normal) |
| Rings | coffee (rings) | Tree-ring dates with ring numbers |

Dates columns: Lab ID*, Depth*, Thickness, Age type*, Age*, Error*, d13C (per mil), Calibration curve, Reservoir offset (yr), Reservoir offset SD (yr), Include in model*, Reason if excluded, Material (pick-list: wood, charcoal, plant macrofossil, shell, bulk sediment, other), Material detail (free text), Notes, Calendar age as cal BP (calculated by the sheet; do not edit). (* required)
Age type: 14C BP, F14C, pMC, cal BP, b2k, C.E., B.C.E. Calendar anchors (core top, tephra, Pb-210/Cs-137 ages) are ordinary rows with a calendar age type. See "Time scales and present" below.

## Decisions built in (from Chad)
- Depth: unit (cm/mm) and position (top/mid/bottom) set in Settings; the tool converts to cm at the sample midpoint (the middle of the depth range the sample covers) and writes that into Run info.
- Age type is a per-date column.
- Reservoir offset: core-wide default in Settings, optional per-date override; Run info lists the value each date actually used.
- Curves: every rintcal curve (list in the workbook is draft; reconcile with rintcal at build time).

## Time scales and "present" (added 2026-10-12 at Chad's request)
Every date in every package is anchored to **present = 1950 C.E.** (calibration curves, Bacon, clam, rplum, coffee). 14C BP and cal BP both mean years before 1950 C.E. B.C.E./C.E. years and BP are different scales and are never treated as equal.

| Age type | Meaning | Conversion to cal BP (as in the rice package, default "no year 0") |
|---|---|---|
| 14C BP | radiocarbon age, years before 1950 C.E. (needs calibration) | not converted; calibrated with the chosen curve |
| F14C, pMC | radiocarbon activity (needs conversion to 14C BP, then calibration) | converted with rice's F14C/pMC converters |
| cal BP | calendar years before 1950 C.E. | none |
| b2k | calendar years before 2000 C.E. (ice-core convention) | cal BP = b2k - 50 |
| C.E. | calendar year C.E. | cal BP = 1950 - year (2018 C.E. = -68) |
| B.C.E. | calendar year B.C.E., entered as a positive number | cal BP = 1949 + number (1 B.C.E. = 1950 cal BP; 700 B.C.E. = 2649). The historical calendar has no year 0 |

How the tool handles it:
- Labels everywhere an age is entered say which scale it is on ("cal BP = years before 1950 C.E.").
- B.C.E., C.E. and b2k ages are converted by the tool, not by the user. The Dates and Strat sheets show the converted value in a calculated column so the conversion can be checked in Excel; the GUI does the same.
- Settings carries two fixed, read-only rows stating the reference year (1950 C.E.) and the B.C.E. convention (no year 0), so nothing is hidden.
- Run info records every conversion (for example "entered 2018 C.E., used -68 cal BP").
- Data referenced to any other year (2000 is the only one supported, as b2k) must be converted before entry or rejected with a message; the packages cannot take another reference year.
- Checked: the conversion formulas match the rice source (BCADtocalBP, b2ktocalBP). Sheet formulas were recalculated in LibreOffice: 2018 C.E. = -68, 700 B.C.E. = 2649, 1300 b2k = 1250 cal BP.

## Strict validation rules (draft; messages must name sheet, column letter and row, and say how to fix)
1. Schema version cell must match the software's version.
2. Required cells blank = error (never a silent default). Optional blanks use the documented default, which is written to Run info.
3. Depth, Thickness >= 0 numeric; Error > 0 (Bacon silently bumps 0 to 1 yr, so the GUI rejects 0 instead); Pb-210 activity, SD, density > 0.
4. Lab IDs unique within a sheet; no commas or quotation marks (Bacon strips them silently; we reject).
5. Dates must be in ascending depth order after conversion (warn if input order differs; the tool sorts and says so).
6. Age type vs value: 14C BP may be negative only with a post-bomb curve set; F14C >= 0 (warn above 3); pMC >= 0 (warn above 300); calendar types (cal BP, b2k, C.E., B.C.E.) must have a blank curve; B.C.E. must be positive; the converted cal BP value must be shown to the user.
7. Curve cell only on 14C-type rows; blank = Settings default; a marine curve with default reservoir offset 0 gives a visible warning, not an error.
8. Include = No requires a reason. Excluded rows are not passed to the model but stay on the plot.
9. clam takes one curve per run: if included 14C rows use different curves, or the file uses per-date reservoir SD, the clam wrapper must stop with a clear message (see mapping). Bacon, rplum and coffee accept per-date curves.
10. Pb-210: Ra-226 SD required whenever Ra-226 activity is filled; Ra-226 case must be 1 or 2 when Ra-226 data exist, and 0 when absent; sampling date required for rplum.
11. coffee Strat: positions strictly increasing; Date rows need age, age type and error; Gap (exact) rows need a length and no error; Gap (normal) rows need a mean length (Age) and a standard deviation (Error). coffee Rings: ring numbers strictly decreasing; youngest first.
12. A model set to Yes must have its sheets filled; a model set to No is ignored.

## Mapping to the packages (read from source; wrappers not written or tested)
| Package | What the wrapper writes | Notes found in the source |
|---|---|---|
| Bacon (rbacon 4.0.0) | CSV columns labID, age, error, depth, cc, dR, dSTD (also ta, tb, unused) | cc 0 = cal BP, 1 IntCal20, 2 Marine20, 3 SHCal20, 4 custom. Per-date cc, dR, dSTD supported natively. Prompts gated by ask/suggest. |
| clam (2.6.3) | CSV columns ID, C14_age, cal_BP, error, reservoir, depth, thickness | One calibration curve per run (cc is a function argument). Reservoir column is an offset only (subtracted from the 14C age; blank = 0; confirmed in the source): no per-date SD, and clam() has no core-wide delta.R argument, so the wrapper must write the offset into every 14C row and tell the user the SD is not used. |
| rplum (1.0.0) | Pb CSV: labID, depth, density, 210Pb, sd, thickness (+226Ra, sd) plus an extra settings column whose rows 1-3 are sampling date, n.supp, ra.case; optional 14C CSV labID, age, error, depth, cc | Prompts for ra.case if Ra data and no value given; wrapper must always pass explicit values. |
| coffee strat | CSV lab ID, age, error, position, cc | Topmost/youngest first, position increasing downward. cc 0-4 dates, 10 undated level, 11 exact gap (age column holds the gap length), 12 normal gap (age column = mean length, error column = standard deviation; read from coffee 0.4.3 source, added 2026-10-19). Gap codes 13 (gamma) and 14 (uniform) are NOT in v0.1: coffee 0.4.3 evaluates the gamma gap with a normal density (probable bug). |
| coffee rings | CSV lab ID, C-14 age, error, ring, cc | Rings counted from the inner ring (0) outward; file starts with the youngest (highest ring number) and ring numbers must decrease. |
| F14C, pMC rows | Converted to 14C BP by the wrapper (rice has F14CtoC14, pMCtoC14) | Function names seen in rice exports; behavior not tested. |
| Calendar rows (b2k, C.E., B.C.E.) | Converted to cal BP, then passed as cc = 0 | Formulas verified against the rice source (see above). |
| Older curve versions (IntCal13 etc.), post-bomb and regional curves | Expected via the packages' cc1/cc2/cc3 curve-name arguments and postbomb codes 1-5 | Not tested. Kure, Levin-Kromer_2004, Santos and monthly post-bomb versions may need custom-curve handling. |

## Fictional examples (all invented; Lab IDs start FICT-; crude 14C values, not real calibrations)
1. Example1_Lake_fictional.xlsx — cm, mid; IntCal20; a C.E. core-top anchor, a B.C.E. tephra anchor (700 B.C.E. = 2649 cal BP), one excluded reworked date, Model_options rows. For clam and Bacon.
2. Example2_Bay_marine_fictional.xlsx — mm, top, 10 mm thick samples; Marine20 default with reservoir offset 120 ± 40; two wood dates override to IntCal20 with offset 0; one hiatus, and a b2k ash anchor (1300 b2k = 1250 cal BP). Bacon accepts it; clam must refuse (mixed curves, per-date SD).
3. Example3_Pond_Pb210_fictional.xlsx — rplum: 20 Pb-210/Ra-226 rows (Bq/kg), sampling date 2018.5, Ra case 1, three deeper 14C dates.
4. Example4_Strat_and_Rings_fictional.xlsx — coffee: five dates, one undated level; six tree-ring dates at 20-ring spacing.
4b. Example4b_Strat_exact_gap_fictional.xlsx — coffee sequence with an undated level and an exact 150-year gap.
4c. Example4c_Strat_normal_gap_fictional.xlsx — the same sequence with a normal gap (mean 150, standard deviation 40 years).

## Decisions taken on the draft (Chad, 2026-10-12)
- A. Settings: keep the full sheet in the workbook; the GUI shows only the rows that apply (e.g. Pb-210 rows only when rplum = Yes).
- B. Excluded dates (Include = No): kept on the plot, visibly marked, and listed in the results table, so wrappers must draw them separately from the dates passed to the model.
- C. Calendar ages: wording always B.C.E./C.E. (not BC/AD). AMENDED later the same day: B.C.E. dates are no longer entered as cal BP; B.C.E., C.E. and b2k are separate age types converted by the tool (see "Time scales and present").
- D. coffee Strat and Rings are in v1 (not deferred). Gap types: exact and normal are in; gamma and uniform are not.
- E. Material: pick-list (wood, charcoal, plant macrofossil, shell, bulk sediment, other) plus a free-text Material detail column; the tool uses it for warnings (e.g. shell or bulk sediment with a terrestrial curve and no reservoir offset).

## Added 2026-10-12
- Optional Dates column **d13C (per mil)** (after Error): stable carbon isotope ratio of the dated material, per mil VPDB. Not used by any model; shown in the Date_summary results table (the column is left out of the table when no row has a value). Non-numbers are errors; values outside -60 to +10 give a warning. Added as an optional column, so older v0.1-draft workbooks still read; the schema label stays 0.1-draft until the draft is closed.
- The eleven example cores from the R packages (Example08 to Example18) are offered as examples on the GUI main page. Example7_Date_tools.xlsx uses five real dates from the clam example core.

## Not verified
Nothing here has been run. The workbooks were only read back with openpyxl and rendered once to check layout. The data-validation drop-downs were not tested in Excel.

## Added 2026-10-12 (later): date summary error model and 14C age basis
- Settings row "Date summary error model" (Normal or Student-t, required, template default Normal). Affects only the Date_summary table; Bacon always fits with its own Student-t model. Recorded in Run info.
- Settings row "14C age basis" (conventional or measured, required, template default conventional). conventional: 14C BP ages are used as entered (already corrected to d13C = -25 per mil). measured: each 14C BP age is corrected with its own d13C, age_corrected = age - 8033 x 2 x ln(0.975 / (1 + d13C/1000)); the error is unchanged; d13C is then required for those rows. F14C and pMC rows are taken as already corrected.
- Dates column "Age basis" (optional, after d13C): per-date override of the Settings row. 'measured' on a non-14C BP row is an error. Every correction is listed in Dates_used (Age basis used / source, Conversion applied) and Run info.
- The d13C column is no longer display-only: it drives the correction when the basis is measured.

## Added 2026-10-12 (later still): clam options
- Model_options rows for clam: type (REQUIRED, no default: 1 interpolation, 2 polynomial, 3 cubic spline, 4 smooth spline, 5 loess, or the names), smooth (polynomial degree for type 2, spar for type 4, span for type 5; not allowed for types 1 and 3; clam's own default is recorded if blank), its (whole number >= 100), seed (whole number >= 1; generated and recorded if blank). Other parameter names are rejected.
- clam refusals (limits of clam itself): more than one calibration curve among the 14C rows, any reservoir offset SD above 0, Boundary rows, loess with a Hiatus or with extrapolation, a Hiatus section with too few dates, dates entirely outside the calibration curve.
- The Settings row 'Date summary error model' is also passed to clam (Student-t -> calibt = c(3, 4)) so model and table agree.
