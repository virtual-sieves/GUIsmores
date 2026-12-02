"""Builds the v0.1 draft input workbook template and fictional example workbooks.
All example data are FICTIONAL. Run: python3 build_contract.py <outdir>
"""
import sys, os, random
from openpyxl import Workbook
from openpyxl.styles import Font, PatternFill, Alignment, Border, Side
from openpyxl.worksheet.datavalidation import DataValidation
from openpyxl.utils import get_column_letter

SCHEMA = "0.1-draft"
FONT = "Arial"
REQ_FILL = PatternFill("solid", fgColor="FFE699")   # required column header
OPT_FILL = PatternFill("solid", fgColor="D9D9D9")   # optional column header
KEY_FILL = PatternFill("solid", fgColor="DDEBF7")
EX_FILL = PatternFill("solid", fgColor="FFF2CC")
thin = Side(style="thin", color="999999")
BORDER = Border(left=thin, right=thin, top=thin, bottom=thin)

AGE_TYPES = ["14C BP", "F14C", "pMC", "cal BP", "b2k", "C.E.", "B.C.E."]
MATERIALS = ["wood", "charcoal", "plant macrofossil", "shell", "bulk sediment", "other"]
CURVES = ["IntCal20", "IntCal13", "IntCal09", "IntCal04", "IntCal98",
          "Marine20", "Marine13", "Marine09", "Marine04", "Marine98",
          "SHCal20", "SHCal13"]
FEEDING = ["algal grazer", "browser", "carnivore", "carnivore/scavenger", "commensalism", "deposit", "deposit/herbivore", "deposit/suspension", "filter", "herbivore", "migratory", "omnivore", "predator", "scavenger", "suspension", "unknown"]
POSTBOMB = ["none", "NH1", "NH2", "NH3", "SH1-2", "SH3", "Kure", "Levin-Kromer_2004", "Santos"]
YESNO = ["Yes", "No"]
AGE_BASIS = ["conventional", "measured"]

# ---- figure options (graph options). The R side (rgui_common.R: RGUI_FIG_*) repeats these values; test/figs_sync_test.R compares the two.
FIG_PRESETS = {
    "Default":           dict(main="#2171b5", accent="#cb181d", good="#006400", bad="#ff0000", pal=["#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e", "#e6ab02", "#a6761d", "#666666"], ramp=["#ffff00", "#ff0000"], bad_name="red"),
    "Color-blind safe": dict(main="#56B4E9", accent="#CC79A7", good="#0072B2", bad="#E69F00", pal=["#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00", "#F0E442", "#999999"], ramp=["#F7F7B8", "#0072B2"], bad_name="orange"),
    "RGB (screen)":      dict(main="#0000FF", accent="#FF0000", good="#00B000", bad="#FF0000", pal=["#0000FF", "#FF0000", "#00B000", "#FF8000", "#8000FF", "#00B0B0", "#B0B000", "#808080"], ramp=["#FFFFB0", "#0000FF"], bad_name="red"),
    "CMYK (print)":      dict(main="#00AEEF", accent="#EC008C", good="#0072BC", bad="#EC008C", pal=["#00AEEF", "#EC008C", "#8DC63F", "#F7941D", "#662D91", "#00A99D", "#C8B400", "#58595B"], ramp=["#FFF6A0", "#EC008C"], bad_name="magenta"),
    "Grayscale":         dict(main="#404040", accent="#8c8c8c", good="#101010", bad="#6e6e6e", pal=["#262626", "#8c8c8c", "#4d4d4d", "#b3b3b3", "#333333", "#9e9e9e", "#666666", "#c8c8c8"], ramp=["#f0f0f0", "#252525"], bad_name="mid-gray"),
}
FIG_BG = {"white": "#ffffff", "light gray": "#e6e6e6", "dark": "#1c1c1c", "transparent": "transparent"}
FIG_FONTS = ["sans", "serif", "mono"]
FIG_SIZES = {"Small": 0.85, "Normal": 1.0, "Large": 1.15, "Extra large": 1.3}
FIG_SHAPES = {"Standard": [1, 1], "Wide": [1.3, 0.85], "Square": [0.8, 1.2], "Tall": [0.7, 1.45]}
FIG_DPIS = ["150", "180", "300", "600"]
FIG_LEGENDS = ["in the plot", "under the plot", "none"]
FIG_TICKS = ["outside", "inside", "none"]
FIG_MINOR = ["No", "Yes"]
FIG_GRID = ["none", "light"]
FIG_NATIVE = ["show", "hide"]
FIG_ORIENT = ["depth on y, age on x", "age on y, depth on x"]
FIG_PANELS = ["none", "one per date", "one per date with model"]
FIG_LAYOUT = ["separate figure", "beside the age-depth plot", "both"]
FIG_AXKEYS = ["Figure age axis minimum (cal BP)", "Figure age axis maximum (cal BP)", "Figure age axis major tick interval (yr)", "Figure age axis minor tick interval (yr)",
              "Figure depth axis minimum (cm)", "Figure depth axis maximum (cm)", "Figure depth axis major tick interval (cm)", "Figure depth axis minor tick interval (cm)"]

DATES_COLS = [  # name, required, width, note
    ("Lab ID", True, 16, "Text. Unique within the sheet. No commas or quotation marks."),
    ("Depth", True, 10, "Number >= 0, in the depth unit and position chosen in Settings."),
    ("Thickness", False, 11, "How far the dated sample reaches in depth (the thickness of a sediment slice, or the depth range a large macrofossil covers), same unit as Depth. Optional when Depth position (Settings) is mid; required when it is top or bottom, because the tool needs it to find the middle of the sample. clam also uses it when samples are thicker than 1 cm."),
    ("Age type", True, 10, "One of: 14C BP, F14C, pMC, cal BP, b2k, C.E., B.C.E. BP means years before 1950 C.E.; b2k means years before 2000 C.E.; C.E. and B.C.E. are calendar years (enter B.C.E. as a positive number, e.g. 700 for 700 B.C.E.). The tool converts calendar scales to cal BP (see the last column)."),
    ("Age", True, 10, "The age value on the scale named by Age type. 14C BP and cal BP: years before 1950 C.E. b2k: years before 2000 C.E. C.E./B.C.E.: the calendar year."),
    ("Error", True, 10, "One standard deviation, > 0, same units as Age."),
    ("d13C (per mil)", False, 12, "Optional. Stable carbon isotope ratio of the dated material, in per mil (VPDB). Shown in the Date_summary results table. Also used to correct a 14C BP age for isotopic fractionation, but only when this row's Age basis is measured (see Age basis)."),
    ("Age basis", False, 14, "Only for 14C BP rows. conventional = the age is already corrected to -25 per mil (the usual lab-reported age): used as entered. measured = not yet corrected: the tool applies the correction using d13C, which is then required. Blank = the 14C age basis in Settings. Must be blank (or conventional) for F14C, pMC and calendar rows."),
    ("Calibration curve", False, 18, "Only for 14C-type rows (14C BP, F14C, pMC). Blank = the default curve in Settings. Must be blank for cal BP, b2k, C.E. and B.C.E. rows."),
    ("Reservoir offset (yr)", False, 14, "Optional per-date override of the core-wide value. Blank = use Settings value."),
    ("Reservoir offset SD (yr)", False, 14, "Optional per-date override of the core-wide value (>= 0). Blank = use Settings value."),
    ("Include in model", True, 11, "Yes or No. Required for every row."),
    ("Reason if excluded", False, 24, "Required when Include in model = No (e.g. reworked, contaminated)."),
    ("Material", False, 18, "Optional pick-list: wood, charcoal, plant macrofossil, shell, bulk sediment, other. Used for warnings (e.g. shell or bulk sediment with a terrestrial curve and no reservoir offset)."),
    ("Material detail", False, 22, "Free text; use it when Material = other, or for any extra detail."),
    ("Notes", False, 28, "Optional free text."),
    ("Calendar age as cal BP (calculated)", False, 18, "Calculated by the sheet, do not edit. Calendar-scale ages converted to cal BP (before 1950 C.E.): C.E.: 1950 - year; B.C.E.: 1949 + year (no year 0); b2k: age - 50. 14C-type rows stay blank here."),
]
STRUCT_COLS = [
    ("Type", True, 12, "One of: Hiatus, Boundary, Slump."),
    ("Depth", True, 10, "Depth of the hiatus or boundary; for Slump, the top of the slumped section."),
    ("Depth bottom", False, 12, "Slump only: bottom of the slumped section. Blank for Hiatus and Boundary."),
    ("Notes", False, 30, "Optional free text."),
]
PB_COLS = [
    ("Lab ID", True, 14, "Text. Unique."),
    ("Depth", True, 10, "Depth in Settings unit and position."),
    ("Thickness", True, 11, "Slice thickness, same unit as Depth."),
    ("Dry bulk density (g/cm3)", True, 14, "Dry sediment mass per volume of the slice, g/cm3 (a number above 0). If you only have mass depth (g/cm2): density = (mass depth at the bottom of the slice minus mass depth at its top) / slice thickness in cm. Example: a slice from 0.12 to 0.26 g/cm2 that is 1 cm thick has (0.26 - 0.12) / 1 = 0.14 g/cm3."),
    ("Pb-210 activity", True, 13, "Total Pb-210, in the unit chosen in Settings (Bq/kg)."),
    ("Pb-210 SD", True, 11, "One standard deviation, > 0."),
    ("Ra-226 activity", False, 13, "Optional; if used, fill for every row."),
    ("Ra-226 SD", False, 11, "Required when Ra-226 activity is filled."),
]
STRAT_COLS = [
    ("Lab ID", True, 16, "Text. Unique."),
    ("Position", True, 10, "Order down the sequence: topmost/youngest = lowest number, increasing downward (as coffee expects). It is an order number, not converted. Date rows sharing a position form a block of unknown order (not at the top or bottom, not beside a gap or an undated level)."),
    ("Row type", True, 15, "One of: Date, Undated level, Gap (exact), Gap (normal). The first and last row used must be Dates; an Undated level needs a Date above and below; a gap sits between two Dates. Gap (exact) forces them exactly that many years apart; Gap (normal) says the length is about the mean, give or take the standard deviation."),
    ("Age type", False, 10, "For Date rows: 14C BP, F14C, pMC, cal BP, b2k, C.E., B.C.E. Blank for the other row types."),
    ("Age", False, 10, "Date rows: the age. Gap (exact) rows: the gap length in years. Gap (normal) rows: the mean gap length in years."),
    ("Error", False, 10, "Date rows: 1 SD > 0. Gap (normal) rows: the standard deviation of the gap length in years (> 0). Blank for the other row types."),
    ("Calibration curve", False, 18, "14C-type Date rows only; blank = Settings default."),
    ("Include in model", True, 11, "Yes or No."),
    ("Reason if excluded", False, 24, "Required when No."),
    ("Notes", False, 28, "Optional."),
    ("Calendar age as cal BP (calculated)", False, 18, "Calculated by the sheet, do not edit. Calendar-scale ages converted to cal BP (before 1950 C.E.): C.E.: 1950 - year; B.C.E.: 1949 + year (no year 0); b2k: age - 50. 14C-type rows stay blank here."),
]
RINGS_COLS = [
    ("Lab ID", True, 16, "Text. Unique."),
    ("Ring number", True, 12, "Whole number: the tree ring counted from the innermost ring (0) outward. List the youngest (highest ring number) first; ring numbers must decrease down the sheet, each ring once. At least three rows."),
    ("Age type", True, 10, "14C BP, F14C, pMC (tree rings are normally 14C)."),
    ("Age", True, 10, "The age value."),
    ("Error", True, 10, "1 SD > 0."),
    ("Calibration curve", False, 18, "Blank = Settings default."),
    ("Include in model", True, 11, "Yes or No."),
    ("Reason if excluded", False, 24, "Required when No."),
    ("Notes", False, 28, "Optional."),
]

TOOL_CAL_COLS = [
    ("Lab ID", True, 16, "Text. Unique within the sheet. No commas or quotation marks."),
    ("Age type", True, 10, "14C BP, F14C or pMC (calendar ages are not calibrated; use Tool_Convert for calendar scales)."),
    ("Age", True, 10, "The age value on the scale named by Age type."),
    ("Error", True, 10, "One standard deviation, > 0, same units as Age."),
    ("d13C (per mil)", False, 12, "Optional. Shown in the Date_summary table; used to correct a 14C BP age only when its age basis is measured (see Age basis)."),
    ("Age basis", False, 14, "Only for 14C BP rows. conventional = already corrected to -25 per mil: used as entered. measured = the tool corrects it using d13C (required then). Blank = the Settings value."),
    ("Calibration curve", False, 18, "Blank = the default curve in Settings."),
    ("Reservoir offset (yr)", False, 14, "Optional per-date override of the Settings value. Blank = use the Settings value."),
    ("Reservoir offset SD (yr)", False, 14, "Optional per-date override (>= 0). Blank = use the Settings value."),
    ("Material", False, 18, "Optional pick-list: wood, charcoal, plant macrofossil, shell, bulk sediment, other. Used for warnings."),
    ("Notes", False, 28, "Optional free text."),
]
_GROUP_COL = ("Group", True, 18, "Rows with the same Group name are analyzed together as one comparison.")
def _tool_cols(group=True, extra=()):
    cols = [c for c in TOOL_CAL_COLS if c[0] != "Notes"]
    return ([_GROUP_COL] if group else []) + cols + list(extra) + [c for c in TOOL_CAL_COLS if c[0] == "Notes"]
TOOL_OVERLAP_COLS = _tool_cols()
TOOL_COMBINE_COLS = _tool_cols()
TOOL_SPAN_COLS = _tool_cols(extra=[("Order", True, 20, "Required on the FIRST row of each group: 'first row is older' (negative spans, where the second date would be older, are removed) or 'order unknown' (nothing is removed; the span can be negative). The second row: blank or the same.")])
TOOL_OLDYOUNG_COLS = _tool_cols(group=False, extra=[("Year of interest", True, 14, "The calendar year you want the probability for (number)."),
                                                    ("Year scale", True, 12, "cal BP, C.E., B.C.E. (positive number, no year 0) or b2k.")])
TOOL_CONTAM_COLS = [
    ("Lab ID", True, 16, "Any text label, unique within the sheet."),
    ("True age (14C BP)", True, 16, "The age the sample really has, in 14C years BP (can be negative for a post-bomb sample)."),
    ("True error (14C yr)", True, 16, "1 standard deviation of the true age in 14C years, 0 or more. Enter 0 for none."),
    ("Contamination (%)", True, 16, "How much of the carbon is contamination, as a PERCENT from 0 to 100 (5 means 5%, not 0.05)."),
    ("Contamination error (% points)", True, 18, "1 standard deviation of the contamination in percentage points, 0 or more. Enter 0 for none. With Monte Carlo and a value above 0 the contamination must be above 0 and below 100."),
    ("F14C of contaminant", True, 16, "F14C of the contaminating carbon: 1 = modern carbon, 0 = carbon with no 14C, or a value in between (0 or more)."),
    ("F14C error of contaminant", True, 18, "1 standard deviation of the contaminant's F14C, 0 or more. Enter 0 for none."),
    ("Notes", False, 28, "Optional free text."),
]
TOOL_MUCK_COLS = [
    ("Lab ID", True, 16, "Any text label, unique within the sheet."),
    ("Observed age (14C BP)", True, 18, "The 14C age that was measured, in 14C years BP."),
    ("Observed error (14C yr)", True, 18, "1 standard deviation of the observed age in 14C years, 0 or more. Enter 0 for none."),
    ("Target age (14C BP)", True, 18, "The 14C age the sample is believed to really have, in 14C years BP."),
    ("Target error (14C yr)", True, 18, "1 standard deviation of the target age in 14C years, 0 or more. Enter 0 for none."),
    ("Solve for", True, 18, "contamination % = how much contaminant (of the F14C you give) turns the target age into the observed age; fill 'F14C of contaminant' and its error, leave the two contamination columns blank. contaminant F14C = what F14C the contaminant needs if the contamination is the percent you give; fill 'Contamination (%)' and its error, leave the two F14C columns blank."),
    ("F14C of contaminant", False, 16, "Needed when Solve for = contamination %: 1 = modern carbon, 0 = carbon with no 14C, or in between (0 or more). Blank otherwise."),
    ("F14C error of contaminant", False, 18, "Needed when Solve for = contamination %: 1 sd, 0 or more (0 for none). Blank otherwise."),
    ("Contamination (%)", False, 16, "Needed when Solve for = contaminant F14C: a PERCENT above 0 and up to 100 (10 means 10%). Blank otherwise."),
    ("Contamination error (% points)", False, 18, "Needed when Solve for = contaminant F14C: 1 sd in percentage points, 0 or more (0 for none). Blank otherwise."),
    ("Notes", False, 28, "Optional free text."),
]
TOOL_PUSH_COLS = _tool_cols(group=False, extra=[("Shift mean (years)", True, 14, "Average shift in calendar years, 0 or more. Which way it moves the date is set in Direction."),
                                                ("Shift SD (years)", True, 14, "1 standard deviation of the shift in calendar years, above 0."),
                                                ("Direction", True, 12, "older = the date is pushed to older calendar ages (shift added); younger = pushed to younger ages (shift subtracted). For an old-wood offset the event is younger than the wood, so choose younger.")])
TOOL_RESERVOIR_COLS = [
    ("Site ID", True, 16, "Any text label, unique within the sheet."),
    ("Longitude (degrees east)", True, 16, "Decimal degrees, east positive and west negative, from -180 to 180 (for example -77.9 for Wilmington, NC)."),
    ("Latitude (degrees north)", True, 16, "Decimal degrees, north positive and south negative, from -90 to 90 (for example 34.2)."),
    ("Nearest shells", True, 14, "How many of the nearest shells in the database to use, a whole number of 2 or more (for example 25)."),
    ("Feeding", False, 18, "Optional pick-list of the shells' feeding categories in the database. Blank = all shells. Shells with no usable error are always left out. Number of shells per category in rice 2.3.0 (before that): suspension 1283, unknown 293, deposit 178, carnivore 87, migratory 86, browser 54, herbivore 29, predator 22, filter 12, deposit/suspension 5, carnivore/scavenger 4, algal grazer 2, deposit/herbivore 2, commensalism 1, omnivore 1, scavenger 1. A small category may reach very far (see the distance warning)."),
    ("Notes", False, 28, "Optional free text."),
]
TOOL_SIMDATE_COLS = [
    ("Lab ID", True, 16, "Any text label, unique within the sheet. Used as the name of the simulated batch."),
    ("True calendar age", True, 16, "The calendar age the sample really has, on the scale named in Age scale."),
    ("Age scale", True, 12, "cal BP, C.E., B.C.E. (positive number, no year 0) or b2k."),
    ("Number of dates", True, 12, "How many dates to simulate at this age: a whole number from 1 to 1000. Each batch becomes a set of rows you can paste into Tool_Calibrate."),
    ("Lab error (per mil of F14C)", True, 18, "The laboratory's 1 standard deviation on the F14C scale, in PER MIL (2 means 0.002 of F14C, a typical AMS value). Above 0."),
    ("Calibration curve", False, 18, "Blank = the default curve in Settings."),
    ("Reservoir offset (yr)", False, 14, "Optional override of the Settings value. Blank = use the Settings value."),
    ("Reservoir offset SD (yr)", False, 14, "Optional override (>= 0). Blank = use the Settings value."),
    ("Notes", False, 28, "Optional free text."),
]
TOOL_HOWMUCH_COLS = [
    ("Lab ID", True, 16, "Any text label, unique within the sheet."),
    ("Age", True, 12, "The age of the sample, on the scale named in Age type."),
    ("Age type", True, 12, "cal BP, C.E., B.C.E., b2k (the curve gives the 14C age), or 14C BP, or F14C."),
    ("Calibration curve", False, 18, "Only for the calendar scales. Blank = the default curve in Settings."),
    ("Carbon weight (mg)", True, 14, "The weight of CARBON in the target, in mg, above 0 (a typical radiocarbon target holds about 1 mg of carbon)."),
    ("AMS 12C current (microamps)", True, 18, "The 12C beam current of the AMS in microamperes, above 0. rice assumes 25 for a graphite target; gas targets give a current 4 to 5 times lower."),
    ("Notes", False, 28, "Optional free text."),
]
TOOL_CONV_COLS = [
    ("Row ID", True, 16, "Any text label, unique within the sheet."),
    ("Value", True, 12, "The number to convert, on the scale named in From scale."),
    ("Error", False, 10, "Optional 1 standard deviation, same scale as Value. Blank = convert the value only. Not used by the two curve-based To scales."),
    ("From scale", True, 12, "14C BP, F14C, pMC, D14C, cal BP, C.E., B.C.E. (positive number) or b2k (years before 2000 C.E.). BP means years before 1950 C.E."),
    ("To scale", True, 22, "Any From scale of the same kind (14C BP, F14C, pMC and D14C convert among themselves; cal BP, C.E., B.C.E. and b2k among themselves), or: 14C age on the curve (calendar age to the calibration curve's 14C age), or cal BP (curve intercept) (14C age to every calendar age where the curve crosses it; not calibration, illustration only)."),
    ("Calendar age for D14C (cal BP)", False, 16, "Required for any row that converts to or from D14C: the sample's calendar age in cal BP (negative after 1950 C.E.)."),
    ("Calibration curve", False, 18, "Only for the two curve-based To scales. Blank = the default curve in Settings."),
    ("Notes", False, 28, "Optional free text."),
]
TOOL_POOL_COLS = [
    ("Group", True, 16, "Rows with the same Group name are combined. Use one group per sample (replicate measurements of the SAME sample only)."),
    ("Lab ID", True, 16, "Text. Unique within its group."),
    ("Age", True, 10, "Radiocarbon age in 14C BP."),
    ("Error", True, 10, "One standard deviation, > 0."),
    ("Include", False, 10, "Yes or No. Blank = Yes."),
    ("Reason if excluded", False, 24, "Required when Include = No (for example: failed pretreatment)."),
    ("Notes", False, 28, "Optional free text."),
]
from option_defs import OPTION_DEFS, MODEL_NAMES, OPT_COL_NOTES
OPT_COLS = [("Model", True, 14, OPT_COL_NOTES["Model"]), ("Parameter", True, 18, OPT_COL_NOTES["Parameter"]), ("Value", True, 12, OPT_COL_NOTES["Value"]),
            ("Unit", False, 14, OPT_COL_NOTES["Unit"]), ("Notes", False, 60, OPT_COL_NOTES["Notes"])]

def style_header(ws, cols, row=1):
    for j, (name, req, width, note) in enumerate(cols, start=1):
        c = ws.cell(row=row, column=j, value=name)
        c.font = Font(name=FONT, bold=True, size=10)
        c.fill = REQ_FILL if req else OPT_FILL
        c.alignment = Alignment(wrap_text=True, vertical="center", horizontal="center")
        c.border = BORDER
        ws.column_dimensions[get_column_letter(j)].width = max(width, 10)
    ws.row_dimensions[row].height = 32
    ws.freeze_panes = ws.cell(row=row + 1, column=1)

def fill_rows(ws, rows, start=2):
    for i, r in enumerate(rows, start=start):
        for j, v in enumerate(r, start=1):
            c = ws.cell(row=i, column=j, value=v)
            c.font = Font(name=FONT, size=10)
            c.border = BORDER

def add_list_validation(ws, col_letter, values, first=2, last=500, msg=None):
    dv = DataValidation(type="list", formula1='"' + ",".join(values) + '"', allow_blank=True,
                        showErrorMessage=True, errorTitle="Not an allowed value",
                        error=msg or ("Choose one of: " + ", ".join(values)))
    ws.add_data_validation(dv)
    dv.add(f"{col_letter}{first}:{col_letter}{last}")

def add_calc_column(ws, cols, age_type_col, age_col, last=201):
    calc_letter = col_letter(cols, "Calendar age as cal BP (calculated)")
    t, a = age_type_col, age_col
    for r in range(2, last + 1):
        f = (f'=IF(OR({t}{r}="",{a}{r}=""),"",IF({t}{r}="C.E.",1950-{a}{r},IF({t}{r}="B.C.E.",1949+{a}{r},'
             f'IF({t}{r}="b2k",{a}{r}-50,IF({t}{r}="cal BP",{a}{r},"")))))')
        c = ws[f"{calc_letter}{r}"]
        c.value = f
        c.font = Font(name=FONT, size=10, italic=True, color="595959")
        c.fill = PatternFill("solid", fgColor="EDEDED")
        c.border = BORDER

def col_letter(cols, name):
    return get_column_letter([c[0] for c in cols].index(name) + 1)

def readme_sheet(wb, title, intro_lines, sheets_info):
    ws = wb.active
    ws.title = "README"
    ws.column_dimensions["A"].width = 26
    ws.column_dimensions["B"].width = 110
    r = 1
    ws.cell(row=r, column=1, value=title).font = Font(name=FONT, bold=True, size=14); r += 1
    ws.cell(row=r, column=1, value=f"Schema version {SCHEMA}  |  DRAFT for review. Not yet used by any software.").font = Font(name=FONT, italic=True, size=10); r += 2
    for line in intro_lines:
        c = ws.cell(row=r, column=1, value=line); c.font = Font(name=FONT, size=10)
        ws.merge_cells(start_row=r, start_column=1, end_row=r, end_column=2)
        c.alignment = Alignment(wrap_text=True, vertical="top")
        ws.row_dimensions[r].height = 15 * (1 + len(line) // 130)
        r += 1
    r += 1
    ws.cell(row=r, column=1, value="Header colors").font = Font(name=FONT, bold=True, size=10)
    a = ws.cell(row=r, column=2, value="Yellow header = required column.  Gray header = optional column."); a.font = Font(name=FONT, size=10); r += 2
    for sname, cols, text in sheets_info:
        ws.cell(row=r, column=1, value=sname).font = Font(name=FONT, bold=True, size=11)
        t = ws.cell(row=r, column=2, value=text); t.font = Font(name=FONT, size=10); t.alignment = Alignment(wrap_text=True, vertical="top")
        ws.row_dimensions[r].height = 15 * (1 + len(text) // 105)
        r += 1
        for name, req, width, note in cols:
            ws.cell(row=r, column=1, value=("  " + name + (" *" if req else ""))).font = Font(name=FONT, size=9)
            n = ws.cell(row=r, column=2, value=note); n.font = Font(name=FONT, size=9); n.alignment = Alignment(wrap_text=True, vertical="top")
            r += 1
        r += 1
    ws.cell(row=r, column=1, value="* = required").font = Font(name=FONT, italic=True, size=9)

def settings_sheet(wb, items):
    ws = wb.create_sheet("Settings")
    hdr = [("Setting", True, 34, ""), ("Value", True, 26, ""), ("Allowed values / unit", False, 46, ""), ("Notes", False, 70, "")]
    style_header(ws, hdr)
    for i, (k, v, allowed, note) in enumerate(items, start=2):
        for j, val in enumerate((k, v, allowed, note), start=1):
            c = ws.cell(row=i, column=j, value=val)
            c.font = Font(name=FONT, size=10, bold=(j == 1))
            c.border = BORDER
            c.alignment = Alignment(wrap_text=True, vertical="top")
        ws.cell(row=i, column=2).fill = EX_FILL
    ws.freeze_panes = "A2"
    return ws

def settings_items(core_id, core_name, depth_unit, depth_pos, curve, postbomb, dr, drsd, runs, pb=None, prob=0.95, dmin=None, dmax=None, dby=None):
    items = [
        ("Schema version", SCHEMA, "text", "Do not edit. Software checks this value."),
        ("Core ID", core_id, "letters, digits, underscore; no spaces", "Used for folder and file names (the R packages need a folder-safe name)."),
        ("Core name", core_name, "free text", "Shown in titles. Fictional examples say so here."),
        ("Depth unit", depth_unit, "cm or mm", "Required. Applies to every depth in this workbook."),
        ("Depth position", depth_pos, "top, mid, bottom", "Required. Where in each dated sample the Depth you typed was measured: at the top edge, the middle (mid) or the bottom edge of the depth range the sample covers. A sample can be a slice of sediment or a large macrofossil that stretches across several depths. If you have a single depth per date and are not sure, mid is the usual choice. The tool converts to cm at the middle of the sample and writes the conversion into Run info."),
        ("Default calibration curve", curve, ", ".join(CURVES), "Used for 14C-type rows whose own curve cell is blank. Required if any 14C-type row exists."),
        ("Post-bomb curve", postbomb, ", ".join(POSTBOMB), "Required. Use none only if no age is younger than 1950 C.E. (a negative 14C age needs one)."),
        ("Default reservoir offset (yr)", dr, "number, years", "Required (enter 0 for none). Per-date overrides go in the Dates sheet."),
        ("Default reservoir offset SD (yr)", drsd, "number >= 0, years", "Required (enter 0 for none)."),
        ("Reference year for BP (fixed)", "1950 C.E.", "fixed in this version", "Do not edit. cal BP and 14C BP are years before 1950 C.E. in every calculation (the calibration curves and packages use 1950). Data referenced to 2000 C.E. (b2k) must use Age type b2k."),
        ("B.C.E. year convention (fixed)", "no year 0", "fixed in this version", "Do not edit. 1 B.C.E. = 1950 cal BP and 1 C.E. = 1949 cal BP (the historical calendar has no year 0), as in the rice package default."),
        ("Confidence interval (probability)", prob, "number between 0 and 1", "Required. 0.95 = 95% intervals."),
        ("14C age basis", "conventional", "conventional or measured", "Required. conventional = 14C BP ages are already corrected for isotopic fractionation to d13C = -25 per mil (what labs usually report as the conventional age): used as entered. measured = ages are not corrected: the tool corrects each 14C BP age using its d13C (Dates sheet, required then): age_corrected = age - 8033 x 2 x ln(0.975 / (1 + d13C/1000)), about 16 yr per per mil away from -25; the error is unchanged. Use the d13C measured on the sample by IRMS, not the AMS value. F14C and pMC rows are taken as already corrected. Per-date override: Age basis column in Dates. Every correction is written into Run info and Dates_used."),
        ("Date summary error model", "Normal", "Normal or Student-t", "Required. How the Date_summary table calibrates each date. Normal = Gaussian 14C error, as CALIB, OxCal and clam (use this to compare with published tables). Student-t = the heavier-tailed error model Bacon itself uses (a=3, b=4). For Bacon this only changes the summary table (Bacon always fits with its own Student-t model). For clam and coffee the same choice is also passed to the model, so the model and the table agree. Written into Run info."),
        ("Age model output depth minimum", dmin, "number (in your Depth unit), or blank", "Blank = shallowest dated depth for Bacon and clam; 0 (the core surface) for rplum, where the Pb-210 sampling date is fixed at the surface. Stated in Run info. This is the depth range of the age table, not the graph axes (those are in the Figure settings)."),
        ("Age model output depth maximum", dmax, "number (in your Depth unit), or blank", "Blank = deepest dated depth (stated in Run info). To get ages down to the bottom of the core, type the core's bottom depth."),
        ("Age model output depth step", dby, "number > 0 (in your Depth unit), or blank", "Blank = 1 cm (stated in Run info)."),
    ]
    for name in ["clam", "Bacon", "rplum", "coffee (strat)", "coffee (rings)"]:
        items.append((f"Run {name}", runs.get(name, "No"), "Yes or No", "Required. A Yes needs the matching sheet(s) filled."))
    for name in ["tool Calibrate", "tool Convert", "tool Pool", "tool Weighted mean", "tool Overlap", "tool Older or younger", "tool Time span", "tool Combine as one", "tool Contaminate", "tool Muck", "tool Push normal", "tool Reservoir", "tool Sim date", "tool howmuchC14"]:
        items.append((f"Run {name}", runs.get(name, "No"), "Yes or No", "Required. A date tool: a Yes needs the matching Tool_ sheet filled (Tool_Calibrate, Tool_Convert, Tool_Pool, Tool_Weighted_mean, Tool_Overlap, Tool_Older_younger, Tool_Time_span, Tool_Combine, Tool_Contaminate, Tool_Muck, Tool_Push_normal, Tool_Reservoir, Tool_Sim_date, Tool_howmuchC14)."))
    pb = pb or {}
    items += [
        ("Pb-210 sampling date (C.E.)", pb.get("date"), "decimal year, e.g. 2018.5", "Required if Run rplum = Yes. The date the core was collected as a decimal year. If you only know the year, a mid-year value such as 2022.5 is a reasonable choice; the value used is written to Run info."),
        ("Pb-210 activity unit", pb.get("unit", "Bq/kg") if pb else None, "Bq/kg", "Required if Run rplum = Yes. Bq/kg is the only unit this version accepts; convert other units first."),
        ("Pb-210 tail points for supported activity", pb.get("nsupp"), "whole number, or blank", "Blank = rplum estimates it from the deepest points; the choice is recorded in Run info."),
        ("Supported Pb-210 (Bq/kg)", pb.get("sup"), "number > 0, or blank", "Optional. Use this when you already know the supported Pb-210 (the part that is not from fallout), for example from a Ra-226 measurement on a few deep samples, and it is the same for the whole core. Enter it in Bq/kg and also fill the next row (its SD) and set Ra-226 case to 2. The tool then uses this one value as the Ra-226 (supported Pb-210) of every slice; your Pb210 sheet is not changed, and the value is written to Run info. Leave the Ra-226 columns of the Pb210 sheet blank when you use this (use one place or the other). Leave blank to use the deepest points of the profile (Ra-226 case 0) or a Ra-226 value on every slice (Ra-226 columns)."),
        ("Supported Pb-210 SD (Bq/kg)", pb.get("supsd"), "number > 0, or blank", "Required when the row above is filled: the 1 standard deviation of the supported Pb-210, in Bq/kg."),
        ("Ra-226 case", pb.get("racase"), "0 or 2", "Where the supported Pb-210 (the part that is not from fallout) comes from. 0 = from the deepest points of this Pb-210 profile (no Ra-226 data; the tail-points row says how many points). 2 = from a Ra-226 value on every slice: either fill the Ra-226 columns of the Pb210 sheet on every row, or give one known value in the two 'Supported Pb-210' rows above (slower than 0). 1 is not available in this version. Required if Run rplum = Yes; must be 2 when Ra-226 data or a supported value are given."),
    ]
    fignote = " Optional: if this row is missing the default is used; the values used are written to Run info."
    items += [
        ("Figure color preset", "Default", ", ".join(FIG_PRESETS), "Colors of every figure. Default = blue, green and red as in earlier versions. Color-blind safe = the Okabe-Ito colors, with blue for included dates and orange for excluded ones (no red or green anywhere; distinguishable with the common kinds of color-blindness). Grayscale = for black-and-white printing. RGB (screen) = pure screen primaries (blue, red, green; vivid, for slides and monitors). CMYK (print) = the colors of the process inks (cyan, magenta, with a blue and a green) written as their on-screen RGB equivalents; the files are still RGB, so a print shop converts them." + fignote),
        ("Figure main color", None, "#RRGGBB, or blank", "Overrides the preset's main color (the principal series: model bands, posterior fills, points). Blank = the preset's color. Example: #2171b5." + fignote),
        ("Figure accent color", None, "#RRGGBB, or blank", "Overrides the preset's accent color (the second series: for example the 'older than' side of a date). Blank = the preset's color. The colors that carry meaning (excluded dates, probability ranges) come from the preset and are not changed here." + fignote),
        ("Figure background", "white", ", ".join(FIG_BG), "Background of the figure. Text and lines change color to stay readable. transparent = no background in the PDF and in the PNG (useful on slides); the text is dark." + fignote),
        ("Figure font", "sans", ", ".join(FIG_FONTS), "sans (Helvetica/Arial), serif (Times) or mono (Courier). The PDF uses the standard PDF fonts; the PNG uses the computer's matching font." + fignote),
        ("Figure text size", "Normal", ", ".join(FIG_SIZES), "Scales every piece of text in the figure: Small x0.85, Normal x1, Large x1.15, Extra large x1.3. Long titles and labels are shrunk automatically if they would run off the figure." + fignote),
        ("Figure shape", "Standard", ", ".join(FIG_SHAPES), "Width and height relative to each figure's standard size: Standard 1 x 1; Wide 1.3 x 0.85; Square 0.8 x 1.2; Tall 0.7 x 1.45." + fignote),
        ("Figure width (cm)", None, "number (cm), or blank", "Width of every figure the tool draws, in centimeters (for example 8.4 for one journal column, 17.5 for a full page; check your journal's author guidelines). Blank = each figure's standard size. The height follows, so the shape you chose stays; a legend moved under the plot adds its strip below. Text is scaled with the square root of the width ratio (a figure half as wide gets text about 70% as large; a 12 cm figure carries about 8 pt text), and Figure text size applies on top of that; a narrow figure still looks more crowded, so try Figure text size = Small below about 10 cm. Allowed from 6 to 100 cm. Not applied to the packages' own figures (the Bacon and rplum native figure, the clam and coffee native figures)." + fignote),
        ("Figure resolution (dpi)", "180", ", ".join(FIG_DPIS), "Dots per inch of the PNG (the PDF is vector and has no resolution). 180 = as in earlier versions; 300 for print; 600 makes large files." + fignote),
        ("Figure legend", "in the plot", ", ".join(FIG_LEGENDS), "in the plot = each figure's own layout (the date-tool figures keep their legend in a strip under the panels). under the plot = the age-depth model legends move into a strip under the figure. none = no legend." + fignote),
        ("Figure age-depth axes", "depth on y, age on x", ", ".join(FIG_ORIENT), "Which variable goes on which axis of the age-depth figures this tool draws (Bacon, clam, rplum and coffee strat summary figures). depth on y, age on x = depth down the vertical axis (0 at the top), age left to right (the usual way). age on y, depth on x = age up the vertical axis, depth (or position) left to right. Not applied to the packages' own figures, and the date-panels layout 'beside the age-depth plot' needs the usual way (it is skipped, with a warning, when age is on y)." + fignote),
        ("Figure tick marks", "outside", ", ".join(FIG_TICKS), "Direction of the tick marks on the age-depth figures and on the date-tool figures with an age axis (Calibrate, Pool, Combine as one, Overlap, Older or younger, Time span, Push normal, Sim date): outside the plot (as before), inside, or none (labels stay)." + fignote),
        ("Figure minor tick marks", "No", ", ".join(FIG_MINOR), "Yes = draw unlabeled minor ticks: halfway between the labeled ones, or at the minor tick interval typed in the minor tick interval rows of the age and depth axes (same figures as Figure tick marks; not drawn when tick marks = none)." + fignote),
        ("Figure grid lines", "none", ", ".join(FIG_GRID), "light = faint grid lines at the labeled ticks of the same figures as Figure tick marks, drawn behind the data." + fignote),
        ("Figure age axis minimum (cal BP)", None, "number, or blank", "Left end of the age axis (cal BP, years before 1950 C.E.) of the age-depth figures (Bacon, clam, rplum, coffee strat) and the cal BP figures of the date tools (Calibrate, Combine as one, Overlap, Older or younger, Push normal; every panel gets the same limits). Not used by Pool and Sim date (14C BP) or Time span (years). Blank = automatic, from the data. A value that cuts off data is allowed and is noted in Run info." + fignote),
        ("Figure age axis maximum (cal BP)", None, "number, or blank", "Right end of the age axis (cal BP) of the same figures as the minimum. Blank = automatic. Must be greater than the minimum." + fignote),
        ("Figure age axis major tick interval (yr)", None, "number > 0, or blank", "Distance between the labeled (major) ticks on the age axis, in years (for example 500). Blank = automatic ticks. The first tick is the first multiple of the interval inside the axis. Same figures as the minimum (cal BP axes only)." + fignote),
        ("Figure age axis minor tick interval (yr)", None, "number > 0, or blank", "Distance between the unlabeled (minor) ticks on the age axis, in years (for example 100). Blank = automatic: halfway between the labeled ticks. Used only when Figure minor tick marks = Yes. Same figures as the minimum (cal BP axes only)." + fignote),
        ("Figure depth axis minimum (cm)", None, "number, or blank", "Top end of the depth axis, in cm (0 = the core top; depth runs downward). Applies to the Bacon, clam and rplum age-depth figures. The coffee strat figure's position axis is not changed (its positions are as entered). Blank = automatic." + fignote),
        ("Figure depth axis maximum (cm)", None, "number, or blank", "Bottom end of the depth axis, in cm. Blank = automatic. Must be greater than the minimum." + fignote),
        ("Figure depth axis major tick interval (cm)", None, "number > 0, or blank", "Distance between the labeled (major) ticks on the depth axis, in cm (for example 25). Blank = automatic ticks." + fignote),
        ("Figure depth axis minor tick interval (cm)", None, "number > 0, or blank", "Distance between the unlabeled (minor) ticks on the depth axis, in cm (for example 5). Blank = automatic: halfway between the labeled ticks. Used only when Figure minor tick marks = Yes." + fignote),
        ("Figure native date distributions", "show", ", ".join(FIG_NATIVE), "Bacon and rplum age-depth figures only. show = the package's own figure keeps the calibrated-date distributions drawn on it (as before). hide = the distributions are not drawn there, which helps when a long core makes them needle-like; the model's gray-scale age-depth envelope, the best-age line and the axes stay. The clam figure draws no distributions of its own. Pair it with Figure date panels to still see every date's distribution." + fignote),
        ("Figure date panels", "none", ", ".join(FIG_PANELS), "Bacon, clam and rplum. none = no extra figure. one per date = an extra figure (files ending _date_panels) with one panel per date, each on its own age axis, so no distribution is squeezed: the calibrated distribution, its 95% range bar and its weighted mean; excluded dates are drawn in the excluded color. one per date with model = the same, with the model's own age estimate at that date's depth added to each panel (Bacon and rplum: the model's age distribution at that depth; clam: its 95% interval and best age). More than 8 dates are split over several files (_p1, _p2, ...). If Figure age axis minimum or maximum is typed, the same limits are applied to every panel (which shares the axis again, so the distributions can look narrow again): leave those blank to keep each panel on its own axis." + fignote),
        ("Figure date panels layout", "separate figure", ", ".join(FIG_LAYOUT), "Only used when Figure date panels is not none. separate figure = the panels in their own figure (files ending _date_panels). beside the age-depth plot = one wide figure (files ending _age_depth_with_date_panels): the age-depth figure on the left and a column of panels on the right, each panel as near its date's depth as the others allow, joined to the date on the curve by a thin dotted line (dates close together in depth are spread apart; the line still marks the true depth). More than 12 dates are split by depth over several figures. both = both kinds of file." + fignote),
    ]
    return items

def add_settings_validations(ws):
    def dv(row_label_first, values):
        pass
    # find rows by label
    for row in range(2, ws.max_row + 1):
        label = ws.cell(row=row, column=1).value
        lists = {
            "Depth unit": ["cm", "mm"], "Depth position": ["top", "mid", "bottom"],
            "Default calibration curve": CURVES, "Post-bomb curve": POSTBOMB, "Date summary error model": ["Normal", "Student-t"], "14C age basis": AGE_BASIS,
            "Figure color preset": list(FIG_PRESETS), "Figure background": list(FIG_BG), "Figure font": FIG_FONTS, "Figure text size": list(FIG_SIZES),
            "Figure shape": list(FIG_SHAPES), "Figure resolution (dpi)": FIG_DPIS, "Figure legend": FIG_LEGENDS,
            "Figure tick marks": FIG_TICKS, "Figure minor tick marks": FIG_MINOR, "Figure grid lines": FIG_GRID,
            "Figure native date distributions": FIG_NATIVE, "Figure date panels": FIG_PANELS, "Figure date panels layout": FIG_LAYOUT,
            "Figure age-depth axes": FIG_ORIENT,
        }
        if label in lists:
            d = DataValidation(type="list", formula1='"' + ",".join(lists[label]) + '"', allow_blank=False, showErrorMessage=True,
                               error="Choose one of: " + ", ".join(lists[label]))
            ws.add_data_validation(d); d.add(f"B{row}")
        elif label and label.startswith("Run "):
            d = DataValidation(type="list", formula1='"Yes,No"', allow_blank=False, showErrorMessage=True, error="Yes or No")
            ws.add_data_validation(d); d.add(f"B{row}")

def dates_sheet(wb, rows):
    fixed = []
    for r in rows:
        r = list(r)
        d13c = r[13] if len(r) > 13 else None
        basis = r[14] if len(r) > 14 else None
        detail = r[15] if len(r) > 15 else None
        r = r[:13]
        mat = r[11]
        if mat is not None and mat not in MATERIALS:
            detail, mat = (detail or mat), "other"
        r = r[:11] + [mat, detail] + r[12:]
        r = r[:6] + [d13c, basis] + r[6:]
        fixed.append(r)
    rows = fixed
    ws = wb.create_sheet("Dates")
    style_header(ws, DATES_COLS)
    fill_rows(ws, rows)
    add_list_validation(ws, col_letter(DATES_COLS, "Age type"), AGE_TYPES)
    add_list_validation(ws, col_letter(DATES_COLS, "Calibration curve"), CURVES)
    add_list_validation(ws, col_letter(DATES_COLS, "Age basis"), AGE_BASIS)
    add_list_validation(ws, col_letter(DATES_COLS, "Include in model"), YESNO)
    add_list_validation(ws, col_letter(DATES_COLS, "Material"), MATERIALS)
    add_calc_column(ws, DATES_COLS, col_letter(DATES_COLS, "Age type"), col_letter(DATES_COLS, "Age"))
    return ws

def structure_sheet(wb, rows):
    ws = wb.create_sheet("Structure")
    style_header(ws, STRUCT_COLS)
    fill_rows(ws, rows)
    add_list_validation(ws, "A", ["Hiatus", "Boundary", "Slump"])
    return ws

def generic_sheet(wb, name, cols, rows, lists):
    ws = wb.create_sheet(name)
    style_header(ws, cols)
    fill_rows(ws, rows)
    for colname, vals in lists.items():
        add_list_validation(ws, col_letter(cols, colname), vals)
    if name == "Strat":
        add_calc_column(ws, cols, col_letter(cols, "Age type"), col_letter(cols, "Age"))
    return ws

def options_sheet(wb, rows):
    ws = wb.create_sheet("Model_options")
    style_header(ws, OPT_COLS)
    fill_rows(ws, rows)
    add_list_validation(ws, "A", MODEL_NAMES)
    ws.cell(row=len(rows) + 3, column=1, value="Only list values you want to change. Anything not listed uses the package default; the full set of values actually used is written to Run info. (Names are the packages' own argument names.) clam: type is REQUIRED (1 interpolation, 2 polynomial, 3 cubic spline, 4 smooth spline, 5 loess; names also accepted); smooth = polynomial degree (type 2), spar (type 4) or span (type 5); its; seed. Bacon: thick, acc.shape, acc.mean, mem.strength, mem.mean, hiatus.mean, hiatus.shape, ssize, burnin, seed. rplum: thick, acc.shape, acc.mean, mem.strength, mem.mean, phi.shape, phi.mean, s.shape, s.mean, Al, hiatus.max, ssize, burnin, seed. rplum limits (this version): calibration curves IntCal20, Marine20 and SHCal20 only; no Slump rows; Core ID must not be HP1C or LL14. coffee (strat): its, burnin, thinning, seed. coffee (rings): age.steps, cutoff, times (the rings match uses no random numbers, so it has no seed). Date tools: Pool, Weighted mean and Combine as one (Model = Pool, Weighted mean or Combine as one) take threshold (chi-square p-value, default 0.05); Calibrate takes figure_layout (shared axis, the default, or one panel per date); Convert, Overlap, Older or younger and Time span have no options. Contaminate and Muck (Model = Contaminate or Muck) REQUIRE monte_carlo (Yes = rice Monte Carlo; No = plain formula calculated by the tool), and with Yes also iterations (whole number, 100 or more) and seed (a whole number or none); Push normal (Model = Push normal) REQUIRES draws (whole number, 1000 or more) and seed (a whole number or none). Sim date (Model = Sim date) REQUIRES seed (a whole number or none) and may set scatter (0 or more, default 1), error_multiplier (above 0, default 1) and curve_error (Yes or No, default Yes); Reservoir and howmuchC14 have no options. Nothing is assumed for these. coffee limits (this version): calibration curves IntCal20, Marine20 and SHCal20 only; the Settings reservoir offset applies to every 14C row; exact and normal gaps (no gamma or uniform gaps); Position is an order number; Core ID must not be mystrat, Ulandryk or end in _example.").font = Font(name=FONT, italic=True, size=9)
    return ws

def c14_from_cal(cal, rnd):
    # crude, FICTIONAL conversion: not a real calibration
    c = cal + 50 - 0.0925 * max(0, cal - 1000)
    return int(round(c + rnd.gauss(0, 20)))

def tool_sheets(wb, cal_rows, conv_rows, pool_rows, wm_rows, ov_rows=(), oy_rows=(), sp_rows=(), cb_rows=(), ct_rows=(), mk_rows=(), pn_rows=(), rs_rows=(), sd_rows=(), hm_rows=()):
    generic_sheet(wb, "Tool_Calibrate", TOOL_CAL_COLS, cal_rows, {"Age type": ["14C BP", "F14C", "pMC"], "Age basis": AGE_BASIS, "Calibration curve": CURVES, "Material": MATERIALS})
    generic_sheet(wb, "Tool_Convert", TOOL_CONV_COLS, conv_rows, {"From scale": ["14C BP", "F14C", "pMC", "D14C", "cal BP", "C.E.", "B.C.E.", "b2k"],
                  "To scale": ["14C BP", "F14C", "pMC", "D14C", "cal BP", "C.E.", "B.C.E.", "b2k", "14C age on the curve", "cal BP (curve intercept)"], "Calibration curve": CURVES})
    gen = {"Age type": ["14C BP", "F14C", "pMC"], "Age basis": AGE_BASIS, "Calibration curve": CURVES, "Material": MATERIALS}
    generic_sheet(wb, "Tool_Overlap", TOOL_OVERLAP_COLS, list(ov_rows), gen)
    generic_sheet(wb, "Tool_Older_younger", TOOL_OLDYOUNG_COLS, list(oy_rows), dict(gen, **{"Year scale": ["cal BP", "C.E.", "B.C.E.", "b2k"]}))
    generic_sheet(wb, "Tool_Time_span", TOOL_SPAN_COLS, list(sp_rows), dict(gen, **{"Order": ["first row is older", "order unknown"]}))
    generic_sheet(wb, "Tool_Combine", TOOL_COMBINE_COLS, list(cb_rows), gen)
    generic_sheet(wb, "Tool_Contaminate", TOOL_CONTAM_COLS, list(ct_rows), {})
    generic_sheet(wb, "Tool_Muck", TOOL_MUCK_COLS, list(mk_rows), {"Solve for": ["contamination %", "contaminant F14C"]})
    generic_sheet(wb, "Tool_Push_normal", TOOL_PUSH_COLS, list(pn_rows), dict(gen, **{"Direction": ["older", "younger"]}))
    generic_sheet(wb, "Tool_Reservoir", TOOL_RESERVOIR_COLS, list(rs_rows), {"Feeding": FEEDING})
    generic_sheet(wb, "Tool_Sim_date", TOOL_SIMDATE_COLS, list(sd_rows), {"Age scale": ["cal BP", "C.E.", "B.C.E.", "b2k"], "Calibration curve": CURVES})
    generic_sheet(wb, "Tool_howmuchC14", TOOL_HOWMUCH_COLS, list(hm_rows), {"Age type": ["cal BP", "C.E.", "B.C.E.", "b2k", "14C BP", "F14C"], "Calibration curve": CURVES})
    generic_sheet(wb, "Tool_Pool", TOOL_POOL_COLS, pool_rows, {"Include": YESNO})
    generic_sheet(wb, "Tool_Weighted_mean", TOOL_POOL_COLS, wm_rows, {"Include": YESNO})

def save(wb, path):
    from openpyxl.worksheet.properties import PageSetupProperties
    for w in wb.worksheets:
        w.page_setup.orientation = "landscape"
        w.sheet_properties.pageSetUpPr = PageSetupProperties(fitToPage=True)
        w.page_setup.fitToWidth = 1
        w.page_setup.fitToHeight = 0
    wb.calculation.fullCalcOnLoad = True
    wb.save(path)
    print("wrote", path)

def main(outdir):
    os.makedirs(outdir, exist_ok=True)
    rnd = random.Random(42)
    base_intro = [
        "This is the DRAFT input workbook layout for GUIsmores (GUI Simplification for Models Of Radioisotope-dated Environmental Samples). One workbook describes one core or site. The GUI will build and check this file; the R launchers will read it.",
        "Fill the yellow-header columns first. Blank required cells are errors, not guesses. Optional columns have the stated default, which is recorded in Run info.",
        "Only sheets for the models set to Yes in Settings need to be filled. Delete example rows before use.",
    ]
    info = [
        ("Settings", [], "Core-wide choices (one row per setting). Edit the Value column only."),
        ("Dates", DATES_COLS, "One row per dated depth (clam, Bacon, and the 14C dates for rplum). Include calendar-age anchors (surface, tephra, Pb-210 or Cs-137 ages) as cal BP, b2k, C.E. or B.C.E. rows."),
        ("Structure", STRUCT_COLS, "Hiatuses, boundaries and slumped sections (optional)."),
        ("Model_options", OPT_COLS, "Optional model settings in long form."),
        ("Pb210", PB_COLS, "Pb-210 measurements for rplum (only if Run rplum = Yes)."),
        ("Strat", STRAT_COLS, "Dates, undated levels and gaps (exact or normal) in stratigraphic order for coffee (only if Run coffee (strat) = Yes)."),
        ("Rings", RINGS_COLS, "Radiocarbon dates on tree rings of known spacing for coffee wiggle-matching (only if Run coffee (rings) = Yes)."),
        ("Tool_Calibrate", TOOL_CAL_COLS, "DATE TOOL. Calibrate any list of radiocarbon dates (only if Run tool Calibrate = Yes). No depth needed."),
        ("Tool_Convert", TOOL_CONV_COLS, "DATE TOOL. Convert values between 14C BP, F14C, pMC, D14C, cal BP, C.E., B.C.E. and b2k, and look up the calibration curve (only if Run tool Convert = Yes)."),
        ("Tool_Overlap", TOOL_OVERLAP_COLS, "DATE TOOL. How much do the calibrated distributions of two or more dates overlap? One group per comparison (only if Run tool Overlap = Yes)."),
        ("Tool_Older_younger", TOOL_OLDYOUNG_COLS, "DATE TOOL. Probability that each date is older, or younger, than a calendar year you name (only if Run tool Older or younger = Yes)."),
        ("Tool_Time_span", TOOL_SPAN_COLS, "DATE TOOL. Time span between two dates, with both uncertainties. Exactly two dates per group (only if Run tool Time span = Yes)."),
        ("Tool_Combine", TOOL_COMBINE_COLS, "DATE TOOL. Combine dates of ONE short-lived event into a single distribution, after a chi-square consistency test. Use with care (only if Run tool Combine as one = Yes)."),
        ("Tool_Contaminate", TOOL_CONTAM_COLS, "DATE TOOL. What 14C age would a sample of a known true age show if it were contaminated with carbon of a known F14C? (only if Run tool Contaminate = Yes)."),
        ("Tool_Muck", TOOL_MUCK_COLS, "DATE TOOL. Working backwards: how much contamination (or what contaminant F14C) turns a target age into the observed age? (only if Run tool Muck = Yes)."),
        ("Tool_Push_normal", TOOL_PUSH_COLS, "DATE TOOL. Calibrate a date, then push it older or younger by a normally distributed number of years, for example an old-wood offset (only if Run tool Push normal = Yes)."),
        ("Tool_Reservoir", TOOL_RESERVOIR_COLS, "DATE TOOL. Marine reservoir offset (delta R) around a site: weighted mean of the nearest shells in the marine database that ships with rice (only if Run tool Reservoir = Yes)."),
        ("Tool_Sim_date", TOOL_SIMDATE_COLS, "DATE TOOL. Simulate radiocarbon dates for a known calendar age, one batch per row (only if Run tool Sim date = Yes). Needs a seed in Model_options."),
        ("Tool_howmuchC14", TOOL_HOWMUCH_COLS, "DATE TOOL. How many 14C atoms are left in a sample of a given age and carbon weight, and how many an AMS would count per second (only if Run tool howmuchC14 = Yes)."),
        ("Tool_Pool", TOOL_POOL_COLS, "DATE TOOL. Chi-square consistency test and pooled age for replicate dates of the same sample (only if Run tool Pool = Yes)."),
        ("Tool_Weighted_mean", TOOL_POOL_COLS, "DATE TOOL. Weighted mean of 14C ages with its error, by group (only if Run tool Weighted mean = Yes). Same columns as Tool_Pool."),
    ]

    # ---------- TEMPLATE ----------
    wb = Workbook()
    readme_sheet(wb, "GUIsmores - input workbook TEMPLATE", base_intro, info)
    ws = settings_sheet(wb, settings_items("MyCore", "My core name", "cm", "mid", "IntCal20", "none", 0, 0, {"clam": "Yes", "Bacon": "Yes"}))
    add_settings_validations(ws)
    ex = [["EXAMPLE-ROW-DELETE", 10.5, None, "14C BP", 1200, 30, None, None, None, "Yes", None, "wood", "Delete this example row"]]
    d = dates_sheet(wb, ex)
    for j in range(1, len(DATES_COLS) + 1):
        d.cell(row=2, column=j).fill = EX_FILL
    structure_sheet(wb, [])
    options_sheet(wb, [])
    generic_sheet(wb, "Pb210", PB_COLS, [], {})
    generic_sheet(wb, "Strat", STRAT_COLS, [], {"Row type": ["Date", "Undated level", "Gap (exact)", "Gap (normal)"], "Age type": AGE_TYPES, "Calibration curve": CURVES, "Include in model": YESNO})
    generic_sheet(wb, "Rings", RINGS_COLS, [], {"Age type": ["14C BP", "F14C", "pMC"], "Calibration curve": CURVES, "Include in model": YESNO})
    tool_sheets(wb, [], [], [], [])
    save(wb, os.path.join(outdir, "GUIsmores_Input_TEMPLATE_v0.1.xlsx"))

    # ---------- EXAMPLE 1: Lake (cm, mid) ----------
    wb = Workbook()
    readme_sheet(wb, "EXAMPLE 1 - Example Lake (FICTIONAL data)", base_intro + ["All values below are invented for testing. The 14C ages are crude stand-ins, not real calibrated data."], info[:4])
    items = settings_items("Example_Lake", "Example Lake (fictional)", "cm", "mid", "IntCal20", "none", 0, 0, {"clam": "Yes", "Bacon": "Yes"})
    ws = settings_sheet(wb, items); add_settings_validations(ws)
    depths_cal = [(0, -68), (20, 280), (45, 650), (70, 1050), (95, 1480), (120, 1900), (140, 2210), (160, 2560), (180, 2900)]
    rows = []
    n = 1
    d13s = [-27.4, -26.1, -28.0, -25.3, -27.9, -26.6, -28.4, -25.8]
    details = ["Salix leaf fragments", "Charred seeds", "Conifer needles", "Leaf fragments", "Twig fragment", "Sedge seeds", "Leaf fragments", "Conifer needles"]
    for dep, cal in depths_cal:
        if cal < 0:
            rows.append([f"FICT-{n:02d}", dep, 1, "C.E.", 2018, 1, None, None, None, "Yes", None, "core top (coring year)", "Calendar anchor: coring year; no 14C columns apply"])
        else:
            k = n - 2
            basis = "measured" if n in (4, 7) else "conventional"
            rows.append([f"FICT-{n:02d}", dep, 1, "14C BP", c14_from_cal(cal, rnd), rnd.choice([25, 30, 35, 40, 45]), "IntCal20", 0, 0, "Yes", None, "plant macrofossil",
                         "Age basis measured: the tool corrects this age using d13C" if basis == "measured" else "Terrestrial macrofossil, conventional age", d13s[k % 8], basis, details[k % 8]])
        n += 1
    rows.append(["FICT-TEPH", 165, 2, "B.C.E.", 700, 25, None, None, None, "Yes", None, "tephra layer (fictional)", "Calendar anchor: 700 B.C.E. = 2649 cal BP", None, None, "Volcanic glass shards, correlated to a dated eruption"])
    rows.insert(5, [f"FICT-{n:02d}", 110, 1, "14C BP", 3300, 40, "IntCal20", 0, 0, "No", "Reworked (obviously too old for its depth)", "bulk sediment", "Excluded from the model but kept on the plot", -24.1, "conventional", "Bulk organic sediment"])
    rows.sort(key=lambda r: r[1])
    dates_sheet(wb, rows)
    structure_sheet(wb, [["Slump", 128, 134, "A slumped section (instantaneous deposit) between 128 and 134 cm, with no dates inside it"]])
    options_sheet(wb, [["Bacon", "thick", 5, "cm", "Section thickness (package default 5)"], ["Bacon", "acc.mean", 20, "yr/cm", "Accumulation-rate prior mean (package default 20)"], ["Bacon", "ssize", 2000, "iterations", "Fewer than the package default 4000, for quick tests"], ["clam", "type", "cubic spline", "", "Required for clam: 1 interpolation, 2 polynomial, 3 cubic spline, 4 smooth spline, 5 loess"]])
    save(wb, os.path.join(outdir, "Example1_Lake_fictional.xlsx"))

    # ---------- EXAMPLE 2: Bay (mm, top, marine + terrestrial, hiatus) ----------
    wb = Workbook()
    readme_sheet(wb, "EXAMPLE 2 - Example Bay (FICTIONAL data)", base_intro + ["Tests: mm depths measured at the top of 10 mm thick samples; marine shells with a reservoir offset plus terrestrial wood with its own curve; one hiatus. clam must refuse this file (clam takes a single curve per run); Bacon accepts it."], info[:4])
    items = settings_items("Example_Bay", "Example Bay (fictional)", "mm", "top", "Marine20", "none", 120, 40, {"Bacon": "Yes", "clam": "No"})
    ws = settings_sheet(wb, items); add_settings_validations(ws)
    bay = [(30, 350, "shell"), (180, 700, "shell"), (330, 1050, "shell"), (470, 1500, "wood"), (620, 1900, "shell"), (800, 4300, "shell"), (950, 4700, "wood"), (1100, 5150, "shell")]
    rows = []
    shell_d13 = iter([0.8, 1.4, 0.6, 1.1, 0.9, 1.3]); wood_d13 = iter([-26.5, -25.7])
    for k, (dep, cal, mat) in enumerate(bay, start=1):
        if mat == "wood":
            rows.append([f"FICT-B{k:02d}", dep, 10, "14C BP", c14_from_cal(cal, rnd), 35, "IntCal20", 0, 0, "Yes", None, "wood", "Terrestrial: own curve, no reservoir offset", next(wood_d13), "measured" if k == 4 else "conventional", "Driftwood branch fragment"])
        else:
            rows.append([f"FICT-B{k:02d}", dep, 10, "14C BP", (lambda v: 900 if k == 1 else v)(c14_from_cal(cal, rnd) + 380), 35, "Marine20", 120, 40, "Yes", None, "shell", "Marine: Marine20 with the same reservoir offset as Settings, written out per date", next(shell_d13), "conventional", "Articulated bivalve"])
    rows.append(["FICT-ASH", 400, 10, "b2k", 1300, 20, None, None, None, "Yes", None, "volcanic ash (fictional)", "Calendar anchor on the b2k scale: 1300 b2k = 1250 cal BP", None, None, "Glass shards from an ash layer"])
    rows.append(["FICT-B09", 880, 10, "14C BP", 9800, 40, "Marine20", 120, 40, "No", "Reworked shell hash (obviously too old for its depth)", "shell", "Excluded from the model but kept on the plot", 0.5, "conventional", "Abraded shell fragments"])
    rows.sort(key=lambda r: r[1])
    dates_sheet(wb, rows)
    structure_sheet(wb, [["Hiatus", 700, None, "Erosional contact between 620 and 800 mm"], ["Slump", 230, 280, "A slumped section from 230 to 280 mm (no dates inside it)"]])
    options_sheet(wb, [["Bacon", "thick", 50, "mm", "Check: thick is in the same unit as Depth after conversion; the tool converts everything to cm first (so 5 cm)."]])
    save(wb, os.path.join(outdir, "Example2_Bay_marine_fictional.xlsx"))

    # ---------- EXAMPLE 3: Pond Pb-210 + 14C ----------
    wb = Workbook()
    readme_sheet(wb, "EXAMPLE 3 - Example Pond Pb-210 (FICTIONAL data)", base_intro + ["Tests rplum: Pb-210 and Ra-226 activities in the top 40 cm (Ra-226 case 2) plus three deeper radiocarbon dates."], info[:5])
    items = settings_items("Example_Pond", "Example Pond, Pb-210 (fictional)", "cm", "mid", "IntCal20", "none", 0, 0, {"rplum": "Yes"}, pb={"date": 2018.5, "unit": "Bq/kg", "nsupp": None, "racase": 2})
    ws = settings_sheet(wb, items); add_settings_validations(ws)
    import math
    pb_rows = []
    for k, z in enumerate(range(1, 41, 2), start=1):
        dens = round(0.12 + 0.004 * z + rnd.gauss(0, 0.005), 3)
        act = 12 + 140 * math.exp(-z / 7.0) + rnd.gauss(0, 1.5)
        pb_rows.append([f"FICT-PB{k:02d}", z, 2, dens, round(act, 2), round(1.0 + 0.04 * act, 2), round(11 + rnd.gauss(0, 0.6), 2), 1.0])
    dates_sheet(wb, [
        ["FICT-P01", 55, 2, "14C BP", 410, 30, "IntCal20", 0, 0, "Yes", None, "wood", "Below the Pb-210 section", -26.2, "conventional", "Small branch"],
        ["FICT-P02", 80, 2, "14C BP", 905, 30, "IntCal20", 0, 0, "Yes", None, "charcoal", "Conventional age", -25.1, "conventional", "Charcoal fragment"],
        ["FICT-P03", 95, 2, "14C BP", 800, 30, "IntCal20", 0, 0, "No", "Intrusive modern root (younger than the sediment around it)", "plant macrofossil", "Excluded from the model but kept on the plot", -27.0, "conventional", "Root fragment"],
        ["FICT-P04", 110, 2, "14C BP", 1450, 35, "IntCal20", 0, 0, "Yes", None, "wood", "Age basis measured: the tool corrects this age using d13C", -27.8, "measured", "Twig"]])
    structure_sheet(wb, [])
    options_sheet(wb, [["rplum", "thick", 2, "cm", "Section thickness (package default 1); 2 keeps this example quick with Ra-226 case 2"]])
    generic_sheet(wb, "Pb210", PB_COLS, pb_rows, {})
    save(wb, os.path.join(outdir, "Example3_Pond_Pb210_fictional.xlsx"))

    # ---------- EXAMPLE 4: Strat + Rings ----------
    wb = Workbook()
    readme_sheet(wb, "EXAMPLE 4 - Example Sequence and Example Tree (FICTIONAL data)", base_intro + ["Tests coffee: dates in stratigraphic order with an undated level, and a tree-ring wiggle-match with 20-year spacing. (Gaps are in Examples 4b and 4c: they make coffee's sampler slow, so they are kept apart.)"], [info[0], info[5], info[6]])
    items = settings_items("Example_Strat_Rings", "Example sequence and tree rings (fictional)", "cm", "mid", "IntCal20", "none", 0, 0, {"coffee (strat)": "Yes", "coffee (rings)": "Yes"})
    ws = settings_sheet(wb, items); add_settings_validations(ws)
    options_sheet(wb, [["coffee (strat)", "its", 300000, "iterations", "Six times the package default 50000: with 50000 the effective sample size of this small example is only about 75 (coffee's chain is slow), and the run would warn. A run takes under a minute. The Rings model has no options set here."]])
    strat = [["FICT-S01", 1, "Date", "14C BP", 2410, 30, "IntCal20", "Yes", None, "Top date of the sequence"],
             ["FICT-S02", 2, "Date", "14C BP", 2520, 30, "IntCal20", "Yes", None, "Charcoal from a hearth"],
             ["Undated layer A", 3, "Undated level", None, None, None, None, "Yes", None, "Age will be estimated from its position"],
             ["FICT-S03", 4, "Date", "14C BP", 2650, 35, "IntCal20", "Yes", None, "Seeds"],
             ["FICT-S04", 5, "Date", "14C BP", 2790, 35, "IntCal20", "Yes", None, "Wood"],
             ["FICT-S05", 6, "Date", "14C BP", 2900, 40, "IntCal20", "Yes", None, "Bottom date of the sequence"],
             ["FICT-S06", 7, "Date", "14C BP", 2450, 30, "IntCal20", "No", "Younger than the date above it (probable contamination)", "Excluded from the model"]]
    generic_sheet(wb, "Strat", STRAT_COLS, strat, {"Row type": ["Date", "Undated level", "Gap (exact)", "Gap (normal)"], "Age type": AGE_TYPES, "Calibration curve": CURVES, "Include in model": YESNO})
    rings = []
    for k, ring in enumerate(range(100, -1, -20), start=1):
        rings.append([f"FICT-T{k:02d}", ring, "14C BP", 1010 + (100 - ring) * 1 + int(rnd.gauss(0, 12)) , 25, "IntCal20", "Yes", None, f"Ring {ring}, counted from the innermost ring"])
    rings.append(["FICT-T07", 50, "14C BP", 1210, 25, "IntCal20", "No", "Sample mix-up suspected (about 150 yr away from the neighboring rings)", "Excluded from the match"])
    generic_sheet(wb, "Rings", RINGS_COLS, rings, {"Age type": ["14C BP", "F14C", "pMC"], "Calibration curve": CURVES, "Include in model": YESNO})
    save(wb, os.path.join(outdir, "Example4_Strat_and_Rings_fictional.xlsx"))

    # ---------- EXAMPLE 4b: Strat with an exact gap ----------
    wb = Workbook()
    readme_sheet(wb, "EXAMPLE 4b - Example Sequence with an exact gap (FICTIONAL data)", base_intro + ["Tests coffee (strat) with an undated level and an exact 150-year gap. An exact gap makes coffee's sampler move slowly: even with 300000 iterations expect a warning that the effective sample size is small. That warning is the expected, correct behavior for this example."], [info[0], info[3], info[5]])
    items = settings_items("Example_Strat_Gap", "Example sequence with an exact gap (fictional)", "cm", "mid", "IntCal20", "none", 0, 0, {"coffee (strat)": "Yes"})
    ws = settings_sheet(wb, items); add_settings_validations(ws)
    options_sheet(wb, [["coffee (strat)", "its", 300000, "iterations", "Six times the package default 50000. An exact gap makes coffee's sampler mix very slowly: even 1,000,000 iterations (about 3 minutes) left the smallest effective sample size near 140, so this example is MEANT to end with a small-sample warning. A run with 300,000 iterations takes about one minute."]])
    strat = [["FICT-S01", 1, "Date", "14C BP", 2410, 30, "IntCal20", "Yes", None, "Top date of the sequence"],
             ["FICT-S02", 2, "Date", "14C BP", 2520, 30, "IntCal20", "Yes", None, "Charcoal from a hearth"],
             ["Undated layer A", 3, "Undated level", None, None, None, None, "Yes", None, "Age will be estimated from its position"],
             ["FICT-S03", 4, "Date", "14C BP", 2650, 35, "IntCal20", "Yes", None, "Seeds"],
             ["Gap 1", 5, "Gap (exact)", None, 150, None, None, "Yes", None, "Known 150-year gap between S03 and S04"],
             ["FICT-S04", 6, "Date", "14C BP", 2790, 35, "IntCal20", "Yes", None, "Wood"],
             ["FICT-S05", 7, "Date", "14C BP", 2900, 40, "IntCal20", "Yes", None, "Bottom date of the sequence"],
             ["FICT-S06", 8, "Date", "14C BP", 2450, 30, "IntCal20", "No", "Younger than the date above it (probable contamination)", "Excluded from the model"]]
    generic_sheet(wb, "Strat", STRAT_COLS, strat, {"Row type": ["Date", "Undated level", "Gap (exact)", "Gap (normal)"], "Age type": AGE_TYPES, "Calibration curve": CURVES, "Include in model": YESNO})
    save(wb, os.path.join(outdir, "Example4b_Strat_exact_gap_fictional.xlsx"))

    # ---------- EXAMPLE 4c: Strat with a normal gap ----------
    wb = Workbook()
    readme_sheet(wb, "EXAMPLE 4c - Example Sequence with a normal gap (FICTIONAL data)", base_intro + ["Tests coffee (strat) with a normal gap: the gap between S03 and S04 is entered as 150 years with a standard deviation of 40 years (Age = mean, Error = standard deviation). A normal gap is a prior, not a constraint: the dates can move the modeled gap away from 150 years, and the Gaps sheet shows by how much. Like an exact gap it makes coffee's sampler slow, so expect a warning that the effective sample size is small."], [info[0], info[3], info[5]])
    items = settings_items("Example_Strat_NormalGap", "Example sequence with a normal gap (fictional)", "cm", "mid", "IntCal20", "none", 0, 0, {"coffee (strat)": "Yes"})
    ws = settings_sheet(wb, items); add_settings_validations(ws)
    options_sheet(wb, [["coffee (strat)", "its", 300000, "iterations", "Six times the package default 50000. Any gap makes coffee's sampler mix slowly, so this example may end with a small-sample warning. A run with 300,000 iterations takes about one minute."]])
    strat = [["FICT-S01", 1, "Date", "14C BP", 2410, 30, "IntCal20", "Yes", None, "Top date of the sequence"],
             ["FICT-S02", 2, "Date", "14C BP", 2520, 30, "IntCal20", "Yes", None, "Charcoal from a hearth"],
             ["Undated layer A", 3, "Undated level", None, None, None, None, "Yes", None, "Age will be estimated from its position"],
             ["FICT-S03", 4, "Date", "14C BP", 2650, 35, "IntCal20", "Yes", None, "Seeds"],
             ["Gap 1", 5, "Gap (normal)", None, 150, 40, None, "Yes", None, "Gap of about 150 years (SD 40) between S03 and S04: Age = mean, Error = standard deviation"],
             ["FICT-S04", 6, "Date", "14C BP", 2790, 35, "IntCal20", "Yes", None, "Wood"],
             ["FICT-S05", 7, "Date", "14C BP", 2900, 40, "IntCal20", "Yes", None, "Bottom date of the sequence"],
             ["FICT-S06", 8, "Date", "14C BP", 2450, 30, "IntCal20", "No", "Younger than the date above it (probable contamination)", "Excluded from the model"]]
    generic_sheet(wb, "Strat", STRAT_COLS, strat, {"Row type": ["Date", "Undated level", "Gap (exact)", "Gap (normal)"], "Age type": AGE_TYPES, "Calibration curve": CURVES, "Include in model": YESNO})
    save(wb, os.path.join(outdir, "Example4c_Strat_normal_gap_fictional.xlsx"))

    # ---------- EXAMPLE 7: date tools ----------
    wb = Workbook()
    readme_sheet(wb, "EXAMPLE 7 - Date tools (calibrate, convert, pool, weighted mean, overlap, older/younger, time span, combine, contaminate, muck, push normal, reservoir, sim date, howmuchC14)", base_intro + [
        "Tests the fourteen date tools. Tool_Calibrate holds five real dates from the clam example core (the example core that comes with clam; no reservoir offset) plus one FICTIONAL marine shell with a reservoir offset. Tool_Convert has one row for every kind of conversion, including one row that deliberately cannot be converted (a B.C.E. date asked for as C.E.) to show the message. Tool_Pool and Tool_Weighted_mean hold FICTIONAL replicate dates: one consistent group, one group with an outlier, and one group with an excluded date.",
        "Only the sheets of the tools set to Yes in Settings are read. The depth rows in Settings are not used by the date tools (they stay in the template so every workbook has the same Settings sheet)."], info[-8:])
    items = settings_items("Example_Date_Tools", "Date tools examples (clam example dates, rest fictional)", "cm", "mid", "IntCal20", "none", 0, 0,
                           {"tool Calibrate": "Yes", "tool Convert": "Yes", "tool Pool": "Yes", "tool Weighted mean": "Yes", "tool Overlap": "Yes", "tool Older or younger": "Yes", "tool Time span": "Yes", "tool Combine as one": "Yes", "tool Contaminate": "Yes", "tool Muck": "Yes", "tool Push normal": "Yes", "tool Reservoir": "Yes", "tool Sim date": "Yes", "tool howmuchC14": "Yes"})
    ws = settings_sheet(wb, items); add_settings_validations(ws)
    options_sheet(wb, [["Pool", "threshold", 0.05, "p-value", "Chi-square p-value at or above which replicates are treated as consistent (the usual 0.05). Delete this row to use 0.05; it is listed so the value is visible."],
                        ["Contaminate", "monte_carlo", "Yes", None, "Yes = rice's Monte Carlo (random draws); No = plain formula calculated by the tool. Required."],
                        ["Contaminate", "iterations", 10000, "draws", "Number of Monte Carlo draws (100 or more). Required when monte_carlo = Yes."],
                        ["Contaminate", "seed", 123, None, "A whole number makes the draws repeatable; none = different every time. Required when monte_carlo = Yes."],
                        ["Muck", "monte_carlo", "Yes", None, "Yes = rice's Monte Carlo; No = plain formula calculated by the tool. Required."],
                        ["Muck", "iterations", 10000, "draws", "Required when monte_carlo = Yes."],
                        ["Muck", "seed", 123, None, "Required when monte_carlo = Yes."],
                        ["Push normal", "draws", 100000, "draws", "Number of random draws per date for rice::push.normal (1000 or more). Required."],
                        ["Push normal", "seed", 123, None, "A whole number makes a run repeatable; none = different every time. Required."],
                        ["Sim date", "seed", 123, None, "A whole number makes the simulated dates repeatable; none = different every time. Required."],
                        ["Sim date", "scatter", 1, None, "Optional. 1 (rice's default) = the simulated ages scatter around the true age as real measurements would; 0 = no scatter from the lab error."],
                        ["Calibrate", "figure_layout", "one panel per date", None, "Calibrate summary figure: 'shared axis' (all dates on one age axis; default if this row is deleted) or 'one panel per date' (each date has its own age axis, best when the dates are far apart in age)."]])
    cal = [["GR0003", "14C BP", 1502, 37, None, "conventional", "IntCal20", 0, 0, None, "clam example core, 298 cm"],
           ["GR0005", "14C BP", 2700, 46, None, "conventional", "IntCal20", 0, 0, None, "clam example core, 445 cm"],
           ["GR0006", "14C BP", 7890, 70, None, "conventional", "IntCal20", 0, 0, None, "clam example core, 485 cm"],
           ["GR0008", "14C BP", 9860, 70, None, "conventional", "IntCal20", 0, 0, None, "clam example core, 559 cm"],
           ["GR0010", "14C BP", 13150, 60, None, "conventional", "IntCal20", 0, 0, None, "clam example core, 673 cm"],
           ["FICT-SHELL", "14C BP", 1500, 30, 0.8, "conventional", "Marine20", 120, 40, "shell", "FICTIONAL marine shell: Marine20 curve with a reservoir offset of 120 +/- 40 yr"],
           ["FICT-WOOD", "14C BP", 2300, 30, -26.0, "measured", "IntCal20", 0, 0, "wood", "FICTIONAL: Age basis measured, so the tool corrects the age for d13C before calibrating"]]
    conv = [["C1", 1170, 26, "14C BP", "F14C", None, None, "14C age to F14C (asymmetric error)"],
            ["C2", 0.85, 0.003, "F14C", "14C BP", None, None, None],
            ["C3", 112.5, 0.4, "pMC", "14C BP", None, None, "Post-bomb: a negative 14C age"],
            ["C4", 1170, 26, "14C BP", "pMC", None, None, None],
            ["C5", 0.89, 0.001, "F14C", "D14C", 900, None, "D14C needs the calendar age (cal BP)"],
            ["C6", -50, 2, "D14C", "14C BP", 500, None, None],
            ["C7", 1000, 20, "cal BP", "C.E.", None, None, "1000 cal BP = 950 C.E."],
            ["C8", 1200, None, "C.E.", "cal BP", None, None, None],
            ["C9", 700, None, "B.C.E.", "cal BP", None, None, "700 B.C.E. = 2649 cal BP"],
            ["C10", 2649, None, "cal BP", "B.C.E.", None, None, None],
            ["C11", 3000, None, "b2k", "cal BP", None, None, None],
            ["C12", 1000, None, "cal BP", "b2k", None, None, None],
            ["C13", 1000, None, "cal BP", "14C age on the curve", None, "IntCal20", "The 14C age of IntCal20 at 1000 cal BP"],
            ["C14", 1170, None, "14C BP", "cal BP (curve intercept)", None, "IntCal20", "Illustration only: every crossing of the curve, not calibration"],
            ["C15", 2500, None, "cal BP", "C.E.", None, None, "DELIBERATE: 2500 cal BP is B.C.E., so this row gives no result and a warning"]]
    pool = [["Sample A (consistent)", "A-1", 2410, 30, "Yes", None, "Replicate 1"], ["Sample A (consistent)", "A-2", 2440, 35, "Yes", None, "Replicate 2"], ["Sample A (consistent)", "A-3", 2395, 30, "Yes", None, "Replicate 3"],
            ["Sample B (outlier)", "B-1", 3100, 30, "Yes", None, "Replicate 1"], ["Sample B (outlier)", "B-2", 3265, 35, "Yes", None, "far from the other two"], ["Sample B (outlier)", "B-3", 3110, 30, "Yes", None, "Replicate 3"],
            ["Sample C (one excluded)", "C-1", 1500, 25, "Yes", None, "Replicate 1"], ["Sample C (one excluded)", "C-2", 1520, 25, "Yes", None, "Replicate 2"], ["Sample C (one excluded)", "C-3", 1890, 40, "No", "failed pretreatment", "Excluded: left out of the test and the pooled age"]]
    wm = [["Charcoal splits", "W-1", 880, 25, "Yes", None, "FICTIONAL split 1"], ["Charcoal splits", "W-2", 905, 30, "Yes", None, "FICTIONAL split 2"],
          ["Charcoal splits", "W-3", 870, 25, "Yes", None, "FICTIONAL split 3"], ["Charcoal splits", "W-4", 925, 35, "Yes", None, "FICTIONAL split 4"],
          ["Charcoal splits", "W-5", 1250, 30, "No", "Different charcoal piece (age clearly different)", "FICTIONAL: excluded, so it does not enter the weighted mean"]]
    _d13 = iter([-25.1, -26.3, -24.8, -27.0, -25.6, -26.8, -25.4, -26.1, -24.9, -27.2, -25.9, -26.5, -25.3])
    _mat = iter(["charcoal", "wood", "plant macrofossil", "charcoal", "wood", "plant macrofossil", "charcoal", "wood", "plant macrofossil", "charcoal", "wood", "plant macrofossil", "charcoal"])
    def g(grp, lab, age, err, note=None, d13c=None, curve=None, dr=None, dsd=None, mat=None):
        return [grp, lab, "14C BP", age, err, d13c if d13c is not None else next(_d13), "conventional", curve or "IntCal20", 0 if dr is None else dr, 0 if dsd is None else dsd, mat or next(_mat), note]
    ov = [g("Overlap 1: probably the same age", "OV-1a", 1200, 30, "FICTIONAL"), g("Overlap 1: probably the same age", "OV-1b", 1235, 35, "FICTIONAL"),
          g("Overlap 2: three dates, partly overlapping", "OV-2a", 2400, 30, "FICTIONAL"), g("Overlap 2: three dates, partly overlapping", "OV-2b", 2480, 30, "FICTIONAL"), g("Overlap 2: three dates, partly overlapping", "OV-2c", 2560, 35, "FICTIONAL"),
          g("Overlap 3: clearly different", "OV-3a", 1000, 25, "FICTIONAL"), g("Overlap 3: clearly different", "OV-3b", 1500, 25, "FICTIONAL")]
    oy = [["GR0006", "14C BP", 7890, 70, None, "conventional", "IntCal20", 0, 0, None, 8700, "cal BP", "Real date (clam example core, 485 cm): older than 8700 cal BP?"],
          ["OY-2", "14C BP", 950, 30, -25.2, "conventional", "IntCal20", 0, 0, "charcoal", 1066, "C.E.", "FICTIONAL: older or younger than 1066 C.E.?"],
          ["OY-3", "14C BP", 2500, 30, -26.4, "conventional", "IntCal20", 0, 0, "wood", 600, "B.C.E.", "FICTIONAL: older or younger than 600 B.C.E.?"],
          ["OY-4", "14C BP", 1500, 30, 0.8, "conventional", "Marine20", 120, 40, "shell", 1000, "cal BP", "FICTIONAL marine shell, reservoir offset 120 +/- 40"]]
    sp = [["Span 1: Layer A to Layer B", "SP-1a", "14C BP", 2650, 35, -26.1, "conventional", "IntCal20", 0, 0, "wood", "first row is older", "FICTIONAL: lower date first"],
          ["Span 1: Layer A to Layer B", "SP-1b", "14C BP", 2520, 30, -25.7, "conventional", "IntCal20", 0, 0, "wood", None, "FICTIONAL"],
          ["Span 2: two dates, order unknown", "SP-2a", "14C BP", 1800, 30, -24.9, "conventional", "IntCal20", 0, 0, "charcoal", "order unknown", "FICTIONAL: close in age, so the order is uncertain"],
          ["Span 2: two dates, order unknown", "SP-2b", "14C BP", 1830, 30, -25.3, "conventional", "IntCal20", 0, 0, "charcoal", None, "FICTIONAL"]]
    cb = [g("Combine 1: one event (consistent)", "CB-1a", 2410, 30, "FICTIONAL"), g("Combine 1: one event (consistent)", "CB-1b", 2440, 35, "FICTIONAL"), g("Combine 1: one event (consistent)", "CB-1c", 2395, 30, "FICTIONAL"),
          g("Combine 2: NOT one event (suck-in)", "CB-2a", 3100, 30, "FICTIONAL"), g("Combine 2: NOT one event (suck-in)", "CB-2b", 3265, 35, "FICTIONAL: far from the others"), g("Combine 2: NOT one event (suck-in)", "CB-2c", 3110, 30, "FICTIONAL")]
    ct = [["CT-1", 5000, 20, 5, 0.5, 1, 0.01, "rice's own example: 5% modern carbon on a 5000 BP sample (the contamination error is invented)"],
          ["CT-2", 40000, 300, 1, 0.2, 1, 0.01, "FICTIONAL: 1% modern carbon makes a very old sample look much younger"],
          ["CT-3", 2000, 25, 3, 0, 0, 0, "FICTIONAL: 3% carbon with no 14C makes the sample look older"],
          ["CT-4", 600, 30, 10, 2, 0.9, 0.02, "FICTIONAL: contaminant that is itself slightly old (F14C 0.9)"]]
    mk = [["MK-1", 600, 30, 2000, 0, "contamination %", 1, 0.01, None, None, "rice's own example: how much modern carbon turns a 2000 BP target into 600 +/- 30?"],
          ["MK-2", 600, 30, 800, 30, "contaminant F14C", None, None, 10, 1, "FICTIONAL: which contaminant F14C would a 10% contamination need?"],
          ["MK-3", 3400, 30, 3000, 0, "contamination %", 0, 0, None, None, "FICTIONAL: observed OLDER than the target, so the contaminant must have no 14C (F14C 0)"],
          ["MK-4", 600, 30, 2000, 0, "contamination %", 0.5, 0.01, None, None, "DELIBERATE: this contaminant (F14C 0.5) is older than the target, so it cannot make the sample look younger: no valid result"]]
    pn = [["PN-1", "14C BP", 2500, 30, -26.0, "conventional", "IntCal20", 0, 0, "wood", 50, 10, "younger", "FICTIONAL old-wood offset: the wood was about 50 +/- 10 yr old when used, so the event is younger than the calibrated date"],
          ["PN-2", "14C BP", 950, 30, -25.0, "conventional", "IntCal20", 0, 0, "charcoal", 30, 15, "older", "FICTIONAL: a shift that makes the date older, for illustration"]]
    rs = [["Wilmington NC", -77.9, 34.2, 25, None, "Approximate coordinates of Wilmington, NC: check them for your own site"],
          ["Wilmington NC, deposit feeders", -77.9, 34.2, 10, "deposit", "Same site, but only deposit-feeding shells"],
          ["Bermuda", -64.75, 32.3, 15, None, "An island in the open Atlantic: the nearest shells may be far away (see the distance warning)"],
          ["Great Barrier Reef", 147.7, -18.3, 20, None, "A tropical reef site, for illustration"]]
    sd = [["SD-1", 2500, "cal BP", 20, 2, "IntCal20", 0, 0, "FICTIONAL: 20 dates at 2500 cal BP with a 2 per mil lab error"],
          ["SD-2", 700, "B.C.E.", 5, 3, "IntCal20", 0, 0, "FICTIONAL: 5 dates at 700 B.C.E. (2649 cal BP)"],
          ["SD-3", 1000, "C.E.", 10, 2, "Marine20", 120, 40, "FICTIONAL: 10 marine shell dates at 1000 C.E. with a reservoir offset"]]
    hm = [["HM-1", 1000, "cal BP", "IntCal20", 1, 25, "FICTIONAL: a 1000 cal BP sample, 1 mg carbon, 25 microamps"],
          ["HM-2", 5000, "14C BP", None, 1, 25, "FICTIONAL: 5000 14C BP"],
          ["HM-3", 0.5, "F14C", None, 0.5, 25, "FICTIONAL: F14C 0.5 on a small 0.5 mg target"],
          ["HM-4", 50000, "14C BP", None, 0.05, 25, "FICTIONAL: a very old, very small sample; few 14C atoms are left (see the warning)"]]
    tool_sheets(wb, cal, conv, pool, wm, ov, oy, sp, cb, ct, mk, pn, rs, sd, hm)
    save(wb, os.path.join(outdir, "Example7_Date_tools.xlsx"))




if __name__ == "__main__":
    main(sys.argv[1])
