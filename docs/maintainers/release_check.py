#!/usr/bin/env python3
"""GUIsmores release check.

Looks at a folder that is about to become the GitHub repository (or at the live package) and reports:
  1. required files that are missing,
  2. files that must NOT be there (run output, reports, Spencer et al. material, personal files, old names),
  3. leftovers inside text files (CONFIRM markers, Spencer, personal paths, "send it to Claude", old folder names),
  4. Windows launchers (.bat, .ps1) that do not use Windows line endings,
  5. Excel workbooks that are damaged or contain Spencer-related sheets or text,
  6. version numbers that disagree between files,
  7. R syntax errors in every .R file (uses your R; skipped with a note if R is not found),
  8. an md5 list of every file (the manifest), written into the report.

It changes nothing. Usage:  python release_check.py [folder-to-check]
Without a folder it checks the folder two levels above this file (docs/maintainers/ -> repository root).
"""
import hashlib, os, re, subprocess, sys, tempfile, zipfile, datetime, glob, shutil

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else os.path.abspath(os.path.join(HERE, "..", ".."))

fails, warns, notes = [], [], []
def FAIL(m): fails.append(m)
def WARN(m): warns.append(m)
def NOTE(m): notes.append(m)

def rel(p): return os.path.relpath(p, ROOT).replace("\\", "/")

# ---------- collect files ----------
files, dirs = [], []
for d, dn, fn in os.walk(ROOT):
    dn[:] = [x for x in dn if x != ".git"]
    for x in dn: dirs.append(os.path.join(d, x))
    for x in fn:
        if x.startswith("release_check_report_"): continue   # reports written by this script
        files.append(os.path.join(d, x))
files.sort(); dirs.sort()
R_ = {rel(f): f for f in files}
if not files:
    print("No files found in", ROOT); sys.exit(2)

TEXT_EXT = {".md", ".txt", ".cff", ".r", ".py", ".js", ".json", ".css", ".bat", ".ps1", ".svg", ".yml", ".yaml", ".html", ".gitignore", ".gitattributes", ""}
def is_text(path):
    ext = os.path.splitext(path)[1].lower()
    base = os.path.basename(path).lower()
    if base in (".gitignore", ".gitattributes", "license"): return True
    if base.endswith(".min.js"): return False
    return ext in TEXT_EXT and ext != ""

# ---------- 1. required files ----------
required = """README.md LICENSE CITATION.cff CHANGELOG.md CONTRIBUTING.md THIRD_PARTY_NOTICES.md .gitignore .gitattributes
START_HERE.txt QUICKSTART.txt KNOWN_LIMITS.txt R_PATH_EXAMPLE.txt RUN_ANY_WORKBOOK.bat
0_Check_R/0_CHECK_R.bat 0_Check_R/check_r.R 0_Check_R/README_CHECK.txt
1_Input_Contract/GUIsmores_Input_TEMPLATE_v0.1.xlsx 1_Input_Contract/input-contract-v0.1.md
2_R_Wrappers/run_model.R 2_R_Wrappers/rgui_common.R 2_R_Wrappers/model_bacon.R 2_R_Wrappers/model_clam.R 2_R_Wrappers/model_plum.R
2_R_Wrappers/model_coffee.R 2_R_Wrappers/model_tools.R 2_R_Wrappers/model_tools2.R 2_R_Wrappers/model_tools3.R 2_R_Wrappers/model_tools4.R
2_R_Wrappers/RUN_MODEL.bat 2_R_Wrappers/pick_workbook.ps1 2_R_Wrappers/README_RUN.txt
3_Validation/validate_agemodels.R 3_Validation/VALIDATE_AGEMODELS.bat 3_Validation/GUIsmores_vs_plainR_validation_table.xlsx
4_GUI/GUIsmores.html 4_GUI/README_GUI.txt 4_GUI/logo/logo_full.png 4_GUI/logo/icon.svg 4_GUI/source/build_gui.py 4_GUI/source/core.js 4_GUI/source/ui.js
My_Runs/_RUN_FOLDER_MARKER.txt My_Runs/README_My_Runs.txt""".split()
examples = ["Example1_Lake_fictional", "Example2_Bay_marine_fictional", "Example3_Pond_Pb210_fictional", "Example4_Strat_and_Rings_fictional",
            "Example4b_Strat_exact_gap_fictional", "Example4c_Strat_normal_gap_fictional", "Example7_Date_tools",
            "Example08_Bacon_MSB2K_rbacon", "Example09_Bacon_RLGH3_rbacon", "Example10_clam_Example_clam", "Example11_rplum_HP1C_rplum",
            "Example12_rplum_LL14_rplum", "Example13_coffee_mystrat", "Example14_coffee_undated_example", "Example15_coffee_gaps_example",
            "Example16_coffee_block_example", "Example17_coffee_rings_mytree", "Example18_coffee_rings_Ulandryk"]
required += [f"1_Input_Contract/{e}.xlsx" for e in examples]
missing = [r for r in required if r not in R_]
for m in missing: FAIL(f"missing required file: {m}")

# ---------- 2. files that must not be there ----------
bad_names = [
    (r"spencer|singletary|jones.?lake", "Spencer et al. (2017) material (omitted by decision 2026-12-01)"),
    (r"^r_path\.txt$", "personal R_PATH.txt (R_PATH_EXAMPLE.txt is the one that ships)"),
    (r"^rplots\.pdf$", "stray Rplots.pdf"),
    (r"^check_report_.*\.txt$", "check report from a run"),
    (r"_report_20\d{6}_\d{6}\.txt$", "validation report from a run"),
    (r"_(summary|pairs)_20\d{6}_\d{6}\.(csv|xlsx)$", "validation summary from a run"),
    (r"^radiocarbon_workbench\.html$", "old-named page"),
    (r"^radiocarbon_input_template", "old-named template"),
    (r"^~\$", "Office lock/temp file"),
    (r"^thumbs\.db$|^\.ds_store$", "system file"),
]
for f in files:
    b = os.path.basename(f).lower()
    for pat, why in bad_names:
        if re.search(pat, b): FAIL(f"should not be in the repository: {rel(f)}  ({why})")
for d in dirs:
    b = os.path.basename(d).lower()
    if b == "results": FAIL(f"should not be in the repository: {rel(d)}/  (run output)")
    if re.search(r"_work_20\d{6}", b): FAIL(f"should not be in the repository: {rel(d)}/  (validation work folder)")
    if b in ("claude outputs", "__pycache__", "node_modules"): FAIL(f"should not be in the repository: {rel(d)}/")
for f in files:
    r = rel(f)
    if r.startswith("My_Runs/") and r not in ("My_Runs/_RUN_FOLDER_MARKER.txt", "My_Runs/README_My_Runs.txt"):
        FAIL(f"My_Runs must hold only its two small files, found: {r}")
    if os.path.getsize(f) > 5 * 1024 * 1024: WARN(f"large file (over 5 MB): {r}  ({os.path.getsize(f)//1024} KB)")

# ---------- 3. leftovers in text files ----------
scan = [
    (re.compile(r"CONFIRM"), "open CONFIRM placeholder", "todo"),
    (re.compile(r"spencer|singletary|jones lake", re.I), "Spencer et al. (2017) mention", "fail"),
    (re.compile(r"send it to claude|send (?:them|this) to claude|give (?:it|this) to claude", re.I), "'send it to Claude' wording", "fail"),
    (re.compile(r"lanec(?!@uncw\.edu)\b|C:\\Users\\[A-Za-z]+\\(?:Desktop|Documents)", re.I), "personal user path", "fail"),
    (re.compile(r"\b[EHD]:\\Documents\\"), "hard-coded drive path", "fail"),
    (re.compile(r"Radiocarbon_GUI|GUIsmores_test"), "old folder name", "warn"),
    (re.compile(r"\beach other\b", re.I), "'each other' (house rule: 'one another')", "warn"),
]
skip_scan = {"docs/maintainers/release_check.py", "docs/maintainers/REPO_CONTENTS.md", "docs/maintainers/RELEASE_CHECKLIST.md", ".gitignore"}
todo_count = 0
hits = {}
for r, f in R_.items():
    if r in skip_scan or not is_text(f): continue
    if r.startswith("4_GUI/source/dev_tests/") or r.endswith("schema.json") or r.endswith("examples.json"): pass
    try: txt = open(f, encoding="utf-8", errors="replace").read()
    except Exception as e: WARN(f"could not read {r}: {e}"); continue
    for i, line in enumerate(txt.split("\n"), 1):
        for rx, label, kind in scan:
            if rx.search(line):
                if label.startswith("'each other'") and re.search(r"one another", line, re.I): continue
                key = (r, label, kind)
                hits.setdefault(key, []).append(i)
for (r, label, kind), lines in sorted(hits.items()):
    msg = f"{label}: {r} line{'s' if len(lines) > 1 else ''} {', '.join(map(str, lines[:5]))}{' ...' if len(lines) > 5 else ''}"
    if kind == "fail": FAIL(msg)
    elif kind == "warn": WARN(msg)
    else: todo_count += len(lines); NOTE("TO RESOLVE BEFORE RELEASE - " + msg)

# ---------- 4. Windows launchers ----------
for r, f in R_.items():
    if r.lower().endswith((".bat", ".ps1")):
        data = open(f, "rb").read()
        lf_only = len(re.findall(rb"(?<!\r)\n", data))
        if lf_only: FAIL(f"launcher has {lf_only} line(s) without Windows line endings (CRLF): {r}")
        if r.lower().endswith(".bat") and any(b > 127 for b in data): WARN(f"launcher contains non-ASCII characters (cmd.exe may misread them): {r}")

# ---------- 5. workbooks ----------
for r, f in R_.items():
    if not r.lower().endswith(".xlsx"): continue
    try:
        z = zipfile.ZipFile(f)
        bad = z.testzip()
        if bad: FAIL(f"workbook is damaged (bad part {bad}): {r}"); continue
        names = z.namelist()
        if "xl/workbook.xml" not in names: FAIL(f"not an Excel workbook (no xl/workbook.xml): {r}"); continue
        wbx = z.read("xl/workbook.xml").decode("utf-8", "replace")
        sheets = re.findall(r'<sheet [^>]*name="([^"]+)"', wbx)
        if any("Published_Table1" in s for s in sheets): FAIL(f"workbook has a Published_Table1 sheet: {r}")
        for part in names:
            if part.endswith(".xml") and ("sharedStrings" in part or part.startswith("xl/worksheets/")):
                t = z.read(part).decode("utf-8", "replace")
                if re.search(r"spencer|singletary|jones lake", t, re.I):
                    FAIL(f"workbook text mentions Spencer/Singletary/Jones Lake: {r} ({part})"); break
    except zipfile.BadZipFile:
        FAIL(f"workbook cannot be opened (not a valid zip): {r}")

# ---------- page ----------
page = R_.get("4_GUI/GUIsmores.html")
if page:
    t = open(page, encoding="utf-8", errors="replace").read()
    if os.path.getsize(page) < 900_000: WARN("GUIsmores.html is smaller than expected (under 0.9 MB); is ExcelJS inside?")
    if "ExcelJS" not in t or "MIT" not in t: FAIL("GUIsmores.html does not carry the ExcelJS MIT notice")
    if "window.SCHEMA" not in t or "window.EXAMPLES" not in t: FAIL("GUIsmores.html is missing its schema or examples block")
    m = re.search(r"RGUI_BUILD='(\d{8}-\d{4})'", t)
    NOTE(f"page build stamp: {m.group(1) if m else 'not found'}")

# ---------- 6. version consistency ----------
def read(r):
    f = R_.get(r)
    return open(f, encoding="utf-8", errors="replace").read() if f else ""
cff = read("CITATION.cff"); chg = read("CHANGELOG.md")
mv = re.search(r"^version:\s*([\d.]+)", cff, re.M); mc = re.search(r"^## \[([\d.]+)\]", chg, re.M)
if mv and mc and mv.group(1) != mc.group(1): FAIL(f"version differs: CITATION.cff {mv.group(1)} vs CHANGELOG.md {mc.group(1)}")
elif mv: NOTE(f"version {mv.group(1)} (CITATION.cff and CHANGELOG.md agree)" if mc else f"version {mv.group(1)}")
pk = re.compile(r"\b(R|rbacon|clam|rplum|coffee|rice|rintcal) (\d+\.\d+\.\d+)\b")
sets = {}
for r in ("README.md", "KNOWN_LIMITS.txt"):
    sets[r] = set(pk.findall(read(r)))
if all(sets.values()) and len({frozenset(s) for s in sets.values()}) > 1:
    FAIL("tested package versions differ between README.md and KNOWN_LIMITS.txt: " + " | ".join(f"{k}: {sorted(v)}" for k, v in sets.items()))
rg = read("2_R_Wrappers/rgui_common.R")
mt = re.search(r"R 4\.\d+[^\n]{0,200}rintcal \d+\.\d+\.\d+", rg)

# ---------- 7. R syntax ----------
def find_rscript():
    p = shutil.which("Rscript")
    if p: return p
    best = None
    for base in [os.environ.get("ProgramFiles", r"C:\Program Files"), os.path.join(os.environ.get("LOCALAPPDATA", ""), "Programs")]:
        for c in glob.glob(os.path.join(base, "R", "R-*", "bin", "Rscript.exe")):
            m = re.search(r"R-(\d+)\.(\d+)", c)
            key = (int(m.group(1)), int(m.group(2))) if m else (0, 0)
            if best is None or key >= best[0]: best = (key, c)
    return best[1] if best else None
rfiles = sorted(f for r, f in R_.items() if r.lower().endswith(".r"))
rs = find_rscript()
if not rs:
    WARN("R was not found, so the syntax check of the .R files was skipped")
elif rfiles:
    code = ('args <- commandArgs(TRUE); bad <- 0\n'
            'for (f in args) { r <- try(parse(f, encoding = "UTF-8"), silent = TRUE)\n'
            '  if (inherits(r, "try-error")) { bad <- bad + 1; cat("SYNTAX ERROR in", f, ":", as.character(r), "\\n") } }\n'
            'cat("R_FILES_CHECKED", length(args), "ERRORS", bad, "\\n")\n')
    tmp = os.path.join(tempfile.gettempdir(), "gui_release_parse.R")
    open(tmp, "w").write(code)
    try:
        out = subprocess.run([rs, tmp] + rfiles, capture_output=True, text=True, timeout=300)
        txt = (out.stdout or "") + (out.stderr or "")
        m = re.search(r"R_FILES_CHECKED (\d+) ERRORS (\d+)", txt)
        if not m: WARN("the R syntax check did not finish normally: " + txt.strip()[:300])
        elif int(m.group(2)) > 0:
            for line in txt.splitlines():
                if line.startswith("SYNTAX ERROR"): FAIL(line.replace(ROOT, "").strip()[:300])
        else: NOTE(f"R syntax check: {m.group(1)} .R files parse without errors (R: {rs})")
    except Exception as e:
        WARN(f"the R syntax check could not run: {e}")

# ---------- report ----------
ts = datetime.datetime.now().strftime("%Y%m%d_%H%M%S")
outfile = os.path.join(HERE, f"release_check_report_{ts}.txt")
L = []
L.append("GUIsmores release check  " + datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S"))
L.append("Folder checked: " + ROOT)
L.append(f"Files: {len(files)}   Folders: {len(dirs)}   Total size: {sum(os.path.getsize(f) for f in files)//1024} KB")
L.append("")
L.append(f"RESULT: {'PASS' if not fails else 'FAIL'}   ({len(fails)} problems, {len(warns)} warnings, {todo_count} placeholders to resolve)")
L.append("")
if fails: L.append("PROBLEMS (fix these before release)"); L += ["  - " + x for x in fails]; L.append("")
if warns: L.append("WARNINGS (look at these)"); L += ["  - " + x for x in warns]; L.append("")
if notes: L.append("NOTES"); L += ["  - " + x for x in notes]; L.append("")
L.append("MANIFEST (md5, size, path) - attach to the release if you wish")
for r in sorted(R_):
    f = R_[r]
    h = hashlib.md5(open(f, "rb").read()).hexdigest()
    L.append(f"{h}  {os.path.getsize(f):>9}  {r}")
open(outfile, "w", encoding="utf-8").write("\n".join(L) + "\n")
print("\n".join(L[:L.index("MANIFEST (md5, size, path) - attach to the release if you wish")]))
print("Full report with the md5 manifest:", outfile)
sys.exit(1 if fails else 0)
