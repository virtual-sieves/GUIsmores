GUIsmores - R CHECK (Phase 0)

What this is
  A first, harmless test. It finds R on this computer, installs any missing
  radiocarbon packages (clam, rbacon, rplum, coffee, rice, rintcal and helpers)
  into YOUR personal R library (no administrator rights needed, no compiling),
  loads each one, compares their versions with the versions GUIsmores was tested
  with, and runs three short test runs.
  It only installs packages that are missing. It never updates one that is already there.

How to use
  1. Double-click 0_CHECK_R.bat
     If Windows shows a blue "protected your PC" box: More info, then Run anyway.
  2. Wait for "Finished" (5 to 15 minutes the first time).
  3. A file named check_report_YYYYMMDD_HHMMSS.txt appears in this same folder.
     Open it in Notepad. Look at section 6 (every package should say "loads OK"),
     section 6b (your versions next to the tested ones) and section 7 (three tests: OK).
     If something failed, send the report to the person who is helping you.

What it changes
  - Adds packages to your personal R library folder (shown in the report).
  - Writes the report file here.
  - Uses a temporary folder for the test runs (deleted by Windows later).
  Nothing else. It sends no data anywhere except downloading packages from CRAN.

If R is not found
  The window says so. Install R (QUICKSTART.txt, step 1). If R is installed in an
  unusual place, see R_PATH_EXAMPLE.txt in the package folder.

Which R is used
  If R_PATH.txt exists in the package folder, the R it names. Otherwise the newest R
  found in the usual install folders. The window prints "Using R at: ...".

If something fails
  That is useful information, not a problem. Send the report anyway.

More: QUICKSTART.txt in the package folder (installation, version management, troubleshooting).
