# Contributing and getting help

GUIsmores is a small research-group project, maintained by Chad Lane and Phil Bresnahan. Bug reports, questions and suggestions are welcome.

## Reporting a problem

Open an issue with the **Bug report** template. The most useful things to attach:

1. The `PROBLEMS_<date>.txt` file, or the `run_log.txt`, from the run's `Results` folder (or the text of the black window).
2. The input workbook (`.xlsx`) you used. Remove anything you do not want to share first.
3. The `Run_info` sheet of the results workbook, or the version banner printed at the start of the run (R and package versions).
4. Your Windows version and browser.

## Asking for a feature

Open an issue and describe what you are trying to do, not only the button you want. Please check [KNOWN_LIMITS.txt](KNOWN_LIMITS.txt) first; some limits come from the R packages themselves.

## Changing the code

The R code is in `2_R_Wrappers`. The web page is built from the files in `4_GUI/source` with `build_gui.py` (it writes one self-contained HTML file; do not edit `GUIsmores.html` by hand). The page tests are in `4_GUI/source/dev_tests` and run with Node.js.

House rules the code follows:

- American spelling; "fit" (not "fitted"); "one another" (not "each other"); "sample" (not "slice") for a dated sample.
- Units are never guessed. Every option that matters is stated in the results `Run_info`.
- Depth is plotted on the vertical axis with 0 at the top.
- Nothing is changed silently: a default is either visible in the workbook or recorded in `Run_info`.
- Changes that affect results should be checked with `3_Validation\VALIDATE_AGEMODELS.bat` before a pull request.

By contributing you agree that your contribution is licensed under the GNU General Public License v3.0 or later, the license of this repository.
