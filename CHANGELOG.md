# Changelog

All notable changes are listed here, newest first.

## [0.1.0] - <<CONFIRM: release date>> (pre-release)

First public release of the student prototype.

- Age models: Bacon (rbacon), clam, rplum, coffee (strat and rings).
- Date tools from rice: Calibrate, Convert, Pool, Weighted mean, Overlap, Older or younger, Time span, Combine as one, Contaminate, Muck, Push normal, Reservoir, Sim date, howmuchC14.
- One Excel input workbook with a sheet per tool; web page (`GUIsmores.html`) with a beginner wizard, a tool list, grids with live checks, 18 one-click examples, a results viewer and figure options.
- Windows launchers, an R and package check, a quickstart for first-time users, version banner in every run.
- Dates past the young end of a calibration curve are cut off at the curve's end (see KNOWN_LIMITS.txt).
- Checked against plain R on the packages' own example cores (15 of 16 cases identical; 1 not supported). See `3_Validation`.
- Tested with R 4.6.0, rbacon 4.0.1, clam 2.6.3, rplum 1.0.0, coffee 0.4.3, rice 2.3.0, rintcal 1.4.2 on Windows.
