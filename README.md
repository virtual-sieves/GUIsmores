<p align="center">
  <img src="4_GUI/logo/logo_full.png" alt="GUIsmores logo" width="480">
</p>

# GUIsmores

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25530454.svg)](https://doi.org/10.5281/zenodo.25530454)

**GUI Simplification for Models Of Radioisotope-dated Environmental Samples** (say "gooey s'mores")

GUIsmores is a point-and-click front end for the R packages by Maarten Blaauw that build radiocarbon and <sup>210</sup>Pb age models and calibrate radiocarbon dates. You fill in an Excel workbook (the included web page helps you fill it in and check it), double-click a launcher, and R runs the model and writes a results workbook and figures. You do not need to write R code.

> **Status: version 0.1.0, a pre-release prototype.** It was written for students with little or no R experience. It has been tested on one Windows computer (see [Tested with](#tested-with)). Please read [KNOWN_LIMITS.txt](KNOWN_LIMITS.txt) before using it for research.

GUIsmores is an independent project. It calls the R packages unchanged and does not modify or replace them. It is not an official product of the packages' author.

## What it does

| Group | What you can run | R package that does the work |
|---|---|---|
| Age-depth models | Bacon (Bayesian), clam (classical) | `rbacon`, `clam` |
| <sup>210</sup>Pb dating | Bayesian <sup>210</sup>Pb age-depth models, optionally with <sup>14</sup>C dates | `rplum` |
| Ordered dates and tree rings | Stratigraphic-order sequences (with undated levels and exact or normal gaps), tree-ring wiggle matching | `coffee` |
| Date tools | Calibrate, Convert (age scales), Pool, Weighted mean, Overlap, Older or younger, Time span, Combine as one, Contaminate, Muck, Push normal, Reservoir (nearest shells), Sim date, howmuchC14 | `rice`, `rintcal` |

Features of the page and launcher:

- One Excel workbook is the input, with one sheet per tool. The page offers a grid with paste-from-Excel, pick-lists, live checks, a blank template for every sheet, and 18 one-click worked examples (7 fictional teaching examples and the 11 example cores that ship with the R packages).
- Every setting that changes a result is written down: units are never guessed, and the `Run_info` sheet of each results workbook lists the settings actually passed, the R and package versions, and any warnings.
- Results: a results workbook (Excel), figures (PNG and PDF), the packages' own output files, and a run log, one folder per run. The page can show them.
- Figure options: color presets (including a color-blind-safe one and RGB and CMYK presets), fonts, sizes, axis limits and ticks.
- Works offline. Nothing is uploaded. The only download is the set of R packages from CRAN the first time you run the check.

## Quick start (Windows)

1. Get the files: click **Code**, then **Download ZIP**, and unzip into a folder with a short path and no spaces, for example `C:\GUIsmores`. Avoid OneDrive-synced folders.
2. Install R if you do not have it (free, <https://cran.r-project.org>). [QUICKSTART.txt](QUICKSTART.txt) walks through it click by click.
3. Double-click `0_Check_R\0_CHECK_R.bat`. It installs the R packages for you (no administrator rights needed) and runs three tiny test runs.
4. Open `4_GUI\GUIsmores.html` in Chrome or Edge. Pick a worked example (for example "Example Lake") or click "Start here: new model".
5. On the last step, choose the `My_Runs` folder, then double-click the `Run_<name>.bat` the page saves there.

### Which file should I read?

- [START_HERE.txt](START_HERE.txt): read this first. One page with the first-time steps, what is in each folder, and how to cite the R packages.
- [QUICKSTART.txt](QUICKSTART.txt): for someone who has never used R. Installing R click by click, the one-time check, keeping versions steady, and a short Mac and Linux section.
- [4_GUI/README_GUI.txt](4_GUI/README_GUI.txt): how to use the web page (entering data, model options, figures, results).
- [2_R_Wrappers/README_RUN.txt](2_R_Wrappers/README_RUN.txt): what each setting does and what the R code writes. For maintainers and advanced users; you do not need it to run a model.
- [KNOWN_LIMITS.txt](KNOWN_LIMITS.txt): what this version does not do yet.

Mac and Linux: the R code is not Windows-specific, but only Windows `.bat` launchers exist so far. From Terminal, in the package folder, two commands do the same job: `Rscript 0_Check_R/check_r.R 0_Check_R` (the check) and `Rscript 2_R_Wrappers/run_model.R 2_R_Wrappers My_Runs/Example_Lake/Example_Lake.xlsx` (a run; the page saves your workbook in a folder of its own name inside `My_Runs`, so use the path to your own `.xlsx` in place of the example). The page works in any recent Chrome or Edge, and the `.xlsx` it saves is the file to use (ignore the Windows launcher it also writes). This route has been run successfully on a Mac with the Example Lake example (one tester). It has not been tested on Linux or with the other examples, so treat it as experimental; see the Mac and Linux section of [QUICKSTART.txt](QUICKSTART.txt).

## Tested with

R 4.6.0, rbacon 4.0.1, clam 2.6.3, rplum 1.0.0, coffee 0.4.3, rice 2.3.0 and rintcal 1.4.2, on Windows. The launchers print the versions at the start of every run and say when yours differ from these. Newer versions of two packages were also checked on 2026-12-01 with the coffee comparison and the young-date check (see `3_Validation`): coffee 0.5.0 (from the package author's r-universe; CRAN showed 0.4.3 at the time) and rice 2.4.1 gave the same results as coffee 0.4.3 and rice 2.3.0. The coffee 0.5.0 fix to the upper end of its own 95% range does not affect GUIsmores, which computes its ranges itself. Other versions may work but are untested.

## How it was checked

The age models (Bacon, clam, rplum, coffee strat and rings) were run on the example cores that ship with the R packages, once by calling the package directly and once through GUIsmores, with the same settings and random seed, and compared depth by depth. Of 16 cases, 15 gave identical results (a 0-year difference in the median or best age and in both 95% bounds; coffee tables are rounded to 0.1 yr by GUIsmores). The 16th, coffee's `gaps_example` as shipped, contains a gamma gap, which GUIsmores does not support. The date tools were compared with direct calls to `rice`.

These checks show that GUIsmores passes the data and settings to the packages unchanged and reports their results unchanged. They are **not** a test of the packages' own statistics. The result table is in [3_Validation/GUIsmores_vs_plainR_validation_table.xlsx](3_Validation/GUIsmores_vs_plainR_validation_table.xlsx); the scripts to repeat the checks are in `3_Validation`.

## Repository layout

```
0_Check_R/          R and package check (double-click 0_CHECK_R.bat)
1_Input_Contract/   blank Excel template, example workbooks, description of the input layout
2_R_Wrappers/       the R code that reads the workbook, calls the packages and writes results
3_Validation/       scripts and result table for the GUIsmores-versus-plain-R checks
4_GUI/              the web page (GUIsmores.html), its source, tests and logo
My_Runs/            where your workbooks, launchers and results go (empty in this repository)
docs/maintainers/   notes for people who maintain or publish this repository
```

The numbered folders and their relative positions matter: the launchers find `2_R_Wrappers` relative to `My_Runs`. Do not rename or move them.

To rebuild the page from its source, see `4_GUI/source/build_gui.py`.

## Citing

Please cite the R packages that did the work (the `Run_info` sheet of each results workbook lists the versions) and the model papers. The list of references is in [START_HERE.txt](START_HERE.txt). To cite GUIsmores itself, use: Lane CS and Bresnahan PJ (2026) GUIsmores: GUI simplification for models of radioisotope-dated environmental samples [software, version 0.1.0]. Zenodo. <https://doi.org/10.5281/zenodo.25530454>. The **Cite this repository** button on GitHub gives the same citation in other formats.

## Getting help and reporting problems

Open an issue and choose the bug-report template. Please attach the `PROBLEMS_<date>.txt` or `run_log.txt` file from the run and the workbook you used (remove anything you do not want to share). See [CONTRIBUTING.md](CONTRIBUTING.md).

## License

Copyright (C) 2026 Chad Lane and Phil Bresnahan. GUIsmores is released under the [GNU General Public License v3.0 or later](LICENSE). The page bundles ExcelJS (MIT license); see [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md). The R packages that GUIsmores calls are installed separately from CRAN under their own licenses and are not part of this repository.

## Acknowledgments

GUIsmores exists because of Maarten Blaauw's R packages (clam, rbacon, rplum, coffee, rice and rintcal) and the calibration curves of the IntCal working groups. The name is a tribute to the food-themed names of those packages. We also thank Maarten Blaauw for reviewing earlier drafts of the manuscript and of the software and for useful, constructive comments and advice.

Development note: the code, workbooks and documents in this repository were developed with the assistance of Claude (Anthropic) under the direction of the authors, who reviewed and tested the results.

## Author

Chad Lane and Phil Bresnahan (both at the Department of Earth and Ocean Sciences, University of North Carolina Wilmington), who also maintain this repository.
