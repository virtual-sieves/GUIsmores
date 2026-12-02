# What goes into the repository, and what stays out

The repository is the student package (`GUIsmores_v0.1`) minus everything that a run or a check produced.

## In

| Path | Notes |
|---|---|
| `README.md`, `LICENSE`, `CITATION.cff`, `CHANGELOG.md`, `CONTRIBUTING.md`, `THIRD_PARTY_NOTICES.md`, `.gitignore`, `.gitattributes`, `.github/` | new files for GitHub |
| `START_HERE.txt`, `QUICKSTART.txt`, `KNOWN_LIMITS.txt`, `R_PATH_EXAMPLE.txt`, `RUN_ANY_WORKBOOK.bat` | as in the package |
| `0_Check_R/` | `0_CHECK_R.bat`, `check_r.R`, `README_CHECK.txt` only |
| `1_Input_Contract/` | template, the example workbooks, `input-contract-v0.1.md` (not the `Results` folders) |
| `2_R_Wrappers/` | all R files, `RUN_MODEL.bat`, `pick_workbook.ps1`, `README_RUN.txt` |
| `3_Validation/` | scripts (`*.R`), launchers (`*.bat`), `GUIsmores_vs_plainR_validation_table.xlsx` |
| `4_GUI/` | `GUIsmores.html`, `README_GUI.txt`, `logo/`, `source/` (including `dev_tests/` and `examples_src/`) |
| `docs/maintainers/` | the three notes plus `release_check.py` and `RELEASE_CHECK.bat` (the maintainer's release check) |
| `My_Runs/` | only `_RUN_FOLDER_MARKER.txt` and `README_My_Runs.txt` (the launchers need the folder to exist) |

## Out (the `.gitignore` keeps them out)

- `My_Runs/*` run folders (about 380 files from test runs).
- Every `Results` folder.
- `0_Check_R/check_report_*.txt`.
- `3_Validation` raw reports, work folders, summaries and seed-spread files written by earlier runs (several are hundreds of kilobytes; the final comparison table stays). Attach the evidence you want to keep to the GitHub release or to a Zenodo deposit instead.
- `Claude outputs/` (manuscript drafts, figures and tables: they belong with the manuscript, not the software).
- `R_PATH.txt` (a personal setting; `R_PATH_EXAMPLE.txt` stays).
- Everything from Spencer et al. (2017), decided 2026-12-01 (the data are no longer used in the manuscript): `Example5_JonesLake_Spencer2017.xlsx` and `Example6_SingletaryLake_Spencer2017.xlsx` (in `1_Input_Contract` and in `4_GUI/source/examples_src`), `3_Validation/validate_spencer.R` and `VALIDATE_SPENCER.bat`.
- `Rplots.pdf` and any old-named files (`Radiocarbon_workbench.html`, `Radiocarbon_Input_TEMPLATE_v0.1.xlsx`).

## Files that differ from the live package

These files in the release folder were edited to remove Spencer et al. (2017) references. Copy them over the live package too if you want the two to match; otherwise the live package keeps its old text.

- `KNOWN_LIMITS.txt` (one line)
- `1_Input_Contract/input-contract-v0.1.md` (one bullet)
- `2_R_Wrappers/README_RUN.txt` and `2_R_Wrappers/model_bacon.R` (wording of one layout description and one code comment; no code change)
- `4_GUI/source/build_contract.py` (the block that built the two Spencer workbooks is removed; the rest is identical, and the trimmed builder was run and writes the template and all fictional examples)
- `4_GUI/README_GUI.txt` (last paragraph)

Because the R file `model_bacon.R` changed only in a comment, the validation table does not need to be rerun for it, but the release check (checklist section A) should still use the final files.

## Not decided yet

See `RELEASE_CHECKLIST.md`: Zenodo DOI, and the final assembly of the repository folder.
