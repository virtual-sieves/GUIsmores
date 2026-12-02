# Release checklist for v0.1.0

Tick each box before pressing "Publish release". Items 1 to 4 are the "release check" the project has been deferring until the GUI touch-ups finish.

## A. Technical checks (on the final build)

- [ ] 1. Assemble the final folder (copy the live package, remove what `REPO_CONTENTS.md` lists as out, copy the new and edited files over it), then double-click `docs\maintainers\RELEASE_CHECK.bat`. It lists missing files, files that should not be there, leftover placeholders, launcher line endings, damaged workbooks and R syntax errors, and writes the md5 manifest. Result must be PASS apart from the placeholders you are still resolving.
- [ ] 2. 16-case comparison rerun on the final build (`3_Validation\VALIDATE_AGEMODELS.bat`); result table updated if anything changed.
- [ ] 3. Every worked example run through the real packages from the page, with report and figures.
- [ ] 4. Clean-room test: a person with no R installed follows `QUICKSTART.txt` from a fresh download of the repository ZIP. Record anything unclear.
- [ ] 5. Open checks from the last working session: `VALIDATE_CUT.bat` rerun (expect ALL CHECKS PASSED); dark-mode look of the page headers; renamed Settings labels fit.
- [ ] 6. Delete `R_PATH.txt` from the package root (leftover from the version-pinning test).

## B. Text and legal

- [ ] 7. Every `<<CONFIRM ...>>` and `CONFIRM` marker in the new files is resolved (search the repository for `CONFIRM`).
- [ ] 8. `4_GUI/README_GUI.txt`: last paragraph corrected (the page source is now in `4_GUI/source`).
- [ ] 9. `3_Validation` table, Notes sheet, the mytree note says "Reported to the package author as a question". Make that true (the Blaauw reply is still a draft) or reword it before the table goes public.
- [ ] 10. License decided (GPL-3.0-or-later) and, if UNCW requires it, cleared with the research or technology-transfer office.
- [ ] 11. Confirm none of the Spencer et al. (2017) material is in the repository (decided 2026-12-01: omitted entirely). `grep` or the GitHub search box for `Spencer`, `Jones` and `Singletary` should find nothing outside `docs/maintainers` and `.gitignore`.
- [ ] 12. Package citations for coffee, rice and rintcal in `START_HERE.txt` confirmed (use `citation("rice")` in R).
- [ ] 13. Blaauw: the repository wraps his packages and the name is a tribute to them, so a short courtesy note before it goes public is still worth sending (he is not listed as an author or host). Chad sends it himself.
- [ ] 13b. Phil Bresnahan's affiliation and ORCID added to `CITATION.cff` and the README; author order confirmed (currently Lane, Bresnahan).
- [ ] 13c. Copyright holder decided (you and Phil, or UNCW). The GPL does not require a name in the README, but add a copyright line to the source files if you want one.

## C. On GitHub

- [ ] 14. Organization `virtual-sieves` exists with you and Phil Bresnahan as owners; repository `virtual-sieves/GUIsmores` created and files uploaded (`PUBLISHING_STEPS.md`).
- [ ] 15. Release `v0.1.0` marked **pre-release**, with the ZIP of the package attached.
- [ ] 16. Optional: connect the repository to Zenodo for a DOI, then add the DOI to `CITATION.cff` and the README.
- [ ] 17. Open the repository in a private browser window and check the README, the logo and the "Cite this repository" button.
