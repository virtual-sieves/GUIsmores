# Putting GUIsmores on GitHub (no command line)

These steps use GitHub Desktop, a free program with buttons instead of commands.

## Once

1. Make a free personal account at <https://github.com> if you do not have one (use your UNCW email so it can be verified as academic).
2. Create the shared home, `virtual-sieves`. A single login that two people share is against GitHub's terms and loses the record of who changed what, so make it an **organization** with you and Phil Bresnahan as owners: on github.com click your profile picture, **Your organizations**, **New organization**, choose the free plan, name it `virtual-sieves`, then **Invite** Phil as an owner. (If `virtual-sieves` already exists, check that you are both listed as owners under **People**.)
3. Install GitHub Desktop from <https://desktop.github.com> and sign in with your personal account.

## Create the repository

1. Finish the checklist in `RELEASE_CHECKLIST.md`, sections A and B.
2. In GitHub Desktop: **File > New repository**.
   - Name: `GUIsmores`
   - Local path: a short folder, for example `C:\GitHub` (not OneDrive)
   - Do **not** tick "Initialize with a README", and leave License and .gitignore as **None** (this repository brings its own).
3. Copy the prepared release folder (the contents, not the folder itself) into `C:\GitHub\GUIsmores`.
4. Back in GitHub Desktop the **Changes** list shows every file. Check that `My_Runs` shows only two files and that no `Results` folders, `check_report_*.txt` or `R_PATH.txt` appear.
5. Type a summary such as `Version 0.1.0` and click **Commit to main**.
6. Click **Publish repository**. In the dialog, set **Organization** to `virtual-sieves` (the repository will then live at `https://github.com/virtual-sieves/GUIsmores`, the address already in `CITATION.cff`). Choose **private** first, look it over on github.com, then change it to public in **Settings > General > Danger Zone** when ready.

## Make the release

1. On github.com open the repository, then **Releases > Draft a new release**.
2. Tag: `v0.1.0`. Title: `GUIsmores 0.1.0 (pre-release)`. Tick **Set as a pre-release**.
3. Paste the `0.1.0` entry from `CHANGELOG.md`.
4. Attach a ZIP of the package as a convenience for people who do not use GitHub.
5. **Publish release**.

## If the repository ever has to move

GitHub lets an owner transfer a repository to another account or organization (Settings > General > Danger Zone > Transfer). Issues, releases and links are kept and old links redirect. After a transfer, update `repository-code` in `CITATION.cff` and any links in the README.

## DOI (optional)

Sign in at <https://zenodo.org> with GitHub, switch the repository on, then publish a release. Zenodo mints a DOI for that release. Add it to `CITATION.cff` and the README.
