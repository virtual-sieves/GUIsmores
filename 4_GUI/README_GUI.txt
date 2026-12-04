GUIsmores - how to use the page (version 0.1)
=============================================
GUI Simplification for Models Of Radioisotope-dated Environmental Samples (pronounced "gooey s'mores").
Open GUIsmores.html by double-clicking it (Chrome or Edge recommended). It works offline; nothing is uploaded.
The title bar shows a build stamp. After an update, reload with Ctrl+F5 so the page you see is the new one.

New to R? Open QUICKSTART.txt in the package folder (installing R, the one-time check, keeping versions steady). The opening page also has a
"First time on this computer?" panel.

Three buttons on the opening page:
  Start here: new model   a few plain-language steps: what you want to do, your data, settings, check, save and run.
  Open a workbook         continue with an input .xlsx (from this page or from the Excel template); it opens at the Check step.
  View results            look at a finished run (see below). The Results button in the top bar does the same.
Two views, switched in the top bar once you have started:
  Guided                  the step-by-step view that "Start here: new model" opens.
  All sheets              every sheet at once; each tool has a Run Yes/No switch and its own sheet. Use it when you know what you need.

Entering data: type, or copy cells in Excel and paste into the grid. Every sheet has a button for a blank Excel template
(correct headers, pick-lists) and a button to import that sheet back. Yellow header = required. Click the (i) next to a column
title to see what the column does and which values are allowed ("Column help" lists all columns of the sheet at once).
Pick-lists appear wherever the choices are fixed.

Model options: pick the Model, then the Parameter (only that model's options are offered), then the Value and Unit; Unit and Value become
pick-lists when the choices are fixed. Under the table, "What your rows mean" explains each option you used (what it does, unit, allowed
values, default, and the R function it goes to); "All options for every model and tool" lists everything.

Examples: the fictional worked examples fill every column that applies, so you can see what each column does. The eleven example
cores from the R packages (rbacon, clam, rplum and coffee) are the cores used to check GUIsmores against plain R; they fill only
what the packages' own data files contain.

Figures (colours, font, size, layout): a settings group with presets, colour pickers and a live sketch. See the Settings page. It also holds the axis limits, tick intervals, tick direction, minor ticks and grid lines of the age-depth figures, and the RGB (screen) and CMYK (print) presets. The Colour-blind safe preset uses blue (included dates) and orange (excluded dates), with no red or green; Bacon's and rplum's own figure (histograms, priors, mean line) follows the preset too, unless the preset is Default.

Save: "Save workbook and launcher" writes <name>.xlsx and Run_<name>.bat into the folder you choose
(Chrome/Edge; other browsers download both files - put them in the same folder).
Double-click the .bat to run (needs the 2_R_Wrappers folder).

View results: click Results, then "Look in my run folder" (the My_Runs folder you chose when saving) or "Choose a folder...". The page lists
every run it finds (a folder holding a *_results.xlsx), newest first. Open one to see: Overview (did it finish, warnings, files),
Figures (click to enlarge, save the PNG, open the PDF) and Tables (every sheet of the results workbook; click a column title to sort,
type to filter, "Copy table" to paste into Excel, or save as CSV). A run that stopped because the workbook had problems shows the list of problems.
In browsers that cannot remember a folder, "Choose a folder..." or "Choose files instead..." works the same way.

Prototype limits: checks in the page are a first pass (full for Settings, Dates and Tool_Calibrate; basic for the other sheets).
R repeats every check strictly. The viewer shows the tables and pictures R wrote; it does not redraw figures.

The page is one file with everything inside it. ExcelJS (MIT licence, Guyon Roche and contributors) is bundled inside the page. The editable source of the page (4_GUI/source, built with build_gui.py) and its developer checks (4_GUI/source/dev_tests) are included in this repository.
