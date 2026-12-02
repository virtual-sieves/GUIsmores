My_Runs - where your runs live
==============================
This folder sits beside 2_R_Wrappers (the R tools). Keep it there: the launchers the workbook page makes for you
(Run_<name>.bat) look for the R tools in ..\2_R_Wrappers, which is only correct from this folder.

What goes here
  <name>.xlsx          an input workbook saved from the page
  Run_<name>.bat       its launcher: double-click to run the models and tools set to Yes
  Results\             created by the run, one subfolder per model run (workbook, figures, Run info, log)

First time: open GUIsmores.html (in 4_GUI), go to "Save and run", click "Choose the My_Runs folder" and pick this folder.
The page remembers it (Chrome or Edge). If your browser cannot save into folders, it downloads the files instead:
move BOTH files into this folder.
Do not delete _RUN_FOLDER_MARKER.txt.
