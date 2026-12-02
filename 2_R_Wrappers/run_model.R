# GUIsmores - entry script, v0 (first draft)
# Usage (from RUN_MODEL.bat):  Rscript run_model.R <scripts folder> <workbook.xlsx>
# Reads the Run Yes/No flags in the workbook's Settings sheet and runs each model set to Yes.
# v0: Bacon, clam, rplum, coffee (strat and rings) and the date tools (Calibrate, Convert, Pool, Weighted mean, Overlap, Older or younger, Time span, Combine as one, Contaminate, Muck, Push normal, Reservoir, Sim date, howmuchC14) are implemented.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) {
  cat("Usage: Rscript run_model.R <scripts folder> <workbook.xlsx>\n")
  quit(status = 2)
}
# Any plot drawn without an open device goes to a null PDF device, so R never leaves an Rplots.pdf in the launcher's folder.
options(device = function(...) grDevices::pdf(NULL))
here <- normalizePath(args[1], winslash = "/", mustWork = FALSE)
wb_path <- args[2]

cat("\n  GUIsmores - run (version 0.1)\n  ---------------------------------------------\n")
cat("  R:", R.version.string, "\n")

source(file.path(here, "rgui_common.R"), local = FALSE)
source(file.path(here, "model_bacon.R"), local = FALSE)
source(file.path(here, "model_clam.R"), local = FALSE)
source(file.path(here, "model_plum.R"), local = FALSE)
source(file.path(here, "model_coffee.R"), local = FALSE)
source(file.path(here, "model_tools.R"), local = FALSE)
source(file.path(here, "model_tools2.R"), local = FALSE)
source(file.path(here, "model_tools3.R"), local = FALSE)
source(file.path(here, "model_tools4.R"), local = FALSE)
try(rgui_version_banner(), silent = TRUE)

miss <- rgui_ensure_packages("openxlsx")
if (length(miss)) {
  cat("\nThe R package 'openxlsx' is needed to read the workbook and could not be installed automatically.\n")
  cat("Please send this window's text to the person helping you.\n")
  quit(status = 1)
}

# which models are set to Yes?
if (!file.exists(wb_path)) {
  cat("\nWorkbook not found:", wb_path, "\n"); quit(status = 1)
}
op <- rgui_open_for_run(wb_path)
S0 <- op$S0; iss0 <- op$iss0
status <- rgui_run_workbook(S0, iss0, function(m) {
  if (m == "Bacon") run_bacon(wb_path)
  else if (m == "clam") run_clam(wb_path)
  else if (m == "rplum") run_plum(wb_path)
  else if (m == "coffee (strat)") run_coffee_strat(wb_path)
  else if (m == "coffee (rings)") run_coffee_rings(wb_path)
  else if (startsWith(m, "tool ")) run_tool(sub("^tool ", "", m), wb_path)
  else { cat("\n  '", m, "' is set to Yes, but it is not available in this version. Skipped.\n", sep = ""); list(ok = FALSE, error = "not available in this version") }
})
cat("\n")
quit(status = status)
