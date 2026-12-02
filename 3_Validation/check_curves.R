# Radiocarbon GUI - check which calibration curves the installed rintcal/rice can use
# Usage: Rscript check_curves.R <this folder>
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args)) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("check_curves_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Calibration curve check\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
for (p in c("rintcal", "rice", "rbacon", "clam")) cat(p, if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "NOT INSTALLED", "\n")
d <- system.file("extdata", package = "rintcal")
cat("\nrintcal curve folder:", d, "\n")
files <- list.files(d, pattern = "\\.14C$")
cat("\nAll .14C files in that folder (", length(files), "):\n  ", paste(files, collapse = "\n  "), "\n", sep = "")
curves <- c("IntCal20", "IntCal13", "IntCal09", "IntCal04", "IntCal98", "Marine20", "Marine13", "Marine09", "Marine04", "Marine98", "SHCal20", "SHCal13")
cat("\n==================== The 13 curves the workbook allows\n")
for (cv in curves) {
  f <- paste0("3Col_", tolower(cv), ".14C"); fp <- file.path(d, f)
  cat("\n", cv, "  expected file ", f, ": ", if (file.exists(fp)) "FOUND" else "MISSING", "\n", sep = "")
  if (file.exists(fp)) {
    ln <- readLines(fp, n = 3, warn = FALSE)
    cat("  first lines: ", paste(ln, collapse = " | "), "\n", sep = "")
    cat("  line count: ", length(readLines(fp, warn = FALSE)), "\n", sep = "")
    r <- tryCatch(utils::read.table(fp), error = function(e) conditionMessage(e))
    cat("  read.table (as clam reads it): ", if (is.data.frame(r)) paste0(nrow(r), " rows x ", ncol(r), " columns, first row numeric: ", all(sapply(r[1, ], is.numeric))) else paste("FAILED:", r), "\n", sep = "")
  }
  cc <- tryCatch(rintcal::ccurve(cv), error = function(e) conditionMessage(e))
  cat("  rintcal::ccurve(\"", cv, "\"): ", if (is.matrix(cc) || is.data.frame(cc)) paste0(nrow(cc), " rows, cal BP ", round(min(cc[, 1])), " to ", round(max(cc[, 1]))) else paste("FAILED:", cc), "\n", sep = "")
  if (is.matrix(cc) || is.data.frame(cc)) {
    mid <- round(mean(range(cc[, 2])))
    cd <- tryCatch(rice::caldist(mid, 30, cc = 1, thiscurve = cc, normal = TRUE, BCAD = FALSE), error = function(e) conditionMessage(e))
    cat("  rice::caldist with this curve (test age ", mid, " +/- 30): ", if (is.matrix(cd)) paste0("ok, weighted mean ", round(sum(cd[, 1] * cd[, 2]) / sum(cd[, 2]))) else paste("FAILED:", cd), "\n", sep = "")
  }
}
cat("\nReport saved to: ", repfile, "\n", sep = "")
