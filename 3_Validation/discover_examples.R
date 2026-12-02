# GUIsmores - list the example data that ship with the R packages (read-only; changes nothing).
# Usage: Rscript discover_examples.R <this folder>
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("discover_examples_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Example data that ship with the packages\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n\n", sep = "")
for (p in c("rbacon", "clam", "rplum", "coffee", "rice", "rintcal")) {
  cat(strrep("=", 70), "\n", p, "\n", sep = "")
  if (!requireNamespace(p, quietly = TRUE)) { cat("  not installed\n\n"); next }
  cat("  version", as.character(utils::packageVersion(p)), "\n")
  root <- system.file(package = p)
  cat("  folder:", root, "\n")
  fl <- list.files(root, recursive = TRUE, include.dirs = FALSE)
  keep <- fl[!grepl("^(R|help|html|Meta|libs|doc|NAMESPACE|DESCRIPTION|INDEX|LICENSE|CITATION)(/|$)", fl) | grepl("extdata|Cores", fl)]
  keep <- keep[!grepl("\\.(rdb|rdx|rds|html|Rd)$", keep)]
  cat("  data-like files inside the package folder (", length(keep), "):\n", sep = "")
  for (f in head(keep, 80)) cat("    ", f, "  (", file.size(file.path(root, f)), " bytes)\n", sep = "")
  if (length(keep) > 80) cat("    ... and", length(keep) - 80, "more\n")
  d <- tryCatch(utils::data(package = p)$results, error = function(e) NULL)
  if (!is.null(d) && nrow(d)) { cat("  data sets available through data():\n"); for (i in seq_len(nrow(d))) cat("    ", d[i, "Item"], " - ", d[i, "Title"], "\n", sep = "") }
  else cat("  no data() sets\n")
  # first lines of small text data files, so the layout is visible
  txt <- keep[grepl("\\.(csv|txt|dat)$", keep, ignore.case = TRUE)]
  for (f in head(txt, 12)) {
    cat("\n  --- first lines of ", f, "\n", sep = "")
    ln <- tryCatch(readLines(file.path(root, f), n = 6, warn = FALSE), error = function(e) "(could not read)")
    for (l in ln) cat("    ", substr(l, 1, 150), "\n", sep = "")
  }
  cat("\n")
}
cat("Finished. Report: ", repfile, "\n", sep = "")
