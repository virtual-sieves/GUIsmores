# GUIsmores - why does coffee::rings() give an empty result for its own example "mytree"?
# Usage: Rscript diagnose_mytree.R <this folder>
# Repeats the steps coffee::rings() takes (coffee 0.4.3), one at a time, with and without a post-bomb curve, and reports the numbers.
# Nothing in the package folders is changed: the example file is copied to a work folder next to this script.
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args)) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("diagnose_mytree_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
options(width = 140, warn = 1)
cat("coffee::rings on mytree: step-by-step diagnosis\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
for (p in c("coffee", "rice", "rintcal")) cat(sprintf("  %-9s %s\n", p, if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "NOT INSTALLED"))
if (!all(sapply(c("coffee", "rice", "rintcal"), requireNamespace, quietly = TRUE))) { cat("A package is missing. Cannot continue.\n"); quit(status = 1) }
tr <- function(expr) tryCatch(expr, error = function(e) paste("ERROR:", conditionMessage(e)))
rng <- function(x) if (all(is.na(x))) "all NA" else paste(signif(range(x, na.rm = TRUE), 6), collapse = " to ")

work <- file.path(here, paste0("diagnose_mytree_work_", stamp)); dir.create(work, showWarnings = FALSE)
lcalib <- coffee:::l.calib
cat("\nformals of rice::caldist:\n  ", paste(names(formals(rice::caldist)), collapse = ", "), "\n", sep = "")
cat("formals of rintcal::ccurve:\n  ", paste(names(formals(rintcal::ccurve)), collapse = ", "), "\n", sep = "")

steps <- function(core, pb, normal = FALSE) {
  cat("\n", strrep("=", 100), "\nCORE ", core, "   post-bomb curve: ", if (isFALSE(pb)) "none (FALSE)" else pb, "   normal = ", normal, "\n", strrep("=", 100), "\n", sep = "")
  src <- system.file("extdata", paste0(core, ".csv"), package = "coffee")
  if (!nzchar(src)) { cat("example file not found\n"); return(invisible()) }
  dd <- file.path(work, core); dir.create(dd, showWarnings = FALSE); file.copy(src, file.path(dd, paste0(core, ".csv")), overwrite = TRUE)
  cat("raw first lines of the file:\n"); cat(paste0("   ", readLines(src, n = 4, warn = FALSE)), sep = "\n")
  dat <- read.table(file.path(dd, paste0(core, ".csv")), header = TRUE, sep = ",")
  cat("read.table: ", nrow(dat), " rows x ", ncol(dat), " columns; names: ", paste(names(dat), collapse = " | "), "\n", sep = "")
  cat("column classes: ", paste(sapply(dat, class), collapse = ", "), "\n", sep = "")
  cat("age range ", rng(dat[, 2]), "; error range ", rng(dat[, 3]), "; ring range ", rng(dat[, 4]), "; cc values ", paste(unique(dat[, 5]), collapse = ","), "\n", sep = "")
  cat("max(diff(ring)) = ", max(diff(dat[, 4])), " (must be <= 0)\n", sep = "")
  cc <- tr(rintcal::ccurve(dat[1, 5], pb))
  if (is.character(cc)) { cat("rintcal::ccurve failed: ", cc, "\n"); return(invisible()) }
  cat("curve: ", nrow(cc), " rows x ", ncol(cc), " cols. cal BP ", rng(cc[, 1]), "; 14C BP ", rng(cc[, 2]), "; sigma ", rng(cc[, 3]), "; NA cells: ", sum(is.na(cc)), "\n", sep = "")
  cat("cal BP strictly increasing: ", !is.unsorted(cc[, 1], strictly = TRUE), "\n", sep = "")
  cat("first 3 rows:\n"); print(utils::head(cc, 3)); cat("last 3 rows:\n"); print(utils::tail(cc, 3))
  times <- 3
  w1 <- which(cc[, 2] <= max(dat[, 2] + times * dat[, 3])); w2 <- which(cc[, 2] >= min(dat[, 2] - times * dat[, 3]))
  cat("curve rows with 14C <= ", max(dat[, 2] + times * dat[, 3]), ": ", length(w1), " (last row index ", if (length(w1)) max(w1) else NA, ")\n", sep = "")
  cat("curve rows with 14C >= ", min(dat[, 2] - times * dat[, 3]), ": ", length(w2), " (first row index ", if (length(w2)) min(w2) else NA, ")\n", sep = "")
  cc.min <- max(1, w1); cc.max <- min(nrow(cc), w2)
  cat("cc.min = ", cc.min, " (cal BP ", cc[cc.min, 1], "), cc.max = ", cc.max, " (cal BP ", cc[cc.max, 1], ")\n", sep = "")
  yrseq <- seq(cc[cc.max, 1], cc[cc.min, 1], by = 1)
  cat("grid for the age of ring 0: ", length(yrseq), " values, ", rng(yrseq), " cal BP\n", sep = "")
  ccc <- cbind(yrseq, approx(cc[, 1], cc[, 2], yrseq)$y, approx(cc[, 1], cc[, 3], yrseq)$y)
  cat("grid curve values NA: ", sum(is.na(ccc[, 2])), "\n", sep = "")
  ring_cal <- outer(yrseq, dat[, 4], "-")      # calendar age of every ring at every grid value
  cat("calendar ages the rings would need: ", rng(ring_cal), " cal BP (curve covers ", rng(cc[, 1]), ")\n", sep = "")
  cat("grid values where some ring falls outside the curve: ", sum(apply(ring_cal, 1, function(z) any(z < min(cc[, 1]) | z > max(cc[, 1])))), " of ", length(yrseq), "\n", sep = "")
  L <- matrix(NA_real_, length(yrseq), nrow(dat))
  for (i in seq_along(yrseq)) L[i, ] <- lcalib(yrseq[i] - dat[, 4], dat[, 2], dat[, 3], cc = ccc, normal = normal, t.a = 3, t.b = 4)
  cat("likelihood table: zeros ", sum(L == 0), ", NA/NaN ", sum(is.na(L)), ", range of non-zero values ", rng(L[L > 0]), "\n", sep = "")
  cat("grid values with ALL dates > 0: ", sum(apply(L > 0, 1, all)), "\n", sep = "")
  cat("number of dates with a zero likelihood somewhere on the grid, per date (first 21): ", paste(colSums(L == 0), collapse = " "), "\n", sep = "")
  probs <- apply(L, 1, prod)
  cat("product over dates: min ", signif(min(probs), 4), ", max ", signif(max(probs), 4), ", sum ", signif(sum(probs), 4), ", number > 0: ", sum(probs > 0), "\n", sep = "")
  lp <- rowSums(log(L)); cat("log-likelihood: ", rng(lp[is.finite(lp)]), "; finite on ", sum(is.finite(lp)), " grid values\n", sep = "")
  pn <- probs / sum(probs); cat("after normalising: NaN ", sum(is.nan(pn)), "; above cutoff 1e-06: ", sum(pn > 1e-6, na.rm = TRUE), "\n", sep = "")
  if (sum(pn > 1e-6, na.rm = TRUE) > 0) { w <- which.max(pn); cat("mode of ring-0 age: ", yrseq[w], " cal BP (prob ", signif(pn[w], 4), ")\n", sep = "") }
  invisible(dat)
}

sf <- function(...) tryCatch(steps(...), error = function(e) cat("STEP FAILED: ", conditionMessage(e), "\n"))
for (core in c("mytree", "Ulandryk")) for (pb in list(FALSE, 1)) sf(core, pb)
sf("mytree", FALSE, normal = TRUE)

cat("\n", strrep("=", 100), "\nThe real coffee::rings() call (draw = FALSE, talk = FALSE)\n", strrep("=", 100), "\n", sep = "")
for (core in c("mytree", "Ulandryk")) for (pb in list(FALSE, 1)) {
  cat("\n-- ", core, ", postbomb = ", if (isFALSE(pb)) "FALSE" else pb, "\n", sep = "")
  cd <- file.path(work, paste0("real_", core, "_", if (isFALSE(pb)) "none" else pb)); dir.create(file.path(cd, core), recursive = TRUE, showWarnings = FALSE)
  file.copy(system.file("extdata", paste0(core, ".csv"), package = "coffee"), file.path(cd, core, paste0(core, ".csv")))
  w <- character(); m <- character()
  r <- tryCatch(withCallingHandlers(coffee::rings(name = core, tree.dir = cd, ask = FALSE, talk = FALSE, draw = FALSE, postbomb = pb),
                  warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }, message = function(x) { m <<- c(m, conditionMessage(x)); invokeRestart("muffleMessage") }),
                error = function(e) paste("ERROR:", conditionMessage(e)))
  cat("result: ", if (is.character(r)) r else "finished without error", "\n", sep = "")
  if (length(w)) cat("warnings: ", paste(unique(w), collapse = " | "), "\n", sep = "")
  if (length(m)) cat("messages: ", paste(trimws(m), collapse = " | "), "\n", sep = "")
  pf <- list.files(cd, pattern = "_probs\\.txt$", recursive = TRUE, full.names = TRUE)
  if (length(pf)) { x <- readLines(pf[1]); cat("probability file: ", length(x), " lines; first lines: ", paste(utils::head(x, 3), collapse = " / "), "\n", sep = "") }
}

cat("\n", strrep("=", 100), "\nrice::caldist on each mytree date (this is the call in coffee's final 'fit' step), with and without a post-bomb curve\n", strrep("=", 100), "\n", sep = "")
dat <- read.table(system.file("extdata", "mytree.csv", package = "coffee"), header = TRUE, sep = ",")
for (i in seq_len(nrow(dat))) {
  a <- tr({ x <- rice::caldist(dat[i, 2], dat[i, 3], dat[i, 5]); paste("ok,", nrow(x), "rows, cal BP", rng(x[, 1])) })
  b <- if ("postbomb" %in% names(formals(rice::caldist))) tr({ x <- rice::caldist(dat[i, 2], dat[i, 3], dat[i, 5], postbomb = 1); paste("ok,", nrow(x), "rows, cal BP", rng(x[, 1])) }) else "(caldist has no postbomb argument)"
  cat(sprintf("date %2d (14C %3d +/- %d): no post-bomb: %s\n                          postbomb=1 : %s\n", i, dat[i, 2], dat[i, 3], a, b))
}
cat("\nFinished. Report: ", repfile, "\n", sep = "")
