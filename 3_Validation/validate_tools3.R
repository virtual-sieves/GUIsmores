# Radiocarbon GUI - validation of the round 3 tools (Contaminate, Muck, Push normal) against rice
# Usage: Rscript validate_tools3.R <this folder> <folder holding the wrapper .R files (2_R_Wrappers)> [Example7 workbook]
# Part A  rice's own Monte Carlo (contaminate, muck) against the plain formulas the tool uses when monte_carlo = No.
# Part B  rice::push.normal against what it should do (shift the mean by the shift, widen the spread, ranges add to about 95%).
# Part C  the whole tool, run on Example7 with the real rice, against direct rice calls with the same seeds.
# Any rice call that fails is reported (not hidden). rice results that are random are compared with tolerances.
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
wr <- if (length(args) >= 2) normalizePath(args[2], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "2_R_Wrappers")
ex7 <- if (length(args) >= 3) normalizePath(args[3], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "1_Input_Contract", "Example7_Date_tools.xlsx")
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("validate_tools3_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Validation of the round 3 tools (Contaminate, Muck, Push normal) against rice\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
for (p in c("rice", "rintcal", "openxlsx")) if (!requireNamespace(p, quietly = TRUE)) { cat(p, "is not installed. Cannot continue.\n"); quit(status = 1) }
cat("rice", as.character(utils::packageVersion("rice")), " rintcal", as.character(utils::packageVersion("rintcal")), "\n")
for (f in c("rgui_common.R", "model_bacon.R", "model_coffee.R", "model_tools.R", "model_tools2.R", "model_tools3.R")) {
  pth <- file.path(wr, f); if (!file.exists(pth)) { cat("Cannot find ", pth, "\n", sep = ""); quit(status = 1) }
  source(pth)
}
grDevices::pdf(NULL)
n_fail <- 0L
report <- function(label, ours, theirs, tol, unit = "", info = FALSE) {
  d <- abs(ours - theirs); ok <- (is.finite(d) && d <= tol) || (is.na(ours) && is.na(theirs))
  if (!ok && !info) n_fail <<- n_fail + 1L
  cat(sprintf("%-62s %s  ours %.6g  rice %.6g  difference %.3g%s (tolerance %.3g)\n", label, if (ok) "OK  " else if (info) "info" else "DIFF", ours, theirs, d, unit, tol))
}
attempt <- function(label, expr) {
  tryCatch(expr, error = function(e) { n_fail <<- n_fail + 1L; cat(sprintf("%-62s FAILED: %s\n", label, conditionMessage(e))); NULL })
}
quiet <- function(expr) { invisible(utils::capture.output(r <- suppressMessages(suppressWarnings(expr)))); r }

# ---------------------------------------------------------------- Part A: contaminate and muck
cat("\n=== A. contaminate and muck: rice Monte Carlo against the plain formula ===\n")
cat("(The plain formula is what the tool uses when monte_carlo = No. Here rice's random draws must agree with it, within tolerance.)\n")
r <- attempt("rice conversion F14C", rice::C14toF14C(5000, 20))
if (!is.null(r)) report("F14C of 5000 14C BP: tool formula vs rice::C14toF14C", r3_f14c(5000, 20)[1], as.numeric(unlist(r))[1], 1e-6)
its <- 20000
ct <- list(list("CT-1", 5000, 20, 5, 0.5, 1, 0.01, FALSE), list("CT-3", 2000, 25, 3, 0, 0, 0, FALSE), list("CT-4", 600, 30, 10, 2, 0.9, 0.02, FALSE), list("CT-2 (very old; first-order formula is rougher)", 40000, 300, 1, 0.2, 1, 0.01, TRUE))
for (z in ct) {
  lab <- z[[1]]; age <- z[[2]]; er <- z[[3]]; pc <- z[[4]]; pe <- z[[5]]; fc <- z[[6]]; fce <- z[[7]]; inf <- z[[8]]
  ft <- r3_f14c(age, er); fr <- pc / 100; sf <- pe / 100
  fo <- (1 - fr) * ft[1] + fr * fc; efo <- sqrt(((1 - fr) * ft[2])^2 + (fr * fce)^2 + ((fc - ft[1]) * sf)^2); a <- r3_age(fo, efo)
  rr <- attempt(paste("contaminate", lab), quiet(rice::contaminate(age, er, pc, max(pe, 1e-4), fc, fce, MC = TRUE, seed = 1, its = its, decimals = 6, roundby = 3, visualise = FALSE, talk = FALSE)))
  if (is.null(rr)) next
  o <- as.numeric(rr$obs)
  report(paste0("contaminate ", lab, ": observed age (14C BP)"), a[1], o[1], if (inf) 40 else 4, " yr", info = inf)
  report(paste0("contaminate ", lab, ": observed age error (14C yr)"), a[2], o[2], if (inf) 0.2 * a[2] else max(2, 0.1 * a[2]), " yr", info = inf)
  report(paste0("contaminate ", lab, ": observed F14C"), fo, unname(rr$F14C["mean"]), max(0.002, 0.01 * fo))
}
rr1 <- attempt("contaminate repeat 1", quiet(rice::contaminate(5000, 20, 5, 0.5, 1, 0.01, MC = TRUE, seed = 7, its = 2000, decimals = 6, roundby = 3, visualise = FALSE, talk = FALSE)))
rr2 <- attempt("contaminate repeat 2", quiet(rice::contaminate(5000, 20, 5, 0.5, 1, 0.01, MC = TRUE, seed = 7, its = 2000, decimals = 6, roundby = 3, visualise = FALSE, talk = FALSE)))
if (!is.null(rr1) && !is.null(rr2)) { same <- isTRUE(all.equal(rr1$samples, rr2$samples)); if (!same) n_fail <- n_fail + 1L; cat(sprintf("%-62s %s\n", "contaminate: the same seed repeats exactly", if (same) "OK  " else "DIFF")) }
rr0 <- attempt("contaminate error 0.0001", quiet(rice::contaminate(5000, 20, 5, 1e-4, 1, 0.01, MC = TRUE, seed = 1, its = 5000, decimals = 6, roundby = 3, visualise = FALSE, talk = FALSE)))
if (!is.null(rr0)) { e0 <- as.numeric(rr0$obs)[2]; ok <- is.finite(e0) && e0 > 5; if (!ok) n_fail <- n_fail + 1L; cat(sprintf("%-62s %s  error %.3g (it must be above 0; this is the 0.0001 workaround)\n", "contaminate: error stays above 0 with percentage.error = 0.0001", if (ok) "OK  " else "DIFF", e0)) }

mk <- function(po, pe, to, te, fc, fce, perc, perce, seed = 1) quiet(rice::muck(po, pe, to, te, F.contam = fc, F.contam.er = fce, perc.contam = perc, perc.contam.er = perce, MC = TRUE, seed = seed, its = its, roundby = 3, decimals = 6, visualise = FALSE, talk = FALSE))
for (z in list(list("MK-1", 600, 30, 2000, 0, 1, 0.01), list("MK-3", 3400, 30, 3000, 0, 0, 0))) {
  lab <- z[[1]]; fo <- r3_f14c(z[[2]], z[[3]]); ft <- r3_f14c(z[[4]], z[[5]]); fc <- z[[6]]; fce <- z[[7]]
  a <- fo[1] - ft[1]; b <- fc - ft[1]; fr <- a / b
  efr <- sqrt((fo[2] / b)^2 + (ft[2] * (a - b) / b^2)^2 + (fce * a / b^2)^2)
  rr <- attempt(paste("muck", lab), mk(z[[2]], z[[3]], z[[4]], z[[5]], fc, if (fce == 0) 0.001 else fce, NA, 0.001))
  if (is.null(rr)) next
  sm <- rr$samples; cat(sprintf("  %s: rice returned %d usable draws of %d (columns: %s)\n", lab, nrow(sm), its, paste(colnames(sm), collapse = ", ")))
  pc <- 100 * sm[, "frac"]
  report(paste0("muck ", lab, ": contamination % (median of draws)"), 100 * fr, stats::median(pc), 0.6, " points")
  report(paste0("muck ", lab, ": contamination % (sd of draws)"), 100 * efr, stats::sd(pc), 0.6, " points")
  report(paste0("muck ", lab, ": rice's own reported % vs median of its draws"), as.numeric(rr$perc)[1], stats::median(pc), 0.05, " points")
}
{ fo <- r3_f14c(600, 30); ft <- r3_f14c(800, 30); fr <- 0.10; a <- fo[1] - ft[1]; fcf <- ft[1] + a / fr
  rr <- attempt("muck MK-2", mk(600, 30, 800, 30, 1, 0.001, 10, 1))
  if (!is.null(rr)) { fcs <- rr$samples[, "F.contam.samples"]; report("muck MK-2: contaminant F14C (median of draws)", fcf, stats::median(fcs), 0.03); report("muck MK-2: contaminant F14C (sd of draws), information only", sqrt((fo[2] / fr)^2 + (ft[2] * (1 - 1 / fr))^2 + (0.01 * a / fr^2)^2), stats::sd(fcs), 0.1, info = TRUE) } }
rr4 <- tryCatch(mk(600, 30, 2000, 0, 0.5, 0.01, NA, 0.001), error = function(e) e)
if (inherits(rr4, "error")) { cat("  muck MK-4 (impossible case) -> rice stopped with: ", conditionMessage(rr4), "\n  (the tool catches this and reports 'rice::muck failed' on that row)\n", sep = "")
} else { sm <- rr4$samples; cat(sprintf("  muck MK-4 (impossible case) -> rice returned %s usable draws; the tool reports the share kept and a note\n", if (is.null(sm)) "no" else nrow(sm))); utils::str(rr4, max.level = 1) }

# ---------------------------------------------------------------- Part B: push.normal
cat("\n=== B. push.normal against what it should do ===\n")
cdist <- function(y, e, cc = 1) as.matrix(rice::caldist(y, e, cc = cc, normal = TRUE, BCAD = FALSE))[, 1:2]
mom <- function(m) { p <- m[, 2] / sum(m[, 2]); mu <- sum(m[, 1] * p); c(mean = mu, sd = sqrt(sum(p * (m[, 1] - mu)^2))) }
for (z in list(list("PN-1 younger", 2500, 30, 50, 10, FALSE), list("PN-2 older", 950, 30, 30, 15, TRUE))) {
  lab <- z[[1]]; add <- z[[6]]; sgn <- if (add) 1 else -1
  b <- cdist(z[[2]], z[[3]]); mb <- mom(b)
  rr <- attempt(paste("push.normal", lab), quiet(rice::push.normal(z[[2]], z[[3]], z[[4]], z[[5]], add = add, subtract = !add, seed = 1, n = 200000, prob = 0.95, cc = 1, normal = TRUE, BCAD = FALSE)))
  if (is.null(rr)) next
  sh <- as.matrix(rr$shifted)[, 1:2]; ma <- mom(sh); hp <- rr$hpds
  cat(sprintf("  %s: shifted matrix %d x %d; hpds columns: %s\n", lab, nrow(sh), ncol(sh), paste(names(hp), collapse = ", ")))
  report(paste0("push.normal ", lab, ": mean moves by the shift (cal BP)"), mb[["mean"]] + sgn * z[[4]], ma[["mean"]], 1.5, " yr")
  report(paste0("push.normal ", lab, ": spread = sqrt(sd^2 + shift sd^2) (cal yr)"), sqrt(mb[["sd"]]^2 + z[[5]]^2), ma[["sd"]], max(1.5, 0.03 * ma[["sd"]]), " yr")
  tot <- sum(hp$perc); report(paste0("push.normal ", lab, ": ranges add up to about 95%"), 95, tot, 1.5, " points")
  asc <- all(hp$from >= hp$to); cat(sprintf("%-62s %s\n", paste0("push.normal ", lab, ": hpds 'from' is the older end (from >= to)"), if (asc) "OK  " else { n_fail <<- n_fail + 1L; "DIFF" }))
  pp <- sh[, 2] / sum(sh[, 2]); inn <- vapply(seq_len(nrow(sh)), function(i) any(sh[i, 1] <= pmax(hp$from, hp$to) & sh[i, 1] >= pmin(hp$from, hp$to)), logical(1)); inside <- 100 * sum(pp[inn])
  report(paste0("push.normal ", lab, ": probability inside the ranges (from the shifted curve, %)"), 95, inside, 2.5, " points")
  r1 <- quiet(rice::push.normal(z[[2]], z[[3]], z[[4]], z[[5]], add = add, subtract = !add, seed = 5, n = 5000)); r2 <- quiet(rice::push.normal(z[[2]], z[[3]], z[[4]], z[[5]], add = add, subtract = !add, seed = 5, n = 5000))
  same <- isTRUE(all.equal(r1$shifted, r2$shifted)); if (!same) n_fail <- n_fail + 1L; cat(sprintf("%-62s %s\n", paste0("push.normal ", lab, ": the same seed repeats exactly"), if (same) "OK  " else "DIFF"))
}

# ---------------------------------------------------------------- Part C: the whole tool on Example7
cat("\n=== C. the whole tool on Example7, real rice, against direct rice calls with the same seeds ===\n")
if (!file.exists(ex7)) cat("Example7 not found at ", ex7, " - part C skipped.\n", sep = "") else {
  tmp <- file.path(tempdir(), "val3_results"); dir.create(tmp, showWarnings = FALSE)
  runq <- function(tool) { r <- NULL; invisible(utils::capture.output(r <- tryCatch(run_tool(tool, ex7, outdir = tmp), error = function(e) { cat("ERROR", conditionMessage(e), "\n"); NULL }))); r }
  rd <- function(res, sheet) tryCatch({ x <- openxlsx::read.xlsx(res$workbook, sheet = sheet, colNames = FALSE, skipEmptyRows = FALSE); nm <- as.character(unlist(x[1, ])); x <- x[-1, , drop = FALSE]
                                         x[] <- lapply(x, function(v) { w <- suppressWarnings(as.numeric(v)); if (all(is.na(w) == is.na(v) | v == "")) w else v }); names(x) <- nm; rownames(x) <- NULL; x }, error = function(e) NULL)
  # Contaminate
  rc <- runq("Contaminate")
  if (is.null(rc) || !isTRUE(rc$ok)) { n_fail <- n_fail + 1L; cat("Contaminate did not run on Example7 (see the log above / run RUN_MODEL.bat).\n") } else {
    T <- rd(rc, "Contaminated")
    for (k in seq_len(nrow(T))) {
      row <- T[k, ]; pc <- row[["Contamination (%)"]]; pe <- row[["Contamination error (% points)"]]
      if (pc <= 0) next
      d <- quiet(rice::contaminate(row[["True age (14C BP)"]], row[["True error (14C yr)"]], pc, max(pe, 1e-4), row[["F14C of contaminant"]], row[["F14C error of contaminant"]], MC = TRUE, seed = 123 + k - 1, its = 10000, decimals = 6, roundby = 3, visualise = FALSE, talk = FALSE))
      report(paste0("Contaminate ", row[["Lab ID"]], ": observed age, workbook vs direct rice call (seed 123+", k - 1, ")"), row[["Observed 14C age (14C BP)"]], as.numeric(d$obs)[1], 0.11, " yr")
      report(paste0("Contaminate ", row[["Lab ID"]], ": observed age error, workbook vs direct rice call"), row[["Observed age error (14C yr)"]], as.numeric(d$obs)[2], 0.11, " yr")
    }
  }
  # Muck
  rm_ <- runq("Muck")
  if (is.null(rm_) || !isTRUE(rm_$ok)) { n_fail <- n_fail + 1L; cat("Muck did not run on Example7.\n") } else {
    T <- rd(rm_, "Muck")
    for (k in seq_len(nrow(T))) {
      row <- T[k, ]; sol <- row[["Solved for"]]; lab <- row[["Lab ID"]]
      sp <- sol == "contamination %"
      fcin <- if (sp) row[["F14C of contaminant"]] else 1; fcer <- if (sp) row[["F14C error of contaminant"]] else 0.001
      pcin <- if (sp) NA else row[["Contamination (%)"]]; pcer <- if (sp) 0.001 else row[["Contamination error (% points)"]]
      d <- tryCatch(quiet(rice::muck(row[["Observed age (14C BP)"]], row[["Observed error (14C yr)"]], row[["Target age (14C BP)"]], row[["Target error (14C yr)"]], F.contam = fcin, F.contam.er = fcer, perc.contam = pcin, perc.contam.er = pcer,
                                     MC = TRUE, seed = 123 + k - 1, its = 10000, roundby = 3, decimals = 6, visualise = FALSE, talk = FALSE)), error = function(e) NULL)
      if (is.null(d)) { cat(sprintf("  Muck %s: direct rice call stopped; the workbook says: %s\n", lab, row[["Notes"]])); next }
      if (sp) report(paste0("Muck ", lab, ": contamination %, workbook vs direct rice call"), row[["Contamination (%)"]], stats::median(100 * d$samples[, "frac"]), 1e-3, " points")
      else report(paste0("Muck ", lab, ": contaminant F14C, workbook vs direct rice call"), row[["F14C of contaminant"]], stats::median(d$samples[, "F.contam.samples"]), 1e-4)
      report(paste0("Muck ", lab, ": draws kept, workbook vs direct rice call"), row[["Draws kept"]], nrow(d$samples), 0)
    }
    mk4 <- T[T[["Lab ID"]] == "MK-4", ]
    if (nrow(mk4)) cat("  Muck MK-4 (the deliberate impossible case) in the workbook: ", paste(unlist(mk4[1, c("Contamination (%)", "Draws kept", "Share kept (%)", "Notes")]), collapse = " | "), "\n", sep = "")
  }
  # Push normal
  rp <- runq("Push normal")
  if (is.null(rp) || !isTRUE(rp$ok)) { n_fail <- n_fail + 1L; cat("Push normal did not run on Example7.\n") } else {
    T <- rd(rp, "Pushed")
    for (k in seq_len(nrow(T))) {
      row <- T[k, ]; sgn <- if (row[["Direction"]] == "older") 1 else -1
      report(paste0("Push normal ", row[["Lab ID"]], ": weighted mean moves by the shift (cal BP)"), row[["Weighted mean before (cal BP)"]] + sgn * row[["Shift mean (years)"]], row[["Weighted mean after (cal BP)"]], 3, " yr")
    }
  }
  cat("  Result files of this part were written to a temporary folder and are not kept.\n")
}
grDevices::dev.off()
cat(if (n_fail == 0) "\nALL CHECKS AGREE with rice.\n" else paste0("\n", n_fail, " CHECK(S) DIFFER OR FAILED. Send this report to the person who is helping you.\n"))
