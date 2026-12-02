# Radiocarbon GUI - validation of the Convert tool's arithmetic against rice's own conversion functions
# Usage: Rscript validate_convert.R <this folder> <folder holding the wrapper .R files (2_R_Wrappers)>
# Recomputes a grid of conversions with the tool's code (model_tools.R) and with rice (C14toF14C, F14CtoC14,
# C14topMC, pMCtoF14C, F14CtoDelta14C, Delta14CtoF14C, calBPtoBCAD, calBPtob2k, b2ktocalBP) and reports the largest difference.
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
wr <- if (length(args) >= 2) normalizePath(args[2], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "2_R_Wrappers")
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("validate_convert_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Validation of the Convert tool against rice\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
if (!requireNamespace("rice", quietly = TRUE)) { cat("rice is not installed. Cannot continue.\n"); quit(status = 1) }
cat("rice", as.character(utils::packageVersion("rice")), "\n")
for (f in c("rgui_common.R", "model_bacon.R", "model_coffee.R", "model_tools.R")) {
  p <- file.path(wr, f)
  if (!file.exists(p)) { cat("Cannot find ", p, "\n", sep = ""); quit(status = 1) }
  source(p)
}
n_fail <- 0L
check <- function(label, ours, theirs, tol = 1e-9) {
  d <- suppressWarnings(max(abs(ours - theirs) / pmax(1, abs(theirs)), na.rm = TRUE))
  ok <- is.finite(d) && d <= tol
  if (!ok) n_fail <<- n_fail + 1L
  cat(sprintf("%-62s %s  (largest relative difference %.2e, %d values)\n", label, if (ok) "OK  " else "DIFF", d, length(ours)))
}
y <- c(0, 50, 120, 1170, 4824, 9906, 19093, 38117); er <- c(15, 20, 26, 26, 30, 38, 60, 318)
t <- c(0, 100, 900, 5000, 11000, 24000, 40000, 45000)
get <- function(from, to, x, e, t = NA_real_) { r <- cv_convert(from, to, x, e, t); c(res = r$res, lo = r$lo, up = r$up) }
by_row <- function(from, to, x, e, tt = rep(NA_real_, length(x))) t(mapply(get, from, to, x, e, tt))

o <- by_row("14C BP", "F14C", y, er); rr <- rice::C14toF14C(y, er, botherrors = TRUE)
check("14C BP -> F14C value", o[, "res"], rr$F14C)
check("14C BP -> F14C error (younger side = upper)", o[, "up"], rr$er1)
check("14C BP -> F14C error (older side = lower)", o[, "lo"], rr$er2)
o <- by_row("14C BP", "pMC", y, er); check("14C BP -> pMC value", o[, "res"], rice::C14topMC(y))
f <- c(1, 0.95, 0.85, 0.5, 0.2, 0.05, 0.01, 0.002); fe <- c(0.003, 0.003, 0.003, 0.002, 0.002, 0.001, 0.0005, 0.0004)
o <- by_row("F14C", "14C BP", f, fe); rr <- rice::F14CtoC14(f, fe, botherrors = TRUE)
check("F14C -> 14C BP value", o[, "res"], rr$C14)
check("F14C -> 14C BP error (older side = rice 'er', here the larger error)", pmax(o[, "lo"], o[, "up"]), rr$er.older)
o <- by_row("pMC", "F14C", f * 100, fe * 100); check("pMC -> F14C value", o[, "res"], rice::pMCtoF14C(f * 100)$F14C)
o <- by_row("F14C", "D14C", f, fe, t); rr <- rice::F14CtoDelta14C(f, fe, t = t)
check("F14C -> D14C value (Cambridge mean-life)", o[, "res"], rr$Delta14C)
check("F14C -> D14C error (upper side)", o[, "up"], rr$er)
d <- c(-900, -500, -100, 0, 20, 100, 400, 1000)
o <- by_row("D14C", "F14C", d, rep(5, 8), t); rr <- rice::Delta14CtoF14C(d, rep(5, 8), t = t)
check("D14C -> F14C value", o[, "res"], rr$F14C)
check("D14C -> F14C error (upper side)", o[, "up"], rr$er)

cb <- c(-60, 0, 100, 1000, 1949, 1950, 2000, 4000, 11000)
ce <- cb[cb <= 1949]; o <- by_row("cal BP", "C.E.", ce, rep(0, length(ce))); check("cal BP -> C.E.", o[, "res"], rice::calBPtoBCAD(ce))
be <- cb[cb >= 1950]; o <- by_row("cal BP", "B.C.E.", be, rep(0, length(be))); check("cal BP -> B.C.E. (rice gives negative years)", o[, "res"], -rice::calBPtoBCAD(be))
o <- by_row("cal BP", "b2k", cb, rep(0, length(cb))); check("cal BP -> b2k", o[, "res"], rice::calBPtob2k(cb))
o <- by_row("b2k", "cal BP", cb + 50, rep(0, length(cb))); check("b2k -> cal BP", o[, "res"], rice::b2ktocalBP(cb + 50))
ca <- c(1950, 1500, 1, 0.5 + 0.5, 1000); o <- by_row("C.E.", "cal BP", ca, rep(0, length(ca))); check("C.E. -> cal BP", o[, "res"], rice::BCADtocalBP(ca))
ba <- c(1, 51, 500, 5000); o <- by_row("B.C.E.", "cal BP", ba, rep(0, length(ba))); check("B.C.E. -> cal BP (rice takes negative years)", o[, "res"], rice::BCADtocalBP(-ba))
cat(if (n_fail == 0) "\nALL CHECKS AGREE with rice.\n" else paste0("\n", n_fail, " CHECK(S) DIFFER. Send this report to the person who is helping you.\n"))
