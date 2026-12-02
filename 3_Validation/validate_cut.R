# GUIsmores - check of the calibration of a very young date that rice refuses (distribution cut off at the end of the curve)
# Usage: Rscript validate_cut.R <this folder> <folder holding the wrapper .R files (2_R_Wrappers)>
# 1. For dates that rice::caldist accepts (Normal and Student-t, IntCal20, Marine20, a reservoir offset) the tool's own calculation
#    (rgui_caldist_cut) is compared with rice::caldist: the largest difference in probability per year, the weighted mean and the 95% ranges.
#    The two use the same formula, so they should agree to about 0.0001 (rice rounds its output). Pass rule: largest probability difference below 0.0005 per year,
#    weighted means within 2 years (heavy Student-t tails are cut slightly differently by rice and by the tool), and the outer limits of the 95% range within 2 years (the edges of tiny side ranges may differ by a year because of rounding).
# 2. Then the young date 95 +/- 37 14C BP (clam's example core, GR0001) is calibrated both ways: rice refuses it, the tool's calculation gives a range.
#    clam's own result for this date is 12 to 267 cal BP (68% in 12-149, 26% in 212-267, 1% in 189-195).
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
wr <- if (length(args) >= 2) normalizePath(args[2], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "2_R_Wrappers")
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("validate_cut_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Check of the young-date calibration against rice\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
for (p in c("rice", "rintcal")) if (!requireNamespace(p, quietly = TRUE)) { cat(p, "is not installed. Cannot continue.\n"); quit(status = 1) }
cat("rice", as.character(utils::packageVersion("rice")), " rintcal", as.character(utils::packageVersion("rintcal")), "\n\n")
for (f in c("rgui_common.R", "model_bacon.R")) { pth <- file.path(wr, f); if (!file.exists(pth)) { cat("Cannot find ", pth, "\n", sep = ""); quit(status = 1) }; source(pth) }
grDevices::pdf(NULL)
n_fail <- 0L
cat("Part 1: dates that rice accepts (the tool's calculation must match rice)\n")
cases <- list(list(500, 30, 1, 0, 0, TRUE), list(500, 30, 1, 0, 0, FALSE), list(2500, 40, 1, 0, 0, TRUE), list(2500, 40, 1, 0, 0, FALSE),
              list(1200, 35, 2, 0, 0, TRUE), list(3000, 50, 3, 0, 0, TRUE), list(2000, 30, 1, 100, 20, TRUE), list(4000, 40, 1, 0, 0, FALSE))
curvename <- c("IntCal20", "Marine20", "SHCal20")
for (cs in cases) {
  age <- cs[[1]]; err <- cs[[2]]; cc <- cs[[3]]; dR <- cs[[4]]; dSD <- cs[[5]]; nrm <- cs[[6]]
  lab <- sprintf("%d +/- %d, %s, reservoir %d +/- %d, %s", age, err, curvename[cc], dR, dSD, if (nrm) "Normal" else "Student-t")
  a <- tryCatch(rice::caldist(age, err, cc = cc, postbomb = FALSE, deltaR = dR, deltaSTD = dSD, normal = nrm, t.a = 3, t.b = 4, BCAD = FALSE), error = function(e) NULL)
  b <- rgui_caldist_cut(age, err, cc, dR, dSD, nrm, rintcal::ccurve)
  if (is.null(a) || is.null(b)) { cat(sprintf("%-70s SKIPPED (rice %s, tool %s)\n", lab, if (is.null(a)) "failed" else "ok", if (is.null(b)) "failed" else "ok")); n_fail <- n_fail + 1L; next }
  a <- as.matrix(a)[, 1:2]; pa <- a[, 2] / sum(a[, 2]); pb <- b[, 2]
  g <- sort(unique(c(a[, 1], b[, 1]))); ia <- stats::approx(a[, 1], pa, g, rule = 1)$y; ib <- stats::approx(b[, 1], pb, g, rule = 1)$y; ia[is.na(ia)] <- 0; ib[is.na(ib)] <- 0
  # both are probabilities per year; compare on the common grid (rice's grid step may differ)
  stp <- stats::median(diff(a[, 1])); ia <- ia / stp
  d <- max(abs(ia - ib)); wa <- sum(a[, 1] * pa); wb <- sum(b[, 1] * pb)
  ha <- tryCatch(rice::hpd(a, prob = 0.95), error = function(e) NULL); hb <- tryCatch(rice::hpd(b, prob = 0.95), error = function(e) NULL)
  ra <- if (is.null(ha)) "n/a" else paste0(round(pmin(ha$from, ha$to)), "-", round(pmax(ha$from, ha$to)), collapse = "; "); rb <- if (is.null(hb)) "n/a" else paste0(round(pmin(hb$from, hb$to)), "-", round(pmax(hb$from, hb$to)), collapse = "; ")
  oa <- if (is.null(ha)) c(NA, NA) else c(min(ha$from, ha$to), max(ha$from, ha$to)); ob <- if (is.null(hb)) c(NA, NA) else c(min(hb$from, hb$to), max(hb$from, hb$to))
  ok <- is.finite(d) && d < 5e-4 && abs(wa - wb) < 2 && all(is.finite(oa)) && all(is.finite(ob)) && all(abs(oa - ob) <= 2)
  if (!ok) n_fail <- n_fail + 1L
  cat(sprintf("%-70s %s  max prob. difference %.2g, weighted mean %.2f vs %.2f, ranges rice [%s] tool [%s]\n", lab, if (ok) "OK  " else "DIFF", d, wa, wb, ra, rb))
}
cat("\nPart 2: young dates on IntCal20, no post-bomb curve\n")
cv <- tryCatch(rintcal::ccurve(1), error = function(e) NULL)
if (!is.null(cv)) {
  cv <- as.matrix(cv); cv <- cv[order(cv[, 1]), , drop = FALSE]
  cat("youngest rows of the IntCal20 curve as rice/rintcal give it (cal BP, 14C age, error):\n")
  print(utils::head(cv[, 1:3], 4)); cat("lowest 14C age anywhere on the curve: ", round(min(cv[, 2]), 1), " 14C BP\n", sep = "")
}
show_date <- function(age, err, expect) {
  r1 <- tryCatch(rice::caldist(age, err, cc = 1, postbomb = FALSE, normal = TRUE, BCAD = FALSE), error = function(e) conditionMessage(e))
  cat(sprintf("%g +/- %g 14C BP: rice::caldist %s\n", age, err, if (is.character(r1)) paste0("refused (", r1, ")") else "calibrated it"))
  cd <- tryCatch(rgui_caldist(age, err, 1, 0, 0, 0, TRUE), error = function(e) conditionMessage(e))
  if (is.character(cd)) { cat("    tool: refused (", cd, ")\n", sep = ""); return(identical(expect, "refuse")) }
  h <- tryCatch(rice::hpd(cd, prob = 0.95), error = function(e) NULL)
  cat("    tool: 95% range(s) cal BP ", if (is.null(h)) "n/a" else paste0(round(pmin(h$from, h$to)), "-", round(pmax(h$from, h$to)), " (", h$perc, "%)", collapse = "; "),
      "; mode ", cd[which.max(cd[, 2]), 1], "; cut off at ", attr(cd, "truncated_at"), " cal BP\n", sep = "")
  identical(expect, "cut")
}
cat("clam's own result for 95 +/- 37 (its example core GR0001): 12-149 (68%); 189-195 (1%); 212-267 (26%)\n")
if (!show_date(95, 37, "cut")) { n_fail <- n_fail + 1L; cat("    ^ NEEDS A LOOK: this date should be cut off and calibrated\n") }
invisible(show_date(50, 20, "either"))
cat("    (50 +/- 20 is only informational: whether it counts as post-bomb depends on how low the curve goes)\n")
if (!show_date(-100, 15, "refuse")) { n_fail <- n_fail + 1L; cat("    ^ NEEDS A LOOK: a date far younger than any point of the curve must still be refused\n") }
cat("\nPart 3: the young marine date of Example Bay (773 +/- 35 14C BP, Marine20, reservoir offset 120 +/- 40), information only\n")
cm <- tryCatch(rintcal::ccurve(2), error = function(e) NULL)
if (!is.null(cm)) {
  cm <- as.matrix(cm); cm <- cm[order(cm[, 1]), , drop = FALSE]
  cat("youngest rows of the Marine20 curve (cal BP, 14C age, error):\n"); print(utils::head(cm[, 1:3], 4)); cat("lowest 14C age anywhere on the curve: ", round(min(cm[, 2]), 1), " 14C BP\n", sep = "")
}
for (nrm in c(TRUE, FALSE)) {
  dg <- tryCatch(rgui_caldist_cut(773, 35, 2, 120, 40, nrm, rintcal::ccurve, diag = TRUE), error = function(e) NULL)
  if (!is.null(dg)) cat(sprintf("%s: age after reservoir offset %g; distance from the nearest curve point %.2f SD (refused above 2); density at the curve end relative to the maximum %.2f (refused above 0.5)\n", if (nrm) "Normal" else "Student-t", dg$age_after_reservoir, dg$zmin, dg$edge))
  cd <- tryCatch(rgui_caldist(773, 35, 2, 0, 120, 40, nrm), error = function(e) conditionMessage(e))
  if (is.character(cd)) cat("    tool: refused (", cd, ")\n", sep = "") else { h <- tryCatch(rice::hpd(cd, prob = 0.95), error = function(e) NULL); cat("    tool: 95% range(s) cal BP ", if (is.null(h)) "n/a" else paste0(round(pmin(h$from, h$to)), "-", round(pmax(h$from, h$to)), " (", h$perc, "%)", collapse = "; "), "; cut off at ", attr(cd, "truncated_at"), " cal BP\n", sep = "") }
}
cat("\n", if (n_fail == 0) "ALL CHECKS PASSED" else paste0(n_fail, " CHECK(S) NEED A LOOK"), "\n", sep = "")
cat("Report written to ", repfile, "\n", sep = "")
