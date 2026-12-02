# Radiocarbon GUI - validation of the round 2 date tools (Overlap, Older or younger, Time span, Combine as one) against rice
# Usage: Rscript validate_tools2.R <this folder> <folder holding the wrapper .R files (2_R_Wrappers)>
# For a few test dates it computes each result with the tool's code (grid arithmetic on rice::caldist distributions) and with rice's
# own functions (overlap, older, younger, span, as.one, hpd.overlap) and reports the differences. rice::span works by random draws,
# so it is compared with a tolerance. Any rice call that fails is reported (not hidden) with the structure of what it returned.
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
wr <- if (length(args) >= 2) normalizePath(args[2], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "2_R_Wrappers")
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("validate_tools2_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Validation of the round 2 date tools against rice\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
for (p in c("rice", "rintcal")) if (!requireNamespace(p, quietly = TRUE)) { cat(p, "is not installed. Cannot continue.\n"); quit(status = 1) }
cat("rice", as.character(utils::packageVersion("rice")), " rintcal", as.character(utils::packageVersion("rintcal")), "\n")
for (f in c("rgui_common.R", "model_bacon.R", "model_coffee.R", "model_tools.R", "model_tools2.R")) {
  pth <- file.path(wr, f); if (!file.exists(pth)) { cat("Cannot find ", pth, "\n", sep = ""); quit(status = 1) }
  source(pth)
}
grDevices::pdf(NULL)
n_fail <- 0L
report <- function(label, ours, theirs, tol, unit = "") {
  d <- abs(ours - theirs); ok <- is.finite(d) && d <= tol
  if (!ok) n_fail <<- n_fail + 1L
  cat(sprintf("%-58s %s  ours %.5g  rice %.5g  difference %.3g%s (tolerance %.3g)\n", label, if (ok) "OK  " else "DIFF", ours, theirs, d, unit, tol))
}
attempt <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { n_fail <<- n_fail + 1L; cat(sprintf("%-58s FAILED: %s\n", label, conditionMessage(e))); NULL })
  r
}
cdist <- function(y, e, cc = 1) as.matrix(rice::caldist(y, e, cc = cc, normal = TRUE, BCAD = FALSE))[, 1:2]

pairs <- list(c(1200, 30, 1235, 35), c(2400, 30, 2560, 35), c(1000, 25, 1500, 25))
for (pr in pairs) {
  A <- cdist(pr[1], pr[2]); B <- cdist(pr[3], pr[4]); tag <- paste0(pr[1], "+/-", pr[2], " vs ", pr[3], "+/-", pr[4])
  g <- r2_grid(list(A, B)); pa <- r2_mass(A, g); pb <- r2_mass(B, g)
  ours <- 100 * sum(pmin(pa, pb))
  th <- attempt(paste("overlap", tag), { r <- rice::overlap(c(pr[1], pr[3]), c(pr[2], pr[4]), visualise = FALSE, talk = FALSE); as.numeric(r)[1] })
  if (!is.null(th)) report(paste("overlap (%)", tag), ours, th, 0.5, " points")
  th2 <- attempt(paste("hpd.overlap", tag), rice::hpd.overlap(A, B, prob = 0.95))
  mine <- !is.null(r2_intersect(r2_ranges(A, 0.95, list()), r2_ranges(B, 0.95, list())))
  if (!is.null(th2)) { ok <- identical(isTRUE(th2), mine); if (!ok) n_fail <- n_fail + 1L; cat(sprintf("%-58s %s  ours %s  rice %s\n", paste("ranges overlap", tag), if (ok) "OK  " else "DIFF", mine, isTRUE(th2))) }
  df <- r2_diff(g, pa, g, pb); med <- df$d[which(cumsum(df$p) >= 0.5)[1]]
  sp <- attempt(paste("span", tag), { set.seed(1); rice::span(pr[1], pr[2], pr[3], pr[4], n = 200000, positive = FALSE, visualise = FALSE, talk = FALSE) })
  if (!is.null(sp)) {
    v <- tryCatch(as.numeric(unlist(sp)), error = function(e) NA)
    if (length(v) > 100) {
      # rice measures (date 2 minus date 1) in cal years; the tool reports (date 1 minus date 2). Compare with the sign flipped.
      v <- -v
      qs <- c(0.025, 0.5, 0.975)
      ours_q <- vapply(qs, function(q) df$d[which(cumsum(df$p) >= q)[1]], numeric(1)); rice_q <- stats::quantile(v, qs, names = FALSE)
      for (k in seq_along(qs)) report(paste0("span, ", 100 * qs[k], "% point (yr; rice sign flipped) ", tag), ours_q[k], rice_q[k], 6, " yr")
    } else { cat("  rice::span did not return a vector of draws; structure:\n"); utils::str(sp) }
  }
  P <- cbind(pa, pb); comb <- pa * pb; if (sum(comb) > 0) comb <- comb / sum(comb)
  ao <- attempt(paste("as.one", tag), suppressWarnings(rice::as.one(c(pr[1], pr[3]), c(pr[2], pr[4]), talk = FALSE)))
  if (!is.null(ao)) {
    m <- tryCatch(as.matrix(ao)[, 1:2], error = function(e) NULL)
    if (is.null(m)) { cat("  rice::as.one returned an unexpected structure.\n"); n_fail <- n_fail + 1L }
    else {
      cat(sprintf("  rice rows %d, first %s, last %s, step %s, sum of column 2 = %s, max = %s at %s\n", nrow(m), m[1, 1], m[nrow(m), 1], stats::median(diff(m[, 1])), format(sum(m[, 2])), format(max(m[, 2])), m[which.max(m[, 2]), 1]))
      cat(sprintf("  ours: sum %s, max %s at %s (grid %s to %s)\n", format(sum(comb)), format(max(comb)), g[which.max(comb)], g[1], g[length(g)]))
      rm <- r2_mass(m, g)
      wm_r <- sum(g * rm); wm_o <- if (sum(comb) > 0) sum(g * comb) else NA
      cat(sprintf("  weighted mean: rice %s, ours %s\n", format(wm_r), format(wm_o)))
      # the tool uses rice::as.one for the combined curve, rescaled to sum to 1; check that this conversion keeps rice's curve exactly
      raw <- m[, 2] / sum(m[, 2]); back <- stats::approx(g, rm, xout = m[, 1], rule = 1)$y; back[is.na(back)] <- 0
      report(paste("combined curve as the tool stores it vs rice::as.one", tag), max(abs(back - raw)), 0, 1e-6)
      if (sum(comb) > 0) {
        cat(sprintf("  INFORMATION (not a pass/fail): the exact grid product differs from rice::as.one by at most %s per year; weighted means %s vs %s\n", format(max(abs(rm - comb))), format(wm_o), format(wm_r)))
        cat("  Reason: as.one calibrates through rice::draw.dates and pads each date's edges (approx rule 2); the tool uses as.one's curve and keeps the exact product only for the 'no common age' test and for groups on different curves.\n")
      } else cat("  (no common age on the one-year grid: the tool reports 'no common age' here, although rice::as.one still returns a curve)\n")
    }
  }
}
D <- cdist(950, 30); x <- c(884, 950, 1010)
for (xx in x) {
  yo <- sum(r2_mass(D, r2_grid(list(D)))[r2_grid(list(D)) > xx]); yy <- 1 - yo
  ro <- attempt(paste("older", xx), rice::older(xx, D)); ry <- attempt(paste("younger", xx), rice::younger(xx, D))
  if (!is.null(ro)) report(paste("older than", xx, "cal BP"), yo, as.numeric(ro), 0.005)
  if (!is.null(ry)) report(paste("this year or younger", xx, "cal BP"), yy, as.numeric(ry), 0.005)
}
grDevices::dev.off()
cat(if (n_fail == 0) "\nALL CHECKS AGREE with rice.\n" else paste0("\n", n_fail, " CHECK(S) DIFFER OR FAILED. Send this report to the person who is helping you.\n"))
