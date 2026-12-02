# Radiocarbon GUI - validation of the round 4 tools (Reservoir, Sim date, howmuchC14) against rice
# Usage: Rscript validate_tools4.R <this folder> <folder holding the wrapper .R files (2_R_Wrappers)> [Example7 workbook]
# Part A  the tool's own nearest-shell search against rice::find.shells (same shells, same order, same distances).
# Part B  the weighted mean and error: rice::shells.mean against the tool's own formula.
# Part C  rice::sim.date: repeatable with a seed, centred on the calibration curve, reservoir offset direction, spread of the draws.
# Part D  rice::howmuchC14 against the plain formula.
# Part E  the whole tool, run on Example7 with the real rice, against direct rice calls with the same seeds.
# Any rice call that fails is reported (not hidden). Random results are compared with tolerances.
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
wr <- if (length(args) >= 2) normalizePath(args[2], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "2_R_Wrappers")
ex7 <- if (length(args) >= 3) normalizePath(args[3], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "1_Input_Contract", "Example7_Date_tools.xlsx")
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("validate_tools4_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Validation of the round 4 tools (Reservoir, Sim date, howmuchC14) against rice\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
for (p in c("rice", "rintcal", "openxlsx")) if (!requireNamespace(p, quietly = TRUE)) { cat(p, "is not installed. Cannot continue.\n"); quit(status = 1) }
cat("rice", as.character(utils::packageVersion("rice")), " rintcal", as.character(utils::packageVersion("rintcal")), " maps", if (requireNamespace("maps", quietly = TRUE)) as.character(utils::packageVersion("maps")) else "not installed", "\n")
for (f in c("rgui_common.R", "model_bacon.R", "model_coffee.R", "model_tools.R", "model_tools2.R", "model_tools3.R", "model_tools4.R")) {
  pth <- file.path(wr, f); if (!file.exists(pth)) { cat("Cannot find ", pth, "\n", sep = ""); quit(status = 1) }
  source(pth)
}
grDevices::pdf(NULL)
n_fail <- 0L
report <- function(label, ours, theirs, tol, unit = "", info = FALSE) {
  d <- abs(ours - theirs); ok <- (is.finite(d) && d <= tol) || (is.na(ours) && is.na(theirs))
  if (!ok && !info) n_fail <<- n_fail + 1L
  cat(sprintf("%-70s %s  ours %.6g  rice %.6g  difference %.3g%s (tolerance %.3g)\n", label, if (ok) "OK  " else if (info) "info" else "DIFF", ours, theirs, d, unit, tol))
}
check <- function(label, ok, extra = "", info = FALSE) {
  if (!isTRUE(ok) && !info) n_fail <<- n_fail + 1L
  cat(sprintf("%-70s %s %s\n", label, if (isTRUE(ok)) "OK  " else if (info) "info" else "DIFF", extra))
}
attempt <- function(label, expr) {
  tryCatch(expr, error = function(e) { n_fail <<- n_fail + 1L; cat(sprintf("%-70s FAILED: %s\n", label, conditionMessage(e))); NULL })
}
quiet <- function(expr) { invisible(utils::capture.output(r <- suppressMessages(suppressWarnings(expr)))); r }

# ---------------------------------------------------------------- the shells data and the tool's own selection
all_shells <- r4_shells(list())
cat(sprintf("\nshells data set: %d rows, %d without a usable error\n", nrow(all_shells), sum(is.na(all_shells$dSTD) | all_shells$dSTD <= 0)))
base <- all_shells[!(is.na(all_shells$dSTD) | all_shells$dSTD <= 0), , drop = FALSE]
mine_sel <- function(lon, lat, n, feeding = "") {
  dat <- base; if (nzchar(feeding)) dat <- dat[dat$feeding == feeding, , drop = FALSE]
  ds <- r4_hav(lon, lat, dat$lon, dat$lat); o <- order(ds)[seq_len(n)]; s <- cbind(dat[o, , drop = FALSE], distances = ds[o]); rownames(s) <- NULL; s
}
sites <- list(list("Wilmington NC", -77.9, 34.2, 25, ""), list("Wilmington NC, deposit feeders", -77.9, 34.2, 10, "deposit"), list("Bermuda", -64.75, 32.3, 15, ""),
              list("Great Barrier Reef", 147.7, -18.3, 20, ""), list("Dateline test (lon 179)", 179, -17, 12, ""), list("Arctic test", 15, 78, 10, ""))

# ---------------------------------------------------------------- Part A
cat("\n=== A. the tool's own nearest-shell search against rice::find.shells ===\n")
cat("(rice::find.shells reads 'shells' from the global workspace; the shells without an error are removed first, as the tool does. A map failure is not a difference.)\n")
had_global <- exists("shells", envir = .GlobalEnv, inherits = FALSE); old_global <- if (had_global) get("shells", envir = .GlobalEnv) else NULL
assign("shells", base, envir = .GlobalEnv)
for (z in sites) {
  lab <- z[[1]]; ms <- mine_sel(z[[2]], z[[3]], z[[4]], z[[5]])
  fs <- attempt(paste("find.shells", lab), {
    a <- list(longitude = z[[2]], latitude = z[[3]], nearest = z[[4]], browse = FALSE); if (nzchar(z[[5]])) a$feeding <- z[[5]]
    quiet(do.call(rice::find.shells, a)) })
  if (is.null(fs)) next
  fs <- as.data.frame(fs)
  cat(sprintf("  %s: find.shells returned %d rows (columns: %s)\n", lab, nrow(fs), paste(names(fs), collapse = ", ")))
  dcol <- intersect(c("distances", "distance", "dist"), names(fs))[1]
  check(paste0(lab, ": same number of shells"), nrow(fs) == nrow(ms), paste0("(ours ", nrow(ms), ", rice ", nrow(fs), ")"))
  if (nrow(fs) == nrow(ms)) {
    same_lab <- identical(as.character(fs$lab), as.character(ms$lab)); same_set <- setequal(paste(fs$lab, fs$no), paste(ms$lab, ms$no))
    check(paste0(lab, ": same shells in the same order (lab codes)"), same_lab, if (!same_lab && same_set) "(same shells, different order, usually ties in distance)" else "")
    check(paste0(lab, ": same set of shells"), same_set)
    if (!is.na(dcol)) report(paste0(lab, ": largest distance difference (km)"), max(abs(as.numeric(fs[[dcol]]) - ms$distances)), 0, 0.1, " km")
    report(paste0(lab, ": farthest shell (km)"), max(ms$distances), max(as.numeric(fs[[dcol]])), 0.1, " km")
  }
}
{ w <- character(); fs <- tryCatch(withCallingHandlers(quiet(rice::find.shells(-77.9, 34.2, 10, browse = FALSE, feeding = "filter")), warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }), error = function(e) NULL)
  ms <- mine_sel(-77.9, 34.2, 10, "filter")
  cat(sprintf("  feeding = 'filter': rice::find.shells %s; the tool filters exactly (farthest of the 10 'filter' shells: %.0f km; rice's farthest: %s km).\n", if (length(w)) paste0("warns '", paste(unique(w), collapse = "; "), "'") else "gives no warning",
              max(ms$distances), if (is.null(fs)) "n/a" else format(round(max(as.data.frame(fs)$distances)))))
  cat("  (rice::find.shells only applies feeding for suspension, unknown, carnivore, browser, deposit, scavenger, commensalism and omnivore; any other value is ignored, so the tool does NOT use it for those categories.)\n")
  check("feeding = 'filter': the tool's shells are all 'filter' shells", all(ms$feeding == "filter")) }
if (had_global) assign("shells", old_global, envir = .GlobalEnv) else rm("shells", envir = .GlobalEnv)

# ---------------------------------------------------------------- Part B
cat("\n=== B. weighted mean and error: rice::shells.mean against the tool's own formula ===\n")
for (z in sites) {
  lab <- z[[1]]; ms <- mine_sel(z[[2]], z[[3]], z[[4]], z[[5]]); w <- r4_wmean(ms$dR, ms$dSTD)
  rv <- attempt(paste("shells.mean", lab), quiet(rice::shells.mean(ms, draw = FALSE, talk = FALSE)))
  if (is.null(rv)) next
  rv <- as.numeric(unlist(rv)); cat(sprintf("  %s: rice returned %s\n", lab, paste(rv, collapse = " ")))
  report(paste0(lab, ": weighted mean delta R (yr)"), w$mean, rv[1], 0.06, " yr")
  report(paste0(lab, ": error = larger of weighted uncertainty and spread (yr)"), max(w$w_er, w$sdev), rv[2], 0.06, " yr")
}

# ---------------------------------------------------------------- Part C
cat("\n=== C. rice::sim.date ===\n")
cc_of <- function(curve) unname(RGUI_BACON_CC[curve])
curve_c14 <- function(cc, x) { cv <- rintcal::ccurve(cc, FALSE); stats::approx(cv[, 1], cv[, 2], x)$y }
sd_ <- function(...) quiet(rice::sim.date(...))
for (z in list(list("IntCal20 at 2500 cal BP", 2500, 1, 0, 0), list("IntCal20 at 8000 cal BP", 8000, 1, 0, 0), list("Marine20 at 950 cal BP", 950, 2, 120, 40))) {
  lab <- z[[1]]; x <- z[[2]]; cc <- z[[3]]; dr <- z[[4]]; ds <- z[[5]]
  ex <- attempt(paste("sim.date expected", lab), sd_(x, n = 1, F.er = 0.002, scatter = 0, cc.error = FALSE, cc = cc, deltaR = dr, deltaSTD = ds, BCAD = FALSE, round = 1))
  if (is.null(ex)) next
  c14 <- curve_c14(cc, x)
  report(paste0(lab, ": expected age (scatter 0, no curve error) vs curve 14C age + reservoir offset"), as.numeric(ex$age)[1], c14 + dr, 1.5, " yr")
  s1 <- attempt(paste("sim.date draws", lab), { set.seed(11); sd_(x, n = 3000, F.er = 0.002, scatter = 1, cc.error = TRUE, cc = cc, deltaR = dr, deltaSTD = ds, BCAD = FALSE, round = 0) })
  if (is.null(s1)) next
  report(paste0(lab, ": mean of 3000 draws vs expected age"), mean(s1$age), as.numeric(ex$age)[1], 4, " yr")
  cv <- rintcal::ccurve(cc, FALSE); ce <- stats::approx(cv[, 1], cv[, 3], x)$y
  report(paste0(lab, ": sd of draws vs sqrt(lab^2 + curve^2 + offset sd^2) in 14C yr, info only"), stats::sd(s1$age), sqrt((8033 * 0.002 / exp(-(c14 + dr) / 8033))^2 + ce^2 + ds^2), 0.15 * stats::sd(s1$age), " yr", info = TRUE)
  report(paste0(lab, ": mean reported error, information only"), mean(s1$er), 8033 * 0.002 / exp(-(c14 + dr) / 8033), 3, " yr", info = TRUE)
  set.seed(5); a1 <- sd_(x, n = 20, F.er = 0.002, scatter = 1, cc = cc, deltaR = dr, deltaSTD = ds, round = 0); set.seed(5); a2 <- sd_(x, n = 20, F.er = 0.002, scatter = 1, cc = cc, deltaR = dr, deltaSTD = ds, round = 0)
  check(paste0(lab, ": the same set.seed repeats exactly"), isTRUE(all.equal(a1, a2)))
}
{ e0 <- sd_(2500, n = 1, F.er = 0.002, scatter = 0, cc.error = FALSE, cc = 1, deltaR = 0, round = 1); e1 <- sd_(2500, n = 1, F.er = 0.002, scatter = 0, cc.error = FALSE, cc = 1, deltaR = 100, round = 1)
  report("reservoir offset direction: age with deltaR 100 minus age with deltaR 0 (must be +100)", as.numeric(e1$age) - as.numeric(e0$age), 100, 1.5, " yr")
  b0 <- tryCatch(as.numeric(sd_(-20, n = 1, F.er = 0.002, scatter = 0, cc.error = FALSE, cc = 1, postbomb = 1, round = 1)$age), error = function(e) paste("rice stopped:", conditionMessage(e)))
  cat("  post-bomb check (-20 cal BP = 1970 C.E., postbomb curve 1, information only): ", b0, "\n", sep = "") }
{ nb <- tryCatch({ sd_(2500, n = 1, F.er = 0.002, scatter = 1, cc = 1, BCAD = FALSE); "no error" }, error = function(e) conditionMessage(e)); cat("  sim.date with an age that is on the curve ran: ", nb, "\n", sep = "") }

# ---------------------------------------------------------------- Part D
cat("\n=== D. rice::howmuchC14 against the plain formula ===\n")
hm <- function(...) quiet(rice::howmuchC14(..., talk = FALSE, as.AMS = TRUE, decimals = 3))
for (z in list(list("5000 14C BP, 1 mg, 25 uA", 5000, FALSE, FALSE, 1, 25), list("20000 14C BP, 0.5 mg, 25 uA", 20000, FALSE, FALSE, 0.5, 25), list("F14C 0.5, 1 mg, 10 uA", 0.5, TRUE, FALSE, 1, 10), list("1000 cal BP (IntCal20), 1 mg, 25 uA", 1000, FALSE, TRUE, 1, 25))) {
  lab <- z[[1]]; age <- z[[2]]
  r <- attempt(paste("howmuchC14", lab), hm(age, wght = z[[5]], is.F = z[[3]], use.cc = z[[4]], cc = 1, current = z[[6]] * 1e-6))
  if (is.null(r)) next
  age14 <- if (z[[4]]) curve_c14(1, age) else age
  F <- if (z[[3]]) age else exp(-age14 / 8033)
  atoms <- F * R4_C14_1950 * (z[[5]] / 1000) * R4_AVOGADRO / 12
  report(paste0(lab, ": 14C atoms left (relative difference)"), 1, r$C14 / atoms, 0.001)
  i12 <- r$i12; report(paste0(lab, ": 12C atoms per second vs current / 1.602e-19 (relative)"), 1, i12 / (z[[6]] * 1e-6 / 1.602e-19), 0.002)
  report(paste0(lab, ": F14C implied by the rate counted"), F, r$C14persecond / (r$C14.1950 * r$i12), 1e-4 * max(1, F))
  report(paste0(lab, ": rate counted per second (relative)"), 1, r$C14persecond / (F * R4_C14_1950 * i12), 1e-4)
}
{ r <- tryCatch(hm(90000, wght = 1, use.cc = TRUE, cc = 1, current = 25e-6), error = function(e) conditionMessage(e)); cat("  a calendar age outside IntCal20 (90000 cal BP): ", if (is.character(r)) paste("rice stopped:", r) else "rice gave a result (see the Notes of the tool for the message)", "\n", sep = "") }

# ---------------------------------------------------------------- Part E
cat("\n=== E. the whole tool on Example7, real rice, against direct rice calls with the same seeds ===\n")
if (!file.exists(ex7)) cat("Example7 not found at ", ex7, " - part E skipped.\n", sep = "") else {
  tmp <- file.path(tempdir(), "val4_results"); dir.create(tmp, showWarnings = FALSE)
  runq <- function(tool) { r <- NULL; invisible(utils::capture.output(r <- tryCatch(run_tool(tool, ex7, outdir = tmp), error = function(e) { cat("ERROR", conditionMessage(e), "\n"); NULL }))); r }
  rd <- function(res, sheet) tryCatch({ x <- openxlsx::read.xlsx(res$workbook, sheet = sheet, colNames = FALSE, skipEmptyRows = FALSE); nm <- as.character(unlist(x[1, ])); x <- x[-1, , drop = FALSE]
                                         x[] <- lapply(x, function(v) { w <- suppressWarnings(as.numeric(v)); if (all(is.na(w) == is.na(v) | v == "")) w else v }); names(x) <- nm; rownames(x) <- NULL; x }, error = function(e) NULL)
  # Reservoir
  rr <- runq("Reservoir")
  if (is.null(rr) || !isTRUE(rr$ok)) { n_fail <- n_fail + 1L; cat("Reservoir did not run on Example7 (see the log).\n") } else {
    T <- rd(rr, "Reservoir")
    assign("shells", base, envir = .GlobalEnv)
    for (k in seq_len(nrow(T))) {
      row <- T[k, ]; fe <- if (row[["Feeding filter"]] == "all") "" else row[["Feeding filter"]]
      if (nzchar(fe) && !(fe %in% c("suspension", "unknown", "carnivore", "browser", "deposit", "scavenger", "commensalism", "omnivore"))) { cat(sprintf("  Reservoir %s: feeding '%s' is not applied by rice::find.shells; skipped\n", row[["Site ID"]], fe)); next }
      a <- list(longitude = row[["Longitude (degrees east)"]], latitude = row[["Latitude (degrees north)"]], nearest = row[["Shells used"]], browse = FALSE); if (nzchar(fe)) a$feeding <- fe
      fs <- tryCatch(as.data.frame(quiet(do.call(rice::find.shells, a))), error = function(e) NULL)
      if (is.null(fs)) { cat(sprintf("  %s: find.shells failed; skipped\n", row[["Site ID"]])); next }
      rv <- as.numeric(unlist(quiet(rice::shells.mean(fs, draw = FALSE, talk = FALSE))))
      report(paste0("Reservoir ", row[["Site ID"]], ": weighted mean, workbook vs find.shells + shells.mean"), row[["Weighted mean delta R (yr)"]], rv[1], 0.06, " yr")
      report(paste0("Reservoir ", row[["Site ID"]], ": error, workbook vs find.shells + shells.mean"), row[["Delta R error (yr)"]], rv[2], 0.06, " yr")
    }
    if (had_global) assign("shells", old_global, envir = .GlobalEnv) else rm("shells", envir = .GlobalEnv)
  }
  # Sim date
  rs <- runq("Sim date")
  if (is.null(rs) || !isTRUE(rs$ok)) { n_fail <- n_fail + 1L; cat("Sim date did not run on Example7.\n") } else {
    U <- rd(rs, "Rows_used"); Sd <- rd(rs, "Simulated_dates"); sm <- rd(rs, "Batch_summary")
    for (k in seq_len(nrow(U))) {
      u <- U[k, ]; cv <- u[["Calibration curve"]]
      a <- list(x = u[["True calendar age (cal BP)"]], n = u[["Number of dates"]], F.er = u[["Lab error (per mil of F14C)"]] / 1000, scatter = 1, error.multiplier = 1, cc.error = TRUE, cc = unname(RGUI_BACON_CC[cv]),
                postbomb = FALSE, deltaR = u[["Reservoir offset (yr)"]], deltaSTD = u[["Reservoir offset SD (yr)"]], BCAD = FALSE, round = 0)
      set.seed(123 + k - 1); d <- quiet(do.call(rice::sim.date, a)); w <- Sd[Sd$Batch == u[["Lab ID"]], ]
      check(paste0("Sim date ", u[["Lab ID"]], ": same number of dates"), nrow(w) == nrow(d))
      if (nrow(w) == nrow(d)) { report(paste0("Sim date ", u[["Lab ID"]], ": largest age difference, workbook vs direct call (seed 123+", k - 1, ")"), max(abs(w$Age - d$age)), 0, 0.5, " yr")
                                report(paste0("Sim date ", u[["Lab ID"]], ": largest error difference"), max(abs(w$Error - d$er)), 0, 0.5, " yr") }
      ex <- quiet(rice::sim.date(a$x, n = 1, F.er = a$F.er, scatter = 0, cc.error = FALSE, cc = a$cc, deltaR = a$deltaR, deltaSTD = a$deltaSTD, BCAD = FALSE, round = 1))
      report(paste0("Sim date ", u[["Lab ID"]], ": expected age in Batch_summary"), sm[["Expected 14C age, no scatter (14C BP)"]][k], as.numeric(ex$age)[1], 0.15, " yr")
    }
  }
  # howmuchC14
  rh <- runq("howmuchC14")
  if (is.null(rh) || !isTRUE(rh$ok)) { n_fail <- n_fail + 1L; cat("howmuchC14 did not run on Example7.\n") } else {
    T <- rd(rh, "howmuchC14")
    for (k in seq_len(nrow(T))) {
      row <- T[k, ]; sc <- row[["Age type"]]; iscal <- sc %in% R2_YEARSCALES
      age <- if (iscal) to_cal_bp(sc, row[["Age"]]) else row[["Age"]]
      d <- tryCatch(hm(age, wght = row[["Carbon weight (mg)"]], is.F = sc == "F14C", use.cc = iscal, cc = 1, current = row[["AMS 12C current (microamps)"]] * 1e-6), error = function(e) NULL)
      if (is.null(d)) { cat(sprintf("  howmuchC14 %s: direct rice call stopped; workbook note: %s\n", row[["Lab ID"]], row[["Notes"]])); next }
      report(paste0("howmuchC14 ", row[["Lab ID"]], ": 14C atoms left, workbook vs direct call"), row[["14C atoms left"]], d$C14, 0)
      report(paste0("howmuchC14 ", row[["Lab ID"]], ": 14C counted per second (relative)"), 1, row[["14C counted per second"]] / d$C14persecond, 1e-3)
    }
  }
  cat("  Result files of this part were written to a temporary folder and are not kept.\n")
}
grDevices::dev.off()
cat(if (n_fail == 0) "\nALL CHECKS AGREE with rice.\n" else paste0("\n", n_fail, " CHECK(S) DIFFER OR FAILED. Send this report to the person who is helping you.\n"))
