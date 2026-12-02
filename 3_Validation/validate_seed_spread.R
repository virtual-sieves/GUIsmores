# GUIsmores - validation: how much do runs differ by chance (random seed) alone, compared with GUI versus plain R?
# Usage: Rscript validate_seed_spread.R <this folder> <2_R_Wrappers folder> [tools] [number of seeds] [number of seeds for rplum]
#        tools = any of clam,bacon,plum,coffee (default: clam,bacon,coffee; rplum is slow, so it is only run when named)
#
# For every example core that has random numbers (Bacon, clam, rplum, coffee stratigraphic order) and for each of N seeds:
#   plain R : the package function called directly (package defaults, the core's own files)
#   GUI     : the same data through a GUIsmores workbook and wrapper, with the same seed
# Three comparisons are then made, each as the largest difference over all depths (median or best age, and both 95% bounds):
#   1. GUI versus plain R, same seed (every seed)                -> expected 0 yr
#   2. plain R versus plain R, different seeds (every pair)       -> the chance spread
#   3. GUI versus plain R, different seeds (every ordered pair)   -> should look like the chance spread
# coffee rings uses no random numbers and is not repeated here.
# Nothing in the packages' own folders is changed: the core files are copied to a work folder next to this script.

args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
wr <- if (length(args) >= 2) normalizePath(args[2], winslash = "/", mustWork = FALSE) else file.path(dirname(here), "2_R_Wrappers")
sel <- if (length(args) >= 3 && nzchar(trimws(args[3]))) tolower(trimws(strsplit(args[3], "[, ]+")[[1]])) else c("clam", "bacon", "coffee")
sel <- sel[nzchar(sel)]
argn <- function(i, default) { v <- if (length(args) >= i) suppressWarnings(as.integer(trimws(args[i]))) else NA_integer_; if (is.na(v) || v < 2) default else v }
SEEDS_ALL <- c(20261019L, 7654321L, 31415926L, 27182818L, 16180339L, 14142135L, 17320508L, 22360679L, 12345678L, 87654321L)
NS <- min(argn(4, 5L), length(SEEDS_ALL)); NS_PLUM <- min(argn(5, 3L), NS)
SEEDS <- SEEDS_ALL
STUB <- identical(Sys.getenv("VAL_STUB"), "1")
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
work <- file.path(here, paste0("seedspread_work_", stamp))
dir.create(work, recursive = TRUE, showWarnings = FALSE)
work <- normalizePath(work, winslash = "/")
repfile <- file.path(here, paste0("seed_spread_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
cat("Seed spread: chance differences between runs versus GUIsmores versus plain R\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")
cat("Tools selected:", paste(sel, collapse = ", "), "   Seeds per case: ", NS, " (rplum: ", NS_PLUM, ")\n", sep = "")
cat("Seeds used, in order:", paste(SEEDS[seq_len(NS)], collapse = ", "), "\n")
cat("Work folder:", work, "\n")
if (grepl("[^A-Za-z0-9_./:-]", work)) cat("NOTE: the work folder path contains spaces or special characters; Bacon may need a plainer path. Move the package to a short path if a Bacon run fails.\n")
need <- c("openxlsx", "rice", "rintcal", if ("bacon" %in% sel || "plum" %in% sel) "rbacon", if ("clam" %in% sel) "clam", if ("plum" %in% sel) "rplum", if ("coffee" %in% sel) "coffee")
if (!STUB) for (p in unique(need)) if (!requireNamespace(p, quietly = TRUE)) { cat(p, "is not installed. Cannot continue.\n"); quit(status = 1) }
if (!STUB) for (p in unique(need)) cat(sprintf("  %-9s %s\n", p, as.character(utils::packageVersion(p))))
for (f in c("rgui_common.R", "model_bacon.R", "model_clam.R", "model_plum.R", "model_coffee.R", "model_tools.R", "model_tools2.R", "model_tools3.R", "model_tools4.R")) {
  pth <- file.path(wr, f); if (!file.exists(pth)) { cat("Cannot find ", pth, "\n", sep = ""); quit(status = 1) }
  source(pth)
}
cat("Wrapper files (md5):\n"); for (f in c("rgui_common.R", "model_bacon.R", "model_clam.R", "model_plum.R", "model_coffee.R")) cat(sprintf("  %-16s %s\n", f, unname(tools::md5sum(file.path(wr, f)))))
options(device = function(...) grDevices::pdf(NULL)); grDevices::pdf(NULL)
TEMPLATE <- file.path(dirname(here), "1_Input_Contract", "GUIsmores_Input_TEMPLATE_v0.1.xlsx")
if (!file.exists(TEMPLATE)) { cat("Cannot find the template workbook: ", TEMPLATE, "\n", sep = ""); quit(status = 1) }

# ---------------------------------------------------------------- stand-ins for test mode, and the helpers (same as validate_agemodels.R)
# ---------------------------------------------------------------- stand-ins for test mode
HOOKS <- list(); FUN <- list()
if (STUB) {
  stub_bacon <- function(core, coredir, d.min, d.max, d.by, seed = 1, thick = 5, ...) {
    d <- seq(d.min, d.max, by = d.by); set.seed(seed); m <- 100 + 25 * d + round(rnorm(length(d), 0, 3))
    pre <- paste0(coredir, core, "/", core, "_", ceiling((d.max - d.min) / thick))
    write.table(data.frame(depth = d, min = m - 40, max = m + 40, median = m, mean = m + 1), paste0(pre, "_ages.txt"), sep = "\t", row.names = FALSE, quote = FALSE)
    writeLines(c("Mean 95% confidence ranges 40 yr", "Good MCMC mixing (effective sample size (ESS) 310, >200)", "No sign of MCMC drift (z = 0.5, <1.96)", "Details:", "x"), paste0(pre, "_summary.txt"))
    list(prefix = pre, K = 40, thick = thick, d.by = d.by)
  }
  stub_clam <- function(core, coredir, type = 1, its = 1000, dmin, dmax, every = 1, ...) {
    d <- seq(dmin, dmax, by = every); m <- 100 + 25 * d + round(rnorm(length(d), 0, 3))
    nm <- c("_interpolated", "_polyn_regr", "_cubic_spline", "_smooth_spline", "_loess")[type]
    write.table(cbind(d, m - 40, m + 40, m, 25), paste0(coredir, core, "/", core, nm, "_ages.txt"), row.names = FALSE, col.names = c("depth", "min95%", "max95%", "best", "accrate"), quote = FALSE, sep = "\t")
    message("stub clam"); invisible(NULL)
  }
  stub_plum <- function(core, coredir, d.min, d.max, d.by, seed = 1, thick = 1, ...) {
    d <- seq(d.min, d.max, by = d.by); set.seed(seed); m <- -68 + 3 * d + round(rnorm(length(d), 0, 2))
    pre <- paste0(coredir, core, "/", core, "_", ceiling((d.max - d.min) / thick))
    write.table(cbind(d, m - 20, m + 20, m, m + 1), paste0(pre, "_ages.txt"), row.names = FALSE, col.names = c("depth", "min", "max", "median", "mean"), quote = FALSE, sep = "\t")
    writeLines(c("Mean 95% confidence ranges 40 yr", "Good MCMC mixing (effective sample size (ESS) 310, >200)", "No sign of MCMC drift (z = 0.5, <1.96)", "Details:", "x"), paste0(pre, "_summary.txt"))
    assign("info", list(prefix = pre, K = 40, thick = thick, phi = rnorm(500, 50, 5), ps = rnorm(500, 10, 1), background = seq(0, 1, length.out = 12)), envir = .GlobalEnv)
    invisible(list(prefix = pre, K = 40, thick = thick))
  }
  stub_strat <- function(name, strat.dir, ...) {
    f <- file.path(strat.dir, name, paste0(name, ".csv")); dd <- utils::read.csv(f, check.names = FALSE); n <- sum(dd[[5]] %in% c(0:4, 10))   # like coffee: one column per dated or undated row, none for gaps
    O <- sapply(seq_len(n), function(k) 1000 + 100 * k + rnorm(500, 0, 20)); list(output = O, Us = rnorm(500))
  }
  stub_rings <- function(name, tree.dir, age.steps = 1, ...) {
    g <- seq(1000, 1100, by = age.steps); p <- dnorm(g, 1050, 8); list(probs = cbind(g, p / sum(p)), offset = NULL, fit = NULL, dates = NULL)
  }
  HOOKS <- list(bacon = list(bacon = stub_bacon, skip_packages = TRUE), clam = list(clam = stub_clam, skip_packages = TRUE),
                plum = list(plum = stub_plum, skip_packages = TRUE, check_equi = function(...) 3L), strat = list(strat = stub_strat, skip_packages = TRUE, iat = function(...) 5),
                rings = list(rings = stub_rings, skip_packages = TRUE))
  FUN <- list(bacon = stub_bacon, clam = stub_clam, plum = stub_plum, strat = stub_strat, rings = stub_rings)
} else {
  FUN <- list(bacon = rbacon::Bacon, clam = clam::clam, plum = if ("plum" %in% sel) rplum::Plum else NULL, strat = if ("coffee" %in% sel) coffee::strat else NULL,
              rings = if ("coffee" %in% sel) coffee::rings else NULL)
}

# ---------------------------------------------------------------- helpers
pkgfile <- function(pkg, rel) {
  if (STUB) return(file.path(Sys.getenv("VAL_PKGROOT"), pkg, "extdata", rel))
  system.file("extdata", rel, package = pkg)
}
fresh <- function(...) { d <- file.path(work, ...); dir.create(d, recursive = TRUE, showWarnings = FALSE); normalizePath(d, winslash = "/") }
readcsv <- function(f) {
  d <- utils::read.csv(f, check.names = FALSE, strip.white = TRUE, stringsAsFactors = FALSE, encoding = "UTF-8")
  names(d) <- trimws(names(d)); for (j in seq_along(d)) if (is.character(d[[j]])) d[[j]] <- trimws(d[[j]]); d
}
pkg_default <- function(fun, arg, fallback) {
  v <- tryCatch(formals(fun)[[arg]], error = function(e) NULL)
  if (is.null(v)) return(fallback)
  out <- tryCatch(eval(v), error = function(e) fallback); if (length(out) != 1 || is.na(out)) fallback else out
}
keep_formals <- function(fun, args) { nm <- names(formals(fun)); if ("..." %in% nm) args else args[names(args) %in% nm] }

# workbook builder: starts from the blank template, so every sheet and setting the wrappers expect is present
make_wb <- function(path, settings, dates = NULL, pb = NULL, strat = NULL, rings = NULL, mo = NULL) {
  wb <- openxlsx::loadWorkbook(TEMPLATE)
  S <- openxlsx::read.xlsx(TEMPLATE, sheet = "Settings", colNames = FALSE, skipEmptyRows = FALSE)
  keys <- as.character(S[[1]])
  base <- list("Run clam" = "No", "Run Bacon" = "No", "Run rplum" = "No", "Run coffee (strat)" = "No", "Run coffee (rings)" = "No",
               "Depth unit" = "cm", "Post-bomb curve" = "none", "Default calibration curve" = "IntCal20", "Default reservoir offset (yr)" = 0,
               "Default reservoir offset SD (yr)" = 0, "Confidence interval (probability)" = 0.95, "14C age basis" = "conventional")
  settings <- c(settings, base[setdiff(names(base), names(settings))])
  for (k in names(settings)) {
    r <- match(k, keys); if (is.na(r)) stop("The template has no Settings row called '", k, "'")
    v <- settings[[k]]; if (is.null(v) || (length(v) == 1 && is.na(v))) v <- ""
    openxlsx::writeData(wb, "Settings", v, startCol = 2, startRow = r, colNames = FALSE)
  }
  fill <- function(sheet, df, ncol_clear) {
    ok <- tryCatch({ openxlsx::deleteData(wb, sheet, cols = seq_len(ncol_clear), rows = 2:400, gridExpand = TRUE); TRUE }, error = function(e) FALSE)
    if (!ok) openxlsx::writeData(wb, sheet, matrix("", nrow = 399, ncol = ncol_clear), startRow = 2, colNames = FALSE)
    if (!is.null(df) && nrow(df)) openxlsx::writeData(wb, sheet, df, startCol = 1, startRow = 2, colNames = FALSE, keepNA = FALSE)
  }
  fill("Dates", dates, 16); fill("Pb210", pb, 8); fill("Strat", strat, 10); fill("Rings", rings, 9); fill("Model_options", mo, 5)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
dates_df <- function(lab, depth, type, age, err, thick = NA, curve = NA) {
  data.frame(`Lab ID` = as.character(lab), Depth = depth, Thickness = thick, `Age type` = type, Age = age, Error = err, `d13C` = NA, `Age basis` = NA,
             `Calibration curve` = curve, `Reservoir offset (yr)` = NA, `Reservoir offset SD (yr)` = NA, `Include in model` = "Yes", `Reason if excluded` = NA,
             Material = NA, `Material detail` = NA, Notes = NA, check.names = FALSE, stringsAsFactors = FALSE)
}
mo_df <- function(model, ...) { a <- list(...); data.frame(Model = model, Parameter = names(a), Value = unname(unlist(a)), Unit = NA, Notes = NA, stringsAsFactors = FALSE) }

# comparison of two age tables (columns depth, lo, med, hi, mean)
std_ages <- function(d, depth, lo, med, hi, mean = NA) {
  data.frame(depth = round(as.numeric(d[[depth]]), 4), lo = as.numeric(d[[lo]]), med = as.numeric(d[[med]]), hi = as.numeric(d[[hi]]),
             mean = if (is.na(mean)) NA_real_ else as.numeric(d[[mean]]))
}
read_ages_txt <- function(f) { a <- utils::read.table(f, header = TRUE, sep = "\t", stringsAsFactors = FALSE, check.names = FALSE); std_ages(a, 1, 2, 4, 3, if (ncol(a) >= 5 && !grepl("accrate", names(a)[5], ignore.case = TRUE)) 5 else NA) }
gui_ages <- function(folder) {
  f <- list.files(folder, pattern = "_age_depth\\.csv$", full.names = TRUE)[1]
  if (is.na(f)) stop("the results folder has no *_age_depth.csv")
  a <- utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
  pick <- function(rx) { j <- grep(rx, names(a))[1]; if (is.na(j)) stop("column not found in ", basename(f), ": ", rx); j }
  std_ages(a, 1, pick("^Min"), pick("^(Median|Best)"), pick("^Max"), { j <- grep("^Mean", names(a))[1]; if (is.na(j)) NA else j })
}
compare_ages <- function(g, d, tol0 = 0) {
  m <- merge(g, d, by = "depth", suffixes = c(".g", ".d"))
  out <- list(n_g = nrow(g), n_d = nrow(d), n = nrow(m), only_g = nrow(g) - nrow(m), only_d = nrow(d) - nrow(m))
  if (nrow(m) == 0) return(out)
  for (v in c("lo", "med", "hi", "mean")) {
    x <- m[[paste0(v, ".g")]] - m[[paste0(v, ".d")]]
    out[[paste0("max_", v)]] <- if (all(is.na(x))) NA_real_ else max(abs(x), na.rm = TRUE)
    out[[paste0("avg_", v)]] <- if (all(is.na(x))) NA_real_ else mean(abs(x), na.rm = TRUE)
  }
  same <- with(m, abs(lo.g - lo.d) <= tol0 & abs(med.g - med.d) <= tol0 & abs(hi.g - hi.d) <= tol0)
  out$pct_same <- 100 * mean(same, na.rm = TRUE)
  out
}
SUM <- list()
add_row <- function(tool, core, setting, gvd, ref = NULL, tol0 = 0, note = "") {
  r <- data.frame(Tool = tool, Core = core, Setting = setting, `Depths compared` = if (is.null(gvd) || is.null(gvd$n)) NA else gvd$n,
                  `Depths only in one table` = if (is.null(gvd) || is.null(gvd$n)) NA else gvd$only_g + gvd$only_d,
                  `GUI vs direct: largest difference in median/best age (yr)` = gvd$max_med %||% NA, `GUI vs direct: mean difference in median/best age (yr)` = gvd$avg_med %||% NA,
                  `GUI vs direct: largest difference, lower bound (yr)` = gvd$max_lo %||% NA, `GUI vs direct: largest difference, upper bound (yr)` = gvd$max_hi %||% NA,
                  `Depths identical (%)` = gvd$pct_same %||% NA,
                  `Chance spread (two direct runs): largest difference in median/best age (yr)` = if (is.null(ref)) NA else ref$max_med %||% NA,
                  `Chance spread: largest difference, lower bound (yr)` = if (is.null(ref)) NA else ref$max_lo %||% NA,
                  `Chance spread: largest difference, upper bound (yr)` = if (is.null(ref)) NA else ref$max_hi %||% NA,
                  check.names = FALSE, stringsAsFactors = FALSE)
  verdict <- "NOT COMPARED"
  if (!is.null(gvd) && !is.null(gvd$n) && gvd$n > 0) {
    mx <- c(gvd$max_lo, gvd$max_med, gvd$max_hi)
    if (gvd$only_g + gvd$only_d > 0) verdict <- "DIFFERENT DEPTHS"
    else if (all(mx <= tol0, na.rm = TRUE)) verdict <- "IDENTICAL"
    else if (!is.null(ref) && !is.null(ref$max_med) && all(mx <= c(ref$max_lo, ref$max_med, ref$max_hi), na.rm = TRUE)) verdict <- "AGREES (within chance spread)"
    else verdict <- "DIFFERS"
  }
  r$Verdict <- verdict; r$Note <- note
  SUM[[length(SUM) + 1]] <<- r
  cat(sprintf("  => %s | %s | %s : %s%s\n", tool, core, setting, verdict, if (nzchar(note)) paste0(" (", note, ")") else ""))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
add_fail <- function(tool, core, setting, why) {
  r <- data.frame(Tool = tool, Core = core, Setting = setting, `Depths compared` = NA, `Depths only in one table` = NA,
                  `GUI vs direct: largest difference in median/best age (yr)` = NA, `GUI vs direct: mean difference in median/best age (yr)` = NA,
                  `GUI vs direct: largest difference, lower bound (yr)` = NA, `GUI vs direct: largest difference, upper bound (yr)` = NA, `Depths identical (%)` = NA,
                  `Chance spread (two direct runs): largest difference in median/best age (yr)` = NA, `Chance spread: largest difference, lower bound (yr)` = NA,
                  `Chance spread: largest difference, upper bound (yr)` = NA, Verdict = "NOT RUN", Note = why, check.names = FALSE, stringsAsFactors = FALSE)
  SUM[[length(SUM) + 1]] <<- r
  cat(sprintf("  => %s | %s | %s : NOT RUN (%s)\n", tool, core, setting, why))
}
step <- function(txt) cat("\n", strrep("-", 78), "\n", txt, "\n", sep = "")
quiet <- function(expr) { out <- NULL; capture.output(out <- force(expr)); out }   # package chatter is not wanted in the report; errors still propagate
run_gui <- function(fun, wb, outdir, hooks) {
  r <- fun(wb, outdir = outdir, hooks = hooks)
  if (!isTRUE(r$ok)) {
    why <- "the wrapper did not finish (see the run log above)"
    pf <- list.files(outdir, pattern = "_PROBLEMS_.*\\.txt$", full.names = TRUE)
    if (length(pf)) { tx <- trimws(grep("^\\s*\\*", readLines(pf[1], warn = FALSE), value = TRUE)); if (length(tx)) why <- paste("the GUI's own checks refused the workbook:", paste(sub("^\\*\\s*", "", tx), collapse = " | ")) }
    stop(why)
  }
  r$folder
}

# ---------------------------------------------------------------- the seed test
LONG <- list(); SUMM <- list()
nseeds_for <- function(tool) if (tool == "plum") NS_PLUM else NS
rng <- function(x) { x <- x[is.finite(x)]; if (!length(x)) c(NA_real_, NA_real_, NA_real_) else c(min(x), stats::median(x), max(x)) }
write_outputs <- function() {
  if (!length(SUMM)) return(invisible(NULL))
  S <- do.call(rbind, SUMM); L <- do.call(rbind, LONG)
  utils::write.csv(S, file.path(here, paste0("seed_spread_summary_", stamp, ".csv")), row.names = FALSE)
  utils::write.csv(L, file.path(here, paste0("seed_spread_pairs_", stamp, ".csv")), row.names = FALSE)
  try({
    wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "Summary"); openxlsx::writeData(wb, "Summary", S)
    openxlsx::addStyle(wb, "Summary", openxlsx::createStyle(textDecoration = "bold", wrapText = TRUE, valign = "top"), rows = 1, cols = seq_len(ncol(S)))
    openxlsx::setRowHeights(wb, "Summary", rows = 1, heights = 75)
    openxlsx::addWorksheet(wb, "Pairs"); openxlsx::writeData(wb, "Pairs", L)
    openxlsx::addWorksheet(wb, "How to read"); openxlsx::writeData(wb, "How to read", data.frame(Note = c(
      "Each case is run at N seeds, once as plain R (the package function) and once through GUIsmores with the same seed. Differences are the largest over all depths, in calendar years (cal BP).",
      "Same seed: GUIsmores versus plain R at one seed. Expected 0 yr (coffee: up to 0.05 yr, the GUI table is rounded to 0.1 yr).",
      "Chance spread: plain R at one seed versus plain R at another, every pair of seeds (min, median, max over the pairs).",
      "GUI, different seeds: the GUIsmores run at one seed versus plain R at another seed, every ordered pair. If the GUI layer adds nothing, these look like the chance spread.",
      "The first two seeds (20261019 and 7654321) are the pair used in the earlier validation table, so that pair should reproduce its chance-spread value.")))
    openxlsx::saveWorkbook(wb, file.path(here, paste0("seed_spread_summary_", stamp, ".xlsx")), overwrite = TRUE)
  }, silent = TRUE)
}
seed_test <- function(tool, core, setting, direct, gui, tol0 = 0) {
  n <- nseeds_for(tool); seeds <- SEEDS[seq_len(n)]
  D <- vector("list", n); G <- vector("list", n)
  for (k in seq_len(n)) {
    cat(sprintf("  seed %d (%d of %d): plain R ...\n", seeds[k], k, n)); D[[k]] <- direct(seeds[k])
    cat("    GUIsmores route ...\n"); G[[k]] <- gui(seeds[k])
  }
  rows <- list(); add <- function(kind, i, j, cmp) rows[[length(rows) + 1]] <<- data.frame(Tool = tool, Core = core, Setting = setting, Comparison = kind, SeedA = seeds[i], SeedB = seeds[j],
        `Depths compared` = cmp$n %||% NA, `Max diff median/best (yr)` = cmp$max_med %||% NA, `Max diff lower (yr)` = cmp$max_lo %||% NA, `Max diff upper (yr)` = cmp$max_hi %||% NA, check.names = FALSE, stringsAsFactors = FALSE)
  for (i in seq_len(n)) add("GUI vs plain R, same seed", i, i, compare_ages(G[[i]], D[[i]]))
  for (i in seq_len(n - 1)) for (j in (i + 1):n) add("plain R vs plain R, different seeds", i, j, compare_ages(D[[i]], D[[j]]))
  for (i in seq_len(n)) for (j in seq_len(n)) if (i != j) add("GUI vs plain R, different seeds", i, j, compare_ages(G[[i]], D[[j]]))
  L <- do.call(rbind, rows); LONG[[length(LONG) + 1]] <<- L
  g <- function(kind, col) L[[col]][L$Comparison == kind]
  same <- "GUI vs plain R, same seed"; pp <- "plain R vs plain R, different seeds"; gd <- "GUI vs plain R, different seeds"
  smax <- c(max(g(same, "Max diff lower (yr)"), na.rm = TRUE), max(g(same, "Max diff median/best (yr)"), na.rm = TRUE), max(g(same, "Max diff upper (yr)"), na.rm = TRUE))
  r_pp <- rng(g(pp, "Max diff median/best (yr)")); r_gd <- rng(g(gd, "Max diff median/best (yr)"))
  S <- data.frame(Tool = tool, Core = core, Setting = setting, Seeds = n,
    `Same seed: largest GUI-vs-plain difference, median/best (yr)` = smax[2], `Same seed: largest, lower bound (yr)` = smax[1], `Same seed: largest, upper bound (yr)` = smax[3],
    `Plain vs plain, different seeds: smallest (yr)` = r_pp[1], `Plain vs plain: median (yr)` = r_pp[2], `Plain vs plain: largest (yr)` = r_pp[3],
    `GUI vs plain, different seeds: smallest (yr)` = r_gd[1], `GUI vs plain: median (yr)` = r_gd[2], `GUI vs plain: largest (yr)` = r_gd[3],
    `Same-seed verdict` = if (all(smax <= tol0, na.rm = TRUE)) "IDENTICAL at every seed" else "DIFFERS at some seed", check.names = FALSE, stringsAsFactors = FALSE)
  SUMM[[length(SUMM) + 1]] <<- S
  cat(sprintf("  => %s | %s | %s : same-seed %s (max %.3g yr); chance spread %.3g / %.3g / %.3g yr (min/median/max); GUI vs plain at different seeds %.3g / %.3g / %.3g yr\n",
              tool, core, setting, S$`Same-seed verdict`, max(smax, na.rm = TRUE), r_pp[1], r_pp[2], r_pp[3], r_gd[1], r_gd[2], r_gd[3]))
  write_outputs()
}
fail <- function(tool, core, setting, why) {
  SUMM[[length(SUMM) + 1]] <<- data.frame(Tool = tool, Core = core, Setting = setting, Seeds = NA, `Same seed: largest GUI-vs-plain difference, median/best (yr)` = NA, `Same seed: largest, lower bound (yr)` = NA,
    `Same seed: largest, upper bound (yr)` = NA, `Plain vs plain, different seeds: smallest (yr)` = NA, `Plain vs plain: median (yr)` = NA, `Plain vs plain: largest (yr)` = NA,
    `GUI vs plain, different seeds: smallest (yr)` = NA, `GUI vs plain: median (yr)` = NA, `GUI vs plain: largest (yr)` = NA, `Same-seed verdict` = paste("NOT RUN:", why), check.names = FALSE, stringsAsFactors = FALSE)
  cat(sprintf("  => %s | %s | %s : NOT RUN (%s)\n", tool, core, setting, why)); write_outputs()
}

# ---------------------------------------------------------------- Bacon
if ("bacon" %in% sel) for (core in c("MSB2K", "RLGH3")) local({
  core <- core
  step(paste0("Bacon, ", core))
  tryCatch({
    src <- pkgfile("rbacon", file.path("Cores", core, paste0(core, ".csv")))
    if (!nzchar(src) || !file.exists(src)) stop("the example core file was not found: ", src)
    d <- readcsv(src); if (!"cc" %in% names(d)) d$cc <- 1
    dmin <- min(d$depth); dmax <- max(d$depth)
    cat("  ", nrow(d), "dates; depths", dmin, "to", dmax, "cm; output step 1 cm\n")
    dt <- dates_df(d$labID, d$depth, ifelse(d$cc == 0, "cal BP", "14C BP"), d$age, d$error)
    direct <- function(seed) {
      cd <- fresh("bacon", core, paste0("direct_", seed), "coredir"); dir.create(file.path(cd, core), showWarnings = FALSE); file.copy(src, file.path(cd, core, paste0(core, ".csv")))
      cd <- paste0(cd, "/")
      a <- keep_formals(FUN$bacon, list(core = core, coredir = cd, d.min = dmin, d.max = dmax, d.by = 1, seed = seed, ask = FALSE, suggest = FALSE,
                                        accept.suggestions = FALSE, plot.pdf = FALSE, verbose = FALSE))
      info <- quiet(do.call(FUN$bacon, a))
      f <- paste0(info$prefix, "_ages.txt"); if (!file.exists(f)) f <- list.files(cd, pattern = "_ages\\.txt$", recursive = TRUE, full.names = TRUE)[1]
      read_ages_txt(f)
    }
    gui <- function(seed) {
      wb <- file.path(fresh("bacon", core, paste0("gui_", seed)), paste0(core, "_gui.xlsx"))
      make_wb(wb, list("Core ID" = paste0(core, "_gui"), "Core name" = paste(core, "(rbacon example core)"), "Depth position" = "mid", "Age model output depth minimum" = dmin,
                       "Age model output depth maximum" = dmax, "Age model output depth step" = 1, "Run Bacon" = "Yes"), dates = dt, mo = mo_df("Bacon", seed = seed))
      gui_ages(run_gui(run_bacon, wb, file.path(dirname(wb), "Results"), HOOKS$bacon %||% list()))
    }
    seed_test("Bacon (rbacon)", core, "package defaults", direct, gui)
  }, error = function(e) fail("Bacon (rbacon)", core, "package defaults", conditionMessage(e)))
})

# ---------------------------------------------------------------- clam
if ("clam" %in% sel) {
  core <- "Example"
  src <- pkgfile("clam", file.path("Example", "Example.csv"))
  tn <- c("interpolation", "polynomial", "cubic spline", "smooth spline", "loess")
  for (type in 1:5) local({
    type <- type
    step(paste0("clam, ", core, ", type ", type, " (", tn[type], ")"))
    tryCatch({
      if (!nzchar(src) || !file.exists(src)) stop("the example core file was not found: ", src)
      d <- readcsv(src); dmin <- min(d$depth); dmax <- max(d$depth)
      if (any(!is.na(d$reservoir))) stop("this core has reservoir offsets; the comparison is not set up for them")
      calbp <- !is.na(d$cal_BP) & is.na(d$C14_age)
      dt <- dates_df(d$ID, d$depth, ifelse(calbp, "cal BP", "14C BP"), ifelse(calbp, d$cal_BP, d$C14_age), d$error)
      direct <- function(seed) {
        cd <- fresh("clam", type, paste0("direct_", seed), "coredir"); dir.create(file.path(cd, core), showWarnings = FALSE); file.copy(src, file.path(cd, core, paste0(core, ".csv")))
        cd <- paste0(cd, "/")
        a <- keep_formals(FUN$clam, list(core = core, coredir = cd, type = type, its = 1000, dmin = dmin, dmax = dmax, every = 1, ask = FALSE,
                                         plotpdf = FALSE, plotpng = FALSE, storedat = FALSE))
        set.seed(seed); quiet(do.call(FUN$clam, a))
        f <- list.files(cd, pattern = "_ages\\.txt$", recursive = TRUE, full.names = TRUE)[1]
        if (is.na(f)) stop("clam wrote no *_ages.txt")
        read_ages_txt(f)
      }
      gui <- function(seed) {
        wb <- file.path(fresh("clam", type, paste0("gui_", seed)), paste0(core, "_gui.xlsx"))
        make_wb(wb, list("Core ID" = paste0(core, "_gui"), "Core name" = "clam example core", "Depth position" = "mid", "Age model output depth minimum" = dmin,
                         "Age model output depth maximum" = dmax, "Age model output depth step" = 1, "Run clam" = "Yes", "Date summary error model" = if (isTRUE(pkg_default(FUN$clam, "calibt", FALSE) %in% FALSE)) "Normal" else "Student-t"),
                dates = dt, mo = mo_df("clam", type = type, its = 1000, seed = seed))
        gui_ages(run_gui(run_clam, wb, file.path(dirname(wb), "Results"), HOOKS$clam %||% list()))
      }
      seed_test("clam", core, paste0("type ", type, " (", tn[type], "), 1000 iterations"), direct, gui)
    }, error = function(e) fail("clam", core, paste0("type ", type, " (", tn[type], ")"), conditionMessage(e)))
  })
}

# ---------------------------------------------------------------- rplum (slow: each run takes minutes)
if ("plum" %in% sel) for (core in c("HP1C", "LL14")) local({
  core <- core
  step(paste0("rplum, ", core))
  tryCatch({
    srcp <- pkgfile("rplum", file.path("Cores", core, paste0(core, ".csv")))
    if (!nzchar(srcp) || !file.exists(srcp)) stop("the example core file was not found: ", srcp)
    src14 <- pkgfile("rplum", file.path("Cores", core, paste0(core, "_14C.csv"))); has14 <- nzchar(src14) && file.exists(src14)
    p <- readcsv(srcp)
    pcol <- function(rx) { j <- grep(rx, names(p), fixed = FALSE)[1]; if (is.na(j)) stop("column not found in ", basename(srcp), ": ", rx); p[[j]] }
    lab <- p[[1]]; depth <- pcol("^depth"); dens <- pcol("^density"); pb210 <- pcol("^210Pb"); pbsd <- pcol("^sd\\(210Pb"); thick <- pcol("^thickness")
    ra <- if (any(grepl("^226Ra", names(p)))) pcol("^226Ra") else NULL; rasd <- if (!is.null(ra)) pcol("^sd\\(226Ra") else NULL
    sdate <- 2018.5; racase <- if (is.null(ra)) 0 else 2; nsupp <- if (is.null(ra)) NA else 0
    dd <- if (has14) readcsv(src14) else NULL
    if (!is.null(dd) && !"cc" %in% names(dd)) dd$cc <- 1
    if (is.null(ra)) {
      fn <- if (STUB) HOOKS$plum$check_equi else utils::getFromNamespace("check.equi", "rplum")
      nsupp <- as.integer(fn(data.frame(id = lab, pb = pb210, sd = pbsd, stringsAsFactors = FALSE), FALSE))
    }
    dmax <- ceiling(max(c(depth, if (!is.null(dd)) dd$depth)))
    cat("  ", nrow(p), "Pb-210 rows; sampling date", sdate, "; n.supp", nsupp, "; Ra-226 case", racase, "; output 0 to", dmax, "cm step 1\n")
    direct <- function(seed) {
      cd <- fresh("plum", core, paste0("direct_", seed), "coredir"); dir.create(file.path(cd, core), showWarnings = FALSE)
      file.copy(srcp, file.path(cd, core, paste0(core, ".csv"))); if (has14) file.copy(src14, file.path(cd, core, paste0(core, "_14C.csv")))
      cd <- paste0(cd, "/")
      a <- list(core = core, coredir = cd, d.min = 0, d.max = dmax, d.by = 1, seed = seed, ask = FALSE, suggest = FALSE, plot.pdf = FALSE, verbose = FALSE)
      if (is.null(ra)) { a$date.sample <- sdate; a$n.supp <- nsupp; a$ra.case <- racase }
      if (has14) a$otherdates <- paste0(core, "_14C.csv")
      a <- keep_formals(FUN$plum, a)
      quiet(do.call(FUN$plum, a))
      f <- list.files(cd, pattern = "_ages\\.txt$", recursive = TRUE, full.names = TRUE)[1]
      if (is.na(f)) stop("rplum wrote no *_ages.txt")
      read_ages_txt(f)
    }
    pbdf <- data.frame(`Lab ID` = lab, Depth = depth - thick / 2, Thickness = thick, dens = dens, pb = pb210, sd = pbsd, ra = if (is.null(ra)) NA else ra, rasd = if (is.null(rasd)) NA else rasd, check.names = FALSE)
    names(pbdf)[4:8] <- c("Dry bulk density (g/cm3)", "Pb-210 activity", "Pb-210 SD", "Ra-226 activity", "Ra-226 SD")
    dt <- if (has14) dates_df(dd$labID, dd$depth, ifelse(dd$cc == 0, "cal BP", "14C BP"), dd$age, dd$error) else NULL
    gui <- function(seed) {
      wb <- file.path(fresh("plum", core, paste0("gui_", seed)), paste0(core, "_gui.xlsx"))
      make_wb(wb, list("Core ID" = paste0(core, "_gui"), "Core name" = paste(core, "(rplum example core)"), "Depth position" = "mid", "Age model output depth minimum" = 0,
                       "Age model output depth maximum" = dmax, "Age model output depth step" = 1, "Run rplum" = "Yes", "Pb-210 sampling date (C.E.)" = sdate, "Pb-210 activity unit" = "Bq/kg",
                       "Pb-210 tail points for supported activity" = if (is.na(nsupp) || racase == 2) NA else nsupp, "Ra-226 case" = racase),
              dates = dt, pb = pbdf, mo = mo_df("rplum", seed = seed))
      gui_ages(run_gui(run_plum, wb, file.path(dirname(wb), "Results"), HOOKS$plum %||% list()))
    }
    seed_test("rplum", core, paste0("package defaults; sampling date ", sdate, ", n.supp ", nsupp, ", Ra-226 case ", racase), direct, gui)
  }, error = function(e) fail("rplum", core, "package defaults", conditionMessage(e)))
})

# ---------------------------------------------------------------- coffee (stratigraphic order)
if ("coffee" %in% sel) for (core in c("mystrat", "undated_example", "gaps_nogamma", "block_example")) local({
  core <- core
  label <- if (core == "gaps_nogamma") "gaps_example, gamma gap row removed" else core
  step(paste0("coffee (strat), ", label))
  tryCatch({
    src <- pkgfile("coffee", paste0(if (core == "gaps_nogamma") "gaps_example" else core, ".csv"))
    if (!nzchar(src) || !file.exists(src)) stop("the example file was not found: ", src)
    d <- readcsv(src); names(d) <- c("lab", "age", "error", "position", "cc")[seq_along(names(d))]
    if (any(d$cc %in% c(13, 14))) {
      if (core == "gaps_nogamma") { d <- d[!(d$cc %in% 13), , drop = FALSE]; src <- file.path(fresh("strat", core, "srcfile"), paste0(core, ".csv")); dd <- d; names(dd) <- c("lab ID", "age", "error", "position", "cc"); utils::write.csv(dd, src, row.names = FALSE, quote = FALSE, na = "") }
      else stop("this example contains a gamma gap (type 13) or a uniform gap (type 14), which the GUIsmores version does not support")
    }
    if (is.unsorted(d$position)) stop("this example has positions that decrease down the file, which this version does not accept")
    isd <- d$cc == 10
    if (isd[1] || isd[nrow(d)]) stop("this example has an undated level at the top or bottom of the sequence")
    cat("  ", nrow(d), "rows; its, burnin, thinning: package defaults\n")
    direct <- function(seed) {
      cd <- fresh("strat", core, paste0("direct_", seed), "stratdir"); dir.create(file.path(cd, core), showWarnings = FALSE); file.copy(src, file.path(cd, core, paste0(core, ".csv")))
      a <- keep_formals(FUN$strat, list(name = core, strat.dir = cd, ask = FALSE, talk = FALSE, show.progress = FALSE, save.info = TRUE, pdf = FALSE, png = FALSE, BCAD = FALSE))
      set.seed(seed); info <- quiet(do.call(FUN$strat, a))
      O <- NULL; if (!is.null(info) && !is.null(info$output)) O <- as.matrix(info$output)
      else { f <- file.path(cd, core, paste0(core, ".out")); if (file.exists(f)) O <- as.matrix(utils::read.table(f)) }
      if (is.null(O)) stop("coffee returned no output")
      data.frame(depth = seq_len(ncol(O)), lo = apply(O, 2, quantile, 0.025, names = FALSE), med = apply(O, 2, stats::median), hi = apply(O, 2, quantile, 0.975, names = FALSE), mean = colMeans(O))
    }
    rt <- ifelse(d$cc == 10, "Undated level", ifelse(d$cc == 11, "Gap (exact)", ifelse(d$cc == 12, "Gap (normal)", "Date")))
    at <- ifelse(rt == "Date", ifelse(d$cc == 0, "cal BP", "14C BP"), NA)
    sdf <- data.frame(`Lab ID` = d$lab, Position = d$position, `Row type` = rt, `Age type` = at, Age = ifelse(rt == "Undated level", NA, d$age), Error = ifelse(rt %in% c("Date", "Gap (normal)"), d$error, NA),
                      `Calibration curve` = NA, `Include in model` = "Yes", `Reason if excluded` = NA, Notes = NA, check.names = FALSE, stringsAsFactors = FALSE)
    norm_default <- isTRUE(pkg_default(FUN$strat, "normal", TRUE))
    gui <- function(seed) {
      wb <- file.path(fresh("strat", core, paste0("gui_", seed)), paste0(core, "_gui.xlsx"))
      make_wb(wb, list("Core ID" = paste0(core, "_gui"), "Core name" = paste(core, "(coffee example)"), "Run coffee (strat)" = "Yes", "Date summary error model" = if (norm_default) "Normal" else "Student-t"),
              strat = sdf, mo = mo_df("coffee (strat)", seed = seed))
      fol <- run_gui(run_coffee_strat, wb, file.path(dirname(wb), "Results"), HOOKS$strat %||% list())
      f <- list.files(fol, pattern = "_coffee_strat_ages\\.csv$", full.names = TRUE)[1]; if (is.na(f)) stop("no coffee strat ages csv in the results folder")
      a <- utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
      std_ages(data.frame(depth = seq_len(nrow(a)), a[[grep("^Min", names(a))[1]]], a[["Median cal BP"]], a[[grep("^Max", names(a))[1]]], a[["Mean cal BP"]]), 1, 2, 3, 4, 5)
    }
    seed_test("coffee (strat)", label, "package defaults", direct, gui, tol0 = 0.051)
  }, error = function(e) fail("coffee (strat)", label, "package defaults", conditionMessage(e)))
})

# ---------------------------------------------------------------- summary
step("SUMMARY")
if (length(SUMM)) {
  S <- do.call(rbind, SUMM)
  show <- S[, c("Tool", "Core", "Setting", "Seeds", "Same seed: largest GUI-vs-plain difference, median/best (yr)", "Plain vs plain, different seeds: smallest (yr)", "Plain vs plain: largest (yr)", "GUI vs plain, different seeds: smallest (yr)", "GUI vs plain: largest (yr)", "Same-seed verdict")]
  names(show)[5:9] <- c("same-seed max", "chance min", "chance max", "GUI/diff-seed min", "GUI/diff-seed max"); print(show, row.names = FALSE, right = FALSE)
  cat("\nFiles in ", here, ": seed_spread_summary_", stamp, ".xlsx / .csv, seed_spread_pairs_", stamp, ".csv\n", sep = "")
} else cat("No case produced a result.\n")
cat("\nFinished. Report: ", repfile, "\n", sep = "")
