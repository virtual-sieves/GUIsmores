# GUIsmores - date tools (round 1): Calibrate, Convert, Pool, Weighted mean.   DRAFT v0
# One workbook, one sheet per tool (Tool_Calibrate, Tool_Convert, Tool_Pool, Tool_Weighted_mean), plus the usual Settings sheet
# and a "Run tool ..." Yes/No row per tool. Each tool writes its own results folder (workbook, figure, run_log, copy of the input).
# Nothing is guessed: input problems are reported with sheet, column letter and row. rice/rintcal do the calibration and curve work;
# the plain arithmetic conversions are implemented here with rice's definitions (checked against rice by 3_Validation/validate_convert.R).

TOOL_RUN_KEYS <- c(Calibrate = "Run tool Calibrate", Convert = "Run tool Convert", Pool = "Run tool Pool", "Weighted mean" = "Run tool Weighted mean")
TOOL_SHEETS   <- c(Calibrate = "Tool_Calibrate", Convert = "Tool_Convert", Pool = "Tool_Pool", "Weighted mean" = "Tool_Weighted_mean")
TOOL_TAGS     <- c(Calibrate = "calibrate", Convert = "convert", Pool = "pool", "Weighted mean" = "weighted_mean")

# later rounds define these when their files are sourced; an empty default lets the earlier validation scripts source only the files they need
for (.nm in c("R2_TOOLS", "R3_TOOLS", "R4_TOOLS")) if (!exists(.nm, envir = globalenv(), inherits = FALSE)) assign(.nm, character(), envir = globalenv())
rm(.nm)

CONV_SCALES_FROM <- c("14C BP", "F14C", "pMC", "D14C", "cal BP", "C.E.", "B.C.E.", "b2k")
CONV_SCALES_TO   <- c(CONV_SCALES_FROM, "14C age on the curve", "cal BP (curve intercept)")
CONV_FAM14       <- c("14C BP", "F14C", "pMC", "D14C")
CONV_FAMCAL      <- c("cal BP", "C.E.", "B.C.E.", "b2k")
LAMBDA_CAMBRIDGE <- 5730 / log(2)     # rice's default for Delta14C
POOL_OPTS        <- c("threshold")
CAL_OPTS         <- c("figure_layout")
CAL_LAYOUTS      <- c("shared axis", "one panel per date")

# ---------------------------------------------------------------- Settings helper shared by the tools
tools_settings <- function(S, iss) {
  hdr <- c("Setting", "Value")
  row_of <- function(key) { i <- match(key, names(S)); if (is.na(i)) NULL else i + 1 }
  pbname <- sget(S, "Post-bomb curve"); if (is.na(pbname)) pbname <- "none"
  pbcode <- 0
  if (pbname != "none") {
    if (pbname %in% names(RGUI_BACON_PB)) pbcode <- unname(RGUI_BACON_PB[pbname])
    else add_error(iss, "Settings", hdr, "Value", row_of("Post-bomb curve"), paste0("post-bomb curve '", pbname, "' cannot be passed to rice in this version"), paste0("choose one of: ", paste(names(RGUI_BACON_PB), collapse = ", ")))
  }
  fig_set_theme(S, iss)   # the figure theme is fixed once per run (the Figure rows are checked in check_settings)
  list(pbname = pbname, pbcode = pbcode, dR = num(sget(S, "Default reservoir offset (yr)")), dSD = num(sget(S, "Default reservoir offset SD (yr)")),
       prob = num(sget(S, "Confidence interval (probability)")), errmodel = sget(S, "Date summary error model"),
       normal = identical(sget(S, "Date summary error model"), "Normal"), default_curve = sget(S, "Default calibration curve"), basis = sget(S, "14C age basis"))
}

# reads a tool sheet; returns data.frame of the filled rows with Excel row numbers (xl_row), or NULL (error recorded)
tools_read_rows <- function(path, sheet, required, entry_cols, iss, min_rows = 1) {
  D <- read_sheet(path, sheet)
  if (is.null(D)) { iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "' could not be read.")); return(NULL) }
  hdr <- names(D)
  miss <- setdiff(required, hdr)
  if (length(miss)) {
    iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "': required column(s) missing or misspelled: ", paste(miss, collapse = ", "), " -> headers must match the template exactly (including capital letters)."))
    return(NULL)
  }
  g <- function(name) if (name %in% hdr) D[[name]] else rep(NA, nrow(D))
  keep <- if (nrow(D)) which(apply(do.call(cbind, lapply(entry_cols, g)), 1, function(r) any(!is_blank(r)))) else integer()
  if (length(keep) < min_rows) {
    iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "': ", if (min_rows <= 1) "no data rows found" else paste0("fewer than ", min_rows, " data rows"), " -> fill the sheet (delete or overwrite the example row)."))
    return(NULL)
  }
  list(D = D, hdr = hdr, keep = keep, xl_row = keep + 1, g = g)
}

# ---------------------------------------------------------------- calibration helpers (Calibrate)
tools_cd <- function(age, err, cc, pbcode, dR, dSD, normal, hooks = list()) rgui_caldist(age, err, cc, pbcode, dR, dSD, normal, hooks)

# a calibrate function for cal_range_table that also keeps each distribution (keyed by its inputs)
tools_make_calfun <- function(store, hooks) {
  function(age, err, cc, pbcode, dR, dSD, prob, normal = TRUE) {
    cd <- tools_cd(age, err, cc, pbcode, dR, dSD, normal, hooks)
    key <- paste(age, err, cc, pbcode, dR, dSD, normal, sep = "|")
    assign(key, cd, envir = store)
    h <- (hooks[["hpd"]] %||% rice::hpd)(cd, prob = prob)
    list(hpds = h, wmean = sum(cd[, 1] * cd[, 2]) / sum(cd[, 2]), truncated = attr(cd, "truncated_at"))
  }
}
tools_dist_key <- function(Dt, i) {
  cc <- if (Dt$curve_used[i] %in% names(RGUI_BACON_CC)) unname(RGUI_BACON_CC[Dt$curve_used[i]]) else Dt$curve_used[i]
  paste(Dt$age_used[i], Dt$err_used[i], cc, Dt$pbcode[i], Dt$dR_used[i], Dt$dSD_used[i], Dt$normal[i], sep = "|")
}

draw_calibrated <- function(cds, Dt, prob, title, ref_text) {
  # one row per date, first date at the top; shaded calibrated distribution, bar(s) for the probability range(s), dot for the weighted mean
  n <- length(cds)
  op <- par(mar = c(7.5, 3, 4, 12), xpd = FALSE); on.exit(par(op))
  ok <- !vapply(cds, is.null, logical(1))
  xr <- range(unlist(lapply(cds[ok], function(m) m[, 1])), na.rm = TRUE)
  xr <- fig_xlim(xr)
  plot(NA, xlim = xr, ylim = c(n + 0.6, 0.2), xlab = "Age (cal BP = years before 1950 C.E.)", ylab = "", main = title, cex.main = fig_fit(title, 1.2, par("din")[1] * 0.95, font = 2), axes = FALSE, xaxs = fig_xs())
  fig_axes(xr, c(n + 0.6, 0.2), y = "none")
  for (i in seq_len(n)) {
    if (!ok[i]) { text(mean(xr), i, paste0(Dt$lab[i], ": could not be calibrated"), col = fcol("bad"), cex = 0.8); next }
    m <- cds[[i]]; p <- m[, 2] / max(m[, 2]) * 0.8
    polygon(c(m[1, 1], m[, 1], m[nrow(m), 1]), c(i, i - p, i), col = fcol("fill", 0.6), border = fcol("edge"), lwd = 0.5)
    rg <- attr(cds, "ranges")[[i]]
    if (!is.null(rg)) segments(rg$lo, i + 0.12, rg$hi, i + 0.12, col = fcol("good"), lwd = 4, lend = 1)
    if (!is.na(Dt$wmean[i])) points(Dt$wmean[i], i, pch = 16, cex = 0.9, col = fcol("fg"))
  }
  par(xpd = TRUE)
  text(xr[2] + 0.02 * diff(xr), seq_len(n), labels = paste0(Dt$lab, "\n", fmt_num(round(Dt$age_used)), " +/- ", fmt_num(round(Dt$err_used)), " 14C BP"), adj = 0, cex = 0.7)
  flegend(x = grconvertX(0.5, "ndc", "user"), y = grconvertY(0.42, "inches", "user"), xjust = 0.5, yjust = 0, horiz = TRUE, bty = "n", cex = 0.75, strip = TRUE,
          legend = c("calibrated distribution", paste0(round(100 * prob), "% range(s)"), "weighted mean"), col = c(fcol("edge"), fcol("good"), fcol("fg")), lwd = c(NA, 4, NA), pch = c(15, NA, 16), pt.cex = c(1.5, 1, 1))
  text(grconvertX(0.12, "inches", "user"), grconvertY(0.14, "inches", "user"), ref_text, adj = 0, cex = 0.6, xpd = TRUE, col = fcol("fg"))
}

draw_calibrated_panels <- function(cds, Dt, prob, title, ref_text) {
  # one panel per date, each with its own age axis (first date at the top)
  n <- length(cds)
  ok <- !vapply(cds, is.null, logical(1))
  heights <- c(rep(1, n), 0.8)
  layout(matrix(seq_len(n + 1), ncol = 1), heights = heights); fig_cex()
  op <- par(oma = c(0, 0, 3, 0)); on.exit({ par(op); layout(1) })
  for (i in seq_len(n)) {
    par(mar = c(2.6, 4.5, 1.2, if (fig_axis_set("age")) 2.4 else 1))
    if (!ok[i]) { plot.new(); text(0.5, 0.5, paste0(Dt$lab[i], ": could not be calibrated"), col = fcol("bad")); next }
    m <- cds[[i]]; keepi <- m[, 2] > max(m[, 2]) * 0.001
    xr <- range(m[keepi, 1]); pad <- 0.04 * diff(xr); if (!is.finite(pad) || pad == 0) pad <- 5
    xr <- fig_xlim(xr + c(-pad, pad))
    plot(NA, xlim = xr, ylim = c(0, 1.15), xlab = "", ylab = "", axes = FALSE, xaxs = fig_xs())
    fig_axes(xr, c(0, 1.15), y = "none")
    p <- m[, 2] / max(m[, 2])
    polygon(c(m[1, 1], m[, 1], m[nrow(m), 1]), c(0, p, 0), col = fcol("fill", 0.6), border = fcol("edge"), lwd = 0.5)
    rg <- attr(cds, "ranges")[[i]]
    if (!is.null(rg)) segments(rg$lo, -0.0, rg$hi, -0.0, col = fcol("good"), lwd = 5, lend = 1)
    if (!is.na(Dt$wmean[i])) points(Dt$wmean[i], 0.04, pch = 16, cex = 1, col = fcol("fg"))
    fmtext(paste0(Dt$lab[i], "   ", fmt_num(round(Dt$age_used[i])), " +/- ", fmt_num(round(Dt$err_used[i])), " 14C BP"), side = 3, line = 0, adj = 0, cex = 0.8, font = 2)
  }
  par(mar = c(0, 0, 0, 0)); plot.new()
  flegend("top", horiz = TRUE, bty = "n", cex = 0.85, strip = TRUE, legend = c("calibrated distribution", paste0(round(100 * prob), "% range(s)"), "weighted mean"),
         col = c(fcol("edge"), fcol("good"), fcol("fg")), lwd = c(NA, 4, NA), pch = c(15, NA, 16), pt.cex = c(1.5, 1, 1), x.intersp = 0.8)
  text(0.01, 0.50, "Age (cal BP = years before 1950 C.E.). Each panel has its own age axis; heights are relative within a panel.", adj = 0, cex = fig_fit("Age (cal BP = years before 1950 C.E.). Each panel has its own age axis; heights are relative within a panel.", 0.7, par("pin")[1] * 0.98))
  text(0.01, 0.25, ref_text, adj = 0, cex = fig_fit(ref_text, 0.6, par("pin")[1] * 0.98), xpd = TRUE)
  fmtext(title, outer = TRUE, side = 3, line = 1, font = 2, cex = 1.2)
}

# ---------------------------------------------------------------- Convert: the arithmetic
cv_to_f14c <- function(from, x, t) {   # value on 'from' (a 14C-family scale) -> F14C (vectorized in x only)
  switch(from, "14C BP" = exp(-x / RGUI_LAMBDA), "F14C" = x, "pMC" = x / 100, "D14C" = (x / 1000 + 1) * exp(-t / LAMBDA_CAMBRIDGE), NA_real_)
}
cv_from_f14c <- function(to, f, t) {
  switch(to, "14C BP" = ifelse(f > 0, -RGUI_LAMBDA * log(f), NA_real_), "F14C" = f, "pMC" = 100 * f, "D14C" = 1000 * (f * exp(t / LAMBDA_CAMBRIDGE) - 1), NA_real_)
}
cv_to_calbp <- function(from, x) to_cal_bp(from, x)
cv_from_calbp <- function(to, x) {
  switch(to, "cal BP" = x, "b2k" = x + 50, "C.E." = ifelse(x <= 1949, 1950 - x, NA_real_), "B.C.E." = ifelse(x >= 1950, x - 1949, NA_real_), NA_real_)
}
# one conversion with errors: returns list(res, lo_err, up_err, formula, note)
cv_convert <- function(from, to, x, e, t) {
  note <- ""
  if (from %in% CONV_FAM14 && to %in% CONV_FAM14) {
    f <- function(v) cv_from_f14c(to, cv_to_f14c(from, v, t), t)
    res <- f(x)
    if (is.na(res)) return(list(res = NA_real_, lo = NA_real_, up = NA_real_, formula = "", note = "the value cannot be converted (F14C and pMC must be above 0)"))
    lo <- up <- NA_real_
    if (!is.na(e)) { a <- f(x - e); b <- f(x + e); lo <- res - min(a, b, na.rm = TRUE); up <- max(a, b, na.rm = TRUE) - res }
    lc <- fmt_num(round(LAMBDA_CAMBRIDGE, 2))
    step1 <- switch(from, "14C BP" = "F14C = exp(-age/8033)", "F14C" = NULL, "pMC" = "F14C = pMC/100", "D14C" = paste0("F14C = (D14C/1000 + 1) exp(-t/", lc, ")"))
    step2 <- switch(to, "14C BP" = "age = -8033 ln(F14C)", "F14C" = NULL, "pMC" = "pMC = 100 F14C", "D14C" = paste0("D14C = 1000 (F14C exp(t/", lc, ") - 1)"))
    fm <- paste0(paste(c(step1, step2), collapse = "; "), "  (8033 = Libby mean-life; ", lc, " = Cambridge mean-life 5730/ln 2; t = calendar age in cal BP)")
    if (!is.na(e) && !isTRUE(all.equal(lo, up, tolerance = 1e-9))) note <- "the conversion is not linear, so the error is asymmetric: both sides are given (rice reports only the larger one)"
    return(list(res = res, lo = lo, up = up, formula = fm, note = note))
  }
  if (from %in% CONV_FAMCAL && to %in% CONV_FAMCAL) {
    cb <- cv_to_calbp(from, x); res <- cv_from_calbp(to, cb)
    if (is.na(res)) return(list(res = NA_real_, lo = NA_real_, up = NA_real_, formula = "", note = paste0(fmt_num(cb), " cal BP is ", if (to == "C.E.") "B.C.E.; choose To scale B.C.E." else "C.E.; choose To scale C.E.")))
    return(list(res = res, lo = e, up = e, formula = "cal BP = 1950 - C.E. year = 1949 + B.C.E. number (no year 0) = b2k age - 50; error unchanged", note = ""))
  }
  list(res = NA_real_, lo = NA_real_, up = NA_real_, formula = "", note = "radiocarbon scales and calendar scales cannot be converted into one another without a curve")
}

# curve helpers (rintcal does the reading; interpolation as rice::calBPtoC14 does)
tools_curve_matrix <- function(curve, pbcode, calbp, hooks = list()) {
  f <- hooks$ccurve %||% rintcal::ccurve
  if (calbp < 0 && pbcode > 0) return(f(1, pbcode))
  if (curve %in% names(RGUI_BACON_CC)) f(unname(RGUI_BACON_CC[curve]), FALSE) else f(curve)
}
tools_curve_age <- function(curve, pbcode, calbp, hooks = list()) {
  cv <- tools_curve_matrix(curve, pbcode, calbp, hooks)
  c(age = stats::approx(cv[, 1], cv[, 2], xout = calbp, rule = 1)$y, err = stats::approx(cv[, 1], cv[, 3], xout = calbp, rule = 1)$y)
}
tools_curve_intercept <- function(curve, pbcode, y, hooks = list()) {
  f <- hooks$c14tocalbp %||% rice::C14tocalBP
  r <- if (y < 0 && pbcode > 0) f(y, cc = 1, postbomb = pbcode, rule = 1)
       else if (curve %in% names(RGUI_BACON_CC)) f(y, cc = unname(RGUI_BACON_CC[curve]), postbomb = FALSE, rule = 1)
       else f(y, cc = 1, thiscurve = (hooks$ccurve %||% rintcal::ccurve)(curve), postbomb = FALSE, rule = 1)
  r <- sort(unique(as.numeric(r))); r[!is.na(r)]
}

# ---------------------------------------------------------------- Pool and Weighted mean: the arithmetic
pool_stats <- function(y, er, threshold) {
  w <- 1 / er^2
  m <- sum(w * y) / sum(w); me <- 1 / sqrt(sum(w))
  chi <- sum(w * (y - m)^2); df <- length(y) - 1; p <- if (df > 0) stats::pchisq(chi, df, lower.tail = FALSE) else NA_real_
  list(n = length(y), mean = m, err = me, chi = chi, df = df, p = p, ok = !is.na(p) && p >= threshold)
}
draw_pool <- function(G, title, ref_text, threshold, tool_label) {
  # G: list of groups, each list(name, lab, y, er, st). One row per date, a labeled block per group.
  nrow_total <- sum(vapply(G, function(g) length(g$y) + 1.2, numeric(1)))
  xr <- range(unlist(lapply(G, function(g) c(g$y - 2 * g$er, g$y + 2 * g$er, g$st$mean - 2 * g$st$err, g$st$mean + 2 * g$st$err))))
  op <- par(mar = c(7.5, 3, 4, 12), xpd = FALSE); on.exit(par(op))
  plot(NA, xlim = xr, ylim = c(nrow_total + 0.4, 0.8), xlab = "14C age (14C yr BP)", ylab = "", main = title, cex.main = fig_fit(title, 1.2, par("din")[1] * 0.95, font = 2), axes = FALSE)
  fig_axes(xr, c(nrow_total + 0.4, 0.8), y = "none", use_age = FALSE)   # 14C yr BP: the cal BP age-axis rows do not apply
  r <- 0; any_bad <- any(!vapply(G, function(g) isTRUE(g$st$ok), logical(1)))
  for (gi in seq_along(G)) {
    g <- G[[gi]]; r <- r + 1.2; r0 <- r + 1; r1 <- r + length(g$y)
    col <- if (isTRUE(g$st$ok)) fcol("good") else fcol("bad")
    rect(g$st$mean - g$st$err, r0 - 0.5, g$st$mean + g$st$err, r1 + 0.5, col = grDevices::adjustcolor(col, 0.15), border = NA)
    segments(g$st$mean, r0 - 0.5, g$st$mean, r1 + 0.5, col = col, lwd = 2)
    for (k in seq_along(g$y)) { rr <- r + k; segments(g$y[k] - g$er[k], rr, g$y[k] + g$er[k], rr, lwd = 2, col = fcol("fg")); points(g$y[k], rr, pch = 16, col = fcol("fg")) }
    text(xr[1], r0 - 0.75, g$name, adj = 0, font = 2, cex = 0.85, col = fcol("fg"))
    par(xpd = TRUE)
    text(xr[2] + 0.02 * diff(xr), r0:r1, labels = g$lab, adj = 0, cex = 0.7, col = fcol("fg"))
    par(xpd = FALSE)
    r <- r1
  }
  par(xpd = TRUE)
  flegend(x = grconvertX(0.5, "ndc", "user"), y = grconvertY(0.42, "inches", "user"), xjust = 0.5, yjust = 0, horiz = TRUE, bty = "n", cex = 0.75, strip = TRUE,
          legend = c("date (1 sd)", "mean +/- 1 sd (consistent)", if (any_bad) paste0("mean +/- 1 sd (chi-square p < ", threshold, ")")),
          col = c(fcol("fg"), fcol("good"), if (any_bad) fcol("bad")), lwd = c(2, 6, 6))
  text(grconvertX(0.12, "inches", "user"), grconvertY(0.14, "inches", "user"), ref_text, adj = 0, cex = 0.6, xpd = TRUE, col = fcol("fg"))
}

GUIDE_TOOL_CALIBRATE <- c(
  "DRAFT guide: how to read these results (Calibrate dates). This text is a placeholder and will be rewritten and reviewed before release.",
  "Each radiocarbon date is turned into a calibrated probability distribution of calendar ages, using the calibration curve named for that date. Ages are in cal BP = calendar years before 1950 C.E.",
  "Date_summary uses the layout of a published radiocarbon table: one line per calibrated range, the area under the probability curve for each range, and the weighted mean (the mean of the whole distribution). A date with several ranges is ambiguous: do not quote the weighted mean alone.",
  "Calibrated holds, for each date, the weighted mean, median and most probable year, with the C.E./B.C.E. label. Distributions holds the full probability per calendar year for every date, for your own plots.",
  "Rows_used lists every row with the conversions, curve and reservoir offset actually used.",
  "Not checked by this tool: whether the material is suited to the curve you chose, whether a reservoir offset is appropriate, or whether the date is contaminated. Those are scientific judgments."
)
GUIDE_TOOL_CONVERT <- c(
  "DRAFT guide: how to read these results (Convert). This text is a placeholder and will be rewritten and reviewed before release.",
  "Each row of Converted is one conversion. 'Formula' states what was used. Errors are 1 standard deviation.",
  "14C BP, F14C and pMC are related through F14C = exp(-age/8033) (the Libby mean-life, as 14C ages are reported). D14C also needs the sample's calendar age (cal BP) and uses the Cambridge mean-life (5730/ln 2). Because the relation is logarithmic, an error that is symmetric on one scale is asymmetric on another; the lower and upper errors are both given, and 'Error' is the larger one (the one rice reports).",
  "cal BP, C.E., B.C.E. and b2k are plain shifts (there is no year 0): cal BP = 1950 - C.E. year = 1949 + B.C.E. number = b2k age - 50.",
  "'14C age on the curve' is the 14C age of the calibration curve at a calendar age. '(curve intercept)' lists every calendar age where the curve crosses a 14C age: it ignores errors, is not calibration, and can return several values; use Calibrate for real work.",
  "Not checked by this tool: whether a value is on the scale you named. A wrong 'From scale' gives a wrong answer."
)
GUIDE_TOOL_POOL <- c(
  "DRAFT guide: how to read these results (Pool replicates). This text is a placeholder and will be rewritten and reviewed before release.",
  "Replicate radiocarbon dates on the same sample should agree within their errors. Following Ward and Wilson (1978), a chi-square test asks whether the scatter is larger than the quoted errors explain. If the p-value is at or above the threshold, the dates are treated as consistent and combined into one weighted mean with its error; if not, the tool says so and does not give a pooled value to use.",
  "Use this only for several measurements of the SAME sample. It is not valid for dates from different samples or depths.",
  "Pooled_ages gives, for each group, the number of dates, chi-square, degrees of freedom, p-value, the verdict, and the weighted mean and error (the columns 'Pooled age' and 'Pooled error' are the pasteable pair for Tool_Calibrate when the verdict is consistent).",
  "A reservoir offset is not applied here: apply it when you calibrate the pooled age.",
  "Not checked by this tool: whether the dates really are replicates of one sample."
)
GUIDE_TOOL_WMEAN <- c(
  "DRAFT guide: how to read these results (Weighted mean). This text is a placeholder and will be rewritten and reviewed before release.",
  "The weighted mean of several 14C ages, each weighted by 1/error squared, with its error 1/sqrt(sum of weights). The chi-square test and p-value are shown for information; unlike Pool, a mean is always given, and a warning appears when the p-value is below the threshold.",
  "A weighted mean of dates from different samples has no clear meaning; use it on measurements of one sample or one event.",
  "A reservoir offset is not applied here: apply it when you calibrate the result."
)

# ---------------------------------------------------------------- the shared runner
tools_cal_fmt <- function(x) fmt_num(round(x, 1))

run_tool <- function(tool, wb_path, outdir = NULL, hooks = list()) {
  stopifnot(tool %in% names(TOOL_SHEETS))
  sheet <- TOOL_SHEETS[[tool]]; run_key <- TOOL_RUN_KEYS[[tool]]; tag <- TOOL_TAGS[[tool]]
  LOG <- character()
  log_fun <- function(txt) { cat(txt); LOG <<- c(LOG, txt) }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S"); t0 <- Sys.time()
  wb_path <- normalizePath(wb_path, winslash = "/", mustWork = FALSE)
  if (is.null(outdir)) outdir <- file.path(dirname(wb_path), "Results")
  log_fun(paste0("== date tool: ", tool, " == ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\nWorkbook: ", wb_path, "\n"))

  iss <- new_issues()
  ctx <- coffee_open(wb_path, iss, sheet)
  S <- if (!is.null(ctx)) ctx$S else list()
  prep <- NULL
  if (!is.null(ctx)) {
    check_settings(S, iss, run_key, any_14c = tool %in% c("Calibrate", "Convert", R2_TOOLS, "Push normal", "Sim date", "howmuchC14"))
    cs <- tools_settings(S, iss)
    if (!length(iss$errors)) prep <- tools_prepare(tool, ctx, S, cs, iss)
  }
  ok <- report_issues(iss, log_fun)
  if (!ok || is.null(prep)) {
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    pf <- file.path(outdir, paste0(tools::file_path_sans_ext(basename(wb_path)), "_", tag, "_PROBLEMS_", stamp, ".txt"))
    try(writeLines(LOG, pf), silent = TRUE)
    log_fun(paste0("\nNothing was run. The list above was saved to: ", pf, "\n"))
    return(list(ok = FALSE, folder = NULL))
  }
  n_early_warnings <- length(unique(iss$warnings))
  core <- sget(S, "Core ID"); core_name <- sget(S, "Core name")

  needs <- c("openxlsx", if (tool %in% c("Calibrate", R2_TOOLS, "Push normal")) c("rice", "rintcal"), if (tool == "Convert" && prep$needs_curve) c("rice", "rintcal"), if (tool %in% c("Contaminate", "Muck") && isTRUE(prep$needs_rice)) "rice", if (tool %in% R4_TOOLS && isTRUE(prep$needs_rice)) "rice", if (tool %in% R4_TOOLS && isTRUE(prep$needs_curve)) "rintcal")
  if (!isTRUE(hooks$skip_packages)) {
    miss <- rgui_ensure_packages(unique(needs), log_fun)
    if (length(miss)) {
      log_fun(paste0("\nThese R packages are missing and could not be installed automatically: ", paste(miss, collapse = ", "), "\nInstall them (see the installation guide) or send this log to the person helping you.\n"))
      return(list(ok = FALSE, folder = NULL))
    }
  }

  folder <- file.path(outdir, paste0(core, "_", tag, "_", stamp))
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  folder <- normalizePath(folder, winslash = "/")
  file.copy(wb_path, file.path(folder, paste0("input_copy_", basename(wb_path))), overwrite = TRUE)
  log_path <- file.path(folder, "run_log.txt")
  writeLines(LOG, log_path)
  logcon <- file(log_path, open = "at")
  sink(logcon, split = TRUE)
  on.exit({ try(sink(), silent = TRUE); try(close(logcon), silent = TRUE) }, add = TRUE)
  log_fun <- function(txt) cat(txt)
  log_fun(paste0("Results folder: ", folder, "\n"))

  out <- tryCatch(tools_compute(tool, prep, S, cs, iss, folder, core, core_name, log_fun, hooks),
                  error = function(e) { log_fun(paste0("\nTHE TOOL STOPPED WITH AN ERROR:\n  ", conditionMessage(e), "\n")); NULL })
  if (is.null(out)) return(list(ok = FALSE, folder = folder))

  # Run_info
  vers <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not available")
  rows <- list()
  ri <- function(sec, item, val, note = "") rows[[length(rows) + 1]] <<- data.frame(Section = sec, Item = item, Value = as.character(val), Note = note, stringsAsFactors = FALSE)
  ri("Run", "Tool", tool); ri("Run", "Started", format(t0, "%Y-%m-%d %H:%M:%S %Z"))
  ri("Run", "Duration (minutes)", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 3))
  ri("Run", "Workbook", basename(wb_path), "a copy is saved in this folder"); ri("Run", "Workbook schema", sget(S, "Schema version"))
  ri("Run", "Core ID", core); ri("Run", "Core name", ifelse(is.na(core_name), "", core_name)); ri("Run", "Input sheet", sheet)
  ri("Software", "R", R.version.string); ri("Software", "Platform", R.version$platform)
  rows <- c(rows, fig_run_info_list())   # the figure settings actually used
  for (p in c("rice", "rintcal", "openxlsx")) ri("Software", p, vers(p))
  ri("Software", "GUIsmores wrapper", "v0 draft (date tools)")
  ri("Time scales", "Reference year for BP", "1950 C.E.", "14C BP and cal BP are years before 1950 C.E.; B.C.E./C.E. and BP are different scales and are never treated as equal")
  ri("Time scales", "B.C.E. convention", "no year 0", "cal BP = 1949 + B.C.E. number; cal BP = 1950 - C.E. year")
  for (r in out$run_info) ri(r[1], r[2], r[3], if (length(r) > 3) r[4] else "")
  ri("Warnings", "Number of warnings", length(unique(iss$warnings)), "see the Warnings sheet")
  ri_df <- do.call(rbind, rows)

  xl <- file.path(folder, paste0(core, "_", tag, "_results.xlsx"))
  res_ok <- tryCatch({ build_results_workbook(xl, ri_df, out$primary, out$used, iss$warnings, out$dsum, out$dsum_notes, guide = out$guide,
                                              extra = out$extra, ages_name = out$primary_name, dates_name = out$used_name); TRUE },
                     error = function(e) { log_fun(paste0("The results workbook could not be written: ", conditionMessage(e), "\n")); FALSE })
  for (nm in names(out$csv)) utils::write.csv(out$csv[[nm]], file.path(folder, paste0(core, "_", tag, "_", nm, ".csv")), row.names = FALSE)
  late <- setdiff(unique(iss$warnings), unique(iss$warnings)[seq_len(n_early_warnings)])
  if (length(late)) { log_fun("\nWARNINGS FROM THE RUN (also in the Warnings sheet):\n"); for (w in late) log_fun(paste0("  - ", w, "\n")) }
  log_fun(paste0("\nDONE. Results folder:\n  ", folder, "\n  Results workbook: ", basename(xl), if (!res_ok) " (FAILED)" else "", "\n",
                 if (length(out$figs)) paste0("  Figures: ", paste(basename(out$figs), collapse = ", "), "\n") else ""))
  invisible(list(ok = res_ok, folder = folder, workbook = xl, figures = out$figs))
}

# ---------------------------------------------------------------- tool-specific input reading and checks
tools_prepare <- function(tool, ctx, S, cs, iss) {
  rd <- ctx$rd; sheet <- TOOL_SHEETS[[tool]]
  if (tool %in% R2_TOOLS) return(tools_prepare_r2(tool, ctx, S, cs, iss))
  if (tool %in% R3_TOOLS) return(tools_prepare_r3(tool, ctx, S, cs, iss))
  if (tool %in% R4_TOOLS) return(tools_prepare_r4(tool, ctx, S, cs, iss))
  if (tool == "Calibrate") {
    D <- read_sheet(rd, sheet)
    if (is.null(D)) { iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "' could not be read.")); return(NULL) }
    attr(D, "date_cells") <- rgui_date_cells(rd, sheet)
    Dt <- check_dates(D, S, iss, "mid", sget(S, "Post-bomb curve"), sheet = sheet, required = c("Lab ID", "Age type", "Age", "Error"), tool = TRUE)
    if (is.null(Dt) || length(iss$errors)) return(NULL)
    Dt <- convert_dates(Dt, S, iss)
    bad <- rintcal_missing_curves(unique(Dt$curve_used))
    if (length(bad)) iss$errors <- c(iss$errors, paste0("The installed rintcal does not contain the curve file(s) for: ", paste(bad, collapse = ", "), "."))
    Dt$pbcode <- cs$pbcode; Dt$normal <- cs$normal
    if (any(Dt$age_used < 0) && cs$pbcode == 0) iss$errors <- c(iss$errors, "A date is younger than modern after conversion (negative 14C age) but the post-bomb curve is 'none': choose one in Settings.")
    opts <- read_model_options(rd, "Calibrate", iss)
    layout <- "shared axis"; layout_src <- "default"
    for (nm in names(opts)) {
      oh <- c("Model", "Parameter", "Value")
      if (!(nm %in% CAL_OPTS)) add_error(iss, "Model_options", oh, "Parameter", opts[[nm]]$row, paste0("'", nm, "' is not an option of the Calibrate tool"), "the only option is figure_layout (shared axis or one panel per date)")
      else if (!(opts[[nm]]$value %in% CAL_LAYOUTS)) add_error(iss, "Model_options", oh, "Value", opts[[nm]]$row, paste0("figure_layout '", opts[[nm]]$value, "' is not allowed"), paste0("use one of: ", paste(CAL_LAYOUTS, collapse = ", ")))
      else { layout <- opts[[nm]]$value; layout_src <- "workbook" }
    }
    if (length(iss$errors)) return(NULL)
    return(list(Dt = Dt, needs_curve = TRUE, layout = layout, layout_src = layout_src))
  }
  if (tool == "Convert") return(tools_prepare_convert(rd, S, cs, iss, sheet))
  tools_prepare_pool(tool, rd, S, cs, iss, sheet)
}

tools_prepare_convert <- function(rd, S, cs, iss, sheet) {
  req <- c("Row ID", "Value", "From scale", "To scale")
  rr <- tools_read_rows(rd, sheet, req, c("Row ID", "Value", "From scale", "To scale"), iss)
  if (is.null(rr)) return(NULL)
  g <- rr$g; keep <- rr$keep; xl <- rr$xl_row; hdr <- rr$hdr
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl[i], msg, fix)
  R <- data.frame(xl_row = xl, id = trimws(as.character(g("Row ID")[keep])), value = num(g("Value")[keep]), err = num(g("Error")[keep]),
                  from = trimws(as.character(g("From scale")[keep])), to = trimws(as.character(g("To scale")[keep])),
                  t = num(g("Calendar age for D14C (cal BP)")[keep]), curve_in = trimws(as.character(g("Calibration curve")[keep])), stringsAsFactors = FALSE)
  rawv <- g("Value")[keep]; rawe <- g("Error")[keep]; rawt <- g("Calendar age for D14C (cal BP)")[keep]
  R$curve_used <- NA_character_; R$curve_source <- NA_character_
  seen <- character(); needs_curve <- FALSE
  for (i in seq_len(nrow(R))) {
    if (is_blank(R$id[i])) E("Row ID", i, "Row ID is blank", "give every row a label (any text)")
    else { if (R$id[i] %in% seen) E("Row ID", i, paste0("duplicate Row ID '", R$id[i], "'"), "Row IDs must be unique"); seen <- c(seen, R$id[i]) }
    if (is_blank(rawv[i]) || is.na(R$value[i])) E("Value", i, paste0("'", if (is_blank(rawv[i])) "" else rawv[i], "' is not a number"), "enter the value to convert")
    if (!is_blank(rawe[i]) && (is.na(R$err[i]) || R$err[i] < 0)) E("Error", i, paste0("'", rawe[i], "' is not a number >= 0"), "enter the 1 sd error or leave blank")
    if (is_blank(R$from[i]) || !(R$from[i] %in% CONV_SCALES_FROM)) E("From scale", i, paste0("'", if (is_blank(R$from[i])) "" else R$from[i], "' is not an allowed scale"), paste0("choose one of: ", paste(CONV_SCALES_FROM, collapse = ", ")))
    if (is_blank(R$to[i]) || !(R$to[i] %in% CONV_SCALES_TO)) E("To scale", i, paste0("'", if (is_blank(R$to[i])) "" else R$to[i], "' is not an allowed scale"), paste0("choose one of: ", paste(CONV_SCALES_TO, collapse = ", ")))
    fr <- R$from[i]; to <- R$to[i]
    if (!is.na(fr) && !is.na(to) && fr %in% CONV_SCALES_FROM && to %in% CONV_SCALES_TO) {
      curve_to <- to %in% c("14C age on the curve", "cal BP (curve intercept)")
      if (to == "14C age on the curve" && !(fr %in% CONV_FAMCAL)) E("To scale", i, paste0("'14C age on the curve' needs a calendar scale as From scale, not ", fr), "use cal BP, C.E., B.C.E. or b2k, or choose a different To scale")
      else if (to == "cal BP (curve intercept)" && !(fr %in% c("14C BP", "F14C", "pMC"))) E("To scale", i, paste0("'cal BP (curve intercept)' needs 14C BP, F14C or pMC as From scale, not ", fr), "choose one of those, or a different To scale; D14C needs a calendar age and is not an age to look up on the curve")
      else if (!curve_to && ((fr %in% CONV_FAM14) != (to %in% CONV_FAM14))) E("To scale", i, paste0("cannot convert ", fr, " into ", to, " without a calibration curve"), "calibrate with the Calibrate tool, or use 'cal BP (curve intercept)' (14C to calendar, illustration only) or '14C age on the curve' (calendar to 14C)")
      if (curve_to) {
        needs_curve <- TRUE
        cv <- if (is_blank(R$curve_in[i])) cs$default_curve else R$curve_in[i]
        R$curve_used[i] <- cv; R$curve_source[i] <- if (is_blank(R$curve_in[i])) "default (Settings)" else "per-row"
        if (!is.na(cv) && !(cv %in% RGUI_CURVES)) E("Calibration curve", i, paste0("'", cv, "' is not in the curve list"), "choose from the drop-down or leave blank")
      } else if (!is_blank(R$curve_in[i])) E("Calibration curve", i, "a curve is given but this conversion does not use one", "leave the curve blank (it is only for the two curve-based To scales)")
      d14 <- fr == "D14C" || to == "D14C"
      if (d14 && (is_blank(rawt[i]) || is.na(R$t[i]))) E("Calendar age for D14C (cal BP)", i, "D14C conversions need the calendar age of the sample in cal BP", "enter it (years before 1950 C.E.; negative after 1950)")
      if (!d14 && !is_blank(rawt[i])) add_warning(iss, paste0(sheet, " row ", xl[i], " (", R$id[i], "): a calendar age was given but this conversion does not use one; it is ignored."))
      if (fr %in% c("F14C", "pMC") && !is.na(R$value[i]) && R$value[i] <= 0) E("Value", i, paste0(fr, " must be above 0"), "check the value")
      if (to %in% c("14C age on the curve", "cal BP (curve intercept)") && !is.na(R$err[i])) add_warning(iss, paste0(sheet, " row ", xl[i], " (", R$id[i], "): the curve-based conversions do not use the input error; it is ignored."))
    }
  }
  if (length(iss$errors)) return(NULL)
  list(R = R, needs_curve = needs_curve)
}

tools_prepare_pool <- function(tool, rd, S, cs, iss, sheet) {
  req <- c("Group", "Lab ID", "Age", "Error")
  rr <- tools_read_rows(rd, sheet, req, c("Group", "Lab ID", "Age", "Error", "Include"), iss, min_rows = 2)
  if (is.null(rr)) return(NULL)
  g <- rr$g; keep <- rr$keep; xl <- rr$xl_row; hdr <- rr$hdr
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl[i], msg, fix)
  R <- data.frame(xl_row = xl, group = trimws(as.character(g("Group")[keep])), lab = trimws(as.character(g("Lab ID")[keep])), age = num(g("Age")[keep]),
                  err = num(g("Error")[keep]), include = trimws(as.character(g("Include")[keep])), reason = trimws(as.character(g("Reason if excluded")[keep])), stringsAsFactors = FALSE)
  rawa <- g("Age")[keep]; rawe <- g("Error")[keep]
  seen <- character()
  for (i in seq_len(nrow(R))) {
    if (is_blank(R$group[i])) E("Group", i, "Group is blank", "every row needs a group name (rows with the same name are combined)")
    if (is_blank(R$lab[i])) E("Lab ID", i, "Lab ID is blank", "give every date a Lab ID")
    else { k <- paste(R$group[i], R$lab[i]); if (k %in% seen) E("Lab ID", i, paste0("duplicate Lab ID '", R$lab[i], "' within group '", R$group[i], "'"), "Lab IDs must be unique within a group"); seen <- c(seen, k) }
    if (is_blank(rawa[i]) || is.na(R$age[i])) E("Age", i, paste0("'", if (is_blank(rawa[i])) "" else rawa[i], "' is not a number"), "enter the 14C age (14C yr BP)")
    if (is_blank(rawe[i]) || is.na(R$err[i])) E("Error", i, "Error is blank or not a number", "enter the 1 standard deviation error")
    else if (R$err[i] <= 0) E("Error", i, "Error must be greater than 0", "enter the reported 1 sd error")
    if (is_blank(R$include[i])) R$include[i] <- "Yes"
    else if (!(R$include[i] %in% c("Yes", "No"))) E("Include", i, paste0("'", R$include[i], "' is not Yes or No"), "choose Yes or No, or leave blank for Yes")
    else if (R$include[i] == "No" && is_blank(R$reason[i])) E("Reason if excluded", i, "a reason is required when Include is No", "for example: failed pretreatment")
  }
  opts <- read_model_options(rd, if (tool == "Pool") "Pool" else "Weighted mean", iss)
  thr <- 0.05; thr_src <- "default"
  for (nm in names(opts)) {
    if (!(nm %in% POOL_OPTS)) add_error(iss, "Model_options", c("Model", "Parameter", "Value"), "Parameter", opts[[nm]]$row, paste0("'", nm, "' is not an option of the ", tool, " tool"), "the only option is threshold (the chi-square p-value below which dates are called inconsistent)")
    else { v <- num(opts[[nm]]$value); if (is.na(v) || v <= 0 || v >= 1) add_error(iss, "Model_options", c("Model", "Parameter", "Value"), "Value", opts[[nm]]$row, paste0("threshold '", opts[[nm]]$value, "' is not a number between 0 and 1"), "for example 0.05") else { thr <- v; thr_src <- "workbook" } }
  }
  if (length(iss$errors)) return(NULL)
  used <- R[R$include == "Yes", , drop = FALSE]
  cnt <- table(used$group)
  for (gname in unique(R$group)) if (is.na(cnt[gname]) || cnt[gname] < 2)
    add_error(iss, sheet, hdr, "Group", R$xl_row[match(gname, R$group)], paste0("group '", gname, "' has fewer than two included dates"), "a mean of one date is not a combination: add dates or exclude the group")
  if (length(iss$errors)) return(NULL)
  list(R = R, threshold = thr, thr_src = thr_src, needs_curve = FALSE)
}

# ---------------------------------------------------------------- computing and results tables
tools_compute <- function(tool, prep, S, cs, iss, folder, core, core_name, log_fun, hooks) {
  title <- if (is.na(core_name)) core else core_name
  if (tool %in% R2_TOOLS) return(tools_compute_r2(tool, prep, S, cs, iss, folder, core, title, log_fun, hooks))
  if (tool %in% R3_TOOLS) return(tools_compute_r3(tool, prep, S, cs, iss, folder, core, title, log_fun, hooks))
  if (tool %in% R4_TOOLS) return(tools_compute_r4(tool, prep, S, cs, iss, folder, core, title, log_fun, hooks))
  if (tool == "Calibrate") return(tools_compute_calibrate(prep, cs, iss, folder, core, title, log_fun, hooks))
  if (tool == "Convert") return(tools_compute_convert(prep, cs, iss, log_fun, hooks))
  tools_compute_pool(tool, prep, cs, iss, folder, core, title, log_fun)
}

tools_save_figs <- function(folder, core, tag, draw, width_in, height_in, log_fun, iss, inplace_legend = FALSE)
  fig_save(folder, paste0(core, "_", tag, "_summary"), draw, width_in, height_in, iss, inplace_legend)

tools_compute_calibrate <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  Dt <- prep$Dt; prob <- cs$prob; n <- nrow(Dt)
  log_fun(paste0("Calibrating ", n, " date(s) with rice (", cs$errmodel, " error model, ", round(100 * prob), "% ranges)...\n"))
  store <- new.env()
  cr <- cal_range_table(Dt, prob, cs$pbcode, tools_make_calfun(store, hooks), log_fun, normal = cs$normal)
  for (i in which(grepl("^could not be calibrated", cr$cal_note))) add_warning(iss, paste0("Row ", Dt$xl_row[i], " (", Dt$lab[i], "): calibrated range not shown. ", cr$cal_note[i]))
  rngs <- attr(cr, "ranges")
  Dt2 <- cbind(Dt, cr)
  cds <- lapply(seq_len(n), function(i) { k <- tools_dist_key(Dt, i); if (exists(k, envir = store, inherits = FALSE)) get(k, envir = store) else NULL })
  attr(cds, "ranges") <- rngs
  # per-date statistics from the distributions
  med <- mode <- rep(NA_real_, n); nrng <- rep(NA_integer_, n)
  for (i in seq_len(n)) if (!is.null(cds[[i]])) {
    m <- cds[[i]]; pr <- m[, 2] / sum(m[, 2]); cdf <- cumsum(pr)
    med[i] <- m[which(cdf >= 0.5)[1], 1]; mode[i] <- m[which.max(m[, 2]), 1]; nrng[i] <- if (is.null(rngs[[i]])) NA_integer_ else nrow(rngs[[i]])
  }
  multi <- which(!is.na(nrng) & nrng > 1)
  if (length(multi)) add_warning(iss, paste0("These dates calibrate to more than one separate range, so the age is ambiguous (do not quote the weighted mean alone): ", paste(Dt$lab[multi], collapse = ", "), "."))
  # summary table in the layout of a published radiocarbon table
  dsum <- build_date_summary(Dt2, rngs, prob)
  dsum[["Depth (cm)"]] <- NULL; dsum[["In model"]] <- NULL
  rice_ver <- tryCatch(as.character(utils::packageVersion("rice")), error = function(e) "(version not available)")
  notes <- c("cal BP = calendar years before 1950 C.E.",
             paste0("Calibrated with rice ", rice_ver, " (caldist) with the ", cs$errmodel, " error model chosen in Settings (Normal = as CALIB, OxCal and clam; Student-t = the heavier-tailed model Bacon and rplum use internally)."),
             paste0("Calibrated age range: the ", round(100 * prob), "% highest-probability range(s) of the calibrated distribution, youngest first."),
             paste0("Share of probability in range (area): the share of the ", round(100 * prob), "% interval's probability falling in each range, the 'area under probability curve' of CALIB tables. The shares of a date sum to 1, so a date with one range shows 1.00."),
             "Weighted mean age: the mean of the whole calibrated probability distribution, sum(age x probability) / sum(probability), as one best single age. A date with several ranges is ambiguous: do not quote the weighted mean alone.",
             "Reservoir offset: subtracted from the 14C age before calibration; its uncertainty is added to the age error (rice caldist, deltaR and deltaSTD).")
  # Calibrated table
  cal_out <- data.frame(`Sheet row` = Dt$xl_row, `Lab ID` = Dt$lab, `14C age used (14C BP)` = round(Dt$age_used, 2), `Error used (1 sd)` = round(Dt$err_used, 2),
                        Curve = Dt$curve_used, `Reservoir offset (yr)` = Dt$dR_used, `Reservoir offset SD (yr)` = Dt$dSD_used,
                        `Calibrated range(s) (cal BP)` = Dt2$cal_ranges, `Share of probability in range (area)` = Dt2$area_txt, `Number of ranges` = nrng,
                        `Weighted mean (cal BP)` = round(Dt2$wmean), `Median (cal BP)` = round(med), `Most probable year (cal BP)` = round(mode),
                        `Weighted mean as C.E./B.C.E.` = cal_bp_label(Dt2$wmean), check.names = FALSE, stringsAsFactors = FALSE)
  # full distributions on a common 1-yr grid
  okc <- which(!vapply(cds, is.null, logical(1)))
  dist_out <- NULL
  if (length(okc)) {
    lo <- floor(min(vapply(okc, function(i) min(cds[[i]][, 1]), numeric(1)))); hi <- ceiling(max(vapply(okc, function(i) max(cds[[i]][, 1]), numeric(1))))
    grid <- seq(lo, hi, by = 1)
    dist_out <- data.frame(`Age (cal BP)` = grid, check.names = FALSE)
    for (i in okc) {
      m <- cds[[i]]; stp <- stats::median(diff(m[, 1])); if (!is.finite(stp) || stp <= 0) stp <- 1
      v <- stats::approx(m[, 1], m[, 2] / sum(m[, 2]) / stp, xout = grid, rule = 1)$y; v[is.na(v)] <- 0
      dist_out[[Dt$lab[i]]] <- signif(v, 6)
    }
    dist_out[["C.E./B.C.E."]] <- cal_bp_label(grid)
  }
  used <- data.frame(`Sheet row` = Dt$xl_row, `Lab ID` = Dt$lab, `Age type entered` = Dt$age_type, `Age entered` = Dt$age_in, `Error entered` = Dt$err_in, `d13C (per mil)` = Dt$d13c_in,
                     `Age basis used` = ifelse(is.na(Dt$basis_used), "", Dt$basis_used), `Age basis source` = ifelse(is.na(Dt$basis_source), "", Dt$basis_source),
                     `14C age passed to rice` = round(Dt$age_used, 3), `Error passed to rice` = round(Dt$err_used, 3), `Conversion applied` = Dt$conversion,
                     `Curve used` = Dt$curve_used, `Curve source` = Dt$curve_source, `Reservoir offset used (yr)` = Dt$dR_used, `Reservoir offset SD used (yr)` = Dt$dSD_used,
                     `Offset source` = ifelse(is.na(Dt$offset_source), "", Dt$offset_source), Material = ifelse(is_blank(Dt$material), "", Dt$material),
                     `Range note` = Dt2$cal_note, check.names = FALSE, stringsAsFactors = FALSE)
  fig_title <- paste0(title, " - calibrated dates")
  ref_text <- "cal BP = calendar years before 1950 C.E. Each shape is one date's calibrated probability distribution (relative height); the green bar(s) are the probability range(s)."
  h <- max(5, 0.55 * n + 3.2)
  if (identical(prep$layout, "one panel per date")) {
    h <- max(5, 1.15 * n + 2.6)
    figs <- tools_save_figs(folder, core, "calibrate", function() draw_calibrated_panels(cds, Dt2, prob, fig_title, ref_text), 10, h, log_fun, iss)
  } else
    figs <- tools_save_figs(folder, core, "calibrate", function() draw_calibrated(cds, Dt2, prob, fig_title, ref_text), 10, h, log_fun, iss)
  nok <- sum(!is.na(Dt2$wmean))
  log_fun(paste0("Calibrated ", nok, " of ", n, " date(s).\n"))
  ri <- list(c("Calibration", "Dates calibrated", paste0(nok, " of ", n)), c("Calibration", "Default curve (Settings)", cs$default_curve),
             c("Calibration", "Curves used", paste(unique(Dt$curve_used), collapse = ", ")), c("Calibration", "Post-bomb curve", cs$pbname),
             c("Calibration", "Default reservoir offset (yr)", fmt_num(cs$dR)), c("Calibration", "Default reservoir offset SD (yr)", fmt_num(cs$dSD)),
             c("Calibration", "Interval probability", prob), c("Calibration", "Error model", cs$errmodel, "Normal = as CALIB/OxCal/clam; Student-t (a = 3, b = 4) = the heavier-tailed model Bacon uses"),
             c("Calibration", "14C age basis (Settings)", cs$basis, "per-row override in the Age basis column; every correction is in Rows_used"),
             c("Figure", "Figure layout", prep$layout, if (identical(prep$layout_src, "default")) "default (Model_options: Calibrate, figure_layout, not set); the other choice is 'one panel per date'" else "from Model_options (Calibrate, figure_layout)"),
             c("Rows", "Rows calibrated", n))
  list(primary_name = "Calibrated", primary = cal_out, used_name = "Rows_used", used = used, extra = if (!is.null(dist_out)) list(Distributions = dist_out) else NULL,
       dsum = dsum, dsum_notes = notes, guide = GUIDE_TOOL_CALIBRATE, csv = list(calibrated = cal_out), figs = figs, run_info = ri)
}

tools_compute_convert <- function(prep, cs, iss, log_fun, hooks) {
  R <- prep$R; n <- nrow(R)
  log_fun(paste0("Converting ", n, " row(s)...\n"))
  res <- rep(NA_real_, n); resT <- rep("", n); err <- lo <- up <- rep(NA_real_, n); fm <- note <- rep("", n)
  did_intercept <- FALSE
  for (i in seq_len(n)) {
    fr <- R$from[i]; to <- R$to[i]; x <- R$value[i]; e <- R$err[i]; t <- R$t[i]
    if (to == "14C age on the curve") {
      cbp <- cv_to_calbp(fr, x)
      r <- tryCatch(tools_curve_age(R$curve_used[i], cs$pbcode, cbp, hooks), error = function(e2) { note[i] <<- paste0("the curve lookup failed: ", conditionMessage(e2)); NULL })
      if (!is.null(r)) {
        if (is.na(r[["age"]])) note[i] <- paste0(fmt_num(cbp), " cal BP is outside the ", R$curve_used[i], " curve", if (cbp < 0 && cs$pbcode == 0) " (a date after 1950 C.E. needs a post-bomb curve in Settings)" else "")
        else { res[i] <- r[["age"]]; err[i] <- lo[i] <- up[i] <- r[["err"]]
               note[i] <- paste0(R$curve_used[i], " curve at ", fmt_num(cbp), " cal BP; the error is the curve's own 1 sd, the input error is not used") }
      }
      fm[i] <- paste0("linear interpolation of the ", R$curve_used[i], " curve (rintcal), as rice::calBPtoC14")
    } else if (to == "cal BP (curve intercept)") {
      y <- cv_from_f14c("14C BP", cv_to_f14c(fr, x, NA), NA)
      cr <- tryCatch(tools_curve_intercept(R$curve_used[i], cs$pbcode, y, hooks), error = function(e2) { note[i] <<- paste0("the curve lookup failed: ", conditionMessage(e2)); NULL })
      if (!is.null(cr)) {
        if (!length(cr)) note[i] <- paste0(fmt_num(round(y, 1)), " 14C BP does not cross the ", R$curve_used[i], " curve")
        else { resT[i] <- paste(fmt_num(round(cr, 1)), collapse = "; "); note[i] <- paste0(length(cr), " crossing(s) of the ", R$curve_used[i], " curve at ", fmt_num(round(y, 1)), " 14C BP, youngest first. WARNING: not calibration - the error is ignored and the curve's wiggles can give several answers") }
      }
      fm[i] <- paste0("every cal BP at which the ", R$curve_used[i], " curve crosses the 14C age (rice::C14tocalBP, an outdated method kept for illustration)")
      did_intercept <- TRUE
    } else {
      o <- cv_convert(fr, to, x, e, t)
      res[i] <- o$res; lo[i] <- o$lo; up[i] <- o$up; err[i] <- if (all(is.na(c(o$lo, o$up)))) NA_real_ else max(o$lo, o$up, na.rm = TRUE); fm[i] <- o$formula; note[i] <- o$note
    }
    if (is.na(res[i]) && !nzchar(resT[i])) add_warning(iss, paste0("Tool_Convert row ", R$xl_row[i], " (", R$id[i], "): no result. ", note[i]))
  }
  if (did_intercept) add_warning(iss, "At least one row uses 'cal BP (curve intercept)': that method ignores the date's error and can return several ages. It is for illustration; calibrate with the Calibrate tool.")
  is_txt <- nzchar(resT)
  conv <- data.frame(`Row ID` = R$id, `Sheet row` = R$xl_row, Value = R$value, Error = R$err, `From scale` = R$from, `To scale` = R$to,
                     Result = signif(res, 10), `Error (larger side)` = signif(err, 6), `Lower error` = signif(lo, 6), `Upper error` = signif(up, 6),
                     `All crossings (curve intercept only)` = resT, Formula = fm, Notes = note, check.names = FALSE, stringsAsFactors = FALSE)
  used <- data.frame(`Row ID` = R$id, `Sheet row` = R$xl_row, `Calendar age for D14C (cal BP)` = R$t, `Curve used` = ifelse(is.na(R$curve_used), "", R$curve_used),
                     `Curve source` = ifelse(is.na(R$curve_source), "", R$curve_source), check.names = FALSE, stringsAsFactors = FALSE)
  nok <- sum(!is.na(res) | is_txt)
  log_fun(paste0("Converted ", nok, " of ", n, " row(s).\n"))
  ri <- list(c("Conversion", "Rows converted", paste0(nok, " of ", n)), c("Conversion", "Libby mean-life (14C ages, F14C, pMC)", RGUI_LAMBDA, "as rice default lambda = 8033"),
             c("Conversion", "Cambridge mean-life (D14C)", fmt_num(round(LAMBDA_CAMBRIDGE, 3)), "5730/ln 2, as rice default for Delta14C"))
  if (prep$needs_curve) ri <- c(ri, list(c("Calibration", "Default curve (Settings)", cs$default_curve), c("Calibration", "Post-bomb curve", cs$pbname)))
  list(primary_name = "Converted", primary = conv, used_name = "Rows_used", used = used, extra = NULL, dsum = NULL, dsum_notes = NULL, guide = GUIDE_TOOL_CONVERT,
       csv = list(converted = conv), figs = character(), run_info = ri)
}

tools_compute_pool <- function(tool, prep, cs, iss, folder, core, title, log_fun) {
  R <- prep$R; thr <- prep$threshold
  groups <- unique(R$group[R$include == "Yes"])
  log_fun(paste0(if (tool == "Pool") "Testing and pooling " else "Averaging ", length(groups), " group(s)...\n"))
  G <- list(); rows <- list(); used_rows <- list()
  for (gname in groups) {
    U <- R[R$group == gname & R$include == "Yes", , drop = FALSE]
    st <- pool_stats(U$age, U$err, thr)
    G[[length(G) + 1]] <- list(name = gname, lab = U$lab, y = U$age, er = U$err, st = st)
    nex <- sum(R$group == gname & R$include == "No")
    verdict <- if (st$ok) "consistent: the dates can be combined" else paste0("NOT consistent (p < ", thr, "): do not combine them as replicates")
    if (!st$ok) add_warning(iss, paste0("Group '", gname, "': chi-square ", round(st$chi, 2), " on ", st$df, " degree(s) of freedom, p = ", signif(st$p, 3), " (threshold ", thr, "). ", if (tool == "Pool") "The dates are not consistent replicates; no pooled age is given." else "The weighted mean is given, but the dates scatter more than their errors explain."))
    row <- data.frame(Group = gname, `Dates used` = st$n, `Dates excluded` = nex, `Chi-square` = round(st$chi, 3), `Degrees of freedom` = st$df, `p-value` = signif(st$p, 4), Threshold = thr,
                      Verdict = verdict, check.names = FALSE, stringsAsFactors = FALSE)
    if (tool == "Pool") { row[["Pooled age (14C BP)"]] <- if (st$ok) round(st$mean, 2) else NA_real_; row[["Pooled error (1 sd)"]] <- if (st$ok) round(st$err, 2) else NA_real_
                          row[["Weighted mean for reference (14C BP)"]] <- round(st$mean, 2); row[["Error for reference (1 sd)"]] <- round(st$err, 2) }
    else { row[["Weighted mean (14C BP)"]] <- round(st$mean, 2); row[["Error (1 sd)"]] <- round(st$err, 2) }
    rows[[length(rows) + 1]] <- row
    z <- (U$age - st$mean) / U$err
    used_rows[[length(used_rows) + 1]] <- data.frame(Group = gname, `Lab ID` = U$lab, `Sheet row` = U$xl_row, `Age (14C BP)` = U$age, `Error (1 sd)` = U$err, Weight = signif(1 / U$err^2, 6),
                                                    `Standardized residual (age - mean) / error` = round(z, 2), Flag = ifelse(abs(z) > 2, "more than 2 sd from the mean", ""), `In the test` = "yes", check.names = FALSE, stringsAsFactors = FALSE)
    ex <- R[R$group == gname & R$include == "No", , drop = FALSE]
    if (nrow(ex)) used_rows[[length(used_rows) + 1]] <- data.frame(Group = gname, `Lab ID` = ex$lab, `Sheet row` = ex$xl_row, `Age (14C BP)` = ex$age, `Error (1 sd)` = ex$err, Weight = NA_real_,
                                                    `Standardized residual (age - mean) / error` = NA_real_, Flag = paste0("EXCLUDED: ", ex$reason), `In the test` = "no", check.names = FALSE, stringsAsFactors = FALSE)
  }
  primary <- do.call(rbind, rows); used <- do.call(rbind, used_rows)
  ref <- if (tool == "Pool") "14C BP = radiocarbon years before 1950 C.E. Dates are 1 sd; the band is the weighted mean +/- 1 sd. A reservoir offset is not applied here; apply it when you calibrate." else
         "14C BP = radiocarbon years before 1950 C.E. Dates are 1 sd; the band is the weighted mean +/- 1 sd. A reservoir offset is not applied here."
  nn <- sum(vapply(G, function(g) length(g$y), numeric(1))) + length(G) - 1
  figs <- tools_save_figs(folder, core, if (tool == "Pool") "pool" else "weighted_mean", function() draw_pool(G, paste0(title, if (tool == "Pool") " - pooled replicates" else " - weighted means"), ref, thr, tool), 10, max(4.5, 0.45 * nn + 3), log_fun, iss)
  nbad <- sum(!vapply(G, function(g) g$st$ok, logical(1)))
  log_fun(paste0(length(G), " group(s); ", nbad, " not consistent at p < ", thr, ".\n"))
  ri <- list(c("Method", "Statistic", "chi-square = sum (age - weighted mean)^2 / error^2, n - 1 degrees of freedom", "Ward and Wilson (1978); weights 1/error^2; mean error = 1/sqrt(sum of weights)"),
             c("Method", "Threshold (p-value)", thr, paste0("source: ", prep$thr_src)), c("Method", "Groups", length(G)), c("Method", "Groups not consistent", nbad),
             c("Method", "Rows excluded", sum(R$include == "No")))
  list(primary_name = if (tool == "Pool") "Pooled_ages" else "Weighted_means", primary = primary, used_name = "Rows_used", used = used, extra = NULL, dsum = NULL, dsum_notes = NULL,
       guide = if (tool == "Pool") GUIDE_TOOL_POOL else GUIDE_TOOL_WMEAN, csv = list(results = primary), figs = figs, run_info = ri)
}
