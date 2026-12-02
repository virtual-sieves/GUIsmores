# GUIsmores - date tools (round 3): Contaminate, Muck, Push normal.   DRAFT v0
# Same pattern as rounds 1 and 2: one sheet per tool, a "Run tool ..." Yes/No row per tool, strict input checks with sheet / column / row
# messages, one results folder per tool.
#  - Contaminate: what 14C age would a sample of a given true age show if it were contaminated with carbon of a known F14C?
#  - Muck:        how much contamination (or what contaminant F14C) would turn a target age into the observed age?
#  - Push normal: shift a calibrated date older or younger by a normally distributed number of years (e.g. an old-wood offset).
# Monte Carlo = Yes calls rice (contaminate, muck). Monte Carlo = No is calculated here from the formulas in the rice help, because in
# rice 2.3.0 the no-Monte-Carlo mode of muck returns NA (or a wrong value) and of contaminate returns no error (found with
# 3_Validation/probe_round3.R). Everything is checked against rice by 3_Validation/validate_tools3.R.

R3_TOOLS      <- c("Contaminate", "Muck", "Push normal")
TOOL_RUN_KEYS <- c(TOOL_RUN_KEYS, "Contaminate" = "Run tool Contaminate", "Muck" = "Run tool Muck", "Push normal" = "Run tool Push normal")
TOOL_SHEETS   <- c(TOOL_SHEETS, "Contaminate" = "Tool_Contaminate", "Muck" = "Tool_Muck", "Push normal" = "Tool_Push_normal")
TOOL_TAGS     <- c(TOOL_TAGS, "Contaminate" = "contaminate", "Muck" = "muck", "Push normal" = "push_normal")
R3_SOLVE      <- c("contamination %", "contaminant F14C")
R3_DIRECTIONS <- c("older", "younger")
R3_LAMBDA     <- 8033          # Libby mean-life, rice's default for 14C ages

# ---------------------------------------------------------------- options (Model_options): no hidden defaults
r3_parse_seed <- function(v) {
  if (tolower(v) == "none") return(list(ok = TRUE, seed = NA_real_))
  s <- num(v)
  if (is.na(s) || s != round(s) || s < 0 || s > 2147483000) return(list(ok = FALSE, seed = NA_real_))
  list(ok = TRUE, seed = s)
}
r3_options <- function(rd, tool, iss) {
  opts <- read_model_options(rd, tool, iss); oh <- c("Model", "Parameter", "Value")
  allowed <- if (tool == "Push normal") c("seed", "draws") else c("monte_carlo", "iterations", "seed")
  for (nm in names(opts)) if (!(nm %in% allowed))
    add_error(iss, "Model_options", oh, "Parameter", opts[[nm]]$row, paste0("'", nm, "' is not an option of the ", tool, " tool"), paste0("the options are: ", paste(allowed, collapse = ", ")))
  missing_row <- function(nm, how) iss$errors <- c(iss$errors, paste0("Sheet 'Model_options': there is no row with Model = ", tool, " and Parameter = ", nm, " -> add it (", how, "). Nothing is assumed for this tool."))
  res <- list(mc = NA, its = NA_real_, seed = NA_real_, seed_text = "", src = "workbook")
  seed_row <- function() {
    if (is.null(opts[["seed"]])) { missing_row("seed", "a whole number such as 123, or the word none for a different random draw every time"); return(invisible()) }
    p <- r3_parse_seed(opts[["seed"]]$value)
    if (!p$ok) add_error(iss, "Model_options", oh, "Value", opts[["seed"]]$row, paste0("seed '", opts[["seed"]]$value, "' is not a whole number or none"), "use a whole number such as 123, or none")
    else { res$seed <<- p$seed; res$seed_text <<- if (is.na(p$seed)) "none" else as.character(p$seed) }
  }
  count_row <- function(nm, minv) {
    if (is.null(opts[[nm]])) { missing_row(nm, paste0("a whole number of ", minv, " or more")); return(NA_real_) }
    v <- num(opts[[nm]]$value)
    if (is.na(v) || v != round(v) || v < minv) { add_error(iss, "Model_options", oh, "Value", opts[[nm]]$row, paste0(nm, " '", opts[[nm]]$value, "' is not a whole number of ", minv, " or more"), paste0("for example ", if (nm == "draws") "100000" else "10000")); return(NA_real_) }
    v
  }
  if (tool == "Push normal") {
    res$its <- count_row("draws", 1000); seed_row()
  } else {
    if (is.null(opts[["monte_carlo"]])) missing_row("monte_carlo", "Yes = rice's Monte Carlo (uncertainties by random draws); No = plain formula calculated here")
    else if (!(opts[["monte_carlo"]]$value %in% c("Yes", "No"))) add_error(iss, "Model_options", oh, "Value", opts[["monte_carlo"]]$row, paste0("monte_carlo '", opts[["monte_carlo"]]$value, "' is not Yes or No"), "choose Yes or No")
    else res$mc <- identical(opts[["monte_carlo"]]$value, "Yes")
    if (isTRUE(res$mc)) { res$its <- count_row("iterations", 100); seed_row() }
    else if (isFALSE(res$mc)) for (nm in c("iterations", "seed")) if (!is.null(opts[[nm]])) add_warning(iss, paste0("Model_options row ", opts[[nm]]$row, ": '", nm, "' is not used when monte_carlo is No; it is ignored."))
  }
  res
}

# ---------------------------------------------------------------- small helpers
r3_chk <- function(raw, val, i, name, E, min = NULL, max = NULL, what = "a number", fix = "enter a number", min_open = FALSE) {
  if (is_blank(raw[i]) || is.na(val[i])) { E(name, i, paste0("'", if (is_blank(raw[i])) "" else raw[i], "' is ", if (is_blank(raw[i])) "blank, not " else "not ", what), fix); return(invisible(FALSE)) }
  if (!is.null(min) && (if (min_open) val[i] <= min else val[i] < min)) { E(name, i, paste0(raw[i], " is not ", what), fix); return(invisible(FALSE)) }
  if (!is.null(max) && val[i] > max) { E(name, i, paste0(raw[i], " is not ", what), fix); return(invisible(FALSE)) }
  invisible(TRUE)
}
r3_f14c <- function(age, er) { f <- exp(-age / R3_LAMBDA); c(f, f * er / R3_LAMBDA) }     # F14C and its 1 sd (first-order)
r3_age  <- function(f, ef) if (is.finite(f) && f > 0) c(-R3_LAMBDA * log(f), R3_LAMBDA * ef / f) else c(NA_real_, NA_real_)
r3_seed_for <- function(seed, i) if (is.na(seed)) NA else seed + i - 1
r3_catch <- function(expr) {      # run expr, collecting rice's messages and warnings as text
  msgs <- character()
  val <- withCallingHandlers(expr, message = function(m) { msgs <<- c(msgs, trimws(conditionMessage(m))); invokeRestart("muffleMessage") },
                             warning = function(w) { msgs <<- c(msgs, trimws(conditionMessage(w))); invokeRestart("muffleWarning") })
  list(val = val, msgs = msgs)
}

# ---------------------------------------------------------------- preparation
tools_prepare_r3 <- function(tool, ctx, S, cs, iss) {
  rd <- ctx$rd; sheet <- TOOL_SHEETS[[tool]]
  if (tool == "Push normal") return(tools_prepare_push(rd, S, cs, iss, sheet))
  cols <- if (tool == "Contaminate")
    c("Lab ID", "True age (14C BP)", "True error (14C yr)", "Contamination (%)", "Contamination error (% points)", "F14C of contaminant", "F14C error of contaminant")
  else c("Lab ID", "Observed age (14C BP)", "Observed error (14C yr)", "Target age (14C BP)", "Target error (14C yr)", "Solve for", "F14C of contaminant", "F14C error of contaminant", "Contamination (%)", "Contamination error (% points)")
  rr <- tools_read_rows(rd, sheet, cols, cols, iss)
  if (is.null(rr)) return(NULL)
  g <- rr$g; keep <- rr$keep; xl <- rr$xl_row; hdr <- rr$hdr
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl[i], msg, fix)
  n <- length(keep)
  raw <- lapply(setNames(cols, cols), function(cn) g(cn)[keep])
  val <- lapply(raw, num)
  lab <- trimws(as.character(raw[["Lab ID"]])); seen <- character()
  for (i in seq_len(n)) {
    if (is_blank(lab[i])) E("Lab ID", i, "Lab ID is blank", "give every row a label (any text)")
    else { if (lab[i] %in% seen) E("Lab ID", i, paste0("duplicate Lab ID '", lab[i], "'"), "Lab IDs must be unique"); seen <- c(seen, lab[i]) }
  }
  opt <- r3_options(rd, tool, iss)
  ck <- function(cn, i, ...) r3_chk(raw[[cn]], val[[cn]], i, cn, E, ...)
  mc <- isTRUE(opt$mc)
  if (tool == "Contaminate") {
    for (i in seq_len(n)) {
      ck("True age (14C BP)", i, what = "a number", fix = "enter the true 14C age in 14C yr BP (it can be negative for a post-bomb sample)")
      ck("True error (14C yr)", i, min = 0, what = "a number of 0 or more", fix = "enter the 1 sd error in 14C years (0 if you want none)")
      p_ok <- ck("Contamination (%)", i, min = 0, max = 100, what = "a percentage between 0 and 100", fix = "enter the contamination as a PERCENT of the carbon, for example 5 for 5% (not 0.05)")
      if (isTRUE(p_ok) && val[["Contamination (%)"]][i] > 0 && val[["Contamination (%)"]][i] < 0.1) add_warning(iss, paste0("Sheet '", sheet, "' row ", xl[i], ": a contamination of ", val[["Contamination (%)"]][i], " % is very small; the column is a PERCENT of the carbon (5 means 5%), so if you typed a fraction such as 0.05 for 5%, multiply it by 100."))
      pe_ok <- ck("Contamination error (% points)", i, min = 0, what = "a number of 0 or more", fix = "enter the 1 sd uncertainty of the contamination in percentage points (0 if none)")
      ck("F14C of contaminant", i, min = 0, what = "a number of 0 or more", fix = "enter 1 for modern carbon, 0 for carbon with no 14C, or a value between")
      ck("F14C error of contaminant", i, min = 0, what = "a number of 0 or more", fix = "enter the 1 sd error of the contaminant's F14C (0 if none)")
      if (mc && isTRUE(p_ok) && isTRUE(pe_ok) && val[["Contamination error (% points)"]][i] > 0 && (val[["Contamination (%)"]][i] <= 0 || val[["Contamination (%)"]][i] >= 100))
        E("Contamination (%)", i, "with Monte Carlo and a contamination error above 0, the contamination must be above 0 and below 100%", "set the contamination error to 0, use Monte Carlo = No, or change the contamination")
    }
    R <- data.frame(xl_row = xl, lab = lab, age = val[["True age (14C BP)"]], err = val[["True error (14C yr)"]], pct = val[["Contamination (%)"]], pct_er = val[["Contamination error (% points)"]],
                    fc = val[["F14C of contaminant"]], fc_er = val[["F14C error of contaminant"]], stringsAsFactors = FALSE)
  } else {
    solve <- trimws(as.character(raw[["Solve for"]]))
    for (i in seq_len(n)) {
      ck("Observed age (14C BP)", i, what = "a number", fix = "enter the observed 14C age in 14C yr BP")
      ck("Observed error (14C yr)", i, min = 0, what = "a number of 0 or more", fix = "enter the 1 sd error in 14C years (0 if none)")
      ck("Target age (14C BP)", i, what = "a number", fix = "enter the age the sample should really have, in 14C yr BP")
      ck("Target error (14C yr)", i, min = 0, what = "a number of 0 or more", fix = "enter the 1 sd error in 14C years (0 if none)")
      if (is_blank(solve[i]) || !(solve[i] %in% R3_SOLVE)) { E("Solve for", i, paste0("'", if (is_blank(solve[i])) "" else solve[i], "' is not an allowed choice"), paste0("choose one of: ", paste(R3_SOLVE, collapse = ", "))); next }
      if (solve[i] == "contamination %") {
        ck("F14C of contaminant", i, min = 0, what = "a number of 0 or more", fix = "enter 1 for modern carbon, 0 for carbon with no 14C, or a value between")
        ck("F14C error of contaminant", i, min = 0, what = "a number of 0 or more", fix = "enter the 1 sd error of the contaminant's F14C (0 if none)")
        for (cn in c("Contamination (%)", "Contamination error (% points)")) if (!is_blank(raw[[cn]][i])) add_warning(iss, paste0(sheet, " row ", xl[i], " (", lab[i], "): '", cn, "' is given but this row solves for the contamination; it is ignored."))
      } else {
        p_ok <- ck("Contamination (%)", i, min = 0, max = 100, min_open = TRUE, what = "a percentage above 0 and up to 100", fix = "enter the contamination as a PERCENT, for example 10 for 10%")
        ck("Contamination error (% points)", i, min = 0, what = "a number of 0 or more", fix = "enter the 1 sd uncertainty of the contamination in percentage points (0 if none)")
        for (cn in c("F14C of contaminant", "F14C error of contaminant")) if (!is_blank(raw[[cn]][i])) add_warning(iss, paste0(sheet, " row ", xl[i], " (", lab[i], "): '", cn, "' is given but this row solves for the contaminant F14C; it is ignored."))
      }
    }
    if (!length(iss$errors)) {
      fo <- exp(-val[["Observed age (14C BP)"]] / R3_LAMBDA); ft <- exp(-val[["Target age (14C BP)"]] / R3_LAMBDA)
      for (i in seq_len(n)) {
        if (solve[i] == "contamination %" && isTRUE(all.equal(ft[i], val[["F14C of contaminant"]][i])))
          E("F14C of contaminant", i, "the contaminant's F14C equals the target's F14C, so the contamination cannot be solved (division by zero)", "check the contaminant F14C")
        if (isTRUE(all.equal(fo[i], ft[i])) && solve[i] == "contaminant F14C")
          E("Target age (14C BP)", i, "the observed and target ages are the same, so no contaminant is needed", "check the two ages")
      }
    }
    R <- data.frame(xl_row = xl, lab = lab, obs = val[["Observed age (14C BP)"]], obs_er = val[["Observed error (14C yr)"]], tgt = val[["Target age (14C BP)"]], tgt_er = val[["Target error (14C yr)"]],
                    solve = solve, fc = val[["F14C of contaminant"]], fc_er = val[["F14C error of contaminant"]], pct = val[["Contamination (%)"]], pct_er = val[["Contamination error (% points)"]], stringsAsFactors = FALSE)
  }
  if (length(iss$errors)) return(NULL)
  list(R = R, opt = opt, mc = mc, needs_curve = FALSE, needs_rice = mc)
}

tools_prepare_push <- function(rd, S, cs, iss, sheet) {
  D <- read_sheet(rd, sheet)
  if (is.null(D)) { iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "' could not be read.")); return(NULL) }
  req <- c("Lab ID", "Age type", "Age", "Error", "Shift mean (years)", "Shift SD (years)", "Direction")
  attr(D, "date_cells") <- rgui_date_cells(rd, sheet)
  Dt <- check_dates(D, S, iss, "mid", sget(S, "Post-bomb curve"), sheet = sheet, required = req, tool = TRUE)
  if (is.null(Dt) || length(iss$errors)) return(NULL)
  Dt <- convert_dates(Dt, S, iss)
  bad <- rintcal_missing_curves(unique(Dt$curve_used))
  if (length(bad)) iss$errors <- c(iss$errors, paste0("The installed rintcal does not contain the curve file(s) for: ", paste(bad, collapse = ", "), "."))
  if (any(Dt$age_used < 0) && cs$pbcode == 0) iss$errors <- c(iss$errors, "A date is younger than modern after conversion (negative 14C age) but the post-bomb curve is 'none': choose one in Settings.")
  Dt$pbcode <- cs$pbcode; Dt$normal <- cs$normal
  hdr <- names(D); E <- function(col, i, msg, fix) add_error(iss, sheet, hdr, col, Dt$xl_row[i], msg, fix)
  ex <- function(name) D[[name]][Dt$xl_row - 1]
  n <- nrow(Dt); rm <- ex("Shift mean (years)"); rs <- ex("Shift SD (years)"); mn <- num(rm); sd <- num(rs); dir <- trimws(as.character(ex("Direction")))
  for (i in seq_len(n)) {
    if (is_blank(rm[i]) || is.na(mn[i]) || mn[i] < 0) E("Shift mean (years)", i, paste0("'", if (is_blank(rm[i])) "" else rm[i], "' is not a number of 0 or more"), "enter the average shift in calendar years as a positive number; the Direction column says whether it makes the date older or younger")
    if (is_blank(rs[i]) || is.na(sd[i]) || sd[i] <= 0) E("Shift SD (years)", i, paste0("'", if (is_blank(rs[i])) "" else rs[i], "' is not a number above 0"), "enter the 1 sd of the shift in calendar years (above 0)")
    if (is_blank(dir[i]) || !(dir[i] %in% R3_DIRECTIONS)) E("Direction", i, paste0("'", if (is_blank(dir[i])) "" else dir[i], "' is not an allowed direction"), paste0("choose one of: ", paste(R3_DIRECTIONS, collapse = ", ")))
  }
  opt <- r3_options(rd, "Push normal", iss)
  if (length(iss$errors)) return(NULL)
  list(Dt = Dt, shift_mean = mn, shift_sd = sd, direction = dir, opt = opt, needs_curve = TRUE, needs_rice = TRUE)
}

# ---------------------------------------------------------------- figures
r3_axis_age <- function() {   # right-hand axis in 14C years for an F14C axis (F14C must be above 0 for an age to exist)
  u <- par("usr"); lo <- max(u[3], exp(-60000 / R3_LAMBDA)); hi <- u[4]
  if (!(hi > lo)) return(invisible())
  ages <- pretty(-R3_LAMBDA * log(c(hi, lo)), n = 5); ages <- ages[ages <= 50000]; f <- exp(-ages / R3_LAMBDA); ok <- f >= u[3] & f <= u[4]
  ages <- ages[ok]; f <- f[ok]; o <- order(f, decreasing = TRUE); ages <- ages[o]; f <- f[o]      # drop ticks that would crowd one another near F14C = 0
  keep <- rep(TRUE, length(f)); last <- Inf
  for (k in seq_along(f)) { if (last - f[k] < 0.05 * (hi - u[3])) keep[k] <- FALSE else last <- f[k] }
  if (any(keep)) axis(4, at = f[keep], labels = ages[keep], las = 1, cex.axis = 0.85)
}
draw_contam <- function(P, title, strip) {
  r2_frame(nrow(P), title, strip, function(k) {
    p <- P[k, ]; xr <- range(c(0, 100, p$x_obs), na.rm = TRUE)
    ys <- c(p$f_true, p$f_obs, p$f_contam, p$f_true - p$f_true_er, p$f_true + p$f_true_er, p$f_obs - p$f_obs_er, p$f_obs + p$f_obs_er, p$f_contam - p$f_contam_er, p$f_contam + p$f_contam_er)
    yr <- range(ys, na.rm = TRUE); pad <- 0.08 * diff(yr); if (!is.finite(pad) || pad == 0) pad <- 0.02; yr <- yr + c(-pad, pad)
    op <- par(mar = c(3.8, 4.5, 1.6, 4.5)); on.exit(par(op))
    plot(NA, xlim = xr, ylim = yr, xlab = "", ylab = "F14C", bty = "u", las = 1)
    fmtext("contamination (%)", side = 1, line = 2.5, cex = 0.8)
    segments(0, p$f_true, 100, p$f_contam, col = fcol("fill"), lty = 2)
    bars <- function(x, y, e, col) if (is.finite(e) && e > 0) suppressWarnings(arrows(x, y - e, x, y + e, length = 0.03, angle = 90, code = 3, col = col))
    bars(0, p$f_true, p$f_true_er, fcol("good")); bars(p$x_obs, p$f_obs, p$f_obs_er, fcol("main")); bars(100, p$f_contam, p$f_contam_er, fcol("bad"))
    points(0, p$f_true, pch = 20, col = fcol("good"), cex = 1.5); points(p$x_obs, p$f_obs, pch = 18, col = fcol("main"), cex = 1.7); points(100, p$f_contam, pch = 17, col = fcol("bad"), cex = 1.3)
    r3_axis_age()
    fmtext("14C age (14C BP)", side = 4, line = 3, cex = 0.7)
    fmtext(p$label, side = 3, line = 0.1, adj = 0, cex = 0.8, font = 2)
  }, function() flegend("top", horiz = TRUE, bty = "n", cex = 0.8, strip = TRUE, legend = c("true / target", "observed", "contaminant"), pch = c(20, 18, 17), col = c(fcol("good"), fcol("main"), fcol("bad"))))
}
draw_push <- function(Q, title, strip) {
  r2_frame(length(Q), title, strip, function(k) {
    q <- Q[[k]]
    xr <- range(c(q$before[, 1][q$before[, 2] > max(q$before[, 2]) * 0.001], q$after[, 1][q$after[, 2] > max(q$after[, 2]) * 0.001])); xr <- fig_xlim(xr + c(-1, 1) * 0.04 * diff(xr))
    pb <- q$before[, 2] / max(q$before[, 2]); pa <- q$after[, 2] / max(q$after[, 2])
    plot(NA, xlim = xr, ylim = c(0, 1.25), xlab = "", ylab = "", axes = FALSE, xaxs = fig_xs())
    fig_axes(xr, c(0, 1.25), y = "none")
    polygon(c(q$before[1, 1], q$before[, 1], q$before[nrow(q$before), 1]), c(0, pb, 0), col = r2_alpha(fcol("mid"), 0.35), border = fcol("edge"), lwd = 0.7)
    polygon(c(q$after[1, 1], q$after[, 1], q$after[nrow(q$after), 1]), c(0, pa, 0), col = r2_alpha(fcol("main"), 0.4), border = fcol("main"), lwd = 0.7)
    if (!is.null(q$rg)) segments(q$rg$lo, -0.03, q$rg$hi, -0.03, lwd = 4, col = fcol("good"), lend = 1, xpd = TRUE)
    fmtext(q$label, side = 3, line = 0.1, adj = 0, cex = 0.8, font = 2)
  }, function() flegend("top", horiz = TRUE, bty = "n", cex = 0.8, strip = TRUE, legend = c("calibrated date", "date after the push", "probability range(s) after the push"), fill = c(r2_alpha(fcol("mid"), 0.35), r2_alpha(fcol("main"), 0.4), NA), border = NA, lwd = c(NA, NA, 4), col = c(NA, NA, fcol("good"))))
}

# ---------------------------------------------------------------- guide text (draft)
GUIDE_TOOL_CONTAMINATE <- c(
  "DRAFT guide: how to read these results (Contaminate). This text is a placeholder and will be rewritten and reviewed before release.",
  "Contamination adds carbon of a different age to a sample. Starting from the TRUE 14C age of the sample, the tool works out the 14C age you would measure if a stated percentage of its carbon came from a contaminant of known F14C (1 = modern carbon, 0 = carbon with no 14C). The calculation is done on the F14C scale: observed F14C = (1 - f) x true F14C + f x contaminant F14C, with f the contamination as a fraction.",
  "Even a little modern carbon makes an old sample look much younger, and a little old carbon makes a young sample look older; the effect is largest for old samples. The column 'Apparent shift' is the observed age minus the true age.",
  "With Monte Carlo = Yes (rice::contaminate) the uncertainties of the true age, the contamination and the contaminant are combined by random draws; the result changes slightly from run to run unless a seed is given. With Monte Carlo = No the same formula is applied once, with the usual first-order error propagation (calculated by this tool, not by rice).",
  "The Run_info sheet records the method, the number of draws and the seed.")
GUIDE_TOOL_MUCK <- c(
  "DRAFT guide: how to read these results (Muck). This text is a placeholder and will be rewritten and reviewed before release.",
  "Muck works backwards from an observed 14C age and the age the sample is believed to have (the target). 'Solve for contamination %' finds how much contaminant of a stated F14C would be needed to turn the target age into the observed one: contamination fraction = (F14C observed - F14C target) / (F14C contaminant - F14C target). 'Solve for contaminant F14C' finds the F14C the contaminant would need if the contamination is a stated percentage.",
  "A result is only a possible explanation, not proof that the sample is contaminated. A negative result, or one above 100%, means the stated contaminant cannot explain the difference; the Notes column says so.",
  "With Monte Carlo = Yes (rice::muck) draws that are impossible (a contamination below 0% or above 100%, or a negative F14C) are discarded; the columns 'Draws kept' and 'Share kept' show how many remained. With Monte Carlo = No the formula is applied once with first-order error propagation (calculated by this tool, not by rice, because rice's no-Monte-Carlo mode does not work in rice 2.3.0).",
  "The 95% interval columns are the 2.5% and 97.5% points of the kept draws.")
GUIDE_TOOL_PUSH <- c(
  "DRAFT guide: how to read these results (Push normal). This text is a placeholder and will be rewritten and reviewed before release.",
  "Each date is calibrated, and then every calendar age is shifted older or younger by a number of years drawn from a normal distribution (Shift mean, Shift SD). This represents a known offset that is not a 14C error, for example the age of the wood when a tree died ('old wood') or the delay between growth and burial. 'older' adds the shift to the calendar age, 'younger' subtracts it.",
  "The result is the calibrated distribution of the pushed date. It comes from rice::push.normal, which uses random draws and a density smoother; give a seed in Model_options to make a run repeatable.",
  "The range(s) are the highest-probability ranges of the pushed distribution and the Share column gives the probability in each. The distributions are saved in the Distributions sheet.")

# ---------------------------------------------------------------- compute
tools_compute_r3 <- function(tool, prep, S, cs, iss, folder, core, title, log_fun, hooks) {
  switch(tool, "Contaminate" = tools_compute_contaminate(prep, cs, iss, folder, core, title, log_fun, hooks),
         "Muck" = tools_compute_muck(prep, cs, iss, folder, core, title, log_fun, hooks),
         "Push normal" = tools_compute_push(prep, cs, iss, folder, core, title, log_fun, hooks))
}
r3_ri_mc <- function(opt, mc, rice_fun) {
  if (mc) list(c("Method", "Calculation", paste0("rice::", rice_fun, " with Monte Carlo"), "uncertainties combined by random draws"),
               c("Method", "Monte Carlo iterations", opt$its, "Model_options"), c("Method", "Seed", opt$seed_text, "Model_options; row k uses seed + k - 1 so rows are independent but repeatable; none = a different draw every time"))
  else list(c("Method", "Calculation", "plain formula, calculated by this tool (not rice)", "first-order propagation of the 1 sd errors; rice 2.3.0's no-Monte-Carlo mode gives no error (contaminate) or no result (muck)"),
            c("Method", "Monte Carlo", "No", "Model_options"))
}
r3_pm <- function(x, e, d = 2) ifelse(is.na(x), "", paste0(round(x, d), " +- ", round(e, d)))

tools_compute_contaminate <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  R <- prep$R; n <- nrow(R); mc <- prep$mc; opt <- prep$opt
  log_fun(paste0("Contaminating ", n, " row(s) (", if (mc) paste0("rice Monte Carlo, ", fmt_num(opt$its), " draws") else "plain formula", ")...\n"))
  f <- hooks[["contaminate"]] %||% (if (mc) rice::contaminate else NULL)
  cols <- c("f_true", "f_true_er", "f_contam", "f_contam_er", "f_obs", "f_obs_er", "age_obs", "age_obs_er", "ndraw")
  out <- matrix(NA_real_, n, length(cols), dimnames = list(NULL, cols)); note <- rep("", n)
  for (i in seq_len(n)) {
    ft <- r3_f14c(R$age[i], R$err[i]); fr <- R$pct[i] / 100; sf <- R$pct_er[i] / 100
    out[i, c("f_true", "f_true_er", "f_contam", "f_contam_er")] <- c(ft, R$fc[i], R$fc_er[i])
    use_mc <- mc && R$pct[i] > 0
    pe_eff <- max(R$pct_er[i], 1e-4)
    if (mc && !use_mc) note[i] <- "0% contamination: nothing changes, so the plain formula was used for this row"
    if (use_mc && R$pct_er[i] < 1e-4) note[i] <- "contamination error 0 was passed to rice as 0.0001 percentage points: with exactly 0 rice draws a single value and reports no error"
    if (use_mc) {
      r <- tryCatch(r3_catch(f(R$age[i], R$err[i], R$pct[i], pe_eff, R$fc[i], R$fc_er[i], MC = TRUE, seed = r3_seed_for(opt$seed, i), its = opt$its, decimals = 6, roundby = 3, visualise = FALSE, talk = FALSE)),
                    error = function(e) { note[i] <<- paste0("rice::contaminate failed: ", conditionMessage(e)); NULL })
      if (!is.null(r)) {
        v <- r$val; o <- as.numeric(v$obs)
        out[i, c("f_obs", "f_obs_er", "age_obs", "age_obs_er", "ndraw")] <- c(unname(v$F14C["mean"]), unname(v$F14C["sd"]), o[1], o[2], nrow(v$samples))
        if (length(r$msgs)) note[i] <- paste(c(if (nzchar(note[i])) note[i], r$msgs), collapse = " | ")
      }
    } else {
      fo <- (1 - fr) * ft[1] + fr * R$fc[i]
      efo <- sqrt(((1 - fr) * ft[2])^2 + (fr * R$fc_er[i])^2 + ((R$fc[i] - ft[1]) * sf)^2)
      a <- r3_age(fo, efo)
      out[i, c("f_obs", "f_obs_er", "age_obs", "age_obs_er")] <- c(fo, efo, a)
    }
    if (is.na(out[i, "age_obs"])) { note[i] <- paste0(note[i], if (nzchar(note[i])) " | " else "", "no observed age (observed F14C is not above 0)"); add_warning(iss, paste0("Tool_Contaminate row ", R$xl_row[i], " (", R$lab[i], "): no observed age could be calculated.")) }
  }
  shift <- out[, "age_obs"] - R$age
  tab <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `True age (14C BP)` = R$age, `True error (14C yr)` = R$err, `Contamination (%)` = R$pct, `Contamination error (% points)` = R$pct_er,
                    `F14C of contaminant` = R$fc, `F14C error of contaminant` = R$fc_er, `True F14C` = signif(out[, "f_true"], 7), `True F14C error` = signif(out[, "f_true_er"], 4),
                    `Observed F14C` = signif(out[, "f_obs"], 7), `Observed F14C error` = signif(out[, "f_obs_er"], 4), `Observed 14C age (14C BP)` = round(out[, "age_obs"], 1),
                    `Observed age error (14C yr)` = round(out[, "age_obs_er"], 1), `Apparent shift (14C yr)` = round(shift, 1), Notes = note, check.names = FALSE, stringsAsFactors = FALSE)
  P <- data.frame(label = paste0(R$lab, "   ", fmt_num(R$pct), "% contamination with F14C ", fmt_num(R$fc), "   true ", fmt_num(R$age), " 14C BP -> observed ", ifelse(is.na(out[, "age_obs"]), "n/a", round(out[, "age_obs"])), " 14C BP"),
                  f_true = out[, "f_true"], f_true_er = out[, "f_true_er"], f_contam = out[, "f_contam"], f_contam_er = out[, "f_contam_er"], f_obs = out[, "f_obs"], f_obs_er = out[, "f_obs_er"], x_obs = R$pct, stringsAsFactors = FALSE)
  strip <- c("F14C = fraction of the modern 14C level. The dashed line joins the uncontaminated sample (left, 0%) to the pure contaminant (right, 100%); the observed value lies on it at the contamination percentage.",
             "Right-hand axis: the same F14C values as 14C ages (14C yr BP). Observed F14C = (1 - contamination) x true F14C + contamination x contaminant F14C. Bars are 1 sd.")
  figs <- tools_save_figs(folder, core, "contaminate", function() draw_contam(P, paste0(title, " - contamination"), strip), 10, max(5, 2.6 * n + 1.6), log_fun, iss)
  log_fun(paste0("Contaminate computed for ", n, " row(s).\n"))
  used <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `True F14C used` = signif(out[, "f_true"], 7), `Contamination as a fraction` = R$pct / 100, check.names = FALSE, stringsAsFactors = FALSE)
  ri <- c(list(c("Method", "Formula", "observed F14C = (1 - f) x true F14C + f x contaminant F14C; 14C age = -8033 ln(F14C)", "f = contamination (%) / 100")), r3_ri_mc(opt, mc, "contaminate"), list(c("Rows", "Rows", n)))
  list(primary_name = "Contaminated", primary = tab, used_name = "Rows_used", used = used, extra = NULL, dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_CONTAMINATE, csv = list(results = tab), figs = figs, run_info = ri)
}

tools_compute_muck <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  R <- prep$R; n <- nrow(R); mc <- prep$mc; opt <- prep$opt
  log_fun(paste0("Solving ", n, " row(s) (", if (mc) paste0("rice Monte Carlo, ", fmt_num(opt$its), " draws") else "plain formula", ")...\n"))
  f <- hooks[["muck"]] %||% (if (mc) rice::muck else NULL)
  cols <- c("fo", "fo_er", "ft", "ft_er", "perc", "perc_er", "perc_lo", "perc_hi", "fc", "fc_er", "fc_lo", "fc_hi", "nkept")
  out <- matrix(NA_real_, n, length(cols), dimnames = list(NULL, cols)); note <- rep("", n)
  for (i in seq_len(n)) {
    fo <- r3_f14c(R$obs[i], R$obs_er[i]); ft <- r3_f14c(R$tgt[i], R$tgt_er[i]); out[i, c("fo", "fo_er", "ft", "ft_er")] <- c(fo, ft)
    sol_pct <- R$solve[i] == "contamination %"
    if (mc) {
      r <- tryCatch(r3_catch(f(R$obs[i], R$obs_er[i], R$tgt[i], R$tgt_er[i], F.contam = if (sol_pct) R$fc[i] else 1, F.contam.er = if (sol_pct) R$fc_er[i] else 0.001,
                                perc.contam = if (sol_pct) NA else R$pct[i], perc.contam.er = if (sol_pct) 0.001 else R$pct_er[i],
                                MC = TRUE, seed = r3_seed_for(opt$seed, i), its = opt$its, roundby = 3, decimals = 6, visualise = FALSE, talk = FALSE)),
                    error = function(e) { note[i] <<- paste0("rice::muck failed: ", conditionMessage(e)); NULL })
      if (!is.null(r)) {
        sm <- r$val$samples; out[i, "nkept"] <- nrow(sm)
        if (sol_pct) { pc <- 100 * sm[, "frac"]; out[i, c("perc", "perc_er", "perc_lo", "perc_hi")] <- c(stats::median(pc), stats::sd(pc), stats::quantile(pc, c(0.025, 0.975), names = FALSE)); out[i, c("fc", "fc_er")] <- c(R$fc[i], R$fc_er[i]) }
        else { fc <- sm[, "F.contam.samples"]; out[i, c("fc", "fc_er", "fc_lo", "fc_hi")] <- c(stats::median(fc), stats::sd(fc), stats::quantile(fc, c(0.025, 0.975), names = FALSE)); out[i, c("perc", "perc_er")] <- c(R$pct[i], R$pct_er[i]) }
        if (length(r$msgs)) note[i] <- paste(unique(r$msgs), collapse = " | ")
        if (nrow(sm) == 0) note[i] <- paste0(note[i], if (nzchar(note[i])) " | " else "", "none of the draws was possible (0-100% contamination, F14C >= 0): there is no result for this row")
        else if (nrow(sm) < 0.9 * opt$its) note[i] <- paste0(note[i], if (nzchar(note[i])) " | " else "", "only ", round(100 * nrow(sm) / opt$its), "% of the draws were possible (0-100% contamination, F14C >= 0): the result is truncated, read it with care")
      }
    } else if (sol_pct) {
      a <- fo[1] - ft[1]; b <- R$fc[i] - ft[1]; fr <- a / b
      efr <- sqrt((fo[2] / b)^2 + (ft[2] * (a - b) / b^2)^2 + (R$fc_er[i] * a / b^2)^2)
      out[i, c("perc", "perc_er", "fc", "fc_er")] <- c(100 * fr, 100 * efr, R$fc[i], R$fc_er[i])
      if (fr < 0) note[i] <- "negative: this contaminant cannot move the target age to the observed age (it would have to lie on the other side of the target)"
      else if (fr > 1) note[i] <- "above 100%: please check the values (is it a post-bomb date?)"
    } else {
      fr <- R$pct[i] / 100; sf <- R$pct_er[i] / 100; a <- fo[1] - ft[1]
      fc <- ft[1] + a / fr
      efc <- sqrt((fo[2] / fr)^2 + (ft[2] * (1 - 1 / fr))^2 + (sf * a / fr^2)^2)
      out[i, c("fc", "fc_er", "perc", "perc_er")] <- c(fc, efc, R$pct[i], R$pct_er[i])
      if (fc < 0) note[i] <- "negative contaminant F14C: this percentage cannot explain the difference"
    }
    if (is.na(out[i, if (sol_pct) "perc" else "fc"])) add_warning(iss, paste0("Tool_Muck row ", R$xl_row[i], " (", R$lab[i], "): no result. ", note[i]))
  }
  sp <- R$solve == "contamination %"
  tab <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `Observed age (14C BP)` = R$obs, `Observed error (14C yr)` = R$obs_er, `Target age (14C BP)` = R$tgt, `Target error (14C yr)` = R$tgt_er,
                    `Solved for` = R$solve, `Observed F14C` = signif(out[, "fo"], 6), `Target F14C` = signif(out[, "ft"], 6),
                    `Contamination (%)` = signif(out[, "perc"], 5), `Contamination error (% points)` = signif(out[, "perc_er"], 4), `Contamination 95% interval (%)` = ifelse(sp & !is.na(out[, "perc_lo"]), paste0(round(out[, "perc_lo"], 2), " to ", round(out[, "perc_hi"], 2)), ""),
                    `F14C of contaminant` = signif(out[, "fc"], 6), `F14C error of contaminant` = signif(out[, "fc_er"], 4), `Contaminant F14C 95% interval` = ifelse(!sp & !is.na(out[, "fc_lo"]), paste0(round(out[, "fc_lo"], 4), " to ", round(out[, "fc_hi"], 4)), ""),
                    `Draws kept` = out[, "nkept"], `Share kept (%)` = if (mc) round(100 * out[, "nkept"] / opt$its, 1) else NA_real_, Notes = note, check.names = FALSE, stringsAsFactors = FALSE)
  P <- data.frame(label = paste0(R$lab, "   observed ", fmt_num(R$obs), " 14C BP, target ", fmt_num(R$tgt), " 14C BP   ", ifelse(sp, paste0("contamination needed: ", ifelse(is.na(out[, "perc"]), "n/a", paste0(round(out[, "perc"], 1), "%"))),
                                                                                                                            paste0("contaminant F14C needed: ", ifelse(is.na(out[, "fc"]), "n/a", round(out[, "fc"], 3))))),
                  f_true = out[, "ft"], f_true_er = out[, "ft_er"], f_contam = out[, "fc"], f_contam_er = out[, "fc_er"], f_obs = out[, "fo"], f_obs_er = out[, "fo_er"], x_obs = out[, "perc"], stringsAsFactors = FALSE)
  no_res <- R$lab[is.na(P$x_obs) | is.na(P$f_contam)]
  P <- P[!is.na(P$x_obs) & !is.na(P$f_contam), , drop = FALSE]
  strip <- c("F14C = fraction of the modern 14C level. The dashed line joins the target sample (left, 0% contamination) to the pure contaminant (right, 100%); the observed value lies on it at the contamination that explains it.",
             "Right-hand axis: the same F14C values as 14C ages (14C yr BP). contamination = (observed F14C - target F14C) / (contaminant F14C - target F14C). Bars are 1 sd.",
             if (length(no_res)) paste0("Not drawn because there is no result (see the Notes column of the results table): ", paste(no_res, collapse = ", "), ".") else NULL)
  figs <- if (nrow(P)) tools_save_figs(folder, core, "muck", function() draw_contam(P, paste0(title, " - contamination needed"), strip), 10, max(5, 2.6 * nrow(P) + 1.6), log_fun, iss) else character()
  log_fun(paste0("Muck solved for ", sum(!is.na(ifelse(sp, out[, "perc"], out[, "fc"]))), " of ", n, " row(s).\n"))
  used <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `Solve for` = R$solve, `Observed F14C used` = signif(out[, "fo"], 7), `Target F14C used` = signif(out[, "ft"], 7), check.names = FALSE, stringsAsFactors = FALSE)
  ri <- c(list(c("Method", "Formula", "contamination fraction f = (F obs - F target) / (F contam - F target); F contam = F target + (F obs - F target) / f", "F = exp(-age/8033)")), r3_ri_mc(opt, mc, "muck"),
          list(c("Method", "95% interval", "2.5% and 97.5% points of the kept Monte Carlo draws", "not available without Monte Carlo"), c("Rows", "Rows", n)))
  list(primary_name = "Muck", primary = tab, used_name = "Rows_used", used = used, extra = NULL, dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_MUCK, csv = list(results = tab), figs = figs, run_info = ri)
}

tools_compute_push <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  Dt <- prep$Dt; n <- nrow(Dt); opt <- prep$opt; prob <- cs$prob
  log_fun(paste0("Calibrating and pushing ", n, " date(s) with rice::push.normal (", fmt_num(opt$its), " draws per date)...\n"))
  cds <- r2_calibrate(Dt, cs, hooks, log_fun, iss)
  f <- hooks[["push_normal"]] %||% rice::push.normal
  Q <- list(); rows <- list(); dcols <- list()
  grDevices::pdf(NULL); dev_push <- grDevices::dev.cur()     # rice::push.normal always draws; it draws here, on a device nobody sees
  for (i in seq_len(n)) {
    if (is.null(cds[[i]])) { add_warning(iss, paste0("Row ", Dt$xl_row[i], " (", Dt$lab[i], "): skipped because the date could not be calibrated.")); next }
    cc <- r2_cc(Dt, i); older <- prep$direction[i] == "older"
    args <- list(Dt$age_used[i], Dt$err_used[i], prep$shift_mean[i], prep$shift_sd[i], add = older, subtract = !older, seed = r3_seed_for(opt$seed, i), n = opt$its, prob = prob,
                 postbomb = if (cs$pbcode > 0) cs$pbcode else FALSE, deltaR = Dt$dR_used[i], deltaSTD = Dt$dSD_used[i], normal = isTRUE(cs$normal), BCAD = FALSE)
    if (is.character(cc)) { args$cc <- 1; args$thiscurve <- (hooks[["ccurve"]] %||% rintcal::ccurve)(cc) } else args$cc <- cc
    res <- tryCatch({ invisible(utils::capture.output(r <- suppressMessages(suppressWarnings(do.call(f, args))))); r },
                    error = function(e) { add_warning(iss, paste0("Row ", Dt$xl_row[i], " (", Dt$lab[i], "): rice::push.normal failed: ", conditionMessage(e))); NULL })
    if (is.null(res)) next
    sh <- as.matrix(res$shifted)[, 1:2, drop = FALSE]; hp <- res$hpds
    rg <- if (is.data.frame(hp) && nrow(hp) && all(c("from", "to") %in% names(hp))) data.frame(lo = pmin(hp$from, hp$to), hi = pmax(hp$from, hp$to), perc = if ("perc" %in% names(hp)) hp$perc else NA_real_) else NULL
    if (!is.null(rg)) rg <- rg[order(rg$lo), , drop = FALSE]
    b <- cds[[i]]; pb <- b[, 2] / sum(b[, 2]); pa <- sh[, 2] / sum(sh[, 2])
    stat <- function(x, p) c(wm = sum(x * p), med = x[which(cumsum(p) >= 0.5)[1]], mode = x[which.max(p)])
    sb <- stat(b[, 1], pb); sa <- stat(sh[, 1], pa)
    rb <- r2_ranges(b, prob, hooks)
    lab <- paste0(Dt$lab[i], "   pushed ", prep$direction[i], " by a normal shift (mean ", fmt_num(prep$shift_mean[i]), " yr, sd ", fmt_num(prep$shift_sd[i]), " yr)   weighted mean ", round(sb[["wm"]]), " -> ", round(sa[["wm"]]), " cal BP")
    Q[[length(Q) + 1]] <- list(label = lab, before = b, after = sh, rg = rg)
    rows[[length(rows) + 1]] <- data.frame(`Sheet row` = Dt$xl_row[i], `Lab ID` = Dt$lab[i], `14C age used (14C BP)` = round(Dt$age_used[i], 2), `Error used (1 sd)` = round(Dt$err_used[i], 2), Curve = Dt$curve_used[i],
                                           `Shift mean (years)` = prep$shift_mean[i], `Shift SD (years)` = prep$shift_sd[i], Direction = prep$direction[i],
                                           `Calibrated range(s) before the push (cal BP)` = r2_range_text(rb), `Weighted mean before (cal BP)` = round(sb[["wm"]]),
                                           `Range(s) after the push (cal BP)` = if (is.null(rg)) "" else r2_range_text(rg), `Share of probability in each range (%)` = if (is.null(rg)) "" else paste(round(rg$perc, 1), collapse = "; "),
                                           `Weighted mean after (cal BP)` = round(sa[["wm"]]), `Median after (cal BP)` = round(sa[["med"]]), `Most probable year after (cal BP)` = round(sa[["mode"]]),
                                           `Weighted mean after as C.E./B.C.E.` = cal_bp_label(sa[["wm"]]), check.names = FALSE, stringsAsFactors = FALSE)
    dcols[[length(dcols) + 1]] <- list(name = paste0(Dt$lab[i], " before"), cd = b); dcols[[length(dcols) + 1]] <- list(name = paste0(Dt$lab[i], " after"), cd = sh)
  }
  try(grDevices::dev.off(dev_push), silent = TRUE)
  if (!length(Q)) { iss$errors <- c(iss$errors, "No date could be pushed."); stop("no date could be pushed") }
  primary <- do.call(rbind, rows)
  lo <- floor(min(vapply(dcols, function(z) min(z$cd[, 1]), numeric(1)))); hi <- ceiling(max(vapply(dcols, function(z) max(z$cd[, 1]), numeric(1)))); gg <- seq(lo, hi, by = 1)
  dist_out <- data.frame(`Age (cal BP)` = gg, check.names = FALSE)
  for (z in dcols) dist_out[[z$name]] <- signif(r2_mass(z$cd, gg), 6)
  dist_out[["C.E./B.C.E."]] <- cal_bp_label(gg)
  strip <- c("cal BP = calendar years before 1950 C.E.; larger cal BP is older. Gray: the calibrated date. Blue: the date after every calendar age is pushed by a random normal number of years.",
             "Pushed with rice::push.normal (random draws, then a density smoother); the green bar(s) are the highest-probability range(s) after the push. Each panel has its own age axis; heights are relative.")
  figs <- tools_save_figs(folder, core, "push_normal", function() draw_push(Q, paste0(title, " - dates pushed by a normal shift"), strip), 10, max(5, 2.5 * length(Q) + 1.8), log_fun, iss)
  log_fun(paste0("Pushed ", length(Q), " of ", n, " date(s).\n"))
  used <- r2_used_table(Dt, NULL)
  ri <- c(list(c("Method", "Calculation", "rice::push.normal", "calibrated ages (random draws) plus (older) or minus (younger) a normal shift in calendar years, then a density estimate; random, so slightly different each run unless a seed is given"),
               c("Method", "Draws per date", opt$its, "Model_options (draws)"), c("Method", "Seed", opt$seed_text, "Model_options; row k uses seed + k - 1; none = a different draw every time")), r2_ri_common(cs, Dt, n))
  list(primary_name = "Pushed", primary = primary, used_name = "Rows_used", used = used, extra = list(Distributions = dist_out), dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_PUSH, csv = list(results = primary), figs = figs, run_info = ri)
}
