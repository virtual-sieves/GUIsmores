# GUIsmores - date tools (round 4): Reservoir (find.shells + shells.mean), Sim date (sim.date), howmuchC14.   DRAFT v0
# Same pattern as rounds 1 to 3: one sheet per tool, a "Run tool ..." Yes/No row per tool, strict input checks with sheet / column / row
# messages, one results folder per tool.
#  - Reservoir:  the marine reservoir offset (delta R) around a site, from the calib.org marine database as shipped in rice (the data set
#                'shells', a snapshot of 30 Aug 2024 according to the rice help). The nearest shells are found here with rice's own distance
#                formula and the weighted mean and its error come from rice::shells.mean (found with 3_Validation/probe_round4.R and 4b):
#                rice 2.3.0's find.shells reads 'shells' from the global workspace and draws a map that can need extra packages, and
#                shells.mean breaks when its feeding argument is used, so those two things are done here and checked against rice by
#                3_Validation/validate_tools4.R.
#  - Sim date:   simulated radiocarbon dates for a known calendar age (rice::sim.date). rice has no seed argument, so set.seed is called here.
#  - howmuchC14: how many 14C atoms are left in a sample of a given age and weight, and what an AMS would count (rice::howmuchC14).

R4_TOOLS      <- c("Reservoir", "Sim date", "howmuchC14")
TOOL_RUN_KEYS <- c(TOOL_RUN_KEYS, "Reservoir" = "Run tool Reservoir", "Sim date" = "Run tool Sim date", "howmuchC14" = "Run tool howmuchC14")
TOOL_SHEETS   <- c(TOOL_SHEETS, "Reservoir" = "Tool_Reservoir", "Sim date" = "Tool_Sim_date", "howmuchC14" = "Tool_howmuchC14")
TOOL_TAGS     <- c(TOOL_TAGS, "Reservoir" = "reservoir", "Sim date" = "sim_date", "howmuchC14" = "howmuchc14")
# the feeding categories of rice 2.3.0's shells data set (counted on Chad's PC; a category that no longer exists gives a clear error at run time)
R4_FEEDING    <- c("algal grazer", "browser", "carnivore", "carnivore/scavenger", "commensalism", "deposit", "deposit/herbivore", "deposit/suspension",
                   "filter", "herbivore", "migratory", "omnivore", "predator", "scavenger", "suspension", "unknown")
R4_HM_SCALES  <- c("cal BP", "C.E.", "B.C.E.", "b2k", "14C BP", "F14C")
R4_SIM_MAXN   <- 1000
R4_AVOGADRO   <- 6.02214076e+23    # rice's default for howmuchC14
R4_C14_1950   <- 1.176e-12         # rice's default 14C/C ratio in 1950
R4_BEAM_NOTE  <- "rice assumes a graphite target at the current you enter; gas targets give a current 4-5 times lower"

# ---------------------------------------------------------------- small helpers
r4_hav <- function(long1, lat1, long2, lat2) {      # rice's own hav.dist (great-circle distance in km), copied from the installed source
  R <- 6371; p <- pi / 180
  diff.long <- (long2 - long1) * p; diff.lat <- (lat2 - lat1) * p
  a <- sin(diff.lat / 2)^2 + cos(lat1 * p) * cos(lat2 * p) * sin(diff.long / 2)^2
  R * 2 * asin(pmin(1, sqrt(a)))
}
r4_wmean <- function(y, e) {                         # rice's weighted_means, unrounded: weighted mean, weighted uncertainty, weighted spread
  w <- 1 / e^2; m <- sum(y * w) / sum(w); w_er <- sqrt(1 / sum(w)); n_eff <- sum(w)^2 / sum(w^2)
  w_var <- sum(w * (y - m)^2) / sum(w) * (n_eff / (n_eff - 1))
  list(mean = m, w_er = w_er, sdev = sqrt(w_var), n_eff = n_eff)
}
r4_shells <- function(hooks) {
  if (!is.null(hooks[["shells_data"]])) return(hooks[["shells_data"]])
  e <- new.env(); utils::data("shells", package = "rice", envir = e)
  if (!exists("shells", envir = e, inherits = FALSE)) stop("the 'shells' data set was not found in the installed rice package")
  get("shells", envir = e)
}
r4_no_options <- function(rd, tool, iss) {
  opts <- read_model_options(rd, tool, iss)
  for (nm in names(opts)) add_error(iss, "Model_options", c("Model", "Parameter", "Value"), "Parameter", opts[[nm]]$row, paste0("'", nm, "' is not an option of the ", tool, " tool"), paste0("the ", tool, " tool has no options: delete this row"))
  invisible(NULL)
}
r4_lab_ids <- function(lab, E, what = "Lab ID") {
  seen <- character()
  for (i in seq_along(lab)) {
    if (is_blank(lab[i])) E(what, i, paste0(what, " is blank"), "give every row a label (any text)")
    else { if (lab[i] %in% seen) E(what, i, paste0("duplicate ", what, " '", lab[i], "'"), paste0(what, "s must be unique")); seen <- c(seen, lab[i]) }
  }
}

# ---------------------------------------------------------------- options of the Sim date tool (seed required; the rest are rice's defaults, listed in Run_info)
r4_sim_options <- function(rd, iss) {
  opts <- read_model_options(rd, "Sim date", iss); oh <- c("Model", "Parameter", "Value")
  allowed <- c("seed", "scatter", "error_multiplier", "curve_error")
  for (nm in names(opts)) if (!(nm %in% allowed))
    add_error(iss, "Model_options", oh, "Parameter", opts[[nm]]$row, paste0("'", nm, "' is not an option of the Sim date tool"), paste0("the options are: ", paste(allowed, collapse = ", ")))
  res <- list(seed = NA_real_, seed_text = "", scatter = 1, em = 1, cce = TRUE, src = c(scatter = "package default (rice::sim.date)", error_multiplier = "package default (rice::sim.date)", curve_error = "package default (rice::sim.date)"))
  if (is.null(opts[["seed"]])) iss$errors <- c(iss$errors, "Sheet 'Model_options': there is no row with Model = Sim date and Parameter = seed -> add it (a whole number such as 123, or the word none for different random dates every time). Nothing is assumed for this tool.")
  else { p <- r3_parse_seed(opts[["seed"]]$value)
    if (!p$ok) add_error(iss, "Model_options", oh, "Value", opts[["seed"]]$row, paste0("seed '", opts[["seed"]]$value, "' is not a whole number or none"), "use a whole number such as 123, or none")
    else { res$seed <- p$seed; res$seed_text <- if (is.na(p$seed)) "none" else as.character(p$seed) } }
  for (nm in c("scatter", "error_multiplier")) if (!is.null(opts[[nm]])) {
    v <- num(opts[[nm]]$value)
    if (is.na(v) || v < 0) add_error(iss, "Model_options", oh, "Value", opts[[nm]]$row, paste0(nm, " '", opts[[nm]]$value, "' is not a number of 0 or more"), if (nm == "scatter") "1 = draw the dates with their full uncertainty (the default); 0 = no scatter (the expected age)" else "1 = the laboratory error as given (the default)")
    else { if (nm == "scatter") res$scatter <- v else res$em <- v; res$src[[nm]] <- "workbook" }
  }
  if (!is.null(opts[["curve_error"]])) {
    v <- opts[["curve_error"]]$value
    if (!(v %in% c("Yes", "No"))) add_error(iss, "Model_options", oh, "Value", opts[["curve_error"]]$row, paste0("curve_error '", v, "' is not Yes or No"), "Yes = the calibration curve's own uncertainty is included (the default); No = the curve is treated as exact")
    else { res$cce <- identical(v, "Yes"); res$src[["curve_error"]] <- "workbook" }
  }
  res
}

# ---------------------------------------------------------------- preparation
tools_prepare_r4 <- function(tool, ctx, S, cs, iss) {
  rd <- ctx$rd; sheet <- TOOL_SHEETS[[tool]]
  cols <- switch(tool,
    "Reservoir"  = c("Site ID", "Longitude (degrees east)", "Latitude (degrees north)", "Nearest shells", "Feeding"),
    "Sim date"   = c("Lab ID", "True calendar age", "Age scale", "Number of dates", "Lab error (per mil of F14C)", "Calibration curve", "Reservoir offset (yr)", "Reservoir offset SD (yr)"),
    "howmuchC14" = c("Lab ID", "Age", "Age type", "Calibration curve", "Carbon weight (mg)", "AMS 12C current (microamps)"))
  req <- switch(tool, "Reservoir" = cols[1:4], "Sim date" = cols[1:5], "howmuchC14" = cols[c(1:3, 5:6)])
  rr <- tools_read_rows(rd, sheet, req, cols, iss)
  if (is.null(rr)) return(NULL)
  g <- rr$g; keep <- rr$keep; xl <- rr$xl_row; hdr <- rr$hdr
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl[i], msg, fix)
  n <- length(keep)
  raw <- lapply(setNames(cols, cols), function(cn) g(cn)[keep]); val <- lapply(raw, num)
  lab <- trimws(as.character(raw[[1]])); r4_lab_ids(lab, E, cols[1])
  ck <- function(cn, i, ...) r3_chk(raw[[cn]], val[[cn]], i, cn, E, ...)
  if (tool == "Reservoir") {
    r4_no_options(rd, tool, iss)
    fd <- trimws(as.character(raw[["Feeding"]]))
    for (i in seq_len(n)) {
      ck("Longitude (degrees east)", i, min = -180, max = 180, what = "a longitude between -180 and 180", fix = "enter decimal degrees, east positive and west negative (for example -77.9 for Wilmington, NC)")
      ck("Latitude (degrees north)", i, min = -90, max = 90, what = "a latitude between -90 and 90", fix = "enter decimal degrees, north positive and south negative (for example 34.2)")
      if (isTRUE(ck("Nearest shells", i, min = 2, what = "a whole number of 2 or more", fix = "enter how many of the nearest shells to use, for example 25")) && val[["Nearest shells"]][i] != round(val[["Nearest shells"]][i]))
        E("Nearest shells", i, paste0(raw[["Nearest shells"]][i], " is not a whole number"), "enter a whole number such as 25")
      if (!is_blank(fd[i]) && !(fd[i] %in% R4_FEEDING)) E("Feeding", i, paste0("'", fd[i], "' is not a feeding category in the database"), paste0("leave blank for all shells, or choose one of: ", paste(R4_FEEDING, collapse = ", ")))
    }
    if (length(iss$errors)) return(NULL)
    R <- data.frame(xl_row = xl, site = lab, lon = val[["Longitude (degrees east)"]], lat = val[["Latitude (degrees north)"]], nearest = val[["Nearest shells"]], feeding = ifelse(is_blank(fd), "", fd), stringsAsFactors = FALSE)
    return(list(R = R, needs_curve = FALSE, needs_rice = TRUE))
  }
  if (tool == "Sim date") {
    sc <- trimws(as.character(raw[["Age scale"]])); cv <- trimws(as.character(raw[["Calibration curve"]]))
    cal <- rep(NA_real_, n)
    for (i in seq_len(n)) {
      ck("Number of dates", i, min = 1, max = R4_SIM_MAXN, what = paste0("a whole number from 1 to ", R4_SIM_MAXN), fix = "enter how many dates to simulate at this age")
      if (!is.na(val[["Number of dates"]][i]) && val[["Number of dates"]][i] != round(val[["Number of dates"]][i])) E("Number of dates", i, paste0(raw[["Number of dates"]][i], " is not a whole number"), "enter a whole number")
      ck("Lab error (per mil of F14C)", i, min = 0, min_open = TRUE, what = "a number above 0", fix = "enter the laboratory's 1 sd error on the F14C scale in per mil (2 means 0.002, a typical AMS value)")
      ok_age <- isTRUE(ck("True calendar age", i, what = "a number", fix = "enter the true calendar age on the scale named in Age scale"))
      if (is_blank(sc[i]) || !(sc[i] %in% R2_YEARSCALES)) { E("Age scale", i, paste0("'", if (is_blank(sc[i])) "" else sc[i], "' is not an allowed scale"), paste0("choose one of: ", paste(R2_YEARSCALES, collapse = ", "))); next }
      if (ok_age) {
        if (sc[i] %in% c("C.E.", "B.C.E.") && val[["True calendar age"]][i] < 1) { E("True calendar age", i, paste0(sc[i], " years start at 1 (there is no year 0)"), "enter a whole number of 1 or more"); next }
        cal[i] <- to_cal_bp(sc[i], val[["True calendar age"]][i])
      }
      if (!is_blank(cv[i]) && !(cv[i] %in% RGUI_CURVES)) E("Calibration curve", i, paste0("'", cv[i], "' is not in the curve list"), "choose from the drop-down or leave blank for the default")
      if (!is_blank(raw[["Reservoir offset (yr)"]][i]) && is.na(val[["Reservoir offset (yr)"]][i])) E("Reservoir offset (yr)", i, "not a number", "enter years or leave blank")
      if (!is_blank(raw[["Reservoir offset SD (yr)"]][i]) && (is.na(val[["Reservoir offset SD (yr)"]][i]) || val[["Reservoir offset SD (yr)"]][i] < 0)) E("Reservoir offset SD (yr)", i, "not a number >= 0", "enter years or leave blank")
      if (!is.na(cal[i]) && cal[i] < 0 && cs$pbcode == 0) E("True calendar age", i, "this calendar age is after 1950 C.E. (a post-bomb age) but the Post-bomb curve in Settings is 'none'", "choose a post-bomb curve in Settings")
    }
    opt <- r4_sim_options(rd, iss)
    curve_used <- ifelse(is_blank(cv), cs$default_curve, cv)
    bad <- rintcal_missing_curves(unique(curve_used)); if (length(bad)) iss$errors <- c(iss$errors, paste0("The installed rintcal does not contain the curve file(s) for: ", paste(bad, collapse = ", "), "."))
    if (length(iss$errors)) return(NULL)
    R <- data.frame(xl_row = xl, lab = lab, true_in = val[["True calendar age"]], scale = sc, cal = cal, n = val[["Number of dates"]], laber = val[["Lab error (per mil of F14C)"]],
                    curve = curve_used, curve_src = ifelse(is_blank(cv), "Settings", "row"), dR = ifelse(is.na(val[["Reservoir offset (yr)"]]), cs$dR, val[["Reservoir offset (yr)"]]),
                    dSD = ifelse(is.na(val[["Reservoir offset SD (yr)"]]), cs$dSD, val[["Reservoir offset SD (yr)"]]), stringsAsFactors = FALSE)
    return(list(R = R, opt = opt, needs_curve = TRUE, needs_rice = TRUE))
  }
  # howmuchC14
  r4_no_options(rd, tool, iss)
  sc <- trimws(as.character(raw[["Age type"]])); cv <- trimws(as.character(raw[["Calibration curve"]])); cal <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    ok_age <- isTRUE(ck("Age", i, what = "a number", fix = "enter the age on the scale named in Age type"))
    ck("Carbon weight (mg)", i, min = 0, min_open = TRUE, what = "a number above 0", fix = "enter the weight of CARBON in the target in mg (a typical radiocarbon target holds about 1 mg of carbon)")
    ck("AMS 12C current (microamps)", i, min = 0, min_open = TRUE, what = "a number above 0", fix = "enter the 12C beam current in microamperes (rice assumes 25 for a graphite target; gas targets give 4 to 5 times less)")
    if (is_blank(sc[i]) || !(sc[i] %in% R4_HM_SCALES)) { E("Age type", i, paste0("'", if (is_blank(sc[i])) "" else sc[i], "' is not an allowed age type"), paste0("choose one of: ", paste(R4_HM_SCALES, collapse = ", "))); next }
    if (ok_age) {
      a <- val[["Age"]][i]
      if (sc[i] %in% c("C.E.", "B.C.E.") && a < 1) { E("Age", i, paste0(sc[i], " years start at 1 (there is no year 0)"), "enter a whole number of 1 or more"); next }
      if (sc[i] == "F14C" && a <= 0) E("Age", i, "F14C must be above 0", "check the value (1 = modern carbon)")
      if (sc[i] %in% R2_YEARSCALES) { cal[i] <- to_cal_bp(sc[i], a); if (cal[i] < 0 && cs$pbcode == 0) E("Age", i, "this calendar age is after 1950 C.E. (a post-bomb age) but the Post-bomb curve in Settings is 'none'", "choose a post-bomb curve in Settings") }
    }
    if (!is_blank(cv[i])) {
      if (!(sc[i] %in% R2_YEARSCALES)) E("Calibration curve", i, paste0("a curve is given but the age type is ", sc[i]), "leave the curve blank unless the age is a calendar age (cal BP, C.E., B.C.E. or b2k)")
      else if (!(cv[i] %in% RGUI_CURVES)) E("Calibration curve", i, paste0("'", cv[i], "' is not in the curve list"), "choose from the drop-down or leave blank for the default")
    }
  }
  curve_used <- ifelse(sc %in% R2_YEARSCALES, ifelse(is_blank(cv), cs$default_curve, cv), "")
  bad <- rintcal_missing_curves(unique(curve_used[nzchar(curve_used)])); if (length(bad)) iss$errors <- c(iss$errors, paste0("The installed rintcal does not contain the curve file(s) for: ", paste(bad, collapse = ", "), "."))
  if (length(iss$errors)) return(NULL)
  R <- data.frame(xl_row = xl, lab = lab, age_in = val[["Age"]], scale = sc, cal = cal, curve = curve_used, wght = val[["Carbon weight (mg)"]], current = val[["AMS 12C current (microamps)"]], stringsAsFactors = FALSE)
  list(R = R, needs_curve = any(nzchar(curve_used)), needs_rice = TRUE)
}

# ---------------------------------------------------------------- figures
draw_reservoir <- function(P, title, strip) {
  n <- length(P); has_maps <- requireNamespace("maps", quietly = TRUE)
  layout(rbind(matrix(seq_len(2 * n), ncol = 2, byrow = TRUE), rep(2 * n + 1, 2)), widths = c(1, 1.2), heights = c(rep(1, n), 0.5)); fig_cex()
  op <- par(oma = c(0, 0, 3, 0)); on.exit({ par(op); layout(1) })
  allfeed <- sort(unique(unlist(lapply(P, function(p) p$sel$feeding)))); fdcol <- setNames(vapply(seq_along(allfeed), function(i) fpal(i), character(1)), allfeed)
  ramp <- fig_ramp(100)
  for (p in P) {
    s <- p$sel
    lonr <- range(c(s$lon, p$lon)); latr <- range(c(s$lat, p$lat)); if (diff(lonr) > 180) lonr <- c(-180, 180)
    pl <- 0.12 * diff(lonr) + 1; pa <- 0.12 * diff(latr) + 1; xl <- pmax(-180, pmin(180, lonr + c(-pl, pl))); yl <- pmax(-90, pmin(90, latr + c(-pa, pa)))
    par(mar = c(2.4, 3.2, 1.8, 0.6))
    plot(NA, xlim = xl, ylim = yl, xlab = "", ylab = "", axes = FALSE, asp = 1 / cos(mean(yl) * pi / 180))
    rect(par("usr")[1], par("usr")[3], par("usr")[2], par("usr")[4], col = fcol("tint"), border = NA)
    if (has_maps) try(suppressMessages(maps::map("world", fill = TRUE, col = fcol("good", 0.35), border = fcol("mid"), add = TRUE)), silent = TRUE)
    axis(1, cex.axis = 0.8); axis(2, las = 1, cex.axis = 0.8); box()
    rg <- range(s$dR); bins <- if (diff(rg) > 0) pmax(1, pmin(100, ceiling(100 * (s$dR - rg[1]) / diff(rg)))) else rep(50, nrow(s))
    points(s$lon, s$lat, pch = 21, bg = ramp[bins], col = fcol("edge"), cex = 1.1)
    points(p$lon, p$lat, pch = 8, col = fcol("fg"), cex = 1.6, lwd = 2)
    fmtext(paste0(p$site, "   (", fmt_num(p$lon), ", ", fmt_num(p$lat), ")"), side = 3, line = 0.1, adj = 0, cex = 0.8, font = 2)
    par(mar = c(3.4, 5.6, 1.8, 0.8))
    xr <- range(c(s$dR - s$dSTD, s$dR + s$dSTD, p$wm - p$err, p$wm + p$err), na.rm = TRUE); xr <- xr + c(-1, 1) * 0.04 * diff(xr)
    plot(NA, xlim = xr, ylim = c(max(s$distances) * 1.05, 0), xlab = "", ylab = "distance from the site (km)", las = 1, bty = "l")
    fmtext("delta R (14C yr)", side = 1, line = 2.2, cex = 0.8)
    u <- par("usr"); rect(p$wm - p$err, u[3], p$wm + p$err, u[4], col = fcol("fg", 0.1), border = NA)
    abline(v = p$wm, lty = 2, col = fcol("fg")); segments(s$dR - s$dSTD, s$distances, s$dR + s$dSTD, s$distances, col = fdcol[s$feeding])
    points(s$dR, s$distances, pch = 20, col = fdcol[s$feeding])
    fmtext(p$result, side = 3, line = 0.1, adj = 0, cex = 0.8, font = 2)
    flegend("bottomright", strip = TRUE, legend = names(fdcol)[names(fdcol) %in% s$feeding], col = fdcol[names(fdcol) %in% s$feeding], pch = 20, bty = "n", cex = 0.65)
  }
  par(mar = c(0, 0, 0, 0)); plot.new()
  for (j in seq_along(strip)) text(0.01, 0.78 - 0.26 * (j - 1), strip[j], adj = 0, cex = fig_fit(strip[j], 0.62, par("pin")[1] * 0.98), xpd = TRUE)
  fmtext(title, outer = TRUE, side = 3, line = 1, font = 2, cex = 1.2)
}
draw_simdate <- function(P, title, strip) {
  r2_frame(length(P), title, strip, function(k) {
    p <- P[[k]]; d <- p$sim; m <- nrow(d)
    xr <- range(c(d$age - d$er, d$age + d$er, p$expected), na.rm = TRUE); xr <- xr + c(-1, 1) * 0.04 * max(diff(xr), 1)
    plot(NA, xlim = xr, ylim = c(m + 0.5, 0.5), xlab = "", ylab = "date number", axes = FALSE)
    fig_axes(xr, c(m + 0.5, 0.5), depth_y = FALSE, use_age = FALSE)   # 14C BP: the cal BP age-axis rows do not apply
    cx <- if (m > 40) 0.5 else 1
    suppressWarnings(arrows(d$age - d$er, seq_len(m), d$age + d$er, seq_len(m), length = 0.02, angle = 90, code = 3, col = fcol("fill"), lwd = 0.8))
    points(d$age, seq_len(m), pch = 20, col = fcol("main"), cex = cx)
    if (is.finite(p$expected)) abline(v = p$expected, lty = 2, col = fcol("good"), lwd = 1.5)
    fmtext(p$label, side = 3, line = 0.1, adj = 0, cex = 0.8, font = 2)
  }, function() flegend("top", horiz = TRUE, bty = "n", cex = 0.8, strip = TRUE, legend = c("simulated date (14C BP, bars are 1 sd)", "expected 14C age (no scatter)"), pch = c(20, NA), lty = c(NA, 2), col = c(fcol("main"), fcol("good"))))
}
draw_howmuch <- function(P, title, strip) {
  r2_frame(1, title, strip, function(k) {
    m <- nrow(P); ok <- is.finite(P$atoms) & P$atoms > 0
    lx <- log10(P$atoms[ok]); xr <- range(c(lx, 4)); xr <- xr + c(-0.3, 0.3)
    op <- par(mar = c(3.4, 14, 1.6, 1)); on.exit(par(op))
    plot(NA, xlim = xr, ylim = c(m + 0.5, 0.5), xlab = "", ylab = "", yaxt = "n", xaxt = "n", bty = "l")
    xt <- seq(floor(xr[1]), ceiling(xr[2])); axis(1, at = xt, labels = parse(text = paste0("10^", xt)))
    fmtext("14C atoms left in the sample (log scale)", side = 1, line = 2.2, cex = 0.8)
    axis(2, at = seq_len(m), labels = P$label, las = 1, tick = FALSE, cex.axis = 0.75)
    abline(v = 4, lty = 3, col = fcol("mid")); fmtext("10,000 atoms = 1% counting precision", side = 3, at = 4, line = 0.1, cex = 0.6, col = fcol("edge"), adj = 0)
    segments(rep(xr[1], sum(ok)), which(ok), lx, which(ok), col = fcol("light"))
    points(lx, which(ok), pch = 20, col = fcol("main"), cex = 1.6)
    text(lx, which(ok), P$count_label[ok], pos = 4, cex = 0.65, xpd = TRUE)
  })
}

# ---------------------------------------------------------------- compute
tools_compute_r4 <- function(tool, prep, S, cs, iss, folder, core, title, log_fun, hooks) {
  switch(tool, "Reservoir" = tools_compute_reservoir(prep, cs, iss, folder, core, title, log_fun, hooks),
         "Sim date" = tools_compute_simdate(prep, cs, iss, folder, core, title, log_fun, hooks),
         "howmuchC14" = tools_compute_howmuch(prep, cs, iss, folder, core, title, log_fun, hooks))
}

tools_compute_reservoir <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  R <- prep$R; n <- nrow(R)
  all_shells <- r4_shells(hooks); need <- c("lon", "lat", "dR", "dSTD", "feeding")
  if (length(setdiff(need, names(all_shells)))) stop(paste0("the shells data set has no column(s): ", paste(setdiff(need, names(all_shells)), collapse = ", ")))
  noerr <- is.na(all_shells$dSTD) | all_shells$dSTD <= 0
  base <- all_shells[!noerr, , drop = FALSE]
  log_fun(paste0("Reservoir lookup for ", n, " site(s) in rice's shells data set (", nrow(all_shells), " shells; ", sum(noerr), " without an error are left out).\n"))
  mf <- hooks[["shells_mean"]] %||% rice::shells.mean
  P <- list(); tab <- list(); used <- list(); shl <- list()
  for (i in seq_len(n)) {
    dat <- base; if (nzchar(R$feeding[i])) dat <- dat[dat$feeding == R$feeding[i], , drop = FALSE]
    if (nrow(dat) < R$nearest[i]) {
      add_warning(iss, paste0("Tool_Reservoir row ", R$xl_row[i], " (", R$site[i], "): only ", nrow(dat), " shell(s) ", if (nzchar(R$feeding[i])) paste0("of feeding type '", R$feeding[i], "' ") else "", "have a usable error, fewer than the ", R$nearest[i], " asked for. No result for this site."))
      next
    }
    ds <- r4_hav(R$lon[i], R$lat[i], dat$lon, dat$lat); o <- order(ds)[seq_len(R$nearest[i])]
    sel <- cbind(dat[o, , drop = FALSE], distances = ds[o]); rownames(sel) <- NULL
    wm <- tryCatch(r3_catch(mf(sel, draw = FALSE, talk = FALSE)), error = function(e) { add_warning(iss, paste0("Tool_Reservoir row ", R$xl_row[i], " (", R$site[i], "): rice::shells.mean failed: ", conditionMessage(e))); NULL })
    if (is.null(wm)) next
    rv <- as.numeric(wm$val); mine <- r4_wmean(sel$dR, sel$dSTD); note <- character()
    if (!all(is.finite(rv)) || length(rv) != 2) { add_warning(iss, paste0("Tool_Reservoir row ", R$xl_row[i], " (", R$site[i], "): rice could not calculate a weighted mean (the shells' weights may be dominated by one shell).")); next }
    if (abs(rv[1] - mine$mean) > 0.06 || abs(rv[2] - max(mine$w_er, mine$sdev)) > 0.06) note <- c(note, paste0("rice::shells.mean gave ", rv[1], " +- ", rv[2], " but the tool's own check of the same formula gives ", round(mine$mean, 2), " +- ", round(max(mine$w_er, mine$sdev), 2)))
    far <- max(sel$distances)
    if (far > 1000) { note <- c(note, paste0("the farthest shell is ", round(far), " km away: delta R changes from place to place, so a smaller number of shells may represent the site better (rule of thumb, not a rice limit)")); add_warning(iss, paste0("Tool_Reservoir row ", R$xl_row[i], " (", R$site[i], "): the farthest of the ", R$nearest[i], " shells is ", round(far), " km from the site; consider fewer shells.")) }
    if (nrow(sel) < 5) note <- c(note, "fewer than 5 shells: the weighted spread is not reliable")
    larger <- if (mine$sdev >= mine$w_er) "weighted spread" else "weighted uncertainty"
    tab[[length(tab) + 1]] <- data.frame(`Sheet row` = R$xl_row[i], `Site ID` = R$site[i], `Longitude (degrees east)` = R$lon[i], `Latitude (degrees north)` = R$lat[i],
        `Feeding filter` = if (nzchar(R$feeding[i])) R$feeding[i] else "all", `Shells used` = nrow(sel), `Nearest shell (km)` = round(min(sel$distances)), `Farthest shell (km)` = round(far),
        `Weighted mean delta R (yr)` = rv[1], `Delta R error (yr)` = rv[2], `Error is the larger of` = larger, `Weighted uncertainty (yr)` = round(mine$w_er, 1), `Weighted spread (yr)` = round(mine$sdev, 1),
        `Reservoir offset to enter (yr)` = round(rv[1]), `Reservoir offset SD to enter (yr)` = round(rv[2]),
        `Plain mean delta R (yr)` = round(mean(sel$dR), 1), `Median delta R (yr)` = stats::median(sel$dR), `Lowest delta R (yr)` = min(sel$dR), `Highest delta R (yr)` = max(sel$dR),
        Notes = paste(note, collapse = " | "), check.names = FALSE, stringsAsFactors = FALSE)
    used[[length(used) + 1]] <- data.frame(`Sheet row` = R$xl_row[i], `Site ID` = R$site[i], `Shells in the data set` = nrow(all_shells), `Left out: no error` = sum(noerr), `Left out: other feeding type` = nrow(base) - nrow(dat),
                                           `Shells searched` = nrow(dat), `Shells used` = nrow(sel), check.names = FALSE, stringsAsFactors = FALSE)
    cl <- function(nm) if (nm %in% names(sel)) sel[[nm]] else rep(NA, nrow(sel))
    shl[[length(shl) + 1]] <- data.frame(`Site ID` = R$site[i], Rank = seq_len(nrow(sel)), `Distance (km)` = round(sel$distances, 1), Longitude = sel$lon, Latitude = sel$lat, `Delta R (yr)` = sel$dR, `Delta R error (yr)` = sel$dSTD,
                                         `Reservoir age (yr)` = cl("res"), `Year collected` = cl("collected"), Feeding = sel$feeding, Taxon = cl("taxon"), `Lab code` = cl("lab"), `Database number` = cl("no"), Reference = cl("ref"), check.names = FALSE, stringsAsFactors = FALSE)
    P[[length(P) + 1]] <- list(site = R$site[i], result = paste0("delta R ", rv[1], " +- ", rv[2], " yr from ", nrow(sel), " ", if (nzchar(R$feeding[i])) paste0(R$feeding[i], " ") else "", "shells"),
                               sel = sel, lon = R$lon[i], lat = R$lat[i], wm = rv[1], err = rv[2])
  }
  if (!length(tab)) { iss$errors <- c(iss$errors, "No site could be calculated."); stop("no site could be calculated") }
  primary <- do.call(rbind, tab); used_df <- do.call(rbind, used); shells_used <- do.call(rbind, shl)
  strip <- c("Left: the shells used (color = delta R, yellow low to red high) and the site (black star). Right: each shell's delta R with its 1 sd error against its distance from the site; the dashed line and gray band are the weighted mean and its error.",
             "Weighted mean = inverse-variance mean of the shells' delta R; its error is the LARGER of the weighted uncertainty and the weighted spread (rice::shells.mean). Source: marine reservoir database at calib.org/marine (Reimer and Reimer 2001) as shipped in rice.")
  figs <- tools_save_figs(folder, core, "reservoir", function() draw_reservoir(P, paste0(title, " - marine reservoir offset (delta R)"), strip), 11, max(5, 3.4 * length(P) + 1.6), log_fun, iss)
  log_fun(paste0("Reservoir lookup done for ", length(tab), " of ", n, " site(s).\n"))
  ri <- list(c("Method", "Data", "rice data set 'shells' (marine reservoir database of calib.org/marine, snapshot of 30 Aug 2024 according to the rice help)", paste0(nrow(all_shells), " shells; ", sum(noerr), " have no error and are left out before the search")),
             c("Method", "Nearest shells", "great-circle distance (haversine, Earth radius 6371 km), the formula inside rice::find.shells", "the nearest N shells after the feeding filter and the removal of shells without an error; checked against rice::find.shells by VALIDATE_TOOLS4"),
             c("Method", "Weighted mean", "rice::shells.mean (draw = FALSE)", "inverse-variance weights; error = the larger of the weighted uncertainty and the weighted spread"),
             c("Method", "Which marine curve", "not checked", "delta R is relative to a marine calibration curve (Marine13 or Marine20, depending on the database version); check the entries at calib.org/marine before using a value with a curve"),
             c("Rows", "Sites", n))
  list(primary_name = "Reservoir", primary = primary, used_name = "Rows_used", used = used_df, extra = list(Shells_used = shells_used), dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_RESERVOIR, csv = list(results = primary, shells = shells_used), figs = figs, run_info = ri)
}

tools_compute_simdate <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  R <- prep$R; n <- nrow(R); opt <- prep$opt; f <- hooks[["sim_date"]] %||% rice::sim.date
  log_fun(paste0("Simulating dates for ", n, " batch(es)...\n"))
  cc_args <- function(curve) if (curve %in% names(RGUI_BACON_CC)) list(cc = unname(RGUI_BACON_CC[curve])) else list(cc = 1, thiscurve = (hooks[["ccurve"]] %||% rintcal::ccurve)(curve))
  rows <- list(); summ <- list(); P <- list()
  for (i in seq_len(n)) {
    common <- c(list(x = R$cal[i], F.er = R$laber[i] / 1000, error.multiplier = opt$em, postbomb = if (cs$pbcode > 0) cs$pbcode else FALSE, deltaR = R$dR[i], deltaSTD = R$dSD[i], BCAD = FALSE), cc_args(R$curve[i]))
    exp_r <- tryCatch(r3_catch(do.call(f, c(common, list(n = 1, scatter = 0, cc.error = FALSE, round = 1)))), error = function(e) NULL)
    if (!is.na(opt$seed)) set.seed(opt$seed + i - 1)
    r <- tryCatch(r3_catch(do.call(f, c(common, list(n = R$n[i], scatter = opt$scatter, cc.error = opt$cce, round = 0)))),
                  error = function(e) { add_warning(iss, paste0("Tool_Sim_date row ", R$xl_row[i], " (", R$lab[i], "): rice::sim.date failed: ", conditionMessage(e))); NULL })
    if (is.null(r)) next
    d <- as.data.frame(r$val)
    if (!all(c("age", "er") %in% names(d)) || any(!is.finite(d$age))) { add_warning(iss, paste0("Tool_Sim_date row ", R$xl_row[i], " (", R$lab[i], "): no date could be simulated (is the calendar age inside the calibration curve?).")); next }
    ex <- if (!is.null(exp_r)) as.numeric(exp_r$val$age)[1] else NA_real_
    m <- nrow(d)
    rows[[length(rows) + 1]] <- data.frame(`Lab ID` = sprintf(paste0("%s-%0", nchar(as.character(m)), "d"), R$lab[i], seq_len(m)), `Age type` = "14C BP", Age = d$age, Error = d$er, `d13C (per mil)` = NA_real_, `Age basis` = "",
                                            `Calibration curve` = R$curve[i], `Reservoir offset (yr)` = R$dR[i], `Reservoir offset SD (yr)` = R$dSD[i], Batch = R$lab[i],
                                            `True calendar age (cal BP)` = R$cal[i], `True age as entered` = paste(fmt_num(R$true_in[i]), R$scale[i]), check.names = FALSE, stringsAsFactors = FALSE)
    summ[[length(summ) + 1]] <- data.frame(`Sheet row` = R$xl_row[i], Batch = R$lab[i], `True calendar age (cal BP)` = R$cal[i], `True age as entered` = paste(fmt_num(R$true_in[i]), R$scale[i]), `Number of dates` = m, `Calibration curve` = R$curve[i],
                                           `Reservoir offset (yr)` = R$dR[i], `Reservoir offset SD (yr)` = R$dSD[i], `Lab error (per mil of F14C)` = R$laber[i], `Expected 14C age, no scatter (14C BP)` = ex,
                                           `Mean simulated age (14C BP)` = round(mean(d$age), 1), `Sd of simulated ages (14C yr)` = if (m > 1) round(stats::sd(d$age), 1) else NA_real_, `Mean error (14C yr)` = round(mean(d$er), 1),
                                           `Seed used` = if (is.na(opt$seed)) "none" else as.character(opt$seed + i - 1), Notes = paste(unique(r$msgs), collapse = " | "), check.names = FALSE, stringsAsFactors = FALSE)
    P[[length(P) + 1]] <- list(label = paste0(R$lab[i], "   ", m, " date(s) simulated at ", fmt_num(R$true_in[i]), " ", R$scale[i], " (", fmt_num(R$cal[i]), " cal BP)   ", R$curve[i], if (R$dR[i] != 0) paste0(", reservoir offset ", fmt_num(R$dR[i]), " yr") else ""),
                               sim = d, expected = ex)
  }
  if (!length(rows)) { iss$errors <- c(iss$errors, "No date could be simulated."); stop("no date could be simulated") }
  primary <- do.call(rbind, rows); summary_df <- do.call(rbind, summ)
  strip <- c("Each dot is one simulated radiocarbon date (14C BP) with its 1 sd error (bars); the dashed green line is the 14C age the calibration curve gives for the true calendar age (before any scatter), so the dots scatter around it.",
             "The first nine columns of the Simulated_dates sheet have the same layout as the first columns of Tool_Calibrate (Lab ID, Age type, Age, Error, d13C, Age basis, Calibration curve, reservoir offset and SD): copy them there to calibrate the simulated dates.")
  figs <- tools_save_figs(folder, core, "sim_date", function() draw_simdate(P, paste0(title, " - simulated radiocarbon dates"), strip), 10, max(5, 2.8 * length(P) + 1.8), log_fun, iss)
  log_fun(paste0("Simulated ", nrow(primary), " date(s) in ", length(rows), " batch(es).\n"))
  used <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `True age as entered` = paste(fmt_num(R$true_in), R$scale), `True calendar age (cal BP)` = R$cal, `Number of dates` = R$n, `Calibration curve` = R$curve, `Curve from` = R$curve_src,
                     `Reservoir offset (yr)` = R$dR, `Reservoir offset SD (yr)` = R$dSD, `Lab error (per mil of F14C)` = R$laber, check.names = FALSE, stringsAsFactors = FALSE)
  ri <- list(c("Method", "Calculation", "rice::sim.date", "the calibration curve's 14C age at the true calendar age (with the curve's own error if curve_error = Yes), the reservoir offset added, then random scatter"),
             c("Method", "Seed", opt$seed_text, "Model_options; row k uses seed + k - 1 (rice::sim.date has no seed argument, so set.seed is called before each row); none = different dates every time"),
             c("Method", "scatter", opt$scatter, paste0(opt$src[["scatter"]], "; 1 = full uncertainty, 0 = the expected age")),
             c("Method", "error_multiplier", opt$em, opt$src[["error_multiplier"]]),
             c("Method", "curve_error", if (opt$cce) "Yes" else "No", opt$src[["curve_error"]]),
             c("Method", "Output rounding", "whole 14C years", "rice round = 0"),
             c("Calibration", "Curves used", paste(unique(R$curve), collapse = ", ")), c("Calibration", "Post-bomb curve", cs$pbname), c("Rows", "Batches", n))
  list(primary_name = "Simulated_dates", primary = primary, used_name = "Rows_used", used = used, extra = list(Batch_summary = summary_df), dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_SIMDATE, csv = list(results = primary, summary = summary_df), figs = figs, run_info = ri)
}

tools_compute_howmuch <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  R <- prep$R; n <- nrow(R); f <- hooks[["howmuchC14"]] %||% rice::howmuchC14
  log_fun(paste0("Counting 14C atoms for ", n, " sample(s)...\n"))
  cols <- c("atoms_c", "c14", "persec", "perday", "F")
  out <- matrix(NA_real_, n, length(cols), dimnames = list(NULL, cols)); note <- rep("", n)
  for (i in seq_len(n)) {
    iscal <- R$scale[i] %in% R2_YEARSCALES
    args <- list(age = if (iscal) R$cal[i] else R$age_in[i], wght = R$wght[i], is.F = identical(R$scale[i], "F14C"), use.cc = iscal, current = R$current[i] * 1e-6, talk = FALSE, as.AMS = TRUE, decimals = 3)
    if (iscal) { cv <- R$curve[i]; if (cv %in% names(RGUI_BACON_CC)) args$cc <- unname(RGUI_BACON_CC[cv]) else { args$cc <- 1; args$thiscurve <- (hooks[["ccurve"]] %||% rintcal::ccurve)(cv) }
                 if (cs$pbcode > 0) args$postbomb <- cs$pbcode }
    r <- tryCatch(r3_catch(do.call(f, args)), error = function(e) { note[i] <<- paste0("rice::howmuchC14 failed: ", conditionMessage(e)); NULL })
    if (is.null(r)) { add_warning(iss, paste0("Tool_howmuchC14 row ", R$xl_row[i], " (", R$lab[i], "): ", note[i])); next }
    v <- r$val; atoms <- (R$wght[i] / 1000) * R4_AVOGADRO / 12
    out[i, ] <- c(atoms, v$C14, v$C14persecond, v$decaysperday, v$C14persecond / (v$C14.1950 * v$i12))
    msgs <- r$msgs[nzchar(r$msgs)]; if (length(msgs)) note[i] <- paste(unique(msgs), collapse = " | ")
    if (iscal && any(grepl("Cannot use calibration curve", msgs, fixed = TRUE))) {      # rice quietly treats the number as a 14C age when the calendar age is off the curve
      out[i, ] <- NA_real_
      note[i] <- paste0("the calendar age (", fmt_num(R$age_in[i]), " ", R$scale[i], " = ", fmt_num(R$cal[i]), " cal BP) is outside the ", R$curve[i], " curve, so there is no result (rice would have treated the number as a 14C age)")
      add_warning(iss, paste0("Tool_howmuchC14 row ", R$xl_row[i], " (", R$lab[i], "): ", note[i])); next
    }
    if (is.finite(out[i, "c14"]) && out[i, "c14"] < 100) note[i] <- paste0(note[i], if (nzchar(note[i])) " | " else "", "fewer than 100 14C atoms in the whole sample: essentially unmeasurable")
    else if (is.finite(out[i, "c14"]) && out[i, "c14"] < 10000) note[i] <- paste0(note[i], if (nzchar(note[i])) " | " else "", "fewer than 10,000 14C atoms in the whole sample: 1% counting precision is impossible")
  }
  mins <- ifelse(out[, "persec"] > 0, 10000 / out[, "persec"] / 60, NA_real_)
  tab <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, Age = R$age_in, `Age type` = R$scale, `Calibration curve` = R$curve, `Carbon weight (mg)` = R$wght, `AMS 12C current (microamps)` = R$current,
                    `F14C used` = signif(out[, "F"], 5), `Share of the modern 14C level (%)` = signif(100 * out[, "F"], 5), `Carbon atoms in the sample` = signif(out[, "atoms_c"], 4), `14C atoms left` = out[, "c14"],
                    `14C atoms decaying per day` = signif(out[, "perday"], 4), `14C counted per second` = signif(out[, "persec"], 4), `14C counted per minute` = signif(60 * out[, "persec"], 4),
                    `Minutes to count 10,000 14C atoms (1% counting precision)` = signif(mins, 4), Notes = note, check.names = FALSE, stringsAsFactors = FALSE)
  P <- data.frame(label = paste0(R$lab, "  ", ifelse(R$scale == "F14C", paste0("F14C ", formatC(R$age_in, format = "fg", digits = 6)), paste0(formatC(R$age_in, format = "fg", digits = 6), " ", R$scale)), "  ", formatC(R$wght, format = "fg", digits = 6), " mg"), atoms = out[, "c14"],
                  count_label = ifelse(is.finite(out[, "persec"]), paste0(formatC(out[, "persec"], format = "g", digits = 3), " per s"), ""), stringsAsFactors = FALSE)
  strip <- c("Each dot is the number of 14C atoms left in the carbon of the target (the dotted line marks 10,000 atoms, the least that allows 1% counting precision); the label is the rate counted at the AMS detector.",
             paste0("Atoms = F14C x (14C/C ratio in 1950, ", R4_C14_1950, ") x carbon atoms (Avogadro's number / 12 per g)."),
             paste0(R4_BEAM_NOTE, ". Losses in the AMS are not included."))
  figs <- tools_save_figs(folder, core, "howmuchc14", function() draw_howmuch(P, paste0(title, " - 14C atoms left"), strip), 10, max(4.5, 0.45 * n + 3), log_fun, iss)
  log_fun(paste0("howmuchC14 done for ", n, " sample(s).\n"))
  used <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `Age type` = R$scale, `Age used by rice` = ifelse(R$scale %in% R2_YEARSCALES, R$cal, R$age_in),
                     `Scale used by rice` = ifelse(R$scale %in% R2_YEARSCALES, "cal BP (14C age read from the curve)", ifelse(R$scale == "F14C", "F14C", "14C BP")), `Calibration curve` = R$curve, check.names = FALSE, stringsAsFactors = FALSE)
  ri <- list(c("Method", "Calculation", "rice::howmuchC14", "F14C from the calibration curve (calendar ages), from the 14C age (14C BP) or as given (F14C)"),
             c("Method", "Avogadro's number", R4_AVOGADRO, "rice default"), c("Method", "14C/C in 1950", R4_C14_1950, "rice default: 95% of the activity of NBS Oxalic Acid I, normalized to d13C = -25 per mil"),
             c("Method", "AMS current", "per row", paste0("column AMS 12C current (microamps); ", R4_BEAM_NOTE)),
             c("Method", "Counting precision", "10,000 atoms = 1%", "Poisson counting statistics: relative error = 1 / sqrt(counts)"),
             c("Calibration", "Curves used", paste(unique(R$curve[nzchar(R$curve)]), collapse = ", ")), c("Calibration", "Post-bomb curve", cs$pbname), c("Rows", "Samples", n))
  list(primary_name = "howmuchC14", primary = tab, used_name = "Rows_used", used = used, extra = NULL, dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_HOWMUCH, csv = list(results = tab), figs = figs, run_info = ri)
}

# ---------------------------------------------------------------- guide text (draft)
GUIDE_TOOL_RESERVOIR <- c(
  "DRAFT guide: how to read these results (Reservoir). This text is a placeholder and will be rewritten and reviewed before release.",
  "Marine shells and other marine samples look older than land samples of the same age because ocean water is depleted in 14C (the marine reservoir effect). The Marine calibration curves already include the AVERAGE ocean; the local difference from that average is delta R (the reservoir offset, in 14C years). This tool finds the shells in the marine reservoir database that were collected nearest to your site and averages their delta R values.",
  "The database is the one at calib.org/marine (Reimer and Reimer, 2001), as shipped inside the R package rice (a snapshot taken on 30 August 2024). Newer entries at calib.org/marine are not included. Which marine calibration curve each delta R was calculated against depends on the database version; check the entries before using a value with a curve.",
  "'Weighted mean delta R' is the inverse-variance weighted mean of the nearest shells. Its error is the LARGER of two numbers: the weighted uncertainty (how well the mean is known if the shells all measured the same thing) and the weighted spread (how much the shells disagree). The spread is usually the larger one, because delta R changes from place to place and between species.",
  "'Reservoir offset to enter' and 'Reservoir offset SD to enter' are the same values rounded to whole years, ready for the reservoir offset cells in Settings or in a Dates sheet. They are a starting point, not a measurement of your site: look at the shells in the Shells_used sheet (distance, species, feeding type, reference) and at the figure before using them. A few nearby shells of a similar species are better than many shells from far away; use the Feeding column to compare deposit feeders with suspension feeders.",
  "Shells in the database that have no error are left out before the search (rice cannot weight them); the Rows_used sheet says how many.")
GUIDE_TOOL_SIMDATE <- c(
  "DRAFT guide: how to read these results (Sim date). This text is a placeholder and will be rewritten and reviewed before release.",
  "Sim date makes artificial radiocarbon dates for a sample whose true calendar age you choose. It reads the 14C age of the calibration curve at that age (adding the curve's own uncertainty), adds the reservoir offset, and then scatters the result with the laboratory error, so each simulated date is what a laboratory might report for that sample.",
  "Use it to teach how calibration works, to test whether your dating plan could tell two events apart, or to test the other tools with data whose true answer is known. Calibrate the simulated dates (copy the first columns of the Simulated_dates sheet into Tool_Calibrate) and see how often the true age falls inside the 95% range.",
  "The dates change every run unless a seed is given in Model_options. The Batch_summary sheet gives the expected age (no scatter) and the mean and spread of each batch. The lab error is entered on the F14C scale in per mil (2 means 0.2%, a typical AMS value).")
GUIDE_TOOL_HOWMUCH <- c(
  "DRAFT guide: how to read these results (howmuchC14). This text is a placeholder and will be rewritten and reviewed before release.",
  "Radiocarbon decays, so an old sample holds very few 14C atoms. This tool counts how many are left in the carbon of a target: carbon atoms x the 14C/C ratio of 1950 (rice's value 1.176e-12) x F14C. For a calendar age, F14C is taken from the calibration curve; for a 14C age or F14C it is calculated or used as given.",
  "The counting columns use the 12C beam current you enter (rice assumes 25 microamperes, typical for graphite; gas targets give 4 to 5 times less) to work out how many 14C atoms reach the detector per second. Counting statistics are Poisson, so you need about 10,000 counts for a 1% error: the last column is the time that takes. These are ideal numbers: losses in the AMS are not included, and real measurements also have blank and background corrections.",
  "A sample at the dating limit (about 50,000 years) holds only a few hundred thousand 14C atoms per mg of carbon, and one tenth of a mg or less leaves too few. The Notes column flags samples with fewer than 10,000 atoms (no 1% precision possible) or fewer than 100 (essentially unmeasurable).")
