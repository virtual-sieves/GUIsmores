# GUIsmores - Bacon (rbacon) wrapper, v0 (first draft)
# Reads the input workbook (see rgui_common.R), runs rbacon::Bacon non-interactively,
# and writes a standard results folder: results workbook, figures, Bacon's own files, run log.
# Nothing is guessed: every value passed to Bacon is written to the Run_info sheet.

# Options a workbook may set for Bacon (Model_options sheet, Model = Bacon).
# kind decides which unit the Unit column must carry; the tool converts to what Bacon needs (cm, yr).
BACON_OPTS <- list(
  thick        = list(kind = "depth", default = 5,    note = "section thickness (package default 5 cm)"),
  acc.shape    = list(kind = "plain", default = 1.5,  note = "accumulation-rate prior shape"),
  acc.mean     = list(kind = "rate",  default = 20,   note = "accumulation-rate prior mean (package default 20 yr/cm)"),
  mem.strength = list(kind = "plain", default = 10,   note = "memory prior strength"),
  mem.mean     = list(kind = "plain", default = 0.5,  note = "memory prior mean, between 0 and 1"),
  hiatus.mean  = list(kind = "years", default = 1000, note = "hiatus gap prior mean (used only if the Structure sheet has a Hiatus)"),
  hiatus.shape = list(kind = "plain", default = 0.5,  note = "hiatus gap prior shape (used only if the Structure sheet has a Hiatus)"),
  ssize        = list(kind = "count", default = 4000, note = "number of MCMC iterations kept (package default 4000)"),
  burnin       = list(kind = "count", default = NA,   note = "burn-in iterations (package default min(500, ssize))"),
  seed         = list(kind = "count", default = NA,   note = "random seed (blank = generated and recorded)")
)

KIND_UNIT <- list(depth = "cm", rate = "yr/cm", years = "yr", count = "", plain = "")
`%||%` <- function(a, b) if (is.null(a)) b else a

# calendar label for a cal BP value (present = 1950 C.E.; no year 0)
cal_bp_label <- function(x) {
  out <- rep("", length(x))
  ok <- !is.na(x)
  ce <- ok & x < 1949.5
  out[ce] <- paste0(fmt_num(pmax(1, round(1950 - x[ce]))), " C.E.")
  bce <- ok & !ce
  out[bce] <- paste0(fmt_num(pmax(1, round(x[bce] - 1949))), " B.C.E.")
  out
}

# ---------------------------------------------------------------- options -> Bacon arguments
parse_bacon_options <- function(opts, f_depth, iss, tbl = BACON_OPTS, label = "Bacon", pkg = "rbacon 4.0.0", hint = " (output depths go in Settings, hiatuses in the Structure sheet)") {
  # f_depth: factor from the workbook depth unit to cm. Model_options units are read as written (cm or mm), independent of the Depth unit.
  args <- list(); used <- list()
  add_used <- function(p, entered, eunit, passed, punit, source)
    used[[length(used) + 1]] <<- data.frame(parameter = p, entered_value = entered, entered_unit = eunit,
                                            value_passed = passed, unit_passed = punit, source = source, stringsAsFactors = FALSE)
  hdr <- c("Model", "Parameter", "Value", "Unit", "Notes")
  unknown <- setdiff(names(opts), names(tbl))
  for (p in unknown)
    add_error(iss, "Model_options", hdr, "Parameter", opts[[p]]$row, paste0("'", p, "' is not a ", label, " option supported in this version"),
              paste0("use one of: ", paste(names(tbl), collapse = ", "), hint))
  for (p in names(tbl)) {
    sp <- tbl[[p]]
    if (is.null(opts[[p]])) {
      if (!is.na(sp$default)) { args[[p]] <- sp$default; add_used(p, NA, NA, sp$default, KIND_UNIT[[sp$kind]], paste0("package default (", pkg, "), passed explicitly")) }
      next
    }
    o <- opts[[p]]; v <- num(o$value); u <- o$unit; r <- o$row
    bad <- function(msg, fix) add_error(iss, "Model_options", hdr, "Value", r, paste0(p, ": ", msg), fix)
    if (is.na(v)) { bad(paste0("'", o$value, "' is not a number"), "enter a number"); next }
    unit_err <- function(allowed) add_error(iss, "Model_options", hdr, "Unit", r,
                                            paste0(p, ": unit '", ifelse(is.na(u), "(blank)", u), "' is not allowed"),
                                            paste0("enter one of: ", paste(allowed, collapse = ", ")))
    val <- v; punit <- ""
    if (sp$kind == "depth") {
      if (is.na(u) || !(u %in% c("cm", "mm"))) { unit_err(c("cm", "mm")); next }
      val <- if (u == "mm") v / 10 else v; punit <- "cm"
      if (v <= 0) { bad("must be greater than 0", "enter a positive thickness"); next }
    } else if (sp$kind == "rate") {
      if (is.na(u) || !(u %in% c("yr/cm", "yr/mm"))) { unit_err(c("yr/cm", "yr/mm")); next }
      val <- if (u == "yr/mm") v * 10 else v; punit <- "yr/cm"
      if (v <= 0) { bad("must be greater than 0", "enter a positive number"); next }
    } else if (sp$kind == "years") {
      if (is.na(u) || u != "yr") { unit_err("yr"); next }
      punit <- "yr"
      if (v <= 0) { bad("must be greater than 0", "enter a positive number"); next }
    } else if (sp$kind == "count") {
      if (!is.na(u) && !(u %in% c("iterations", "iteration"))) { unit_err(c("(blank)", "iterations")); next }
      if (v != round(v)) { bad("must be a whole number", "enter a whole number"); next }
      if (p == "ssize" && v < 100) { bad("must be at least 100", "use 2000 or more for real work"); next }
      if (p == "burnin" && v < 0) { bad("must be 0 or more", "enter a whole number"); next }
      if (p == "seed" && v < 1) { bad("must be 1 or more", "enter a whole number"); next }
      punit <- ""
    } else {
      if (!is.na(u)) { unit_err("(blank)"); next }
      if (v <= 0) { bad("must be greater than 0", "enter a positive number"); next }
      if (p == "mem.mean" && (v <= 0 || v >= 1)) { bad("must be between 0 and 1", "for example 0.5"); next }
    }
    args[[p]] <- val
    add_used(p, o$value, ifelse(is.na(u), "", u), val, punit, "workbook (Model_options)")
  }
  list(args = args, used = if (length(used)) do.call(rbind, used) else NULL)
}

# ---------------------------------------------------------------- Bacon-specific preparation
bacon_prepare <- function(ctx, iss, wb_path) {
  S <- ctx$S; Dt <- ctx$Dt; Str <- ctx$Str; f <- ctx$depth_factor
  structure_date_warnings(Str, Dt, iss, slump_dates = TRUE); FIG$struct <- Str   # Structure rows are drawn on the summary figure
  hdr <- c("Setting", "Value")
  inc <- Dt[Dt$include == "Yes", , drop = FALSE]
  if (nrow(inc) < 2) { iss$errors <- c(iss$errors, "Sheet 'Dates': Bacon needs at least two dates with Include in model = Yes."); return(NULL) }

  # curves and post-bomb
  pbname <- sget(S, "Post-bomb curve")
  pbcode <- 0
  if (pbname != "none") {
    if (pbname %in% names(RGUI_BACON_PB)) pbcode <- unname(RGUI_BACON_PB[pbname])
    else iss$errors <- c(iss$errors, paste0("Sheet 'Settings': post-bomb curve '", pbname, "' cannot be passed to Bacon in this version -> choose one of: ", paste(names(RGUI_BACON_PB), collapse = ", "), "."))
  }
  # Bacon's compiled engine knows IntCal20, Marine20 and SHCal20, plus ONE custom curve (read from a rintcal curve file, slot cc4)
  custom <- unique(inc$curve_used[inc$is14c & !(inc$curve_used %in% names(RGUI_BACON_CC))])
  if (length(custom) > 1)
    iss$errors <- c(iss$errors, paste0("Bacon can use only one calibration curve besides IntCal20, Marine20 and SHCal20 in a run, but this workbook uses ", paste(custom, collapse = " and "),
                                       " -> keep one of them (change the curve cells), or split the core into two runs."))
  custom <- if (length(custom) == 1) custom else NA_character_
  if (!is.na(custom)) {
    miss <- rintcal_missing_curves(custom)
    if (length(miss)) iss$errors <- c(iss$errors, paste0("The curve file for ", custom, " (", rintcal_curve_file(custom), ") was not found in the installed rintcal package -> choose IntCal20, Marine20 or SHCal20, or update rintcal."))
    if (pbname != "none") {
      cr <- which(inc$is14c & inc$curve_used %in% custom & (inc$age_used - inc$dR_used) < 0)
      if (length(cr)) iss$errors <- c(iss$errors, paste0("Bacon applies the post-bomb curve only with IntCal20 or SHCal20, but these dates on ", custom, " are post-bomb (negative 14C age after the reservoir offset): ", paste0(inc$lab[cr], " (row ", inc$xl_row[cr], ")", collapse = ", "), " -> use IntCal20 (or SHCal20) for post-bomb dates."))
    }
  }
  cc <- ifelse(inc$is14c, ifelse(inc$curve_used %in% names(RGUI_BACON_CC), unname(RGUI_BACON_CC[inc$curve_used]), 4), 0)

  dets <- data.frame(labID = inc$lab, age = inc$age_used, error = inc$err_used, depth = round(inc$depth_cm, 6),
                     cc = cc, dR = ifelse(inc$is14c, inc$dR_used, 0), dSTD = ifelse(inc$is14c, inc$dSD_used, 0), stringsAsFactors = FALSE)
  if (anyNA(dets)) iss$errors <- c(iss$errors, "Internal check failed: a value needed for the Bacon input file is missing (please send the workbook and log).")

  # output depths (Settings are in the workbook depth unit)
  dmin <- num(sget(S, "Age model output depth minimum")); dmax <- num(sget(S, "Age model output depth maximum")); dby <- num(sget(S, "Age model output depth step"))
  src <- c(dmin = "Settings", dmax = "Settings", dby = "Settings")
  if (is.na(dmin)) { dmin <- min(inc$depth_cm); src["dmin"] <- "default: shallowest included date" } else dmin <- dmin * f
  if (is.na(dmax)) { dmax <- max(inc$depth_cm); src["dmax"] <- "default: deepest included date" } else dmax <- dmax * f
  if (is.na(dby))  { dby <- 1; src["dby"] <- "default: 1 cm" } else {
    if (dby <= 0) add_error(iss, "Settings", hdr, "Value", match("Age model output depth step", names(S)) + 1, "Age model output depth step must be greater than 0", "enter a positive step or leave blank")
    dby <- dby * f
  }
  if (dmin >= dmax) iss$errors <- c(iss$errors, "Sheet 'Settings': Age model output depth minimum must be smaller than Age model output depth maximum.")
  if (dmin < min(inc$depth_cm) - 1e-9) add_warning(iss, paste0("Age model output depth minimum (", fmt_cm(dmin), " cm) is shallower than the shallowest included date (", fmt_cm(min(inc$depth_cm)), " cm), so the ages in the top ", fmt_cm(min(inc$depth_cm) - dmin), " cm are extrapolated by Bacon and are very uncertain."))
  if (dmax > max(inc$depth_cm) + 1e-9) add_warning(iss, paste0("Age model output depth maximum (", fmt_cm(dmax), " cm) is deeper than the deepest included date (", fmt_cm(max(inc$depth_cm)), " cm), so the ages in the bottom ", fmt_cm(dmax - max(inc$depth_cm)), " cm are extrapolated by Bacon and are very uncertain."))
  cut_deep <- inc$depth_cm[inc$depth_cm > dmax + 1e-9]; cut_shal <- inc$depth_cm[inc$depth_cm < dmin - 1e-9]
  if (length(cut_deep)) add_warning(iss, paste0("Age model output depth maximum (", fmt_cm(dmax), " cm) is shallower than ", length(cut_deep), " included date(s) (depth", if (length(cut_deep) > 1) "s" else "", " ", paste(fmt_cm(sort(cut_deep)), collapse = ", "), " cm), so ", if (length(cut_deep) > 1) "they lie" else "it lies", " outside the output depth range and cannot shape the part of the model you asked for. If that is not intended, raise Age model output depth maximum or leave it blank."))
  if (length(cut_shal)) add_warning(iss, paste0("Age model output depth minimum (", fmt_cm(dmin), " cm) is deeper than ", length(cut_shal), " included date(s) (depth", if (length(cut_shal) > 1) "s" else "", " ", paste(fmt_cm(sort(cut_shal)), collapse = ", "), " cm), so ", if (length(cut_shal) > 1) "they lie" else "it lies", " outside the output depth range. If that is not intended, lower Age model output depth minimum or leave it blank."))

  prob <- num(sget(S, "Confidence interval (probability)"))
  errmodel <- sget(S, "Date summary error model")

  # structure
  hiatus <- Str$top_cm[Str$type == "Hiatus"]; boundary <- Str$top_cm[Str$type == "Boundary"]
  sl <- Str[Str$type == "Slump", , drop = FALSE]
  if (length(hiatus) && length(boundary))
    iss$errors <- c(iss$errors, "Sheet 'Structure': Bacon cannot use Hiatus and Boundary rows together in this version -> keep one kind.")
  for (h in c(hiatus, boundary))
    if (h <= dmin || h >= dmax) iss$errors <- c(iss$errors, paste0("Sheet 'Structure': a Hiatus or Boundary at ", fmt_num(h), " cm lies outside the output depth range (", fmt_num(dmin), " to ", fmt_num(dmax), " cm) -> adjust the depth or the output range."))
  slump <- if (nrow(sl)) as.vector(rbind(sl$top_cm, sl$bottom_cm)) else NULL

  # model options
  opts <- read_model_options(wb_path, "Bacon", iss)
  po <- parse_bacon_options(opts, f, iss)
  a <- po$args
  if (!length(hiatus)) {
    unused <- intersect(c("hiatus.mean", "hiatus.shape"), names(opts))
    if (length(unused)) add_warning(iss, paste0("Model_options sets ", paste(unused, collapse = ", "), " but the Structure sheet has no Hiatus row, so ", if (length(unused) > 1) "they are" else "it is", " not used."))
    a$hiatus.mean <- NULL; a$hiatus.shape <- NULL
    po$used <- po$used[!(po$used$parameter %in% c("hiatus.mean", "hiatus.shape")), , drop = FALSE]
  }
  if (!is.null(a$ssize) && !is.null(a$burnin) && a$burnin >= a$ssize) iss$errors <- c(iss$errors, "Model_options: burnin must be smaller than ssize.")
  if (is.null(a$burnin)) { a$burnin <- min(500, a$ssize %||% 4000); po$used <- rbind(po$used, data.frame(parameter = "burnin", entered_value = NA, entered_unit = NA, value_passed = a$burnin, unit_passed = "", source = "package default min(500, ssize), passed explicitly", stringsAsFactors = FALSE)) }
  if (is.null(a$seed)) { a$seed <- sample(1:1000000, 1); po$used <- rbind(po$used, data.frame(parameter = "seed", entered_value = NA, entered_unit = NA, value_passed = a$seed, unit_passed = "", source = "generated by the tool for this run (put it in Model_options to repeat the run)", stringsAsFactors = FALSE)) }
  if (!is.null(a$ssize) && a$ssize < 2000) add_warning(iss, paste0("ssize = ", a$ssize, " is a short run (package default 4000): fine for testing, not for results you will report."))
  K <- ceiling((dmax - dmin) / (a$thick %||% 5))
  if (dmin < dmax && !is.na(K) && (K < 10 || K > 200))
    add_warning(iss, paste0("About ", K, " model sections result from the output depth range and thick. Bacon's own advice is 10-200 sections; its automatic suggestions are switched off here, so consider changing thick in Model_options."))
  list(dets = dets, inc = inc, args = a, used = po$used, pbcode = pbcode, pbname = pbname,
       dmin = dmin, dmax = dmax, dby = dby, src = src, prob = prob, errmodel = errmodel, hiatus = hiatus, boundary = boundary, slump = slump,
       K_est = K, custom = custom, curves_used = sort(unique(na.omit(inc$curve_used))))
}

# ---------------------------------------------------------------- calibrated ranges and weighted mean per date
# The full calibrated probability distribution of a date (calendar age, probability) comes from rice::caldist.
# Weighted mean age = sum(age x probability) / sum(probability). Ranges come from rice::hpd.
# rice::caldist, with one extra: a date whose 14C age lies inside the curve but whose error reaches past the curve's young end (for example 95 +/- 37 14C BP
# on IntCal20, which starts at 0 cal BP) is refused by rice with "please provide a postbomb curve" although clam and Bacon both handle it by cutting the
# distribution off at the end of the curve. For such a date, and only when no post-bomb curve is chosen, the distribution is calculated here from the curve
# with the same formula (Normal, or Student-t as chosen) and cut off at the curve's end. If the distribution is still high (above half its maximum) at the very end of
# the curve, or the date is more than 2 SDs away from every point of the curve, it is a post-bomb date and rice's refusal stands.
# The result carries attr "truncated_at" (the cal BP where it was cut off) so that the tables can say so.
rgui_caldist_cut <- function(age, err, cc, dR, dSD, normal, ccurve_fun, diag = FALSE) {
  cv <- tryCatch(as.matrix(ccurve_fun(cc)), error = function(e) NULL)
  if (is.null(cv) || ncol(cv) < 3) return(NULL)
  cv <- cv[order(cv[, 1]), , drop = FALSE]; cv <- cv[is.finite(cv[, 1]) & is.finite(cv[, 2]) & is.finite(cv[, 3]), , drop = FALSE]
  a <- age - dR; e2 <- err^2 + dSD^2
  if (nrow(cv) < 2 || !is.finite(a)) return(NULL)
  t0 <- ceiling(cv[1, 1]); tg <- seq(t0, min(floor(max(cv[, 1])), t0 + 5000))
  mu <- stats::approx(cv[, 1], cv[, 2], tg)$y; v <- e2 + stats::approx(cv[, 1], cv[, 3], tg)$y^2
  p <- if (isTRUE(normal)) stats::dnorm(a, mu, sqrt(v)) else (4 + (a - mu)^2 / (2 * v))^(-(3 + 0.5))     # Student-t as in Bacon: t.a = 3, t.b = 4
  if (!all(is.finite(p)) || !(sum(p) > 0)) return(NULL)
  zmin <- min(abs(a - mu) / sqrt(v))          # how far (in SDs) the date is from the nearest point of the curve; a date well beyond every point of the curve is post-bomb
  edge <- p[1] / max(p)                        # density at the very end of the curve relative to the highest density: if still high, most of the distribution lies beyond the curve
  if (isTRUE(diag)) return(list(zmin = zmin, edge = edge, curve_youngest = cv[1, 1], curve_c14_range = range(cv[, 2]), c14_at_end = cv[1, 2], age_after_reservoir = a))
  if (edge > 0.5) return(NULL)                 # most of it lies beyond the curve (a post-bomb date), so cutting it off would mislead; rice's refusal stands
  if (zmin > 2) return(NULL)
  p <- p / sum(p); keep <- which(p > max(p) * 1e-9); keep <- seq(min(keep), max(keep))
  out <- cbind(tg[keep], p[keep] / sum(p[keep])); colnames(out) <- c("age", "prob"); attr(out, "truncated_at") <- t0
  out
}
rgui_caldist <- function(age, err, cc, pbcode, dR, dSD, normal, hooks = list()) {
  f <- hooks$caldist %||% rice::caldist; ccf <- hooks$ccurve %||% rintcal::ccurve
  tryCatch({
    # cc is 1, 2 or 3 for IntCal20, Marine20, SHCal20, or a curve name (older versions), which is loaded with rintcal
    if (is.character(cc))
      f(age, err, cc = 1, thiscurve = ccf(cc), postbomb = if (pbcode > 0) pbcode else FALSE, deltaR = dR, deltaSTD = dSD, normal = isTRUE(normal), t.a = 3, t.b = 4, BCAD = FALSE)
    else
      f(age, err, cc = cc, postbomb = if (pbcode > 0) pbcode else FALSE, deltaR = dR, deltaSTD = dSD, normal = isTRUE(normal), t.a = 3, t.b = 4, BCAD = FALSE)
  }, error = function(e) {
    if (pbcode > 0 || !grepl("postbomb", conditionMessage(e), ignore.case = TRUE)) stop(e)
    cd <- rgui_caldist_cut(age, err, cc, dR, dSD, normal, ccf)
    if (is.null(cd)) stop(e)
    cd
  })
}
default_calibrate <- function(age, err, cc, pbcode, dR, dSD, prob, normal = TRUE) {
  cd <- rgui_caldist(age, err, cc, pbcode, dR, dSD, normal)
  h <- rice::hpd(cd, prob = prob)
  list(hpds = h, wmean = sum(cd[, 1] * cd[, 2]) / sum(cd[, 2]), dist = as.matrix(cd)[, 1:2, drop = FALSE], truncated = attr(cd, "truncated_at"))   # dist = the calibrated distribution (age, probability), used by the date panels
}
# returns one row per date; the individual ranges (lo, hi, relative area) are kept in attr(, "ranges")
cal_range_table <- function(Dt, prob, pbcode, calibrate_fun, log_fun, normal = TRUE) {
  n <- nrow(Dt)
  res <- data.frame(cal_ranges = rep("", n), cal_from = NA_real_, cal_to = NA_real_, wmean = NA_real_, area_txt = "", cal_note = "", stringsAsFactors = FALSE)
  rngs <- vector("list", n); dists <- vector("list", n)
  for (i in seq_len(n)) {
    if (Dt$is14c[i]) {
      cc <- if (Dt$curve_used[i] %in% names(RGUI_BACON_CC)) unname(RGUI_BACON_CC[Dt$curve_used[i]]) else Dt$curve_used[i]
      r <- tryCatch(calibrate_fun(Dt$age_used[i], Dt$err_used[i], cc, pbcode, Dt$dR_used[i], Dt$dSD_used[i], prob, normal),
                    error = function(e) {
                      m <- conditionMessage(e)
                      res$cal_note[i] <<- if (grepl("postbomb", m, ignore.case = TRUE))
                        (if (grepl("^(IntCal20|SHCal20)$", Dt$curve_used[i]))
                          paste0("could not be calibrated: the 14C age of this date (after any reservoir offset) is younger than the youngest part of the ", Dt$curve_used[i], " curve, so it needs a post-bomb curve (Settings, Post-bomb curve) (rice message: ", m, ")")
                        else paste0("could not be calibrated: after the reservoir offset this date lies at or beyond the young end of the ", Dt$curve_used[i], " curve, so most of its probability would fall outside the curve. There is no post-bomb curve for ", Dt$curve_used[i], ": check the age and the reservoir offset (rice message: ", m, ")"))
                        else paste0("could not be calibrated: ", m)
                      NULL })
      h <- if (is.list(r) && !is.data.frame(r)) r$hpds else r
      wm <- if (is.list(r) && !is.data.frame(r)) r$wmean else NA_real_
      if (is.list(r) && !is.data.frame(r) && is.matrix(r$dist) && nrow(r$dist) > 1) dists[[i]] <- r$dist
      if (!is.null(h) && is.data.frame(h) && all(c("from", "to", "perc") %in% names(h)) && nrow(h) > 0) {
        lo <- pmin(h$from, h$to); hi <- pmax(h$from, h$to); o <- order(lo); lo <- lo[o]; hi <- hi[o]
        pc <- h$perc[o]; area <- if (sum(pc) > 0) pc / sum(pc) else rep(NA_real_, length(pc))
        rngs[[i]] <- data.frame(lo = lo, hi = hi, area = area)
        res$cal_ranges[i] <- paste0(fmt_num(lo), " to ", fmt_num(hi), collapse = "; ")
        res$area_txt[i] <- paste0(formatC(area, format = "f", digits = 2), collapse = "; ")
        res$cal_from[i] <- min(lo); res$cal_to[i] <- max(hi); res$wmean[i] <- wm
        res$cal_note[i] <- paste0(round(100 * prob), "% calibrated range(s), cal BP, youngest first (rice::caldist + rice::hpd; Bacon's own calibration may differ slightly)")
        if (is.list(r) && !is.data.frame(r) && !is.null(r$truncated)) res$cal_note[i] <- paste0(res$cal_note[i], "; this date reaches younger than the end of the ", Dt$curve_used[i], " curve, so its distribution was cut off at ", r$truncated, " cal BP (calculated by this tool with the same formula, as clam and Bacon do)")
      } else if (!nzchar(res$cal_note[i])) res$cal_note[i] <- "calibration returned an unexpected result; not shown"
    } else {
      z <- qnorm((1 + prob) / 2)
      res$cal_from[i] <- Dt$age_used[i] - z * Dt$err_used[i]; res$cal_to[i] <- Dt$age_used[i] + z * Dt$err_used[i]
      res$wmean[i] <- Dt$age_used[i]; res$area_txt[i] <- "1.00"
      rngs[[i]] <- data.frame(lo = res$cal_from[i], hi = res$cal_to[i], area = 1)
      xg <- Dt$age_used[i] + Dt$err_used[i] * seq(-4, 4, length.out = 241); dists[[i]] <- cbind(xg, dnorm(xg, Dt$age_used[i], Dt$err_used[i]))   # normal curve for the date panels
      res$cal_ranges[i] <- paste0(fmt_num(round(res$cal_from[i])), " to ", fmt_num(round(res$cal_to[i])))
      res$cal_note[i] <- "calendar-age row: age +/- z x error (normal approximation), cal BP"
    }
  }
  attr(res, "ranges") <- rngs
  attr(res, "dists") <- dists
  res
}

# Date summary in the layout of a standard date table: one block per date, one line per calibrated range.
build_date_summary <- function(Dt2, rngs, prob) {
  rows <- list()
  for (i in seq_len(nrow(Dt2))) {
    r <- rngs[[i]]
    unc <- if (Dt2$is14c[i]) paste0(fmt_num(round(Dt2$age_used[i])), " \u00b1 ", fmt_num(round(Dt2$err_used[i]))) else NA_character_
    note <- c(if (Dt2$include[i] == "No") paste0("EXCLUDED from the model: ", Dt2$reason[i]),
              if (Dt2$conversion[i] != "none") Dt2$conversion[i],
              if (nzchar(Dt2$cal_note[i]) && grepl("^could not|^curve not|^calibration returned", Dt2$cal_note[i])) Dt2$cal_note[i],
              if (grepl("was cut off at", Dt2$cal_note[i])) paste0("reaches younger than the end of the ", Dt2$curve_used[i], " curve; the distribution is cut off at ", sub(".* cut off at ([^ ]+) cal BP.*", "\\1", Dt2$cal_note[i]), " cal BP (see Dates_used)"))
    curve <- if (Dt2$is14c[i]) paste0(Dt2$curve_used[i], "; offset ", fmt_num(Dt2$dR_used[i]), " \u00b1 ", fmt_num(Dt2$dSD_used[i]), " yr") else "calendar age (no calibration)"
    k <- max(1, if (is.null(r)) 1 else nrow(r))
    for (j in seq_len(k)) {
      first <- j == 1
      rows[[length(rows) + 1]] <- data.frame(
        a = if (first) Dt2$lab[i] else NA_character_,
        b = if (first) round(Dt2$depth_cm[i], 2) else NA_real_,
        c = if (first) (if (is_blank(Dt2$material[i])) NA_character_ else Dt2$material[i]) else NA_character_,
        k = if (first) Dt2$d13c_in[i] else NA_real_,
        d = if (first) unc else NA_character_,
        e = if (is.null(r)) NA_character_ else paste0(fmt_num(round(r$lo[j])), " to ", fmt_num(round(r$hi[j]))),
        f = if (is.null(r)) NA_real_ else round(r$area[j], 2),
        g = if (first && !is.na(Dt2$wmean[i])) round(Dt2$wmean[i]) else NA_real_,
        h = if (first) curve else NA_character_,
        i = if (first) (if (Dt2$include[i] == "Yes") "yes" else "no") else NA_character_,
        j = if (first && length(note)) paste(note, collapse = "; ") else NA_character_,
        stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  d13_label <- if (isTRUE(l10n_info()[["UTF-8"]])) "\u03b413C (\u2030)" else "d13C (per mil)"   # plain ASCII where the R session cannot hold Greek letters
  out <- out[, c("a", "b", "k", "c", "d", "e", "f", "g", "h", "i", "j")]
  if (all(is.na(out$k))) out$k <- NULL   # no d13C entered anywhere: leave the column out
  names(out) <- c("Lab ID", "Depth (cm)", if ("k" %in% names(out)) d13_label, "Material", "Uncalibrated 14C age (14C yr BP)",
                  paste0("Calibrated age range (cal BP, ", round(100 * prob), "%)"), "Share of probability in range (area)",
                  "Weighted mean age (cal BP)", "Curve; reservoir offset", "In model", "Notes")
  out
}
DATE_SUMMARY_FOOTNOTES <- function(prob, curves, rice_ver, errmodel, model = "Bacon") c(
  "cal BP = calendar years before AD 1950.",
  paste0("Depth is the sample midpoint in cm (converted from the workbook's depth unit and position; see Dates_used)."),
  paste0("Calibrated with rice ", rice_ver, " (caldist) with the ", errmodel, " error model chosen in Settings (Normal = as CALIB, OxCal and clam; Student-t = as Bacon and rplum use internally", if (model == "Bacon") "; the Bacon age-depth model itself always uses Student-t" else if (model == "rplum") "; the rplum age-depth model itself always uses Student-t" else if (model == "coffee") "; the same choice was passed to coffee, so the model and this table use the same error model" else "; the same choice was passed to clam, so the age-depth model and this table use the same error model", ") and the curve named in each row (curves in this run: ", paste(curves, collapse = ", "), "). Calendar-age rows are not calibrated."),
  paste0("Calibrated age range: the ", round(100 * prob), "% highest-probability range(s) of the calibrated distribution, youngest first."),
  paste0("Share of probability in range (area): the share of the ", round(100 * prob), "% interval's probability falling in each range, the 'area under probability curve' of CALIB tables. The shares of a date sum to 1, so a date with one range shows 1.00."),
  "Weighted mean age: the mean of the whole calibrated probability distribution, sum(age x probability) / sum(probability), as one best single age.",
  "Excluded dates are listed but were not used by the model."
)


# does a rectangle (plot coordinates, xr = x range, yr = y range) overlap the model's 95% band, a drawn date bar or the Pb-210 bar?
# sw: age on y, depth on x. dep/lo/hi: the band. bars: data frame (a0, a1, p) of date bars (age extent, depth). thx: half thickness of a bar along x (plot units, used when sw).
# clear_y: clearance around a horizontal bar (plot units, used when not sw). pbr: list(x = , y = ) of the Pb-210 bar rectangle or NULL.
fig_rect_hits <- function(xr, yr, sw, dep, lo, hi, bars, thx, clear_y, pbr = NULL) {
  P <- function(a, d) if (sw) c(d, a) else c(a, d)
  ar <- if (sw) yr else xr; dr <- if (sw) xr else yr
  ds <- seq(dr[1], dr[2], length.out = 15)
  l <- stats::approx(dep, lo, ds, rule = 1)$y; h2 <- stats::approx(dep, hi, ds, rule = 1)$y
  if (any(!is.na(l) & !is.na(h2) & ar[2] >= l & ar[1] <= h2)) return(TRUE)
  if (!is.null(pbr) && xr[2] >= pbr$x[1] && xr[1] <= pbr$x[2] && yr[2] >= pbr$y[1] && yr[1] <= pbr$y[2]) return(TRUE)
  if (!is.null(bars) && nrow(bars)) for (k in seq_len(nrow(bars))) {
    pa <- P(bars$a0[k], bars$p[k]); pb <- P(bars$a1[k], bars$p[k])
    bx <- sort(c(pa[1], pb[1])); by <- sort(c(pa[2], pb[2]))
    if (!sw) by <- by + c(-1, 1) * clear_y else bx <- bx + c(-1, 1) * thx
    if (xr[2] >= bx[1] && xr[1] <= bx[2] && yr[2] >= by[1] && yr[1] <= by[2]) return(TRUE)
  }
  FALSE
}

# ---------------------------------------------------------------- placing the "excluded: <ID>" labels
# A label goes next to its own red bar at the first of several positions (above, below, beside; nearer first) where it covers neither the model band, nor a date bar,
# nor the legend, nor another label, and stays inside the plot. If every position is taken the label is drawn at the first one on a light backing so it stays readable.
place_excluded_labels <- function(labs, a0, a1, p, sw, dep, lo, hi, bars, lg = NULL, cex = 0.7, age_edge = NULL) {
  # labs: label texts; a0, a1: age extent of each date's bar (NA = none); p: depth of each date (plot units); sw: age on y, depth on x
  # dep, lo, hi: the model band (depth, lower and upper age); bars: data frame (a0, a1, p) of all drawn date bars; lg: legend rectangle (from legend()) or NULL
  usr <- par("usr"); ux <- sort(usr[1:2]); uy <- sort(usr[3:4]); s <- sign(usr[4] - usr[3])
  thx <- abs(diff(grconvertX(c(0, 0.07), "inches", "user")))   # 0.07 inch in plot units along x (half a thick date bar plus clearance)
  P <- function(a, d) if (sw) c(d, a) else c(a, d)   # (age, depth) -> plot coordinates (x, y)
  lgr <- if (!is.null(lg) && !is.null(lg$rect)) { r <- lg$rect; list(x = sort(c(r$left, r$left + r$w)), y = sort(c(r$top, r$top - r$h))) } else NULL
  placed <- list(); out <- vector("list", length(labs))
  for (i in seq_along(labs)) {
    w <- graphics::strwidth(labs[i], cex = cex); h <- abs(graphics::strheight(labs[i], cex = cex))
    ae <- if (is.null(age_edge)) NA else age_edge
    x0a <- if (is.na(a0[i])) ae else a0[i]; x1a <- if (is.na(a1[i])) ae else a1[i]
    q0 <- P(x0a, p[i]); q1 <- P(x1a, p[i]); bx <- sort(c(q0[1], q1[1])); by <- sort(c(q0[2], q1[2]))
    top <- if (s > 0) by[2] else by[1]; bot <- if (s > 0) by[1] else by[2]; midx <- mean(bx); midy <- mean(by)
    cand <- list()
    for (k in c(0.5, 1.4, 2.6)) {
      g <- k * h; up <- top + s * (g + h / 2); dn <- bot - s * (g + h / 2)
      right_half <- !is.na(a0[i]) && a0[i] > mean(par("usr")[if (sw) 3:4 else 1:2])
      al <- list(c(bx[1] + w / 2, up), c(bx[2] - w / 2, up), c(midx, up)); if (right_half) al <- al[c(2, 1, 3)]
      bl <- list(c(bx[1] + w / 2, dn), c(bx[2] - w / 2, dn), c(midx, dn)); if (right_half) bl <- bl[c(2, 1, 3)]
      sd <- list(c(bx[2] + g + w / 2, midy), c(bx[1] - g - w / 2, midy))
      cand <- c(cand, if (sw) c(list(c(midx, up)), list(c(midx, dn)), sd, al[1:2], bl[1:2]) else c(al, bl, sd))
    }
    chosen <- NULL
    for (cd in cand) {
      xr <- cd[1] + c(-w / 2, w / 2); yr <- sort(cd[2] + c(-h / 2, h / 2))
      if (xr[1] < ux[1] || xr[2] > ux[2] || yr[1] < uy[1] || yr[2] > uy[2]) next
      if (!is.null(lgr) && xr[2] >= lgr$x[1] && xr[1] <= lgr$x[2] && yr[2] >= lgr$y[1] && yr[1] <= lgr$y[2]) next
      if (fig_rect_hits(xr, yr, sw, dep, lo, hi, bars, thx, 0.35 * h)) next
      clash <- FALSE; for (pl in placed) if (xr[2] >= pl$x[1] && xr[1] <= pl$x[2] && yr[2] >= pl$y[1] && yr[1] <= pl$y[2]) clash <- TRUE
      if (clash) next
      chosen <- cd; break
    }
    backed <- is.null(chosen)
    if (backed) chosen <- cand[[1]]
    placed[[length(placed) + 1]] <- list(x = chosen[1] + c(-w / 2, w / 2), y = sort(chosen[2] + c(-h / 2, h / 2)))
    out[[i]] <- list(x = chosen[1], y = chosen[2], w = w, h = h, backed = backed)
  }
  out
}

# ---------------------------------------------------------------- figures
draw_summary <- function(ages, Dt, f_depth, unit, prob, title, ref_text, model_label = "Bacon median", pb_range = NULL, title_avail = NULL) {
  # pb_range: optional c(top, bottom) depth in cm of the Pb-210 measurements (rplum), drawn as a bar along the depth axis
  # Standing rule (Chad, 2026-10-12): depth is the vertical axis, 0 at the top, deeper downward; age runs left to right.
  # Settings: Figure age-depth axes = "age on y, depth on x" swaps them (depth left to right from the smallest value, age upward from the smallest age).
  fig_ready(); sw <- isTRUE(FIG$swap)
  dep <- ages[[1]] / f_depth
  lo <- ages[[2]]; hi <- ages[[3]]; med <- ages[[4]]
  inc <- Dt$include == "Yes"
  xl <- range(c(lo, hi, Dt$cal_from, Dt$cal_to), na.rm = TRUE)
  yl <- range(c(dep, Dt$depth_cm / f_depth), na.rm = TRUE)
  if (is.na(FIG$ax$age_min) && is.na(FIG$ax$age_max) && (!is.na(FIG$ax$dep_min) || !is.na(FIG$ax$dep_max))) {   # depth axis limited, age axis automatic: the age range fits what is drawn, not the whole core
    dlo <- if (is.na(FIG$ax$dep_min)) -Inf else FIG$ax$dep_min; dhi <- if (is.na(FIG$ax$dep_max)) Inf else FIG$ax$dep_max
    in_m <- dep >= dlo & dep <= dhi; dd0 <- Dt$depth_cm / f_depth; in_d <- !is.na(dd0) & dd0 >= dlo & dd0 <= dhi
    xv <- c(lo[in_m], hi[in_m], Dt$cal_from[in_d], Dt$cal_to[in_d]); xv <- xv[is.finite(xv)]
    if (length(xv) >= 2 && diff(range(xv)) > 0) xl <- range(xv)
  }
  if (!is.null(pb_range) && is.na(FIG$ax$age_min)) xl[1] <- xl[1] - 0.05 * diff(xl)   # rplum: room on the young side so the Pb-210 bar does not sit on the data
  xl <- fig_axis_lim(xl, "age", "age"); yl <- fig_axis_lim(yl, "dep", "depth")   # Settings: Figure age/depth axis rows (blank = automatic); xl = age range, yl = depth range
  # dates the typed axis limits cut off: named in a footnote on the figure and (via FIG$cut_msg, picked up by fig_save) in the console and Warnings sheet
  cut_note <- NULL; FIG$cut_msg <- NULL
  dd <- Dt$depth_cm / f_depth
  off_d <- which(!is.na(dd) & (dd < yl[1] - 1e-9 | dd > yl[2] + 1e-9))
  off_a <- which(!is.na(dd) & !is.na(Dt$cal_from) & !(seq_along(dd) %in% off_d) & (Dt$cal_to < xl[1] | Dt$cal_from > xl[2]))
  part_a <- which(!is.na(dd) & !is.na(Dt$cal_from) & !(seq_along(dd) %in% c(off_d, off_a)) & (Dt$cal_from < xl[1] | Dt$cal_to > xl[2]))
  lab_list <- function(ix) { l <- as.character(Dt$lab[ix]); if (length(l) > 6) paste0(paste(l[1:6], collapse = ", "), " and ", length(l) - 6, " more") else paste(l, collapse = ", ") }
  cut_parts <- character()
  if (length(off_d)) cut_parts <- c(cut_parts, paste0(length(off_d), " date", if (length(off_d) > 1) "s" else "", " (", lab_list(off_d), ") ", if (length(off_d) > 1) "are" else "is", " deeper or shallower than the depth axis range and ", if (length(off_d) > 1) "are" else "is", " not drawn"))
  if (length(off_a)) cut_parts <- c(cut_parts, paste0(length(off_a), " date", if (length(off_a) > 1) "s" else "", " (", lab_list(off_a), ") ", if (length(off_a) > 1) "lie" else "lies", " outside the age axis range and ", if (length(off_a) > 1) "are" else "is", " not drawn"))
  if (length(part_a)) cut_parts <- c(cut_parts, paste0("the age range of ", length(part_a), " date", if (length(part_a) > 1) "s" else "", " (", lab_list(part_a), ") is partly cut off by the age axis range"))
  if (length(cut_parts)) {
    FIG$cut_msg <- paste0("Figure axis ranges typed in Settings cut off dates in the age-depth figure: ", paste(cut_parts, collapse = "; "), ". The model and the Results workbook still use all dates; change or clear the Figure age/depth axis rows in Settings to show them.")
    cut_note <- paste0("Axis range typed in Settings: ", paste(cut_parts, collapse = "; "), ". The model used all dates.")
  }
  op <- par(mar = c(5 + (if (is.null(cut_note)) 0 else 0.9), 5, 4, 2)); on.exit(par(op))
  cm <- fig_fit(title, 1.2, if (is.null(title_avail)) par("din")[1] * 0.95 else title_avail, font = 2)
  age_lab <- "Age (cal BP = years before AD 1950)"; dep_lab <- paste0("Depth (", unit, ")")
  if (!sw) {
    plot(NA, xlim = xl, ylim = rev(yl), xlab = age_lab, ylab = dep_lab, main = title, cex.main = cm, axes = FALSE, xaxs = fig_axs("age"), yaxs = fig_axs("dep"))
    fig_axes(xl, rev(yl))   # las = 1: y tick labels horizontal, in line with the x tick labels (Chad, 2026-10-12)
  } else {
    plot(NA, xlim = yl, ylim = xl, xlab = dep_lab, ylab = age_lab, main = title, cex.main = cm, axes = FALSE, xaxs = fig_axs("dep"), yaxs = fig_axs("age"))
    fig_axes(yl, xl, swap = TRUE)
  }
  # drawing helpers: a = age values, p = depth values; they put each on the axis it belongs to
  poly <- function(a, p, ...) if (sw) polygon(p, a, ...) else polygon(a, p, ...)
  lin <- function(a, p, ...) if (sw) lines(p, a, ...) else lines(a, p, ...)
  seg <- function(a0, p0, a1, p1, ...) if (sw) segments(p0, a0, p1, a1, ...) else segments(a0, p0, a1, p1, ...)
  # Structure rows (set by the model as FIG$struct, depths in cm): slumps as a shaded band, hiatus as a dashed line, boundary as a dotted line, each named at the edge of the plot
  st <- FIG$struct
  if (!is.null(st) && nrow(st)) {
    ulim <- par("usr")
    stl <- function(dp, txt, lty_, lw) {
      dp <- dp / f_depth; if (is.na(dp) || dp < yl[1] || dp > yl[2]) return(invisible())
      if (sw) { abline(v = dp, lty = lty_, lwd = lw, col = fcol("mid")); text(dp, ulim[4], txt, srt = 90, adj = c(1, -0.4), cex = 0.65, col = fcol("mid"), xpd = NA) }
      else { abline(h = dp, lty = lty_, lwd = lw, col = fcol("mid")); text(ulim[2], dp, txt, adj = c(1, -0.4), cex = 0.65, col = fcol("mid"), xpd = NA) }
    }
    for (k in which(st$type == "Slump")) {
      a0 <- max(st$top_cm[k] / f_depth, yl[1]); a1 <- min(st$bottom_cm[k] / f_depth, yl[2]); if (a1 <= a0) next
      if (sw) rect(a0, ulim[3], a1, ulim[4], col = fcol("light", 0.6), border = NA) else rect(ulim[1], a0, ulim[2], a1, col = fcol("light", 0.6), border = NA)
      tp <- (a0 + a1) / 2
      if (sw) text(tp, ulim[4], "slump (removed)", srt = 90, adj = c(1, -0.4), cex = 0.65, col = fcol("mid"), xpd = NA) else text(ulim[2], tp, "slump (removed)", adj = c(1, 0.5), cex = 0.65, col = fcol("mid"), xpd = NA)
    }
    for (k in which(st$type == "Hiatus")) stl(st$top_cm[k], "hiatus", 2, 1.2)
    for (k in which(st$type == "Boundary")) stl(st$top_cm[k], "boundary", 3, 1.2)
  }
  poly(c(lo, rev(hi)), c(dep, rev(dep)), col = fcol("fill", 0.5), border = NA)
  lin(med, dep, lwd = 2, col = fcol("fg"))
  d <- Dt$depth_cm / f_depth
  ok <- !is.na(Dt$cal_from)
  i1 <- setdiff(which(inc & ok), c(off_d, off_a))
  seg(Dt$cal_from[i1], d[i1], Dt$cal_to[i1], d[i1], col = fcol("good"), lwd = 4, lend = 1)
  # a date whose calibrated range is too short to see as a bar (for example a core-top date in calendar years) is marked with a diamond
  short_bar <- function(i) { a <- if (sw) grconvertY(c(Dt$cal_from[i], Dt$cal_to[i]), "user", "inches") else grconvertX(c(Dt$cal_from[i], Dt$cal_to[i]), "user", "inches"); abs(diff(a)) < 0.08 }
  dia <- function(i, col) { am <- mean(c(Dt$cal_from[i], Dt$cal_to[i])); if (sw) points(d[i], am, pch = 18, cex = 1.4, col = col) else points(am, d[i], pch = 18, cex = 1.4, col = col) }
  for (i in i1) if (short_bar(i)) dia(i, fcol("good"))
  i0 <- setdiff(which(!inc), c(off_d, off_a))   # excluded dates beyond the typed axis ranges are not drawn or labeled (they are named in the footnote)
  if (length(i0)) {
    for (i in i0) {
      if (!is.na(Dt$cal_from[i])) { seg(Dt$cal_from[i], d[i], Dt$cal_to[i], d[i], col = fcol("bad"), lwd = 4, lend = 1); if (short_bar(i)) dia(i, fcol("bad")) }
      else if (sw) abline(v = d[i], col = fcol("bad"), lty = 3) else abline(h = d[i], col = fcol("bad"), lty = 3)
    }
  }
  if (!is.null(pb_range)) {   # the Pb-210 bar runs along the depth axis, at the left edge (depth vertical) or along the bottom (age vertical)
    if (!sw) rect(xl[1], pb_range[1] / f_depth, xl[1] + 0.012 * diff(xl), pb_range[2] / f_depth, col = fcol("main"), border = NA)
    else rect(pb_range[1] / f_depth, xl[1], pb_range[2] / f_depth, xl[1] + 0.012 * diff(xl), col = fcol("main"), border = NA)
  }
  has_dates <- any(inc & ok)
  # the model line and the shaded interval get their own entries (a line, and a square in the interval's own color), so the interval is not read as part of the line's symbol
  leg_text <- c(model_label, paste0(round(100 * prob), "% interval"), if (has_dates) "included dates (calibrated range)", if (length(i0)) "excluded dates (not in the model)", if (!is.null(pb_range)) "depths with Pb-210 measurements")
  leg_col <- c(fcol("fg"), fcol("fill", 0.5), if (has_dates) fcol("good"), if (length(i0)) fcol("bad"), if (!is.null(pb_range)) fcol("main"))
  leg_lwd <- c(2, 1, if (has_dates) 4, if (length(i0)) 4, if (!is.null(pb_range)) 6)
  leg_lty <- c(1, NA, if (has_dates) 1, if (length(i0)) 1, if (!is.null(pb_range)) 1)
  leg_pch <- c(NA, 15, if (has_dates) NA, if (length(i0)) NA, if (!is.null(pb_range)) NA)
  bars <- data.frame(a0 = Dt$cal_from[which(ok)], a1 = Dt$cal_to[which(ok)], p = d[which(ok)])
  pbr <- if (is.null(pb_range)) NULL else if (!sw) list(x = c(xl[1], xl[1] + 0.012 * diff(xl)), y = sort(pb_range / f_depth)) else list(x = sort(pb_range / f_depth), y = c(xl[1], xl[1] + 0.012 * diff(xl)))
  # the legend goes to the first corner (the usual one first) where it covers neither the model band, a date bar nor the Pb-210 bar
  leg_pos <- if (sw) "topleft" else "bottomleft"
  if (!(FIG$legend %in% c("none", "under the plot"))) {
    thx <- abs(diff(grconvertX(c(0, 0.07), "inches", "user"))); cly <- 0.35 * abs(graphics::strheight("M", cex = 0.7))
    cors <- unique(c(leg_pos, "topleft", "topright", "bottomright", "bottomleft"))
    for (cn in cors) {
      r <- tryCatch(graphics::legend(cn, bty = "n", cex = 0.8, inset = c(0.02, 0.02), legend = leg_text, col = leg_col, lwd = leg_lwd, lty = leg_lty, pch = leg_pch, pt.cex = 2, plot = FALSE)$rect, error = function(e) NULL)
      if (is.null(r)) break
      xr <- sort(c(r$left, r$left + r$w)); yr <- sort(c(r$top, r$top - r$h))
      if (!fig_rect_hits(xr, yr, sw, dep, lo, hi, bars, thx, cly, pbr)) { leg_pos <- cn; break }
    }
  }
  lg <- flegend(leg_pos, bty = "n", cex = 0.8, inset = c(0.02, 0.02), legend = leg_text, col = leg_col, lwd = leg_lwd, lty = leg_lty, pch = leg_pch, pt.cex = 2)
  if (length(i0)) {   # "excluded: <ID>" next to its own red bar, at a position that covers neither the model band, a date bar, the legend nor another label
    pl <- place_excluded_labels(paste0("excluded: ", Dt$lab[i0]), Dt$cal_from[i0], Dt$cal_to[i0], d[i0], sw, dep, lo, hi, bars, lg, cex = 0.7, age_edge = xl[1])
    for (k in seq_along(i0)) {
      q <- pl[[k]]
      if (isTRUE(q$backed) && !identical(FIG$bg, "transparent")) rect(q$x - q$w / 2, q$y - q$h / 2, q$x + q$w / 2, q$y + q$h / 2, col = adjustcolor(FIG$bg, 0.75), border = NA)
      text(q$x, q$y, labels = paste0("excluded: ", Dt$lab[i0[k]]), col = fcol("bad"), cex = 0.7, adj = c(0.5, 0.5), xpd = NA)
    }
  }
  if (!length(i0)) ref_text <- sub("\\s*Excluded dates are shown in .*$", "", ref_text)   # nothing excluded (or no dates at all): do not talk about excluded dates
  if (nzchar(ref_text)) fmtext(ref_text, side = 1, line = 4, cex = 0.6, adj = 0)   # empty when the caller supplies its own footnote (panels beside the plot)
  if (!is.null(cut_note)) fmtext(cut_note, side = 1, line = 4.9, cex = 0.6, adj = 0, col = fcol("bad"))
}

# ---------------------------------------------------------------- one panel per date (Settings: Figure date panels)
# Why: on a long core the age axis of the age-depth figure is compressed and each date's distribution is squeezed into a needle.
# Here every date gets its own panel with its own age axis. Heights are probability density (area = 1) so that a date and the
# model's age at the same depth can be compared within one panel. Excluded dates are drawn in the excluded color, with no model overlay.
RGUI_PANELS_PER_PAGE <- 8; RGUI_PANELS_BESIDE <- 12   # panels per figure: separate figure / beside the age-depth plot
# split the items of 'idx' into pages of at most 'per' items, as even as possible (9 items with 8 per page: 5 + 4, not 8 + 1)
balanced_pages <- function(idx, per) { np <- ceiling(length(idx) / per); size <- ceiling(length(idx) / max(np, 1)); split(idx, ceiling(seq_along(idx) / size)) }
panel_ages_default <- function(info, depth) rbacon::Bacon.Age.d(depth, set = info, BCAD = FALSE)   # MCMC age samples (cal BP) at one depth
# the model's age at each date's depth. kind = "samples" (Bacon, rplum: MCMC samples through samples_fun(info, depth)) or "interval" (clam: from its ages table).
# Returns list(over = list per date (NULL = nothing), failed = number of included dates with no model result)
panel_model_info <- function(Dt, kind, prob, info = NULL, ages = NULL, samples_fun = NULL) {
  n <- nrow(Dt); over <- vector("list", n); failed <- 0
  for (i in which(Dt$include == "Yes")) {
    d <- Dt$depth_cm[i]
    o <- tryCatch({
      if (identical(kind, "samples")) {
        sm <- samples_fun(info, d); sm <- sm[is.finite(sm)]
        if (length(sm) < 50) NULL else {
          q <- stats::quantile(sm, c((1 - prob) / 2, 0.5, 1 - (1 - prob) / 2), names = FALSE)
          rg <- stats::quantile(sm, c(0.0005, 0.9995), names = FALSE)
          dn <- if (diff(rg) > 0) stats::density(sm, n = 512, from = rg[1], to = rg[2]) else NULL
          if (is.null(dn)) NULL else list(x = dn$x, y = dn$y, lo = q[1], mid = q[2], hi = q[3], best = NA_real_)
        }
      } else {
        if (d < min(ages$depth_cm) || d > max(ages$depth_cm)) NULL else
          list(x = NULL, y = NULL, lo = stats::approx(ages$depth_cm, ages$min, d)$y, hi = stats::approx(ages$depth_cm, ages$max, d)$y,
               mid = stats::approx(ages$depth_cm, ages$best, d)$y, best = stats::approx(ages$depth_cm, ages$best, d)$y)
      }
    }, error = function(e) NULL)
    if (is.null(o)) failed <- failed + 1 else over[[i]] <- o
  }
  list(over = over, failed = failed)
}
# one panel (the plot region must already be set up by the caller). compact = small inset beside the age-depth plot.
# o = the model's age at this date's depth (NULL = none). Returns which legend items were used.
draw_one_date_panel <- function(i, Dt, dists, rngs, o, compact = FALSE) {
  inc <- Dt$include[i] == "Yes"; fl <- list(bad = !inc, over = FALSE, best = FALSE)
  m <- dists[[i]]; rg <- rngs[[i]]
  ttl <- if (compact) paste0(Dt$lab[i], "   ", fmt_num(round(Dt$depth_cm[i], 1)), " cm", if (!inc) "   (excluded)")
         else paste0(Dt$lab[i], "   ", fmt_num(round(Dt$depth_cm[i], 1)), " cm   ", fmt_num(round(Dt$age_used[i])), " +/- ", fmt_num(round(Dt$err_used[i])),
                     if (Dt$is14c[i]) " 14C BP" else " cal BP", if (!inc) "   (excluded)")
  if (is.null(m) && is.null(rg)) { plot.new(); text(0.5, 0.5, paste0(Dt$lab[i], ": could not be calibrated"), col = fcol("bad")); return(fl) }
  lw <- if (compact) 3 else 4; tcx <- if (compact) 0.62 else 0.8
  col <- fcol(if (inc) "good" else "bad")
  xs <- c(if (!is.null(m)) m[m[, 2] > max(m[, 2]) * 0.001, 1], if (!is.null(rg)) c(rg$lo, rg$hi), if (!is.null(o)) c(o$lo, o$hi), if (!is.null(o$x)) range(o$x[o$y > max(o$y) * 0.001]))
  xr <- range(xs); pad <- 0.05 * diff(xr); if (!is.finite(pad) || pad == 0) pad <- 5
  xr <- fig_xlim(xr + c(-pad, pad))
  if (!is.null(m)) { a <- sum(diff(m[, 1]) * (m[-1, 2] + m[-nrow(m), 2]) / 2); p <- if (is.finite(a) && a > 0) m[, 2] / a else m[, 2] / max(m[, 2]) } else p <- 0
  ymax <- max(c(p, o$y, 1e-12), na.rm = TRUE) * 1.12
  ylim <- c(-ymax * (if (is.null(o)) 0.13 else 0.22), ymax)
  plot(NA, xlim = xr, ylim = ylim, xlab = "", ylab = "", axes = FALSE, xaxs = fig_xs())
  fig_axes(xr, ylim, y = "none", edge_labels = FALSE)
  if (!compact) {   # density scale (per year) for this panel only: from 0 up to the top of the curves
    top <- ymax / 1.12; yt <- pretty(c(0, top), n = 3); yt <- yt[yt >= 0 & yt <= top * 1.02]
    if (length(yt) >= 2) {
      axis(2, at = yt, labels = fig_density_labels(yt), las = 1, tcl = switch(FIG$ticks, outside = -0.5, inside = 0.5, none = 0))
      fmtext("Probability density (per yr)", side = 2, line = 3.9, cex = 0.7)
    }
  }
  if (!is.null(m)) { polygon(c(m[1, 1], m[, 1], m[nrow(m), 1]), c(0, p, 0), col = fcol(if (inc) "good" else "bad", 0.35), border = NA); lines(m[, 1], p, col = col, lwd = 1) }
  if (!is.null(o)) {
    fl$over <- TRUE
    if (!is.null(o$x)) { polygon(c(o$x[1], o$x, o$x[length(o$x)]), c(0, o$y, 0), col = fcol("fg", 0.12), border = NA); lines(o$x, o$y, col = fcol("fg"), lwd = if (compact) 1.1 else 1.6) }
    if (is.finite(o$best) && is.null(o$x)) { fl$best <- TRUE; segments(o$best, 0, o$best, ymax * 0.92, col = fcol("fg"), lwd = if (compact) 1.1 else 1.6, lty = 2) }
    segments(o$lo, -ymax * 0.17, o$hi, -ymax * 0.17, col = fcol("fg"), lwd = lw, lend = 1)
    if (is.finite(o$mid)) points(o$mid, -ymax * 0.17, pch = 18, cex = if (compact) 0.9 else 1.3, col = fcol("fg"))
  }
  if (!is.null(rg)) segments(rg$lo, -ymax * 0.06, rg$hi, -ymax * 0.06, col = col, lwd = lw, lend = 1)
  if (!is.na(Dt$wmean[i])) points(Dt$wmean[i], -ymax * 0.06, pch = 16, cex = if (compact) 0.6 else 0.9, col = fcol("fg"))
  if (is.finite(max(xs)) && (max(xs) < xr[1] || min(xs) > xr[2])) text(mean(xr), mean(ylim), "outside the age limits set in Settings", col = fcol("bad"), cex = 0.8)
  fmtext(ttl, side = 3, line = 0, adj = 0, cex = tcx, font = 2)
  fl
}
# legend strip shared by both panel figures
draw_panel_legend <- function(any_bad, any_over, any_best, prob, model_label) {
  pct <- paste0(round(100 * prob), "%")
  leg <- c("date distribution", paste0(pct, " range(s) of the date"), "weighted mean", if (any_bad) "excluded date",
           if (any_over) paste0(model_label, " (this depth)     "), if (any_over) paste0(pct, " of the model"), if (any_best) "best age")
  flegend("top", horiz = TRUE, bty = "n", cex = 0.9, strip = TRUE, legend = leg,
          col = c(fcol("good", 0.45), fcol("good"), fcol("fg"), if (any_bad) fcol("bad"), if (any_over) fcol("fg"), if (any_over) fcol("fg"), if (any_best) fcol("fg")),   # the first swatch has the panel's fill tone
          lwd = c(NA, 4, NA, if (any_bad) 4, if (any_over) 1.6, if (any_over) 4, if (any_best) 1.6), pch = c(15, NA, 16, if (any_bad) NA, if (any_over) NA, if (any_over) 18, if (any_best) NA),
          lty = c(NA, 1, NA, if (any_bad) 1, if (any_over) 1, if (any_over) 1, if (any_best) 2), pt.cex = c(1.5, 1, 1, if (any_bad) 1, if (any_over) 1, if (any_over) 1.2, if (any_best) 1), x.intersp = 0.8, seg.len = 1.5)
}
PANEL_NOTE <- "Age (cal BP = years before AD 1950). Each panel has its own age axis and density scale (probability per year, area = 1), so heights compare within a panel, not between panels."
# tick labels for a probability-density axis: plain numbers, or E notation (5E-11, 1.5E-4) when the plain form would be long (more than 6 characters)
fig_density_labels <- function(yt) {
  plain <- format(yt, scientific = FALSE, trim = TRUE)
  if (max(nchar(plain)) <= 6) return(plain)
  lab <- format(yt, scientific = TRUE, trim = TRUE)                  # common number of digits, e.g. "0e+00" "5e-11" "1e-10"
  lab <- sub("e([+-])0*([0-9])", "E\\1\\2", lab); lab <- sub("E\\+", "E", lab)
  lab[yt == 0] <- "0"
  lab
}

draw_date_panels <- function(idx, Dt, dists, rngs, over, prob, title, ref_text, with_model, model_label) {
  n <- length(idx); cols <- if (n <= 2) 1 else 2; rows <- ceiling(n / cols)
  mat <- matrix(c(seq_len(n), rep(0, rows * cols - n)), nrow = rows, ncol = cols, byrow = TRUE)
  if (cols == 2 && n %% 2 == 1) {   # odd number of panels: the lone last panel sits in the middle of its row instead of leaving a gap
    m4 <- cbind(mat[, 1], mat[, 1], mat[, 2], mat[, 2]); m4[rows, ] <- c(0, mat[rows, 1], mat[rows, 1], 0)
    layout(rbind(m4, n + 1), heights = c(rep(1, rows), 0.45))
  } else layout(rbind(mat, n + 1), heights = c(rep(1, rows), 0.45))
  fig_cex()
  op <- par(oma = c(0, 0, 3, 0)); on.exit({ par(op); layout(1) })
  any_bad <- FALSE; any_over <- FALSE; any_best <- FALSE
  for (k in seq_len(n)) {
    i <- idx[k]
    par(mar = c(2.4, 5.6, 1.5, if (fig_axis_set("age")) 2.4 else 1))
    fl <- draw_one_date_panel(i, Dt, dists, rngs, if (with_model) over[[i]] else NULL)
    any_bad <- any_bad || fl$bad; any_over <- any_over || fl$over; any_best <- any_best || fl$best
  }
  par(mar = c(0, 0, 0, 0)); plot.new()
  draw_panel_legend(any_bad, any_over, any_best, prob, model_label)
  text(0.01, if (any(Dt$include[idx] != "Yes")) 0.66 else 0.55, PANEL_NOTE, adj = 0, cex = fig_fit(PANEL_NOTE, 0.8, par("pin")[1] * 0.98), xpd = TRUE)
  # the second line only when an excluded date is on this page (the first line already explains cal BP)
  if (any(Dt$include[idx] != "Yes")) { ex_note <- sub("^.*?(Excluded dates are shown in)", "\\1", ref_text, perl = TRUE); text(0.01, 0.34, ex_note, adj = 0, cex = fig_fit(ex_note, 0.8, par("pin")[1] * 0.98), xpd = TRUE) }
  fmtext(title, outer = TRUE, side = 3, line = 1, font = 2, cex = 1.2)
}

# Panel positions (NDC, 0-1 up the page) for the column beside the age-depth plot: each panel as near its date's depth (ideal) as the others allow.
# `ideal` is in the order of the dates by depth (top of the page first, i.e. decreasing y). Returns center y of each panel.
place_panels <- function(ideal, col_top, col_bot) {
  n <- length(ideal); hp <- min(0.17, 0.8 * (col_top - col_bot) / n); sp <- hp / 0.8   # panel height hp; the rest of each slot leaves room for the axis labels
  y <- pmin(pmax(ideal, col_bot + hp / 2), col_top - hp / 2)
  y[1] <- min(y[1], col_top - hp / 2)
  if (n > 1) for (k in 2:n) y[k] <- min(y[k], y[k - 1] - sp)
  if (y[n] < col_bot + hp / 2) { y[n] <- col_bot + hp / 2; if (n > 1) for (k in (n - 1):1) y[k] <- max(y[k], y[k + 1] + sp) }
  list(y = y, hp = hp)
}
# the age-depth figure (draw_summary) with a column of date panels to its right; thin leader lines join each panel to its date on the curve
draw_summary_beside <- function(idx, Dt, dists, rngs, over, prob, title, ref_text, with_model, model_label, S) {
  col_x <- c(0.70, 0.985); strip <- 0.07; col_top <- 0.95; col_bot <- strip + 0.03
  par(fig = c(0, 0.64, strip, 1), new = FALSE)
  draw_summary(S$ages, Dt, S$f_depth, S$unit, prob, title, "", model_label = S$model_label, pb_range = S$pb_range, title_avail = par("din")[1] * 0.62)
  usr <- par("usr"); ux <- range(usr[1:2]); uy <- range(usr[3:4])
  nx <- function(x) grconvertX(x, "user", "ndc"); ny <- function(y) grconvertY(y, "user", "ndc")
  o <- idx[order(Dt$depth_cm[idx])]
  d <- Dt$depth_cm[o] / S$f_depth
  ax <- ifelse(is.na(Dt$cal_to[o]), Dt$age_used[o], Dt$cal_to[o]); ax <- pmin(pmax(ax, ux[1]), ux[2])
  vis <- d >= uy[1] & d <= uy[2]
  ay <- ny(pmin(pmax(d, uy[1]), uy[2])); axn <- nx(ax); rx <- nx(ux[2])
  pl <- place_panels(ay, col_top, col_bot)
  # leader lines: along the date's depth to the right edge of the plot, then to the panel (in the order of the depths, so they do not cross)
  par(fig = c(0, 1, 0, 1), new = TRUE, mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i"); plot(NA, xlim = c(0, 1), ylim = c(0, 1), axes = FALSE, xlab = "", ylab = "")
  for (k in seq_along(o)) {
    lc <- fcol(if (Dt$include[o[k]] == "Yes") "mid" else "bad", 0.8)
    if (!vis[k]) {   # this date's depth is beyond the depth axis range: its panel is joined to the nearest edge of the plot by an open circle
      segments(rx, ay[k], col_x[1], pl$y[k], col = lc, lwd = 0.7, lty = 3); points(rx, ay[k], pch = 1, cex = 0.7, col = lc, xpd = NA); next
    }
    segments(axn[k], ay[k], rx, ay[k], col = lc, lwd = 0.7, lty = 3)
    segments(rx, ay[k], col_x[1], pl$y[k], col = lc, lwd = 0.7, lty = 3)
    points(axn[k], ay[k], pch = 16, cex = 0.5, col = lc)
  }
  any_bad <- FALSE; any_over <- FALSE; any_best <- FALSE
  op <- par(cex = FIG$size * 0.62)
  for (k in seq_along(o)) {
    i <- o[k]
    par(fig = c(col_x, pl$y[k] - pl$hp / 2, pl$y[k] + pl$hp / 2), new = TRUE, mar = c(1.5, 0.5, 1.0, if (fig_axis_set("age")) 1.6 else 0.5))
    fl <- draw_one_date_panel(i, Dt, dists, rngs, if (with_model) over[[i]] else NULL, compact = TRUE)
    any_bad <- any_bad || fl$bad; any_over <- any_over || fl$over; any_best <- any_best || fl$best
  }
  par(op)
  par(fig = c(0, 1, 0, strip), new = TRUE, mar = c(0, 0, 0, 0)); plot.new()
  draw_panel_legend(any_bad, any_over, any_best, prob, model_label)
  note <- if (any(Dt$include[idx] != "Yes")) paste(PANEL_NOTE, sub("^.*?(Excluded dates are shown in)", "\\1", ref_text, perl = TRUE)) else PANEL_NOTE   # one footnote for the whole figure
  text(0.01, 0.28, note, adj = 0, cex = fig_fit(note, 0.75, par("pin")[1] * 0.98), xpd = TRUE)
  invisible(NULL)
}
# draws the panel figure(s) when Settings ask for them; returns the files written (character(0) when not asked for)
# summary = list(ages, model_label, pb_range, f_depth, unit) lets the panels also go beside the age-depth plot (Figure date panels layout)
make_date_panels <- function(folder, core, tag, Dt2, cr, prob, title, ref_text, model_label, model_kind, iss, info = NULL, ages = NULL, samples_fun = NULL, summary = NULL) {
  fig_ready()
  if (identical(FIG$panels, "none")) return(character())
  dists <- attr(cr, "dists"); rngs <- attr(cr, "ranges")
  if (is.null(dists) || all(vapply(dists, is.null, logical(1))))
    add_warning(iss, "Figure date panels: no calibrated distribution was available for any date, so the panels show the date ranges only.")
  with_model <- identical(FIG$panels, "one per date with model")
  over <- NULL
  if (with_model) {
    pm <- panel_model_info(Dt2, model_kind, prob, info = info, ages = ages, samples_fun = samples_fun)
    over <- pm$over
    if (pm$failed > 0) add_warning(iss, paste0("Figure date panels: the model's age at the depth of ", pm$failed, " included date(s) could not be obtained, so those panels show the date only."))
  }
  n <- nrow(Dt2); figs <- character()
  if (FIG$panel_layout %in% c("separate figure", "both")) {
    pages <- balanced_pages(seq_len(n), RGUI_PANELS_PER_PAGE); np <- length(pages)
    for (pg in seq_len(np)) {
      idx <- pages[[pg]]; cols <- if (length(idx) <= 2) 1 else 2; rows <- ceiling(length(idx) / cols)
      stem <- paste0(core, "_", tag, "_date_panels", if (np > 1) paste0("_p", pg))
      ttl <- paste0(title, if (np > 1) paste0(" (dates ", idx[1], "-", idx[length(idx)], " of ", n, ", file ", pg, " of ", np, ")"))
      figs <- c(figs, fig_save(folder, stem, function() draw_date_panels(idx, Dt2, dists, rngs, over, prob, ttl, ref_text, with_model, model_label), 9, 2.4 + 1.55 * rows, iss, inplace_legend = FALSE))
    }
  }
  if (FIG$panel_layout %in% c("beside the age-depth plot", "both")) {
    if (isTRUE(FIG$swap)) add_warning(iss, "Figure date panels layout: the panels beside the age-depth plot need depth on the vertical axis, so this layout was skipped because 'Figure age-depth axes' puts age on y. Use 'separate figure' or the default axes.")
    else if (is.null(summary)) add_warning(iss, "Figure date panels layout: this model has no age-depth figure to put the panels beside.") else {
      ord <- order(Dt2$depth_cm); pages <- balanced_pages(ord, RGUI_PANELS_BESIDE); np <- length(pages)
      for (pg in seq_len(np)) {
        idx <- pages[[pg]]
        stem <- paste0(core, "_", tag, "_age_depth_with_date_panels", if (np > 1) paste0("_p", pg))
        ttl <- paste0(sub(" - .*$", "", title), " - ", tag, " age-depth model with its dates", if (np > 1) paste0(" (group ", pg, " of ", np, ")"))
        figs <- c(figs, fig_save(folder, stem, function() draw_summary_beside(idx, Dt2, dists, rngs, over, prob, ttl, ref_text, with_model, model_label, summary), 14, max(7.2, min(13, 1.6 + 0.9 * length(idx))), iss, inplace_legend = FALSE))
      }
    }
  }
  figs
}

# ---------------------------------------------------------------- results workbook
style_header <- function(wb, sheet, ncols) {
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", fgFill = "#DDE7F3", border = "bottom", wrapText = TRUE, valign = "top"),
                     rows = 1, cols = seq_len(ncols), gridExpand = TRUE)
  openxlsx::freezePane(wb, sheet, firstRow = TRUE)
}
add_df_sheet <- function(wb, name, df, widths = NULL, wrap_cols = NULL) {
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, df)
  style_header(wb, name, ncol(df))
  if (is.null(widths)) openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = "auto") else openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = widths)
  if (!is.null(wrap_cols) && nrow(df) > 0)   # long text (for example the citations in Run_info) wraps inside its cell
    openxlsx::addStyle(wb, name, openxlsx::createStyle(wrapText = TRUE, valign = "top"), rows = 2:(nrow(df) + 1), cols = wrap_cols, gridExpand = TRUE, stack = TRUE)
}

# Dates_used sheet (shared by the model wrappers)
build_dates_used <- function(Dt2, S, unit, model, cc_codes = NULL) {
  Dt2$model_cc <- if (is.null(cc_codes)) ifelse(Dt2$is14c, ifelse(Dt2$curve_used %in% names(RGUI_BACON_CC), unname(RGUI_BACON_CC[Dt2$curve_used]), 4), 0) else cc_codes
  Dt2$in_model <- ifelse(Dt2$include == "Yes", "yes", "no (excluded)")
  data.frame(
    `Lab ID` = Dt2$lab, `Sheet row` = Dt2$xl_row, `In model` = Dt2$in_model, `Reason if excluded` = ifelse(is_blank(Dt2$reason), "", Dt2$reason),
    `Depth entered` = Dt2$depth_in, `Depth unit` = unit, `Thickness entered` = Dt2$thick_in, `Depth position` = sget(S, "Depth position"),
    `Depth used (cm, sample midpoint)` = round(Dt2$depth_cm, 4),
    `Age type entered` = Dt2$age_type, `Age entered` = Dt2$age_in, `Error entered` = Dt2$err_in, `d13C (per mil)` = Dt2$d13c_in,
    `Age passed to model` = round(Dt2$age_used, 3), `Error passed to model` = round(Dt2$err_used, 3), `Scale passed` = Dt2$scale_used,
    `Age basis used` = ifelse(is.na(Dt2$basis_used), "", Dt2$basis_used), `Age basis source` = ifelse(is.na(Dt2$basis_source), "", Dt2$basis_source),
    `Conversion applied` = Dt2$conversion,
    `Curve used` = ifelse(is.na(Dt2$curve_used), "none (calendar age)", Dt2$curve_used), `Curve source` = ifelse(is.na(Dt2$curve_source), "", Dt2$curve_source),
    `Curve code passed (cc)` = Dt2$model_cc,
    `Reservoir offset used (yr)` = Dt2$dR_used, `Reservoir offset SD used (yr)` = Dt2$dSD_used, `Offset source` = ifelse(is.na(Dt2$offset_source), "", Dt2$offset_source),
    `Material` = ifelse(is_blank(Dt2$material), "", Dt2$material), `Material detail` = ifelse(is_blank(Dt2$material_detail), "", Dt2$material_detail),
    `Calibrated range(s) (cal BP)` = Dt2$cal_ranges, `Share of probability in range (area)` = Dt2$area_txt,
    `Weighted mean age (cal BP)` = round(Dt2$wmean), `Range note` = Dt2$cal_note,
    check.names = FALSE, stringsAsFactors = FALSE)
}

GUIDE_BACON <- c(
  "DRAFT guide: how to read these results (Bacon). This text is a placeholder and will be rewritten and reviewed before release.",
  "Age_depth: for every output depth, Bacon gives the median age and a probability interval (the interval named in Run_info), all in cal BP = calendar years before AD 1950. A calendar-year label (C.E./B.C.E.) of the median is added for convenience.",
  "The interval is a model summary, not a measurement. It is wide where dates are sparse, imprecise or in conflict, and wider still where Bacon extrapolates beyond the dated depths.",
  "Dates_used: every row of the Dates sheet, including excluded ones, with the age scale conversion, the curve and reservoir offset actually used, and the calibrated range (best-effort, see its note column).",
  "Excluded dates are shown on the figure and listed in Dates_used but were not given to Bacon.",
  "Run_info records how to cite the model that ran, software versions, every option passed to Bacon (and where each value came from), the random seed, and every conversion. Keep it with the results.",
  "Bacon's own figure (a PDF in the bacon_files folder) is the field-standard presentation: dates as calibrated distributions, the chain behavior panel, the accumulation-rate and memory priors and posteriors. Look at the chain panel for signs of poor mixing before trusting a run.",
  "Not checked by this tool: whether the dates are suitable for the question, whether a reservoir offset is correct, or whether the model fits the stratigraphy. Those are scientific judgments."
)

build_results_workbook <- function(path, ri, ages_out, dates_out, warnings, dsum = NULL, dsum_notes = NULL, guide = GUIDE_BACON, extra = NULL, ages_name = "Age_depth", dates_name = "Dates_used") {
  wb <- openxlsx::createWorkbook()
  add_df_sheet(wb, "Run_info", ri, widths = c(22, 34, 70, 60), wrap_cols = 3:4)
  if (!is.null(dsum)) {
    wd <- c(14, 11, if (ncol(dsum) == 11) 11, 18, 18, 24, 14, 16, 30, 9, 60)
    add_df_sheet(wb, "Date_summary", dsum, widths = if (length(wd) == ncol(dsum)) wd else NULL)
    r0 <- nrow(dsum) + 3
    openxlsx::writeData(wb, "Date_summary", data.frame(x = dsum_notes), startRow = r0, colNames = FALSE)
    openxlsx::addStyle(wb, "Date_summary", openxlsx::createStyle(textDecoration = "italic", fontSize = 9), rows = r0:(r0 + length(dsum_notes) - 1), cols = 1, gridExpand = TRUE)
  }
  add_df_sheet(wb, ages_name, ages_out)
  add_df_sheet(wb, dates_name, dates_out)
  for (nm in names(extra)) add_df_sheet(wb, nm, extra[[nm]])
  add_df_sheet(wb, "Warnings", data.frame(Warning = if (length(warnings)) unique(warnings) else "none", stringsAsFactors = FALSE), widths = 140)
  add_df_sheet(wb, "Guide_draft", data.frame(Text = guide, stringsAsFactors = FALSE), widths = 140)
  openxlsx::addStyle(wb, "Guide_draft", openxlsx::createStyle(wrapText = TRUE, valign = "top"), rows = 2:(length(guide) + 1), cols = 1, gridExpand = TRUE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  rgui_clean_xlsx(path)   # drops references to drawing parts that openxlsx does not write
  invisible(path)
}

# a folder path Bacon can use: plain ASCII, no spaces (known risk for its compiled code on Windows)
safe_bacon_dir <- function(preferred, log_fun) {
  dir.create(preferred, recursive = TRUE, showWarnings = FALSE)
  p <- normalizePath(preferred, winslash = "/", mustWork = FALSE)
  risky <- function(x) grepl("[^A-Za-z0-9_./:-]", x)
  if (!risky(p)) return(p)
  if (.Platform$OS.type == "windows") {
    sp <- tryCatch(gsub("\\\\", "/", utils::shortPathName(p)), error = function(e) p)
    if (!risky(sp)) { log_fun(paste0("Note: the results folder path contains spaces or special characters; using the short path ", sp, " for Bacon.\n")); return(sp) }
    alt <- file.path(Sys.getenv("PUBLIC", unset = ""), "RGUI_bacon_work")
    if (nzchar(Sys.getenv("PUBLIC", unset = "")) && !risky(alt)) {
      dir.create(alt, recursive = TRUE, showWarnings = FALSE)
      if (dir.exists(alt)) { log_fun(paste0("Note: using ", alt, " as Bacon's working folder (the results folder path has spaces or special characters); Bacon's files are copied back afterwards.\n")); return(alt) }
    }
  }
  log_fun("WARNING: the results folder path contains spaces or special characters and no safer location was found; Bacon may fail. If it does, move the workbook to a simple folder such as C:/Radiocarbon.\n")
  p
}

# ---------------------------------------------------------------- the run
# hooks (for testing only): bacon = function replacing rbacon::Bacon; calibrate = function replacing the rice call;
#                           skip_packages = TRUE to skip the package check
run_bacon <- function(wb_path, outdir = NULL, hooks = list()) {
  LOG <- character()
  log_fun <- function(txt) { cat(txt); LOG <<- c(LOG, txt) }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  t0 <- Sys.time()
  wb_path <- normalizePath(wb_path, winslash = "/", mustWork = FALSE)
  if (is.null(outdir)) outdir <- file.path(dirname(wb_path), "Results")
  log_fun(paste0("== Bacon run == ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\nWorkbook: ", wb_path, "\n"))

  iss <- new_issues()
  ctx <- load_context(wb_path, "Run Bacon", iss)
  if (!is.null(ctx) && !is.null(ctx$Dt) && !length(iss$errors)) bp <- bacon_prepare(ctx, iss, ctx$rd) else bp <- NULL
  ok <- report_issues(iss, log_fun)
  if (!ok || is.null(bp)) {
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    pf <- file.path(outdir, paste0(tools::file_path_sans_ext(basename(wb_path)), "_PROBLEMS_", stamp, ".txt"))
    try(writeLines(LOG, pf), silent = TRUE)
    log_fun(paste0("\nNothing was run. The list above was saved to: ", pf, "\n"))
    return(list(ok = FALSE, folder = NULL))
  }
  S <- ctx$S; Dt <- ctx$Dt; f <- ctx$depth_factor; unit <- ctx$depth_unit
  n_early_warnings <- length(unique(iss$warnings))
  core <- sget(S, "Core ID"); core_name <- sget(S, "Core name")

  if (!isTRUE(hooks$skip_packages)) {
    miss <- rgui_ensure_packages(c("openxlsx", "rice", "rintcal", "rbacon"), log_fun)
    if (length(miss)) {
      log_fun(paste0("\nThese R packages are missing and could not be installed automatically: ", paste(miss, collapse = ", "),
                     "\nInstall them (see the installation guide) or send this log to the person helping you.\n"))
      return(list(ok = FALSE, folder = NULL))
    }
  }

  folder <- file.path(outdir, paste0(core, "_Bacon_", stamp))
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  folder <- normalizePath(folder, winslash = "/")
  file.copy(wb_path, file.path(folder, paste0("input_copy_", basename(wb_path))), overwrite = TRUE)
  log_path <- file.path(folder, "run_log.txt")
  writeLines(LOG, log_path)
  logcon <- file(log_path, open = "at")
  sink(logcon, split = TRUE)
  on.exit({ try(sink(), silent = TRUE); try(close(logcon), silent = TRUE) }, add = TRUE)
  log_fun <- function(txt) cat(txt)   # from here on the sink writes the console text to run_log.txt as well
  log_fun(paste0("Results folder: ", folder, "\n"))

  # Bacon input file
  workdir <- safe_bacon_dir(file.path(folder, "bacon_files"), log_fun)
  coredir <- paste0(workdir, "/")
  dir.create(file.path(workdir, core), recursive = TRUE, showWarnings = FALSE)
  csv <- file.path(workdir, core, paste0(core, ".csv"))
  d <- bp$dets
  fm <- function(x) vapply(x, function(v) format(v, digits = 12, scientific = FALSE, trim = TRUE), character(1))
  txt <- c(paste(names(d), collapse = ","),
           apply(cbind(d$labID, fm(d$age), fm(d$error), fm(d$depth), fm(d$cc), fm(d$dR), fm(d$dSTD)), 1, paste, collapse = ","))
  writeLines(txt, csv)
  log_fun(paste0("Wrote Bacon input file with ", nrow(d), " dates: ", csv, "\n"))

  # call Bacon
  a <- bp$args
  call_args <- c(list(core = core, coredir = coredir, prob = bp$prob, d.min = bp$dmin, d.max = bp$dmax, d.by = bp$dby,
                      cc = 1, cc1 = "IntCal20", cc2 = "Marine20", cc3 = "SHCal20", postbomb = bp$pbcode,
                      ask = FALSE, suggest = FALSE, accept.suggestions = FALSE, remember = FALSE, plot.pdf = TRUE, rotate.axes = TRUE, verbose = TRUE),
                 a)
  if (!is.na(bp$custom)) call_args$cc4 <- rintcal_curve_file(bp$custom)
  if (length(bp$hiatus)) call_args$hiatus.depths <- bp$hiatus
  if (length(bp$boundary)) call_args$boundary <- bp$boundary
  if (length(bp$slump)) call_args$slump <- bp$slump
  bacon_fun <- hooks$bacon %||% rbacon::Bacon
  nat_allowed <- if (is.null(hooks$bacon)) tryCatch(names(formals(rbacon::agedepth)), error = function(e) character()) else NULL
  nat <- fig_native_args(nat_allowed)
  nat <- nat[setdiff(names(nat), names(call_args))]
  if (length(nat)) call_args <- c(call_args, nat)
  log_fun("Running Bacon (this can take from seconds to many minutes)...\n")
  info <- tryCatch(
    withCallingHandlers(do.call(bacon_fun, call_args),
                        message = function(m) { cat(conditionMessage(m)); invokeRestart("muffleMessage") },
                        warning = function(w) { cat("R warning: ", conditionMessage(w), "\n", sep = ""); invokeRestart("muffleWarning") }),
    error = function(e) { cat("\nBACON STOPPED WITH AN ERROR:\n  ", conditionMessage(e), "\n", sep = "")
      if (grepl("non-NA|NA/NaN/Inf", conditionMessage(e))) cat("  Hint: this usually means the sampler never moved (look for 'ratio 0.000000' in the twalk line above). If the same data ran before, this is bad luck with the random starting values: run again, or give a different seed in Model_options (row 'seed').\n")
      NULL })
  try(grDevices::graphics.off(), silent = TRUE)
  if (is.null(info)) {
    log_fun(paste0("\nThe run did not finish. See run_log.txt in ", folder, ".\n"))
    return(list(ok = FALSE, folder = folder))
  }

  # read the age-depth table Bacon wrote
  agef <- paste0(info$prefix, "_ages.txt")
  if (!file.exists(agef)) agef <- list.files(workdir, pattern = "_ages\\.txt$", recursive = TRUE, full.names = TRUE)[1]
  if (is.na(agef) || !file.exists(agef)) {
    log_fun("\nBacon finished but its age table (_ages.txt) was not found, so no results workbook can be built.\n")
    return(list(ok = FALSE, folder = folder))
  }
  ages <- utils::read.table(agef, header = TRUE, sep = "\t", stringsAsFactors = FALSE)
  ages <- ages[, 1:5]
  names(ages) <- c("depth_cm", "min", "max", "median", "mean")
  log_fun(paste0("Read ", nrow(ages), " output depths from ", agef, "\n"))
  # Bacon removes a Slump from its model: its age table counts depth with the slump's thickness taken out below it (the dates are shifted the
  # same way; Bacon's log shows them at the shifted depths). The slump itself appears as several rows at one depth, all with the same ages.
  # Here the table is converted back to the depth scale of the workbook: rows below a slump move down by its thickness, and each slump
  # block becomes two rows (its top and its bottom, same ages). Bacon's own file in bacon_files is unchanged.
  n_bacon_rows <- nrow(ages); slump_note <- ""; slump_scale <- "none"; slump_evidence <- ""
  if (length(bp$slump) >= 2 && n_bacon_rows > 1) {
    # Which depth scale is Bacon's table on? The rbacon versions up to the slump fix write the table with the slump taken out (several rows at one depth with
    # identical ages, and the table ends short of the requested maximum). A corrected rbacon is expected to write workbook depths. Rather than assume one
    # or the other, the table is tested: repeated slump rows -> old scale; table reaches the requested maximum without repeated rows -> workbook scale.
    dc0 <- ages$depth_cm; am0 <- as.matrix(ages[, c("min", "max", "median", "mean")])
    sp0 <- matrix(bp$slump, ncol = 2, byrow = TRUE); sp0 <- sp0[order(sp0[, 1]), , drop = FALSE]; thick_all <- sum(sp0[, 2] - sp0[, 1])
    # (1) a corrected rbacon (4.0.1 from GitHub, 2026-10) writes your depths: every row inside the slump (and a row just below its top and bottom)
    #     carries the same ages. On the old scale the rows at those depths are ordinary sediment with ages that differ from row to row.
    flat <- vapply(seq_len(nrow(sp0)), function(i) {
      cand <- which(dc0 >= sp0[i, 1] - 1e-3); if (!length(cand)) return(NA)
      inner <- which(dc0 > sp0[i, 1] + 1e-3 & dc0 < sp0[i, 2] - 1e-3); if (!length(inner)) return(NA)
      all(abs(sweep(am0[inner, , drop = FALSE], 2, am0[cand[1], ])) == 0) }, logical(1))
    # (2) the old table repeats the slump's depth exactly (several rows at one depth, identical ages)
    dup_exact <- any(abs(diff(dc0)) <= 1e-9 & rowSums(abs(diff(am0))) == 0)
    ends_max <- max(dc0) >= bp$dmax - bp$dby * 0.999 - 1e-3
    slump_scale <- if (any(flat %in% TRUE) && !any(flat %in% FALSE)) "workbook"
                   else if (any(flat %in% FALSE)) { if (any(flat %in% TRUE)) "unknown" else "shortened" }
                   else if (dup_exact) "shortened" else if (ends_max) "workbook" else "unknown"
    slump_evidence <- paste0("rows inside the slump with identical ages: ", if (any(flat %in% TRUE)) "yes" else if (any(flat %in% FALSE)) "no, they differ" else "none to compare", "; the same depth repeated exactly: ", if (dup_exact) "yes" else "no", "; table's last depth ", fmt_cm(max(dc0)), " cm vs requested maximum ", fmt_cm(bp$dmax), " cm (total slump thickness ", fmt_cm(thick_all), " cm) -> ", switch(slump_scale, shortened = "table counts depth with the slump removed", workbook = "table is already in workbook depths", unknown = "could not tell"))
    log_fun(paste0("Slump check: ", slump_evidence, ".\n"))
    if (slump_scale == "unknown") add_warning(iss, paste0("Slump: could not tell which depth scale Bacon's age table is on (", slump_evidence, "). The table is reported exactly as Bacon wrote it, with no depth conversion; check the depths below the slump before using them, and please report this."))
    if (slump_scale == "workbook") {   # the slump block (identical ages) is shown as two rows, its top and its bottom, as for the old scale
      keep0 <- rep(TRUE, length(dc0)); nblk <- 0L
      for (i in seq_len(nrow(sp0))) {
        cand <- which(dc0 >= sp0[i, 1] - 1e-3 & dc0 <= sp0[i, 2] + 1e-3)
        if (length(cand) < 2) next
        same <- cand[rowSums(abs(sweep(am0[cand, , drop = FALSE], 2, am0[cand[1], ]))) == 0]
        if (length(same) >= 2) { ages$depth_cm[same[1]] <- sp0[i, 1]; ages$depth_cm[same[length(same)]] <- sp0[i, 2]; keep0[same[-c(1, length(same))]] <- FALSE; nblk <- nblk + 1L }
      }
      if (any(!keep0)) { ages <- ages[keep0, , drop = FALSE]; rownames(ages) <- NULL }
      slump_note <- paste0("Bacon's age table (rbacon ", tryCatch(as.character(utils::packageVersion("rbacon")), error = function(e) "?"), ") is already on your depth scale: ", n_bacon_rows - nrow(ages), " rows inside the slump (", paste0(fmt_cm(sp0[, 1]), " to ", fmt_cm(sp0[, 2]), " cm", collapse = "; "), ") carry the same ages and are shown as two rows (its top and its bottom). No depth conversion was needed. Bacon's file in bacon_files is unchanged.")
      log_fun(paste0("Slump: Bacon's age table is already in workbook depths (", n_bacon_rows, " rows in Bacon's file, ", nrow(ages), " in Age_depth after showing each slump as its top and bottom rows).\n"))
    }
  }
  if (identical(slump_scale, "shortened")) {
    sp <- matrix(bp$slump, ncol = 2, byrow = TRUE); sp <- sp[order(sp[, 1]), , drop = FALSE]
    thick_i <- sp[, 2] - sp[, 1]; ctop <- sp[, 1] - c(0, cumsum(thick_i))[seq_len(nrow(sp))]   # slump tops on Bacon's shortened depth scale
    dc <- ages$depth_cm; add <- numeric(length(dc)); blk <- rep(0L, length(dc))
    for (i in seq_len(nrow(sp))) {
      inb <- abs(dc - ctop[i]) <= 1e-3; below <- dc > ctop[i] + 1e-3
      add[below] <- add[below] + thick_i[i]; blk[inb] <- i
    }
    ages$depth_cm <- dc + add; keep <- rep(TRUE, length(dc))
    for (i in seq_len(nrow(sp))) {
      ix <- which(blk == i)
      if (length(ix) >= 2) { ages$depth_cm[ix[1]] <- sp[i, 1]; ages$depth_cm[ix[length(ix)]] <- sp[i, 2]; keep[ix[-c(1, length(ix))]] <- FALSE }
      else if (length(ix) == 1) ages$depth_cm[ix] <- sp[i, 1]
    }
    ages <- ages[keep, , drop = FALSE]; rownames(ages) <- NULL
    slump_note <- paste0("Bacon's age table counts depth with the slump (", paste0(fmt_cm(sp[, 1]), " to ", fmt_cm(sp[, 2]), " cm", collapse = "; "), ") removed. The tool converted it back to your depth scale: rows below the slump moved down by ", paste(fmt_cm(thick_i), collapse = " and "), " cm, and the slump appears as two rows (its top and bottom) with the same ages. Bacon's file in bacon_files is unchanged.")
    log_fun(paste0("Slump: Bacon's age table was converted back to the workbook's depth scale (", n_bacon_rows, " rows in Bacon's file, ", nrow(ages), " in Age_depth).\n"))
  }
  # rows outside the output depth range you asked for (Bacon writes the slump rows even when the slump lies below the requested maximum) are not part of the result
  n_outside <- 0L
  if (nrow(ages) > 1) {
    out_rng <- ages$depth_cm > bp$dmax + 1e-3 | ages$depth_cm < bp$dmin - 1e-3
    if (any(out_rng) && any(!out_rng)) { n_outside <- sum(out_rng); ages <- ages[!out_rng, , drop = FALSE]; rownames(ages) <- NULL
      log_fun(paste0("Note: ", n_outside, " row(s) of Bacon's age table lie outside the output depth range you set (", fmt_cm(bp$dmin), " to ", fmt_cm(bp$dmax), " cm) and were left out of Age_depth.\n")) }
  }
  # any other repeated row (same depth and identical ages) is dropped; a short end is reported, never filled in
  rep_depths <- numeric(0)
  if (nrow(ages) > 1) {
    same <- c(FALSE, abs(diff(ages$depth_cm)) <= 1e-3 & rowSums(abs(diff(as.matrix(ages[, c("min", "max", "median", "mean")])))) == 0)
    if (any(same)) { rep_depths <- unique(round(ages$depth_cm[same])); ages <- ages[!same, , drop = FALSE]; rownames(ages) <- NULL }
  }
  n_dups <- length(rep_depths)
  if (n_dups > 0)
    add_warning(iss, paste0("Bacon's own age table repeats a depth with identical ages (", paste(fmt_cm(rep_depths), collapse = ", "), " cm). The tool kept one row of each; Bacon's file (", basename(agef), " in bacon_files) is unchanged."))
  last_depth <- max(ages$depth_cm)
  if (last_depth < bp$dmax - 1)
    add_warning(iss, paste0("Bacon's own age table ends at ", fmt_cm(last_depth), " cm, short of the requested output depth maximum (", fmt_cm(bp$dmax), " cm), so the model line in the figures and the Age_depth table stop there. The tool does not fill in ages beyond what Bacon wrote."))

  # copy Bacon's files back if they were run in an alternative folder
  if (!identical(normalizePath(workdir, winslash = "/"), file.path(folder, "bacon_files"))) {
    dir.create(file.path(folder, "bacon_files"), showWarnings = FALSE)
    file.copy(file.path(workdir, core), file.path(folder, "bacon_files"), recursive = TRUE, overwrite = TRUE)
  }

  # dates table with calibrated ranges
  cr <- cal_range_table(Dt, bp$prob, bp$pbcode, hooks$calibrate %||% default_calibrate, log_fun, normal = identical(bp$errmodel, "Normal"))
  for (i in which(grepl("^could not be calibrated", cr$cal_note)))
    add_warning(iss, paste0("Dates row ", Dt$xl_row[i], " (", Dt$lab[i], "): calibrated range not shown. ", cr$cal_note[i]))
  rngs <- attr(cr, "ranges")
  Dt2 <- cbind(Dt, cr)
  dsum <- build_date_summary(Dt2, rngs, bp$prob)
  rice_ver <- tryCatch(as.character(utils::packageVersion("rice")), error = function(e) "(version not available)")
  dsum_notes <- DATE_SUMMARY_FOOTNOTES(bp$prob, bp$curves_used, rice_ver, bp$errmodel)
  pblab <- sprintf("%d%%", round(100 * bp$prob))
  dates_out <- build_dates_used(Dt2, S, unit, "Bacon")

  ages_out <- data.frame(
    `Depth (cm)` = ages$depth_cm,
    check.names = FALSE, stringsAsFactors = FALSE)
  ages_out[[paste0("Min (", pblab, ") cal BP")]] <- ages$min
  ages_out[["Median cal BP"]] <- ages$median
  ages_out[[paste0("Max (", pblab, ") cal BP")]] <- ages$max
  ages_out[["Mean cal BP"]] <- ages$mean
  ages_out[["Median as C.E./B.C.E."]] <- cal_bp_label(ages$median)

  # Bacon's own diagnostics (from its _summary.txt): copied into Run_info, with warnings when it flags a problem
  diag_lines <- character()
  sumf <- paste0(info$prefix, "_summary.txt")
  if (file.exists(sumf)) {
    sl <- trimws(readLines(sumf, warn = FALSE))
    stop_at <- grep("^Details:", sl)[1]
    if (!is.na(stop_at)) sl <- sl[seq_len(stop_at - 1)]
    diag_lines <- sl[nzchar(sl)]
    ess <- suppressWarnings(as.numeric(sub(".*\\(ESS\\)\\s+([0-9.]+).*", "\\1", grep("\\(ESS\\)", diag_lines, value = TRUE)[1])))
    dz <- suppressWarnings(as.numeric(sub(".*drift \\(z\\)\\s+(-?[0-9.]+).*", "\\1", grep("drift \\(z\\)", diag_lines, value = TRUE)[1])))
    if (!is.na(ess) && ess < 200) add_warning(iss, paste0("MCMC effective sample size is ", ess, " (Bacon suggests more than 200): the run may not be reliable. Try a larger ssize in Model_options."))
    if (!is.na(dz) && abs(dz) > 1.96) add_warning(iss, paste0("MCMC drift statistic z = ", dz, " (Bacon suggests below 1.96): the chain may not have settled. Try a larger ssize."))
    ov <- grep("of the dates .* overlap", diag_lines, value = TRUE)[1]
    if (!is.na(ov)) { pc <- suppressWarnings(as.numeric(sub("^([0-9.]+)%.*", "\\1", ov))); if (!is.na(pc) && pc < 100) add_warning(iss, paste0("Bacon reports: ", ov, ". Check Dates_used for dates that conflict with the model.")) }
  } else add_warning(iss, "Bacon's summary file (_summary.txt) was not found, so its MCMC diagnostics are not in Run_info.")

  # figures
  fig_title <- paste0(if (is.na(core_name)) core else core_name, " - Bacon age-depth model")
  ref_text <- paste0("cal BP = calendar years before AD 1950. Excluded dates are shown in ", fig_bad_name(), " and were not used by the model.")
  ages_for_plot <- ages
  figs <- character()
  fig_err <- NULL
  figs <- fig_save(folder, paste0(core, "_Bacon_age_depth_summary"), function() { draw_summary(ages_for_plot, Dt2, 1, "cm", bp$prob, fig_title, ref_text) }, 10, 6.5, iss, inplace_legend = TRUE)
  pfigs <- make_date_panels(folder, core, "Bacon", Dt2, cr, bp$prob, paste0(if (is.na(core_name)) core else core_name, " - Bacon dates, one panel per date"), ref_text, "Bacon model", "samples",
                            iss, info = info, samples_fun = hooks$age_samples %||% panel_ages_default,
                            summary = list(ages = ages_for_plot, f_depth = 1, unit = "cm", model_label = "Bacon median", pb_range = NULL))
  native_pdf <- list.files(file.path(folder, "bacon_files"), pattern = "\\.pdf$", recursive = TRUE, full.names = TRUE)

  # Run_info
  vers <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not available")
  rows <- list()
  ri <- function(sec, item, val, note = "") rows[[length(rows) + 1]] <<- data.frame(Section = sec, Item = item, Value = as.character(val), Note = note, stringsAsFactors = FALSE)
  ri("Run", "Model", "Bacon (rbacon)"); ri("Run", "Started", format(t0, "%Y-%m-%d %H:%M:%S %Z"))
  ri("Run", "Duration (minutes)", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2))
  ri("Run", "Workbook", basename(wb_path), "a copy is saved in this folder"); ri("Run", "Workbook schema", sget(S, "Schema version"))
  ri("Run", "Core ID", core); ri("Run", "Core name", ifelse(is.na(core_name), "", core_name))
  rows <- c(rows, cite_info_list("bacon"))   # how to cite: only the model that ran
  ri("Software", "R", R.version.string); ri("Software", "Platform", R.version$platform)
  rows <- c(rows, fig_run_info_list())   # the figure settings actually used
  ri("Software", "rbacon", vers("rbacon")); ri("Software", "rice", vers("rice")); ri("Software", "rintcal", vers("rintcal")); ri("Software", "openxlsx", vers("openxlsx"))
  ri("Software", "GUIsmores wrapper", "version 0.1.0 (Bacon)")
  ri("Time scales", "Reference year for BP", "1950 C.E.", "14C BP and cal BP are years before AD 1950; B.C.E./C.E. and BP are different scales and are never treated as equal")
  ri("Time scales", "B.C.E. convention", "no year 0", "cal BP = 1949 + B.C.E. number; cal BP = 1950 - C.E. year; cal BP = b2k - 50")
  nconv <- sum(Dt$conversion != "none"); ri("Time scales", "Dates converted by the tool", nconv, "see 'Conversion applied' in Dates_used")
  ri("Depths", "Depth unit entered", unit); ri("Depths", "Depth position entered", sget(S, "Depth position"), "converted to the sample midpoint in cm (see Dates_used)")
  ri("Depths", "Age model output depth minimum (cm)", fmt_num(bp$dmin), bp$src[["dmin"]]); ri("Depths", "Age model output depth maximum (cm)", fmt_num(bp$dmax), bp$src[["dmax"]])
  ri("Depths", "Age model output depth step (cm)", fmt_num(info$d.by %||% bp$dby), if (!is.null(info$d.by) && abs(info$d.by - bp$dby) > 1e-9) paste0("Bacon changed the step from ", fmt_num(bp$dby), " (it must be smaller than thick)") else bp$src[["dby"]])
  if (identical(slump_scale, "shortened") && nzchar(slump_note)) ri("Depths", "Slump depth conversion", "applied", slump_note)
  else if (!identical(slump_scale, "none")) ri("Depths", "Slump depth conversion", if (identical(slump_scale, "workbook")) "not needed" else "not applied", paste0(if (nzchar(slump_note)) paste0(slump_note, " ") else "", "Slump check: ", slump_evidence, "."))
  ri("Depths", "Output depths in table", nrow(ages), paste0("last depth ", fmt_cm(max(ages$depth_cm)), " cm", if (nzchar(slump_note)) paste0("; ", nrow(ages), " rows here, ", n_bacon_rows, " in Bacon's file (slump rows combined, see Slump depth conversion)") else if (n_dups > 0) "; repeated rows in Bacon's file were dropped" else if (n_outside > 0) paste0("; ", n_outside, " row(s) of Bacon's table outside the output depth range were left out") else "", if (max(ages$depth_cm) < bp$dmax - 1) "; ends short of the requested maximum (see Warnings)" else ""))
  ri("Calibration", "Default curve (Settings)", sget(S, "Default calibration curve")); ri("Calibration", "Curves actually used", paste(bp$curves_used, collapse = ", "))
  if (!is.na(bp$custom)) ri("Calibration", "Custom curve slot (cc4)", bp$custom, paste0("Bacon's engine reads this curve from rintcal's file ", rintcal_curve_file(bp$custom), " (curve code 4 in the Bacon input file)"))
  ri("Calibration", "Post-bomb curve", bp$pbname, if (bp$pbcode > 0) paste0("passed to Bacon as postbomb = ", bp$pbcode) else "")
  ri("Calibration", "Default reservoir offset (yr)", sget(S, "Default reservoir offset (yr)"), "subtracted from the 14C age (same convention as delta.R in Bacon and rice)")
  ri("Calibration", "Default reservoir offset SD (yr)", sget(S, "Default reservoir offset SD (yr)"))
  ri("Calibration", "14C age basis (Settings)", sget(S, "14C age basis"), "conventional = used as entered; measured = corrected for d13C to -25 per mil by the tool (per-date overrides in Dates_used)")
  meas <- !is.na(Dt$basis_used) & Dt$basis_used == "measured"
  ri("Calibration", "14C ages corrected for d13C by the tool", sum(meas), paste(Dt$lab[meas], collapse = ", "))
  ri("Calibration", "Interval probability", bp$prob)
  ri("Calibration", "Date summary error model", bp$errmodel, "Only the Date_summary table; Bacon always fits with its Student-t (a=3, b=4)")
  ri("Dates", "Dates in workbook", nrow(Dt)); ri("Dates", "Dates given to Bacon", nrow(bp$dets)); ri("Dates", "Dates excluded", sum(Dt$include == "No"), paste(Dt$lab[Dt$include == "No"], collapse = ", "))
  fl <- function(x) if (length(x)) paste(fmt_num(x), collapse = ", ") else "none"
  ri("Structure", "Hiatus depths (cm)", fl(bp$hiatus)); ri("Structure", "Boundary depths (cm)", fl(bp$boundary))
  ri("Structure", "Slump (cm, top-bottom pairs)", fl(bp$slump))
  for (i in seq_len(nrow(bp$used))) {
    u <- bp$used[i, ]
    ri("Bacon options", u$parameter, fmt_num(u$value_passed), paste0(u$source, if (!is.na(u$entered_value)) paste0("; entered: ", u$entered_value, " ", ifelse(is.na(u$entered_unit), "", u$entered_unit)) else "", if (nzchar(u$unit_passed)) paste0("; unit passed: ", u$unit_passed) else ""))
  }
  ri("Bacon options", "Bacon prompts and suggestions", "off", "ask = FALSE, suggest = FALSE, accept.suggestions = FALSE: no value was changed automatically")
  ri("Bacon options", "remember", "FALSE", "settings from earlier runs are not reused")
  ri("Bacon options", "rotate.axes", "TRUE", paste0("passed to rbacon: its own figures have depth on the vertical axis, 0 at the top, deeper downward (standing figure rule). The summary figure written by this tool follows Settings 'Figure age-depth axes': ", if (isTRUE(FIG$swap)) "age on y, depth on x (swapped)" else "depth on y, age on x"))
  if (!is.null(info$K)) ri("Bacon result", "Number of model sections (K)", info$K)
  if (!is.null(info$thick)) ri("Bacon result", "Section thickness used (cm)", fmt_num(info$thick))
  for (dl in diag_lines) ri("Bacon diagnostics", "(from Bacon's _summary.txt)", dl)
  ri("Files", "Native Bacon figure(s)", paste(basename(native_pdf), collapse = ", "), "in the bacon_files folder")
  ri("Files", "Summary figure", paste(basename(figs), collapse = ", "))
  ri("Files", "Date panel figure(s)", rgui_panel_files_text(pfigs, S), "Settings: Figure date panels")
  ri("Reproducibility", "Seed", a$seed, "same seed + same inputs + same software versions is intended to repeat the run; this has not been verified for the C++ part")
  ri("Warnings", "Number of warnings", length(unique(iss$warnings)), "see the Warnings sheet")
  ri_df <- do.call(rbind, rows)

  xl <- file.path(folder, paste0(core, "_Bacon_results.xlsx"))
  res <- tryCatch({ build_results_workbook(xl, ri_df, ages_out, dates_out, iss$warnings, dsum, dsum_notes); TRUE },
                  error = function(e) { log_fun(paste0("The results workbook could not be written: ", conditionMessage(e), "\n")); FALSE })
  write.csv(ages_out, file.path(folder, paste0(core, "_Bacon_age_depth.csv")), row.names = FALSE)
  late <- setdiff(unique(iss$warnings), unique(iss$warnings)[seq_len(n_early_warnings)])
  if (length(late)) { log_fun("\nWARNINGS FROM THE RUN (also in the Warnings sheet):\n"); for (w in late) log_fun(paste0("  - ", w, "\n")) }
  log_fun(paste0("\nDONE. Results folder:\n  ", folder, "\n  Results workbook: ", basename(xl), if (!res) " (FAILED)" else "", "\n  Figures: ", paste(basename(c(figs, pfigs, native_pdf)), collapse = ", "), "\n"))
  invisible(list(ok = res, folder = folder, workbook = xl, figures = c(figs, pfigs), info = info))
}
