# GUIsmores - coffee wrapper, v0 (first draft)
# coffee (Blaauw, Christen, Aquino Lopez) has two models that this tool runs:
#   coffee (strat) : dates / undated levels / exact and normal gaps in stratigraphic order (sheet Strat)  -> coffee::strat
#   coffee (rings) : a tree with radiocarbon dates at known ring spacing, wiggle-matched (sheet Rings) -> coffee::rings
# Reads the input workbook (see rgui_common.R), writes the standard results folder. Nothing is guessed: every value passed to coffee is
# written to the Run_info sheet.
# Written against the coffee 0.4.3 source. NOT yet run on the real packages (rice and rintcal are not installed in the development
# sandbox; the code was exercised against coffee's own code with stand-in rice/rintcal packages, which check the mechanics, not the calibration).

COFFEE_STRAT_OPTS <- list(
  its      = list(kind = "count", default = 50000, note = "MCMC iterations (package default 50000)"),
  burnin   = list(kind = "count", default = 100,   note = "stored iterations removed at the start (package default 100)"),
  thinning = list(kind = "count", default = NA,    note = "keep one stored iteration in every 'thinning' (blank = coffee works it out from the chain's autocorrelation)"),
  seed     = list(kind = "count", default = NA,    note = "random seed (blank = generated and recorded)")
)
COFFEE_RINGS_OPTS <- list(
  age.steps = list(kind = "years", default = 1,    note = "calendar-year step of the grid on which the match is calculated (package default 1 yr)"),
  cutoff    = list(kind = "plain", default = 1e-6, note = "probabilities below this are dropped from the result (package default 0.000001)"),
  times     = list(kind = "plain", default = 3,    note = "how many standard deviations around the dates the calibration curve is searched (package default 3)")
)
COFFEE_CC <- c(IntCal20 = 1, Marine20 = 2, SHCal20 = 3)   # the curves the wrapper can pass to coffee today (coffee's own codes)
STRAT_REQUIRED <- c("Lab ID", "Position", "Row type", "Include in model")
STRAT_TYPES    <- c("Date", "Undated level", "Gap (exact)", "Gap (normal)")
GAP_TYPES      <- c("Gap (exact)", "Gap (normal)")   # coffee cc 11 (length known exactly) and cc 12 (length normally distributed: mean in Age, SD in Error)
RINGS_REQUIRED <- c("Lab ID", "Ring number", "Age type", "Age", "Error", "Include in model")
COFFEE_BAD_ID  <- "[,\"'#]"   # characters that break coffee's csv reader (comma, quotes, and # which read.table treats as a comment)

# ---------------------------------------------------------------- age conversion shared by Strat and Rings
# returns age (14C BP or cal BP), error, scale and a text describing the conversion
coffee_convert_age <- function(type, a, e) {
  if (type == "14C BP") return(list(age = a, err = e, scale = "14C BP", conv = "none"))
  if (type == "F14C") { ag <- -RGUI_LAMBDA * log(a); return(list(age = ag, err = RGUI_LAMBDA * e / a, scale = "14C BP",
      conv = paste0("entered ", fmt_num(a), " F14C, used ", fmt_num(round(ag, 1)), " 14C BP (-8033 ln F14C; error = 8033 x error / F14C)"))) }
  if (type == "pMC") { fr <- a / 100; ag <- -RGUI_LAMBDA * log(fr); return(list(age = ag, err = RGUI_LAMBDA * (e / 100) / fr, scale = "14C BP",
      conv = paste0("entered ", fmt_num(a), " pMC, used ", fmt_num(round(ag, 1)), " 14C BP (F14C = pMC/100)"))) }
  ag <- to_cal_bp(type, a)
  list(age = ag, err = e, scale = "cal BP", conv = if (type == "cal BP") "none" else paste0("entered ", fmt_num(a), " ", type, ", used ", fmt_num(ag), " cal BP"))
}

# opens the workbook for coffee (the Dates sheet is not needed); returns list(S, sheets, rd) or NULL
coffee_open <- function(path, iss, sheet_needed) {
  if (!file.exists(path)) { iss$errors <- c(iss$errors, paste0("Workbook not found: ", path)); return(NULL) }
  if (!grepl("\\.xlsx$", path, ignore.case = TRUE)) {
    iss$errors <- c(iss$errors, paste0("The file '", basename(path), "' is not an .xlsx workbook -> save it as Excel Workbook (.xlsx)."))
    return(NULL)
  }
  rd <- tempfile(fileext = ".xlsx")
  if (!isTRUE(file.copy(path, rd, overwrite = TRUE))) rd <- path
  sheets <- tryCatch(suppressWarnings(openxlsx::getSheetNames(rd)), error = function(e) NULL)
  if (is.null(sheets)) {
    iss$errors <- c(iss$errors, paste0("The file '", basename(path), "' could not be opened as an Excel workbook -> check that it is a real .xlsx file and not damaged."))
    return(NULL)
  }
  for (sh in c("Settings", sheet_needed))
    if (!(sh %in% sheets)) iss$errors <- c(iss$errors, paste0("Sheet '", sh, "' is missing -> start from the template workbook."))
  if (length(iss$errors)) return(NULL)
  list(S = read_settings(rd, iss), sheets = sheets, rd = rd)
}

# settings every coffee model uses: post-bomb code, reservoir offset, probability, error model; returns a list
coffee_common_settings <- function(S, iss) {
  hdr <- c("Setting", "Value")
  row_of <- function(key) { i <- match(key, names(S)); if (is.na(i)) NULL else i + 1 }
  pbname <- sget(S, "Post-bomb curve"); if (is.na(pbname)) pbname <- "none"
  pbcode <- 0
  if (pbname != "none") {
    if (pbname %in% names(RGUI_BACON_PB)) pbcode <- unname(RGUI_BACON_PB[pbname])
    else add_error(iss, "Settings", hdr, "Value", row_of("Post-bomb curve"), paste0("post-bomb curve '", pbname, "' cannot be passed to coffee in this version"), paste0("choose one of: ", paste(names(RGUI_BACON_PB), collapse = ", ")))
  }
  if (identical(sget(S, "14C age basis"), "measured"))
    add_warning(iss, "Settings: 14C age basis is 'measured', but the Strat and Rings sheets have no d13C column, so their 14C ages are used exactly as entered (as conventional ages). If your ages are not yet corrected for fractionation, correct them before entering them.")
  for (k in c("Age model output depth minimum", "Age model output depth maximum", "Age model output depth step"))
    if (!is.na(sget(S, k))) add_warning(iss, paste0("Settings: '", k, "' is not used by coffee (its results are given at the dated positions or rings only)."))
  dR <- num(sget(S, "Default reservoir offset (yr)")); dS <- num(sget(S, "Default reservoir offset SD (yr)"))
  list(pbname = pbname, pbcode = pbcode, dR = dR, dSD = dS, prob = num(sget(S, "Confidence interval (probability)")),
       errmodel = sget(S, "Date summary error model"), normal = identical(sget(S, "Date summary error model"), "Normal"),
       default_curve = sget(S, "Default calibration curve"))
}

# resolve the calibration curve of one 14C row; returns list(curve, source) and reports unsupported curves
coffee_curve <- function(curve_in, default_curve, iss, sheet, hdr, xl_row) {
  cv <- if (is_blank(curve_in)) default_curve else curve_in
  src <- if (is_blank(curve_in)) "default (Settings)" else "per-date"
  if (!is.na(cv) && !(cv %in% names(COFFEE_CC))) {
    if (is_blank(curve_in)) add_error(iss, "Settings", c("Setting", "Value"), "Value", NULL, paste0("Default calibration curve '", cv, "' cannot be used by coffee in this version"), "choose IntCal20, Marine20 or SHCal20")
    else add_error(iss, sheet, hdr, "Calibration curve", xl_row, paste0("curve '", cv, "' cannot be used by coffee in this version"), "choose IntCal20, Marine20 or SHCal20 (or leave blank for the Settings default)")
  }
  list(curve = cv, source = src)
}

# ---------------------------------------------------------------- the Strat sheet
# Returns a data.frame with one row per filled row of the sheet (sheet order), or NULL. Problems go into iss.
read_strat <- function(path, S, cs, iss, sheets) {
  sheet <- "Strat"
  D <- read_sheet(path, sheet)
  if (is.null(D)) { iss$errors <- c(iss$errors, "Sheet 'Strat' could not be read."); return(NULL) }
  hdr <- names(D)
  miss <- setdiff(STRAT_REQUIRED, hdr)
  if (length(miss)) {
    iss$errors <- c(iss$errors, paste0("Sheet 'Strat': required column(s) missing or misspelled: ", paste(miss, collapse = ", "), " -> headers must match the template exactly."))
    return(NULL)
  }
  g <- function(name) if (name %in% hdr) D[[name]] else rep(NA, nrow(D))
  keep <- if (nrow(D)) which(apply(cbind(g("Lab ID"), g("Position"), g("Row type"), g("Age"), g("Include in model")), 1, function(r) any(!is_blank(r)))) else integer()
  if (!length(keep)) { iss$errors <- c(iss$errors, "Sheet 'Strat': no data rows found -> enter at least two dated rows."); return(NULL) }
  xl_row <- keep + 1
  R <- data.frame(xl_row = xl_row, lab = trimws(as.character(g("Lab ID")[keep])), pos = num(g("Position")[keep]),
                  rtype = trimws(as.character(g("Row type")[keep])), age_type = trimws(as.character(g("Age type")[keep])),
                  age_in = num(g("Age")[keep]), err_in = num(g("Error")[keep]), curve_in = trimws(as.character(g("Calibration curve")[keep])),
                  include = trimws(as.character(g("Include in model")[keep])), reason = trimws(as.character(g("Reason if excluded")[keep])),
                  stringsAsFactors = FALSE)
  raw <- function(name) g(name)[keep]
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl_row[i], msg, fix)
  seen <- character()
  n <- nrow(R)
  R$is14c <- FALSE; R$curve_used <- NA_character_; R$curve_source <- NA_character_
  R$age_used <- NA_real_; R$err_used <- NA_real_; R$scale_used <- NA_character_; R$conversion <- ""
  R$dR_used <- 0; R$dSD_used <- 0; R$cc <- NA_real_
  for (i in seq_len(n)) {
    lab <- R$lab[i]
    if (is_blank(lab)) E("Lab ID", i, "Lab ID is blank", "give every row a unique Lab ID")
    else {
      if (lab %in% seen) E("Lab ID", i, paste0("duplicate Lab ID '", lab, "'"), "Lab IDs must be unique")
      if (grepl(COFFEE_BAD_ID, lab)) E("Lab ID", i, paste0("Lab ID '", lab, "' contains a comma, quotation mark, apostrophe or #"), "remove it (it would break coffee's input file)")
      seen <- c(seen, lab)
    }
    if (is_blank(raw("Position")[i]) || is.na(R$pos[i])) E("Position", i, paste0("'", if (is_blank(raw("Position")[i])) "" else raw("Position")[i], "' is not a number"), "enter the position number (smallest = top of the sequence)")
    rt <- R$rtype[i]
    if (is_blank(rt) || !(rt %in% STRAT_TYPES)) { E("Row type", i, paste0("'", if (is_blank(rt)) "" else rt, "' is not an allowed row type"), paste0("choose one of: ", paste(STRAT_TYPES, collapse = ", "))); rt <- NA }
    inc <- R$include[i]
    if (is_blank(inc) || !(inc %in% c("Yes", "No"))) E("Include in model", i, paste0("'", if (is_blank(inc)) "" else inc, "' is not Yes or No"), "every row needs Yes or No")
    else if (inc == "No" && is_blank(R$reason[i])) E("Reason if excluded", i, "a reason is required when Include in model is No", "for example: reworked, contaminated")
    if (is.na(rt)) next
    if (rt == "Date") {
      at <- R$age_type[i]
      if (is_blank(at) || !(at %in% RGUI_AGE_TYPES)) { E("Age type", i, paste0("'", if (is_blank(at)) "" else at, "' is not an allowed age type"), paste0("choose one of: ", paste(RGUI_AGE_TYPES, collapse = ", "))); next }
      bad <- FALSE
      if (is_blank(raw("Age")[i]) || is.na(R$age_in[i])) { E("Age", i, paste0("'", if (is_blank(raw("Age")[i])) "" else raw("Age")[i], "' is not a number"), "enter the age value"); bad <- TRUE }
      if (is_blank(raw("Error")[i]) || is.na(R$err_in[i])) { E("Error", i, "Error is blank or not a number", "enter the 1 standard deviation error"); bad <- TRUE }
      else if (R$err_in[i] <= 0) { E("Error", i, "Error must be greater than 0", "enter the reported 1 standard deviation error"); bad <- TRUE }
      if (bad) next
      a <- R$age_in[i]
      if (at == "B.C.E." && a <= 0) { E("Age", i, "B.C.E. ages are entered as positive numbers", "for example 700 for 700 B.C.E."); next }
      if (at %in% c("F14C", "pMC") && a <= 0) { E("Age", i, paste0(at, " must be greater than 0"), "check the value"); next }
      if (at == "F14C" && a > 3) add_warning(iss, paste0("Strat row ", R$xl_row[i], " (", lab, "): F14C above 3 is unusual; please check."))
      if (at == "pMC" && a > 300) add_warning(iss, paste0("Strat row ", R$xl_row[i], " (", lab, "): pMC above 300 is unusual; please check."))
      is14 <- at %in% RGUI_14C_TYPES
      R$is14c[i] <- is14
      cvr <- R$curve_in[i]
      if (!is_blank(cvr) && !is14) { E("Calibration curve", i, paste0("a curve is given but age type '", at, "' is a calendar scale"), "leave the curve blank for cal BP, b2k, C.E. and B.C.E. rows"); next }
      if (!is_blank(cvr) && !(cvr %in% RGUI_CURVES)) { E("Calibration curve", i, paste0("'", cvr, "' is not in the curve list"), "choose from the drop-down or leave blank for the default"); next }
      cv <- if (is14) coffee_curve(cvr, cs$default_curve, iss, sheet, hdr, R$xl_row[i]) else list(curve = NA_character_, source = NA_character_)
      if (is14 && is.na(cv$curve)) { E("Calibration curve", i, "no curve given and no default calibration curve in Settings", "fill in the Default calibration curve in Settings"); next }
      cnv <- coffee_convert_age(at, a, R$err_in[i])
      R$age_used[i] <- cnv$age; R$err_used[i] <- cnv$err; R$scale_used[i] <- cnv$scale; R$conversion[i] <- cnv$conv
      R$curve_used[i] <- cv$curve; R$curve_source[i] <- cv$source
      if (is14) {
        R$dR_used[i] <- cs$dR; R$dSD_used[i] <- cs$dSD
        if (!is.na(cv$curve) && cv$curve %in% names(COFFEE_CC)) R$cc[i] <- unname(COFFEE_CC[cv$curve])
        if (cnv$age < 0 && cs$pbname == "none") E("Age", i, "negative 14C age (post-bomb) but Post-bomb curve is 'none'", "choose a post-bomb curve in Settings")
        if (at %in% c("F14C", "pMC") && ((at == "F14C" && a > 1) || (at == "pMC" && a > 100)) && cs$pbname == "none")
          E("Age", i, paste0(at, " above modern (post-bomb) but Post-bomb curve is 'none'"), "choose a post-bomb curve in Settings")
      } else R$cc[i] <- 0
    } else {
      # Undated level and the gap rows: the age-related cells must be empty, except the gap length (Age) and, for a normal gap, its SD (Error)
      if (!is_blank(R$age_type[i])) E("Age type", i, paste0("must be blank for a '", rt, "' row"), "clear the cell")
      if (rt != "Gap (normal)" && !is_blank(raw("Error")[i])) E("Error", i, paste0("must be blank for a '", rt, "' row"), "clear the cell")
      if (!is_blank(R$curve_in[i])) E("Calibration curve", i, paste0("must be blank for a '", rt, "' row"), "clear the cell")
      if (rt == "Undated level") {
        if (!is_blank(raw("Age")[i])) E("Age", i, "must be blank for an Undated level (its age is estimated from its position)", "clear the cell")
        R$cc[i] <- 10
      } else if (rt == "Gap (exact)") {
        if (is_blank(raw("Age")[i]) || is.na(R$age_in[i])) E("Age", i, "a Gap (exact) row needs the gap length in years in the Age column", "enter the length, for example 150")
        else if (R$age_in[i] <= 0) E("Age", i, "the gap length must be greater than 0", "enter a positive number of years")
        else { R$age_used[i] <- R$age_in[i]; R$scale_used[i] <- "years"; R$conversion[i] <- "none" }
        R$cc[i] <- 11
      } else {
        ok_m <- FALSE; ok_s <- FALSE
        if (is_blank(raw("Age")[i]) || is.na(R$age_in[i])) E("Age", i, "a Gap (normal) row needs the mean gap length in years in the Age column", "enter the mean length, for example 150")
        else if (R$age_in[i] <= 0) E("Age", i, "the mean gap length must be greater than 0", "enter a positive number of years")
        else ok_m <- TRUE
        if (is_blank(raw("Error")[i]) || is.na(R$err_in[i])) E("Error", i, "a Gap (normal) row needs the standard deviation of the gap length, in years, in the Error column", "enter the standard deviation, for example 30")
        else if (R$err_in[i] <= 0) E("Error", i, "the standard deviation of the gap length must be greater than 0", "enter a positive number of years")
        else ok_s <- TRUE
        if (ok_m && ok_s) { R$age_used[i] <- R$age_in[i]; R$err_used[i] <- R$err_in[i]; R$scale_used[i] <- "years"; R$conversion[i] <- "none" }
        R$cc[i] <- 12
      }
    }
  }
  R
}

# structure rules that coffee needs, checked on the rows that will actually be used (Include in model = Yes) and, for the order of
# positions, on the whole sheet. Errors name the sheet row.
strat_structure_checks <- function(R, cs, iss) {
  sheet <- "Strat"; hdr <- c("Lab ID", "Position", "Row type", "Age type", "Age", "Error", "Calibration curve", "Include in model", "Reason if excluded", "Notes")
  E <- function(colname, row, msg, fix) add_error(iss, sheet, hdr, colname, row, msg, fix)
  hasp <- which(!is.na(R$pos))
  for (k in seq_along(hasp)[-1]) {
    i <- hasp[k]; prevmax <- max(R$pos[hasp[seq_len(k - 1)]])
    if (R$pos[i] < prevmax) { E("Position", R$xl_row[i], paste0("position ", fmt_num(R$pos[i]), " is lower than a position above it (", fmt_num(prevmax), ")"), "positions must not decrease down the sheet: topmost/youngest first, increasing downward"); break }
  }
  if (length(iss$errors)) return(invisible(NULL))
  M <- R[R$include == "Yes" & !is.na(R$rtype) & R$rtype %in% STRAT_TYPES, , drop = FALSE]
  nd <- sum(M$rtype == "Date")
  if (nd < 2) { iss$errors <- c(iss$errors, "Sheet 'Strat': coffee needs at least two dated rows (Row type = Date) with Include in model = Yes."); return(invisible(NULL)) }
  nM <- nrow(M)
  if (M$rtype[1] != "Date") E("Row type", M$xl_row[1], "the first (topmost) row used must be a Date", "put a dated row above it, or set this row to Include = No")
  if (M$rtype[nM] != "Date") E("Row type", M$xl_row[nM], "the last (deepest) row used must be a Date", "put a dated row below it, or set this row to Include = No")
  dup <- M$pos %in% M$pos[duplicated(M$pos)]
  for (i in which(dup)) if (M$rtype[i] != "Date") E("Position", M$xl_row[i], paste0("a ", M$rtype[i], " shares its position (", fmt_num(M$pos[i]), ") with another row"), "only Date rows may share a position (a block of dates of unknown order); give this row its own position")
  for (i in seq_len(nM)) if (M$rtype[i] %in% GAP_TYPES) {
    if (i == 1 || i == nM || M$rtype[i - 1] != "Date" || M$rtype[i + 1] != "Date")
      E("Row type", M$xl_row[i], paste0("a ", M$rtype[i], " must sit directly between two Date rows that are both used"), "put the gap between two dated rows (or set Include = Yes for its neighbors)")
    else if (!(M$pos[i - 1] < M$pos[i] && M$pos[i] < M$pos[i + 1]))
      E("Position", M$xl_row[i], paste0("a ", M$rtype[i], " needs a position strictly between the dated rows above and below it"), "give the gap a position between its two neighbors")
    else if (dup[i - 1] || dup[i + 1])
      E("Position", M$xl_row[i], paste0("a ", M$rtype[i], " next to a block (dates sharing a position) is not supported in this version"), "avoid placing a gap beside a block")
  }
  if (nM >= 2 && any(dup)) {
    if (dup[1] || dup[nM] || (nM > 1 && M$pos[nM] == M$pos[nM - 1]) || M$pos[1] == M$pos[2])
      E("Position", M$xl_row[if (dup[1]) 1 else nM], "a block (dates sharing a position) cannot include the topmost or the deepest row used", "coffee needs a single dated level above and below a block")
    for (i in which(M$rtype == "Undated level")) if ((i > 1 && dup[i - 1]) || (i < nM && dup[i + 1]))
      E("Row type", M$xl_row[i], "an Undated level directly above or below a block is not supported in this version", "move the undated level or avoid the block")
  }
  for (i in which(M$rtype == "Undated level")) if (i == 1 || i == nM || M$rtype[i - 1] %in% GAP_TYPES || M$rtype[i + 1] %in% GAP_TYPES)
    E("Row type", M$xl_row[i], "an Undated level needs a Date directly above and below it (not at the ends, not beside a gap)", "reorder or set Include = No")
  # post-bomb: coffee glues ONE post-bomb curve to the IntCal20 and SHCal20 curves whenever any 14C age is below 100 14C yr BP
  rc <- M[M$rtype == "Date" & M$is14c, , drop = FALSE]
  if (nrow(rc)) {
    eff <- rc$age_used - rc$dR_used
    if (min(eff) < 100 && cs$pbname != "none") {
      nh <- cs$pbname %in% c("NH1", "NH2", "NH3")
      bad <- rc$curve_used %in% (if (nh) "SHCal20" else "IntCal20")
      if (any(bad)) iss$errors <- c(iss$errors, paste0("Sheet 'Strat': the post-bomb curve ", cs$pbname, " is a ", if (nh) "northern" else "southern", "-hemisphere curve, but ", paste(rc$lab[bad], collapse = ", "), " use ", if (nh) "SHCal20" else "IntCal20",
          ". coffee glues one post-bomb curve to both IntCal20 and SHCal20 when any age is this young -> use curves of one hemisphere in this workbook."))
    }
    if (min(eff) < 0 && cs$pbname == "none") iss$errors <- c(iss$errors, "Sheet 'Strat': after the reservoir offset some 14C ages are negative (post-bomb) but Post-bomb curve is 'none' -> choose a post-bomb curve in Settings.")
  }
  mar <- rc$lab[rc$curve_used %in% "Marine20" & rc$dR_used == 0]
  if (length(mar)) add_warning(iss, paste0("Marine20 is used with reservoir offset 0 for: ", paste(mar, collapse = ", "), ". Is that intended? (The Settings default reservoir offset applies to every 14C row of the Strat sheet.)"))
  invisible(NULL)
}

# ---------------------------------------------------------------- Strat: everything validated, ready to run
strat_prepare <- function(ctx, iss) {
  S <- ctx$S
  cs <- coffee_common_settings(S, iss)
  if (is.na(cs$prob)) cs$prob <- 0.95
  R <- read_strat(ctx$rd, S, cs, iss, ctx$sheets)
  any14 <- !is.null(R) && any(R$is14c)
  check_settings(S, iss, "Run coffee (strat)", any14)
  if (is.null(R) || length(iss$errors)) return(NULL)
  strat_structure_checks(R, cs, iss)
  if (length(iss$errors)) return(NULL)
  M <- R[R$include == "Yes", , drop = FALSE]
  if (identical(sget(S, "Core ID"), "mystrat") || grepl("_example$", sget(S, "Core ID")))
    iss$errors <- c(iss$errors, "Sheet 'Settings': Core ID matches the name of one of coffee's own example sites (coffee would copy its example file over yours) -> choose another Core ID.")
  # model options
  opts <- read_model_options(ctx$rd, "coffee (strat)", iss)
  po <- parse_bacon_options(opts, 1, iss, tbl = COFFEE_STRAT_OPTS, label = "coffee (strat)", pkg = "coffee 0.4.3", hint = "")
  a <- po$args
  hdr <- c("Model", "Parameter", "Value", "Unit", "Notes")
  if (!is.null(opts$its) && !is.null(a$its) && a$its < 1000) add_error(iss, "Model_options", hdr, "Value", opts$its$row, "its: at least 1000 iterations are needed", "use 20000 or more for real work")
  if (!is.null(opts$thinning) && !is.null(a$thinning) && a$thinning < 1) add_error(iss, "Model_options", hdr, "Value", opts$thinning$row, "thinning must be at least 1", "enter a whole number, or leave blank")
  if (!is.null(a$burnin) && !is.null(a$its) && a$burnin >= a$its) iss$errors <- c(iss$errors, "Model_options: burnin must be smaller than its.")
  if (is.null(a$seed)) {
    a$seed <- sample(1:1000000, 1)
    po$used <- rbind(po$used, data.frame(parameter = "seed", entered_value = NA, entered_unit = NA, value_passed = a$seed, unit_passed = "", source = "generated by the tool for this run (put it in Model_options to repeat the run)", stringsAsFactors = FALSE))
  }
  if (!is.null(a$its) && a$its < 20000) add_warning(iss, paste0("its = ", a$its, " is a short run (package default 50000): fine for testing, not for results you will report."))
  n_age <- sum(M$rtype %in% c("Date", "Undated level"))
  if (any(M$rtype %in% GAP_TYPES)) add_warning(iss, "A gap makes coffee's chain move very slowly (in our tests of coffee's own examples, sequences with gaps had effective sample sizes several times smaller than sequences without gaps at the same number of iterations), so use far more iterations than the default (hundreds of thousands) and check the effective sample sizes in Run_info.")
  # the csv coffee reads
  fm <- function(x) ifelse(is.na(x), "", vapply(x, function(v) format(v, digits = 12, scientific = FALSE, trim = TRUE), character(1)))
  csv <- data.frame(`lab ID` = M$lab, age = fm(M$age_used), error = fm(M$err_used), position = fm(M$pos), cc = fm(M$cc),
                    delta.R = fm(ifelse(M$rtype == "Date" & M$is14c, M$dR_used, 0)), delta.STD = fm(ifelse(M$rtype == "Date" & M$is14c, M$dSD_used, 0)),
                    check.names = FALSE, stringsAsFactors = FALSE)
  names(csv)[1] <- "lab ID"
  list(rows = R, M = M, csv = csv, args = a, used = po$used, cs = cs, n_age = n_age,
       curves_used = sort(unique(na.omit(M$curve_used))), has_gap = any(M$rtype %in% GAP_TYPES), has_undated = any(M$rtype == "Undated level"),
       has_block = any(duplicated(M$pos)))
}

# ---------------------------------------------------------------- summaries of the model output
coffee_post_stats <- function(x, prob) {
  x <- x[!is.na(x)]
  q <- stats::quantile(x, c((1 - prob) / 2, 1 - (1 - prob) / 2, 0.5), names = FALSE)
  md <- tryCatch({ d <- stats::density(x); d$x[which.max(d$y)] }, error = function(e) stats::median(x))
  c(lo = q[1], hi = q[2], med = q[3], mean = mean(x), mode = md)
}
# integrated autocorrelation time per column (coffee's own IAT function) -> effective sample size
coffee_ess <- function(O, Us, iat_fun) {
  n <- nrow(O)
  if (n < 20) return(list(ess = rep(NA_real_, ncol(O)), ess_energy = NA_real_, n = n))
  st <- list(dim = ncol(O), output = O, Us = Us)
  q <- function(par) tryCatch(suppressMessages(iat_fun(st, par, 1, n)), error = function(e) NA_real_)
  iat <- vapply(seq_len(ncol(O)), q, numeric(1))
  ie <- q(0)
  list(ess = n / iat, ess_energy = n / ie, n = n)
}
share_inside <- function(x, r) {   # percentage of model ages inside any of the ranges in data.frame r (lo, hi)
  if (is.null(r) || !nrow(r)) return(NA_real_)
  ins <- rep(FALSE, length(x)); for (k in seq_len(nrow(r))) ins <- ins | (x >= r$lo[k] & x <= r$hi[k])
  100 * mean(ins)
}

# ---------------------------------------------------------------- figure: sequence
# Standing rule: the vertical axis is position/depth with the smallest value at the top; age runs left to right (cal BP).
draw_strat_summary <- function(O, M, Dall, rngs_all, prob, title, ref_text, pos_label = "Position (as entered)") {
  # O: model ages (iterations x used age rows); M: used rows (Date / Undated / Gap) in sheet order
  ageM <- which(M$rtype %in% c("Date", "Undated level"))
  pos_all <- c(M$pos, Dall$pos)
  up <- sort(unique(pos_all)); step <- if (length(up) > 1) min(diff(up)) else 1
  h <- 0.8 * step
  st <- lapply(seq_along(ageM), function(k) coffee_post_stats(O[, k], prob))
  dens <- lapply(seq_along(ageM), function(k) tryCatch(stats::density(O[, k]), error = function(e) NULL))
  dmax <- max(vapply(dens, function(d) if (is.null(d)) 0 else max(d$y), numeric(1)), 1e-12)
  rl <- unlist(lapply(rngs_all, function(r) if (is.null(r)) NULL else c(r$lo, r$hi)))
  xl <- range(c(vapply(st, function(s) s[["lo"]], numeric(1)), vapply(st, function(s) s[["hi"]], numeric(1)), rl), na.rm = TRUE)
  xl <- xl + c(-0.02, 0.18) * diff(xl)
  yl <- range(pos_all) + c(-1, 0.6) * h
  op <- par(mar = c(5, 5, 4, 2)); on.exit(par(op))
  fig_ready(); sw <- isTRUE(FIG$swap)   # Settings: Figure age-depth axes = "age on y, depth on x": age vertical (upward), position horizontal
  xl0 <- xl
  xl <- fig_axis_lim(xl, "age", "age")   # Settings: Figure age axis rows; the position axis keeps automatic limits (positions are as entered, not necessarily cm)
  lab_top <- xl[2]   # the rotated labels hang from here
  if (sw && identical(xl, xl0)) xl[2] <- xl[2] + 0.4 * diff(xl)   # age on y with automatic limits: a band of headroom above the labels so the legend (top left) does not cover them
  age_lab <- "Age (cal BP = years before 1950 C.E.)"
  if (!sw) {
    plot(NA, xlim = xl, ylim = rev(yl), xlab = age_lab, ylab = pos_label, main = title, cex.main = fig_fit(title, 1.2, par("din")[1] * 0.95, font = 2), axes = FALSE, xaxs = fig_axs("age"))
    fig_axes(xl, rev(yl), y_at = if (length(up) <= 25) up else pretty(up), depth_y = FALSE)
  } else {
    plot(NA, xlim = yl, ylim = xl, xlab = pos_label, ylab = age_lab, main = title, cex.main = fig_fit(title, 1.2, par("din")[1] * 0.95, font = 2), axes = FALSE, yaxs = fig_axs("age"))
    fig_axes(yl, xl, y_at = if (length(up) <= 25) up else pretty(up), depth_y = FALSE, swap = TRUE)
  }
  # drawing helpers: a = age, p = position; each goes on the axis it belongs to (text is turned to read upward when age is vertical)
  seg <- function(a0, p0, a1, p1, ...) if (sw) segments(p0, a0, p1, a1, ...) else segments(a0, p0, a1, p1, ...)
  pts <- function(a, p, ...) if (sw) points(p, a, ...) else points(a, p, ...)
  txt <- function(a, p, labels, adj, ...) if (sw) text(p, a, labels = labels, adj = adj, srt = 90, ...) else text(a, p, labels = labels, adj = adj, ...)
  gp <- which(M$rtype %in% GAP_TYPES)
  for (i in gp) { if (sw) abline(v = M$pos[i], col = fcol("main"), lty = 2) else abline(h = M$pos[i], col = fcol("main"), lty = 2); txt(lab_top, M$pos[i], if (M$rtype[i] == "Gap (normal)") paste0("normal gap, ", fmt_num(M$age_used[i]), " +/- ", fmt_num(M$err_used[i]), " yr") else paste0("exact gap, ", fmt_num(M$age_used[i]), " yr"), c(1, -0.4), col = fcol("main"), cex = 0.7) }
  # rows that share a position (a block of dates in coffee): each label and each date bar is moved down a step, so the labels line up with their own bars and nothing is drawn on top of anything else
  pos_key <- as.character(round(M$pos[ageM], 9)); lrank <- vapply(seq_along(ageM), function(k) sum(pos_key[seq_len(k)] == pos_key[k]) - 1, numeric(1)); dstep <- 0.16 * h
  dpos_key <- as.character(round(Dall$pos, 9))
  drank <- vapply(seq_len(nrow(Dall)), function(j) sum(dpos_key[seq_len(j)] == dpos_key[j]) - 1, numeric(1))
  for (k in seq_along(ageM)) {
    i <- ageM[k]; d <- dens[[k]]
    if (!is.null(d)) { ax_ <- c(d$x, rev(d$x)); px_ <- c(M$pos[i] - h * d$y / dmax, rep(M$pos[i], length(d$x))); if (sw) polygon(px_, ax_, col = fcol("mid", 0.45), border = fcol("edge", 0.8)) else polygon(ax_, px_, col = fcol("mid", 0.45), border = fcol("edge", 0.8)) }
    seg(st[[k]][["lo"]], M$pos[i], st[[k]][["hi"]], M$pos[i], lwd = 3, lend = 1, col = fcol("fg"))
    pts(st[[k]][["med"]], M$pos[i], pch = if (M$rtype[i] == "Undated level") 1 else 16, cex = 0.9, col = fcol("fg"))
    txt(lab_top, M$pos[i] + lrank[k] * dstep, M$lab[i], c(1, 1.4), cex = 0.7, col = fcol("fg"))
  }
  for (j in seq_len(nrow(Dall))) {
    r <- rngs_all[[j]]
    if (is.null(r)) next
    col <- if (Dall$include[j] == "Yes") fcol("good") else fcol("bad")
    seg(r$lo, Dall$pos[j] + 0.12 * h + drank[j] * dstep, r$hi, Dall$pos[j] + 0.12 * h + drank[j] * dstep, col = col, lwd = 4, lend = 1)
    if (Dall$include[j] == "No") txt(xl[1], Dall$pos[j], paste0("excluded: ", Dall$lab[j]), c(0, -0.6), col = fcol("bad"), cex = 0.7)
  }
  has_ud <- any(M$rtype == "Undated level"); has_ex <- any(Dall$include == "No")
  leg_text <- c(paste0("modeled age: median and ", round(100 * prob), "% interval, with its distribution"), "date, calibrated range (used)", if (has_ud) "undated level (open circle)", if (has_ex) "excluded date (not in the model)", if (length(gp)) paste0(if (all(M$rtype[gp] == "Gap (exact)")) "exact gap" else if (all(M$rtype[gp] == "Gap (normal)")) "normal gap (mean +/- SD)" else "gap (exact or normal)"))
  leg_col <- c(fcol("fg"), fcol("good"), if (has_ud) fcol("fg"), if (has_ex) fcol("bad"), if (length(gp)) fcol("main"))
  leg_lwd <- c(3, 4, if (has_ud) NA, if (has_ex) 4, if (length(gp)) 1); leg_lty <- c(1, 1, if (has_ud) NA, if (has_ex) 1, if (length(gp)) 2)
  leg_pch <- c(NA, NA, if (has_ud) 1, if (has_ex) NA, if (length(gp)) NA)
  # The legend goes to the first corner (the usual one first) where it covers no distribution, date bar, row label or "excluded:" label.
  # All of these are rectangles in (age, position) space; if every corner is taken, the one with the least overlap is used, on a light backing.
  leg_pos <- if (sw) "topleft" else "bottomleft"; leg_bg <- NULL; leg_at <- list()
  if (!(FIG$legend %in% c("none", "under the plot"))) {
    A <- function(x, y) if (sw) y else x; Pp <- function(x, y) if (sw) x else y   # plot coordinates -> (age, position)
    occ <- list(); add <- function(a0, a1, p0, p1) occ[[length(occ) + 1]] <<- c(sort(c(a0, a1)), sort(c(p0, p1)))
    wlab <- function(t, cex) if (sw) abs(graphics::strheight(t, cex = cex)) else graphics::strwidth(t, cex = cex)   # extent of a label along the age axis
    hlab <- function(t, cex) if (sw) graphics::strwidth(t, cex = cex) else abs(graphics::strheight(t, cex = cex))     # extent along the position axis
    for (k in seq_along(ageM)) {
      i <- ageM[k]; d <- dens[[k]]
      ax <- if (is.null(d)) c(st[[k]][["lo"]], st[[k]][["hi"]]) else range(c(d$x, st[[k]][["lo"]], st[[k]][["hi"]]))
      add(ax[1], ax[2], M$pos[i] - h, M$pos[i] + 0.2 * h)
      add(lab_top - wlab(M$lab[i], 0.7), lab_top, M$pos[i] + lrank[k] * dstep - 0.1 * h, M$pos[i] + lrank[k] * dstep + 1.5 * hlab(M$lab[i], 0.7))
    }
    for (i in gp) { tx <- if (M$rtype[i] == "Gap (normal)") paste0("normal gap, ", fmt_num(M$age_used[i]), " +/- ", fmt_num(M$err_used[i]), " yr") else "gap"; add(lab_top - wlab(tx, 0.7), lab_top, M$pos[i] - 1.5 * hlab(tx, 0.7), M$pos[i] + 0.1 * h) }
    for (j in seq_len(nrow(Dall))) {
      r <- rngs_all[[j]]; if (is.null(r)) next
      add(min(r$lo), max(r$hi), Dall$pos[j] - 0.05 * h, Dall$pos[j] + 0.2 * h + drank[j] * dstep)
      if (Dall$include[j] == "No") { tx <- paste0("excluded: ", Dall$lab[j]); add(xl[1], xl[1] + wlab(tx, 0.7), Dall$pos[j] - 1.6 * hlab(tx, 0.7), Dall$pos[j] + 0.1 * h) }
    }
    ov <- function(r, q) max(0, min(r[2], q[2]) - max(r[1], q[1])) * max(0, min(r[4], q[4]) - max(r[3], q[3]))
    best <- NULL
    usr <- par("usr"); ux <- sort(usr[1:2]); uy <- sort(usr[3:4])
    cands <- lapply(unique(c(leg_pos, "topleft", "bottomleft", "topright", "bottomright")), function(cn) list(cn = cn))   # the four corners first, the usual one first
    grid <- expand.grid(x = ux[1] + ((0:10) / 11 + 0.02) * diff(ux), y = uy[1] + (0:11) / 11 * diff(uy))   # then any free spot: legend anchored by its top left corner
    grid <- grid[order(abs(grid$x - ux[1]) / diff(ux) + abs(grid$y - uy[2]) / diff(uy)), ]            # nearest to the usual corner first
    cands <- c(cands, lapply(seq_len(nrow(grid)), function(g) list(x = grid$x[g], y = grid$y[g])))
    for (cd in cands) {
      lr <- tryCatch(if (is.null(cd$cn)) graphics::legend(x = cd$x, y = cd$y, xjust = 0, yjust = 1, bty = "n", cex = 0.8, legend = leg_text, col = leg_col, lwd = leg_lwd, plot = FALSE)$rect
                     else graphics::legend(cd$cn, bty = "n", cex = 0.8, inset = c(0.02, 0.02), legend = leg_text, col = leg_col, lwd = leg_lwd, plot = FALSE)$rect, error = function(e) NULL)
      if (is.null(lr)) break
      xs <- sort(c(lr$left, lr$left + lr$w)); ys <- sort(c(lr$top, lr$top - lr$h))
      if (xs[1] < ux[1] || xs[2] > ux[2] || ys[1] < uy[1] || ys[2] > uy[2]) next
      rr <- c(sort(c(A(xs[1], ys[1]), A(xs[2], ys[2]))), sort(c(Pp(xs[1], ys[1]), Pp(xs[2], ys[2]))))
      tot <- sum(vapply(occ, function(q) ov(rr, q), numeric(1)))
      if (is.null(best) || tot < best$tot) best <- c(cd, list(tot = tot))
      if (tot == 0) break
    }
    if (!is.null(best)) { leg_at <- best[c("cn", "x", "y")]; leg_at <- leg_at[!vapply(leg_at, is.null, logical(1))]; if (best$tot > 0 && !identical(FIG$bg, "transparent")) leg_bg <- grDevices::adjustcolor(FIG$bg, 0.85) }
  }
  leg_args <- c(if (!is.null(leg_at$cn)) list(leg_at$cn, inset = c(0.02, 0.02)) else if (!is.null(leg_at$x)) list(x = leg_at$x, y = leg_at$y, xjust = 0, yjust = 1) else list(leg_pos, inset = c(0.02, 0.02)),
                list(bty = if (is.null(leg_bg)) "n" else "o", bg = if (is.null(leg_bg)) NA else leg_bg, box.col = NA, cex = 0.8, legend = leg_text, col = leg_col, lwd = leg_lwd, lty = leg_lty, pch = leg_pch))
  do.call(flegend, leg_args)
  fmtext(ref_text, side = 1, line = 4, cex = 0.6, adj = 0)
}

GUIDE_COFFEE_STRAT <- c(
  "DRAFT guide: how to read these results (coffee, sequence). This text is a placeholder and will be rewritten and reviewed before release.",
  "Modeled_ages: for every dated row and every undated level, the age coffee gives after forcing the order of the sequence (younger above older), as median, a probability interval (the interval named in Run_info; equal-tailed: the same chance of lying below the lower limit as above the upper), mean and mode, all in cal BP = calendar years before 1950 C.E., plus a C.E./B.C.E. label of the median.",
  "The last column is a fit check: the share of the model's ages that lie inside the date's own calibrated range. A low value means the order constraint pulled the age away from what the date alone says; look at that date in Rows_used.",
  "Undated levels have no date of their own: their ages come only from the dates above and below, so their intervals are wide.",
  "Gaps: an exact gap forces the two dated rows beside it to be exactly that many years apart. A normal gap says the length is about the mean entered, give or take the standard deviation entered: it is a prior, so the dates can pull the modeled length away from it. The Gaps sheet repeats what was entered and what the model produced (for an exact gap they should agree; for a normal gap it shows how far the dates moved the length).",
  "Date_summary lists every date as calibrated on its own (without the order constraint), in the layout of a published radiocarbon table.",
  "Rows_used lists every row of the Strat sheet, including excluded ones, with the conversions, curve and reservoir offset actually used.",
  "Run_info records how to cite the model that ran, software versions, every option passed to coffee, the random seed and the chain checks (effective sample sizes). Effective sample size is the number of independent draws the chain is worth; a common rule of thumb asks for at least a few hundred. If it is low, run longer (its in Model_options).",
  "coffee's own figure is saved as a PDF in the results folder. This tool's summary figure shows the same results with the position axis running from the top.",
  "Not checked by this tool: whether the order of the sequence is true (for example no mixing or reversal of layers), whether a reservoir offset is correct, or whether the dates suit the question. Those are scientific judgments."
)

# ---------------------------------------------------------------- the run: sequence
# hooks (for testing): strat = function replacing coffee::strat, iat = function replacing coffee::IAT, calibrate = function replacing the rice call, skip_packages = TRUE
run_coffee_strat <- function(wb_path, outdir = NULL, hooks = list()) {
  LOG <- character()
  log_fun <- function(txt) { cat(txt); LOG <<- c(LOG, txt) }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  t0 <- Sys.time()
  wb_path <- normalizePath(wb_path, winslash = "/", mustWork = FALSE)
  if (is.null(outdir)) outdir <- file.path(dirname(wb_path), "Results")
  log_fun(paste0("== coffee (sequence) run == ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\nWorkbook: ", wb_path, "\n"))

  iss <- new_issues()
  ctx <- coffee_open(wb_path, iss, "Strat")
  sp <- if (!is.null(ctx)) strat_prepare(ctx, iss) else NULL
  ok <- report_issues(iss, log_fun)
  if (!ok || is.null(sp)) {
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    pf <- file.path(outdir, paste0(tools::file_path_sans_ext(basename(wb_path)), "_PROBLEMS_", stamp, ".txt"))
    try(writeLines(LOG, pf), silent = TRUE)
    log_fun(paste0("\nNothing was run. The list above was saved to: ", pf, "\n"))
    return(list(ok = FALSE, folder = NULL))
  }
  S <- ctx$S; n_early_warnings <- length(unique(iss$warnings))
  core <- sget(S, "Core ID"); core_name <- sget(S, "Core name")

  if (!isTRUE(hooks$skip_packages)) {
    miss <- rgui_ensure_packages(c("openxlsx", "rice", "rintcal", "coffee"), log_fun)
    if (length(miss)) {
      log_fun(paste0("\nThese R packages are missing and could not be installed automatically: ", paste(miss, collapse = ", "),
                     "\nInstall them (see the installation guide) or send this log to the person helping you.\n"))
      return(list(ok = FALSE, folder = NULL))
    }
  }

  folder <- file.path(outdir, paste0(core, "_coffee_strat_", stamp))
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

  # input file for coffee
  workdir <- file.path(folder, "coffee_files")
  dir.create(file.path(workdir, core), recursive = TRUE, showWarnings = FALSE)
  csvf <- file.path(workdir, core, paste0(core, ".csv"))
  writeLines(c(paste(names(sp$csv), collapse = ","), apply(sp$csv, 1, paste, collapse = ",")), csvf)
  log_fun(paste0("Wrote coffee input file with ", nrow(sp$csv), " rows: ", csvf, "\n"))

  a <- sp$args; cs <- sp$cs; M <- sp$M
  call_args <- list(name = core, strat.dir = workdir, its = a$its, burnin = a$burnin, normal = cs$normal, prob = cs$prob,
                    postbomb = if (cs$pbcode > 0) cs$pbcode else FALSE, BCAD = FALSE, y.scale = "positions", ask = FALSE, talk = TRUE,
                    show.progress = TRUE, save.info = TRUE, pdf = TRUE, png = FALSE)
  if (!is.null(a$thinning)) call_args$thinning <- a$thinning
  strat_fun <- hooks$strat %||% coffee::strat
  tmpfig <- tempfile(fileext = ".pdf")
  grDevices::pdf(tmpfig, width = 8, height = 10)
  msgs <- character()
  log_fun(paste0("Running coffee (this can take from seconds to many minutes). Seed ", a$seed, "...\n"))
  set.seed(a$seed)
  run_err <- NULL
  # coffee's progress bar is shown on the screen only (it would fill the log file with one line per update); everything else is written to both
  sink(); try(close(logcon), silent = TRUE)
  both <- function(txt) { cat(txt); cat(txt, file = log_path, append = TRUE) }
  info <- tryCatch(
    withCallingHandlers(do.call(strat_fun, call_args),
                        message = function(m) { both(conditionMessage(m)); msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") },
                        warning = function(w) { both(paste0("R warning: ", conditionMessage(w), "\n")); invokeRestart("muffleWarning") }),
    error = function(e) { run_err <<- conditionMessage(e); both(paste0("\nCOFFEE STOPPED WITH AN ERROR:\n  ", conditionMessage(e), "\n")); NULL })
  try(grDevices::graphics.off(), silent = TRUE)
  logcon <- file(log_path, open = "at"); sink(logcon, split = TRUE)

  # model ages: coffee writes them to <name>.out before it draws, so they survive a drawing failure
  outf <- file.path(workdir, core, paste0(core, ".out")); enf <- file.path(workdir, core, paste0(core, "_energy.out"))
  O <- NULL; Us <- NULL
  if (!is.null(info) && !is.null(info$output)) { O <- as.matrix(info$output); Us <- as.numeric(info$Us) }
  else if (file.exists(outf)) {
    O <- tryCatch(as.matrix(utils::read.table(outf, header = FALSE)), error = function(e) NULL)
    Us <- if (file.exists(enf)) tryCatch(as.numeric(utils::read.table(enf, header = FALSE)[, 1]), error = function(e) NULL) else NULL
    if (!is.null(O)) add_warning(iss, paste0("coffee stopped after it had finished the MCMC (message: ", run_err, "). The model ages were read from its output file; coffee's own figure and fit statistics are missing."))
  }
  if (is.null(O) || !nrow(O)) {
    log_fun(paste0("\nThe run did not finish. See run_log.txt in ", folder, ".\n"))
    return(list(ok = FALSE, folder = folder))
  }
  ageM <- which(M$rtype %in% c("Date", "Undated level"))
  if (ncol(O) != length(ageM)) {
    log_fun(paste0("\nInternal check failed: coffee returned ", ncol(O), " columns of ages but ", length(ageM), " dated or undated rows were given. No workbook was built.\n"))
    return(list(ok = FALSE, folder = folder))
  }
  if (is.null(Us)) Us <- rep(NA_real_, nrow(O))
  log_fun(paste0("Read ", nrow(O), " stored iterations for ", ncol(O), " rows.\n"))

  # native figure
  nat_src <- file.path(workdir, core, paste0(core, ".pdf"))
  native_main <- file.path(folder, paste0(core, "_coffee_strat_native_figure.pdf"))
  if (file.exists(nat_src) && file.info(nat_src)$size > 0) file.copy(nat_src, native_main, overwrite = TRUE)
  else if (file.exists(tmpfig) && file.info(tmpfig)$size > 1000) { file.copy(tmpfig, native_main, overwrite = TRUE); add_warning(iss, "coffee's own PDF copy of its figure was not written; the figure from the run itself is saved instead.") }
  else { native_main <- character(); add_warning(iss, "coffee's own figure could not be saved (see the log). This tool's summary figure is still made.") }

  # dated rows as calibrated on their own
  Dall <- M[0, ]
  Dall <- sp$rows[sp$rows$rtype == "Date", , drop = FALSE]
  Dall$depth_cm <- Dall$pos; Dall$material <- NA_character_; Dall$d13c_in <- NA_real_
  cr <- cal_range_table(Dall, cs$prob, cs$pbcode, hooks$calibrate %||% default_calibrate, log_fun, normal = cs$normal)
  for (i in which(grepl("^could not be calibrated", cr$cal_note))) add_warning(iss, paste0("Strat row ", Dall$xl_row[i], " (", Dall$lab[i], "): calibrated range not shown. ", cr$cal_note[i]))
  rngs <- attr(cr, "ranges")
  Dall2 <- cbind(Dall, cr)
  dsum <- build_date_summary(Dall2, rngs, cs$prob)
  names(dsum)[names(dsum) == "Depth (cm)"] <- "Position"
  dsum[["Material"]] <- NULL
  rice_ver <- tryCatch(as.character(utils::packageVersion("rice")), error = function(e) "(version not available)")
  dsum_notes <- DATE_SUMMARY_FOOTNOTES(cs$prob, sp$curves_used, rice_ver, cs$errmodel, model = "coffee")
  dsum_notes[2] <- "Position is the number entered in the Strat sheet (topmost = smallest); it is an order, not a measured depth, and is not converted."

  # modeled ages
  pblab <- sprintf("%d%%", round(100 * cs$prob))
  st <- t(vapply(seq_len(ncol(O)), function(k) coffee_post_stats(O[, k], cs$prob), numeric(5)))
  idx_in_D <- match(M$xl_row[ageM], Dall$xl_row)
  fit <- vapply(seq_along(ageM), function(k) { j <- idx_in_D[k]; if (is.na(j)) NA_real_ else share_inside(O[, k], rngs[[j]]) }, numeric(1))
  ages_out <- data.frame(`Sheet row` = M$xl_row[ageM], `Lab ID` = M$lab[ageM], `Row type` = M$rtype[ageM], Position = M$pos[ageM], check.names = FALSE, stringsAsFactors = FALSE)
  ages_out[[paste0("Min (", pblab, ") cal BP")]] <- round(st[, "lo"], 1)
  ages_out[["Median cal BP"]] <- round(st[, "med"], 1)
  ages_out[[paste0("Max (", pblab, ") cal BP")]] <- round(st[, "hi"], 1)
  ages_out[["Mean cal BP"]] <- round(st[, "mean"], 1)
  ages_out[["Mode cal BP"]] <- round(st[, "mode"], 1)
  ages_out[["Median as C.E./B.C.E."]] <- cal_bp_label(st[, "med"])
  ages_out[[paste0("Share of model ages inside the date's own ", pblab, " calibrated range (%)")]] <- round(fit, 1)
  low <- which(!is.na(fit) & fit < 50)
  if (length(low)) add_warning(iss, paste0("For ", paste(M$lab[ageM][low], collapse = ", "), " fewer than half of the model ages lie inside the date's own calibrated range: the order constraint (or a neighboring date) pulls the model away from the date. Check these dates in Rows_used."))

  # gaps
  gap_df <- NULL
  gi <- which(M$rtype %in% GAP_TYPES)
  if (length(gi)) {
    rows <- lapply(gi, function(i) {
      above <- match(i - 1, ageM); below <- match(i + 1, ageM)
      dif <- O[, below] - O[, above]
      gs <- coffee_post_stats(dif, cs$prob)
      data.frame(`Sheet row` = M$xl_row[i], `Lab ID` = M$lab[i], `Gap type` = sub("^Gap \\((.*)\\)$", "\\1", M$rtype[i]), `Dated row above` = M$lab[i - 1], `Dated row below` = M$lab[i + 1],
                 `Length entered (yr)` = M$age_used[i], `SD entered (yr)` = if (M$rtype[i] == "Gap (normal)") M$err_used[i] else NA_real_,
                 `Smallest modeled length (yr)` = round(min(dif), 6), `Largest modeled length (yr)` = round(max(dif), 6),
                 `Modeled length: median (yr)` = round(gs[["med"]], 1), `Modeled length: mean (yr)` = round(gs[["mean"]], 1), `Modeled length: SD (yr)` = round(stats::sd(dif), 1),
                 `Modeled length: lower limit (yr)` = round(gs[["lo"]], 1), `Modeled length: upper limit (yr)` = round(gs[["hi"]], 1),
                 check.names = FALSE, stringsAsFactors = FALSE)
    })
    gap_df <- do.call(rbind, rows)
    ex <- gap_df$`Gap type` == "exact"
    gap_df$Agrees <- ifelse(!ex, "not applicable: a normal gap is a prior, not a constraint",
                            ifelse(abs(gap_df$`Smallest modeled length (yr)` - gap_df$`Length entered (yr)`) < 1e-3 & abs(gap_df$`Largest modeled length (yr)` - gap_df$`Length entered (yr)`) < 1e-3, "yes", "NO"))
    if (any(gap_df$Agrees == "NO")) add_warning(iss, "The modeled length of an exact gap differs from the length entered (see the Gaps sheet); the result should not be used until this is understood.")
    nm <- which(!ex)
    for (k in nm) {
      z <- (gap_df$`Modeled length: mean (yr)`[k] - gap_df$`Length entered (yr)`[k]) / gap_df$`SD entered (yr)`[k]
      if (is.finite(z) && abs(z) > 2) add_warning(iss, paste0("Normal gap at sheet row ", gap_df$`Sheet row`[k], ": the dates moved the modeled gap length (mean ", gap_df$`Modeled length: mean (yr)`[k], " yr) more than two standard deviations away from the length entered (", gap_df$`Length entered (yr)`[k], " +/- ", gap_df$`SD entered (yr)`[k], " yr). That can be genuine information from the dates, but check that the gap you entered is realistic."))
    }
  }

  # chain checks
  ess <- coffee_ess(O, Us, hooks$iat %||% coffee::IAT)
  thin_used <- NA_integer_
  tm <- regmatches(msgs, regexpr("storing every [0-9]+ iterations", msgs)); if (length(tm)) thin_used <- as.integer(sub("storing every ([0-9]+) iterations", "\\1", tm[1]))
  if (!all(is.na(ess$ess))) {
    mn <- min(ess$ess, na.rm = TRUE); who <- M$lab[ageM][which.min(ess$ess)]
    if (mn < 200) add_warning(iss, paste0("The smallest effective sample size is ", round(mn), " (for ", who, "): the chain is short for this problem. Raise 'Number of MCMC iterations (its)' in Model_options (try 5 to 10 times more) and run again."))
  } else if (nrow(O) < 1000) add_warning(iss, paste0("Only ", nrow(O), " iterations were kept after burn-in and thinning: too few for reliable intervals. Raise 'Number of MCMC iterations (its)' in Model_options."))

  # rows used
  R <- sp$rows
  rows_out <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `Row type` = R$rtype, `In model` = ifelse(R$include == "Yes", "yes", "no (excluded)"),
                         `Reason if excluded` = ifelse(is_blank(R$reason), "", R$reason), Position = R$pos,
                         `Age type entered` = ifelse(is_blank(R$age_type), "", R$age_type), `Age entered` = R$age_in, `Error entered` = R$err_in,
                         `Age passed to coffee` = round(R$age_used, 3), `Error passed to coffee` = round(R$err_used, 3), `Scale passed` = ifelse(is.na(R$scale_used), "", R$scale_used),
                         `Conversion applied` = R$conversion, `Curve used` = ifelse(is.na(R$curve_used), ifelse(R$rtype == "Date", "none (calendar age)", ""), R$curve_used),
                         `Curve source` = ifelse(is.na(R$curve_source), "", R$curve_source), `Curve code passed (cc)` = R$cc,
                         `Reservoir offset used (yr)` = ifelse(R$rtype == "Date" & R$is14c, R$dR_used, NA), `Reservoir offset SD used (yr)` = ifelse(R$rtype == "Date" & R$is14c, R$dSD_used, NA),
                         check.names = FALSE, stringsAsFactors = FALSE)
  jj <- match(R$xl_row, Dall2$xl_row)
  rows_out[["Calibrated range(s) (cal BP)"]] <- ifelse(is.na(jj), "", Dall2$cal_ranges[jj])
  rows_out[["Weighted mean age (cal BP)"]] <- ifelse(is.na(jj), NA, round(Dall2$wmean[jj]))

  # figures
  fig_title <- paste0(if (is.na(core_name)) core else core_name, " - coffee sequence model")
  ref_text <- paste0("cal BP = calendar years before 1950 C.E. Position is the order number entered in the Strat sheet. Excluded dates are shown in ", fig_bad_name(), " and were not used by the model.")
  figs <- character(); fig_err <- NULL
  Mfig <- M
  figs <- fig_save(folder, paste0(core, "_coffee_strat_summary"), function() { draw_strat_summary(O, Mfig, Dall2, rngs, cs$prob, fig_title, ref_text) }, 10, 7.5, iss, inplace_legend = TRUE)

  # Run_info
  vers <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not available")
  rows <- list()
  ri <- function(sec, item, val, note = "") rows[[length(rows) + 1]] <<- data.frame(Section = sec, Item = item, Value = as.character(val), Note = note, stringsAsFactors = FALSE)
  ri("Run", "Model", "coffee (sequence, strat)"); ri("Run", "Started", format(t0, "%Y-%m-%d %H:%M:%S %Z"))
  ri("Run", "Duration (minutes)", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2))
  ri("Run", "Workbook", basename(wb_path), "a copy is saved in this folder"); ri("Run", "Workbook schema", sget(S, "Schema version"))
  ri("Run", "Core ID", core); ri("Run", "Core name", ifelse(is.na(core_name), "", core_name))
  rows <- c(rows, cite_info_list("coffee"))   # how to cite: only the model that ran
  ri("Software", "R", R.version.string); ri("Software", "Platform", R.version$platform)
  rows <- c(rows, fig_run_info_list())   # the figure settings actually used
  ri("Software", "coffee", vers("coffee")); ri("Software", "rice", vers("rice")); ri("Software", "rintcal", vers("rintcal")); ri("Software", "openxlsx", vers("openxlsx"))
  ri("Software", "GUIsmores wrapper", "v0 draft (coffee)")
  ri("Time scales", "Reference year for BP", "1950 C.E.", "14C BP and cal BP are years before 1950 C.E.; B.C.E./C.E. and BP are different scales and are never treated as equal")
  ri("Time scales", "B.C.E. convention", "no year 0", "cal BP = 1949 + B.C.E. number; cal BP = 1950 - C.E. year; cal BP = b2k - 50")
  ri("Time scales", "Dates converted by the tool", sum(R$rtype == "Date" & R$conversion != "none"), "see 'Conversion applied' in Rows_used")
  ri("Positions", "Meaning of Position", "an order number", "taken as entered (smallest = top); no unit conversion; used only for the order and for the figure")
  ri("Calibration", "Default curve (Settings)", sget(S, "Default calibration curve")); ri("Calibration", "Curves actually used", paste(sp$curves_used, collapse = ", "))
  ri("Calibration", "Post-bomb curve", cs$pbname, if (cs$pbcode > 0) paste0("passed to coffee as postbomb = ", cs$pbcode) else "")
  ri("Calibration", "Default reservoir offset (yr)", sget(S, "Default reservoir offset (yr)"), "applied to every 14C row (the Strat sheet has no per-row offset); subtracted from the 14C age (delta.R convention); not applied to calendar-age rows")
  ri("Calibration", "Default reservoir offset SD (yr)", sget(S, "Default reservoir offset SD (yr)"), "added in quadrature to the error of each 14C row")
  ri("Calibration", "14C age basis (Settings)", sget(S, "14C age basis"), "the Strat sheet has no d13C column: 14C BP ages are used as entered")
  ri("Calibration", "Interval probability", cs$prob)
  ri("Calibration", "Error model", cs$errmodel, "passed to coffee as normal = TRUE (Normal) or FALSE (Student-t, a=3, b=4) and also used for the Date_summary table")
  ri("Rows", "Rows in sheet", nrow(R)); ri("Rows", "Dated rows used", sum(M$rtype == "Date")); ri("Rows", "Undated levels used", sum(M$rtype == "Undated level")); ri("Rows", "Exact gaps used", sum(M$rtype == "Gap (exact)")); ri("Rows", "Normal gaps used", sum(M$rtype == "Gap (normal)"))
  ri("Rows", "Rows excluded", sum(R$include == "No"), paste(R$lab[R$include == "No"], collapse = ", "))
  ri("Rows", "Blocks (dates sharing a position)", if (sp$has_block) "yes" else "no")
  for (i in seq_len(nrow(sp$used))) {
    u <- sp$used[i, ]
    ri("coffee options", u$parameter, fmt_num(u$value_passed), paste0(u$source, if (!is.na(u$entered_value)) paste0("; entered: ", u$entered_value, " ", ifelse(is.na(u$entered_unit), "", u$entered_unit)) else ""))
  }
  ri("coffee options", "y.scale", "positions", "figure only: dates are drawn at their entered positions")
  ri("coffee options", "ask / prompts", "off", "ask = FALSE: no folder or value was created or changed through a question")
  ri("coffee result", "Stored iterations after burn-in and thinning", nrow(O))
  ri("coffee result", "Thinning used", ifelse(is.na(thin_used), if (!is.null(a$thinning)) a$thinning else "not reported", thin_used), if (!is.null(a$thinning)) "entered in Model_options" else "chosen by coffee from the autocorrelation of the energy")
  if (!all(is.na(ess$ess))) {
    ri("coffee result", "Smallest effective sample size", round(min(ess$ess, na.rm = TRUE)), paste0("row ", M$lab[ageM][which.min(ess$ess)], "; computed with coffee's IAT function; a rule of thumb asks for a few hundred or more"))
    ri("coffee result", "Effective sample size of the energy", round(ess$ess_energy))
  }
  if (!is.null(info) && !is.null(info$within.hpds)) ri("coffee result", "Mean share of model ages inside the dates' own ranges (coffee)", round(mean(info$within.hpds), 1), "coffee's own fit statistic (percent)")
  ri("Files", "coffee's own figure", ifelse(length(native_main), basename(native_main), "not saved"), "PDF")
  ri("Files", "Summary figure", paste(basename(figs), collapse = ", "))
  ri("Files", "coffee's own age file", paste0(core, "_ages.txt (in coffee_files)"), "NOT used for the tables: coffee 0.4.3 labels the 47.5th percentile as its upper limit (a defect in save.summaries); this tool computes the intervals from the stored iterations")
  ri("Reproducibility", "Seed", a$seed, "same seed + same inputs + same software versions is intended to repeat the run; this has not been verified")
  ri("Warnings", "Number of warnings", length(unique(iss$warnings)), "see the Warnings sheet")
  ri_df <- do.call(rbind, rows)

  xl <- file.path(folder, paste0(core, "_coffee_strat_results.xlsx"))
  res <- tryCatch({ build_results_workbook(xl, ri_df, ages_out, rows_out, iss$warnings, dsum, dsum_notes, guide = GUIDE_COFFEE_STRAT,
                                           extra = if (!is.null(gap_df)) list(Gaps = gap_df) else NULL, ages_name = "Modeled_ages", dates_name = "Rows_used"); TRUE },
                  error = function(e) { log_fun(paste0("The results workbook could not be written: ", conditionMessage(e), "\n")); FALSE })
  write.csv(ages_out, file.path(folder, paste0(core, "_coffee_strat_ages.csv")), row.names = FALSE)
  late <- setdiff(unique(iss$warnings), unique(iss$warnings)[seq_len(n_early_warnings)])
  if (length(late)) { log_fun("\nWARNINGS FROM THE RUN (also in the Warnings sheet):\n"); for (w in late) log_fun(paste0("  - ", w, "\n")) }
  log_fun(paste0("\nDONE. Results folder:\n  ", folder, "\n  Results workbook: ", basename(xl), if (!res) " (FAILED)" else "", "\n  Figures: ", paste(basename(c(figs, native_main)), collapse = ", "), "\n"))
  invisible(list(ok = res, folder = folder, workbook = xl, figures = figs, info = info))
}

# ================================================================ coffee (rings): wiggle-matching a tree
# ---------------------------------------------------------------- the Rings sheet
read_rings <- function(path, S, cs, iss, sheets) {
  sheet <- "Rings"
  D <- read_sheet(path, sheet)
  if (is.null(D)) { iss$errors <- c(iss$errors, "Sheet 'Rings' could not be read."); return(NULL) }
  hdr <- names(D)
  miss <- setdiff(RINGS_REQUIRED, hdr)
  if (length(miss)) {
    iss$errors <- c(iss$errors, paste0("Sheet 'Rings': required column(s) missing or misspelled: ", paste(miss, collapse = ", "), " -> headers must match the template exactly."))
    return(NULL)
  }
  g <- function(name) if (name %in% hdr) D[[name]] else rep(NA, nrow(D))
  keep <- if (nrow(D)) which(apply(cbind(g("Lab ID"), g("Ring number"), g("Age type"), g("Age"), g("Error"), g("Include in model")), 1, function(r) any(!is_blank(r)))) else integer()
  if (!length(keep)) { iss$errors <- c(iss$errors, "Sheet 'Rings': no data rows found -> enter the radiocarbon dates of the tree rings."); return(NULL) }
  xl_row <- keep + 1
  R <- data.frame(xl_row = xl_row, lab = trimws(as.character(g("Lab ID")[keep])), ring = num(g("Ring number")[keep]),
                  age_type = trimws(as.character(g("Age type")[keep])), age_in = num(g("Age")[keep]), err_in = num(g("Error")[keep]),
                  curve_in = trimws(as.character(g("Calibration curve")[keep])), include = trimws(as.character(g("Include in model")[keep])),
                  reason = trimws(as.character(g("Reason if excluded")[keep])), stringsAsFactors = FALSE)
  raw <- function(name) g(name)[keep]
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl_row[i], msg, fix)
  n <- nrow(R); seen <- character()
  R$is14c <- TRUE; R$curve_used <- NA_character_; R$curve_source <- NA_character_
  R$age_used <- NA_real_; R$err_used <- NA_real_; R$scale_used <- NA_character_; R$conversion <- ""; R$dR_used <- cs$dR; R$dSD_used <- cs$dSD; R$cc <- NA_real_
  for (i in seq_len(n)) {
    lab <- R$lab[i]
    if (is_blank(lab)) E("Lab ID", i, "Lab ID is blank", "give every row a unique Lab ID")
    else {
      if (lab %in% seen) E("Lab ID", i, paste0("duplicate Lab ID '", lab, "'"), "Lab IDs must be unique")
      if (grepl(COFFEE_BAD_ID, lab)) E("Lab ID", i, paste0("Lab ID '", lab, "' contains a comma, quotation mark, apostrophe or #"), "remove it (it would break coffee's input file)")
      seen <- c(seen, lab)
    }
    if (is_blank(raw("Ring number")[i]) || is.na(R$ring[i])) E("Ring number", i, paste0("'", if (is_blank(raw("Ring number")[i])) "" else raw("Ring number")[i], "' is not a number"), "enter the ring number counted from the innermost ring (0) outward")
    else if (R$ring[i] < 0 || R$ring[i] != round(R$ring[i])) E("Ring number", i, "the ring number must be a whole number of 0 or more", "count rings from the innermost ring (0) outward")
    inc <- R$include[i]
    if (is_blank(inc) || !(inc %in% c("Yes", "No"))) E("Include in model", i, paste0("'", if (is_blank(inc)) "" else inc, "' is not Yes or No"), "every row needs Yes or No")
    else if (inc == "No" && is_blank(R$reason[i])) E("Reason if excluded", i, "a reason is required when Include in model is No", "for example: contaminated")
    at <- R$age_type[i]
    if (is_blank(at) || !(at %in% RGUI_14C_TYPES)) { E("Age type", i, paste0("'", if (is_blank(at)) "" else at, "' is not allowed for tree rings"), "use 14C BP, F14C or pMC (the tree's age is found by matching radiocarbon ages to the curve)"); next }
    bad <- FALSE
    if (is_blank(raw("Age")[i]) || is.na(R$age_in[i])) { E("Age", i, paste0("'", if (is_blank(raw("Age")[i])) "" else raw("Age")[i], "' is not a number"), "enter the age value"); bad <- TRUE }
    if (is_blank(raw("Error")[i]) || is.na(R$err_in[i])) { E("Error", i, "Error is blank or not a number", "enter the 1 standard deviation error"); bad <- TRUE }
    else if (R$err_in[i] <= 0) { E("Error", i, "Error must be greater than 0", "enter the reported 1 standard deviation error"); bad <- TRUE }
    if (bad) next
    a <- R$age_in[i]
    if (at %in% c("F14C", "pMC") && a <= 0) { E("Age", i, paste0(at, " must be greater than 0"), "check the value"); next }
    if (!is_blank(R$curve_in[i]) && !(R$curve_in[i] %in% RGUI_CURVES)) { E("Calibration curve", i, paste0("'", R$curve_in[i], "' is not in the curve list"), "choose from the drop-down or leave blank for the default"); next }
    cv <- coffee_curve(R$curve_in[i], cs$default_curve, iss, sheet, hdr, xl_row[i])
    if (is.na(cv$curve)) { E("Calibration curve", i, "no curve given and no default calibration curve in Settings", "fill in the Default calibration curve in Settings"); next }
    cnv <- coffee_convert_age(at, a, R$err_in[i])
    R$age_used[i] <- cnv$age; R$err_used[i] <- cnv$err; R$scale_used[i] <- cnv$scale; R$conversion[i] <- cnv$conv
    R$curve_used[i] <- cv$curve; R$curve_source[i] <- cv$source
    if (cv$curve %in% names(COFFEE_CC)) R$cc[i] <- unname(COFFEE_CC[cv$curve])
    if (cnv$age - cs$dR < 1) E("Age", i, "this age is post-bomb or too close to modern after the reservoir offset", "wiggle-matching of post-bomb tree rings is not supported in this version")
  }
  R
}

rings_prepare <- function(ctx, iss) {
  S <- ctx$S
  cs <- coffee_common_settings(S, iss)
  if (is.na(cs$prob)) cs$prob <- 0.95
  R <- read_rings(ctx$rd, S, cs, iss, ctx$sheets)
  check_settings(S, iss, "Run coffee (rings)", TRUE)
  if (is.null(R) || length(iss$errors)) return(NULL)
  sheet <- "Rings"; hdr <- c("Lab ID", "Ring number", "Age type", "Age", "Error", "Calibration curve", "Include in model", "Reason if excluded", "Notes")
  M <- R[R$include == "Yes", , drop = FALSE]
  if (nrow(M) < 3) { iss$errors <- c(iss$errors, "Sheet 'Rings': wiggle-matching needs at least three rows with Include in model = Yes."); return(NULL) }
  for (k in seq_len(nrow(M))[-1]) if (M$ring[k] >= M$ring[k - 1]) {
    add_error(iss, sheet, hdr, "Ring number", M$xl_row[k], paste0("ring number ", fmt_num(M$ring[k]), " is not lower than the ring above it (", fmt_num(M$ring[k - 1]), ")"), "list the youngest ring (highest number) first; the ring numbers must decrease down the sheet and each ring may appear only once")
    break
  }
  cu <- unique(M$curve_used)
  if (length(cu) > 1) iss$errors <- c(iss$errors, paste0("Sheet 'Rings': coffee matches a tree against ONE calibration curve, but these rows use ", paste(cu, collapse = " and "), " -> use one curve for all rows."))
  if (length(iss$errors)) return(NULL)
  if (cs$pbname != "none") add_warning(iss, paste0("Settings: the post-bomb curve ", cs$pbname, " is NOT used for tree rings. In coffee 0.4.3 with rintcal 1.4.2, a post-bomb curve passed to rings() replaces the whole calibration curve with the bomb curve (about 70 years long), which cannot match a pre-bomb tree. The ring ages are matched against the normal calibration curve."))
  if (length(iss$errors)) return(NULL)
  if (identical(sget(S, "Core ID"), "Ulandryk")) iss$errors <- c(iss$errors, "Sheet 'Settings': Core ID 'Ulandryk' is the name of coffee's own example tree (coffee would copy its example file over yours) -> choose another Core ID.")
  opts <- read_model_options(ctx$rd, "coffee (rings)", iss)
  po <- parse_bacon_options(opts, 1, iss, tbl = COFFEE_RINGS_OPTS, label = "coffee (rings)", pkg = "coffee 0.4.3", hint = "")
  a <- po$args
  if (!is.null(a$age.steps) && a$age.steps > 5) add_warning(iss, paste0("age.steps = ", a$age.steps, " yr is coarse: the match is only calculated every ", a$age.steps, " years."))
  if (!is.null(a$cutoff) && a$cutoff >= 0.01) add_warning(iss, "cutoff is large: probabilities below it are dropped, which can cut off the tails of the result.")
  fm <- function(x) vapply(x, function(v) format(v, digits = 12, scientific = FALSE, trim = TRUE), character(1))
  csv <- data.frame(`lab ID` = M$lab, age = fm(M$age_used), error = fm(M$err_used), ring = fm(M$ring), cc = fm(M$cc), check.names = FALSE, stringsAsFactors = FALSE)
  names(csv)[1] <- "lab ID"
  list(rows = R, M = M, csv = csv, args = a, used = po$used, cs = cs, curve = cu, cc = unname(COFFEE_CC[cu]))
}

# highest-density ranges of a gridded probability curve (yr, prob): the smallest set of grid points holding 'prob' of the mass,
# joined into ranges when they are neighbors on the grid. Returns data.frame(lo, hi, share) with share = fraction of the interval's mass.
grid_hpd <- function(yr, p, prob, step) {
  p <- p / sum(p)
  o <- order(p, decreasing = TRUE); k <- which(cumsum(p[o]) >= prob)[1]
  sel <- sort(o[seq_len(k)]); x <- yr[sel]
  br <- c(0, which(diff(x) > 1.5 * step), length(x))
  do.call(rbind, lapply(seq_len(length(br) - 1), function(i) {
    ii <- sel[(br[i] + 1):br[i + 1]]
    data.frame(lo = min(yr[ii]), hi = max(yr[ii]), share = sum(p[ii]) / sum(p[sel]))
  }))
}

draw_rings_summary <- function(P, M, best, curve, prob, step, title, ref_text) {
  # P: posterior of the innermost ring's age (yr, prob); M: used rows; best: modal age of ring 0; curve: calibration curve matrix or NULL
  op <- par(no.readonly = TRUE); on.exit(par(op))
  layout(matrix(1:2, ncol = 1), heights = c(0.55, 0.45)); fig_cex()
  par(mar = c(4, 6.5, 3, 2), mgp = c(4.6, 0.7, 0))
  xr <- best - range(M$ring); xr <- c(min(xr), max(xr))
  xl <- xr + c(-1, 1) * max(60, 0.15 * diff(xr))
  yr14 <- c(M$age_used - 2 * M$err_used, M$age_used + 2 * M$err_used)
  if (!is.null(curve)) { ci <- which(curve[, 1] >= xl[1] & curve[, 1] <= xl[2]); yr14 <- c(yr14, curve[ci, 2] - curve[ci, 3], curve[ci, 2] + curve[ci, 3]) }
  yl14 <- range(yr14); yl14[2] <- yl14[2] + 0.14 * diff(yl14)   # a band of headroom above the data for the legend (top right)
  plot(NA, xlim = xl, ylim = yl14, xlab = "", ylab = "14C age (14C yr BP)", main = title, cex.main = fig_fit(title, 1.2, par("din")[1] * 0.95, font = 2), bty = "l", las = 1)
  title(xlab = "Age (cal BP = years before 1950 C.E.)", line = 2.6)
  if (!is.null(curve) && length(ci)) { polygon(c(curve[ci, 1], rev(curve[ci, 1])), c(curve[ci, 2] - curve[ci, 3], rev(curve[ci, 2] + curve[ci, 3])), col = fcol("good", 0.3), border = NA); lines(curve[ci, 1], curve[ci, 2], col = fcol("good", 0.9)) }
  xs <- best - M$ring
  segments(xs, M$age_used - M$err_used, xs, M$age_used + M$err_used, lwd = 2, col = fcol("fg"))
  points(xs, M$age_used, pch = 16, col = fcol("fg"))
  flegend("topright", bty = "n", cex = 0.8, strip = TRUE, legend = c("calibration curve +/- 1 sd", "dates placed at the best-fitting age (+/- 1 sd)"), col = c(fcol("good", 0.9), fcol("fg")), lwd = c(6, 2), pch = c(NA, 16))
  par(mar = c(7, 6.5, 1, 2), mgp = c(4.6, 0.7, 0))
  h <- grid_hpd(P[, 1], P[, 2], prob, step)
  plot(P[, 1], P[, 2] / sum(P[, 2]) / step, type = "n", xlab = "", ylab = "Probability per year", bty = "l", las = 1)
  title(xlab = "Age of the innermost ring (ring 0), cal BP", line = 2.6)
  pp <- P[, 2] / sum(P[, 2]) / step
  polygon(c(P[1, 1], P[, 1], P[nrow(P), 1]), c(0, pp, 0), col = fcol("fill", 0.5), border = fcol("edge"))
  for (i in seq_len(nrow(h))) { ii <- P[, 1] >= h$lo[i] & P[, 1] <= h$hi[i]; polygon(c(h$lo[i], P[ii, 1], h$hi[i]), c(0, pp[ii], 0), col = fcol("edge", 0.55), border = NA) }
  abline(v = best, lty = 2, col = fcol("fg"))
  flegend("topright", bty = "n", cex = 0.8, strip = TRUE, legend = c(paste0("best age (mode): ", fmt_num(best), " cal BP"), paste0(round(100 * prob), "% range(s)")), lty = c(2, NA), pch = c(NA, 15), col = c(fcol("fg"), fcol("edge", 0.55)))
  fmtext(ref_text, side = 1, line = 5.2, cex = 0.6, adj = 0)
}

GUIDE_COFFEE_RINGS <- c(
  "DRAFT guide: how to read these results (coffee, tree rings / wiggle-match). This text is a placeholder and will be rewritten and reviewed before release.",
  "The tree's radiocarbon dates sit at known distances apart (the ring numbers). coffee slides that pattern along the calibration curve and finds the calendar age of the innermost ring (ring 0) at which the pattern fits best. Match_summary gives that age as a best value (the mode), mean, median and probability range(s), in cal BP = calendar years before 1950 C.E., with C.E./B.C.E. labels.",
  "If the result has more than one separate range, the wiggles of the curve allow more than one fit: the tree's age is ambiguous, and the single best value should not be quoted alone.",
  "Ring_ages gives the age of every ring that was dated (ring 0's age minus the ring number), with the range, a fit check (the share of the model's ages inside the date's own calibrated range) and the offset (how many standard deviations the date lies from the calibration curve at the best age; above 2 deserves a look).",
  "Date_summary lists every date as calibrated on its own, in the layout of a published radiocarbon table. Posterior holds the full probability curve of ring 0's age.",
  "Rows_used lists every row of the Rings sheet, including excluded ones, with the conversions, curve and reservoir offset actually used.",
  "Run_info records how to cite the model that ran, software versions and every option passed to coffee. This method calculates the answer on a grid of years; it uses no random numbers, so repeating a run gives the same result.",
  "Not checked by this tool: whether the ring counting is right, whether the dates came from rings of the same tree, whether a constant reservoir offset is appropriate, or whether the calibration curve suits the tree's region. Those are scientific judgments."
)

# hooks (for testing): rings = function replacing coffee::rings, ccurve = function replacing rintcal::ccurve, calibrate, skip_packages
run_coffee_rings <- function(wb_path, outdir = NULL, hooks = list()) {
  LOG <- character()
  log_fun <- function(txt) { cat(txt); LOG <<- c(LOG, txt) }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  t0 <- Sys.time()
  wb_path <- normalizePath(wb_path, winslash = "/", mustWork = FALSE)
  if (is.null(outdir)) outdir <- file.path(dirname(wb_path), "Results")
  log_fun(paste0("== coffee (rings) run == ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\nWorkbook: ", wb_path, "\n"))

  iss <- new_issues()
  ctx <- coffee_open(wb_path, iss, "Rings")
  rp <- if (!is.null(ctx)) rings_prepare(ctx, iss) else NULL
  ok <- report_issues(iss, log_fun)
  if (!ok || is.null(rp)) {
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    pf <- file.path(outdir, paste0(tools::file_path_sans_ext(basename(wb_path)), "_PROBLEMS_", stamp, ".txt"))
    try(writeLines(LOG, pf), silent = TRUE)
    log_fun(paste0("\nNothing was run. The list above was saved to: ", pf, "\n"))
    return(list(ok = FALSE, folder = NULL))
  }
  S <- ctx$S; n_early_warnings <- length(unique(iss$warnings))
  core <- sget(S, "Core ID"); core_name <- sget(S, "Core name")

  if (!isTRUE(hooks$skip_packages)) {
    miss <- rgui_ensure_packages(c("openxlsx", "rice", "rintcal", "coffee"), log_fun)
    if (length(miss)) {
      log_fun(paste0("\nThese R packages are missing and could not be installed automatically: ", paste(miss, collapse = ", "),
                     "\nInstall them (see the installation guide) or send this log to the person helping you.\n"))
      return(list(ok = FALSE, folder = NULL))
    }
  }

  folder <- file.path(outdir, paste0(core, "_coffee_rings_", stamp))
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

  workdir <- file.path(folder, "coffee_files")
  dir.create(file.path(workdir, core), recursive = TRUE, showWarnings = FALSE)
  csvf <- file.path(workdir, core, paste0(core, ".csv"))
  writeLines(c(paste(names(rp$csv), collapse = ","), apply(rp$csv, 1, paste, collapse = ",")), csvf)
  log_fun(paste0("Wrote coffee input file with ", nrow(rp$csv), " rows: ", csvf, "\n"))

  a <- rp$args; cs <- rp$cs; M <- rp$M
  call_args <- list(name = core, tree.dir = workdir, normal = cs$normal, delta.R = cs$dR, delta.STD = cs$dSD, ask = FALSE, age.steps = a$age.steps,
                    cutoff = a$cutoff, prob = cs$prob, cc = rp$cc, postbomb = FALSE, BCAD = FALSE, times = a$times, talk = TRUE, draw = FALSE)
  rings_fun <- hooks$rings %||% coffee::rings
  log_fun("Running coffee (rings)...\n")
  run_err <- NULL
  res <- tryCatch(
    withCallingHandlers(do.call(rings_fun, call_args),
                        message = function(m) { cat(conditionMessage(m)); invokeRestart("muffleMessage") },
                        warning = function(w) { cat("R warning: ", conditionMessage(w), "\n", sep = ""); invokeRestart("muffleWarning") }),
    error = function(e) { run_err <<- conditionMessage(e); cat("\ncoffee stopped with this message:\n  ", conditionMessage(e), "\n", sep = ""); NULL })
  try(grDevices::graphics.off(), silent = TRUE)
  probf <- file.path(workdir, core, paste0(core, "_probs.txt"))
  P <- NULL
  if (!is.null(res) && !is.null(res$probs)) P <- as.matrix(res$probs)
  else if (file.exists(probf)) P <- tryCatch(as.matrix(utils::read.table(probf, header = TRUE, sep = "\t")), error = function(e) NULL)
  if (is.null(P) || nrow(P) < 2) {
    log_fun(paste0("\nThe run did not finish (or the result is empty). See run_log.txt in ", folder, ".\n"))
    if (!is.null(run_err) && grepl("subscript|NA|missing value|argument is of length zero", run_err))
      log_fun("Hint: this usually means the dates cannot be matched to the calibration curve in the range searched (check the ages, ring numbers and curve).\n")
    return(list(ok = FALSE, folder = folder))
  }
  P <- P[, 1:2, drop = FALSE]
  step <- a$age.steps
  log_fun(paste0("Read the match result: ", nrow(P), " grid points kept.\n"))
  if (!is.null(run_err)) {
    msg <- paste0("coffee stopped at the end of its run with the message '", run_err, "', but it had already written its ring-age probabilities, and this tool used them (", nrow(P), " grid points).")
    if (grepl("postbomb", run_err, ignore.case = TRUE)) msg <- paste0(msg, " This message comes from coffee's closing fit step, which asks rice for the calibration of a date without a post-bomb curve; the youngest 14C ages of this tree are near the modern end of the curve. coffee's own closing figure was skipped; this tool's summary figure is unaffected.")
    else msg <- paste0(msg, " Check the result with care and send the log to the person helping you if it looks wrong.")
    add_warning(iss, msg); log_fun(paste0("\nNote: ", msg, "\n"))
  }

  # own summaries of the posterior of ring 0's age (renormalized after coffee's cutoff)
  pr <- P[, 2] / sum(P[, 2])
  best <- P[which.max(P[, 2]), 1]
  mean_age <- sum(P[, 1] * pr); cdf <- cumsum(pr)
  med_age <- P[which(cdf >= 0.5)[1], 1]
  hp <- grid_hpd(P[, 1], P[, 2], cs$prob, step)
  if (nrow(hp) > 1) add_warning(iss, paste0("The match has ", nrow(hp), " separate ranges for the age of the innermost ring (", paste0(fmt_num(hp$lo), " to ", fmt_num(hp$hi), collapse = "; "), " cal BP): the wiggle pattern fits at more than one place, so the tree's age is ambiguous. Do not quote the single best value alone."))
  if (!is.null(a$cutoff) && max(pr) > 0 && (pr[1] > 0.05 * max(pr) || pr[length(pr)] > 0.05 * max(pr)))
    add_warning(iss, "The probability is still high at the edge of the result: the search range may be too narrow. Raise 'times' in Model_options and run again.")
  pblab <- sprintf("%d%%", round(100 * cs$prob))

  # per-ring table
  nR <- nrow(M)
  offs <- if (!is.null(res$offset) && length(res$offset) == nR) res$offset else rep(NA_real_, nR)
  fits <- if (!is.null(res$fit) && length(res$fit) == nR) res$fit else rep(NA_real_, nR)
  rng_txt <- function(shift) paste0(fmt_num(round(hp$lo - shift)), " to ", fmt_num(round(hp$hi - shift)), collapse = "; ")
  ages_out <- data.frame(`Sheet row` = M$xl_row, `Lab ID` = M$lab, `Ring number` = M$ring, `Age passed to coffee (14C BP)` = round(M$age_used, 2), `Error passed (1 sd)` = round(M$err_used, 2), check.names = FALSE, stringsAsFactors = FALSE)
  ages_out[["Best age of this ring (mode) cal BP"]] <- best - M$ring
  ages_out[["Median cal BP"]] <- med_age - M$ring
  ages_out[["Mean cal BP"]] <- round(mean_age - M$ring, 1)
  ages_out[[paste0(pblab, " range(s) cal BP")]] <- vapply(M$ring, rng_txt, character(1))
  ages_out[["Best age as C.E./B.C.E."]] <- cal_bp_label(best - M$ring)
  ages_out[["Offset from the curve at the best age (sd)"]] <- round(offs, 2)
  ages_out[[paste0("Share of model ages inside the date's own ", pblab, " calibrated range (%)")]] <- round(fits, 1)
  hi_off <- which(!is.na(offs) & offs > 2)
  if (length(hi_off)) add_warning(iss, paste0("At the best-fitting age these dates lie more than 2 standard deviations from the calibration curve: ", paste0(M$lab[hi_off], " (", round(offs[hi_off], 1), ")", collapse = ", "), ". Check them (contamination, wrong ring number, reservoir offset)."))

  # Match_summary
  ms <- data.frame(Quantity = c("Best age of the innermost ring, ring 0 (mode)", "Median", "Mean", paste0(pblab, " range(s)"), "Number of separate ranges", paste0("Youngest dated ring (", fmt_num(max(M$ring)), "): best age"), paste0("Oldest dated ring (", fmt_num(min(M$ring)), "): best age")),
                   `cal BP` = c(fmt_num(best), fmt_num(med_age), fmt_num(round(mean_age, 1)), paste0(fmt_num(hp$lo), " to ", fmt_num(hp$hi), collapse = "; "), as.character(nrow(hp)), fmt_num(best - max(M$ring)), fmt_num(best - min(M$ring))),
                   `C.E./B.C.E.` = c(cal_bp_label(best), cal_bp_label(med_age), cal_bp_label(mean_age), paste0(cal_bp_label(hp$hi), " to ", cal_bp_label(hp$lo), collapse = "; "), "", cal_bp_label(best - max(M$ring)), cal_bp_label(best - min(M$ring))),
                   check.names = FALSE, stringsAsFactors = FALSE)
  post_out <- data.frame(`Age of ring 0 (cal BP)` = P[, 1], Probability = signif(pr, 6), `C.E./B.C.E.` = cal_bp_label(P[, 1]), check.names = FALSE, stringsAsFactors = FALSE)

  # dates calibrated on their own
  Dall <- rp$rows
  Dall$pos <- Dall$ring; Dall$depth_cm <- Dall$ring; Dall$material <- NA_character_; Dall$d13c_in <- NA_real_
  cr <- cal_range_table(Dall, cs$prob, 0, hooks$calibrate %||% default_calibrate, log_fun, normal = cs$normal)
  for (i in which(grepl("^could not be calibrated", cr$cal_note))) add_warning(iss, paste0("Rings row ", Dall$xl_row[i], " (", Dall$lab[i], "): calibrated range not shown. ", cr$cal_note[i]))
  rngs <- attr(cr, "ranges")
  Dall2 <- cbind(Dall, cr)
  dsum <- build_date_summary(Dall2, rngs, cs$prob)
  names(dsum)[names(dsum) == "Depth (cm)"] <- "Ring number"
  dsum[["Material"]] <- NULL
  rice_ver <- tryCatch(as.character(utils::packageVersion("rice")), error = function(e) "(version not available)")
  dsum_notes <- DATE_SUMMARY_FOOTNOTES(cs$prob, rp$curve, rice_ver, cs$errmodel, model = "coffee")
  dsum_notes[2] <- "Ring number counts from the innermost ring (0) outward, as entered in the Rings sheet."

  # rows used
  R <- rp$rows
  rows_out <- data.frame(`Sheet row` = R$xl_row, `Lab ID` = R$lab, `In model` = ifelse(R$include == "Yes", "yes", "no (excluded)"), `Reason if excluded` = ifelse(is_blank(R$reason), "", R$reason),
                         `Ring number` = R$ring, `Age type entered` = ifelse(is_blank(R$age_type), "", R$age_type), `Age entered` = R$age_in, `Error entered` = R$err_in,
                         `Age passed to coffee` = round(R$age_used, 3), `Error passed to coffee` = round(R$err_used, 3), `Scale passed` = ifelse(is.na(R$scale_used), "", R$scale_used),
                         `Conversion applied` = R$conversion, `Curve used` = ifelse(is.na(R$curve_used), "", R$curve_used), `Curve source` = ifelse(is.na(R$curve_source), "", R$curve_source),
                         `Curve code passed (cc)` = R$cc, `Reservoir offset used (yr)` = R$dR_used, `Reservoir offset SD used (yr)` = R$dSD_used,
                         `Calibrated range(s) (cal BP)` = Dall2$cal_ranges, `Weighted mean age (cal BP)` = round(Dall2$wmean), check.names = FALSE, stringsAsFactors = FALSE)

  # figures
  fig_title <- paste0(if (is.na(core_name)) core else core_name, " - coffee tree-ring wiggle-match")
  ref_text <- "cal BP = calendar years before 1950 C.E. Ring 0 is the innermost ring; ring numbers increase outward (toward younger wood)."
  ccm <- tryCatch((hooks$ccurve %||% rintcal::ccurve)(rp$cc, FALSE), error = function(e) NULL)
  figs <- character(); fig_err <- NULL
  figs <- fig_save(folder, paste0(core, "_coffee_rings_summary"), function() { draw_rings_summary(P, M, best, ccm, cs$prob, step, fig_title, ref_text) }, 10, 9, iss)
  # coffee's own figure
  native_main <- file.path(folder, paste0(core, "_coffee_rings_native_figure.pdf"))
  dr <- tryCatch({
    drf <- hooks$draw_rings %||% utils::getFromNamespace("draw.rings", "coffee")
    grDevices::pdf(native_main, width = 8, height = 10)
    drf(name = core, dat = if (!is.null(res$dates)) res$dates else NULL, out = P, cc = ccm, normal = cs$normal, BCAD = FALSE)
    grDevices::dev.off(); TRUE
  }, error = function(e) { try(grDevices::dev.off(), silent = TRUE); try(unlink(native_main), silent = TRUE); if (is.null(run_err)) add_warning(iss, paste0("coffee's own figure could not be drawn: ", conditionMessage(e), " (this tool's summary figure is unaffected).")); FALSE })
  if (!isTRUE(dr)) native_main <- character()

  # Run_info
  vers <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not available")
  rows <- list()
  ri <- function(sec, item, val, note = "") rows[[length(rows) + 1]] <<- data.frame(Section = sec, Item = item, Value = as.character(val), Note = note, stringsAsFactors = FALSE)
  ri("Run", "Model", "coffee (tree rings, rings)"); ri("Run", "Started", format(t0, "%Y-%m-%d %H:%M:%S %Z"))
  ri("Run", "Duration (minutes)", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2))
  ri("Run", "Workbook", basename(wb_path), "a copy is saved in this folder"); ri("Run", "Workbook schema", sget(S, "Schema version"))
  ri("Run", "Core ID", core); ri("Run", "Core name", ifelse(is.na(core_name), "", core_name))
  rows <- c(rows, cite_info_list("coffee"))   # how to cite: only the model that ran
  ri("Software", "R", R.version.string); ri("Software", "Platform", R.version$platform)
  rows <- c(rows, fig_run_info_list())   # the figure settings actually used
  ri("Software", "coffee", vers("coffee")); ri("Software", "rice", vers("rice")); ri("Software", "rintcal", vers("rintcal")); ri("Software", "openxlsx", vers("openxlsx"))
  ri("Software", "GUIsmores wrapper", "v0 draft (coffee)")
  ri("Time scales", "Reference year for BP", "1950 C.E.", "14C BP and cal BP are years before 1950 C.E.; B.C.E./C.E. and BP are different scales and are never treated as equal")
  ri("Time scales", "B.C.E. convention", "no year 0", "cal BP = 1949 + B.C.E. number; cal BP = 1950 - C.E. year")
  ri("Time scales", "Dates converted by the tool", sum(R$conversion != "none"), "see 'Conversion applied' in Rows_used")
  ri("Calibration", "Default curve (Settings)", sget(S, "Default calibration curve")); ri("Calibration", "Curve used for the match", rp$curve, paste0("coffee curve code ", rp$cc, "; one curve for the whole tree"))
  ri("Calibration", "Post-bomb curve", cs$pbname, if (cs$pbcode > 0) "not used for tree rings: coffee rings() would replace the whole calibration curve by the bomb curve (rintcal 1.4.2); post-bomb ring ages are refused in this version" else "")
  ri("Calibration", "Default reservoir offset (yr)", sget(S, "Default reservoir offset (yr)"), "passed to coffee as delta.R: a constant offset subtracted from every 14C age")
  ri("Calibration", "Default reservoir offset SD (yr)", sget(S, "Default reservoir offset SD (yr)"), "passed as delta.STD: added in quadrature to every error")
  ri("Calibration", "14C age basis (Settings)", sget(S, "14C age basis"), "the Rings sheet has no d13C column: 14C BP ages are used as entered")
  ri("Calibration", "Interval probability", cs$prob)
  ri("Calibration", "Error model", cs$errmodel, "passed to coffee as normal = TRUE (Normal) or FALSE (Student-t, a=3, b=4) and also used for the Date_summary table")
  ri("Rows", "Rows in sheet", nrow(R)); ri("Rows", "Dated rings used", nR); ri("Rows", "Rows excluded", sum(R$include == "No"), paste(R$lab[R$include == "No"], collapse = ", "))
  ri("Rows", "Rings spanned by the dates", max(M$ring) - min(M$ring))
  for (i in seq_len(nrow(rp$used))) {
    u <- rp$used[i, ]
    ri("coffee options", u$parameter, fmt_num(u$value_passed), paste0(u$source, if (!is.na(u$entered_value)) paste0("; entered: ", u$entered_value, " ", ifelse(is.na(u$entered_unit), "", u$entered_unit)) else ""))
  }
  ri("coffee options", "ask / prompts", "off", "ask = FALSE: no folder or value was created or changed through a question")
  ri("coffee options", "draw", "FALSE", "coffee's own figure is drawn separately by this tool so that a drawing problem cannot lose the result")
  ri("coffee result", "Best age of ring 0 (mode, cal BP)", fmt_num(best)); ri("coffee result", paste0(pblab, " range(s) of ring 0 (cal BP)"), paste0(fmt_num(hp$lo), " to ", fmt_num(hp$hi), collapse = "; "))
  ri("coffee result", "Separate ranges", nrow(hp)); ri("coffee result", "Grid points kept", nrow(P), "after coffee's cutoff; this tool renormalizes the kept probabilities before computing its summaries")
  if (!is.null(res$fit)) ri("coffee result", "Mean share of model ages inside the dates' own ranges (coffee)", round(mean(res$fit), 1), "coffee's own fit statistic (percent)")
  ri("Files", "coffee's own figure", ifelse(length(native_main), basename(native_main), "not saved"), "PDF")
  ri("Files", "Summary figure", paste(basename(figs), collapse = ", "))
  ri("Reproducibility", "Random numbers", "none", "the match is calculated on a grid of years; repeating the run gives the same result")
  ri("Warnings", "Number of warnings", length(unique(iss$warnings)), "see the Warnings sheet")
  ri_df <- do.call(rbind, rows)

  xl <- file.path(folder, paste0(core, "_coffee_rings_results.xlsx"))
  res_ok <- tryCatch({ build_results_workbook(xl, ri_df, ms, rows_out, iss$warnings, dsum, dsum_notes, guide = GUIDE_COFFEE_RINGS,
                                              extra = list(Ring_ages = ages_out, Posterior = post_out), ages_name = "Match_summary", dates_name = "Rows_used"); TRUE },
                      error = function(e) { log_fun(paste0("The results workbook could not be written: ", conditionMessage(e), "\n")); FALSE })
  write.csv(ages_out, file.path(folder, paste0(core, "_coffee_rings_ring_ages.csv")), row.names = FALSE)
  late <- setdiff(unique(iss$warnings), unique(iss$warnings)[seq_len(n_early_warnings)])
  if (length(late)) { log_fun("\nWARNINGS FROM THE RUN (also in the Warnings sheet):\n"); for (w in late) log_fun(paste0("  - ", w, "\n")) }
  log_fun(paste0("\nDONE. Results folder:\n  ", folder, "\n  Results workbook: ", basename(xl), if (!res_ok) " (FAILED)" else "", "\n  Figures: ", paste(basename(c(figs, native_main)), collapse = ", "), "\n"))
  invisible(list(ok = res_ok, folder = folder, workbook = xl, figures = figs))
}
