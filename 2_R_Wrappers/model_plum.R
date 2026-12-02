# GUIsmores - rplum wrapper, v0 (first draft)
# Reads the input workbook (see rgui_common.R), runs rplum::Plum non-interactively (Pb-210, optionally with 14C and calendar-age dates),
# and writes the standard results folder. Nothing is guessed: every value passed to rplum is written to the Run_info sheet.
# Written against the rplum 1.1.0 / rbacon 4.0.0 sources; NOT yet run on the real packages.

PLUM_OPTS <- list(
  thick        = list(kind = "depth", default = 1,     note = "section thickness (package default 1 cm)"),
  acc.shape    = list(kind = "plain", default = 1.5,   note = "accumulation-rate prior shape"),
  acc.mean     = list(kind = "rate",  default = 10,    note = "accumulation-rate prior mean (package default 10 yr/cm)"),
  mem.strength = list(kind = "plain", default = 10,    note = "memory prior strength"),
  mem.mean     = list(kind = "plain", default = 0.5,   note = "memory prior mean, between 0 and 1"),
  phi.shape    = list(kind = "plain", default = 2,     note = "prior shape of the Pb-210 influx (package default 2)"),
  phi.mean     = list(kind = "plain", default = 50,    note = "prior mean of the Pb-210 influx (package default 50)"),
  s.shape      = list(kind = "plain", default = 5,     note = "prior shape of the supported Pb-210 (package default 5)"),
  s.mean       = list(kind = "plain", default = 10,    note = "prior mean of the supported Pb-210, Bq/kg (package default 10)"),
  Al           = list(kind = "plain", default = 0.1,   note = "minimum distinguishable unsupported activity (package default 0.1)"),
  hiatus.max   = list(kind = "years", default = 10000, note = "maximum hiatus length, uniform prior (used only if the Structure sheet has a Hiatus)"),
  ssize        = list(kind = "count", default = 4000,  note = "number of MCMC iterations kept (package default 4000)"),
  burnin       = list(kind = "count", default = NA,    note = "burn-in iterations (package default min(500, ssize))"),
  seed         = list(kind = "count", default = NA,    note = "random seed (blank = generated and recorded)")
)

PB_REQUIRED <- c("Lab ID", "Depth", "Thickness", "Dry bulk density (g/cm3)", "Pb-210 activity", "Pb-210 SD")

# ---------------------------------------------------------------- the Pb210 sheet
# Returns a data.frame sorted by depth (cm), or NULL when the sheet cannot be used. Problems go into iss.
read_pb <- function(path, S, iss, sheets) {
  sheet <- "Pb210"
  if (!(sheet %in% sheets)) { iss$errors <- c(iss$errors, "Sheet 'Pb210' is missing -> rplum needs it (copy it from the template workbook)."); return(NULL) }
  D <- read_sheet(path, sheet)
  if (is.null(D)) { iss$errors <- c(iss$errors, "Sheet 'Pb210' could not be read."); return(NULL) }
  hdr <- names(D)
  miss <- setdiff(PB_REQUIRED, hdr)
  if (length(miss)) {
    iss$errors <- c(iss$errors, paste0("Sheet 'Pb210': required column(s) missing or misspelled: ", paste(miss, collapse = ", "), " -> headers must match the template exactly."))
    return(NULL)
  }
  g <- function(name) if (name %in% hdr) D[[name]] else rep(NA, nrow(D))
  entry <- cbind(g("Lab ID"), g("Depth"), g("Thickness"), g("Dry bulk density (g/cm3)"), g("Pb-210 activity"), g("Pb-210 SD"), g("Ra-226 activity"), g("Ra-226 SD"))
  keep <- if (nrow(D)) which(apply(entry, 1, function(r) any(!is_blank(r)))) else integer()
  if (!length(keep)) { iss$errors <- c(iss$errors, "Sheet 'Pb210': no data rows found -> enter the Pb-210 measurements (at least 4 rows)."); return(NULL) }
  xl_row <- keep + 1
  f <- if (is_mm(S)) 0.1 else 1
  pos <- sget(S, "Depth position"); if (is.na(pos) || !(pos %in% c("top", "mid", "bottom"))) pos <- "mid"
  out <- data.frame(xl_row = xl_row, lab = trimws(as.character(g("Lab ID")[keep])), depth_in = num(g("Depth")[keep]), thick_in = num(g("Thickness")[keep]),
                    dens = num(g("Dry bulk density (g/cm3)")[keep]), pb = num(g("Pb-210 activity")[keep]), pbsd = num(g("Pb-210 SD")[keep]),
                    ra = num(g("Ra-226 activity")[keep]), rasd = num(g("Ra-226 SD")[keep]), stringsAsFactors = FALSE)
  raw <- function(name) g(name)[keep]
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl_row[i], msg, fix)
  seen <- character()
  for (i in seq_len(nrow(out))) {
    if (is_blank(out$lab[i])) E("Lab ID", i, "Lab ID is blank", "give every row a unique Lab ID")
    else {
      if (out$lab[i] %in% seen) E("Lab ID", i, paste0("duplicate Lab ID '", out$lab[i], "'"), "Lab IDs must be unique")
      if (grepl("[,\"]", out$lab[i])) E("Lab ID", i, paste0("Lab ID '", out$lab[i], "' contains a comma or quotation mark"), "remove them (they break rplum's input file)")
      seen <- c(seen, out$lab[i])
    }
    chk <- function(name, val, rawv, cond, msg, fix) if (is_blank(rawv) || is.na(val)) E(name, i, paste0("'", if (is_blank(rawv)) "" else rawv, "' is not a number"), "enter a number") else if (!cond(val)) E(name, i, msg, fix)
    chk("Depth", out$depth_in[i], raw("Depth")[i], function(v) v >= 0, "depth must be 0 or more", "enter a depth of 0 or more")
    chk("Thickness", out$thick_in[i], raw("Thickness")[i], function(v) v > 0, "thickness must be greater than 0", "enter the slice thickness (needed to find the slice bottom, which rplum requires)")
    chk("Dry bulk density (g/cm3)", out$dens[i], raw("Dry bulk density (g/cm3)")[i], function(v) v > 0, "density must be greater than 0", "enter the dry bulk density in g/cm3")
    chk("Pb-210 activity", out$pb[i], raw("Pb-210 activity")[i], function(v) v > 0, "activity must be greater than 0", "enter total Pb-210 in Bq/kg")
    chk("Pb-210 SD", out$pbsd[i], raw("Pb-210 SD")[i], function(v) v > 0, "SD must be greater than 0", "enter the 1 standard deviation")
    if (!is_blank(raw("Ra-226 activity")[i]) && is.na(out$ra[i])) E("Ra-226 activity", i, "not a number", "enter Bq/kg or leave blank")
    if (!is_blank(raw("Ra-226 SD")[i]) && (is.na(out$rasd[i]) || out$rasd[i] <= 0)) E("Ra-226 SD", i, "not a number greater than 0", "enter the 1 standard deviation or leave blank")
    if (is_blank(raw("Ra-226 activity")[i]) && !is_blank(raw("Ra-226 SD")[i])) E("Ra-226 activity", i, "Ra-226 SD is filled but Ra-226 activity is blank", "enter the activity (or clear the SD) for this row")
    if (!is.na(out$ra[i]) && out$ra[i] < 0) E("Ra-226 activity", i, "Ra-226 activity cannot be negative", "check the value")
    if (!is_blank(raw("Ra-226 activity")[i]) && is_blank(raw("Ra-226 SD")[i])) E("Ra-226 SD", i, "Ra-226 SD is required when Ra-226 activity is filled", "enter the 1 standard deviation")
  }
  # Ra-226: all rows or none (rplum reads it as two extra columns)
  has_ra <- !is_blank(raw("Ra-226 activity")) & !is_blank(raw("Ra-226 SD"))
  any_ra <- any(!is_blank(raw("Ra-226 activity")) | !is_blank(raw("Ra-226 SD")))
  if (any_ra && !all(has_ra))
    add_error(iss, sheet, hdr, "Ra-226 activity", NULL, paste0("Ra-226 is filled for only some rows (blank in row(s) ", paste(xl_row[!has_ra], collapse = ", "), ")"), "fill Ra-226 activity and SD for every row, or clear the Ra-226 columns")
  out$has_ra <- all(has_ra)
  # a known supported Pb-210 given once in Settings (value + SD): used as the Ra-226 of every slice (the workbook is not changed)
  out$ra_src <- if (out$has_ra[1]) "Pb210 sheet (Ra-226 columns)" else NA_character_
  SK <- "Supported Pb-210 (Bq/kg)"; SKSD <- "Supported Pb-210 SD (Bq/kg)"
  s_raw <- sget(S, SK); sd_raw <- sget(S, SKSD)
  srow <- function(key) { i <- match(key, names(S)); if (is.na(i)) NULL else i + 1 }
  shdr <- c("Setting", "Value")
  if (!is_blank(s_raw) || !is_blank(sd_raw)) {
    sv <- num(s_raw); sdv <- num(sd_raw); okk <- TRUE
    if (is_blank(s_raw)) { add_error(iss, "Settings", shdr, "Value", srow(SK), "the supported Pb-210 SD is filled but the supported Pb-210 value is blank", "enter the value (Bq/kg) or clear the SD"); okk <- FALSE }
    else if (is.na(sv) || sv <= 0) { add_error(iss, "Settings", shdr, "Value", srow(SK), paste0("'", s_raw, "' is not a number greater than 0"), "enter the supported Pb-210 in Bq/kg"); okk <- FALSE }
    if (is_blank(sd_raw)) { add_error(iss, "Settings", shdr, "Value", srow(SKSD), "the supported Pb-210 is given but its SD is blank", "enter the 1 standard deviation in Bq/kg"); okk <- FALSE }
    else if (is.na(sdv) || sdv <= 0) { add_error(iss, "Settings", shdr, "Value", srow(SKSD), paste0("'", sd_raw, "' is not a number greater than 0"), "enter the 1 standard deviation in Bq/kg"); okk <- FALSE }
    if (any_ra) { add_error(iss, "Settings", shdr, "Value", srow(SK), "a supported Pb-210 is given here and the Pb210 sheet also has Ra-226 values", "use one place only: clear the two 'Supported Pb-210' rows or clear the Ra-226 columns of the Pb210 sheet"); okk <- FALSE }
    if (okk) { out$ra <- sv; out$rasd <- sdv; out$has_ra <- TRUE; out$ra_src <- "Settings (one value for every slice)" }
  }
  dn <- which(!is.na(out$dens) & out$dens > 5)
  if (length(dn)) add_warning(iss, paste0("Sheet 'Pb210': dry bulk density above 5 g/cm3 in row(s) ", paste(out$xl_row[dn], collapse = ", "), " (", paste(fmt_num(out$dens[dn]), collapse = ", "), ") is impossible for sediment (usual values are 0.1 to 2); if the values are in kg/m3, divide them by 1000."))
  th <- out$thick_in * f
  out$thick_cm <- th
  out$top_cm <- switch(pos, mid = out$depth_in * f - th / 2, top = out$depth_in * f, bottom = out$depth_in * f - th)
  out$bottom_cm <- out$top_cm + th
  out$mid_cm <- out$top_cm + th / 2
  if (any(!is.na(out$top_cm) & out$top_cm < -1e-9))
    iss$errors <- c(iss$errors, paste0("Sheet 'Pb210': row(s) ", paste(out$xl_row[which(out$top_cm < -1e-9)], collapse = ", "), " give a slice top above the core surface (negative) -> check Depth, Thickness and Depth position."))
  if (length(iss$errors)) return(out)
  # plausibility of the activities (warnings only)
  pbw <- function(txt) add_warning(iss, paste0("Sheet 'Pb210': ", txt))
  ok_pb <- !is.na(out$pb) & !is.na(out$pbsd)
  w <- which(ok_pb & out$pbsd > out$pb)
  if (length(w)) pbw(paste0("the Pb-210 SD is larger than the activity in row(s) ", paste(out$xl_row[w], collapse = ", "), "; please check that the SD is the 1 standard deviation in Bq/kg (and not, for example, in different units)."))
  if (any(ok_pb) && max(out$pb[ok_pb]) < 1) pbw(paste0("every total Pb-210 activity is below 1 (largest ", fmt_num(max(out$pb[ok_pb])), "). This version needs Bq/kg; values like these look like Bq/g or have been divided by 1000."))
  src_txt <- if (isTRUE(out$ra_src[1] == "Settings (one value for every slice)")) "the supported Pb-210 given in Settings" else "Ra-226"
  if (isTRUE(out$has_ra[1]) && any(!is.na(out$ra))) {
    w <- which(!is.na(out$ra) & ok_pb & out$ra - 2 * out$rasd > out$pb + 2 * out$pbsd)
    if (length(w)) pbw(paste0(src_txt, " (", fmt_num(out$ra[w[1]]), " Bq/kg) is higher than the total Pb-210 in ", length(w), " slice(s) (row(s) ", paste(head(out$xl_row[w], 8), collapse = ", "), if (length(w) > 8) ", ...", "); supported Pb-210 is part of the total and cannot be larger. Please check the values and the unit."))
    w <- which(!is.na(out$ra) & !is.na(out$rasd) & out$rasd > out$ra & out$ra > 0)
    if (length(w)) pbw(paste0("the SD of ", src_txt, " (", fmt_num(out$rasd[w[1]]), ") is larger than its value (", fmt_num(out$ra[w[1]]), ")", if (length(w) > 1 && !isTRUE(out$ra_src[1] == "Settings (one value for every slice)")) paste0(" in row(s) ", paste(head(out$xl_row[w], 8), collapse = ", "), if (length(w) > 8) ", ..."), "; please check it."))
    w <- which(!is.na(out$ra) & out$ra == 0)
    if (length(w)) pbw(paste0(src_txt, " is 0 in row(s) ", paste(head(out$xl_row[w], 8), collapse = ", "), if (length(w) > 8) ", ...", ", which means no supported Pb-210; leave the Ra-226 columns blank and use Ra-226 case 0 instead if that is what you mean."))
    if (isTRUE(out$ra_src[1] == "Settings (one value for every slice)") && out$ra[1] < 0.1) pbw(paste0("the supported Pb-210 given in Settings (", fmt_num(out$ra[1]), ") is very small for Bq/kg (typical values are 5 to 100); it looks like Bq/g."))
  }
  if (nrow(out) >= 4 && all(ok_pb)) {
    o <- order(out$bottom_cm); pbo <- out$pb[o]
    if (length(unique(round(pbo, 6))) == 1) pbw("all total Pb-210 activities are the same; rplum needs a profile that declines with depth.")
    else if (all(diff(pbo) >= 0)) pbw("total Pb-210 does not decrease with depth (it never falls from one slice to the next deeper one); rplum models radioactive decay, so please check the depths and the order of the rows.")
  }
  if (nrow(out) > 1 && !identical(order(out$bottom_cm), seq_len(nrow(out)))) add_warning(iss, "Sheet 'Pb210': the rows were not listed from shallowest to deepest, so the tool sorted them by depth before running the model. This is harmless and your workbook is not changed.")
  out <- out[order(out$bottom_cm), , drop = FALSE]
  if (max(out$bottom_cm) < 5) add_warning(iss, paste0("Sheet 'Pb210': the whole profile is only ", fmt_num(max(out$bottom_cm)), " cm deep (the Depth unit in Settings is ", if (is_mm(S)) "mm" else "cm", "); Pb-210 profiles usually reach at least 10 cm. If your depths are in cm, set Depth unit to cm; if they are in mm, check the values."))
  if (anyDuplicated(round(out$bottom_cm, 6))) iss$errors <- c(iss$errors, "Sheet 'Pb210': two rows have the same slice bottom depth -> each slice needs its own depth.")
  ov <- which(head(out$bottom_cm, -1) > tail(out$top_cm, -1) + 1e-9)
  if (length(ov)) add_warning(iss, paste0("Pb-210 slices overlap (e.g. ", out$lab[ov[1]], " and ", out$lab[ov[1] + 1], "): check Depth, Thickness and Depth position."))
  if (nrow(out) < 4) iss$errors <- c(iss$errors, "Sheet 'Pb210': rplum needs at least 4 Pb-210 rows (it needs points to estimate the supported activity).")
  out
}

# the supported-activity rule of rplum itself (regression on the deepest points), on the correct columns.
# rplum's own automatic call (inside its file reader) is made on columns in the file's order and appears to use depth and density instead of Pb-210 and SD.
plum_estimate_nsupp <- function(pb, hooks = list()) {
  fn <- hooks$check_equi %||% utils::getFromNamespace("check.equi", "rplum")
  as.integer(fn(data.frame(id = pb$lab, pb = pb$pb, sd = pb$pbsd, stringsAsFactors = FALSE), FALSE))
}

# ---------------------------------------------------------------- rplum-specific preparation
plum_prepare <- function(ctx, iss, wb_path, pb, hooks = list()) {
  S <- ctx$S; Dt <- ctx$Dt; Str <- ctx$Str; f <- ctx$depth_factor
  structure_date_warnings(Str, Dt, iss, slump_dates = FALSE); FIG$struct <- Str
  hdr <- c("Setting", "Value")
  row_of <- function(key) { i <- match(key, names(S)); if (is.na(i)) NULL else i + 1 }
  src <- c(dmin = "Settings", dmax = "Settings", dby = "Settings")

  if (identical(sget(S, "Core ID"), "HP1C") || identical(sget(S, "Core ID"), "LL14"))
    iss$errors <- c(iss$errors, "Sheet 'Settings': Core ID 'HP1C' and 'LL14' are the names of rplum's own example cores (rplum would swap in its example files) -> choose another Core ID.")

  # Pb-210 settings
  sdate <- num(sget(S, "Pb-210 sampling date (C.E.)"))
  if (is.na(sdate)) add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 sampling date (C.E.)"), "the Pb-210 sampling date is required for rplum and must be a number", "enter a decimal year such as 2018.5")
  else if (sdate < 1900 || sdate >= as.numeric(format(Sys.Date(), "%Y")) + 2) add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 sampling date (C.E.)"), paste0("sampling date ", sdate, " is outside 1900 to the end of next year", if (sdate > 20000) " (a number this large means the cell is formatted as a date: format it as Number and type the year)" else ""), "enter the decimal year (C.E.) when the Pb-210 samples were measured, for example 2018.5")
  unit <- sget(S, "Pb-210 activity unit")
  if (is.na(unit) || unit != "Bq/kg") add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 activity unit"), paste0("Pb-210 activity unit '", ifelse(is.na(unit), "(blank)", unit), "' is not supported in this version"), "use Bq/kg")
  racase <- num(sget(S, "Ra-226 case"))
  if (is.na(racase) || !(racase %in% 0:2)) add_error(iss, "Settings", hdr, "Value", row_of("Ra-226 case"), "Ra-226 case must be 0 or 2 (1 cannot be used in this version)", "0 = supported Pb-210 from the deepest points of the profile (no Ra-226 data); 2 = a Ra-226 value on every slice, or one known supported value in Settings (much slower)")
  else {
    from_set <- isTRUE(pb$ra_src[1] == "Settings (one value for every slice)")
    if (racase == 0 && isTRUE(pb$has_ra[1])) add_error(iss, "Settings", hdr, "Value", row_of("Ra-226 case"), if (from_set) "Ra-226 case is 0 but a supported Pb-210 is given in Settings" else "Ra-226 case is 0 but the Pb210 sheet has Ra-226 data", if (from_set) "use 2, or clear the two 'Supported Pb-210' rows to take the supported Pb-210 from the deepest points" else "use 2 (a Ra-226 value on every row; case 1 is refused with that data) or clear the Ra-226 columns")
    if (racase == 1 && isTRUE(pb$has_ra[1])) add_error(iss, "Settings", hdr, "Value", row_of("Ra-226 case"), if (from_set) "Ra-226 case 1 cannot be used with a supported Pb-210 given in Settings in this version" else "Ra-226 case 1 cannot be used with Ra-226 values on every row in this version", "rplum 1.1.0 turns every slice that has a Ra-226 value into a background-only point (its depth is replaced by a dummy value), so with Ra-226 on every slice no Pb-210 slice is left for the age model; a real run showed all depths set to -10 and a sampler that never moved. Use Ra-226 case 2 (Ra-226 per slice, no tail points), or clear the Ra-226 values (and the Supported Pb-210 rows) and use case 0 with tail points")
    if (racase > 0 && !isTRUE(pb$has_ra[1])) add_error(iss, "Settings", hdr, "Value", row_of("Ra-226 case"), paste0("Ra-226 case is ", racase, " but there is no supported Pb-210 value and the Pb210 sheet has no (complete) Ra-226 data"), "use 0, or fill the Ra-226 columns for every row, or give the supported Pb-210 and its SD in Settings")
  }
  # tail points used as supported Pb-210
  ns_raw <- sget(S, "Pb-210 tail points for supported activity")
  nsupp <- NA_real_; ns_src <- NA_character_
  if (!is.na(ns_raw)) {
    nsupp <- num(ns_raw)
    if (is.na(nsupp) || nsupp < 0 || nsupp != round(nsupp)) { add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 tail points for supported activity"), paste0("'", ns_raw, "' is not a whole number >= 0"), "enter a whole number or leave blank"); nsupp <- NA_real_ }
    else ns_src <- "Settings"
  }
  if (!is.na(racase) && racase %in% 0:2 && !length(iss$errors)) {
    if (racase == 2) {
      if (is.na(nsupp)) { nsupp <- 0; ns_src <- "Ra-226 case 2 uses the Ra-226 data as supported activity, so no tail points (rplum rule)" }
      else if (nsupp != 0) { add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 tail points for supported activity"), "tail points cannot be used together with Ra-226 case 2", "leave blank or enter 0 (tail points are used only with Ra-226 case 0)"); }
    } else if (is.na(nsupp)) {
      if (nrow(pb) < 8) add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 tail points for supported activity"), "this core has fewer than 8 Pb-210 rows, too few for rplum's automatic estimate", "enter the number of deepest rows to treat as supported Pb-210")
      else {
        est <- tryCatch(plum_estimate_nsupp(pb, hooks), error = function(e) { iss$errors <- c(iss$errors, paste0("Pb-210 tail points could not be estimated automatically (", conditionMessage(e), ") -> enter a number in Settings.")); NA_integer_ })
        if (!is.na(est)) { nsupp <- est; ns_src <- "estimated by the tool with rplum's own regression rule on the deepest points (blank in Settings); check the figure" }
      }
    }
    if (!is.na(nsupp) && racase == 0 && nsupp < 1) add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 tail points for supported activity"), "without Ra-226 data at least 1 tail point is needed to estimate the supported Pb-210", "enter 1 or more, or leave blank")
    if (!is.na(nsupp) && nsupp > nrow(pb) - 4) add_error(iss, "Settings", hdr, "Value", row_of("Pb-210 tail points for supported activity"), paste0(nsupp, " tail points would leave fewer than 4 Pb-210 rows for the model (the core has ", nrow(pb), ")"), "use fewer tail points")
  }

  # dates (14C and calendar), optional for rplum
  inc <- if (!is.null(Dt) && nrow(Dt)) Dt[Dt$include == "Yes", , drop = FALSE] else data.frame()
  pbname <- sget(S, "Post-bomb curve"); pbcode <- 0
  if (!is.na(pbname) && pbname != "none") {
    if (pbname %in% names(RGUI_BACON_PB)) pbcode <- unname(RGUI_BACON_PB[pbname])
    else iss$errors <- c(iss$errors, paste0("Sheet 'Settings': post-bomb curve '", pbname, "' cannot be passed to rplum in this version -> choose one of: ", paste(names(RGUI_BACON_PB), collapse = ", "), "."))
  }
  dets <- NULL
  if (nrow(inc)) {
    other <- unique(inc$curve_used[inc$is14c & !(inc$curve_used %in% names(RGUI_BACON_CC))])
    if (length(other))
      iss$errors <- c(iss$errors, paste0("rplum can use only IntCal20, Marine20 and SHCal20 in this version, but the Dates sheet uses ", paste(other, collapse = ", "),
                                         " (an extra curve would shift rplum's internal curve numbering and break the Pb-210 rows) -> change those curve cells."))
    cc <- ifelse(inc$is14c, ifelse(inc$curve_used %in% names(RGUI_BACON_CC), unname(RGUI_BACON_CC[inc$curve_used]), 4), 0)
    dets <- data.frame(labID = inc$lab, age = inc$age_used, error = inc$err_used, depth = round(inc$depth_cm, 6),
                       cc = cc, dR = ifelse(inc$is14c, inc$dR_used, 0), dSTD = ifelse(inc$is14c, inc$dSD_used, 0), stringsAsFactors = FALSE)
    if (anyNA(dets)) iss$errors <- c(iss$errors, "Internal check failed: a value needed for the rplum dates file is missing (please send the workbook and log).")
  }
  if (!is.null(Dt) && nrow(Dt) && !nrow(inc)) add_warning(iss, "Every row in the Dates sheet is excluded, so rplum runs on Pb-210 alone.")

  # structure
  hiatus <- Str$top_cm[Str$type == "Hiatus"]; boundary <- Str$top_cm[Str$type == "Boundary"]
  if (any(Str$type == "Slump")) iss$errors <- c(iss$errors, "Sheet 'Structure': Slump rows are not supported for rplum in this version -> remove them.")
  if (length(hiatus) && length(boundary)) iss$errors <- c(iss$errors, "Sheet 'Structure': rplum cannot use Hiatus and Boundary rows together in this version -> keep one kind.")

  # model options (needed for thick)
  opts <- read_model_options(wb_path, "rplum", iss)
  po <- parse_bacon_options(opts, f, iss, tbl = PLUM_OPTS, label = "rplum", pkg = "rplum 1.1.0")
  a <- po$args
  drop_used <- function(nm) po$used <<- po$used[!(po$used$parameter %in% nm), , drop = FALSE]
  if (!length(hiatus)) {
    if ("hiatus.max" %in% names(opts)) add_warning(iss, "Model_options sets hiatus.max but the Structure sheet has no Hiatus row, so it is not used.")
    a$hiatus.max <- NULL; drop_used("hiatus.max")
  }
  if (!is.null(a$ssize) && !is.null(a$burnin) && a$burnin >= a$ssize) iss$errors <- c(iss$errors, "Model_options: burnin must be smaller than ssize.")
  addu <- function(p, v, source) po$used <<- rbind(po$used, data.frame(parameter = p, entered_value = NA, entered_unit = NA, value_passed = v, unit_passed = "", source = source, stringsAsFactors = FALSE))
  if (is.null(a$burnin)) { a$burnin <- min(500, a$ssize %||% 4000); addu("burnin", a$burnin, "package default min(500, ssize), passed explicitly") }
  if (is.null(a$seed)) { a$seed <- sample(1:1000000, 1); addu("seed", a$seed, "generated by the tool for this run (put it in Model_options to repeat the run)") }
  if (!is.null(a$ssize) && a$ssize < 2000) add_warning(iss, paste0("ssize = ", a$ssize, " is a short run (package default 4000): fine for testing, not for results you will report."))
  thick <- a$thick %||% 1

  # output depths. rplum anchors the sampling date at the core surface, so the default minimum is 0 (not the shallowest data)
  dmin <- num(sget(S, "Age model output depth minimum")); dmax <- num(sget(S, "Age model output depth maximum")); dby <- num(sget(S, "Age model output depth step"))
  top_min <- min(pb$top_cm)
  if (is.na(dmin)) { dmin <- 0; src["dmin"] <- "default for rplum: 0 (the core surface; the sampling date is fixed there)" } else dmin <- dmin * f
  if (dmin > top_min + 1e-9) iss$errors <- c(iss$errors, paste0("Sheet 'Settings': Age model output depth minimum (", fmt_num(dmin), " cm) is below the top of the first Pb-210 slice (", fmt_num(top_min), " cm) -> rplum needs the model to start at or above the first slice (use 0 or leave blank)."))
  nm <- if (is.na(nsupp)) 0 else nsupp
  pb_model <- pb[seq_len(nrow(pb) - (if (isTRUE(racase < 2)) nm else 0)), , drop = FALSE]
  deep <- max(pb_model$bottom_cm, if (!is.null(dets)) dets$depth)
  if (is.na(dmax)) { dmax <- deep + thick / 5; src["dmax"] <- "default (rplum's rule): deepest modeled Pb-210 slice bottom or deepest date, plus thick/5" } else dmax <- dmax * f
  if (dmax < deep - 1e-9) iss$errors <- c(iss$errors, paste0("Sheet 'Settings': Age model output depth maximum (", fmt_num(dmax), " cm) is above the deepest modeled data (", fmt_num(deep), " cm) -> increase it or leave blank."))
  if (is.na(dby)) { dby <- 1; src["dby"] <- "default: 1 cm" } else {
    if (dby <= 0) add_error(iss, "Settings", hdr, "Value", row_of("Age model output depth step"), "Age model output depth step must be greater than 0", "enter a positive step or leave blank")
    dby <- dby * f
  }
  if (dmin >= dmax) iss$errors <- c(iss$errors, "Sheet 'Settings': Age model output depth minimum must be smaller than Age model output depth maximum.")
  if (dmin < -1e-9) add_warning(iss, paste0("Age model output depth minimum (", fmt_num(round(dmin / f, 6)), " ", if (is_mm(S)) "mm" else "cm", ") is above the core surface (negative), so the ages above the surface are extrapolated by the model, not measured; use 0 unless that is intended."))
  if (dby > thick + 1e-9) add_warning(iss, paste0("Age model output depth step (", fmt_num(dby), " cm) is larger than the model section thickness (", fmt_num(thick), " cm): the age table is coarser than the model."))
  for (h in c(hiatus, boundary))
    if (h <= dmin || h >= dmax) iss$errors <- c(iss$errors, paste0("Sheet 'Structure': a Hiatus or Boundary at ", fmt_num(h), " cm lies outside the output depth range (", fmt_num(dmin), " to ", fmt_num(dmax), " cm) -> adjust the depth or the output range."))
  if (length(hiatus) || length(boundary)) add_warning(iss, "Hiatus/Boundary handling in rplum has not yet been verified on real runs in this tool: check the figure carefully.")
  K <- ceiling((dmax - dmin) / thick)
  if (dmin < dmax && !is.na(K) && (K < 10 || K > 200))
    add_warning(iss, paste0("About ", K, " model sections result from the output depth range and thick. rplum advises 10-200 sections; its automatic suggestions are switched off here, so consider changing thick in Model_options."))
  if (!is.null(dets) && any(dets$cc == 0 & dets$depth <= max(dmin, top_min) + 1e-9))
    add_warning(iss, "The Dates sheet has a calendar-age row at or above the first Pb-210 slice. rplum already fixes the core surface at the Pb-210 sampling date, so this row is an additional constraint: make sure the two agree.")

  list(pb = pb, pb_model = pb_model, dets = dets, inc = inc, args = a, used = po$used, pbcode = pbcode, pbname = pbname,
       dmin = dmin, dmax = dmax, dby = dby, src = src, prob = num(sget(S, "Confidence interval (probability)")), errmodel = sget(S, "Date summary error model"),
       hiatus = hiatus, boundary = boundary, nsupp = nsupp, nsupp_src = ns_src, racase = racase, sdate = sdate, K_est = K, thick = thick,
       curves_used = if (nrow(inc)) sort(unique(na.omit(inc$curve_used))) else character())
}

GUIDE_PLUM <- c(
  "DRAFT guide: how to read these results (rplum, Pb-210). This text is a placeholder and will be rewritten and reviewed before release.",
  "Age_depth: for every output depth, rplum gives the median age and a probability interval (the interval named in Run_info), in cal BP = calendar years before 1950 C.E. For Pb-210 cores most ages are young, so the column 'Median as C.E./B.C.E.' is usually the easier one to read (a negative cal BP value is a year after 1950 C.E.).",
  "rplum combines three kinds of information: the Pb-210 measurements, the fixed sampling date at the core surface, and any 14C or calendar-age dates in the Dates sheet. It fits a model of accumulation rate, Pb-210 influx and supported Pb-210 (Aquino-Lopez et al. 2018).",
  "Pb210_used: every Pb-210 row, the slice bottom depth that was given to rplum (rplum wants the bottom of each slice), and the role of the row: modeled (unsupported), tail point used to estimate supported Pb-210, or Ra-226 used as supported Pb-210.",
  "Pb210_results: posterior summaries of the Pb-210 influx and of the supported Pb-210 as reported by rplum, with the number of tail points that were used. Check them for plausibility; a very high posterior memory or a model that wanders away from the data means the run did not go well (run again, with a longer ssize or different priors).",
  "Below the depth where measured Pb-210 reaches the supported (background) level, Pb-210 carries little information about age (about 100-150 years). Ages deeper than that rest on the priors and on any 14C or calendar dates; the intervals there are wide for a reason.",
  "rplum's own figure (a PDF) is the field-standard presentation: the chain panel, priors and posteriors, the measured and modeled Pb-210 and the age-depth model.",
  "Run_info records how to cite the model that ran, software versions, every option passed to rplum (and where each value came from), the number of tail points and how it was chosen, the random seed, and every conversion. Keep it with the results.",
  "Not checked by this tool: whether the Pb-210 assumptions of the model (constant flux, no mixing) suit your site, whether the supported activity is right, or whether dates agree. Those are scientific judgments."
)

# ---------------------------------------------------------------- the run
# hooks (testing only): plum = function replacing rplum::Plum; calibrate = replacing the rice call; check_equi = replacing rplum's regression rule;
#                       skip_packages = TRUE to skip the package check
run_plum <- function(wb_path, outdir = NULL, hooks = list()) {
  LOG <- character()
  log_fun <- function(txt) { cat(txt); LOG <<- c(LOG, txt) }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  t0 <- Sys.time()
  wb_path <- normalizePath(wb_path, winslash = "/", mustWork = FALSE)
  if (is.null(outdir)) outdir <- file.path(dirname(wb_path), "Results")
  log_fun(paste0("== rplum run == ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\nWorkbook: ", wb_path, "\n"))

  iss <- new_issues()
  ctx <- load_context(wb_path, "Run rplum", iss, allow_no_dates = TRUE)
  pb <- NULL; pp <- NULL
  if (!is.null(ctx) && !is.null(ctx$Dt)) {
    pb <- read_pb(ctx$rd, ctx$S, iss, ctx$sheets)
    if (!is.null(pb) && !length(iss$errors)) pp <- plum_prepare(ctx, iss, ctx$rd, pb, hooks)
  }
  ok <- report_issues(iss, log_fun)
  if (!ok || is.null(pp)) {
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
    miss <- rgui_ensure_packages(c("openxlsx", "rice", "rintcal", "rbacon", "rplum"), log_fun)
    if (length(miss)) {
      log_fun(paste0("\nThese R packages are missing and could not be installed automatically: ", paste(miss, collapse = ", "),
                     "\nInstall them (see the installation guide) or send this log to the person helping you.\n"))
      return(list(ok = FALSE, folder = NULL))
    }
  }

  folder <- file.path(outdir, paste0(core, "_rplum_", stamp))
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

  # input files for rplum
  workdir <- safe_bacon_dir(file.path(folder, "plum_files"), log_fun)
  coredir <- paste0(workdir, "/")
  dir.create(file.path(workdir, core), recursive = TRUE, showWarnings = FALSE)
  fm <- function(x) vapply(x, function(v) format(v, digits = 12, scientific = FALSE, trim = TRUE), character(1))
  P <- pp$pb
  cols <- list(P$lab, fm(round(P$bottom_cm, 6)), fm(P$dens), fm(P$pb), fm(P$pbsd), fm(round(P$thick_cm, 6)))
  hdrs <- c("labID", "depth(cm)", "density(g/cm^3)", "210Pb(Bq/kg)", "sd(210Pb)", "thickness(cm)")
  if (isTRUE(P$has_ra[1])) { cols <- c(cols, list(fm(P$ra), fm(P$rasd))); hdrs <- c(hdrs, "226Ra(Bq/kg)", "sd(226Ra)") }
  pbcsv <- file.path(workdir, core, paste0(core, ".csv"))
  writeLines(c(paste(hdrs, collapse = ","), apply(do.call(cbind, cols), 1, paste, collapse = ",")), pbcsv)
  log_fun(paste0("Wrote Pb-210 input file with ", nrow(P), " rows (depth = bottom of each slice): ", pbcsv, "\n"))
  other_name <- NA_character_
  if (!is.null(pp$dets)) {
    d <- pp$dets
    other_name <- paste0(core, "_14C.csv")
    writeLines(c(paste(names(d), collapse = ","),
                 apply(cbind(d$labID, fm(d$age), fm(d$error), fm(d$depth), fm(d$cc), fm(d$dR), fm(d$dSTD)), 1, paste, collapse = ",")),
               file.path(workdir, core, other_name))
    log_fun(paste0("Wrote dates input file with ", nrow(d), " dates: ", file.path(workdir, core, other_name), "\n"))
  }

  # compatibility check: rplum 1.1.0 calls rbacon's read.dets with an argument (fast) that rbacon 4.0.0 does not have
  shim_used <- FALSE
  if (!is.na(other_name) && is.null(hooks$plum)) {
    rd_fun <- tryCatch(utils::getFromNamespace("read.dets", "rbacon"), error = function(e) NULL)
    rp_fun <- tryCatch(utils::getFromNamespace("read.dets", "rplum"), error = function(e) NULL)
    plum_has_fast <- tryCatch("fast" %in% names(formals(rplum::Plum)), error = function(e) FALSE)   # only rplum 1.1.0 and later pass fast to read.dets
    if (plum_has_fast && !is.null(rd_fun) && !is.null(rp_fun) && !("fast" %in% names(formals(rd_fun)))) {
      orig_rp <- rp_fun
      shim <- function(core, coredir, othername = c(), set = NULL, sep = ",", dec = ".", cc = 1, fast = TRUE, ...) rd_fun(core, coredir, othername, sep = sep, dec = dec, cc = cc)
      shim_ok <- tryCatch({ utils::assignInNamespace("read.dets", shim, "rplum"); TRUE }, error = function(e) FALSE)
      if (shim_ok) {
        shim_used <- TRUE
        on.exit(try(utils::assignInNamespace("read.dets", orig_rp, "rplum"), silent = TRUE), add = TRUE)
        add_warning(iss, "The installed rplum passes an argument (fast) to rbacon's read.dets that this rbacon version does not accept. The tool bridged this for reading the dates file only; the model code is unchanged. Updating rplum and rbacon to matching versions removes the need.")
        log_fun("Note: bridged an rplum/rbacon version mismatch for reading the dates file (see Warnings).\n")
      }
    }
  }

  # rbacon 4.0.0, draw.pbmodelled(): with rotate.axes = TRUE it calls image() with a 1-row matrix whose x vector has many values, which stops with
  # "dimensions of z are not length(x)(-1) times length(y)(-1)". Switching the overlay off (plot.pb = FALSE) is not an option: Plum's Pb-210 overlap statistics
  # use values that this function stores (set$Ai). So, for this run only, the function gets its own image() that transposes that matrix.
  pbfix_used <- FALSE
  if (is.null(hooks$plum)) {
    dpm <- tryCatch(utils::getFromNamespace("draw.pbmodelled", "rbacon"), error = function(e) NULL)
    if (is.function(dpm) && "rotate.axes" %in% names(formals(dpm))) {
      fixed <- dpm
      fenv <- new.env(parent = environment(dpm))
      fenv$image <- function(x, y, z, ...) {
        if (is.matrix(z) && nrow(z) == 1L && length(x) > 2L && length(y) == 2L) z <- t(z)
        graphics::image(x, y, z, ...)
      }
      environment(fixed) <- fenv
      pbfix_ok <- tryCatch({ utils::assignInNamespace("draw.pbmodelled", fixed, "rbacon"); TRUE }, error = function(e) FALSE)
      if (pbfix_ok) {
        pbfix_used <- TRUE
        on.exit(try(utils::assignInNamespace("draw.pbmodelled", dpm, "rbacon"), silent = TRUE), add = TRUE)
        log_fun("Note: corrected rbacon's modeled Pb-210 overlay drawing for this run (see Run_info).\n")
      }
    }
  }

  # call rplum. BCAD = FALSE is passed explicitly (rplum 1.1.0 defaults to BC/AD; everything in this tool is cal BP).
  a <- pp$args
  call_args <- c(list(core = core, thick = a$thick, otherdates = other_name, coredir = coredir,
                      phi.shape = a$phi.shape, phi.mean = a$phi.mean, s.shape = a$s.shape, s.mean = a$s.mean, Al = a$Al,
                      date.sample = pp$sdate, n.supp = pp$nsupp, ra.case = pp$racase, Bqkg = TRUE, seed = a$seed, prob = pp$prob,
                      d.min = pp$dmin, d.max = pp$dmax, d.by = pp$dby, depth.unit = "cm", age.unit = "yr",
                      acc.shape = a$acc.shape, acc.mean = a$acc.mean, mem.strength = a$mem.strength, mem.mean = a$mem.mean,
                      cc = 1, cc1 = "IntCal20", cc2 = "Marine20", cc3 = "SHCal20", postbomb = pp$pbcode, delta.R = 0, delta.STD = 0, normal = FALSE,
                      suggest = FALSE, accept.suggestions = FALSE, remember = FALSE, ask = FALSE, BCAD = FALSE,
                      ssize = a$ssize, burnin = a$burnin, plot.pdf = FALSE, save.info = TRUE, verbose = TRUE, rotate.axes = TRUE),
                 NULL)
  if (length(pp$hiatus)) { call_args$hiatus.depths <- pp$hiatus; call_args$hiatus.max <- a$hiatus.max }
  if (length(pp$boundary)) call_args$boundary <- pp$boundary
  plum_fun <- hooks$plum %||% rplum::Plum
  nat <- fig_native_args(if (is.null(hooks$plum)) union(names(formals(plum_fun)), tryCatch(names(formals(rbacon::agedepth)), error = function(e) character())) else NULL, plum = TRUE)
  nat <- nat[setdiff(names(nat), names(call_args))]
  if (length(nat)) call_args <- c(call_args, nat)
  # arguments newer than some installed rplum versions: pass only those that this Plum() (or the agedepth() it forwards "..." to) accepts.
  # (rplum 1.0.0 has no accept.suggestions, for example.) Everything that matters is set explicitly anyway; dropped names are logged and recorded.
  dropped <- character()
  if (is.null(hooks$plum)) {
    known <- union(names(formals(plum_fun)), tryCatch(names(formals(rbacon::agedepth)), error = function(e) character()))
    dropped <- setdiff(names(call_args), known)
    call_args[dropped] <- NULL
  }
  if (length(dropped)) log_fun(paste0("Note: the installed rplum does not accept the argument(s) ", paste(dropped, collapse = ", "), "; not passed (this version of rplum does not accept it).\n"))
  if (exists("info", envir = .GlobalEnv, inherits = FALSE)) rm("info", envir = .GlobalEnv)
  native_pdf <- file.path(folder, paste0(core, "_rplum_native_data_and_priors.pdf"))
  native_main <- file.path(folder, paste0(core, "_rplum_native_figure.pdf"))
  grDevices::pdf(native_pdf, width = 11, height = 7.5)   # rplum draws its own figure on the open device (it only writes a pdf itself in interactive sessions)
  log_fun("Running rplum (this can take from seconds to many minutes)...\n")
  err_where <- character()
  info <- tryCatch(
    withCallingHandlers(do.call(plum_fun, call_args),
                        error = function(e) { err_where <<- vapply(utils::tail(sys.calls(), 14), function(cl) substr(paste(deparse(cl, nlines = 1L), collapse = " "), 1, 110), character(1)) },
                        message = function(m) { cat(conditionMessage(m)); invokeRestart("muffleMessage") },
                        warning = function(w) { cat("R warning: ", conditionMessage(w), "\n", sep = ""); invokeRestart("muffleWarning") }),
    error = function(e) {
      cat("\nRPLUM STOPPED WITH AN ERROR:\n  ", conditionMessage(e), "\n", sep = "")
      msg <- conditionMessage(e)
      if (length(err_where)) cat("  Where (last calls, innermost last):\n", paste0("    ", err_where, "\n"), sep = "")
      if (grepl("non-NA|NA/NaN/Inf", msg)) cat("  Hint: this usually means the sampler never moved (look for 'ratio 0.000000' in the twalk line above), so no model could be summarized. If the same data ran before, this is bad luck with the random starting values: run again, or give a different seed in Model_options (row 'seed'). Otherwise check the Pb-210 depths in the 'Added det' lines (a depth of -10 on slices that should be in the model is wrong) and the Ra-226 case.\n")
      if (grepl("dimensions of z", msg)) cat("  Hint: this is a plotting error inside rbacon/rplum after the model finished.\n")
      NULL })
  try(grDevices::graphics.off(), silent = TRUE)
  if (is.null(info)) {
    log_fun(paste0("\nThe run did not finish. See run_log.txt in ", folder, ".\n"))
    return(list(ok = FALSE, folder = folder))
  }
  gi <- get0("info", envir = .GlobalEnv, inherits = FALSE)   # rplum stores the finished model here (save.info = TRUE)

  # age-depth table
  prefix <- info$prefix %||% gi$prefix
  main_pdf_src <- if (!is.null(prefix)) paste0(prefix, ".pdf") else ""
  main_pdf_ok <- file.exists(main_pdf_src) && isTRUE(file.copy(main_pdf_src, native_main, overwrite = TRUE))
  if (!main_pdf_ok) add_warning(iss, "rplum's own age-depth figure (its <prefix>.pdf) was not found, so the native age-depth figure is missing; the tool's summary figure is still drawn.")
  agef <- if (!is.null(prefix)) paste0(prefix, "_ages.txt") else NA_character_
  if (is.na(agef) || !file.exists(agef)) agef <- list.files(workdir, pattern = "_ages\\.txt$", recursive = TRUE, full.names = TRUE)[1]
  if (is.na(agef) || !file.exists(agef)) {
    log_fun("\nrplum finished but its age table (_ages.txt) was not found, so no results workbook can be built.\n")
    return(list(ok = FALSE, folder = folder))
  }
  ages <- utils::read.table(agef, header = TRUE, sep = "\t", stringsAsFactors = FALSE)
  ages <- ages[, 1:5]
  names(ages) <- c("depth_cm", "min", "max", "median", "mean")
  ages_short <- is.finite(pp$dmax) && max(ages$depth_cm) < pp$dmax - max(pp$dby, 1e-9) - 1e-6
  if (ages_short) add_warning(iss, paste0("rplum's own age table ends at ", fmt_cm(max(ages$depth_cm)), " cm, short of the requested output depth maximum (", fmt_cm(pp$dmax), " cm), so the model line in the figures and the Age_depth table stop there. rplum models only down to the deepest Pb-210 sample that is not used as supported Pb-210 (with Ra-226 case 0 the deepest points of the profile, set by Tail points used as supported Pb-210, are the supported level); the tool does not fill in ages beyond what rplum wrote."))
  log_fun(paste0("Read ", nrow(ages), " output depths from ", agef, "\n"))
  if (!identical(normalizePath(workdir, winslash = "/"), file.path(folder, "plum_files"))) {
    dir.create(file.path(folder, "plum_files"), showWarnings = FALSE)
    file.copy(file.path(workdir, core), file.path(folder, "plum_files"), recursive = TRUE, overwrite = TRUE)
  }

  # dates table (14C and calendar rows, if any)
  has_dates <- !is.null(Dt) && nrow(Dt) > 0
  dsum <- NULL; dsum_notes <- NULL; Dt2 <- Dt
  if (has_dates) {
    cr <- cal_range_table(Dt, pp$prob, pp$pbcode, hooks$calibrate %||% default_calibrate, log_fun, normal = identical(pp$errmodel, "Normal"))
    for (i in which(grepl("^could not be calibrated", cr$cal_note)))
      add_warning(iss, paste0("Dates row ", Dt$xl_row[i], " (", Dt$lab[i], "): calibrated range not shown. ", cr$cal_note[i]))
    rngs <- attr(cr, "ranges")
    Dt2 <- cbind(Dt, cr)
    dsum <- build_date_summary(Dt2, rngs, pp$prob)
    rice_ver <- tryCatch(as.character(utils::packageVersion("rice")), error = function(e) "(version not available)")
    dsum_notes <- DATE_SUMMARY_FOOTNOTES(pp$prob, pp$curves_used, rice_ver, pp$errmodel, model = "rplum")
    dates_out <- build_dates_used(Dt2, S, unit, "rplum")
  } else {
    dates_out <- data.frame(Note = "The Dates sheet has no rows: this rplum run used Pb-210 data only.", stringsAsFactors = FALSE)
    Dt2 <- data.frame(lab = character(), include = character(), depth_cm = numeric(), cal_from = numeric(), cal_to = numeric(), stringsAsFactors = FALSE)   # empty, for the figure
  }
  pblab <- sprintf("%d%%", round(100 * pp$prob))

  ages_out <- data.frame(`Depth (cm)` = ages$depth_cm, check.names = FALSE, stringsAsFactors = FALSE)
  ages_out[[paste0("Min (", pblab, ") cal BP")]] <- ages$min
  ages_out[["Median cal BP"]] <- ages$median
  ages_out[[paste0("Max (", pblab, ") cal BP")]] <- ages$max
  ages_out[["Mean cal BP"]] <- ages$mean
  ages_out[["Median as C.E./B.C.E."]] <- cal_bp_label(ages$median)

  # Pb-210 sheets
  role <- rep("modeled (unsupported Pb-210)", nrow(P))
  nsu <- if (is.na(pp$nsupp)) 0 else pp$nsupp
  if (pp$racase < 2 && nsu > 0) role[(nrow(P) - nsu + 1):nrow(P)] <- "tail point: used to estimate supported Pb-210"
  if (pp$racase > 0) role <- paste0(role, if (isTRUE(P$ra_src[1] == "Settings (one value for every slice)")) "; supported Pb-210 from Settings used (one value for every slice)" else "; Ra-226 used as supported Pb-210")
  modeled <- grepl("^modeled", role)
  bgfrac <- gi$background
  have_bg <- !is.null(bgfrac) && length(bgfrac) == sum(modeled)
  pb_used <- data.frame(`Lab ID` = P$lab, `Sheet row` = P$xl_row, `Depth entered` = P$depth_in, `Depth unit` = unit, `Thickness entered` = P$thick_in,
                        `Depth position` = sget(S, "Depth position"), `Slice top (cm)` = round(P$top_cm, 4), `Slice bottom (cm), passed to rplum` = round(P$bottom_cm, 4),
                        `Dry bulk density (g/cm3)` = P$dens, `Pb-210 (Bq/kg)` = P$pb, `Pb-210 SD` = P$pbsd,
                        `Ra-226 (Bq/kg)` = if (isTRUE(P$has_ra[1])) P$ra else NA_real_, `Ra-226 SD` = if (isTRUE(P$has_ra[1])) P$rasd else NA_real_,
                        `Role in model` = role, check.names = FALSE, stringsAsFactors = FALSE)
  if (have_bg) {
    v <- rep(NA_real_, nrow(P)); v[modeled] <- round(as.numeric(bgfrac), 3)
    pb_used[["Share of iterations at/below detection limit (rplum)"]] <- v
  }
  qs <- function(x) if (is.null(x) || !length(x)) c(NA, NA, NA) else stats::quantile(as.numeric(unlist(x)), c((1 - pp$prob) / 2, 0.5, 1 - (1 - pp$prob) / 2), na.rm = TRUE)
  qphi <- qs(gi$phi); qps <- qs(gi$ps)
  pb_res <- data.frame(Quantity = c("Pb-210 influx (phi)", "Supported Pb-210"),
                       Lower = round(c(qphi[1], qps[1]), 3), Median = round(c(qphi[2], qps[2]), 3), Upper = round(c(qphi[3], qps[3]), 3),
                       Note = c(paste0("posterior ", pblab, " interval as stored by rplum (units as in Aquino-Lopez et al. 2018; prior mean in Run_info)"),
                                paste0("posterior ", pblab, " interval as stored by rplum (Bq/kg)", if (pp$racase == 2) "; with Ra-226 case 2 this pools the per-sample values" else "")),
                       stringsAsFactors = FALSE)
  pb_res <- rbind(pb_res, data.frame(Quantity = "Tail points used as supported Pb-210", Lower = NA, Median = pp$nsupp, Upper = NA, Note = pp$nsupp_src, stringsAsFactors = FALSE))

  # diagnostics from rplum's summary file (same writer as Bacon)
  diag_lines <- character()
  sumf <- if (!is.null(prefix)) paste0(prefix, "_summary.txt") else ""
  if (file.exists(sumf)) {
    sl <- trimws(readLines(sumf, warn = FALSE))
    stop_at <- grep("^Details:", sl)[1]
    if (!is.na(stop_at)) sl <- sl[seq_len(stop_at - 1)]
    diag_lines <- sl[nzchar(sl)]
    # rplum's summary text prints a blank prior shape for the flux and supported blocks and the memory strength as the flux strength; rebuild those lines from the stored values
    fixblock <- function(lines, head, prior_txt, post_txt) {
      i <- grep(paste0("^", head), lines)[1]
      if (!is.na(i) && i + 2 <= length(lines)) { lines[i + 1] <- prior_txt; if (!is.null(post_txt)) lines[i + 2] <- post_txt }
      lines
    }
    ph <- tryCatch(as.numeric(gi$post.phi), error = function(e) NULL)
    ps_ <- tryCatch(as.numeric(gi$post.supp), error = function(e) NULL)
    diag_lines <- fixblock(diag_lines, "Flux \\(phi\\):", paste0("prior: mean ", fmt_num(a$phi.mean), ", shape ", fmt_num(a$phi.shape)),
                           if (length(ph) >= 2 && all(is.finite(ph[1:2]))) paste0("posterior: mean ", round(ph[1], 2), ", shape ", round(ph[2], 2)) else NULL)
    diag_lines <- fixblock(diag_lines, "Supported:", paste0("prior: mean ", fmt_num(a$s.mean), ", shape ", fmt_num(a$s.shape)),
                           if (length(ps_) >= 2 && all(is.finite(ps_[1:2]))) paste0("posterior: mean ", round(ps_[1], 2), ", shape ", round(ps_[2], 2)) else NULL)
    diag_lines <- c(diag_lines, "(The flux and supported prior/posterior lines above were rebuilt by the tool from rplum's stored values: rplum's own summary file leaves the prior shape blank and prints the memory strength as the flux strength.)")
    ess <- suppressWarnings(as.numeric(sub(".*\\(ESS\\)\\s+([0-9.]+).*", "\\1", grep("\\(ESS\\)", diag_lines, value = TRUE)[1])))
    dz <- suppressWarnings(as.numeric(sub(".*drift \\(z\\)\\s+(-?[0-9.]+).*", "\\1", grep("drift \\(z\\)", diag_lines, value = TRUE)[1])))
    if (!is.na(ess) && ess < 200) add_warning(iss, paste0("MCMC effective sample size is ", ess, " (the usual advice is above 200): the run may not be reliable. Try a larger ssize in Model_options."))
    if (!is.na(dz) && abs(dz) > 1.96) add_warning(iss, paste0("MCMC drift statistic z = ", dz, " (the usual advice is below 1.96): the chain may not have settled. Try a larger ssize."))
  } else add_warning(iss, "rplum's summary file (_summary.txt) was not found, so its MCMC diagnostics are not in Run_info.")
  if (!is.null(gi$mem.mean) && !is.null(gi$output)) {
    mem <- tryCatch(mean(gi$output[, gi$K + 2]), error = function(e) NA)
    if (!is.na(mem) && mem > 0.95) add_warning(iss, paste0("The posterior memory is very high (", round(mem, 2), "): rplum itself warns that such a run probably did not go well. Run it again, possibly with a larger ssize."))
  }

  # figures
  fig_title <- paste0(if (is.na(core_name)) core else core_name, " - rplum age-depth model")
  ref_text <- paste0("cal BP = calendar years before 1950 C.E. (a negative value is a year after 1950 C.E.). Excluded dates are shown in ", fig_bad_name(), " and were not used by the model.")
  figs <- character(); fig_err <- NULL
  figs <- fig_save(folder, paste0(core, "_rplum_age_depth_summary"), function() { draw_summary(ages, Dt2, 1, "cm", pp$prob, fig_title, ref_text, model_label = "rplum median", pb_range = c(min(P$top_cm), max(P$bottom_cm))) }, 10, 6.5, iss, inplace_legend = TRUE)
  pfigs <- if (has_dates) make_date_panels(folder, core, "rplum", Dt2, cr, pp$prob, paste0(if (is.na(core_name)) core else core_name, " - rplum dates, one panel per date"), ref_text, "rplum model", "samples",
                                          iss, info = info, samples_fun = hooks$age_samples %||% panel_ages_default,
                                          summary = list(ages = ages, f_depth = 1, unit = "cm", model_label = "rplum median", pb_range = c(min(P$top_cm), max(P$bottom_cm)))) else character()
  if (!has_dates && !identical(FIG$panels, "none")) add_warning(iss, "Figure date panels: this run has no dates (Pb-210 only), so there are no date panels.")

  # Run_info
  vers <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not available")
  rows <- list()
  ri <- function(sec, item, val, note = "") rows[[length(rows) + 1]] <<- data.frame(Section = sec, Item = item, Value = as.character(val), Note = note, stringsAsFactors = FALSE)
  ri("Run", "Model", "rplum (Pb-210)"); ri("Run", "Started", format(t0, "%Y-%m-%d %H:%M:%S %Z"))
  ri("Run", "Duration (minutes)", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2))
  ri("Run", "Workbook", basename(wb_path), "a copy is saved in this folder"); ri("Run", "Workbook schema", sget(S, "Schema version"))
  ri("Run", "Core ID", core); ri("Run", "Core name", ifelse(is.na(core_name), "", core_name))
  rows <- c(rows, cite_info_list("rplum"))   # how to cite: only the model that ran
  ri("Software", "R", R.version.string); ri("Software", "Platform", R.version$platform)
  rows <- c(rows, fig_run_info_list())   # the figure settings actually used
  ri("Software", "rplum", vers("rplum")); ri("Software", "rbacon", vers("rbacon")); ri("Software", "rice", vers("rice")); ri("Software", "rintcal", vers("rintcal")); ri("Software", "openxlsx", vers("openxlsx"))
  ri("Software", "GUIsmores wrapper", "v0 draft (rplum)")
  ri("Software", "rplum/rbacon compatibility bridge used", if (shim_used) "yes" else "no", if (shim_used) "reading the dates file only; see Warnings" else "")
  ri("Time scales", "Reference year for BP", "1950 C.E.", "14C BP and cal BP are years before 1950 C.E.; B.C.E./C.E. and BP are different scales and are never treated as equal")
  ri("Time scales", "Age scale of rplum output", "cal BP (BCAD = FALSE)", "passed explicitly; rplum 1.1.0's own default is BC/AD. A C.E./B.C.E. column is added to Age_depth")
  ri("Time scales", "Pb-210 sampling date (C.E.)", pp$sdate, paste0("fixed at the core surface = ", fmt_num(round(1950 - pp$sdate, 2)), " cal BP"))
  if (has_dates) { nconv <- sum(Dt$conversion != "none"); ri("Time scales", "Dates converted by the tool", nconv, "see 'Conversion applied' in Dates_used") }
  ri("Depths", "Depth unit entered", unit); ri("Depths", "Depth position entered", sget(S, "Depth position"), "Pb-210 depths are converted to the slice BOTTOM (what rplum requires); dates to the slice midpoint; all in cm")
  ri("Depths", "Age model output depth minimum (cm)", fmt_num(pp$dmin), pp$src[["dmin"]]); ri("Depths", "Age model output depth maximum (cm)", fmt_num(pp$dmax), pp$src[["dmax"]])
  ri("Depths", "Age model output depth step (cm)", fmt_num(pp$dby), pp$src[["dby"]])
  ri("Depths", "Output depths in table", nrow(ages), paste0("last depth ", fmt_cm(max(ages$depth_cm)), " cm", if (ages_short) "; ends short of the requested maximum (see Warnings)" else ""))
  ri("Pb-210", "Pb-210 rows", nrow(P)); ri("Pb-210", "Pb-210 activity unit", "Bq/kg")
  ri("Pb-210", "Ra-226 case", pp$racase, if (pp$racase == 2 && isTRUE(P$ra_src[1] == "Settings (one value for every slice)")) "supported Pb-210 given once in Settings, passed to rplum for every slice" else c("0" = "no Ra-226 data", "1" = "constant supported Pb-210", "2" = "varying supported Pb-210 (Ra-226 per sample)")[[as.character(pp$racase)]])
  if (isTRUE(P$has_ra[1])) {
    if (isTRUE(P$ra_src[1] == "Settings (one value for every slice)")) {
      ri("Pb-210", "Supported Pb-210 given in Settings (Bq/kg)", fmt_num(P$ra[1]), "used as the Ra-226 (supported Pb-210) of every slice; Pb210 sheet unchanged")
      ri("Pb-210", "Supported Pb-210 SD given in Settings (Bq/kg)", fmt_num(P$rasd[1]), "1 standard deviation")
    } else ri("Pb-210", "Supported Pb-210 source", "Ra-226 columns of the Pb210 sheet", "one value per slice")
  } else ri("Pb-210", "Supported Pb-210 source", "deepest points of the profile", "Ra-226 case 0 (tail points below)")
  ri("Pb-210", "Tail points used as supported Pb-210 (n.supp)", pp$nsupp, pp$nsupp_src)
  ri("Calibration", "Default curve (Settings)", ifelse(is.na(sget(S, "Default calibration curve")), "", sget(S, "Default calibration curve"))); ri("Calibration", "Curves actually used", paste(pp$curves_used, collapse = ", "))
  ri("Calibration", "Post-bomb curve", pp$pbname, if (pp$pbcode > 0) paste0("passed to rplum as postbomb = ", pp$pbcode) else "")
  if (has_dates) {
    ri("Calibration", "14C age basis (Settings)", sget(S, "14C age basis"), "conventional = used as entered; measured = corrected for d13C to -25 per mil by the tool (per-date overrides in Dates_used)")
    meas <- !is.na(Dt$basis_used) & Dt$basis_used == "measured"
    ri("Calibration", "14C ages corrected for d13C by the tool", sum(meas), paste(Dt$lab[meas], collapse = ", "))
  }
  ri("Calibration", "Interval probability", pp$prob)
  ri("Calibration", "Date summary error model", pp$errmodel, "Only the Date_summary table; rplum always fits dates with its Student-t (a=3, b=4)")
  ri("Dates", "Dates in workbook", if (has_dates) nrow(Dt) else 0); ri("Dates", "Dates given to rplum", if (is.null(pp$dets)) 0 else nrow(pp$dets))
  if (has_dates) ri("Dates", "Dates excluded", sum(Dt$include == "No"), paste(Dt$lab[Dt$include == "No"], collapse = ", "))
  fl <- function(x) if (length(x)) paste(fmt_num(x), collapse = ", ") else "none"
  ri("Structure", "Hiatus depths (cm)", fl(pp$hiatus)); ri("Structure", "Boundary depths (cm)", fl(pp$boundary))
  for (i in seq_len(nrow(pp$used))) {
    u <- pp$used[i, ]
    ri("rplum options", u$parameter, fmt_num(u$value_passed), paste0(u$source, if (!is.na(u$entered_value)) paste0("; entered: ", u$entered_value, " ", ifelse(is.na(u$entered_unit), "", u$entered_unit)) else "", if (nzchar(u$unit_passed)) paste0("; unit passed: ", u$unit_passed) else ""))
  }
  ri("rplum options", "Normal vs Student-t for dates", "Student-t (normal = FALSE)", "rplum's default, passed explicitly")
  ri("rplum options", "rplum prompts and suggestions", "off", paste0("ask = FALSE, suggest = FALSE", if ("accept.suggestions" %in% dropped) "" else ", accept.suggestions = FALSE", ": no value was changed automatically"))
  ri("rplum options", "remember", "FALSE", "settings from earlier runs are not reused")
  ri("rplum options", "Arguments not passed (not accepted by the installed rplum)", if (length(dropped)) paste(dropped, collapse = ", ") else "none", if (length(dropped)) "newer options than this rplum version knows; the settings they would have fixed are covered by the other options" else "")
  ri("rplum options", "plot.pb", if (pbfix_used) "TRUE (rbacon's Pb-210 overlay drawing corrected for this run)" else "TRUE (package default)", if (pbfix_used) "rbacon 4.0.0 draws the modeled Pb-210 overlay with a 1-row matrix when depth is vertical, which stops with an error. For this run only, the tool gave that function its own image() that transposes the matrix; nothing else in the function was changed and rbacon is restored afterwards. Plum needs this overlay's calculations for its own Pb-210 overlap statistics." else "")
  ri("rplum options", "rotate.axes", "TRUE", paste0("passed to rplum: its own figures have depth on the vertical axis, 0 at the top, deeper downward (standing figure rule). The summary figure written by this tool follows Settings 'Figure age-depth axes': ", if (isTRUE(FIG$swap)) "age on y, depth on x (swapped)" else "depth on y, age on x"))
  K <- info$K %||% gi$K
  if (!is.null(K)) ri("rplum result", "Number of model sections (K)", K)
  th <- info$thick %||% gi$thick
  if (!is.null(th)) ri("rplum result", "Section thickness used (cm)", fmt_num(th))
  for (dl in diag_lines) ri("rplum diagnostics", "(from rplum's _summary.txt)", dl)
  if (main_pdf_ok) ri("Files", "Native rplum age-depth figure", basename(native_main), "rplum's own main figure (age-depth model with the modeled and measured Pb-210), copied from its run folder")
  ri("Files", "Native rplum data and prior/posterior panels", basename(native_pdf), "rplum's data preview and its MCMC/prior/posterior panels, drawn on a PDF opened by the tool")
  ri("Files", "Summary figure", paste(basename(figs), collapse = ", "))
  ri("Files", "Date panel figure(s)", rgui_panel_files_text(pfigs, S), "Settings: Figure date panels")
  ri("Reproducibility", "Seed", a$seed, "same seed + same inputs + same software versions is intended to repeat the run; this has not been verified for the C++ part")
  ri("Warnings", "Number of warnings", length(unique(iss$warnings)), "see the Warnings sheet")
  ri_df <- do.call(rbind, rows)

  xl <- file.path(folder, paste0(core, "_rplum_results.xlsx"))
  res <- tryCatch({ build_results_workbook(xl, ri_df, ages_out, dates_out, iss$warnings, dsum, dsum_notes, guide = GUIDE_PLUM, extra = list(Pb210_used = pb_used, Pb210_results = pb_res)); TRUE },
                  error = function(e) { log_fun(paste0("The results workbook could not be written: ", conditionMessage(e), "\n")); FALSE })
  write.csv(ages_out, file.path(folder, paste0(core, "_rplum_age_depth.csv")), row.names = FALSE)
  late <- setdiff(unique(iss$warnings), unique(iss$warnings)[seq_len(n_early_warnings)])
  if (length(late)) { log_fun("\nWARNINGS FROM THE RUN (also in the Warnings sheet):\n"); for (w in late) log_fun(paste0("  - ", w, "\n")) }
  log_fun(paste0("\nDONE. Results folder:\n  ", folder, "\n  Results workbook: ", basename(xl), if (!res) " (FAILED)" else "", "\n  Figures: ", paste(basename(c(figs, pfigs, if (main_pdf_ok) native_main, native_pdf)), collapse = ", "), "\n"))
  invisible(list(ok = res, folder = folder, workbook = xl, figures = c(figs, pfigs), info = info))
}
