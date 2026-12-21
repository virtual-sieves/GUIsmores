# GUIsmores - shared code (input workbook v0.1-draft)
# Reads and strictly validates the input workbook, converts depths and ages, and
# provides small helpers. No model is run here. Nothing is guessed: problems are
# reported with the sheet, column letter and row, and how to fix them.

RGUI_SCHEMA     <- "0.1-draft"
RGUI_VERSION    <- "0.1.0" # GUIsmores version shown in Run_info
RGUI_CURVES     <- c("IntCal20", "IntCal13", "IntCal09", "IntCal04", "IntCal98",
                     "Marine20", "Marine13", "Marine09", "Marine04", "Marine98",
                     "SHCal20", "SHCal13")
RGUI_POSTBOMB   <- c("none", "NH1", "NH2", "NH3", "SH1-2", "SH3", "Kure", "Levin-Kromer_2004", "Santos")
RGUI_AGE_TYPES  <- c("14C BP", "F14C", "pMC", "cal BP", "b2k", "C.E.", "B.C.E.")
RGUI_14C_TYPES  <- c("14C BP", "F14C", "pMC")
RGUI_MATERIALS  <- c("wood", "charcoal", "plant macrofossil", "shell", "bulk sediment", "other")
# curves and post-bomb choices the Bacon wrapper can pass on today
RGUI_BACON_CC   <- c(IntCal20 = 1, Marine20 = 2, SHCal20 = 3)
RGUI_BACON_PB   <- c(none = 0, NH1 = 1, NH2 = 2, NH3 = 3, "SH1-2" = 4, SH3 = 5)
RGUI_AGE_BASIS   <- c("conventional", "measured")
RGUI_ERRMODELS  <- c("Normal", "Student-t")
# rintcal stores each curve as "3Col_<name in lower case>.14C" in its extdata folder (Bacon's custom curve slot and clam read these files by name)
rintcal_curve_file <- function(name) paste0("3Col_", tolower(name), ".14C")
rintcal_curve_dir  <- function() system.file("extdata", package = "rintcal")
# returns the names among 'names' whose curve file is not found in the installed rintcal (empty if rintcal is not installed here: the check is then skipped)
rintcal_missing_curves <- function(names) {
  d <- rintcal_curve_dir()
  if (!nzchar(d)) return(character())
  names[!file.exists(file.path(d, rintcal_curve_file(names)))]
}
RGUI_LAMBDA     <- 8033   # Libby mean life, as used by rice and clam

DATES_REQUIRED <- c("Lab ID", "Depth", "Age type", "Age", "Error", "Include in model")
DATES_ALL <- c("Lab ID", "Depth", "Thickness", "Age type", "Age", "Error", "d13C (per mil)", "Age basis", "Calibration curve",
               "Reservoir offset (yr)", "Reservoir offset SD (yr)", "Include in model",
               "Reason if excluded", "Material", "Material detail", "Notes")

# ---------------------------------------------------------------- small helpers
col_letter <- function(i) {
  s <- ""
  while (i > 0) { r <- (i - 1) %% 26; s <- paste0(LETTERS[r + 1], s); i <- (i - 1) %/% 26 }
  s
}
# trimws that also removes the invisible spaces Excel and the web leave behind (non-breaking space, zero-width space, byte-order mark); the page's own trim already does
trimws <- function(x, which = c("both", "left", "right"), whitespace = "[ \t\r\n\u00a0\u200b\ufeff]") base::trimws(x, which = match.arg(which), whitespace = whitespace)
is_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
num <- function(x) {   # text that is not a plain decimal number (hexadecimal 0x147, Inf, NaN) is not a number here: as.numeric would accept it
  x <- as.character(x); x[!is.na(x) & grepl("^\\s*[-+]?0[xX]", x)] <- NA
  v <- suppressWarnings(as.numeric(x)); v[!is.finite(v)] <- NA_real_; v
}
fmt_num <- function(x) format(x, digits = 10, trim = TRUE, scientific = FALSE)
fmt_cm <- function(x) fmt_num(round(x, 3))   # depths in messages: no floating-point tails

new_issues <- function() { e <- new.env(); e$errors <- character(); e$warnings <- character(); e }
add_error <- function(iss, sheet, hdr, colname, row, msg, fix = NULL) {
  loc <- paste0("Sheet '", sheet, "'")
  if (!is.null(colname)) {
    j <- match(colname, hdr)
    loc <- paste0(loc, ", column ", if (is.na(j)) "?" else col_letter(j), " (", colname, ")")
  }
  if (!is.null(row)) loc <- paste0(loc, ", row ", row)
  iss$errors <- c(iss$errors, paste0(loc, ": ", msg, if (!is.null(fix)) paste0(" -> ", fix) else ""))
}
add_warning <- function(iss, text) iss$warnings <- c(iss$warnings, text)

# ---------------------------------------------------------------- reading
read_sheet <- function(path, sheet) {
  df <- tryCatch(openxlsx::read.xlsx(path, sheet = sheet, colNames = TRUE, skipEmptyRows = FALSE,
                                     detectDates = FALSE, sep.names = " ", na.strings = c("NA", "")),
                 error = function(e) NULL)
  if (is.data.frame(df)) {
    # some openxlsx versions return a text cell with a leading or trailing space as 'xml:space="preserve">text'; remove that wrapper
    # some workbooks written by other tools come back with non-ASCII letters as numeric entities (&#246;): turn them back into the letters
    unent <- function(x) {
      for (i in which(!is.na(x) & grepl("&#[xX]?[0-9A-Fa-f]+;", x))) {
        m <- gregexpr("&#[xX]?[0-9A-Fa-f]+;", x[i]); hits <- regmatches(x[i], m)[[1]]
        for (h in unique(hits)) { code <- sub("^&#([xX]?)([0-9A-Fa-f]+);$", "\\1|\\2", h); p <- strsplit(code, "|", fixed = TRUE)[[1]]
          n <- if (nzchar(p[1])) strtoi(p[2], 16L) else strtoi(p[2], 10L)
          if (!is.na(n)) x[i] <- gsub(h, intToUtf8(n), x[i], fixed = TRUE) }
      }
      x
    }
    fix <- function(x) unent(sub('^xml:space="preserve">', "", x))
    names(df) <- fix(names(df))
    for (j in seq_along(df)) if (is.character(df[[j]])) df[[j]] <- fix(df[[j]])
  }
  df
}

read_settings <- function(path, iss) {
  df <- read_sheet(path, "Settings")
  if (is.null(df) || ncol(df) < 2) {
    iss$errors <- c(iss$errors, "Sheet 'Settings' is missing or has fewer than two columns -> use the template workbook.")
    return(list())
  }
  keys <- trimws(as.character(df[[1]]))
  vals <- as.character(df[[2]])
  # workbooks made before the American spelling: Figure ... colour -> color, Colour-blind safe, Greyscale, light grey
  old <- grepl("^Figure ", keys)
  keys[old] <- sub("colour", "color", keys[old])
  keys[keys == "Figure age axis tick interval (yr)"] <- "Figure age axis major tick interval (yr)"       # rows renamed when minor tick intervals were added
  keys[keys == "Figure depth axis tick interval (cm)"] <- "Figure depth axis major tick interval (cm)"
  keys[keys == "Output depth minimum"] <- "Age model output depth minimum"       # rows renamed to separate them from the graph axis settings
  keys[keys == "Output depth maximum"] <- "Age model output depth maximum"
  keys[keys == "Output depth step"] <- "Age model output depth step"
  vals[old] <- sub("^Colour-blind safe$", "Color-blind safe", sub("^Greyscale$", "Grayscale", sub("^light grey$", "light gray", vals[old])))
  S <- as.list(vals)
  names(S) <- keys
  S[!is.na(keys) & nzchar(keys)]
}
sget <- function(S, key) { v <- S[[key]]; if (is.null(v) || is_blank(v)) NA_character_ else trimws(as.character(v)) }
# TRUE only when the workbook says mm; a blank or missing Depth unit is reported by check_settings, never allowed to crash a comparison
is_mm <- function(S) identical(sget(S, "Depth unit"), "mm")

# ---------------------------------------------------------------- which models to run (used by run_model.R)
# Every "Run ..." row in Settings must be Yes or No (blank = not run, and said so). Nothing is skipped silently:
# an unknown value, a renamed "Run ..." label or a missing row is reported by name.
RGUI_RUN_MODELS <- c("clam", "Bacon", "rplum", "coffee (strat)", "coffee (rings)", "tool Calibrate", "tool Convert", "tool Pool", "tool Weighted mean", "tool Overlap", "tool Older or younger", "tool Time span", "tool Combine as one", "tool Contaminate", "tool Muck", "tool Push normal", "tool Reservoir", "tool Sim date", "tool howmuchC14")
rgui_plan_runs <- function(S, models = RGUI_RUN_MODELS) {
  keys <- as.character(names(S)); rk <- keys[startsWith(keys, "Run ")]
  errors <- character(); notes <- character()
  for (k in unique(rk[duplicated(rk)]))
    errors <- c(errors, paste0("Settings has the row '", k, "' ", sum(rk == k), " times (rows ", paste(which(keys == k) + 1, collapse = ", "), ") -> keep one and delete the others, so it is clear which value is meant."))
  flags <- vapply(models, function(m) { v <- sget(S, paste0("Run ", m)); if (is.na(v)) "" else v }, character(1))
  for (k in rk) {
    m <- sub("^Run ", "", k)
    if (!(m %in% models)) { errors <- c(errors, paste0("Settings row '", k, "' is not a run row this version knows -> check the spelling against the template (for example 'Run Bacon', 'Run clam', 'Run tool Calibrate').")); next }
    v <- flags[[m]]
    if (nzchar(v) && !(v %in% c("Yes", "No")))
      errors <- c(errors, paste0("Settings row '", k, "' is '", v, "' -> type exactly Yes or No (use the drop-down in the Value cell)."))
  }
  blank <- models[flags == "" & paste0("Run ", models) %in% rk]
  absent <- models[!(paste0("Run ", models) %in% rk)]
  if (length(blank)) notes <- c(notes, paste0("The Value cell is blank for: ", paste(paste0("Run ", blank), collapse = ", "), ". Blank is treated as No (not run)."))
  core <- c("clam", "Bacon", "rplum", "coffee (strat)", "coffee (rings)")
  for (m in intersect(absent, core))
    errors <- c(errors, paste0("The Settings sheet has no 'Run ", m, "' row -> copy the row from the template and set it to Yes or No (nothing is assumed for a missing row)."))
  absent_t <- setdiff(absent, core)
  if (length(absent_t) && length(rk)) notes <- c(notes, paste0("The Settings sheet has no row for: ", paste(paste0("Run ", absent_t), collapse = ", "), ". These were not run (add the row from the template to use them)."))
  list(want = models[flags == "Yes"], flags = flags, errors = errors, notes = notes, n_run_rows = length(rk))
}

# Read the Settings sheet of the workbook for the run launcher; says plainly when the file is not a readable .xlsx
rgui_open_for_run <- function(wb_path) {
  iss0 <- new_issues(); tmp <- tempfile(fileext = ".xlsx")
  invisible(file.copy(wb_path, tmp, overwrite = TRUE))
  sheets <- tryCatch(suppressWarnings(openxlsx::getSheetNames(tmp)), error = function(e) NULL)
  if (is.null(sheets)) {
    iss0$errors <- c(iss0$errors, paste0("The file '", basename(wb_path), "' could not be opened as an Excel workbook -> it must be a real .xlsx file (not .csv, .xls or .ods, and not just renamed) made from the template, and not damaged."))
    return(list(S0 = list(), iss0 = iss0))
  }
  list(S0 = tryCatch(suppressWarnings(read_settings(tmp, iss0)), error = function(e) list()), iss0 = iss0)
}

# Run every model set to Yes, then print one summary. run_one(m) runs one model (m as in RGUI_RUN_MODELS) and returns its result list.
# Returns the exit status (0 = everything that was set to Yes ran; 1 = a problem; the window text says which).
rgui_run_workbook <- function(S0, iss0, run_one, models = RGUI_RUN_MODELS) {
  plan <- rgui_plan_runs(S0, models)
  if (!length(S0) || plan$n_run_rows == 0) {
    cat("\nThe Settings sheet could not be read, or has no 'Run ...' rows.\n")
    cat("Check that the file is a workbook made from the template (Settings sheet, columns Setting and Value).\n")
    if (length(iss0$errors)) for (e in iss0$errors) cat("  *", e, "\n")
    return(1L)
  }
  if (length(plan$errors)) {
    cat("\nTHE SETTINGS SHEET HAS ", length(plan$errors), " PROBLEM(S) IN ITS 'Run ...' ROWS. NOTHING WAS RUN:\n", sep = "")
    for (e in plan$errors) cat("  *", e, "\n")
    return(1L)
  }
  for (n in plan$notes) cat("\nNote: ", n, "\n", sep = "")
  want <- plan$want
  if (!length(want)) {
    cat("\nNothing is set to Yes in the Settings sheet (rows 'Run clam', 'Run Bacon', 'Run tool Calibrate', ...). Nothing to run.\n")
    return(0L)
  }
  cat("  Set to Yes in this workbook:", paste(want, collapse = ", "), "\n")
  status <- character(length(want)); names(status) <- want
  for (m in want) {
    r <- tryCatch(run_one(m), error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    status[[m]] <- if (isTRUE(r$ok)) paste0("ran", if (!is.null(r$folder) && length(r$folder) == 1 && !is.na(r$folder)) paste0(" - results in ", r$folder) else "")
                   else if (!is.null(r$error)) paste0("STOPPED with an error: ", r$error)
                   else if (!is.null(r$folder) && length(r$folder) == 1 && !is.na(r$folder)) paste0("STOPPED with an error after it started (see the message above; any partial files are in ", r$folder, ")")
                   else "NOT RUN - the workbook has problems for this model (listed above)"
  }
  cat("\n  SUMMARY (", length(want), " set to Yes", if (any(plan$flags == "No")) paste0("; ", sum(plan$flags == "No"), " set to No"), ")\n", sep = "")
  for (m in want) cat("    ", formatC(m, width = -22), status[[m]], "\n", sep = "")
  if (all(startsWith(status, "ran"))) 0L else 1L
}

# ---------------------------------------------------------------- Settings checks
check_settings <- function(S, iss, model_key, any_14c) {
  hdr <- c("Setting", "Value")
  row_of <- function(key) { i <- match(key, names(S)); if (is.na(i)) NULL else i + 1 }
  kk <- as.character(names(S))
  for (k in unique(kk[duplicated(kk) & !startsWith(kk, "Run ")]))
    add_error(iss, "Settings", hdr, "Setting", which(kk == k)[2] + 1, paste0("'", k, "' appears more than once (rows ", paste(which(kk == k) + 1, collapse = " and "), ")"), "delete the extra row so it is clear which value is meant")
  need <- function(key) {
    v <- sget(S, key)
    if (is.na(v)) {
      if (is.na(match(key, names(S))))
        iss$errors <- c(iss$errors, paste0("Sheet 'Settings': the setting '", key, "' is missing -> copy it from the template workbook."))
      else
        add_error(iss, "Settings", hdr, "Value", row_of(key), paste0("'", key, "' is required but blank"), "fill in a value (see the Allowed values column)")
    }
    v
  }
  v <- need("Schema version")
  if (!is.na(v) && v != RGUI_SCHEMA)
    add_error(iss, "Settings", hdr, "Value", row_of("Schema version"), paste0("schema version '", v, "' is not '", RGUI_SCHEMA, "'"), "use the matching template; do not edit this cell")
  v <- need("Core ID")
  if (!is.na(v) && !grepl("^[A-Za-z0-9_]+$", v))
    add_error(iss, "Settings", hdr, "Value", row_of("Core ID"), paste0("Core ID '", v, "' contains characters other than letters, digits and underscore"), "remove spaces and punctuation")
  if (!is.na(v) && nchar(v) > 40)
    add_error(iss, "Settings", hdr, "Value", row_of("Core ID"), paste0("Core ID is ", nchar(v), " characters long; the longest allowed is 40 (the Core ID is part of every folder and file name, and Windows refuses very long paths)"), "shorten the Core ID (the full title can go in Core name)")
  v <- need("Depth unit")
  if (!is.na(v) && !(v %in% c("cm", "mm")))
    add_error(iss, "Settings", hdr, "Value", row_of("Depth unit"), paste0("depth unit '", v, "' is not cm or mm"), "choose cm or mm")
  v <- need("Depth position")
  if (!is.na(v) && !(v %in% c("top", "mid", "bottom")))
    add_error(iss, "Settings", hdr, "Value", row_of("Depth position"), paste0("depth position '", v, "' is not top, mid or bottom"), "choose top, mid or bottom")
  v <- need("Post-bomb curve")
  if (!is.na(v) && !(v %in% RGUI_POSTBOMB))
    add_error(iss, "Settings", hdr, "Value", row_of("Post-bomb curve"), paste0("post-bomb curve '", v, "' is not in the list"), "choose from the drop-down")
  if (any_14c) {
    v <- need("Default calibration curve")
    if (!is.na(v) && !(v %in% RGUI_CURVES))
      add_error(iss, "Settings", hdr, "Value", row_of("Default calibration curve"), paste0("curve '", v, "' is not in the list"), "choose from the drop-down")
  }
  v <- need("Default reservoir offset (yr)")
  if (!is.na(v) && is.na(num(v)))
    add_error(iss, "Settings", hdr, "Value", row_of("Default reservoir offset (yr)"), paste0("'", v, "' is not a number"), "enter a number of years (0 for none)")
  else if (!is.na(v) && abs(num(v)) > 2500) add_warning(iss, paste0("Settings: a default reservoir offset of ", v, " years is very large (marine offsets are about 400 and hard-water offsets rarely pass 2000); please check it."))
  v <- need("Default reservoir offset SD (yr)")
  if (!is.na(v) && (is.na(num(v)) || num(v) < 0))
    add_error(iss, "Settings", hdr, "Value", row_of("Default reservoir offset SD (yr)"), paste0("'", v, "' is not a number >= 0"), "enter a number of years >= 0 (0 for none)")
  else if (!is.na(v) && num(v) > 1000) add_warning(iss, paste0("Settings: a default reservoir offset SD of ", v, " years is very large; please check it."))
  v <- need("Confidence interval (probability)")
  if (!is.na(v) && (is.na(num(v)) || num(v) <= 0 || num(v) >= 1))
    add_error(iss, "Settings", hdr, "Value", row_of("Confidence interval (probability)"), paste0("'", v, "' is not a number between 0 and 1"), "for example 0.95")
  v <- need("14C age basis")
  if (!is.na(v) && !(v %in% RGUI_AGE_BASIS))
    add_error(iss, "Settings", hdr, "Value", row_of("14C age basis"), paste0("'", v, "' is not conventional or measured"), "choose from the drop-down")
  v <- need("Date summary error model")
  if (!is.na(v) && !(v %in% RGUI_ERRMODELS))
    add_error(iss, "Settings", hdr, "Value", row_of("Date summary error model"), paste0("'", v, "' is not Normal or Student-t"), "choose from the drop-down")
  v <- sget(S, "Reference year for BP (fixed)")
  if (!is.na(v) && v != "1950 C.E.")
    add_error(iss, "Settings", hdr, "Value", row_of("Reference year for BP (fixed)"), "this row is fixed at '1950 C.E.' in this version", "restore the original value; use age type b2k for data referenced to 2000")
  v <- sget(S, "B.C.E. year convention (fixed)")
  if (!is.na(v) && v != "no year 0")
    add_error(iss, "Settings", hdr, "Value", row_of("B.C.E. year convention (fixed)"), "this row is fixed at 'no year 0' in this version", "restore the original value")
  v <- need(model_key)
  if (!is.na(v) && !(v %in% c("Yes", "No")))
    add_error(iss, "Settings", hdr, "Value", row_of(model_key), paste0("'", v, "' is not Yes or No"), "choose Yes or No")
  for (k in c("Age model output depth minimum", "Age model output depth maximum", "Age model output depth step")) {
    v <- sget(S, k)
    if (!is.na(v) && is.na(num(v)))
      add_error(iss, "Settings", hdr, "Value", row_of(k), paste0("'", v, "' is not a number"), "enter a number or leave blank")
  }
  check_fig_settings(S, iss)
  fig_set_theme(S, iss)   # every run passes through here (models) or through tools_settings (date tools): the figure theme is fixed once per run
  invisible(NULL)
}

# ---------------------------------------------------------------- Dates checks
# Run_info text for the date-panel figure files; says why there are none when the beside layout was skipped for swapped axes
rgui_panel_files_text <- function(pfigs, S) {
  if (length(pfigs)) return(paste(basename(pfigs), collapse = ", "))
  if (isTRUE(FIG$swap) && !identical(FIG$panels, "none") && isTRUE(grepl("beside", FIG$panel_layout))) "none - the 'beside the age-depth plot' layout was skipped because 'Figure age-depth axes' puts age on y (choose 'separate figure' or the default axes)"
  else "none"
}

# Cells that Excel stored as a DATE (a date-formatted number such as 43831) in a sheet. A date typed where a number belongs would otherwise be read as that serial number.
# Reads the .xlsx directly (cell styles); returns data.frame(col = column letter, row = row number), empty if none or if the file cannot be inspected.
# hidden sheets, and hidden rows that hold data, in the sheets the tool reads. Hiding does not exclude anything: R reads them like visible ones.
# Returns a character vector of warning texts (empty when nothing is hidden or the file cannot be inspected).
rgui_hidden <- function(path, sheets_read = c("Settings", "Dates", "Pb210", "Structure", "Model_options", "Strat", "Rings")) {
  tryCatch({
    td <- tempfile("xl"); dir.create(td); on.exit(unlink(td, recursive = TRUE), add = TRUE)
    utils::unzip(path, exdir = td)
    rd <- function(f) { p <- file.path(td, f); if (file.exists(p)) paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n") else "" }
    wbx <- rd("xl/workbook.xml"); rels <- rd("xl/_rels/workbook.xml.rels")
    sh <- regmatches(wbx, gregexpr("<sheet [^>]*>", wbx))[[1]]
    nm <- gsub("&amp;", "&", sub('.*name="([^"]*)".*', "\\1", sh)); rid <- sub('.*r:id="([^"]*)".*', "\\1", sh)
    hid <- grepl('state="(hidden|veryHidden)"', sh)
    rl <- regmatches(rels, gregexpr("<Relationship [^>]*>", rels))[[1]]
    out <- character()
    hs <- nm[hid & nm %in% c(sheets_read, grep("^Tool_", nm, value = TRUE))]
    if (length(hs)) out <- c(out, paste0("The sheet", if (length(hs) > 1) "s", " ", paste0("'", hs, "'", collapse = ", "), if (length(hs) > 1) " are" else " is", " hidden in the workbook. Hidden sheets are read like any other sheet."))
    for (k in which(nm %in% c(setdiff(sheets_read, "Settings"), grep("^Tool_", nm, value = TRUE)))) {
      tgt <- NA_character_
      for (r in rl) if (grepl(paste0('Id="', rid[k], '"'), r, fixed = TRUE)) tgt <- sub('.*Target="([^"]*)".*', "\\1", r)
      if (is.na(tgt)) next
      sx <- rd(file.path("xl", sub("^/?(xl/)?", "", tgt))); if (!nzchar(sx)) next
      rows <- regmatches(sx, gregexpr("<row [^>]*>", sx))[[1]]
      rows <- rows[grepl('hidden="(1|true)"', rows)]
      if (!length(rows)) next
      rn <- suppressWarnings(as.integer(sub('.*[ ]r="([0-9]+)".*', "\\1", rows))); rn <- rn[!is.na(rn) & rn >= 2]
      # only rows that hold something: a hidden row is followed by cells with a value (<v>) in the sheet xml
      keep <- vapply(rn, function(r) { m <- regmatches(sx, regexpr(paste0('<row (?:[^>]*? )?r="', r, '"[^>]*>.*?</row>'), sx, perl = TRUE)); length(m) == 1 && grepl("<v>|<is>", m) }, logical(1))
      rn <- rn[keep]
      if (length(rn)) out <- c(out, paste0("Sheet '", nm[k], "': row", if (length(rn) > 1) "s", " ", paste(head(rn, 12), collapse = ", "), if (length(rn) > 12) ", ...", if (length(rn) > 1) " are" else " is", " hidden in the workbook. Hidden rows are used like any other row; to leave a date out of a model, set Include in model to No."))
    }
    out
  }, error = function(e) character())
}

rgui_date_cells <- function(path, sheet) {
  none <- data.frame(col = character(), row = integer(), stringsAsFactors = FALSE)
  tryCatch({
    td <- tempfile("xl"); dir.create(td); on.exit(unlink(td, recursive = TRUE), add = TRUE)
    utils::unzip(path, exdir = td)
    rd <- function(f) { p <- file.path(td, f); if (file.exists(p)) paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n") else "" }
    wbx <- rd("xl/workbook.xml"); rels <- rd("xl/_rels/workbook.xml.rels")
    sh <- regmatches(wbx, gregexpr("<sheet [^>]*>", wbx))[[1]]
    nm <- sub('.*name="([^"]*)".*', "\\1", sh); nm <- gsub("&amp;", "&", nm)
    rid <- sub('.*r:id="([^"]*)".*', "\\1", sh)
    k <- match(sheet, nm); if (is.na(k)) return(none)
    rl <- regmatches(rels, gregexpr("<Relationship [^>]*>", rels))[[1]]
    tgt <- NA_character_
    for (r in rl) if (grepl(paste0('Id="', rid[k], '"'), r, fixed = TRUE)) tgt <- sub('.*Target="([^"]*)".*', "\\1", r)
    if (is.na(tgt)) tgt <- paste0("worksheets/sheet", k, ".xml")
    tgt <- sub("^/?(xl/)?", "", tgt)
    sx <- rd(file.path("xl", tgt)); st <- rd("xl/styles.xml")
    if (!nzchar(sx) || !nzchar(st)) return(none)
    cx <- sub(".*<cellXfs[^>]*>(.*?)</cellXfs>.*", "\\1", st, perl = TRUE)
    xfs <- regmatches(cx, gregexpr("<xf [^>]*?/?>", cx, perl = TRUE))[[1]]
    fid <- suppressWarnings(as.integer(sub('.*numFmtId="([0-9]+)".*', "\\1", xfs)))
    cust <- regmatches(st, gregexpr("<numFmt [^>]*>", st))[[1]]
    cid <- as.integer(sub('.*numFmtId="([0-9]+)".*', "\\1", cust)); ccode <- sub('.*formatCode="([^"]*)".*', "\\1", cust)
    is_date_fmt <- function(id) {
      if (is.na(id)) return(FALSE)
      if (id %in% c(14:22, 45:47)) return(TRUE)
      j <- match(id, cid)
      if (is.na(j)) return(FALSE)
      code <- gsub('"[^"]*"|\\[[^]]*\\]|\\\\.', "", ccode[j])   # drop quoted text, [colors]/[h] and escaped characters
      grepl("[ymdhs]", code, ignore.case = TRUE) && !grepl("^General$", code)
    }
    dates_xf <- vapply(fid, is_date_fmt, logical(1))
    cells <- regmatches(sx, gregexpr("<c [^>]*?(/>|>)", sx))[[1]]
    ref <- sub('.*\\br="([A-Z]+[0-9]+)".*', "\\1", cells)
    sty <- suppressWarnings(as.integer(ifelse(grepl('\\bs="', cells), sub('.*\\bs="([0-9]+)".*', "\\1", cells), NA)))
    typ <- ifelse(grepl('\\bt="', cells), sub('.*\\bt="([a-zA-Z]+)".*', "\\1", cells), "n")
    hit <- !is.na(sty) & typ == "n" & dates_xf[sty + 1]
    if (!any(hit)) return(none)
    # a cell with a date style but no value is not a problem: keep only cells that hold a value
    withv <- grepl("/>$", cells) == FALSE
    hit <- hit & withv
    data.frame(col = sub("[0-9]+", "", ref[hit]), row = as.integer(sub("[A-Z]+", "", ref[hit])), stringsAsFactors = FALSE)
  }, error = function(e) none)
}

check_dates <- function(D, S, iss, depth_position, post_bomb, allow_empty = FALSE, sheet = "Dates", required = DATES_REQUIRED, tool = FALSE) {
  # tool = TRUE: the date-tools sheet (Tool_Calibrate): no depth or include columns, 14C-type ages only
  hdr <- names(D)
  miss <- setdiff(required, hdr)
  if (length(miss)) {
    iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "': required column(s) missing or misspelled: ", paste(miss, collapse = ", "),
                                       " -> headers must match the template exactly (including capital letters)."))
    return(NULL)
  }
  g <- function(name) if (name %in% hdr) D[[name]] else rep(NA, nrow(D))
  # keep only rows with something typed in the entry columns (ignores the calculated column and empty rows)
  entry <- cbind(g("Lab ID"), g("Depth"), g("Age type"), g("Age"), g("Error"), g("Include in model"))
  keep <- which(apply(entry, 1, function(r) any(!is_blank(r))))
  if (length(keep) == 0 && !allow_empty) {
    iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "': no data rows found -> enter at least ", if (tool) "one date." else "two dates."))
    return(NULL)
  }
  xl_row <- keep + 1   # Excel row numbers (header = row 1); D itself is kept whole so g(...)[keep] picks the right rows even when a blank row sits inside the table
  n <- length(keep)
  out <- data.frame(xl_row = xl_row, lab = trimws(as.character(g("Lab ID")[keep])), stringsAsFactors = FALSE)
  out$depth_in <- num(g("Depth")[keep]); out$thick_in <- num(g("Thickness")[keep])
  out$age_type <- trimws(as.character(g("Age type")[keep])); out$age_in <- num(g("Age")[keep]); out$err_in <- num(g("Error")[keep])
  out$d13c_in <- num(g("d13C (per mil)")[keep])
  out$basis_in <- trimws(as.character(g("Age basis")[keep]))
  out$curve_in <- trimws(as.character(g("Calibration curve")[keep]))
  out$dR_in <- num(g("Reservoir offset (yr)")[keep]); out$dSD_in <- num(g("Reservoir offset SD (yr)")[keep])
  out$include <- trimws(as.character(g("Include in model")[keep])); out$reason <- trimws(as.character(g("Reason if excluded")[keep]))
  out$material <- trimws(as.character(g("Material")[keep])); out$material_detail <- trimws(as.character(g("Material detail")[keep]))
  raw <- function(name) g(name)[keep]
  E <- function(name, i, msg, fix) add_error(iss, sheet, hdr, name, xl_row[i], msg, fix)

  seen <- character()
  thick_missing <- integer()
  for (i in seq_len(n)) {
    lab <- out$lab[i]
    if (is_blank(lab)) E("Lab ID", i, "Lab ID is blank", "give every date a unique Lab ID")
    else {
      if (lab %in% seen) E("Lab ID", i, paste0("duplicate Lab ID '", lab, "'"), "Lab IDs must be unique")
      if (grepl("[,\"]", lab)) E("Lab ID", i, paste0("Lab ID '", lab, "' contains a comma or quotation mark"), "remove them (they break the model's input file)")
      seen <- c(seen, lab)
    }
    if (!tool) {
      if (is_blank(raw("Depth")[i])) E("Depth", i, "Depth is blank", "enter the depth")
      else if (is.na(out$depth_in[i]) || out$depth_in[i] < 0) E("Depth", i, paste0("'", raw("Depth")[i], "' is not a number >= 0"), "enter a depth of 0 or more")
      if (!is_blank(raw("Thickness")[i]) && (is.na(out$thick_in[i]) || out$thick_in[i] < 0)) E("Thickness", i, paste0("'", raw("Thickness")[i], "' is not a number >= 0"), "enter a thickness or leave blank")
    }
    if (depth_position != "mid" && (is.na(out$thick_in[i]) || out$thick_in[i] <= 0)) thick_missing <- c(thick_missing, i)
    at <- out$age_type[i]
    ok_types <- if (tool) RGUI_14C_TYPES else RGUI_AGE_TYPES
    if (is_blank(at) || !(at %in% ok_types)) E("Age type", i, paste0("'", if (is_blank(at)) "" else at, "' is not an allowed age type", if (tool && !is_blank(at) && at %in% RGUI_AGE_TYPES) " for calibration (calendar ages are not calibrated)" else ""), paste0("choose one of: ", paste(ok_types, collapse = ", "), if (tool) " (use the Convert tool for calendar scales)" else ""))
    if (is_blank(raw("Age")[i]) || is.na(out$age_in[i])) E("Age", i, paste0("'", if (is_blank(raw("Age")[i])) "" else raw("Age")[i], "' is not a number"), "enter the age value")
    if (is_blank(raw("Error")[i]) || is.na(out$err_in[i])) E("Error", i, "Error is blank or not a number", "enter the 1 standard deviation error")
    else if (out$err_in[i] <= 0) E("Error", i, "Error must be greater than 0", "enter the reported 1 standard deviation error")
    if (!is.na(out$err_in[i]) && out$err_in[i] > 1000) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): an error of ", fmt_num(out$err_in[i]), " is unusually large (laboratory 1 sd errors are mostly 15 to 500 years); please check that it is the 1 standard deviation error in years."))
    if (!is.na(out$dR_in[i]) && abs(out$dR_in[i]) > 2500) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): a reservoir offset of ", fmt_num(out$dR_in[i]), " years is very large (marine offsets are about 400 and hard-water offsets rarely pass 2000); please check it."))
    if (!is.na(out$dSD_in[i]) && out$dSD_in[i] > 1000) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): a reservoir offset SD of ", fmt_num(out$dSD_in[i]), " years is very large; please check it."))
    # age vs type
    if (!is.na(at) && at %in% RGUI_AGE_TYPES && !is.na(out$age_in[i])) {
      a <- out$age_in[i]
      if (at == "B.C.E." && a <= 0) E("Age", i, "B.C.E. ages are entered as positive numbers", "for example 700 for 700 B.C.E.")
      if (at == "F14C" && a < 0) E("Age", i, "F14C cannot be negative", "check the value")
      if (at == "pMC" && a < 0) E("Age", i, "pMC cannot be negative", "check the value")
      if (at == "F14C" && a == 0) E("Age", i, "F14C of 0 means no radiocarbon is left, so the sample has no calibratable age", "enter the measured F14C above 0, or leave this date out (Include = No)")
      if (at == "pMC" && a == 0) E("Age", i, "pMC of 0 means no radiocarbon is left, so the sample has no calibratable age", "enter the measured pMC above 0, or leave this date out (Include = No)")
      if (at == "C.E." && a == 0) E("Age", i, "there is no year 0 (1 B.C.E. is followed by 1 C.E.)", "enter the C.E. year as 1 or more, or the B.C.E. year with age type B.C.E.")
      # 14C-equivalent age and error of an F14C or pMC date, for the plausibility warnings
      f_eq <- if (at == "F14C" && a > 0) a else if (at == "pMC" && a > 0) a / 100 else NA_real_
      a_eq <- if (!is.na(f_eq)) -RGUI_LAMBDA * log(f_eq) else if (at == "14C BP") a else NA_real_
      e_eq <- if (!is.na(f_eq) && !is.na(out$err_in[i])) RGUI_LAMBDA * out$err_in[i] / a else NA_real_
      if (!is.na(f_eq) && a_eq > 50000) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): ", fmt_num(a), " ", at, " is equivalent to a 14C age of ", fmt_num(round(a_eq)), " BP, beyond the practical limit of radiocarbon dating (about 50,000 BP); please check the value."))
      if (!is.na(e_eq) && e_eq > 1000) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): the error of ", fmt_num(out$err_in[i]), " ", at, " is equivalent to ", fmt_num(round(e_eq)), " 14C years, which is unusually large; please check it."))
      if (at %in% c("14C BP", "cal BP", "b2k") && !is.na(out$err_in[i]) && a >= 0 && out$err_in[i] > a && out$err_in[i] > 100)
        add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): the error (", fmt_num(out$err_in[i]), ") is larger than the age (", fmt_num(a), "); are the Age and Error columns swapped?"))
      if (at %in% c("14C BP", "cal BP", "b2k", "C.E.", "B.C.E.") && grepl("^[0-9]{1,3}\\.[0-9]{3}$", trimws(as.character(raw("Age")[i]))) && a < 1000 && at != "C.E.")
        add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): the age was typed as '", trimws(as.character(raw("Age")[i])), "' and is read as ", fmt_num(a), ", not ", fmt_num(a * 1000), "; if the dot is a thousands separator, type ", fmt_num(a * 1000), " without it."))
      if (at == "F14C" && a > 3) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): F14C above 3 is unusual; please check."))
      if (at == "pMC" && a > 300) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): pMC above 300 is unusual; please check."))
      if (at == "14C BP" && a > 50000) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): a 14C age of ", fmt_num(a), " BP is beyond the practical limit of radiocarbon dating (about 50,000 BP); please check the value."))
      if (at == "C.E." && a > as.numeric(format(Sys.Date(), "%Y"))) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): the C.E. year ", fmt_num(a), " is in the future; please check the value."))
      if (at %in% c("cal BP", "b2k") && (if (at == "cal BP") a else a - 50) < 1950 - as.numeric(format(Sys.Date(), "%Y"))) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): ", fmt_num(a), " ", at, " is a date in the future (after ", format(Sys.Date(), "%Y"), " C.E.); please check the value."))
      if (at == "14C BP" && a < 0 && post_bomb == "none") E("Age", i, "negative 14C age (post-bomb) but Post-bomb curve is 'none'", "choose a post-bomb curve in Settings")
      if (at %in% c("F14C", "pMC") && ((at == "F14C" && a > 1) || (at == "pMC" && a > 100)) && post_bomb == "none")
        E("Age", i, paste0(at, " above modern (post-bomb) but Post-bomb curve is 'none'"), "choose a post-bomb curve in Settings")
    }
    # d13C (optional)
    if (!is_blank(raw("d13C (per mil)")[i])) {
      if (is.na(out$d13c_in[i])) E("d13C (per mil)", i, paste0("'", raw("d13C (per mil)")[i], "' is not a number"), "enter the value in per mil (for example -27.3) or leave blank")
      else if (out$d13c_in[i] < -60 || out$d13c_in[i] > 10) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): d13C of ", out$d13c_in[i], " per mil is outside the usual range (-60 to +10); please check the sign and units."))
    }
    # age basis (conventional / measured) and the d13C it needs
    bs <- out$basis_in[i]; bs_default <- sget(S, "14C age basis")
    if (!is_blank(bs) && !(bs %in% RGUI_AGE_BASIS)) E("Age basis", i, paste0("'", bs, "' is not conventional or measured"), "choose from the drop-down or leave blank for the Settings value")
    else {
      eff <- if (is_blank(bs)) bs_default else bs
      if (!is_blank(bs) && bs == "measured" && !is.na(at) && at != "14C BP")
        E("Age basis", i, paste0("'measured' only applies to 14C BP rows, but the age type is ", at), "leave Age basis blank (F14C and pMC are taken as already corrected; calendar ages are not radiocarbon)")
      if (!is.na(eff) && eff == "measured" && !is.na(at) && at == "14C BP" && (is.na(out$d13c_in[i])))
        E("d13C (per mil)", i, "the age basis is measured, so the d13C correction needs this value", "enter the IRMS d13C in per mil, or set Age basis to conventional if the age is already corrected")
    }
    # values typed on a calendar-age row are not used (reservoir offset, d13C and basis apply to 14C BP, F14C and pMC rows only)
    if (!tool && !is.na(at) && at %in% c("cal BP", "b2k", "C.E.", "B.C.E.")) {
      ign <- c(if (!is_blank(raw("Reservoir offset (yr)")[i])) "Reservoir offset (yr)", if (!is_blank(raw("Reservoir offset SD (yr)")[i])) "Reservoir offset SD (yr)",
               if (!is_blank(raw("d13C (per mil)")[i])) "d13C (per mil)", if (!is_blank(bs) && !identical(bs, "measured")) "Age basis")
      if (length(ign)) add_warning(iss, paste0(sheet, " row ", xl_row[i], " (", lab, "): the age type is ", at, ", a calendar scale, so the value(s) in ", paste(ign, collapse = ", "), " are ignored (they apply only to 14C BP, F14C and pMC rows)."))
    }
    # curve
    cv <- out$curve_in[i]
    if (!is_blank(cv)) {
      if (!is.na(at) && !(at %in% RGUI_14C_TYPES)) E("Calibration curve", i, paste0("a curve is given but age type '", at, "' is a calendar scale"), "leave the curve blank for cal BP, b2k, C.E. and B.C.E. rows")
      else if (!(cv %in% RGUI_CURVES)) E("Calibration curve", i, paste0("'", cv, "' is not in the curve list"), "choose from the drop-down or leave blank for the default")
    }
    # reservoir
    if (!is_blank(raw("Reservoir offset (yr)")[i]) && is.na(out$dR_in[i])) E("Reservoir offset (yr)", i, "not a number", "enter years or leave blank")
    if (!is_blank(raw("Reservoir offset SD (yr)")[i]) && (is.na(out$dSD_in[i]) || out$dSD_in[i] < 0)) E("Reservoir offset SD (yr)", i, "not a number >= 0", "enter years or leave blank")
    # include
    inc <- out$include[i]
    if (tool) { } else
    if (is_blank(inc) || !(inc %in% c("Yes", "No"))) E("Include in model", i, paste0("'", if (is_blank(inc)) "" else inc, "' is not Yes or No"), "every row needs Yes or No")
    else if (inc == "No" && is_blank(out$reason[i])) E("Reason if excluded", i, "a reason is required when Include in model is No", "for example: reworked, contaminated")
    # material
    mt <- out$material[i]
    if (!is_blank(mt) && !(mt %in% RGUI_MATERIALS)) E("Material", i, paste0("'", mt, "' is not in the pick-list"), "choose from the list, or choose other and describe it in Material detail")
  }
  if (length(thick_missing))
    add_error(iss, sheet, hdr, "Thickness", NULL, paste0("thickness is required because Depth position is '", depth_position, "' (needed to find the middle of the sample); missing or not above 0 in row(s) ",
              paste(xl_row[thick_missing], collapse = ", ")), "enter the sample thickness (the depth range it covers), or change Depth position to mid in Settings")
  if (!tool) {   # sizes that are almost certainly in the wrong unit (the depth unit in Settings applies to every depth)
    fU <- if (is_mm(S)) 0.1 else 1; unit_txt <- if (is_mm(S)) "mm" else "cm"
    th <- which(!is.na(out$thick_in) & out$thick_in * fU > 50)
    if (length(th)) add_warning(iss, paste0(sheet, " row(s) ", paste(xl_row[th], collapse = ", "), ": a thickness over 50 cm (", paste(fmt_num(out$thick_in[th]), collapse = ", "), " ", unit_txt, ") is unusual for one dated sample; please check the value and the Depth unit."))
    dpm <- suppressWarnings(max(out$depth_in * fU, na.rm = TRUE))
    if (is.finite(dpm) && dpm > 3000) add_warning(iss, paste0(sheet, ": the deepest date is at ", fmt_num(dpm), " cm (", fmt_num(dpm / 100), " m), deeper than almost any sediment core; if the depths are in mm, set Depth unit to mm in Settings."))
  }
  dc <- attr(D, "date_cells")
  if (!is.null(dc) && nrow(dc)) for (q in seq_len(nrow(dc))) {
    j <- match(dc$col[q], vapply(seq_along(hdr), col_letter, character(1)))
    if (!is.na(j) && hdr[j] %in% c("Depth", "Thickness", "Age", "Error", "d13C (per mil)", "Reservoir offset (yr)", "Reservoir offset SD (yr)") && dc$row[q] %in% xl_row)
      add_error(iss, sheet, hdr, hdr[j], dc$row[q], "this cell is formatted as a date, so Excel stored a date number (for example 43831 for 1 January 2020) instead of your value", "clear the cell, format it as Number (or General), and type the value again")
  }
  if (tool) { out$depth_in <- 0; out$thick_in <- NA_real_; out$include <- "Yes"; out$reason <- NA_character_ }
  out
}

# ---------------------------------------------------------------- conversions
to_cal_bp <- function(type, age) {
  switch(type,
         "cal BP" = age,
         "C.E."   = 1950 - age,
         "B.C.E." = 1949 + age,
         "b2k"    = age - 50,
         NA_real_)
}

convert_dates <- function(Dt, S, iss) {
  unit <- sget(S, "Depth unit"); pos <- sget(S, "Depth position")
  default_curve <- sget(S, "Default calibration curve")
  dR0 <- num(sget(S, "Default reservoir offset (yr)")); dS0 <- num(sget(S, "Default reservoir offset SD (yr)"))
  f <- if (identical(unit, "mm")) 0.1 else 1
  Dt$depth_cm_in <- Dt$depth_in * f
  th_cm <- Dt$thick_in * f
  if (is.na(pos) || !(pos %in% c("top", "mid", "bottom"))) pos <- "mid"   # only so nothing crashes: a blank or wrong Depth position is already reported as a problem and the run stops
  Dt$depth_cm <- switch(pos, mid = Dt$depth_cm_in, top = Dt$depth_cm_in + th_cm / 2, bottom = Dt$depth_cm_in - th_cm / 2)
  Dt$thick_cm <- th_cm
  Dt$is14c <- Dt$age_type %in% RGUI_14C_TYPES
  Dt$curve_used <- ifelse(Dt$is14c, ifelse(is_blank(Dt$curve_in), default_curve, Dt$curve_in), NA_character_)
  Dt$curve_source <- ifelse(Dt$is14c, ifelse(is_blank(Dt$curve_in), "default (Settings)", "per-date"), NA_character_)
  Dt$dR_used <- ifelse(Dt$is14c, ifelse(is.na(Dt$dR_in), dR0, Dt$dR_in), 0)
  Dt$dSD_used <- ifelse(Dt$is14c, ifelse(is.na(Dt$dSD_in), dS0, Dt$dSD_in), 0)
  Dt$offset_source <- ifelse(Dt$is14c, ifelse(is.na(Dt$dR_in) & is.na(Dt$dSD_in), "default (Settings)", "per-date (blank parts use default)"), NA_character_)
  basis0 <- sget(S, "14C age basis")
  Dt$basis_used <- ifelse(Dt$age_type == "14C BP", ifelse(is_blank(Dt$basis_in), basis0, Dt$basis_in), NA_character_)
  Dt$basis_source <- ifelse(Dt$age_type == "14C BP", ifelse(is_blank(Dt$basis_in), "default (Settings)", "per-date"), NA_character_)
  Dt$age_used <- NA_real_; Dt$err_used <- Dt$err_in; Dt$scale_used <- NA_character_; Dt$conversion <- ""
  for (i in seq_len(nrow(Dt))) {
    t <- Dt$age_type[i]; a <- Dt$age_in[i]; e <- Dt$err_in[i]
    if (t == "14C BP") {
      Dt$scale_used[i] <- "14C BP"
      if (identical(Dt$basis_used[i], "measured") && !is.na(Dt$d13c_in[i])) {
        d <- Dt$d13c_in[i]; Dt$age_used[i] <- a - 2 * RGUI_LAMBDA * log(0.975 / (1 + d / 1000))
        Dt$conversion[i] <- paste0("measured age ", fmt_num(a), " corrected for d13C = ", fmt_num(d), " per mil to conventional ", fmt_num(round(Dt$age_used[i], 1)), " 14C BP (", sprintf("%+.1f", Dt$age_used[i] - a), " yr; error unchanged)")
      } else { Dt$age_used[i] <- a; Dt$conversion[i] <- "none" }
    }
    else if (t == "F14C") { Dt$age_used[i] <- -RGUI_LAMBDA * log(a); Dt$err_used[i] <- RGUI_LAMBDA * e / a; Dt$scale_used[i] <- "14C BP"
      Dt$conversion[i] <- paste0("entered ", fmt_num(a), " F14C, used ", fmt_num(round(Dt$age_used[i], 1)), " 14C BP (-8033 ln F14C; error = 8033 x error / F14C)") }
    else if (t == "pMC") { fr <- a / 100; Dt$age_used[i] <- -RGUI_LAMBDA * log(fr); Dt$err_used[i] <- RGUI_LAMBDA * (e / 100) / fr; Dt$scale_used[i] <- "14C BP"
      Dt$conversion[i] <- paste0("entered ", fmt_num(a), " pMC, used ", fmt_num(round(Dt$age_used[i], 1)), " 14C BP (F14C = pMC/100)") }
    else {
      Dt$age_used[i] <- to_cal_bp(t, a); Dt$scale_used[i] <- "cal BP"
      Dt$conversion[i] <- if (t == "cal BP") "none" else paste0("entered ", fmt_num(a), " ", t, ", used ", fmt_num(Dt$age_used[i]), " cal BP")
    }
  }
  # a calendar-age date at the core surface that is older than dates below it (typically a mistyped core-top year)
  topi <- which(Dt$include == "Yes" & !Dt$is14c & Dt$depth_cm <= 1 & !is.na(Dt$age_used))
  for (i in topi) {
    deeper <- which(Dt$include == "Yes" & Dt$depth_cm > Dt$depth_cm[i] + 1 & !is.na(Dt$age_used))
    if (length(deeper) && any(Dt$age_used[deeper] < Dt$age_used[i] - 3 * pmax(Dt$err_used[deeper], 1) - 3 * max(Dt$err_used[i], 1)))
      add_warning(iss, paste0("Dates row ", Dt$xl_row[i], " (", Dt$lab[i], "): the date at the core surface (", fmt_num(round(Dt$age_used[i])), " cal BP) is older than a date below it (", paste0(Dt$lab[deeper][Dt$age_used[deeper] < Dt$age_used[i] - 3 * pmax(Dt$err_used[deeper], 1) - 3 * max(Dt$err_used[i], 1)], collapse = ", "), "); please check the core-top year and its age type."))
  }
  neg <- which(Dt$depth_cm < 0)
  for (i in neg) iss$errors <- c(iss$errors, paste0("Sheet 'Dates', row ", Dt$xl_row[i], ": depth ", fmt_num(Dt$depth_in[i]), " ", unit, " (", pos, ") gives a negative sample midpoint -> check Depth, Thickness and Depth position."))
  # warnings that need the converted table (one line per kind, listing the dates)
  cu <- Dt$curve_used
  mar <- which(!is.na(cu) & grepl("^Marine", cu) & Dt$dR_used == 0)
  if (length(mar))
    add_warning(iss, paste0("Marine curve with reservoir offset 0; is that intended? Dates: ", paste0(Dt$lab[mar], " (row ", Dt$xl_row[mar], ")", collapse = ", "), "."))
  for (mt in c("shell", "bulk sediment")) {
    w <- which(!is.na(cu) & !grepl("^Marine", cu) & Dt$material %in% mt & Dt$dR_used == 0)
    if (length(w))
      add_warning(iss, paste0("Material is ", mt, " but a terrestrial curve with reservoir offset 0 is used, so a reservoir effect may be ignored. Dates: ", paste0(Dt$lab[w], " (row ", Dt$xl_row[w], ")", collapse = ", "), "."))
  }
  Dt
}

# ---------------------------------------------------------------- Structure and Model_options
read_structure <- function(path, S, iss) {
  df <- read_sheet(path, "Structure")
  if (is.null(df) || nrow(df) == 0) return(data.frame(type = character(), top_cm = numeric(), bottom_cm = numeric(), stringsAsFactors = FALSE))
  hdr <- names(df)
  need <- c("Type", "Depth")
  if (length(setdiff(need, hdr))) {
    iss$errors <- c(iss$errors, "Sheet 'Structure': headers Type and Depth are required -> use the template headers.")
    return(NULL)
  }
  f <- if (is_mm(S)) 0.1 else 1
  rows <- which(!is_blank(df[["Type"]]) | !is_blank(df[["Depth"]]))
  out <- data.frame(type = character(), top_cm = numeric(), bottom_cm = numeric(), stringsAsFactors = FALSE); srow <- integer()
  for (r in rows) {
    ty <- trimws(as.character(df[["Type"]][r])); d <- num(df[["Depth"]][r])
    b <- if ("Depth bottom" %in% hdr) num(df[["Depth bottom"]][r]) else NA
    if (!(ty %in% c("Hiatus", "Boundary", "Slump"))) { add_error(iss, "Structure", hdr, "Type", r + 1, paste0("'", ty, "' is not Hiatus, Boundary or Slump"), "choose from the drop-down"); next }
    if (is.na(d) || d < 0) { add_error(iss, "Structure", hdr, "Depth", r + 1, "not a number >= 0", "enter a depth"); next }
    if (ty == "Slump" && (is.na(b) || b <= d)) { add_error(iss, "Structure", hdr, "Depth bottom", r + 1, "a Slump needs a bottom depth greater than its top", "fill Depth bottom"); next }
    out[nrow(out) + 1, ] <- list(ty, d * f, if (ty == "Slump") b * f else NA_real_)
    srow <- c(srow, r + 1)
  }
  if (nrow(out) > 1) {
    key <- paste(out$type, round(out$top_cm, 6), ifelse(is.na(out$bottom_cm), "", round(out$bottom_cm, 6)))
    for (k in unique(key[duplicated(key)])) { w <- which(key == k)
      add_error(iss, "Structure", hdr, "Depth", srow[w[2]], paste0("the ", out$type[w[1]], " at ", fmt_num(round(out$top_cm[w[1]] / f, 6)), if (out$type[w[1]] == "Slump") paste0(" to ", fmt_num(round(out$bottom_cm[w[1]] / f, 6))), " is listed twice (rows ", paste(srow[w], collapse = " and "), ")"), "keep one of the rows") }
    sl <- out[out$type == "Slump", , drop = FALSE]
    if (nrow(sl) > 1) { sl <- sl[order(sl$top_cm), , drop = FALSE]
      for (k in seq_len(nrow(sl) - 1)) if (sl$top_cm[k + 1] < sl$bottom_cm[k] - 1e-9 && !(sl$top_cm[k + 1] == sl$top_cm[k] && sl$bottom_cm[k + 1] == sl$bottom_cm[k]))
        iss$errors <- c(iss$errors, paste0("Sheet 'Structure': the Slump from ", fmt_num(round(sl$top_cm[k] / f, 6)), " to ", fmt_num(round(sl$bottom_cm[k] / f, 6)), " overlaps the Slump from ", fmt_num(round(sl$top_cm[k + 1] / f, 6)), " to ", fmt_num(round(sl$bottom_cm[k + 1] / f, 6)), " -> merge them into one Slump row."))
    }
    hb <- out[out$type %in% c("Hiatus", "Boundary"), , drop = FALSE]; sl <- out[out$type == "Slump", , drop = FALSE]
    for (k in seq_len(nrow(hb))) for (m in seq_len(nrow(sl))) if (hb$top_cm[k] >= sl$top_cm[m] - 1e-9 && hb$top_cm[k] <= sl$bottom_cm[m] + 1e-9)
      add_warning(iss, paste0("The ", hb$type[k], " at ", fmt_num(round(hb$top_cm[k] / f, 6)), " lies inside the Slump from ", fmt_num(round(sl$top_cm[m] / f, 6)), " to ", fmt_num(round(sl$bottom_cm[m] / f, 6)), "; the slump is taken out of the model, so the ", tolower(hb$type[k]), " position is unclear. Move it to the slump's top or bottom."))
  }
  out
}

# warnings that need both the Structure rows and the dates (called by the age models; Dt = the converted dates table, Str = Structure rows in cm)
structure_date_warnings <- function(Str, Dt, iss, slump_dates = TRUE) {
  if (is.null(Str) || !nrow(Str) || is.null(Dt) || !nrow(Dt)) return(invisible())
  inc <- Dt[Dt$include == "Yes", , drop = FALSE]
  hb <- Str[Str$type %in% c("Hiatus", "Boundary"), , drop = FALSE]
  for (k in seq_len(nrow(hb))) { w <- which(abs(inc$depth_cm - hb$top_cm[k]) < 1e-6)
    if (length(w)) add_warning(iss, paste0("The ", hb$type[k], " at ", fmt_num(round(hb$top_cm[k], 3)), " cm is at exactly the depth of ", paste(inc$lab[w], collapse = ", "), "; a date on the boundary belongs to neither section clearly. Move the ", tolower(hb$type[k]), " a little above or below the date.")) }
  sl <- Str[Str$type == "Slump", , drop = FALSE]
  if (slump_dates && nrow(sl)) for (m in seq_len(nrow(sl))) { w <- which(inc$depth_cm >= sl$top_cm[m] & inc$depth_cm <= sl$bottom_cm[m])
    if (length(w)) add_warning(iss, paste0("These dates lie inside the Slump from ", fmt_num(round(sl$top_cm[m], 3)), " to ", fmt_num(round(sl$bottom_cm[m], 3)), " cm: ", paste(inc$lab[w], collapse = ", "), ". The slump is taken out of the depth scale, so a date inside it does not describe the sediment around it; consider setting Include in model to No.")) }
  invisible()
}

# Model_options rows for one model; returns a named list of values (character) with units
read_model_options <- function(path, model, iss) {
  df <- read_sheet(path, "Model_options")
  res <- list()
  if (is.null(df) || nrow(df) == 0) return(res)
  hdr <- names(df)
  if (length(setdiff(c("Model", "Parameter", "Value"), hdr))) {
    iss$errors <- c(iss$errors, "Sheet 'Model_options': headers Model, Parameter and Value are required -> use the template headers.")
    return(res)
  }
  known <- unique(c("clam", "Bacon", "rplum", "coffee (strat)", "coffee (rings)", sub("^tool ", "", RGUI_RUN_MODELS)))
  for (r in seq_len(nrow(df))) {
    m <- trimws(as.character(df[["Model"]][r]))
    if (is_blank(m)) {
      if (!is_blank(df[["Parameter"]][r]) || !is_blank(df[["Value"]][r]))
        add_error(iss, "Model_options", hdr, "Model", r + 1, "Model is blank but the row has a Parameter or Value", "choose the model or tool from the drop-down, or delete the row")
      next
    }
    if (!(m %in% known)) {
      if (is_blank(df[["Parameter"]][r]) && is_blank(df[["Value"]][r])) next   # a note typed under the table, not an option row
      near <- known[tolower(known) == tolower(m)]
      add_error(iss, "Model_options", hdr, "Model", r + 1, paste0("'", m, "' is not a model or tool name this version knows"), if (length(near)) paste0("did you mean '", near[1], "'? Names must match exactly") else paste0("choose from the drop-down: ", paste(known, collapse = ", ")))
      next
    }
    if (m != model) next
    p <- trimws(as.character(df[["Parameter"]][r]))
    v <- trimws(as.character(df[["Value"]][r]))
    u <- if ("Unit" %in% hdr) trimws(as.character(df[["Unit"]][r])) else NA_character_
    if (is_blank(p) || is_blank(v)) { add_error(iss, "Model_options", hdr, "Value", r + 1, "Parameter and Value must both be filled", "complete or delete the row"); next }
    if (!is.null(res[[p]])) { add_error(iss, "Model_options", hdr, "Parameter", r + 1, paste0(model, " / ", p, " is listed twice (rows ", res[[p]]$row, " and ", r + 1, ")"), "keep one row so it is clear which value is meant"); next }
    res[[p]] <- list(value = v, unit = if (is_blank(u)) NA_character_ else u, row = r + 1)
  }
  res
}

# ---------------------------------------------------------------- report errors
report_issues <- function(iss, log_fun = cat) {
  if (length(iss$warnings)) {
    log_fun("\nWARNINGS (the run can continue):\n")
    for (w in unique(iss$warnings)) log_fun(paste0("  - ", w, "\n"))
  }
  if (length(iss$errors)) {
    iss$errors <- unique(iss$errors)
    log_fun(paste0("\nTHE WORKBOOK HAS ", length(iss$errors), " PROBLEM(S) THAT MUST BE FIXED BEFORE THE MODEL CAN RUN:\n"))
    for (e in iss$errors) log_fun(paste0("  * ", e, "\n"))
    return(FALSE)
  }
  TRUE
}

# ---------------------------------------------------------------- packages
rgui_user_lib <- function() {
  lib <- Sys.getenv("R_LIBS_USER")
  if (!nzchar(lib)) lib <- file.path(Sys.getenv("USERPROFILE", unset = path.expand("~")), "R", "library")
  lib <- gsub("\\\\", "/", lib)
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(lib, .libPaths()))
  lib
}
rgui_ensure_packages <- function(pkgs, log_fun = cat) {
  lib <- rgui_user_lib()
  todo <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(todo)) {
    log_fun(paste0("Installing missing R packages (first run only): ", paste(todo, collapse = ", "), "\n"))
    ty <- if (.Platform$OS.type == "windows" || Sys.info()[["sysname"]] == "Darwin") "binary" else "source"
    options(repos = c(CRAN = "https://cloud.r-project.org"), install.packages.compile.from.source = "never")
    for (p in todo) try(utils::install.packages(p, lib = lib, type = ty, quiet = TRUE), silent = TRUE)
  }
  still <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  still
}

# ---------------------------------------------------------------- load + validate everything common to the models
# Returns NULL when the workbook cannot be read at all; otherwise a list (S, Dt, Str, sheets, depth_factor ...).
# Problems are collected in `iss`; the caller must check iss$errors before running anything.
load_context <- function(path, model_key, iss, allow_no_dates = FALSE) {
  if (!file.exists(path)) { iss$errors <- c(iss$errors, paste0("Workbook not found: ", path)); return(NULL) }
  if (!grepl("\\.xlsx$", path, ignore.case = TRUE)) {
    iss$errors <- c(iss$errors, paste0("The file '", basename(path), "' is not an .xlsx workbook -> save it as Excel Workbook (.xlsx)."))
    return(NULL)
  }
  # read from a copy so a workbook that is still open in Excel does not block the run
  rd <- tempfile(fileext = ".xlsx")
  if (!isTRUE(file.copy(path, rd, overwrite = TRUE))) rd <- path
  sheets <- tryCatch(suppressWarnings(openxlsx::getSheetNames(rd)), error = function(e) NULL)
  if (is.null(sheets)) {
    iss$errors <- c(iss$errors, paste0("The file '", basename(path), "' could not be opened as an Excel workbook -> check that it is a real .xlsx file and not damaged."))
    return(NULL)
  }
  for (sh in c("Settings", "Dates"))
    if (!(sh %in% sheets)) iss$errors <- c(iss$errors, paste0("Sheet '", sh, "' is missing -> start from the template workbook."))
  if (length(iss$errors)) return(NULL)

  for (hw in rgui_hidden(rd)) add_warning(iss, hw)
  S <- read_settings(rd, iss)
  pos <- sget(S, "Depth position"); if (is.na(pos) || !(pos %in% c("top", "mid", "bottom"))) pos <- "mid"
  pb  <- sget(S, "Post-bomb curve"); if (is.na(pb)) pb <- "none"
  Draw <- read_sheet(rd, "Dates")
  if (is.null(Draw)) { iss$errors <- c(iss$errors, "Sheet 'Dates' could not be read."); return(NULL) }
  attr(Draw, "date_cells") <- rgui_date_cells(rd, "Dates")
  Dt <- check_dates(Draw, S, iss, pos, pb, allow_empty = allow_no_dates)
  any14 <- !is.null(Dt) && any(Dt$age_type %in% RGUI_14C_TYPES)
  check_settings(S, iss, model_key, any14)
  Str <- NULL
  if ("Structure" %in% sheets) Str <- read_structure(rd, S, iss)
  if (is.null(Str)) Str <- data.frame(type = character(), top_cm = numeric(), bottom_cm = numeric(), stringsAsFactors = FALSE)
  if (length(iss$errors) || is.null(Dt)) return(list(S = S, Dt = NULL, Str = Str, sheets = sheets, rd = rd))

  if (nrow(Dt)) Dt <- convert_dates(Dt, S, iss)   # a workbook with no dates is allowed only for rplum (allow_no_dates)
  # ascending depth order (Bacon and clam need it): sort and say so
  ord <- if (nrow(Dt)) order(Dt$depth_cm, seq_len(nrow(Dt))) else integer()
  if (!identical(ord, seq_len(nrow(Dt))))
    add_warning(iss, "The dates were not listed from shallowest to deepest, so the tool sorted them by depth before running the model. This is harmless and your workbook is not changed.")
  Dt <- Dt[ord, , drop = FALSE]
  dup <- unique(Dt$depth_cm[duplicated(Dt$depth_cm)])
  if (length(dup)) add_warning(iss, paste0("More than one date at the same depth (cm): ", paste(fmt_num(dup), collapse = ", "), ". The model accepts this, but check that it is intended."))
  list(S = S, Dt = Dt, Str = Str, sheets = sheets, rd = rd,
       depth_unit = sget(S, "Depth unit"), depth_factor = if (is_mm(S)) 0.1 else 1)
}

# ================================================================ FIGURE THEME (graph options)
# One place decides colors, background, font, text size, shape, resolution and legend placement for every figure this tool draws.
# The choices come from the "Figure ..." rows of the Settings sheet. A workbook made before these rows existed simply has no such
# rows: the defaults below are used, and the values actually used are always written to Run info.
# Color presets are mirrored in the GUI (build_contract.py FIG_PRESETS); test/figs_sync_test.R compares the two.
RGUI_FIG_PRESETS <- list(
  "Default"           = list(main = "#2171b5", accent = "#cb181d", good = "darkgreen", bad = "red",
                             pal = c("#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e", "#e6ab02", "#a6761d", "#666666"), ramp = c("yellow", "red"), bad_name = "red"),
  "Color-blind safe" = list(main = "#56B4E9", accent = "#CC79A7", good = "#0072B2", bad = "#E69F00",
                             pal = c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00", "#F0E442", "#999999"), ramp = c("#F7F7B8", "#0072B2"), bad_name = "orange"),
  "RGB (screen)"      = list(main = "#0000FF", accent = "#FF0000", good = "#00B000", bad = "#FF0000",
                             pal = c("#0000FF", "#FF0000", "#00B000", "#FF8000", "#8000FF", "#00B0B0", "#B0B000", "#808080"), ramp = c("#FFFFB0", "#0000FF"), bad_name = "red"),
  "CMYK (print)"      = list(main = "#00AEEF", accent = "#EC008C", good = "#0072BC", bad = "#EC008C",
                             pal = c("#00AEEF", "#EC008C", "#8DC63F", "#F7941D", "#662D91", "#00A99D", "#C8B400", "#58595B"), ramp = c("#FFF6A0", "#EC008C"), bad_name = "magenta"),
  "Grayscale"         = list(main = "#404040", accent = "#8c8c8c", good = "#101010", bad = "#6e6e6e",
                             pal = c("#262626", "#8c8c8c", "#4d4d4d", "#b3b3b3", "#333333", "#9e9e9e", "#666666", "#c8c8c8"), ramp = c("#f0f0f0", "#252525"), bad_name = "mid-gray")
)
RGUI_FIG_BG     <- c(white = "#ffffff", "light gray" = "#e6e6e6", dark = "#1c1c1c", transparent = "transparent")
RGUI_FIG_FONTS  <- c("sans", "serif", "mono")
RGUI_FIG_SIZES  <- c(Small = 0.85, Normal = 1, Large = 1.15, "Extra large" = 1.3)
RGUI_FIG_SHAPES <- list(Standard = c(1, 1), Wide = c(1.3, 0.85), Square = c(0.8, 1.2), Tall = c(0.7, 1.45))
RGUI_FIG_DPIS   <- c("150", "180", "300", "600")
RGUI_FIG_LEGENDS <- c("in the plot", "under the plot", "none")
RGUI_FIG_TICKS  <- c("outside", "inside", "none")
RGUI_FIG_MINOR  <- c("No", "Yes")
RGUI_FIG_GRID   <- c("none", "light")
RGUI_FIG_NATIVE <- c("show", "hide")
RGUI_FIG_ORIENT <- c("depth on y, age on x", "age on y, depth on x")
RGUI_FIG_PANELS <- c("none", "one per date", "one per date with model")
RGUI_FIG_LAYOUT <- c("separate figure", "beside the age-depth plot", "both")
RGUI_FIG_AXKEYS <- c(age_min = "Figure age axis minimum (cal BP)", age_max = "Figure age axis maximum (cal BP)", age_by = "Figure age axis major tick interval (yr)", age_minor = "Figure age axis minor tick interval (yr)",
                     dep_min = "Figure depth axis minimum (cm)", dep_max = "Figure depth axis maximum (cm)", dep_by = "Figure depth axis major tick interval (cm)", dep_minor = "Figure depth axis minor tick interval (cm)")
RGUI_FIG_DEFAULTS <- c("Figure color preset" = "Default", "Figure main color" = NA, "Figure accent color" = NA, "Figure background" = "white",
                       "Figure font" = "sans", "Figure text size" = "Normal", "Figure shape" = "Standard", "Figure width (cm)" = NA, "Figure resolution (dpi)" = "180", "Figure legend" = "in the plot",
                       "Figure age-depth axes" = "depth on y, age on x", "Figure tick marks" = "outside", "Figure minor tick marks" = "No", "Figure grid lines" = "none",
                       "Figure native date distributions" = "show", "Figure date panels" = "none", "Figure date panels layout" = "separate figure",
                       setNames(rep(NA_character_, length(RGUI_FIG_AXKEYS)), RGUI_FIG_AXKEYS))
RGUI_FIG_HEX <- "^#[0-9A-Fa-f]{6}$"

FIG <- new.env()   # the theme in force for the current run (set by fig_set_theme)

# value of a Figure setting, or its default when the row is absent or blank; second element says which
fig_get <- function(S, key) {
  v <- sget(S, key)
  if (is.na(v)) list(value = RGUI_FIG_DEFAULTS[[key]], from = "default (row absent or blank)") else list(value = v, from = "Settings")
}

# checks the Figure rows; returns invisibly. Absent rows are allowed (defaults).
check_fig_settings <- function(S, iss) {
  hdr <- c("Setting", "Value")
  row_of <- function(key) { i <- match(key, names(S)); if (is.na(i)) NULL else i + 1 }
  bad <- function(key, v, allowed) add_error(iss, "Settings", hdr, "Value", row_of(key), paste0("'", v, "' is not one of: ", paste0("'", allowed, "'", collapse = ", ")), "choose from the drop-down")
  lists <- list("Figure color preset" = names(RGUI_FIG_PRESETS), "Figure background" = names(RGUI_FIG_BG), "Figure font" = RGUI_FIG_FONTS,
                "Figure text size" = names(RGUI_FIG_SIZES), "Figure shape" = names(RGUI_FIG_SHAPES), "Figure resolution (dpi)" = RGUI_FIG_DPIS, "Figure legend" = RGUI_FIG_LEGENDS,
                "Figure tick marks" = RGUI_FIG_TICKS, "Figure minor tick marks" = RGUI_FIG_MINOR, "Figure grid lines" = RGUI_FIG_GRID,
                "Figure native date distributions" = RGUI_FIG_NATIVE, "Figure date panels" = RGUI_FIG_PANELS, "Figure date panels layout" = RGUI_FIG_LAYOUT, "Figure age-depth axes" = RGUI_FIG_ORIENT)
  for (k in names(lists)) { v <- sget(S, k); if (!is.na(v) && !(v %in% lists[[k]])) bad(k, v, lists[[k]]) }
  for (k in c("Figure main color", "Figure accent color")) {
    v <- sget(S, k)
    if (!is.na(v) && !grepl(RGUI_FIG_HEX, v)) add_error(iss, "Settings", hdr, "Value", row_of(k), paste0("'", v, "' is not a color written as #RRGGBB"), "for example #2171b5, or leave blank to use the preset's color")
  }
  v <- sget(S, "Figure width (cm)")   # blank = the standard size
  if (!is.na(v)) {
    w <- suppressWarnings(as.numeric(v))
    if (is.na(w) || w <= 0) add_error(iss, "Settings", hdr, "Value", row_of("Figure width (cm)"), paste0("'", v, "' is not a width in cm greater than 0"), "enter a width such as 8.4 or 17.5 (centimeters), or leave blank for the standard size")
    else if (w < 6) add_error(iss, "Settings", hdr, "Value", row_of("Figure width (cm)"), paste0("'", v, "' cm is too narrow for these figures"), "use 6 cm or more, or leave blank for the standard size")
    else if (w > 100) add_error(iss, "Settings", hdr, "Value", row_of("Figure width (cm)"), paste0("'", v, "' cm is wider than 100 cm"), "use 100 cm or less, or leave blank for the standard size")
    else if (w < 14) add_warning(iss, paste0("Settings: 'Figure width (cm)' is ", v, " cm. In a figure this narrow the legend can cover part of the plot", if (identical(sget(S, "Figure legend"), "in the plot") || is.na(sget(S, "Figure legend"))) " (try 'Figure legend' = under the plot)" else "", ", and long labels are shrunk to fit; 'Figure text size' = Small helps with crowded labels."))
    else if (w > 40) add_warning(iss, paste0("Settings: 'Figure width (cm)' is ", v, " cm. Very wide figures make large PNG files, especially at 600 dpi."))
  }
  for (k in RGUI_FIG_AXKEYS) {   # axis limits and tick intervals: numbers, or blank for automatic
    v <- sget(S, k)
    if (is.na(v)) next
    if (is.na(suppressWarnings(as.numeric(v)))) { add_error(iss, "Settings", hdr, "Value", row_of(k), paste0("'", v, "' is not a number"), "enter a number or leave blank for an automatic axis"); next }
    if (grepl("tick interval", k) && as.numeric(v) <= 0) add_error(iss, "Settings", hdr, "Value", row_of(k), paste0("'", v, "' must be greater than 0"), "enter a positive interval or leave blank for automatic ticks")
  }
  if (identical(sget(S, "Figure minor tick marks"), "Yes") && identical(sget(S, "Figure tick marks"), "none")) add_warning(iss, "Settings: 'Figure minor tick marks' is Yes but 'Figure tick marks' is none, so no minor ticks are drawn.")
  for (ax in c("age", "depth")) {   # a minor tick interval needs minor ticks switched on, and should be smaller than the major interval
    kmaj <- grep(paste0("^Figure ", ax, " axis major"), RGUI_FIG_AXKEYS, value = TRUE); kmin2 <- grep(paste0("^Figure ", ax, " axis minor"), RGUI_FIG_AXKEYS, value = TRUE)
    mi <- suppressWarnings(as.numeric(sget(S, kmin2))); ma <- suppressWarnings(as.numeric(sget(S, kmaj)))
    if (!is.na(mi) && mi > 0 && (!identical(sget(S, "Figure minor tick marks"), "Yes") || identical(sget(S, "Figure tick marks"), "none"))) add_warning(iss, paste0("Settings: '", kmin2, "' is set but 'Figure minor tick marks' is not Yes (or 'Figure tick marks' is none), so no minor ticks are drawn."))
    if (!is.na(mi) && !is.na(ma) && mi > 0 && ma > 0 && mi >= ma) add_warning(iss, paste0("Settings: '", kmin2, "' (", mi, ") is not smaller than '", kmaj, "' (", ma, "); the minor ticks add nothing."))
  }
  for (ax in c("age", "depth")) {
    kmin <- grep(paste0("^Figure ", ax, " axis minimum"), RGUI_FIG_AXKEYS, value = TRUE); kmax <- grep(paste0("^Figure ", ax, " axis maximum"), RGUI_FIG_AXKEYS, value = TRUE)
    lo <- suppressWarnings(as.numeric(sget(S, kmin))); hi <- suppressWarnings(as.numeric(sget(S, kmax)))
    if (!is.na(lo) && !is.na(hi) && lo >= hi) add_error(iss, "Settings", hdr, "Value", row_of(kmax), paste0("the ", ax, " axis maximum (", hi, ") must be greater than the minimum (", lo, ")"), "check both values or leave them blank for automatic limits")
  }
  invisible(NULL)
}

fig_mix <- function(c1, c2, w2) {   # mixes two colors; w2 = weight of c2
  a <- grDevices::col2rgb(c1) / 255; b <- grDevices::col2rgb(c2) / 255
  z <- (1 - w2) * a + w2 * b; grDevices::rgb(z[1, ], z[2, ], z[3, ])
}

# builds the theme from Settings; defaults are used for absent rows. Call once per run, before any figure is drawn.
fig_set_theme <- function(S, iss = NULL) {
  g <- function(k) fig_get(S, k)
  valid <- function(v, ok, default) if (v %in% ok) v else default
  preset <- valid(g("Figure color preset")$value, names(RGUI_FIG_PRESETS), "Default")
  P <- RGUI_FIG_PRESETS[[preset]]
  main <- g("Figure main color")$value; if (is.na(main) || !grepl(RGUI_FIG_HEX, main)) main <- P$main
  accent <- g("Figure accent color")$value; if (is.na(accent) || !grepl(RGUI_FIG_HEX, accent)) accent <- P$accent
  bgname <- valid(g("Figure background")$value, names(RGUI_FIG_BG), "white")
  bg <- unname(RGUI_FIG_BG[bgname])
  dark <- identical(bgname, "dark")
  fg <- if (dark) "#f2f2f2" else "#000000"
  bgsolid <- if (identical(bg, "transparent")) "#ffffff" else bg    # what grays are mixed toward
  FIG$preset <- preset; FIG$bgname <- bgname; FIG$bg <- bg; FIG$dark <- dark; FIG$fg <- fg
  good <- P$good; bad <- P$bad
  if (dark) { good <- fig_mix(good, "#ffffff", 0.45); bad <- fig_mix(bad, "#ffffff", 0.25) }   # keep the semantic colors readable on a dark background
  FIG$cols <- list(main = main, accent = accent, good = good, bad = bad, fg = fg,
                   edge = fig_mix(fg, bgsolid, 0.25), mid = fig_mix(fg, bgsolid, 0.5), fill = fig_mix(fg, bgsolid, 0.6), light = fig_mix(fg, bgsolid, 0.8),
                   deep = if (dark) fig_mix(main, "#ffffff", 0.45) else fig_mix(main, "#000000", 0.55), tint = fig_mix(main, bgsolid, 0.92))
  if (dark && preset == "Grayscale") FIG$cols[c("main", "accent", "good", "bad")] <- list("#d9d9d9", "#8c8c8c", "#ffffff", "#a6a6a6")
  FIG$pal <- P$pal
  if (dark && preset == "Grayscale") FIG$pal <- rev(P$pal)
  FIG$bad_name <- P$bad_name; FIG$ramp <- P$ramp
  FIG$font <- valid(g("Figure font")$value, RGUI_FIG_FONTS, "sans")
  FIG$size_name <- valid(g("Figure text size")$value, names(RGUI_FIG_SIZES), "Normal"); FIG$size <- unname(RGUI_FIG_SIZES[FIG$size_name]); FIG$size_user <- FIG$size
  FIG$shape_name <- valid(g("Figure shape")$value, names(RGUI_FIG_SHAPES), "Standard"); FIG$shape <- RGUI_FIG_SHAPES[[FIG$shape_name]]
  wcm <- suppressWarnings(as.numeric(g("Figure width (cm)")$value)); FIG$width_cm <- if (length(wcm) == 1 && is.finite(wcm) && wcm >= 6 && wcm <= 100) wcm else NA_real_
  FIG$dpi <- as.numeric(valid(g("Figure resolution (dpi)")$value, RGUI_FIG_DPIS, "180"))
  FIG$legend <- valid(g("Figure legend")$value, RGUI_FIG_LEGENDS, "in the plot")
  FIG$orient <- valid(g("Figure age-depth axes")$value, RGUI_FIG_ORIENT, "depth on y, age on x"); FIG$swap <- identical(FIG$orient, "age on y, depth on x")
  FIG$ticks <- valid(g("Figure tick marks")$value, RGUI_FIG_TICKS, "outside"); FIG$minor <- valid(g("Figure minor tick marks")$value, RGUI_FIG_MINOR, "No"); FIG$grid <- valid(g("Figure grid lines")$value, RGUI_FIG_GRID, "none")
  FIG$native_dist <- valid(g("Figure native date distributions")$value, RGUI_FIG_NATIVE, "show"); FIG$panels <- valid(g("Figure date panels")$value, RGUI_FIG_PANELS, "none"); FIG$panel_layout <- valid(g("Figure date panels layout")$value, RGUI_FIG_LAYOUT, "separate figure")
  FIG$ax <- lapply(as.list(RGUI_FIG_AXKEYS), function(k) { v <- suppressWarnings(as.numeric(g(k)$value)); if (length(v) != 1 || is.na(v)) NA_real_ else v })
  FIG$notes <- character()
  FIG$main_src <- g("Figure main color")$from; FIG$accent_src <- g("Figure accent color")$from
  # the packages' own figures (Bacon/rplum agedepth: histograms, priors, mean line) follow the theme only when the user changed something;
  # with the Default preset and no own colors they are left exactly as the package draws them
  FIG$native <- (preset != "Default") || grepl("^Settings", FIG$main_src) || grepl("^Settings", FIG$accent_src)
  FIG$nat <- list(main = main, accent = accent)
  FIG$set <- TRUE
  invisible(FIG)
}
fig_ready <- function() { if (!isTRUE(FIG$set)) fig_set_theme(list()); invisible(TRUE) }

# ---- axes of the age-depth figures (Bacon, clam, rplum, coffee strat). Blank Settings rows = automatic, exactly as before.
fig_axis_set <- function(axis) { fig_ready(); !is.na(FIG$ax[[paste0(axis, "_min")]]) || !is.na(FIG$ax[[paste0(axis, "_max")]]) }
# axis = "age" or "dep"; auto = c(low, high) from the data. Returns the limits to draw (Settings override the automatic ones).
fig_axis_lim <- function(auto, axis, what) {
  fig_ready(); lo <- FIG$ax[[paste0(axis, "_min")]]; hi <- FIG$ax[[paste0(axis, "_max")]]
  out <- auto; nm <- paste(what, "axis")
  if (!is.na(lo)) out[1] <- lo
  if (!is.na(hi)) out[2] <- hi
  if (out[1] >= out[2]) {
    FIG$notes <- c(FIG$notes, paste0("The ", nm, " range set in Settings (", signif(out[1], 6), " to ", signif(out[2], 6), ") is not valid for these data (", signif(auto[1], 6), " to ", signif(auto[2], 6), "); the automatic range was used."))
    return(auto)
  }
  if (out[1] > auto[1] || out[2] < auto[2]) FIG$notes <- c(FIG$notes, paste0("The ", nm, " range set in Settings (", signif(out[1], 6), " to ", signif(out[2], 6), ") does not cover all of the data (", signif(auto[1], 6), " to ", signif(auto[2], 6), "); anything outside it is cut off."))
  out
}
fig_xlim <- function(auto, limits = TRUE) if (limits) fig_axis_lim(auto, "age", "age") else auto   # x limits of a date-tool figure (limits = FALSE: not a cal BP axis)
fig_xs <- function(limits = TRUE) if (limits) fig_axs("age") else "r"
fig_axs <- function(axis) if (fig_axis_set(axis)) "i" else "r"   # with limits typed in, the axis starts and ends exactly there
fig_ticks_at <- function(lim, by, side, auto_at = NULL) {   # automatic = exactly the ticks R would have drawn itself (axTicks)
  if (!is.na(by)) {
    st <- ceiling(min(lim) / by - 1e-9) * by
    a <- if (st <= max(lim) + 1e-9) seq(st, max(lim), by = by) else numeric(0)   # an interval wider than a small panel's range gives no tick at all
    if (length(a) > 400) a <- axTicks(side)
    if (length(a) < 2) {   # fewer than two labeled ticks: this figure or panel is narrower than the interval typed in Settings, so it keeps R's automatic ticks
      FIG$notes <- c(FIG$notes, paste0("The tick interval typed in Settings (", by, ") is larger than the range of some figures or panels, which therefore use automatic ticks."))
      a <- if (!is.null(auto_at)) auto_at else axTicks(side)
    }
    round(a, 10)
  }
  else if (!is.null(auto_at)) auto_at else axTicks(side)
}
# plot(NA, ..., axes = FALSE, xaxs = fig_axs("age"), yaxs = ...) must come first. xlim increasing; ylim as plotted (depth: decreasing).
# y_at: the automatic y tick positions of a figure whose y axis is not a depth in cm (coffee strat); the depth rows then do not apply to it.
# Date-tool figures (calibrated distributions, pooled dates, ...) use the same helper:
#   y = "none": no y axis is drawn and no horizontal grid lines (probability panels have no useful y scale);
#   y = "axis": a y axis with automatic ticks (date number); use_age = FALSE: the age interval row is not applied because this figure's x scale is
#   not cal BP (14C yr BP, years of difference). fig_xlim()/fig_xs() below are the matching limit helpers.
# swap = TRUE: the age-depth figures with age on the vertical axis and depth (or position) on the horizontal axis (Settings: Figure age-depth axes)
fig_axes <- function(xlim, ylim, y_at = NULL, depth_y = TRUE, y = "axis", use_age = TRUE, swap = FALSE, edge_labels = TRUE) {
  fig_ready()
  A <- function(on, k) if (on) FIG$ax[[k]] else NA_real_
  xby <- if (swap) A(depth_y, "dep_by") else A(use_age, "age_by"); xmi <- if (swap) A(depth_y, "dep_minor") else A(use_age, "age_minor")
  yby <- if (swap) A(use_age, "age_by") else A(depth_y, "dep_by"); ymi <- if (swap) A(use_age, "age_minor") else A(depth_y, "dep_minor")
  xt <- fig_ticks_at(xlim, xby, 1, if (swap) y_at else NULL)
  yt <- if (identical(y, "none")) numeric(0) else fig_ticks_at(range(ylim), yby, 2, if (swap) NULL else y_at)
  ux <- range(par("usr")[1:2]); uy <- range(par("usr")[3:4])   # the plotted region, including R's padding when no limit was typed (as R's own axis() does)
  xt <- xt[xt >= ux[1] - 1e-9 & xt <= ux[2] + 1e-9]; yt <- yt[yt >= uy[1] - 1e-9 & yt <= uy[2] + 1e-9]
  if (identical(FIG$grid, "light")) { abline(v = xt, h = yt, col = fcol("light", 0.8), lwd = 0.7) }
  tcl <- switch(FIG$ticks, outside = -0.5, inside = 0.5, none = 0)
  if (!edge_labels && length(xt) > 2) {   # small panels: a tick label that would hang out over the edge of the panel (more than 10% of its width) is left out; its tick stays
    lb <- format(xt, trim = TRUE, scientific = FALSE); hw <- graphics::strwidth(lb) / 2
    keep <- xt - hw >= ux[1] - 0.2 * hw & xt + hw <= ux[2] + 0.2 * hw
    if (sum(keep) < 2) keep[] <- TRUE
    axis(1, at = xt, labels = ifelse(keep, lb, ""), tcl = tcl)
  } else axis(1, at = xt, tcl = tcl)
  if (!identical(y, "none")) axis(2, at = yt, las = 1, tcl = tcl)
  if (identical(FIG$minor, "Yes") && FIG$ticks != "none") {
    minor <- function(at, lim, side, by = NA_real_) {
      if (!is.na(by)) {   # minor interval typed in Settings: multiples of it inside the axis, except where a labeled tick already is
        if ((max(lim) - min(lim)) / by > 400) { FIG$notes <- c(FIG$notes, "The minor tick interval set in Settings is too small for this axis (more than 400 ticks), so minor ticks were left out."); return(invisible(NULL)) }
        st0 <- ceiling(min(lim) / by - 1e-9) * by
        m <- if (st0 <= max(lim) + 1e-9) round(seq(st0, max(lim), by = by), 10) else numeric(0)
        m <- m[m >= min(lim) - 1e-9 & m <= max(lim) + 1e-9 & !vapply(m, function(v) any(abs(v - at) < 1e-9 * max(1, abs(v))), logical(1))]
        if (length(m)) axis(side, at = m, labels = FALSE, tcl = tcl * 0.5)
        return(invisible(NULL))
      }
      if (length(at) < 2) return(invisible(NULL))
      d <- diff(at); st <- stats::median(d)
      if (max(d) - min(d) > 1e-6 * st) return(invisible(NULL))   # irregular ticks (coffee strat positions): no minor ticks
      m <- seq(at[1] - st, at[length(at)] + st, by = st / 2); k <- (m - at[1]) / st
      m <- m[abs(k - floor(k) - 0.5) < 1e-6 & m > min(lim) & m < max(lim)]
      if (length(m)) axis(side, at = m, labels = FALSE, tcl = tcl * 0.5)
    }
    minor(xt, ux, 1, xmi); if (!identical(y, "none")) minor(yt, uy, 2, ymi)
  }
  box(bty = "l")
  invisible(NULL)
}

# color for a slot (main, accent, good, bad, fg, edge, mid, fill, light, deep), optionally with transparency
fcol <- function(slot, alpha = NULL) {
  fig_ready(); col <- FIG$cols[[slot]]
  if (is.null(col)) stop("unknown figure color slot: ", slot)
  if (is.null(alpha)) col else { z <- grDevices::col2rgb(col) / 255; grDevices::rgb(z[1, ], z[2, ], z[3, ], alpha) }
}
fpal <- function(i, alpha = NULL) {   # i-th color of the categorical palette (recycled)
  fig_ready(); col <- FIG$pal[(i - 1) %% length(FIG$pal) + 1]
  if (is.null(alpha)) col else { z <- grDevices::col2rgb(col) / 255; grDevices::rgb(z[1, ], z[2, ], z[3, ], alpha) }
}
fig_ramp <- function(n) { fig_ready(); grDevices::colorRampPalette(FIG$ramp)(n) }   # low-to-high sequential colors
fig_bad_name <- function() { fig_ready(); FIG$bad_name }

# text size: layout() resets R's own scaling (0.66 for three or more panels), so this multiplies whatever is in force. Call it after layout().
fig_cex <- function() { fig_ready(); par(cex = par("cex") * FIG$size); invisible(NULL) }

# (inplace_legend = TRUE: the figure has a legend drawn inside the plot, which "under the plot" moves into an extra strip)
# size in inches of a figure whose standard size is width_in x height_in: the shape factors apply, and when "Figure width (cm)" is set the whole
# figure is scaled to that width (the height follows, so the shape stays); 'extra_in' (the legend strip under the plot) is added in absolute inches
fig_size <- function(width_in, height_in, extra_in = 0) {
  fig_ready()
  w <- width_in * FIG$shape[1]; h <- height_in * FIG$shape[2]
  if (!is.na(FIG$width_cm)) { sc <- (FIG$width_cm / 2.54) / w; w <- FIG$width_cm / 2.54; h <- h * sc }
  # text follows the figure width, but more slowly than the figure itself (square root of the width ratio, kept between x0.5 and x1.3),
  # so that a 12 cm figure carries about 8 pt text rather than 12 pt text that would crowd the plot or 4 pt text that cannot be read
  tscale <- if (is.na(FIG$width_cm)) 1 else min(1.3, max(0.5, sqrt(w / (width_in * FIG$shape[1]))))
  c(w = w, h = h + extra_in, tscale = tscale)
}
# opens a device of w x h inches for one file and applies the theme; returns TRUE when opened
fig_open <- function(fp, ext, w, h) {
  fig_ready()
  fam <- c(sans = "Helvetica", serif = "Times", mono = "Courier")[[FIG$font]]
  if (ext == "png") {
    args <- list(filename = fp, width = round(w * FIG$dpi), height = round(h * FIG$dpi), res = FIG$dpi, bg = FIG$bg, family = FIG$font)
    if (identical(FIG$bg, "transparent") && isTRUE(capabilities("cairo"))) args$type <- "cairo"
    do.call(grDevices::png, args)
  } else grDevices::pdf(fp, width = w, height = h, bg = FIG$bg, family = fam)
  par(fg = FIG$fg, col = FIG$fg, col.axis = FIG$fg, col.lab = FIG$fg, col.main = FIG$fg, col.sub = FIG$fg, cex = FIG$size)
  invisible(TRUE)
}

# draws one figure to PNG and PDF; returns the files written. 'stem' is the file name without extension; problems become warnings.
fig_save <- function(folder, stem, draw, width_in, height_in, iss, inplace_legend = FALSE) {
  fig_ready()
  figs <- character(); err <- NULL; FIG$cut_msg <- NULL
  extra <- if (inplace_legend && identical(FIG$legend, "under the plot")) 0.55 else 0   # room for a legend moved under the plot
  for (ext in c("png", "pdf")) {
    fp <- file.path(folder, paste0(stem, ".", ext))
    r <- tryCatch({
      sz <- fig_size(width_in, height_in, extra)
      FIG$size <- FIG$size_user * sz[["tscale"]]
      fig_open(fp, ext, sz[["w"]], sz[["h"]])
      FIG$extra_in <- extra
      if (extra > 0) par(omi = c(extra, 0, 0, 0))
      draw(); grDevices::dev.off(); TRUE
    }, error = function(e) { try(grDevices::dev.off(), silent = TRUE); err <<- conditionMessage(e); FALSE })
    FIG$size <- FIG$size_user   # back to the size the user chose
    if (isTRUE(r)) figs <- c(figs, fp)
  }
  if (!is.null(err)) add_warning(iss, paste0("The summary figure could not be drawn: ", err))
  if (!is.null(FIG$cut_msg)) { add_warning(iss, FIG$cut_msg); FIG$cut_msg <- NULL }   # set by draw_summary when typed axis limits cut off dates
  figs
}

# legend wrapper: honors "in the plot" (as designed), "under the plot" (in a strip under the figure) and "none".
# 'strip = TRUE' marks legends that are already in a strip under the panels; they stay put for "in the plot" and "under the plot".
flegend <- function(..., strip = FALSE) {
  fig_ready()
  if (identical(FIG$legend, "none")) return(invisible(NULL))
  a <- list(...)
  if (is.null(a$text.col)) a$text.col <- FIG$fg
  if (identical(FIG$legend, "under the plot") && !strip && isTRUE(FIG$extra_in > 0)) {
    if (length(a) && (is.null(names(a)) || !nzchar(names(a)[1]))) a <- a[-1]   # drop the original position word ("bottomleft", ...)
    a$x <- grconvertX(0.5, "ndc", "user"); a$y <- grconvertY(0.08, "inches", "user"); a$xjust <- 0.5; a$yjust <- 0; a$horiz <- TRUE; a$xpd <- NA
    a$bty <- "n"
  }
  if (isTRUE(a$horiz) && !is.null(a$legend)) {   # a one-line legend that would run off the figure is made smaller until it fits
    cx <- if (is.null(a$cex)) 1 else a$cex; lab <- as.character(a$legend); lab <- lab[!is.na(lab)]
    avail <- if (!is.null(a$x) && !is.character(a$x)) par("din")[1] * 0.95 else par("pin")[1] * 0.98
    wid <- function(cx) sum(graphics::strwidth(lab, units = "inches", cex = cx)) + length(lab) * 3 * graphics::strwidth("MMMM", units = "inches", cex = cx)
    avail <- avail * 0.85
    if (wid(cx) > avail) { a$cex <- cx * avail / wid(cx); a$text.width <- NULL }
  }
  do.call(graphics::legend, a)
}

# largest text size (cex, at most 'cex') at which the longest line of 'text' fits in 'avail_in' inches
fig_fit <- function(text, cex, avail_in, font = 1) {
  text <- as.character(text); text <- text[!is.na(text)]
  if (!length(text)) return(cex)
  avail_in <- avail_in * 0.85   # safety margin: on screen devices drawn text can be a few per cent wider than measured
  w <- max(graphics::strwidth(text, units = "inches", cex = cex, font = font))
  if (!is.finite(w) || w <= avail_in) cex else cex * avail_in / w
}
# mtext that follows the figure text size and shrinks a line of text which would run past the edge of the figure.
# (mtext's cex is absolute: R does not multiply it by par("cex"), so the size scale is applied here; text(), legend(), axis() and title() are relative.)
fmtext <- function(text, side = 3, line = 0, outer = FALSE, at = NA, adj = NA, cex = 1, font = 1, ...) {
  fig_ready()
  cex <- cex * FIG$size
  pc <- par("cex")
  if (is.na(at)) {
    avail <- if (outer) par("din")[1] * 0.96
             else if (side %in% c(1, 3)) (if (isTRUE(adj == 0)) par("pin")[1] + par("mai")[4] else par("pin")[1] * 1.1)
             else par("pin")[2]
    cex <- fig_fit(text, cex / pc, avail, font) * pc
  }
  args <- list(text = text, side = side, line = line, outer = outer, cex = cex, font = font, ...)
  if (!is.na(at)) args$at <- at
  if (!is.na(adj)) args$adj <- adj
  do.call(graphics::mtext, args)
}

# rows for the Run info sheet: what the figures used
fig_run_info_rows <- function() {
  fig_ready()
  ri <- function(item, val, note = "") data.frame(Section = "Figures", Item = item, Value = as.character(val), Note = note, stringsAsFactors = FALSE)
  axtxt <- function(ax) { f <- function(x, d = "automatic") if (is.na(x)) d else format(x, digits = 10, trim = TRUE); paste0("minimum ", f(FIG$ax[[paste0(ax, "_min")]]), "; maximum ", f(FIG$ax[[paste0(ax, "_max")]]), "; major tick interval ", f(FIG$ax[[paste0(ax, "_by")]]), "; minor tick interval ", f(FIG$ax[[paste0(ax, "_minor")]])) }
  rbind(ri("Color preset", FIG$preset, "Settings: Figure color preset"),
        ri("Main color", FIG$cols$main, if (grepl("^Settings", FIG$main_src)) "set in Settings" else "from the preset"),
        ri("Accent color", FIG$cols$accent, if (grepl("^Settings", FIG$accent_src)) "set in Settings" else "from the preset"),
        ri("Background", FIG$bgname), ri("Font", FIG$font, "PDF: Helvetica, Times or Courier; PNG: the system's sans, serif or mono font"),
        ri("Text size", paste0(FIG$size_name, " (x", FIG$size, ")")),
        ri("Shape", FIG$shape_name, paste0("width x", FIG$shape[1], ", height x", FIG$shape[2], " of each figure's standard size")),
        ri("Width (cm)", if (is.na(FIG$width_cm)) "standard size" else format(FIG$width_cm, digits = 10, trim = TRUE), "Settings: Figure width (cm). Every figure this tool draws is scaled to this width (height follows, so the shape stays; a legend strip under the plot is added below). Text is scaled with the square root of the width ratio, so a figure half as wide has text about 70% as large (a 12 cm figure carries about 8 pt text); Text size still applies on top of that. Blank = each figure's standard size. Not applied to the packages' own figures (Bacon/rplum native figure, clam and coffee native figures)"),
        ri("Resolution (dpi)", FIG$dpi, "PNG only; the PDF is vector"), ri("Legend", FIG$legend),
        ri("Age-depth axes", FIG$orient, "Bacon, clam, rplum and coffee strat summary figures made by this tool (not the packages' own figures, and not the beside-the-plot figure, which needs depth vertical)"), ri("Tick marks", FIG$ticks, "age-depth figures (Bacon, clam, rplum, coffee strat) and the calendar-age date-tool figures"), ri("Minor tick marks", FIG$minor, "same figures"), ri("Grid lines", FIG$grid, "same figures"),
        ri("Age axis (cal BP)", axtxt("age"), "age-depth figures and the cal BP date-tool figures (Calibrate, Combine as one, Overlap, Older or younger, Push normal); each panel gets the same limits; blank Settings rows = automatic, from the data. Not applied to Pool and Sim date (14C BP) or Time span (years): those keep automatic limits and ticks, but follow the tick-mark, minor-tick and grid rows"),
        ri("Depth axis (cm)", axtxt("dep"), "Bacon, clam and rplum age-depth figures; the coffee strat position axis keeps automatic limits and ticks (its positions are not necessarily cm)"),
        ri("Axis notes", if (length(FIG$notes)) { nn <- unique(FIG$notes); if (length(nn) > 3) paste0(paste(nn[1:3], collapse = " "), " (and ", length(nn) - 3, " more notes like these, one per figure or panel)") else paste(nn, collapse = " ") } else "none", "set when an axis range typed in Settings cuts off data or cannot be used"),
        ri("Native date distributions", FIG$native_dist, "Bacon and rplum's own age-depth figure only: hide = the calibrated-date distributions are not drawn there (the model envelope, best-age line and axes stay); clam draws none of its own"),
        ri("Date panels", FIG$panels, "Bacon, clam and rplum: an extra figure (files ending _date_panels) with one panel per date and its own age axis; 'with model' adds the model's age at each date's depth"),
        ri("Date panels layout", FIG$panel_layout, "only used when Date panels is not none: a separate figure, or the panels in a column beside the age-depth figure (leader lines to each date), or both"),
        ri("Native package figures", if (isTRUE(FIG$native)) "recolored to the theme" else "package defaults",
           "Bacon/rplum's own figure (histograms, priors, mean line) follows the preset or own colors unless the preset is Default; clam and coffee native figures are not recolored; native PDFs keep a white background"))
}
# color arguments for rbacon's agedepth() (reached through Bacon()/Plum() "..."), built from the theme's main/accent colors.
# `allowed` = names the receiving function accepts (others are dropped); returns list() when the theme is the untouched default.
fig_native_args <- function(allowed = NULL, plum = FALSE) {
  fig_ready()
  hide <- if (identical(FIG$native_dist, "hide")) list(C14.col = NA, C14.border = NA, cal.col = NA, cal.border = NA) else list()   # polygon(col = NA, border = NA) draws nothing
  if (!isTRUE(FIG$native)) return(if (is.null(allowed)) hide else hide[names(hide) %in% allowed])
  m <- FIG$nat$main; a <- FIG$nat$accent
  al <- function(col, alpha) { z <- grDevices::col2rgb(col) / 255; grDevices::rgb(z[1], z[2], z[3], alpha) }
  args <- list(C14.col = al(m, .35), C14.border = al(m, .5), cal.col = al(a, .35), cal.border = al(a, .5), mn.col = a,
               MCMC.col = fig_mix(m, "#000000", 0.4), post.col = al(m, .25), post.border = al(m, .6),
               prior.col = a, prior.fontcol = fig_mix(a, "#000000", 0.35), to.col = fig_mix(m, "#000000", 0.55))
  if (plum) {
    args$pbmeasured.col <- m; args$supp.col <- al(a, .5)
    args$pbmodelled.col <- local({ mm <- grDevices::col2rgb(m) / 255; function(x) grDevices::rgb(mm[1], mm[2], mm[3], .5 * x) })
  }
  args[names(hide)] <- hide
  if (!is.null(allowed)) args <- args[names(args) %in% allowed]
  args
}

# ---------------------------------------------------------------- how to cite (Run_info block)
# Only the model that ran is listed. Texts checked against the packages' own citation pages / the publisher (2026-10-19).
RGUI_CITES <- list(
  bacon = list(model = "Bacon age-depth model (R package rbacon)",
               ref = "Blaauw M, Christen JA (2011) Flexible paleoclimate age-depth models using an autoregressive gamma process. Bayesian Analysis 6(3): 457-474. https://doi.org/10.1214/11-BA618",
               pkg = "rbacon"),
  clam  = list(model = "clam classical age-depth modelling (R package clam)",
               ref = "Blaauw M (2010) Methods and code for 'classical' age-modelling of radiocarbon sequences. Quaternary Geochronology 5(5): 512-518. https://doi.org/10.1016/j.quageo.2010.01.002",
               pkg = "clam"),
  rplum = list(model = "rplum Pb-210 age-depth model (R package rplum)",
               ref = "Aquino-Lopez MA, Blaauw M, Christen JA, Sanderson NK (2018) Bayesian analysis of 210Pb dating. Journal of Agricultural, Biological and Environmental Statistics 23(3): 317-333. https://doi.org/10.1007/s13253-018-0328-7",
               pkg = "rplum"),
  coffee = list(model = "coffee chronological ordering and wiggle-matching (R package coffee)",
               ref = "Blaauw M, Aquino-Lopez MA, Christen JA (2024) Modelling chronologically ordered radiocarbon dates in R. Radiocarbon. https://doi.org/10.1017/RDC.2024.56",
               pkg = "coffee")
)
cite_info_list <- function(key) {
  cc <- RGUI_CITES[[key]]; if (is.null(cc)) return(list())
  one <- function(item, val, note = "") data.frame(Section = "How to cite", Item = item, Value = val, Note = note, stringsAsFactors = FALSE)
  d <- rbind(one("GUIsmores", paste0("GUIsmores version ", RGUI_VERSION, " (GUI Simplification for Models Of Radioisotope-dated Environmental Samples; free, open-source software under GPL-3.0-or-later)"),
                 "It runs the R package named below; please cite that package and the paper that describes the model."),
             one("Model that ran", cc$model, ""),
             one("Paper to cite", cc$ref, "the paper that describes the model"),
             one("R package", paste0(cc$pkg, " ", tryCatch(as.character(utils::packageVersion(cc$pkg)), error = function(e) "version not available")),
                 paste0("in R, type citation(\"", cc$pkg, "\") for the package's own citation text")))
  unname(split(d, seq_len(nrow(d))))
}

fig_run_info_list <- function() { d <- fig_run_info_rows(); unname(split(d, seq_len(nrow(d)))) }

# ---- results workbooks: openxlsx lists drawing / vmlDrawing parts in the sheet relationships and [Content_Types].xml that it never writes.
# Excel repairs this silently, but other readers (and a strict check) see a dangling reference. This removes the references to parts that are not in the file.
# Needs the 'zip' package (installed with openxlsx 4.2.5 and later); on any problem the workbook is left exactly as openxlsx wrote it.
rgui_clean_xlsx <- function(path) {
  tryCatch({
    if (!requireNamespace("zip", quietly = TRUE)) return(invisible(FALSE))
    td <- tempfile("xl_clean_"); dir.create(td); on.exit(unlink(td, recursive = TRUE), add = TRUE)
    utils::unzip(path, exdir = td)
    rd <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    wr <- function(f, txt) { con <- file(f, open = "wb"); writeBin(charToRaw(enc2utf8(txt)), con); close(con) }
    changed <- FALSE
    for (rf in list.files(td, pattern = "\\.rels$", recursive = TRUE, all.files = TRUE, full.names = TRUE)) {
      txt <- rd(rf); base <- dirname(dirname(rf))   # a .rels file sits in <folder>/_rels/ and its targets are relative to <folder>
      rels <- regmatches(txt, gregexpr("<Relationship [^>]*/>", txt))[[1]]; gone <- character()
      for (r in rels) {
        if (grepl("TargetMode=\"External\"", r, fixed = TRUE)) next
        tg <- sub('.*Target="([^"]*)".*', "\\1", r); id <- sub('.*Id="([^"]*)".*', "\\1", r)
        full <- if (startsWith(tg, "/")) file.path(td, sub("^/", "", tg)) else normalizePath(file.path(base, tg), winslash = "/", mustWork = FALSE)
        if (!file.exists(full)) { txt <- sub(r, "", txt, fixed = TRUE); gone <- c(gone, id) }
      }
      if (length(gone)) {
        wr(rf, txt); changed <- TRUE
        sheet <- file.path(base, sub("\\.rels$", "", basename(rf)))   # xl/worksheets/_rels/sheet1.xml.rels -> xl/worksheets/sheet1.xml
        if (file.exists(sheet)) { sx <- rd(sheet); for (id in gone) sx <- gsub(paste0("<(drawing|legacyDrawing|legacyDrawingHF|picture)\\s+[^>]*r:id=\"", id, "\"[^>]*/>"), "", sx); wr(sheet, sx) }
      }
    }
    ct <- file.path(td, "[Content_Types].xml")
    if (file.exists(ct)) {
      txt <- rd(ct); ov <- regmatches(txt, gregexpr("<Override [^>]*/>", txt))[[1]]
      for (o in ov) { pn <- sub('.*PartName="([^"]*)".*', "\\1", o); if (!file.exists(file.path(td, sub("^/", "", pn)))) { txt <- sub(o, "", txt, fixed = TRUE); changed <- TRUE } }
      if (changed) wr(ct, txt)
    }
    if (!changed) return(invisible(FALSE))
    fl <- list.files(td, recursive = TRUE, all.files = TRUE, include.dirs = FALSE)
    fl <- c(intersect("[Content_Types].xml", fl), setdiff(fl, "[Content_Types].xml"))
    out <- tempfile(fileext = ".xlsx"); zip::zipr(out, files = fl, root = td, mode = "mirror")
    chk <- utils::unzip(out, list = TRUE)   # the new file must list every part and open
    if (!setequal(chk$Name, fl)) return(invisible(FALSE))
    file.copy(out, path, overwrite = TRUE); unlink(out)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# versions this tool was tested with (shown at the start of every run; the run itself is not stopped by a difference)
rgui_tested_versions <- c(rintcal = "1.4.2", rice = "2.3.0", clam = "2.6.3", rbacon = "4.0.1", rplum = "1.0.0", coffee = "0.4.3")
rgui_version_banner <- function() {
  ver <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
  mine <- vapply(names(rgui_tested_versions), ver, character(1))
  have <- !is.na(mine)
  cat("  Packages:", paste0(names(mine)[have], " ", mine[have], collapse = ", "), if (any(!have)) paste0("  (not installed yet: ", paste(names(mine)[!have], collapse = ", "), ")") else "", "\n")
  diff <- have & mine != rgui_tested_versions[names(mine)]
  r_minor <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
  if (any(diff) || r_minor != "4.6") {
    cat("  Note: GUIsmores was tested with R 4.6 and rbacon 4.0.1, clam 2.6.3, rplum 1.0.0, coffee 0.4.3, rice 2.3.0, rintcal 1.4.2.\n")
    if (any(diff)) cat("        Different here: ", paste0(names(mine)[diff], " ", mine[diff], " (tested ", rgui_tested_versions[names(mine)[diff]], ")", collapse = ", "), ".\n", sep = "")
    cat("        That is usually fine. If a run fails or looks odd, see QUICKSTART.txt, 'Keeping R and the packages steady'.\n")
  }
  invisible(NULL)
}
