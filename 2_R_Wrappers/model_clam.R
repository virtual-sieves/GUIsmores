# GUIsmores - clam wrapper, v0 (first draft)
# Reads the input workbook (see rgui_common.R), runs clam::clam non-interactively and writes the same kind of
# results folder as the Bacon wrapper. Needs model_bacon.R to be sourced first (shared table and figure code).
# Nothing is guessed: every value passed to clam is written to the Run_info sheet.
#
# What clam cannot do (checked in the source of clam 2.6.3), so this wrapper refuses instead of guessing:
#   - more than one calibration curve in a run
#   - reservoir offset uncertainty (clam only subtracts an offset)
#   - Boundary rows (Bacon only); Hiatus together with loess
#   - post-bomb curves other than NH1, NH2, NH3, SH1-2, SH3 (this version)

CLAM_TYPES <- c("interpolation" = 1, "polynomial" = 2, "cubic spline" = 3, "smooth spline" = 4, "loess" = 5)
CLAM_RUNNAMES <- c("_interpolated", "_polyn_regr", "_cubic_spline", "_smooth_spline", "_loess")

# ---------------------------------------------------------------- options -> clam arguments
# Model_options rows for clam: type (required), smooth (meaning depends on type), its, seed
parse_clam_options <- function(opts, n_inc, iss) {
  hdr <- c("Model", "Parameter", "Value", "Unit", "Notes")
  args <- list(); used <- list()
  add_used <- function(p, entered, passed, source)
    used[[length(used) + 1]] <<- data.frame(parameter = p, entered_value = entered, value_passed = passed, source = source, stringsAsFactors = FALSE)
  known <- c("type", "smooth", "its", "seed")
  for (p in setdiff(names(opts), known))
    add_error(iss, "Model_options", hdr, "Parameter", opts[[p]]$row, paste0("'", p, "' is not a clam option supported in this version"),
              paste0("use one of: ", paste(known, collapse = ", "), " (output depths go in Settings, hiatuses and slumps in the Structure sheet)"))
  bad <- function(p, msg, fix, col = "Value") add_error(iss, "Model_options", hdr, col, opts[[p]]$row, paste0(p, ": ", msg), fix)
  no_unit <- function(p) { u <- opts[[p]]$unit; if (!is.na(u) && !(p == "its" && u %in% c("iterations", "iteration"))) { bad(p, paste0("unit '", u, "' is not allowed"), "leave the Unit cell blank", "Unit"); FALSE } else TRUE }

  # type: required
  if (is.null(opts$type)) {
    iss$errors <- c(iss$errors, paste0("Sheet 'Model_options': clam needs a row with Model = clam and Parameter = type (the age-depth model type); there is no default. ",
                                       "-> enter Value = one of: ", paste(paste0(CLAM_TYPES, " (", names(CLAM_TYPES), ")"), collapse = ", "), "."))
    return(list(args = args, used = NULL, type = NA))
  }
  tv <- tolower(opts$type$value)
  type <- if (tv %in% names(CLAM_TYPES)) unname(CLAM_TYPES[tv]) else if (tv %in% as.character(1:5)) as.integer(tv) else NA
  if (is.na(type)) { bad("type", paste0("'", opts$type$value, "' is not a clam model type"), paste0("enter one of: ", paste(paste0(CLAM_TYPES, " (", names(CLAM_TYPES), ")"), collapse = ", "))); return(list(args = args, used = NULL, type = NA)) }
  no_unit("type")
  args$type <- type
  add_used("type", opts$type$value, paste0(type, " (", names(CLAM_TYPES)[type], ")"), "workbook (Model_options)")

  # smooth: meaning depends on type
  sm_name <- c(NA, "polynomial degree", NA, "smoothing spline spar", "loess span")[type]
  if (!is.null(opts$smooth)) {
    no_unit("smooth")
    v <- num(opts$smooth$value)
    if (is.na(sm_name)) bad("smooth", paste0("is not used by model type ", type, " (", names(CLAM_TYPES)[type], ")"), "delete the smooth row")
    else if (is.na(v)) bad("smooth", paste0("'", opts$smooth$value, "' is not a number"), paste0("enter the ", sm_name))
    else if (type == 2 && (v != round(v) || v < 1)) bad("smooth", "the polynomial degree must be a whole number of 1 or more", "for example 2 for a quadratic")
    else if (type == 2 && v > n_inc - 2) bad("smooth", paste0("degree ", v, " is too high for ", n_inc, " dates"), paste0("use a degree of at most ", max(1, n_inc - 2), ", or add dates"))
    else if (type == 4 && (v <= 0 || v > 1.5)) bad("smooth", "spar must be greater than 0 and at most 1.5", "clam's own default is 0.3; larger = smoother")
    else if (type == 5 && (v <= 0 || v > 1)) bad("smooth", "the loess span must be greater than 0 and at most 1", "clam's own default is 0.75; larger = smoother")
    else { args$smooth <- v; add_used("smooth", opts$smooth$value, v, paste0("workbook (Model_options); ", sm_name)) }
  } else if (type == 2) { args$smooth <- 1; add_used("smooth", NA, 1, "clam default for polynomial type: degree 1 (linear regression), passed explicitly") }
  else if (type == 4) { args$smooth <- 0.3; add_used("smooth", NA, 0.3, "clam default for smooth spline: spar 0.3, passed explicitly") }
  else if (type == 5) { args$smooth <- 0.75; add_used("smooth", NA, 0.75, "clam default for loess: span 0.75, passed explicitly") }
  if (type == 4 && n_inc < 4) iss$errors <- c(iss$errors, "Sheet 'Dates': a smoothing spline (type 4) needs at least 4 dates with Include in model = Yes.")

  # its
  if (!is.null(opts$its)) {
    no_unit("its"); v <- num(opts$its$value)
    if (is.na(v) || v != round(v) || v < 100) bad("its", paste0("'", opts$its$value, "' is not a whole number of 100 or more"), "clam stops below 100; 1000 is its default")
    else { args$its <- v; add_used("its", opts$its$value, v, "workbook (Model_options)") }
  } else { args$its <- 1000; add_used("its", NA, 1000, "clam default, passed explicitly") }
  # seed
  if (!is.null(opts$seed)) {
    no_unit("seed"); v <- num(opts$seed$value)
    if (is.na(v) || v != round(v) || v < 1) bad("seed", paste0("'", opts$seed$value, "' is not a whole number of 1 or more"), "enter a whole number or delete the row")
    else { args$seed <- v; add_used("seed", opts$seed$value, v, "workbook (Model_options)") }
  } else { args$seed <- sample(1:1000000, 1); add_used("seed", NA, args$seed, "generated by the tool for this run (put it in Model_options to repeat the run); clam has no seed argument, the tool calls set.seed before clam") }
  list(args = args, used = if (length(used)) do.call(rbind, used) else NULL, type = type)
}

# ---------------------------------------------------------------- clam-specific preparation
clam_prepare <- function(ctx, iss, wb_path) {
  S <- ctx$S; Dt <- ctx$Dt; Str <- ctx$Str; f <- ctx$depth_factor
  structure_date_warnings(Str, Dt, iss, slump_dates = FALSE); FIG$struct <- Str
  hdr <- c("Setting", "Value")
  inc <- Dt[Dt$include == "Yes", , drop = FALSE]
  if (nrow(inc) < 2) { iss$errors <- c(iss$errors, "Sheet 'Dates': clam needs at least two dates with Include in model = Yes."); return(NULL) }
  lab14 <- function(i) paste0(Dt$lab[i], " (row ", Dt$xl_row[i], ")", collapse = ", ")

  # one curve per run (all 14C rows, because excluded dates are calibrated and drawn too)
  r14 <- which(Dt$is14c)
  curve <- NA_character_
  if (length(r14)) {
    cu <- unique(Dt$curve_used[r14])
    if (length(cu) > 1)
      iss$errors <- c(iss$errors, paste0("clam can use only one calibration curve per run, but this workbook uses ", paste(cu, collapse = " and "), " (",
                                         paste(vapply(cu, function(k) paste0(k, ": ", paste(Dt$lab[r14][Dt$curve_used[r14] == k], collapse = ", ")), character(1)), collapse = "; "),
                                         ") -> give every 14C date the same curve (Settings default and blank curve cells), or run Bacon, which accepts mixed curves (IntCal20, Marine20, SHCal20 and one older curve)."))
    curve <- cu[1]
    if (length(rintcal_missing_curves(curve)))
      iss$errors <- c(iss$errors, paste0("The curve file for ", curve, " (", rintcal_curve_file(curve), ") was not found in the installed rintcal package -> choose another curve, or update rintcal."))
  }
  # reservoir offset: clam subtracts an offset but has no uncertainty for it
  sd_rows <- which(Dt$is14c & Dt$dSD_used > 0)
  if (length(sd_rows))
    iss$errors <- c(iss$errors, paste0("clam ignores reservoir offset uncertainty, but these dates have a reservoir offset SD above 0: ", lab14(sd_rows),
                                       " -> set the Default reservoir offset SD (Settings) and any per-date SD to 0 (the uncertainty is then simply not included), or run Bacon, which uses it."))
  # post-bomb
  pbname <- sget(S, "Post-bomb curve"); pbcode <- 0
  if (pbname != "none") {
    if (pbname %in% names(RGUI_BACON_PB)) pbcode <- unname(RGUI_BACON_PB[pbname])
    else iss$errors <- c(iss$errors, paste0("Sheet 'Settings': post-bomb curve '", pbname, "' cannot be passed to clam in this version -> choose one of: ", paste(names(RGUI_BACON_PB), collapse = ", "), "."))
  }
  # structure
  hiatus <- Str$top_cm[Str$type == "Hiatus"]
  if (any(Str$type == "Boundary"))
    iss$errors <- c(iss$errors, "Sheet 'Structure': Boundary rows are used by Bacon only; clam has no boundaries -> delete them for a clam run (use Hiatus for a gap in deposition).")
  sl <- Str[Str$type == "Slump", , drop = FALSE]
  slump <- if (nrow(sl)) as.vector(rbind(sl$top_cm, sl$bottom_cm)) else NULL

  # options
  opts <- read_model_options(wb_path, "clam", iss)
  po <- parse_clam_options(opts, nrow(inc), iss)
  type <- po$type
  if (!is.na(type) && type == 5 && length(hiatus))
    iss$errors <- c(iss$errors, "clam cannot combine loess (type 5) with a Hiatus -> choose another model type or remove the Hiatus row.")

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
  # clam stops for loess when asked to extrapolate
  if (!is.na(type) && type == 5 && (dmin < min(Dt$depth_cm) - 1e-9 || dmax > max(Dt$depth_cm) + 1e-9))
    iss$errors <- c(iss$errors, "clam cannot extrapolate with loess (type 5), but the output depth range goes beyond the dated depths -> narrow Age model output depth minimum/maximum or choose another model type.")
  if (dmin < min(Dt$depth_cm) - 1e-9) add_warning(iss, paste0("Age model output depth minimum (", fmt_cm(dmin), " cm) is shallower than the shallowest date (", fmt_cm(min(Dt$depth_cm)), " cm), so the ages in the top ", fmt_cm(min(Dt$depth_cm) - dmin), " cm are extrapolated by clam (clam calls this dangerous)."))
  if (dmax > max(Dt$depth_cm) + 1e-9) add_warning(iss, paste0("Age model output depth maximum (", fmt_cm(dmax), " cm) is deeper than the deepest date (", fmt_cm(max(Dt$depth_cm)), " cm), so the ages in the bottom ", fmt_cm(dmax - max(Dt$depth_cm)), " cm are extrapolated by clam (clam calls this dangerous)."))
  cut_deep <- inc$depth_cm[inc$depth_cm > dmax + 1e-9]; cut_shal <- inc$depth_cm[inc$depth_cm < dmin - 1e-9]
  if (length(cut_deep)) add_warning(iss, paste0("Age model output depth maximum (", fmt_cm(dmax), " cm) is shallower than ", length(cut_deep), " included date(s) (depth", if (length(cut_deep) > 1) "s" else "", " ", paste(fmt_cm(sort(cut_deep)), collapse = ", "), " cm), so ", if (length(cut_deep) > 1) "they lie" else "it lies", " outside the output depth range and cannot shape the part of the model you asked for. If that is not intended, raise Age model output depth maximum or leave it blank."))
  if (length(cut_shal)) add_warning(iss, paste0("Age model output depth minimum (", fmt_cm(dmin), " cm) is deeper than ", length(cut_shal), " included date(s) (depth", if (length(cut_shal) > 1) "s" else "", " ", paste(fmt_cm(sort(cut_shal)), collapse = ", "), " cm), so ", if (length(cut_shal) > 1) "they lie" else "it lies", " outside the output depth range. If that is not intended, lower Age model output depth minimum or leave it blank."))
  for (h in hiatus)
    if (h <= dmin || h >= dmax) iss$errors <- c(iss$errors, paste0("Sheet 'Structure': a Hiatus at ", fmt_num(h), " cm lies outside the output depth range (", fmt_num(dmin), " to ", fmt_num(dmax), " cm) -> adjust the depth or the output range."))

  # slumps: clam removes dates inside a slump before modeling; work out which rows remain so that the excluded-date indices stay right
  keep <- rep(TRUE, nrow(Dt))
  if (length(slump)) for (i in seq_len(nrow(sl))) keep <- keep & !(Dt$depth_cm >= sl$top_cm[i] & Dt$depth_cm <= sl$bottom_cm[i])
  if (any(!keep)) add_warning(iss, paste0("These dates lie inside a Slump and are removed by clam before modeling: ", lab14(which(!keep)), "."))
  if (sum(keep & Dt$include == "Yes") < 2) iss$errors <- c(iss$errors, "After removing dates inside slumps, fewer than two dates remain in the model.")
  # every hiatus section needs dates (clam stops otherwise)
  if (length(hiatus) && !is.na(type)) {
    brk <- sort(c(-Inf, hiatus, Inf)); need <- if (type == 4) 4 else 2
    for (k in 2:length(brk)) {
      n <- sum(keep & Dt$include == "Yes" & Dt$depth_cm > brk[k - 1] & Dt$depth_cm <= brk[k])
      if (n < need) {
        where <- paste0(if (is.finite(brk[k - 1])) paste0("below ", fmt_num(brk[k - 1]), " cm") else "from the top",
                        if (is.finite(brk[k])) paste0(", down to ", fmt_num(brk[k]), " cm") else ", to the bottom")
        iss$errors <- c(iss$errors, paste0("Hiatus section ", k - 1, " (", where, ") has ", n, " date(s) in the model, but this model type needs at least ", need,
                                           " per section -> add dates, move the hiatus, or choose another type."))
      }
    }
  }

  # the CSV clam reads: ID, C14_age, cal_BP, error, reservoir, depth, thickness (rows in depth order, slump-interior dates removed by clam itself)
  d <- data.frame(ID = Dt$lab, C14_age = ifelse(Dt$is14c, Dt$age_used, NA), cal_BP = ifelse(Dt$is14c, NA, Dt$age_used), error = Dt$err_used,
                  reservoir = ifelse(Dt$is14c, Dt$dR_used, NA), depth = round(Dt$depth_cm, 6), thickness = ifelse(is.na(Dt$thick_cm), NA, Dt$thick_cm), stringsAsFactors = FALSE)
  if (any(is.na(d$ID) | is.na(d$error) | is.na(d$depth) | (is.na(d$C14_age) & is.na(d$cal_BP))))
    iss$errors <- c(iss$errors, "Internal check failed: a value needed for the clam input file is missing (please send the workbook and log).")
  outliers <- which(Dt$include[keep] == "No")
  list(dets = d, args = po$args, used = po$used, type = type, curve = curve, ccfile = if (is.na(curve)) NA_character_ else rintcal_curve_file(curve),
       pbcode = pbcode, pbname = pbname, dmin = dmin, dmax = dmax, dby = dby, src = src, prob = num(sget(S, "Confidence interval (probability)")),
       errmodel = sget(S, "Date summary error model"), hiatus = hiatus, slump = slump, outliers = outliers, keep = keep,
       curves_used = if (is.na(curve)) character() else curve)
}

# clam's own check: dates entirely outside the calibration curve are mishandled in clam 2.6.3 (it would drop all dates), so refuse them here
check_curve_range <- function(bp, Dt, iss) {
  if (is.na(bp$curve)) return(invisible(NULL))
  cc <- tryCatch(as.matrix(rintcal::ccurve(bp$curve, postbomb = FALSE)), error = function(e) NULL)
  if (is.null(cc)) return(invisible(NULL))
  rng <- c(min(cc[, 2] - cc[, 3]), max(cc[, 2] + cc[, 3]))
  if (bp$pbcode > 0) rng[1] <- -Inf   # the post-bomb curve extends the range to negative 14C ages
  r14 <- which(Dt$is14c); a <- Dt$age_used[r14] - Dt$dR_used[r14]; e <- Dt$err_used[r14]
  z <- qnorm(1 - (1 - bp$prob) / 2)
  out <- r14[(a + z * e < rng[1]) | (a - z * e > rng[2])]
  if (length(out))
    iss$errors <- c(iss$errors, paste0("These dates lie entirely outside the ", bp$curve, " calibration curve (after the reservoir offset), and clam cannot handle that: ",
                                       paste0(Dt$lab[out], " (row ", Dt$xl_row[out], ")", collapse = ", "), " -> check the age, the reservoir offset and the curve, or choose a post-bomb curve for very young ages."))
  invisible(NULL)
}

GUIDE_CLAM <- c(
  "DRAFT guide: how to read these results (clam). This text is a placeholder and will be rewritten and reviewed before release.",
  "Age_depth: for every output depth, clam gives a best age and a probability interval (the interval named in Run_info), all in cal BP = calendar years before AD 1950. The best age is the weighted average of all the age-depth curves clam fit (its est = 1). A calendar-year label (C.E./B.C.E.) is added for convenience.",
  "clam works in two steps: every date is calibrated, then an age-depth curve of the chosen type (Run_info) is fit many times through ages sampled from the calibrated dates. The interval comes from the spread of those curves. It is a model summary, not a measurement, and it says nothing about whether the chosen model type suits your sediment.",
  "Unlike Bacon, clam does not know about accumulation rates or memory; it can produce age reversals. Run_info lists how many of the curves clam fit were thrown away for reversals. If clam reports 'too many models with age reversals', choose another model type or check the dates.",
  "Dates_used: every row of the Dates sheet, including excluded ones, with the age scale conversion, the curve and reservoir offset actually used, and the calibrated range. Excluded dates are drawn in red on both figures and were not used by the model.",
  "clam's own figure (PDF) shows the calibrated dates as distributions along the curve and the interval as a gray band. The summary figure shows the best age and interval with the calibrated date ranges.",
  "The fit statistic in Run_info (clam's '-log' goodness of fit, lower is better) is only useful for comparing model types on the same dates.",
  "Not checked by this tool: whether the dates are suitable for the question, whether a reservoir offset is correct, or whether the model fits the stratigraphy. Those are scientific judgments."
)

# ---------------------------------------------------------------- the run
# hooks (testing only): clam = function replacing clam::clam; calibrate = replacement for the rice call; skip_packages = TRUE
run_clam <- function(wb_path, outdir = NULL, hooks = list()) {
  LOG <- character()
  log_fun <- function(txt) { cat(txt); LOG <<- c(LOG, txt) }
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  t0 <- Sys.time()
  wb_path <- normalizePath(wb_path, winslash = "/", mustWork = FALSE)
  if (is.null(outdir)) outdir <- file.path(dirname(wb_path), "Results")
  log_fun(paste0("== clam run == ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\nWorkbook: ", wb_path, "\n"))

  iss <- new_issues()
  ctx <- load_context(wb_path, "Run clam", iss)
  bp <- NULL
  if (!is.null(ctx) && !is.null(ctx$Dt) && !length(iss$errors)) bp <- clam_prepare(ctx, iss, ctx$rd)
  if (!is.null(bp) && !isTRUE(hooks$skip_packages) && requireNamespace("rintcal", quietly = TRUE)) check_curve_range(bp, ctx$Dt, iss)
  ok <- report_issues(iss, log_fun)
  if (!ok || is.null(bp)) {
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    pf <- file.path(outdir, paste0(tools::file_path_sans_ext(basename(wb_path)), "_clam_PROBLEMS_", stamp, ".txt"))
    try(writeLines(LOG, pf), silent = TRUE)
    log_fun(paste0("\nNothing was run. The list above was saved to: ", pf, "\n"))
    return(list(ok = FALSE, folder = NULL))
  }
  S <- ctx$S; Dt <- ctx$Dt; unit <- ctx$depth_unit
  n_early_warnings <- length(unique(iss$warnings))
  core <- sget(S, "Core ID"); core_name <- sget(S, "Core name")

  if (!isTRUE(hooks$skip_packages)) {
    miss <- rgui_ensure_packages(c("openxlsx", "rice", "rintcal", "clam"), log_fun)
    if (length(miss)) {
      log_fun(paste0("\nThese R packages are missing and could not be installed automatically: ", paste(miss, collapse = ", "),
                     "\nInstall them (see the installation guide) or send this log to the person helping you.\n"))
      return(list(ok = FALSE, folder = NULL))
    }
  }

  folder <- file.path(outdir, paste0(core, "_clam_", stamp))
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

  # clam input file
  workdir <- file.path(folder, "clam_files")
  coredir <- paste0(workdir, "/")
  dir.create(file.path(workdir, core), recursive = TRUE, showWarnings = FALSE)
  csv <- file.path(workdir, core, paste0(core, ".csv"))
  d <- bp$dets
  fm <- function(x) vapply(x, function(v) if (is.na(v)) "" else format(v, digits = 12, scientific = FALSE, trim = TRUE), character(1))
  txt <- c("ID,C14_age,cal_BP,error,reservoir,depth,thickness",
           apply(cbind(d$ID, fm(d$C14_age), fm(d$cal_BP), fm(d$error), fm(d$reservoir), fm(d$depth), fm(d$thickness)), 1, paste, collapse = ","))
  writeLines(txt, csv)
  log_fun(paste0("Wrote clam input file with ", nrow(d), " dates (", length(bp$outliers), " marked as outliers = excluded dates): ", csv, "\n"))

  a <- bp$args
  call_args <- list(core = core, type = bp$type, prob = bp$prob, its = a$its, coredir = coredir, ask = FALSE, wghts = 1,
                    cc = 1, cc1 = if (is.na(bp$ccfile)) rintcal_curve_file("IntCal20") else bp$ccfile,
                    postbomb = if (bp$pbcode > 0) bp$pbcode else FALSE,
                    est = 1, calibt = if (identical(bp$errmodel, "Student-t")) c(3, 4) else FALSE,
                    dmin = bp$dmin, dmax = bp$dmax, every = bp$dby, thickness = 1, depth = "cm",
                    storedat = FALSE, plotpdf = FALSE, plotpng = FALSE, plotname = TRUE,
                    revaxes = FALSE, revd = TRUE, revyr = FALSE, BCAD = FALSE, remove.reverse = 0.5)
  if (!is.null(a$smooth)) call_args$smooth <- a$smooth
  if (length(bp$outliers)) call_args$outliers <- bp$outliers
  if (length(bp$hiatus)) call_args$hiatus <- bp$hiatus
  if (length(bp$slump)) call_args$slump <- bp$slump
  clam_fun <- hooks$clam %||% clam::clam

  # clam draws its figure on the active device: open ours first, with horizontal depth labels (standing figure rule)
  native_pdf <- file.path(folder, paste0(core, "_clam_native_figure.pdf"))
  dev_ok <- tryCatch({ grDevices::pdf(native_pdf, width = 9, height = 6.5); graphics::par(las = 1); TRUE }, error = function(e) FALSE)
  msgs <- character()
  log_fun("Running clam...\n")
  set.seed(a$seed)
  clam_err <- FALSE
  fit <- tryCatch(
    withCallingHandlers(do.call(clam_fun, call_args),
                        message = function(m) { cat(conditionMessage(m)); msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") },
                        warning = function(w) { cat("R warning: ", conditionMessage(w), "\n", sep = ""); invokeRestart("muffleWarning") }),
    error = function(e) { cat("\nCLAM STOPPED WITH AN ERROR:\n  ", conditionMessage(e), "\n", sep = ""); clam_err <<- TRUE; NULL })
  try(grDevices::graphics.off(), silent = TRUE)
  if (clam_err) {
    log_fun(paste0("\nThe run did not finish. See run_log.txt in ", folder, ".\n"))
    return(list(ok = FALSE, folder = folder))
  }
  agef <- file.path(workdir, core, paste0(core, CLAM_RUNNAMES[bp$type], "_ages.txt"))
  if (!file.exists(agef)) agef <- list.files(workdir, pattern = "_ages\\.txt$", recursive = TRUE, full.names = TRUE)[1]
  if (is.na(agef) || !file.exists(agef)) {
    log_fun(paste0("\nclam did not produce its age table (_ages.txt), so the run did not finish. See run_log.txt in ", folder, ".\n"))
    return(list(ok = FALSE, folder = folder))
  }
  ages <- utils::read.table(agef, header = TRUE, sep = "\t", stringsAsFactors = FALSE, check.names = FALSE)
  ages <- ages[, 1:5]
  names(ages) <- c("depth_cm", "min", "max", "best", "accrate")
  log_fun(paste0("Read ", nrow(ages), " output depths from ", agef, "\n"))

  # warnings from clam's messages
  mm <- paste(msgs, collapse = "\n")
  if (grepl("Too many models with age reversals", mm)) add_warning(iss, "clam reports too many curves with age reversals (more than half were discarded or kept despite reversals): this model type may not suit these dates (look at the figure for wiggles). Try another model type, or check the dates.")
  rem <- regmatches(mm, regexpr("Removing [0-9]+ models with age reversals", mm))
  if (length(rem)) add_warning(iss, paste0("clam ", sub("Removing", "removed", rem), " (of ", a$its, " curves fit) before computing the interval."))
  if (grepl("Age reversals occurred", mm)) add_warning(iss, "The best-age curve has age reversals (older ages above younger ones). clam suggests trying another model type.")
  if (grepl("extrapolating beyond dated levels", mm)) add_warning(iss, "clam extrapolated beyond the dated depths for part of the output range; those ages are very uncertain.")
  if (grepl("partly outside the calibration curve", mm)) add_warning(iss, "Some dates lie partly outside the calibration curve; their calibrated distributions are truncated.")
  fitline <- regmatches(mm, regexpr("Fit \\(-log, lower is better\\): [-0-9.eE+]+", mm))
  reversal_msg <- regmatches(mm, regexpr("[^\n]*confidence ranges span from[^\n]*", mm))

  # dates table with calibrated ranges (same code as the Bacon wrapper)
  cr <- cal_range_table(Dt, bp$prob, bp$pbcode, hooks$calibrate %||% default_calibrate, log_fun, normal = identical(bp$errmodel, "Normal"))
  for (i in which(grepl("^could not be calibrated", cr$cal_note)))
    add_warning(iss, paste0("Dates row ", Dt$xl_row[i], " (", Dt$lab[i], "): calibrated range not shown. ", cr$cal_note[i]))
  rngs <- attr(cr, "ranges")
  Dt2 <- cbind(Dt, cr)
  dsum <- build_date_summary(Dt2, rngs, bp$prob)
  rice_ver <- tryCatch(as.character(utils::packageVersion("rice")), error = function(e) "(version not available)")
  dsum_notes <- DATE_SUMMARY_FOOTNOTES(bp$prob, bp$curves_used, rice_ver, bp$errmodel, model = "clam")
  dates_out <- build_dates_used(Dt2, S, unit, "clam", cc_codes = ifelse(Dt2$is14c, 1, 0))
  pblab <- sprintf("%d%%", round(100 * bp$prob))
  ages_out <- data.frame(`Depth (cm)` = ages$depth_cm, check.names = FALSE, stringsAsFactors = FALSE)
  ages_out[[paste0("Min (", pblab, ") cal BP")]] <- ages$min
  ages_out[["Best cal BP"]] <- ages$best
  ages_out[[paste0("Max (", pblab, ") cal BP")]] <- ages$max
  ages_out[["Best as C.E./B.C.E."]] <- cal_bp_label(ages$best)
  ages_out[["Years per cm (time to deposit 1 cm)"]] <- ages$accrate

  # figures (summary figure: same drawing code as Bacon)
  fig_title <- paste0(if (is.na(core_name)) core else core_name, " - clam age-depth model (", names(CLAM_TYPES)[bp$type], ")")
  ref_text <- paste0("cal BP = calendar years before AD 1950. Excluded dates are shown in ", fig_bad_name(), " and were not used by the model.")
  figs <- character(); fig_err <- NULL
  figs <- fig_save(folder, paste0(core, "_clam_age_depth_summary"), function() { draw_summary(ages[, c("depth_cm", "min", "max", "best")], Dt2, 1, "cm", bp$prob, fig_title, ref_text, model_label = "clam best age") }, 10, 6.5, iss, inplace_legend = TRUE)
  pfigs <- make_date_panels(folder, core, "clam", Dt2, cr, bp$prob, paste0(if (is.na(core_name)) core else core_name, " - clam dates, one panel per date"), ref_text, "clam", "interval", iss, ages = ages,
                            summary = list(ages = ages[, c("depth_cm", "min", "max", "best")], f_depth = 1, unit = "cm", model_label = "clam best age", pb_range = NULL))
  if (!file.exists(native_pdf) || file.size(native_pdf) < 1000) { native_pdf <- character(); add_warning(iss, "clam's own figure could not be saved.") }

  # Run_info
  vers <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not available")
  rows <- list()
  ri <- function(sec, item, val, note = "") rows[[length(rows) + 1]] <<- data.frame(Section = sec, Item = item, Value = as.character(val), Note = note, stringsAsFactors = FALSE)
  ri("Run", "Model", "clam"); ri("Run", "Started", format(t0, "%Y-%m-%d %H:%M:%S %Z"))
  ri("Run", "Duration (minutes)", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2))
  ri("Run", "Workbook", basename(wb_path), "a copy is saved in this folder"); ri("Run", "Workbook schema", sget(S, "Schema version"))
  ri("Run", "Core ID", core); ri("Run", "Core name", ifelse(is.na(core_name), "", core_name))
  rows <- c(rows, cite_info_list("clam"))   # how to cite: only the model that ran
  ri("Software", "R", R.version.string); ri("Software", "Platform", R.version$platform)
  rows <- c(rows, fig_run_info_list())   # the figure settings actually used
  ri("Software", "clam", vers("clam")); ri("Software", "rice", vers("rice")); ri("Software", "rintcal", vers("rintcal")); ri("Software", "openxlsx", vers("openxlsx"))
  ri("Software", "GUIsmores wrapper", "version 0.1.0 (clam)")
  ri("Time scales", "Reference year for BP", "1950 C.E.", "14C BP and cal BP are years before AD 1950; B.C.E./C.E. and BP are different scales and are never treated as equal")
  ri("Time scales", "B.C.E. convention", "no year 0", "cal BP = 1949 + B.C.E. number; cal BP = 1950 - C.E. year; cal BP = b2k - 50")
  ri("Time scales", "Dates converted by the tool", sum(Dt$conversion != "none"), "see 'Conversion applied' in Dates_used")
  ri("Depths", "Depth unit entered", unit); ri("Depths", "Depth position entered", sget(S, "Depth position"), "converted to the sample midpoint in cm (see Dates_used)")
  ri("Depths", "Age model output depth minimum (cm)", fmt_num(bp$dmin), bp$src[["dmin"]]); ri("Depths", "Age model output depth maximum (cm)", fmt_num(bp$dmax), bp$src[["dmax"]])
  ri("Depths", "Age model output depth step (cm)", fmt_num(bp$dby), bp$src[["dby"]]); ri("Depths", "Output depths in table", nrow(ages))
  ri("Calibration", "Curve used for all 14C dates", ifelse(is.na(bp$curve), "none (no 14C dates)", bp$curve), if (is.na(bp$curve)) "clam takes one curve per run" else paste0("clam takes one curve per run; read from rintcal file ", bp$ccfile, " as clam curve 1"))
  ri("Calibration", "Post-bomb curve", bp$pbname, if (bp$pbcode > 0) paste0("passed to clam as postbomb = ", bp$pbcode) else "")
  ri("Calibration", "Default reservoir offset (yr)", sget(S, "Default reservoir offset (yr)"), "subtracted from the 14C age (clam's reservoir column); written into every 14C row")
  ri("Calibration", "Reservoir offset SD", "0 (required)", "clam has no reservoir uncertainty, so the tool refuses any SD above 0")
  ri("Calibration", "14C age basis (Settings)", sget(S, "14C age basis"), "conventional = used as entered; measured = corrected for d13C to -25 per mil by the tool (per-date overrides in Dates_used)")
  meas <- !is.na(Dt$basis_used) & Dt$basis_used == "measured"
  ri("Calibration", "14C ages corrected for d13C by the tool", sum(meas), paste(Dt$lab[meas], collapse = ", "))
  ri("Calibration", "Interval probability", bp$prob)
  ri("Calibration", "Date calibration error model", bp$errmodel, ifelse(bp$errmodel == "Student-t", "passed to clam as calibt = c(3, 4) and used for the Date_summary table", "clam's default Gaussian model (calibt = FALSE), also used for the Date_summary table"))
  ri("Dates", "Dates in workbook", nrow(Dt)); ri("Dates", "Dates given to clam", nrow(d), "excluded dates are given to clam as outliers: calibrated and drawn, not used by the model")
  ri("Dates", "Dates excluded (outliers)", sum(Dt$include == "No"), paste(Dt$lab[Dt$include == "No"], collapse = ", "))
  fl <- function(x) if (length(x)) paste(fmt_num(x), collapse = ", ") else "none"
  ri("Structure", "Hiatus depths (cm)", fl(bp$hiatus)); ri("Structure", "Slump (cm, top-bottom pairs)", fl(bp$slump))
  ri("clam options", "type", paste0(bp$type, " (", names(CLAM_TYPES)[bp$type], ")"), "")
  for (i in seq_len(nrow(bp$used))) {
    u <- bp$used[i, ]
    if (u$parameter == "type") next
    ri("clam options", u$parameter, fmt_num(u$value_passed), paste0(u$source, if (!is.na(u$entered_value)) paste0("; entered: ", u$entered_value) else ""))
  }
  ri("clam options", "ask", "FALSE", "clam asks no questions; nothing was changed automatically")
  ri("clam options", "wghts", "1", "ages weighted by their calibrated probabilities (clam default), passed explicitly")
  ri("clam options", "est", "1", "best age = weighted average of all age-depth curves fit (clam default), passed explicitly")
  ri("clam options", "remove.reverse", "0.5", "curves with age reversals are removed unless more than half of all curves have them (clam default)")
  ri("clam options", "BCAD", "FALSE", "cal BP scale")
  ri("clam options", "revaxes / revd / revyr", "FALSE / TRUE / FALSE", "depth on the vertical axis, 0 at the top, deeper downward (standing figure rule); age runs left to right, youngest at left")
  ri("clam options", "thickness", "1", "clam draws each date as a bar of this thickness (cm) when the Thickness cell is blank; display only, not used in the model")
  if (length(fitline)) ri("clam result", "Fit", sub("Fit \\(-log, lower is better\\): ", "", fitline), "clam's goodness of fit as -log likelihood; lower is better; only for comparing model types on the same dates")
  if (length(reversal_msg)) ri("clam result", "Interval widths", trimws(reversal_msg), "")
  ri("Files", "clam's own figure", basename(native_pdf), "PDF in this folder; clam's other files are in clam_files")
  ri("Files", "Summary figure", paste(basename(figs), collapse = ", "))
  ri("Files", "Date panel figure(s)", rgui_panel_files_text(pfigs, S), "Settings: Figure date panels")
  ri("Reproducibility", "Seed", a$seed, "set with set.seed before clam; same seed + same inputs + same package versions is intended to repeat the run")
  ri("Warnings", "Number of warnings", length(unique(iss$warnings)), "see the Warnings sheet")
  ri_df <- do.call(rbind, rows)

  xl <- file.path(folder, paste0(core, "_clam_results.xlsx"))
  res <- tryCatch({ build_results_workbook(xl, ri_df, ages_out, dates_out, iss$warnings, dsum, dsum_notes, guide = GUIDE_CLAM); TRUE },
                  error = function(e) { log_fun(paste0("The results workbook could not be written: ", conditionMessage(e), "\n")); FALSE })
  write.csv(ages_out, file.path(folder, paste0(core, "_clam_age_depth.csv")), row.names = FALSE)
  late <- setdiff(unique(iss$warnings), unique(iss$warnings)[seq_len(n_early_warnings)])
  if (length(late)) { log_fun("\nWARNINGS FROM THE RUN (also in the Warnings sheet):\n"); for (w in late) log_fun(paste0("  - ", w, "\n")) }
  log_fun(paste0("\nDONE. Results folder:\n  ", folder, "\n  Results workbook: ", basename(xl), if (!res) " (FAILED)" else "", "\n  Figures: ", paste(basename(c(figs, pfigs, native_pdf)), collapse = ", "), "\n"))
  invisible(list(ok = res, folder = folder, workbook = xl, figures = c(figs, pfigs)))
}
