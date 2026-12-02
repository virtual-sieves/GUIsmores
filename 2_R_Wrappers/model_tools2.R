# GUIsmores - date tools (round 2): Overlap, Older or younger, Time span, Combine as one.   DRAFT v0
# Same pattern as round 1 (model_tools.R): one sheet per tool in the one workbook, a "Run tool ..." Yes/No row per tool, strict checks
# with sheet / column / row messages, results folder per tool. Every date is calibrated once with rice::caldist (through tools_cd),
# then compared on a common 1-year grid. rice::hpd and (for Older/younger and the range test) rice::older / rice::younger /
# rice::hpd.overlap do the parts that rice provides; the grid arithmetic (overlap, difference, product) is done here and is
# checked against rice by 3_Validation/validate_tools2.R.

R2_TOOLS      <- c("Overlap", "Older or younger", "Time span", "Combine as one")
TOOL_RUN_KEYS <- c(TOOL_RUN_KEYS, "Overlap" = "Run tool Overlap", "Older or younger" = "Run tool Older or younger", "Time span" = "Run tool Time span", "Combine as one" = "Run tool Combine as one")
TOOL_SHEETS   <- c(TOOL_SHEETS, "Overlap" = "Tool_Overlap", "Older or younger" = "Tool_Older_younger", "Time span" = "Tool_Time_span", "Combine as one" = "Tool_Combine")
TOOL_TAGS     <- c(TOOL_TAGS, "Overlap" = "overlap", "Older or younger" = "older_younger", "Time span" = "time_span", "Combine as one" = "combine")
R2_YEARSCALES <- c("cal BP", "C.E.", "B.C.E.", "b2k")
R2_SPAN_ORDER <- c("first row is older", "order unknown")
COMBINE_OPTS  <- c("threshold")

# ---------------------------------------------------------------- shared helpers
r2_cc <- function(Dt, i) if (Dt$curve_used[i] %in% names(RGUI_BACON_CC)) unname(RGUI_BACON_CC[Dt$curve_used[i]]) else Dt$curve_used[i]

# calibrate every date once (identical inputs are calibrated once); returns list of 2-column distributions (cal BP, probability) or NULL
r2_calibrate <- function(Dt, cs, hooks, log_fun, iss) {
  n <- nrow(Dt); cds <- vector("list", n); store <- list()
  for (i in seq_len(n)) {
    k <- paste(Dt$age_used[i], Dt$err_used[i], r2_cc(Dt, i), Dt$dR_used[i], Dt$dSD_used[i], sep = "|")
    if (!is.null(store[[k]])) { cds[[i]] <- store[[k]]; next }
    cd <- tryCatch(tools_cd(Dt$age_used[i], Dt$err_used[i], r2_cc(Dt, i), cs$pbcode, Dt$dR_used[i], Dt$dSD_used[i], cs$normal, hooks),
                   error = function(e) { add_warning(iss, paste0("Row ", Dt$xl_row[i], " (", Dt$lab[i], ") could not be calibrated: ", conditionMessage(e))); NULL })
    if (!is.null(cd)) { cd <- as.matrix(cd)[, 1:2, drop = FALSE]; store[[k]] <- cd }
    cds[[i]] <- cd
  }
  cds
}

# the combined distribution from rice::as.one (all dates of the group on ONE curve, normal error model); returns a 2-column matrix (cal BP, value)
# as.one ignores its own cc and normal arguments, so the curve is always handed over as thiscurve
r2_as_one <- function(Dt, ii, cs, hooks) {
  f <- hooks[["as_one"]] %||% rice::as.one
  cc <- r2_cc(Dt, ii[1])
  tc <- (hooks[["ccurve"]] %||% rintcal::ccurve)(cc)
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  r <- suppressMessages(suppressWarnings(f(Dt$age_used[ii], Dt$err_used[ii], thiscurve = tc, postbomb = if (cs$pbcode > 0) cs$pbcode else FALSE,
                                           deltaR = Dt$dR_used[ii], deltaSTD = Dt$dSD_used[ii], talk = FALSE)))
  m <- as.matrix(r)[, 1:2, drop = FALSE]
  if (nrow(m) < 2 || !all(is.finite(m)) || !(sum(m[, 2]) > 0)) stop("it returned no usable distribution")
  m
}

# probability MASS per whole year on the integer grid `grid` (sums to 1 over the grid)
r2_mass <- function(cd, grid) {
  stp <- stats::median(diff(cd[, 1])); if (!is.finite(stp) || stp <= 0) stp <- 1
  v <- stats::approx(cd[, 1], cd[, 2] / sum(cd[, 2]) / stp, xout = grid, rule = 1)$y; v[is.na(v)] <- 0
  if (sum(v) > 0) v / sum(v) else v
}
r2_grid <- function(cds) { cds <- cds[!vapply(cds, is.null, logical(1))]; seq(floor(min(vapply(cds, function(m) min(m[, 1]), numeric(1)))), ceiling(max(vapply(cds, function(m) max(m[, 1]), numeric(1)))), by = 1) }

# highest-probability ranges (lo, hi) of a 2-column distribution, youngest first
r2_ranges <- function(cd, prob, hooks) {
  h <- (hooks[["hpd"]] %||% rice::hpd)(cd, prob = prob)
  if (!is.data.frame(h) || !all(c("from", "to") %in% names(h)) || nrow(h) == 0) return(NULL)
  lo <- pmin(h$from, h$to); hi <- pmax(h$from, h$to); o <- order(lo)
  data.frame(lo = lo[o], hi = hi[o], perc = if ("perc" %in% names(h)) h$perc[o] else NA_real_)
}
r2_range_text <- function(rg, digits = 0) if (is.null(rg)) "" else paste0(fmt_num(round(rg$lo, digits)), " to ", fmt_num(round(rg$hi, digits)), collapse = "; ")
r2_intersect <- function(a, b) {
  if (is.null(a) || is.null(b)) return(NULL)
  out <- list()
  for (i in seq_len(nrow(a))) for (j in seq_len(nrow(b))) { lo <- max(a$lo[i], b$lo[j]); hi <- min(a$hi[i], b$hi[j]); if (lo <= hi) out[[length(out) + 1]] <- data.frame(lo = lo, hi = hi) }
  if (!length(out)) NULL else { o <- do.call(rbind, out); o[order(o$lo), , drop = FALSE] }
}
# distribution of (a1 - a2) for independent whole-year masses p1 (grid g1) and p2 (grid g2): exact, no random draws
r2_diff <- function(g1, p1, g2, p2) {
  n1 <- length(p1); n2 <- length(p2)
  cc <- stats::convolve(p1, p2, type = "open")
  cc[cc < 1e-14] <- 0
  list(d = (g1[1] - g2[n2]) + seq_along(cc) - 1, p = cc / sum(cc))
}

# used-rows table shared by the group tools
r2_used_table <- function(Dt, grp = NULL, extra = list()) {
  u <- data.frame(`Sheet row` = Dt$xl_row, `Lab ID` = Dt$lab, check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.null(grp)) u <- cbind(Group = grp, u)
  u <- cbind(u, data.frame(`Age type entered` = Dt$age_type, `Age entered` = Dt$age_in, `Error entered` = Dt$err_in, `Age basis used` = ifelse(is.na(Dt$basis_used), "", Dt$basis_used),
                           `14C age passed to rice` = round(Dt$age_used, 3), `Error passed to rice` = round(Dt$err_used, 3), `Conversion applied` = Dt$conversion, `Curve used` = Dt$curve_used,
                           `Reservoir offset used (yr)` = Dt$dR_used, `Reservoir offset SD used (yr)` = Dt$dSD_used, check.names = FALSE, stringsAsFactors = FALSE))
  for (nm in names(extra)) u[[nm]] <- extra[[nm]]
  u
}

# ---------------------------------------------------------------- preparation (all four tools)
tools_prepare_r2 <- function(tool, ctx, S, cs, iss) {
  rd <- ctx$rd; sheet <- TOOL_SHEETS[[tool]]
  D <- read_sheet(rd, sheet)
  if (is.null(D)) { iss$errors <- c(iss$errors, paste0("Sheet '", sheet, "' could not be read.")); return(NULL) }
  req <- c("Lab ID", "Age type", "Age", "Error", if (tool != "Older or younger") "Group", if (tool == "Older or younger") c("Year of interest", "Year scale"), if (tool == "Time span") "Order")
  attr(D, "date_cells") <- rgui_date_cells(rd, sheet)
  Dt <- check_dates(D, S, iss, "mid", sget(S, "Post-bomb curve"), sheet = sheet, required = req, tool = TRUE)
  if (is.null(Dt) || length(iss$errors)) return(NULL)
  Dt <- convert_dates(Dt, S, iss)
  bad <- rintcal_missing_curves(unique(Dt$curve_used))
  if (length(bad)) iss$errors <- c(iss$errors, paste0("The installed rintcal does not contain the curve file(s) for: ", paste(bad, collapse = ", "), "."))
  if (any(Dt$age_used < 0) && cs$pbcode == 0) iss$errors <- c(iss$errors, "A date is younger than modern after conversion (negative 14C age) but the post-bomb curve is 'none': choose one in Settings.")
  hdr <- names(D)
  E <- function(col, i, msg, fix) add_error(iss, sheet, hdr, col, Dt$xl_row[i], msg, fix)
  ex <- function(name) D[[name]][Dt$xl_row - 1]
  n <- nrow(Dt)
  prep <- list(Dt = Dt, tool = tool)
  if (tool == "Older or younger") {
    yr <- num(ex("Year of interest")); sc <- trimws(as.character(ex("Year scale"))); raw <- ex("Year of interest")
    cal <- rep(NA_real_, n)
    for (i in seq_len(n)) {
      if (is_blank(raw[i]) || is.na(yr[i])) { E("Year of interest", i, paste0("'", if (is_blank(raw[i])) "" else raw[i], "' is not a number"), "enter the calendar year you want the probability for"); next }
      if (is_blank(sc[i]) || !(sc[i] %in% R2_YEARSCALES)) { E("Year scale", i, paste0("'", if (is_blank(sc[i])) "" else sc[i], "' is not an allowed scale"), paste0("choose one of: ", paste(R2_YEARSCALES, collapse = ", "))); next }
      if (sc[i] %in% c("C.E.", "B.C.E.") && yr[i] < 1) { E("Year of interest", i, paste0(sc[i], " years start at 1 (there is no year 0)"), "enter a whole number of 1 or more"); next }
      cal[i] <- to_cal_bp(sc[i], yr[i])
    }
    prep$year_in <- yr; prep$year_scale <- sc; prep$year_cal <- cal
  } else {
    grp <- trimws(as.character(ex("Group")))
    for (i in seq_len(n)) if (is_blank(grp[i])) E("Group", i, "Group is blank", "give every row a group name (rows with the same name are analyzed together)")
    if (length(iss$errors)) return(NULL)
    cnt <- table(grp)
    for (gname in names(cnt)) {
      i1 <- match(gname, grp)
      if (tool == "Time span" && cnt[[gname]] != 2) E("Group", i1, paste0("group '", gname, "' has ", cnt[[gname]], " date(s); a time span needs exactly two"), "give each group exactly two dates (one span per group)")
      if (tool != "Time span" && cnt[[gname]] < 2) E("Group", i1, paste0("group '", gname, "' has only one date"), "this tool compares two or more dates: add dates or delete the row")
    }
    if (tool == "Time span") {
      ord <- trimws(as.character(ex("Order")))
      for (gname in unique(grp)) {
        ii <- which(grp == gname); if (length(ii) != 2) next
        if (is_blank(ord[ii[1]]) || !(ord[ii[1]] %in% R2_SPAN_ORDER)) { E("Order", ii[1], paste0("the first row of group '", gname, "' needs the Order choice (", if (is_blank(ord[ii[1]])) "blank" else paste0("'", ord[ii[1]], "'"), ")"), paste0("choose one of: ", paste(R2_SPAN_ORDER, collapse = ", "))); next }
        if (!is_blank(ord[ii[2]]) && ord[ii[2]] != ord[ii[1]]) E("Order", ii[2], paste0("the second row of group '", gname, "' has a different Order from the first row"), "leave it blank or copy the first row's choice")
      }
      prep$order <- vapply(unique(grp), function(g) ord[which(grp == g)[1]], character(1))
    }
    prep$group <- grp
  }
  # Model_options: only Combine as one has an option (threshold)
  opts_all <- read_model_options(rd, tool, iss)
  oh <- c("Model", "Parameter", "Value")
  if (tool == "Combine as one") {
    thr <- 0.05; src <- "default"
    for (nm in names(opts_all)) {
      if (!(nm %in% COMBINE_OPTS)) add_error(iss, "Model_options", oh, "Parameter", opts_all[[nm]]$row, paste0("'", nm, "' is not an option of the Combine as one tool"), "the only option is threshold (the chi-square p-value below which the dates are called inconsistent)")
      else { v <- num(opts_all[[nm]]$value); if (is.na(v) || v <= 0 || v >= 1) add_error(iss, "Model_options", oh, "Value", opts_all[[nm]]$row, paste0("threshold '", opts_all[[nm]]$value, "' is not a number between 0 and 1"), "for example 0.05") else { thr <- v; src <- "workbook" } }
    }
    prep$threshold <- thr; prep$thr_src <- src
  } else for (nm in names(opts_all)) add_error(iss, "Model_options", oh, "Parameter", opts_all[[nm]]$row, paste0("'", nm, "' is not an option of the ", tool, " tool"), paste0("the ", tool, " tool has no options: delete the row"))
  if (length(iss$errors)) return(NULL)
  prep$needs_curve <- TRUE
  prep
}

# ---------------------------------------------------------------- figures
r2_alpha <- function(col, a) { z <- grDevices::col2rgb(col) / 255; grDevices::rgb(z[1, ], z[2, ], z[3, ], a) }
# a stack of panels (one per k) with a text strip at the bottom
r2_frame <- function(npanel, title, strip, panel_fn, strip_fn = NULL) {
  layout(matrix(seq_len(npanel + 1), ncol = 1), heights = c(rep(1, npanel), 0.5)); fig_cex()
  op <- par(oma = c(0, 0, 3, 0)); on.exit({ par(op); layout(1) })
  for (k in seq_len(npanel)) { par(mar = c(2.8, 4.5, 1.6, if (fig_axis_set("age")) 2.4 else 1)); panel_fn(k) }   # a typed age limit puts a tick label at the very edge: leave room for it
  par(mar = c(0, 0, 0, 0)); plot.new()
  if (!is.null(strip_fn)) strip_fn()
  for (j in seq_along(strip)) text(0.01, 0.52 - 0.22 * (j - 1), strip[j], adj = 0, cex = fig_fit(strip[j], 0.62, par("pin")[1] * 0.98), xpd = TRUE)
  fmtext(title, outer = TRUE, side = 3, line = 1, font = 2, cex = 1.2)
}
r2_xrange <- function(grid, P, frac = 0.001) { m <- if (is.matrix(P)) apply(P, 1, max) else P; ok <- which(m > max(m) * frac); r <- range(grid[ok]); pad <- 0.04 * diff(r); if (!is.finite(pad) || pad == 0) pad <- 5; r + c(-pad, pad) }

draw_overlap <- function(G, title, strip) {
  r2_frame(length(G), title, strip, function(k) {
    g <- G[[k]]; xr <- fig_xlim(r2_xrange(g$grid, g$P)); mx <- max(g$P)
    plot(NA, xlim = xr, ylim = c(0, mx * 1.2), xlab = "", ylab = "", axes = FALSE, xaxs = fig_xs())
    fig_axes(xr, c(0, mx * 1.2), y = "none")
    for (j in seq_len(ncol(g$P))) polygon(c(g$grid[1], g$grid, g$grid[length(g$grid)]), c(0, g$P[, j], 0), col = r2_alpha(fpal(j), 0.35), border = fpal(j), lwd = 0.8)
    mn <- apply(g$P, 1, min)
    polygon(c(g$grid[1], g$grid, g$grid[length(g$grid)]), c(0, mn, 0), col = r2_alpha(fcol("deep"), 0.65), border = NA)
    fmtext(paste0(g$name, "   overlap of all dates: ", formatC(g$ov, format = "f", digits = 1), "%"), side = 3, line = 0.1, adj = 0, cex = 0.85, font = 2)
    flegend("topright", strip = TRUE, legend = g$labs, fill = r2_alpha(fpal(seq_along(g$labs)), 0.5), border = NA, bty = "n", cex = 0.7)
  }, function() flegend("top", horiz = TRUE, bty = "n", cex = 0.8, strip = TRUE, legend = c("each date's calibrated distribution", "overlap (lowest curve at each year)"), fill = c(r2_alpha(fcol("mid"), 0.4), r2_alpha(fcol("deep"), 0.65)), border = NA))
}

draw_older_younger <- function(R, title, strip) {
  r2_frame(nrow(R$tab), title, strip, function(k) {
    i <- k; m <- R$cds[[i]]
    if (is.null(m)) { plot.new(); text(0.5, 0.5, paste0(R$tab$`Lab ID`[i], ": could not be calibrated"), col = fcol("bad")); return(invisible()) }
    g <- R$grid[[i]]; p <- R$mass[[i]]; x <- R$tab$`Year of interest (cal BP)`[i]
    xr <- range(c(r2_xrange(g, p), x)); pad <- 0.03 * diff(xr); xr <- fig_xlim(xr + c(-pad, pad))
    plot(NA, xlim = xr, ylim = c(0, max(p) * 1.25), xlab = "", ylab = "", axes = FALSE, xaxs = fig_xs())
    fig_axes(xr, c(0, max(p) * 1.25), y = "none")
    old <- g > x
    if (any(old)) polygon(c(g[old][1], g[old], g[old][sum(old)]), c(0, p[old], 0), col = r2_alpha(fpal(2), 0.45), border = NA)
    yg <- !old
    if (any(yg)) polygon(c(g[yg][1], g[yg], g[yg][sum(yg)]), c(0, p[yg], 0), col = r2_alpha(fpal(1), 0.45), border = NA)
    lines(g, p, col = fcol("edge"), lwd = 0.7); abline(v = x, lwd = 2, col = fcol("fg"))
    fmtext(paste0(R$tab$`Lab ID`[i], "   year of interest ", fmt_num(round(x)), " cal BP (", R$tab$`Year as entered`[i], ")   older: ", formatC(100 * R$tab$`Probability older`[i], format = "f", digits = 1), "%   this year or younger: ",
                 formatC(100 * R$tab$`Probability this year or younger`[i], format = "f", digits = 1), "%"), side = 3, line = 0.1, adj = 0, cex = 0.78, font = 2)
  }, function() flegend("top", horiz = TRUE, bty = "n", cex = 0.8, strip = TRUE, legend = c("older than the year (larger cal BP)", "the year or younger", "year of interest"), fill = c(r2_alpha(fpal(2), 0.45), r2_alpha(fpal(1), 0.45), NA), border = NA, lwd = c(NA, NA, 2), x.intersp = c(0.5, 0.5, 0.5)))
}

draw_span <- function(S, title, strip) {
  r2_frame(length(S), title, strip, function(k) {
    s <- S[[k]]; xr <- r2_xrange(s$d, s$pfull); xr <- range(c(xr, if (!s$known) 0))
    pad <- 0.03 * diff(xr); xr <- xr + c(-pad, pad)
    plot(NA, xlim = xr, ylim = c(0, max(s$pfull) * 1.2), xlab = "", ylab = "", axes = FALSE)
    fig_axes(xr, c(0, max(s$pfull) * 1.2), y = "none", use_age = FALSE)   # span in years: the cal BP age-axis rows do not apply
    neg <- s$d < 0
    if (any(neg)) polygon(c(s$d[neg][1], s$d[neg], s$d[neg][sum(neg)]), c(0, s$pfull[neg], 0), col = r2_alpha(fcol("accent"), 0.35), border = NA)
    pos <- !neg
    if (any(pos)) polygon(c(s$d[pos][1], s$d[pos], s$d[pos][sum(pos)]), c(0, s$pfull[pos], 0), col = r2_alpha(fcol("main"), 0.45), border = NA)
    if (!is.null(s$rg)) segments(s$rg$lo, 0, s$rg$hi, 0, col = fcol("good"), lwd = 5, lend = 1)
    abline(v = 0, lty = 2)
    fmtext(paste0(s$name, "   ", s$lab1, " vs ", s$lab2, "   median span ", fmt_num(round(s$med)), " yr   ", s$txt), side = 3, line = 0.1, adj = 0, cex = 0.78, font = 2)
  }, function() flegend("top", horiz = TRUE, bty = "n", cex = 0.8, strip = TRUE, legend = c("span (years), date 1 older", "date 2 older than date 1", "probability range(s)"), fill = c(r2_alpha(fcol("main"), 0.45), r2_alpha(fcol("accent"), 0.35), NA), border = NA, lwd = c(NA, NA, 4), col = c(NA, NA, fcol("good"))))
}

draw_combine <- function(G, title, strip) {
  r2_frame(length(G), title, strip, function(k) {
    g <- G[[k]]; allP <- cbind(g$P, g$comb %||% 0); xr <- fig_xlim(r2_xrange(g$grid, allP)); mx <- max(g$P, g$comb %||% 0)
    plot(NA, xlim = xr, ylim = c(0, mx * 1.2), xlab = "", ylab = "", axes = FALSE, xaxs = fig_xs())
    fig_axes(xr, c(0, mx * 1.2), y = "none")
    for (j in seq_len(ncol(g$P))) polygon(c(g$grid[1], g$grid, g$grid[length(g$grid)]), c(0, g$P[, j], 0), col = r2_alpha(fcol("mid"), 0.25), border = fcol("mid"), lwd = 0.6)
    if (!is.null(g$comb)) {
      polygon(c(g$grid[1], g$grid, g$grid[length(g$grid)]), c(0, g$comb, 0), col = r2_alpha(if (g$st$ok) fcol("main") else fcol("bad"), 0.5), border = NA)
      if (!is.null(g$rg)) segments(g$rg$lo, 0, g$rg$hi, 0, col = fcol("good"), lwd = 5, lend = 1)
    }
    verdict <- if (is.null(g$comb)) "NO COMMON AGE: the dates share no probable calendar age" else if (g$st$ok) paste0("chi-square p = ", signif(g$st$p, 3), ": consistent") else paste0("chi-square p = ", signif(g$st$p, 3), ": NOT CONSISTENT, combination not justified")
    fmtext(paste0(g$name, "   ", verdict), side = 3, line = 0.1, adj = 0, cex = 0.82, font = 2, col = if (!is.null(g$comb) && g$st$ok) fcol("fg") else fcol("bad"))
  }, function() flegend("top", horiz = TRUE, bty = "n", cex = 0.8, strip = TRUE, legend = c("each date, calibrated", "combined distribution", "probability range(s) of the combined distribution"), fill = c(r2_alpha(fcol("mid"), 0.3), r2_alpha(fcol("main"), 0.5), NA), border = NA, lwd = c(NA, NA, 4), col = c(NA, NA, fcol("good"))))
}

# ---------------------------------------------------------------- guides (draft text)
GUIDE_TOOL_OVERLAP <- c(
  "DRAFT guide: how to read these results (Overlap). This text is a placeholder and will be rewritten and reviewed before release.",
  "Each date is calibrated, and its calibrated distribution is put on a one-year grid. The overlap is found by taking, at every calendar year, the LOWEST probability among the dates and adding these up (the shared area under the curves). It runs from 0% (nothing in common) to 100% (identical distributions).",
  "Overlap_groups gives the overlap of all the dates in a group. Overlap_pairs gives every pair in the group, whether their probability ranges overlap (rice::hpd.overlap) and the common range(s).",
  "A high overlap says the dates could be the same age; it does not prove they are. A low overlap says they probably differ. There is no universal cut-off.",
  "The result depends on the calibration curve, the reservoir offsets and the error model chosen in Settings and per date. Dates that are really different ages (for example two depths in a core) should not be expected to overlap.")
GUIDE_TOOL_OLDYOUNG <- c(
  "DRAFT guide: how to read these results (Older or younger). This text is a placeholder and will be rewritten and reviewed before release.",
  "For each date the tool gives the probability that the true calendar age is OLDER than the year you name, and the probability that it is that year or YOUNGER (the two add to 1). The year is converted to cal BP (years before 1950 C.E.) first; larger cal BP is older.",
  "These come from rice::older and rice::younger applied to the date's calibrated distribution (after the reservoir offset and the curve you chose).",
  "Use it to ask questions such as: how likely is it that this charcoal is older than the 1650 C.E. event? It answers about one date and one year, not about a model.")
GUIDE_TOOL_SPAN <- c(
  "DRAFT guide: how to read these results (Time span). This text is a placeholder and will be rewritten and reviewed before release.",
  "The span is the age of date 1 minus the age of date 2 (cal years): the length of time between two dated events, with the uncertainty of both calibrated dates carried through. It is computed here exactly (no random draws) from the two calibrated distributions on a one-year grid; rice::span gives the same answer by simulation (checked in 3_Validation).",
  "If the Order is 'first row is older', draws in which date 2 would be older are removed (rice's default, positive = TRUE) and the rest are rescaled; the share removed is reported. A large removed share means the stated order conflicts with the dates.",
  "If the Order is 'order unknown', nothing is removed: the span can be negative, and the probabilities that date 1 is older, the same year, or younger are given.",
  "The ranges are the highest-probability ranges of the span. A span is not a duration of an event and is not valid when the two dates are not independent measurements of two real events.")
GUIDE_TOOL_COMBINE <- c(
  "DRAFT guide: how to read these results (Combine as one). This text is a placeholder and will be rewritten and reviewed before release.",
  "Dates that you believe date the SAME short-lived event can be combined by multiplying their calibrated probability distributions (rice::as.one). The combined distribution is narrower than any single date.",
  "Use this with great care. If the dates come from material that formed over a longer time (for example different parts of a tree, bulk sediment, or a layer that accumulated slowly) the product is wrong and tends to be too narrow and too precise: the 'suck-in' effect (Baillie 1991). The tool therefore first runs the Ward and Wilson (1978) chi-square test on the reservoir-corrected 14C ages and always shows the result. A group that fails the test is flagged in red and the combination is not justified; it is still shown so that you can see what happens.",
  "If no calendar age is probable for every date, there is no combined distribution.",
  "Combined distributions are on a one-year grid and are saved in the Combined_distribution sheet.")

# ---------------------------------------------------------------- compute
tools_compute_r2 <- function(tool, prep, S, cs, iss, folder, core, title, log_fun, hooks) {
  switch(tool,
         "Overlap" = tools_compute_overlap(prep, cs, iss, folder, core, title, log_fun, hooks),
         "Older or younger" = tools_compute_oldyoung(prep, cs, iss, folder, core, title, log_fun, hooks),
         "Time span" = tools_compute_span(prep, cs, iss, folder, core, title, log_fun, hooks),
         "Combine as one" = tools_compute_combine(prep, cs, iss, folder, core, title, log_fun, hooks))
}
r2_pct <- function(prob) paste0(round(100 * prob), "%")
r2_ri_common <- function(cs, Dt, n) list(c("Calibration", "Curves used", paste(unique(Dt$curve_used), collapse = ", ")), c("Calibration", "Post-bomb curve", cs$pbname),
  c("Calibration", "Default reservoir offset (yr)", fmt_num(cs$dR)), c("Calibration", "Default reservoir offset SD (yr)", fmt_num(cs$dSD)), c("Calibration", "Interval probability", cs$prob),
  c("Calibration", "Error model", cs$errmodel, "Normal = as CALIB/OxCal/clam; Student-t (a = 3, b = 4) = the heavier-tailed model Bacon uses"),
  c("Calibration", "14C age basis (Settings)", cs$basis, "per-row override in the Age basis column; every correction is in Rows_used"), c("Rows", "Dates", n))
r2_ref <- "cal BP = calendar years before 1950 C.E.; larger cal BP is older. Each date is calibrated with rice, then compared on a one-year grid. Curve, reservoir offset and error model are in Rows_used."

tools_compute_overlap <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  Dt <- prep$Dt; grp <- prep$group; prob <- cs$prob; n <- nrow(Dt)
  log_fun(paste0("Calibrating ", n, " date(s) and measuring overlap in ", length(unique(grp)), " group(s)...\n"))
  cds <- r2_calibrate(Dt, cs, hooks, log_fun, iss)
  G <- list(); rows <- list(); pairs <- list(); nrg <- 0
  for (gname in unique(grp)) {
    ii <- which(grp == gname)
    if (any(vapply(cds[ii], is.null, logical(1)))) { add_warning(iss, paste0("Group '", gname, "': a date could not be calibrated, so the group was skipped.")); next }
    grid <- r2_grid(cds[ii]); P <- vapply(ii, function(i) r2_mass(cds[[i]], grid), numeric(length(grid)))
    ov <- 100 * sum(apply(P, 1, min)); rg <- lapply(ii, function(i) r2_ranges(cds[[i]], prob, hooks)); npair <- 0; nov <- 0
    for (a in seq_along(ii)) for (b in seq_along(ii)) if (a < b) {
      pov <- 100 * sum(pmin(P[, a], P[, b])); hov <- tryCatch((hooks[["hpd_overlap"]] %||% rice::hpd.overlap)(cds[[ii[a]]], cds[[ii[b]]], prob = prob), error = function(e) NA)
      cm <- r2_intersect(rg[[a]], rg[[b]]); mine <- !is.null(cm)
      if (!is.na(hov) && isTRUE(hov) != mine) add_warning(iss, paste0("Group '", gname, "', ", Dt$lab[ii[a]], " and ", Dt$lab[ii[b]], ": rice::hpd.overlap says ", hov, " but the ranges computed here say ", mine, " (a range just touching, or a very small range, can do this)."))
      npair <- npair + 1; if (isTRUE(hov) || (is.na(hov) && mine)) nov <- nov + 1
      pairs[[length(pairs) + 1]] <- data.frame(Group = gname, `Date A` = Dt$lab[ii[a]], `Date B` = Dt$lab[ii[b]], `Overlap (%)` = round(pov, 2),
                                               `Ranges overlap (rice::hpd.overlap)` = if (is.na(hov)) "" else if (isTRUE(hov)) "yes" else "no", `Common range(s) (cal BP)` = r2_range_text(cm), check.names = FALSE, stringsAsFactors = FALSE)
    }
    G[[length(G) + 1]] <- list(name = gname, grid = grid, P = P, labs = Dt$lab[ii], ov = ov)
    rows[[length(rows) + 1]] <- data.frame(Group = gname, Dates = length(ii), `Lab IDs` = paste(Dt$lab[ii], collapse = "; "), `Overlap of all dates (%)` = round(ov, 2), `Pairs` = npair,
                                           `Pairs whose probability ranges overlap` = nov, check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!length(G)) { iss$errors <- c(iss$errors, "No group could be analyzed."); stop("no group could be analyzed") }
  primary <- do.call(rbind, rows); pair_out <- do.call(rbind, pairs)
  names(pair_out)[names(pair_out) == "Ranges overlap (rice::hpd.overlap)"] <- paste0(r2_pct(prob), " ranges overlap (rice::hpd.overlap)")
  strip <- c(r2_ref, "Overlap = sum over years of the lowest probability among the dates (0% to 100%). It says whether the dates could be the same age, not that they are.")
  h <- max(5, 2.2 * length(G) + 2)
  figs <- tools_save_figs(folder, core, "overlap", function() draw_overlap(G, paste0(title, " - overlap of calibrated dates"), strip), 10, h, log_fun, iss)
  log_fun(paste0("Overlap computed for ", length(G), " group(s).\n"))
  used <- r2_used_table(Dt, grp)
  ri <- c(list(c("Method", "Overlap", "sum over calendar years of the minimum probability among the dates (whole-year grid)", "validated against rice::overlap by 3_Validation/validate_tools2.R"),
               c("Method", "Range overlap", paste0(r2_pct(prob), " highest-probability ranges; rice::hpd.overlap"), ""), c("Method", "Groups", length(G))), r2_ri_common(cs, Dt, n))
  list(primary_name = "Overlap_groups", primary = primary, used_name = "Rows_used", used = used, extra = list(Overlap_pairs = pair_out), dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_OVERLAP, csv = list(groups = primary, pairs = pair_out), figs = figs, run_info = ri)
}

tools_compute_oldyoung <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  Dt <- prep$Dt; n <- nrow(Dt); prob <- cs$prob
  log_fun(paste0("Calibrating ", n, " date(s) and finding the probability of being older or younger...\n"))
  cds <- r2_calibrate(Dt, cs, hooks, log_fun, iss)
  po <- py <- rep(NA_real_, n); wm <- rep(NA_real_, n); grids <- masses <- vector("list", n)
  rgt <- rep("", n)
  for (i in seq_len(n)) if (!is.null(cds[[i]])) {
    x <- prep$year_cal[i]
    po[i] <- (hooks[["older"]] %||% rice::older)(x, cds[[i]]); py[i] <- (hooks[["younger"]] %||% rice::younger)(x, cds[[i]])
    grids[[i]] <- r2_grid(list(cds[[i]])); masses[[i]] <- r2_mass(cds[[i]], grids[[i]])
    rgt[i] <- r2_range_text(r2_ranges(cds[[i]], prob, hooks)); wm[i] <- sum(cds[[i]][, 1] * cds[[i]][, 2]) / sum(cds[[i]][, 2])
    if (abs(po[i] + py[i] - 1) > 0.01) add_warning(iss, paste0("Row ", Dt$xl_row[i], " (", Dt$lab[i], "): the probabilities older and younger add to ", round(po[i] + py[i], 4), ", not 1 (probability outside the part of the distribution rice keeps, or a very thin distribution)."))
    if (x < min(cds[[i]][, 1]) || x > max(cds[[i]][, 1])) add_warning(iss, paste0("Row ", Dt$xl_row[i], " (", Dt$lab[i], "): the year of interest (", fmt_num(round(x)), " cal BP) is outside the date's whole calibrated range, so the answer is 0 or 1 for certain."))
  }
  tab <- data.frame(`Sheet row` = Dt$xl_row, `Lab ID` = Dt$lab, `14C age used (14C BP)` = round(Dt$age_used, 2), `Error used (1 sd)` = round(Dt$err_used, 2), Curve = Dt$curve_used,
                    `Year as entered` = paste0(fmt_num(prep$year_in), " ", prep$year_scale), `Year of interest (cal BP)` = round(prep$year_cal, 1),
                    `Probability older` = round(po, 4), `Probability this year or younger` = round(py, 4),
                    `Calibrated range(s) (cal BP)` = rgt, `Weighted mean (cal BP)` = round(wm), check.names = FALSE, stringsAsFactors = FALSE)
  names(tab)[names(tab) == "Calibrated range(s) (cal BP)"] <- paste0(r2_pct(prob), " calibrated range(s) (cal BP)")
  fig_tab <- tab; names(fig_tab)[names(fig_tab) == paste0(r2_pct(prob), " calibrated range(s) (cal BP)")] <- "Ranges"
  R <- list(tab = fig_tab, cds = cds, grid = grids, mass = masses)
  strip <- c(r2_ref, "Older = probability that the true calendar age is older than the year of interest; the other tail is 'that year or younger'. They add to 1.")
  figs <- tools_save_figs(folder, core, "older_younger", function() draw_older_younger(R, paste0(title, " - older or younger than a year"), strip), 10, max(5, 1.8 * n + 2), log_fun, iss)
  log_fun(paste0("Done for ", sum(!is.na(po)), " of ", n, " date(s).\n"))
  used <- r2_used_table(Dt)
  ri <- c(list(c("Method", "Older / younger", "rice::older(x, distribution) and rice::younger(x, distribution) on the calibrated distribution", "younger includes the year itself; older = 1 - younger; validated against a direct sum by 3_Validation/validate_tools2.R")), r2_ri_common(cs, Dt, n))
  list(primary_name = "Older_younger", primary = tab, used_name = "Rows_used", used = used, extra = NULL, dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_OLDYOUNG, csv = list(results = tab), figs = figs, run_info = ri)
}

tools_compute_span <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  Dt <- prep$Dt; grp <- prep$group; prob <- cs$prob; n <- nrow(Dt)
  log_fun(paste0("Calibrating ", n, " date(s) and computing ", length(unique(grp)), " time span(s) (exact, no random draws)...\n"))
  cds <- r2_calibrate(Dt, cs, hooks, log_fun, iss)
  S <- list(); rows <- list(); dists <- list()
  for (gname in unique(grp)) {
    ii <- which(grp == gname); known <- identical(prep$order[[gname]], "first row is older")
    if (any(vapply(cds[ii], is.null, logical(1)))) { add_warning(iss, paste0("Group '", gname, "': a date could not be calibrated, so the span was skipped.")); next }
    g1 <- r2_grid(cds[ii[1]]); g2 <- r2_grid(cds[ii[2]])
    df <- r2_diff(g1, r2_mass(cds[[ii[1]]], g1), g2, r2_mass(cds[[ii[2]]], g2))
    d <- df$d; pf <- df$p; neg <- d < 0
    p_neg <- sum(pf[neg]); p_zero <- sum(pf[d == 0]); p_pos <- sum(pf[d > 0])
    keep <- if (known) !neg else rep(TRUE, length(d))
    if (known && sum(pf[keep]) <= 0) { add_warning(iss, paste0("Group '", gname, "': date 2 is certainly older than date 1, so there is no span consistent with 'first row is older'.")); next }
    pk <- pf; if (known) { pk[neg] <- 0; pk <- pk / sum(pk) }
    cmf <- cumsum(pk); med <- d[which(cmf >= 0.5)[1]]; mn <- sum(d * pk)
    nz <- which(pk > 0); sel <- seq(min(nz), max(nz))
    rg <- r2_ranges(cbind(d[sel], pk[sel]), prob, hooks)
    if (known && p_neg > 0.05) add_warning(iss, paste0("Group '", gname, "': ", round(100 * p_neg, 1), "% of the probability says date 2 is OLDER than date 1, which conflicts with the order you gave (these cases were removed). Check the order and the dates."))
    txt <- if (known) paste0("removed (date 2 older): ", formatC(100 * p_neg, format = "f", digits = 1), "%") else paste0("P(date 1 older) ", formatC(100 * p_pos, format = "f", digits = 1), "%, P(date 2 older) ", formatC(100 * p_neg, format = "f", digits = 1), "%")
    S[[length(S) + 1]] <- list(name = gname, d = d, pfull = pk, known = known, rg = rg, med = med, lab1 = Dt$lab[ii[1]], lab2 = Dt$lab[ii[2]], txt = txt)
    rows[[length(rows) + 1]] <- data.frame(Group = gname, `Date 1 (first row)` = Dt$lab[ii[1]], `Date 2 (second row)` = Dt$lab[ii[2]], `Order assumption` = prep$order[[gname]],
                                           `Median span (yr)` = round(med, 1), `Mean span (yr)` = round(mn, 1), `Span range(s) (yr)` = r2_range_text(rg), `Share removed: date 2 older than date 1 (%)` = if (known) round(100 * p_neg, 2) else NA_real_,
                                           `P(date 1 older than date 2)` = round(p_pos, 4), `P(same calendar year)` = round(p_zero, 4), `P(date 1 younger than date 2)` = round(p_neg, 4), check.names = FALSE, stringsAsFactors = FALSE)
    names(rows[[length(rows)]])[7] <- paste0(r2_pct(prob), " span range(s) (yr)")
    dd <- d[sel]; pp <- pk[sel]; ok <- pp > 1e-9
    dists[[length(dists) + 1]] <- data.frame(Group = gname, `Span (years)` = dd[ok], Probability = signif(pp[ok], 6), check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!length(S)) { iss$errors <- c(iss$errors, "No span could be computed."); stop("no span could be computed") }
  primary <- do.call(rbind, rows); dist_out <- do.call(rbind, dists)
  strip <- c(r2_ref, "Span = age of date 1 minus age of date 2 (years), exact on a one-year grid. 'First row is older' removes the cases where date 2 is older; 'order unknown' keeps all.")
  figs <- tools_save_figs(folder, core, "time_span", function() draw_span(S, paste0(title, " - time span between two dates"), strip), 10, max(5, 2 * length(S) + 2), log_fun, iss)
  log_fun(paste0("Time span computed for ", length(S), " group(s).\n"))
  used <- r2_used_table(Dt, grp)
  ri <- c(list(c("Method", "Time span", "age of date 1 minus age of date 2 from the two calibrated distributions on a one-year grid (exact discrete convolution)", "rice::span estimates the same thing by simulation; compared in 3_Validation/validate_tools2.R"),
               c("Method", "Order", paste(unique(unlist(prep$order)), collapse = "; "), "'first row is older' removes negative spans (rice positive = TRUE); 'order unknown' keeps them"), c("Method", "Groups", length(S))), r2_ri_common(cs, Dt, n))
  list(primary_name = "Time_span", primary = primary, used_name = "Rows_used", used = used, extra = list(Span_distribution = dist_out), dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_SPAN, csv = list(results = primary, distribution = dist_out), figs = figs, run_info = ri)
}

tools_compute_combine <- function(prep, cs, iss, folder, core, title, log_fun, hooks) {
  Dt <- prep$Dt; grp <- prep$group; prob <- cs$prob; thr <- prep$threshold; n <- nrow(Dt)
  log_fun(paste0("Calibrating ", n, " date(s), testing and combining ", length(unique(grp)), " group(s)...\n"))
  cds <- r2_calibrate(Dt, cs, hooks, log_fun, iss)
  G <- list(); rows <- list(); dist_cols <- list(); nbad <- 0; nnone <- 0
  for (gname in unique(grp)) {
    ii <- which(grp == gname)
    if (any(vapply(cds[ii], is.null, logical(1)))) { add_warning(iss, paste0("Group '", gname, "': a date could not be calibrated, so the group was skipped.")); next }
    ya <- Dt$age_used[ii] - Dt$dR_used[ii]; ye <- sqrt(Dt$err_used[ii]^2 + Dt$dSD_used[ii]^2)
    st <- pool_stats(ya, ye, thr)
    if (length(unique(Dt$curve_used[ii])) > 1) add_warning(iss, paste0("Group '", gname, "': the dates use different calibration curves (", paste(unique(Dt$curve_used[ii]), collapse = ", "), "); the chi-square test compares 14C ages and is only a rough guide here."))
    grid <- r2_grid(cds[ii]); P <- vapply(ii, function(i) r2_mass(cds[[i]], grid), numeric(length(grid)))
    comb <- rep(1, length(grid)); for (j in seq_len(ncol(P))) { comb <- comb * P[, j]; s <- sum(comb); if (s > 0) comb <- comb / s else break }
    none <- !(sum(comb) > 0)    # decided on the exact grid product: no year is probable for every date
    method <- "own grid product"
    if (!none) {
      # the combined curve itself comes from rice::as.one (the tool Blaauw provides); it is used whenever as.one can honor the settings
      same_curve <- length(unique(Dt$curve_used[ii])) == 1
      if (!same_curve || !isTRUE(cs$normal)) {
        add_warning(iss, paste0("Group '", gname, "': rice::as.one cannot be used for ", if (!same_curve) "dates on different calibration curves" else "the t-distribution error model",
                                " (it always uses one curve and the normal model), so the exact product of the calibrated distributions was used for this group instead."))
      } else {
        ao <- tryCatch(r2_as_one(Dt, ii, cs, hooks), error = function(e) { add_warning(iss, paste0("Group '", gname, "': rice::as.one failed (", conditionMessage(e), "), so the exact product of the calibrated distributions was used instead.")); NULL })
        if (!is.null(ao)) {
          lo <- floor(min(grid[1], ao[1, 1])); hi <- ceiling(max(grid[length(grid)], ao[nrow(ao), 1])); grid2 <- seq(lo, hi, by = 1)
          P <- vapply(ii, function(i) r2_mass(cds[[i]], grid2), numeric(length(grid2)))
          comb <- r2_mass(ao, grid2); grid <- grid2; method <- "rice::as.one"
        }
      }
    }
    if (!st$ok) { nbad <- nbad + 1; add_warning(iss, paste0("Group '", gname, "': chi-square ", round(st$chi, 2), " on ", st$df, " degree(s) of freedom, p = ", signif(st$p, 3), " (threshold ", thr, "). The dates are not consistent with one event: the combination is NOT justified (suck-in effect). It is shown only for inspection.")) }
    if (none) { nnone <- nnone + 1; add_warning(iss, paste0("Group '", gname, "': no calendar age is probable for all the dates, so there is no combined distribution.")) ; comb <- NULL }
    rg <- NULL; cmean <- cmed <- cmode <- NA_real_
    if (!is.null(comb)) {
      nz <- which(comb > 0); sel <- seq(min(nz), max(nz)); rg <- r2_ranges(cbind(grid[sel], comb[sel]), prob, hooks)
      cmean <- sum(grid * comb); cmed <- grid[which(cumsum(comb) >= 0.5)[1]]; cmode <- grid[which.max(comb)]
      dist_cols[[length(dist_cols) + 1]] <- list(name = paste0("Combined: ", gname), grid = grid, v = comb)
    }
    for (j in seq_along(ii)) dist_cols[[length(dist_cols) + 1]] <- list(name = Dt$lab[ii[j]], grid = grid, v = P[, j])
    G[[length(G) + 1]] <- list(name = gname, grid = grid, P = P, comb = comb, rg = rg, st = st)
    rows[[length(rows) + 1]] <- data.frame(Group = gname, Dates = length(ii), `Lab IDs` = paste(Dt$lab[ii], collapse = "; "), `Chi-square` = round(st$chi, 3), `Degrees of freedom` = st$df, `p-value` = signif(st$p, 4), Threshold = thr,
                                           Verdict = if (st$ok) "consistent with one event (test passed; see the guide for what the test cannot show)" else paste0("NOT consistent (p < ", thr, "): combination not justified"),
                                           `Combined range(s) (cal BP)` = if (is.null(rg)) "" else r2_range_text(rg), `Combined weighted mean (cal BP)` = round(cmean), `Combined median (cal BP)` = round(cmed), `Combined most probable year (cal BP)` = round(cmode),
                                           `Weighted mean as C.E./B.C.E.` = if (is.na(cmean)) "" else cal_bp_label(cmean), `Combined curve from` = if (none) "(no common age)" else method, check.names = FALSE, stringsAsFactors = FALSE)
    names(rows[[length(rows)]])[9] <- paste0("Combined ", r2_pct(prob), " range(s) (cal BP)")
  }
  if (!length(G)) { iss$errors <- c(iss$errors, "No group could be combined."); stop("no group could be combined") }
  primary <- do.call(rbind, rows)
  lo <- min(vapply(dist_cols, function(z) min(z$grid), numeric(1))); hi <- max(vapply(dist_cols, function(z) max(z$grid), numeric(1))); gg <- seq(lo, hi, by = 1)
  dist_out <- data.frame(`Age (cal BP)` = gg, check.names = FALSE)
  for (z in dist_cols) { v <- rep(0, length(gg)); v[match(z$grid, gg)] <- z$v; dist_out[[z$name]] <- signif(v, 6) }
  dist_out[["C.E./B.C.E."]] <- cal_bp_label(gg)
  strip <- c(r2_ref, "Combined = product of the calibrated distributions (rice::as.one), rescaled to sum to 1. Valid only for dates of ONE short-lived event; otherwise it is too narrow (suck-in effect, Baillie 1991).",
             paste0("The chi-square test (Ward and Wilson 1978) uses the reservoir-corrected 14C ages; a failed group is red. Threshold p = ", thr, "."))
  figs <- tools_save_figs(folder, core, "combine", function() draw_combine(G, paste0(title, " - dates combined as one event"), strip), 10, max(5, 2.2 * length(G) + 2), log_fun, iss)
  log_fun(paste0(length(G), " group(s); ", nbad, " failed the chi-square test; ", nnone, " had no common age.\n"))
  used <- r2_used_table(Dt, grp)
  ri <- c(list(c("Method", "Combination", "combined curve from rice::as.one (product of the calibrated probabilities, one-year steps), rescaled to sum to 1; where as.one cannot be used (different curves, t model) the exact product on a one-year grid", "as.one pads each date's edges and uses its own calibration, so it differs slightly from the exact product; see 3_Validation/validate_tools2.R"),
               c("Method", "No common age test", "exact product of the calibrated distributions on a one-year grid; if it is zero everywhere the group is reported as having no common age", "rice::as.one would still return a curve here"),
               c("Method", "Consistency test", "chi-square on reservoir-corrected 14C ages (Ward and Wilson 1978); weights 1/(error^2 + offset SD^2)", "a test of consistency, not proof that the dates are one event"),
               c("Method", "Threshold (p-value)", thr, paste0("source: ", prep$thr_src)), c("Method", "Groups", length(G)), c("Method", "Groups failing the test", nbad), c("Method", "Groups with no common age", nnone)), r2_ri_common(cs, Dt, n))
  list(primary_name = "Combined", primary = primary, used_name = "Rows_used", used = used, extra = list(Combined_distribution = dist_out), dsum = NULL, dsum_notes = NULL,
       guide = GUIDE_TOOL_COMBINE, csv = list(results = primary), figs = figs, run_info = ri)
}
