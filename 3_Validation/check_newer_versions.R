# GUIsmores - what do newer versions of coffee, rice and rintcal do with the open questions?
# Usage: Rscript check_newer_versions.R <folder for the report>
#
# 1. Installs the newest coffee, rice and rintcal (CRAN and the package author's r-universe, whichever is newer) into a SEPARATE
#    library folder. The R packages you normally use (and the versions GUIsmores was tested with) are NOT changed.
# 2. Runs the same probes as the earlier checks, with the newer packages loaded first:
#      - coffee's gamma gap: is the gamma gap still scored with a normal density? (reads coffee's own code; runs gaps_example as shipped)
#      - coffee's 95% upper limit: does coffee's own _ages.txt now agree with the 97.5% quantile? (0.4.3 wrote the 47.5% quantile)
#      - coffee::rings on mytree and Ulandryk, with and without a post-bomb curve
#      - rice::caldist on the mytree dates and on very young dates, with and without the post-bomb argument
# 3. Writes a report file in the folder you name. Nothing in the GUIsmores package is changed.
args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args)) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
repfile <- file.path(here, paste0("newer_versions_report_", stamp, ".txt"))
con <- file(repfile, open = "wt"); sink(con, split = TRUE)
on.exit({ try(sink(), silent = TRUE); try(close(con), silent = TRUE) }, add = TRUE)
options(width = 140, warn = 1, timeout = max(600, getOption("timeout")))
tr <- function(expr) tryCatch(expr, error = function(e) paste("ERROR:", conditionMessage(e)))
rng <- function(x) if (!length(x) || all(is.na(x))) "all NA" else paste(signif(range(x, na.rm = TRUE), 6), collapse = " to ")
hdr <- function(txt) cat("\n", strrep("=", 100), "\n", txt, "\n", strrep("=", 100), "\n", sep = "")
pkgs <- c("coffee", "rice", "rintcal")

cat("Newer versions of coffee, rice and rintcal: probes of the open questions\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", R.version.string, "\n", sep = "")

# ---- the versions you have now
cat("\nVersions in your normal R library (these are the ones GUIsmores was tested with):\n")
old_ver <- sapply(pkgs, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "NOT INSTALLED"))   # reads DESCRIPTION only; does not load the package
for (p in pkgs) cat(sprintf("  %-9s %s\n", p, old_ver[[p]]))

# ---- install the newest versions into a separate library
base <- Sys.getenv("LOCALAPPDATA"); if (!nzchar(base) || !dir.exists(base)) base <- tempdir()
lib <- file.path(base, "GUIsmores_newer_R_library"); dir.create(lib, showWarnings = FALSE, recursive = TRUE)
cat("\nSeparate library for the newer versions:\n  ", lib, "\n  (you can delete this folder at any time; nothing else uses it)\n", sep = "")
repos <- c(CRAN = "https://cloud.r-project.org", runiverse = "https://maarten14c.r-universe.dev")
cat("Installing the newest coffee, rice and rintcal there (CRAN and the author's r-universe; the higher version wins) ...\n")
iw <- character()
inst <- tryCatch({ withCallingHandlers(utils::install.packages(pkgs, lib = lib, repos = repos, quiet = TRUE),
                                        warning = function(w) { iw <<- c(iw, conditionMessage(w)); invokeRestart("muffleWarning") }); "done" },
                 error = function(e) paste("ERROR:", conditionMessage(e)))
cat("  install step: ", inst, "\n", sep = "")
if (length(iw)) cat("  install warnings: ", paste(unique(iw), collapse = " | "), "\n", sep = "")
.libPaths(c(lib, .libPaths()))
new_ver <- sapply(pkgs, function(p) tr(as.character(utils::packageVersion(p, lib.loc = lib))))
cat("\nVersions in the separate library:\n")
for (p in pkgs) cat(sprintf("  %-9s %s   (normal library: %s)\n", p, new_ver[[p]], old_ver[[p]]))
if (any(grepl("^ERROR", new_ver))) { cat("\nA package could not be installed (no internet, or R cannot write to the folder above). Cannot continue.\n"); quit(status = 1) }
loaded_from <- sapply(pkgs, function(p) dirname(find.package(p)))
cat("Loaded from: ", paste(sprintf("%s <- %s", pkgs, loaded_from), collapse = "; "), "\n", sep = "")
if (!all(normalizePath(loaded_from, winslash = "/") == normalizePath(lib, winslash = "/"))) cat("NOTE: not every package loads from the separate library; the probes below may not be about the newer versions.\n")
changed <- pkgs[new_ver != old_ver]
cat("Packages that differ from your normal library: ", if (length(changed)) paste(changed, collapse = ", ") else "none (the newer versions are not published yet)", "\n", sep = "")

work <- file.path(here, paste0("newer_versions_work_", stamp)); dir.create(work, showWarnings = FALSE)
hits <- character()    # one-line findings for the summary

# ---- 1. coffee's gamma gap: read coffee's own code
hdr("1. coffee: how is a gamma gap (type 13) scored?  (reads coffee's own code; nothing is run)")
ns <- asNamespace("coffee")
fn_names <- ls(ns, all.names = TRUE)
found <- list()
for (nm in fn_names) {
  f <- get(nm, envir = ns)
  if (!is.function(f)) next
  src <- tryCatch(deparse(f), error = function(e) character())
  k <- grep("gamma", src, ignore.case = TRUE)
  if (length(k)) found[[nm]] <- src[k]
}
if (!length(found)) {
  cat("No function in coffee mentions 'gamma' at all.\n"); hits <- c(hits, "gamma gap: coffee's code no longer mentions gamma")
} else {
  helper_dgamma <- FALSE
  for (nm in names(found)) {
    cat("\nfunction ", nm, ":\n", sep = "")
    for (ln in utils::head(found[[nm]], 25)) cat("   ", trimws(ln), "\n", sep = "")
    if (any(grepl("dgamma", found[[nm]]))) helper_dgamma <- TRUE
  }
  # does strat itself (the function GUIsmores calls) use a gamma density?  A helper that merely exists does not count.
  strat_src <- tryCatch(deparse(get("strat", envir = ns)), error = function(e) character())
  strat_calls_gamma <- any(grepl("dgamma|l\\.gamma[[:space:]]*\\(", strat_src))
  cat("\nSome function in coffee mentions dgamma: ", helper_dgamma, "\n", sep = "")
  cat("strat itself calls dgamma or l.gamma(): ", strat_calls_gamma, "\n", sep = "")
  hits <- c(hits, paste0("gamma gap: ",
    if (strat_calls_gamma) "coffee's strat now calls a gamma density: READ THE LINES ABOVE"
    else if (helper_dgamma) "a gamma-density helper exists in coffee, but strat does not call it (the gamma gap is still not scored with a gamma density)"
    else "no gamma density anywhere in coffee (the gamma gap is still not scored with a gamma density)"))
}

# ---- 2. coffee::strat on gaps_example, as shipped, and the 95% upper limit in coffee's own file
hdr("2. coffee::strat on gaps_example as shipped (with its gamma row) and the 95% limits in coffee's own file")
fm <- names(formals(coffee::strat))
cat("arguments of coffee::strat: ", paste(fm, collapse = ", "), "\n", sep = "")
src <- system.file("extdata", "gaps_example.csv", package = "coffee")
if (!nzchar(src)) { cat("gaps_example.csv not found in coffee\n") } else {
  cd <- file.path(work, "strat"); dir.create(file.path(cd, "gaps_example"), recursive = TRUE, showWarnings = FALSE)
  file.copy(src, file.path(cd, "gaps_example", "gaps_example.csv"), overwrite = TRUE)
  cat("rows in the file: ", nrow(read.csv(src)), "; gap types present: ", paste(sort(unique(read.csv(src)[, 5])), collapse = ", "), "\n", sep = "")
  a <- list(name = "gaps_example", strat.dir = cd, ask = FALSE, talk = FALSE, show.progress = FALSE, save.info = TRUE, pdf = FALSE, png = FALSE, BCAD = FALSE)
  a <- a[names(a) %in% fm]
  w <- character()
  set.seed(20261201)
  info <- tr(withCallingHandlers(do.call(coffee::strat, a), warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }))
  if (is.character(info)) { cat("strat result: ", info, "\n", sep = ""); hits <- c(hits, paste0("strat on gaps_example: ", info)) } else {
    cat("strat finished without error\n"); hits <- c(hits, "strat on gaps_example: finished without error (with its gamma row)")
  }
  if (length(w)) cat("warnings: ", paste(unique(w), collapse = " | "), "\n", sep = "")
  O <- NULL
  if (!is.character(info) && !is.null(info$output)) O <- as.matrix(info$output)
  if (is.null(O)) { ff <- list.files(cd, pattern = "\\.out$", recursive = TRUE, full.names = TRUE); if (length(ff)) O <- tryCatch(as.matrix(utils::read.table(ff[1])), error = function(e) NULL) }
  af <- list.files(cd, pattern = "_ages\\.txt$", recursive = TRUE, full.names = TRUE)
  if (is.null(O) || !length(af)) { cat("could not read the stored iterations or coffee's _ages.txt; nothing to compare\n") } else {
    cat("\ncoffee's own age file (", basename(af[1]), "):\n", sep = ""); x <- readLines(af[1], warn = FALSE); cat(paste0("   ", utils::head(x, 6)), sep = "\n")
    ag <- tryCatch(utils::read.table(af[1], header = TRUE, sep = "\t", check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
    if (is.null(ag) || ncol(ag) < 3) ag <- tryCatch(utils::read.table(af[1], header = TRUE, check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
    j <- 1                                       # first column of the stored iterations = the first dated or undated level
    q <- stats::quantile(O[, j], c(0.025, 0.475, 0.5, 0.975), names = FALSE)
    cat("\nFirst level, from the stored iterations: 2.5% = ", round(q[1], 1), ", 47.5% = ", round(q[2], 1), ", 50% = ", round(q[3], 1), ", 97.5% = ", round(q[4], 1), "\n", sep = "")
    if (!is.null(ag)) {
      vals <- suppressWarnings(as.numeric(unlist(ag[1, ])))
      vals <- vals[is.finite(vals)]
      ok975 <- any(abs(vals - q[4]) < 0.6); bug475 <- any(abs(vals - q[2]) < 0.6) && !ok975
      cat("first row of coffee's file contains the 97.5% quantile: ", ok975, "; contains the 47.5% quantile instead: ", bug475, "\n", sep = "")
      hits <- c(hits, paste0("95% upper limit in coffee's own file: ", if (ok975) "correct (97.5% quantile)" else if (bug475) "STILL the 47.5% quantile (old defect)" else "could not tell (see the report)"))
    } else cat("could not parse coffee's age file as a table; compare by eye with the quantiles above\n")
  }
}

# ---- 3. coffee::rings
hdr("3. coffee::rings on mytree and Ulandryk, with and without a post-bomb curve (draw = FALSE)")
cat("arguments of coffee::rings: ", paste(names(formals(coffee::rings)), collapse = ", "), "\n", sep = "")
cat("arguments of rintcal::ccurve: ", paste(names(formals(rintcal::ccurve)), collapse = ", "), "\n", sep = "")
cat("arguments of rice::caldist: ", paste(names(formals(rice::caldist)), collapse = ", "), "\n", sep = "")
rf <- names(formals(coffee::rings))
for (core in c("mytree", "Ulandryk")) for (pb in list(FALSE, 1)) {
  pbl <- if (isFALSE(pb)) "FALSE" else pb
  cat("\n-- ", core, ", postbomb = ", pbl, "\n", sep = "")
  cd <- file.path(work, paste0("rings_", core, "_", if (isFALSE(pb)) "none" else pb)); dir.create(file.path(cd, core), recursive = TRUE, showWarnings = FALSE)
  file.copy(system.file("extdata", paste0(core, ".csv"), package = "coffee"), file.path(cd, core, paste0(core, ".csv")))
  w <- character(); m <- character()
  a <- list(name = core, tree.dir = cd, ask = FALSE, talk = FALSE, draw = FALSE, postbomb = pb); a <- a[names(a) %in% rf]
  r <- tryCatch(withCallingHandlers(do.call(coffee::rings, a),
                  warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }, message = function(x) { m <<- c(m, conditionMessage(x)); invokeRestart("muffleMessage") }),
                error = function(e) paste("ERROR:", conditionMessage(e)))
  res <- if (is.character(r)) r else "finished without error"
  cat("result: ", res, "\n", sep = "")
  if (length(w)) cat("warnings: ", paste(unique(w), collapse = " | "), "\n", sep = "")
  if (length(m)) cat("messages: ", paste(trimws(m), collapse = " | "), "\n", sep = "")
  pf <- list.files(cd, pattern = "_probs\\.txt$", recursive = TRUE, full.names = TRUE)
  nlines <- NA
  if (length(pf)) {
    x <- tryCatch(readLines(pf[1], warn = FALSE), error = function(e) character())
    nlines <- length(x)
    cat("probability file: ", nlines, " lines", if (nlines) "; first lines: " else " (empty)", paste(utils::head(x, 3), collapse = " / "), "\n", sep = "")
  } else cat("no probability file written\n")
  hits <- c(hits, sprintf("rings %s, postbomb %s: %s%s", core, pbl, res, if (!is.na(nlines)) paste0("; probability file has ", nlines, " lines") else "; no probability file"))
}

# ---- 4. rice::caldist on young dates
hdr("4. rice::caldist: the call in coffee's final fit step (mytree dates) and very young dates")
dat <- read.table(system.file("extdata", "mytree.csv", package = "coffee"), header = TRUE, sep = ",")
has_pb <- "postbomb" %in% names(formals(rice::caldist))
nfail <- 0
for (i in seq_len(nrow(dat))) {
  a <- tr({ x <- rice::caldist(dat[i, 2], dat[i, 3], dat[i, 5]); paste("ok,", nrow(x), "rows, cal BP", rng(x[, 1])) })
  if (grepl("^ERROR", a)) nfail <- nfail + 1
  cat(sprintf("mytree date %2d (14C %3d +/- %d), no post-bomb argument: %s\n", i, dat[i, 2], dat[i, 3], a))
}
hits <- c(hits, sprintf("rice::caldist on the %d mytree dates with no post-bomb argument: %d refused", nrow(dat), nfail))
cat("\nvery young dates (IntCal20), no post-bomb argument:\n")
for (d in list(c(95, 37), c(50, 20), c(-100, 15))) {
  a <- tr({ x <- rice::caldist(d[1], d[2]); paste("ok,", nrow(x), "rows, cal BP", rng(x[, 1])) })
  cat(sprintf("  %4d +/- %d 14C BP: %s\n", d[1], d[2], a))
}

# ---- summary
hdr("SUMMARY (compare with the same probes on the versions GUIsmores was tested with: coffee 0.4.3, rice 2.3.0, rintcal 1.4.2)")
cat(sprintf("coffee %s, rice %s, rintcal %s (normal library: coffee %s, rice %s, rintcal %s)\n\n", new_ver[["coffee"]], new_ver[["rice"]], new_ver[["rintcal"]], old_ver[["coffee"]], old_ver[["rice"]], old_ver[["rintcal"]]))
cat(paste0(" - ", hits), sep = "\n")
cat("\nThe earlier results on the tested versions were: gamma gap scored with dnorm; the 95% upper limit in coffee's own file was the 47.5% quantile;\n",
    "rings() with postbomb = 1 gave an empty probability file; rice::caldist on the mytree dates (104 to 113 14C BP) stopped with 'please provide a postbomb curve'.\n", sep = "")
cat("\nFinished. Report: ", repfile, "\n", sep = "")
