# GUIsmores - environment check (Phase 0)
# Run by 0_CHECK_R.bat. Writes a plain-text report next to this script.
# It does NOT change anything outside your personal R library folder and a temp folder.

args <- commandArgs(trailingOnly = TRUE)
here <- if (length(args) >= 1 && nzchar(args[1])) normalizePath(args[1], winslash = "/", mustWork = FALSE) else getwd()
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
report_file <- file.path(here, paste0("check_report_", stamp, ".txt"))

say <- function(...) {
  txt <- paste0(..., collapse = "")
  cat(txt, "\n", sep = "")
  try(cat(txt, "\n", sep = "", file = report_file, append = TRUE), silent = TRUE)
}
hdr <- function(x) say("\n==== ", x, " ====")

# keep plots out of the way
try(grDevices::pdf(NULL), silent = TRUE)

hdr("1. Basics")
say("Report time: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))
say("R version: ", R.version.string)
say("Platform: ", R.version$platform)
say("OS: ", paste(Sys.info()[c("sysname", "release", "machine")], collapse = " "))
say("R home: ", R.home())
say("Script folder: ", here)
say("Windows user name has a space: ", grepl(" ", Sys.getenv("USERNAME")))
say("Folder path has a space: ", grepl(" ", here))

hdr("2. Library folders")
user_lib <- Sys.getenv("R_LIBS_USER")
if (!nzchar(user_lib)) user_lib <- file.path(Sys.getenv("USERPROFILE", unset = path.expand("~")), "R", "library")
user_lib <- gsub("\\\\", "/", user_lib)
dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(user_lib, .libPaths()))
say("Personal library: ", user_lib, "  (exists: ", dir.exists(user_lib), ", writable: ", file.access(user_lib, 2) == 0, ")")
for (p in .libPaths()) say("  libPath: ", p, "  (writable: ", file.access(p, 2) == 0, ")")

hdr("3. Compiler tools (informational; the goal is to NOT need them)")
for (tool in c("make", "gcc", "g++", "gfortran")) {
  w <- Sys.which(tool)
  say(sprintf("  %-9s %s", tool, if (nzchar(w)) w else "not found"))
}

hdr("4. Can R reach CRAN?")
repos <- c(CRAN = "https://cloud.r-project.org")
options(repos = repos, install.packages.compile.from.source = "never")
avail <- tryCatch(available.packages(repos = repos, type = if (.Platform$OS.type == "windows" || Sys.info()[["sysname"]] == "Darwin") "binary" else "source"),
                  error = function(e) e, warning = function(w) w)
cran_ok <- is.matrix(avail) && nrow(avail) > 0
if (cran_ok) {
  say("CRAN reachable: yes (", nrow(avail), " packages listed for this R version)")
} else {
  say("CRAN reachable: NO or no binaries listed. Message: ", conditionMessage(avail))
}

hdr("5. Packages (installing missing ones as BINARIES only, no compiling)")
pkgs <- c("rintcal", "rice", "clam", "rbacon", "rplum", "coffee", "data.table", "coda", "Rcpp")
bin_type <- if (.Platform$OS.type == "windows" || Sys.info()[["sysname"]] == "Darwin") "binary" else "source"
status <- data.frame(package = pkgs, before = NA_character_, after = NA_character_, note = "", stringsAsFactors = FALSE)
get_ver <- function(p) {
  v <- tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
  v
}
for (i in seq_along(pkgs)) status$before[i] <- get_ver(pkgs[i])
todo <- pkgs[is.na(status$before)]
if (length(todo) && cran_ok) {
  say("Installing: ", paste(todo, collapse = ", "))
  for (p in todo) {
    msgs <- character()
    withCallingHandlers(
      tryCatch(utils::install.packages(p, lib = user_lib, repos = repos, type = bin_type, dependencies = NA, quiet = TRUE),
               error = function(e) msgs <<- c(msgs, paste("ERROR:", conditionMessage(e)))),
      warning = function(w) { msgs <<- c(msgs, paste("WARNING:", conditionMessage(w))); invokeRestart("muffleWarning") })
    status$note[status$package == p] <- paste(unique(msgs), collapse = " | ")
  }
} else if (length(todo)) {
  say("Skipping installs: CRAN not reachable.")
}
for (i in seq_along(pkgs)) status$after[i] <- get_ver(pkgs[i])
for (i in seq_len(nrow(status))) {
  say(sprintf("  %-11s before: %-8s after: %-8s %s", status$package[i],
              ifelse(is.na(status$before[i]), "-", status$before[i]),
              ifelse(is.na(status$after[i]), "MISSING", status$after[i]),
              substr(status$note[i], 1, 300)))
}

hdr("6. Does each package load?")
for (p in pkgs) {
  ok <- tryCatch({ suppressPackageStartupMessages(loadNamespace(p)); TRUE }, error = function(e) conditionMessage(e))
  say(sprintf("  %-11s %s", p, if (isTRUE(ok)) "loads OK" else paste("FAILS:", substr(ok, 1, 300))))
}

hdr("6b. Your versions compared with the versions GUIsmores was tested with")
tested <- c(rintcal = "1.4.2", rice = "2.3.0", clam = "2.6.3", rbacon = "4.0.1", rplum = "1.0.0", coffee = "0.4.3")
say(sprintf("  %-11s tested: %-8s yours: %s", "R", "4.6.0", paste(R.version$major, R.version$minor, sep = ".")))
any_diff <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".") != "4.6"
for (p in names(tested)) {
  mine <- get_ver(p)
  same <- !is.na(mine) && identical(mine, tested[[p]])
  if (!same) any_diff <- TRUE
  say(sprintf("  %-11s tested: %-8s yours: %-8s %s", p, tested[[p]], ifelse(is.na(mine), "MISSING", mine), if (same) "same" else "DIFFERENT"))
}
if (any_diff) {
  say("  A different version is not a problem by itself: newer versions usually work. If a run fails or looks odd, send this report to the person")
  say("  who is helping you. Do not update R or the packages in the middle of a project (see QUICKSTART.txt, 'Keeping R and the packages steady').")
} else {
  say("  Everything matches the tested versions.")
}
say("  Your packages live in: ", user_lib)
say("  (This folder belongs to R ", R.version$major, ".", strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], ". A different R 'minor' version, for example 4.7, starts with an empty library, so run this check again after installing it.)")

hdr("7. Small test runs (non-interactive, in a temp folder)")
tmp <- file.path(tempdir(), "rgui_test")
dir.create(tmp, showWarnings = FALSE, recursive = TRUE)
cores <- file.path(tmp, "Cores")
dir.create(cores, showWarnings = FALSE)
run_test <- function(label, needs, expr) {
  t0 <- Sys.time()
  res <- if (!all(vapply(needs, requireNamespace, logical(1), quietly = TRUE))) {
    paste("SKIPPED: needs", paste(needs, collapse = ", "))
  } else {
    tryCatch({ force(expr); "OK" }, error = function(e) paste("FAILED:", substr(conditionMessage(e), 1, 400)))
  }
  say(sprintf("  %-34s %s  (%.1f s)", label, res, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

run_test("rice: calibrate one date", "rice", {
  x <- rice::calibrate(2450, 50, draw = FALSE)
  stopifnot(!is.null(x))
})

run_test("clam: bundled 'Example' core", "clam", {
  src <- system.file("extdata", "Example", package = "clam")
  stopifnot(nzchar(src))
  file.copy(src, cores, recursive = TRUE)
  clam::clam("Example", coredir = cores, ask = FALSE, plotpdf = FALSE, plotpng = FALSE)
})

run_test("Bacon: bundled MSB2K, short run", "rbacon", {
  src <- system.file("extdata", "Cores", "MSB2K", package = "rbacon")
  stopifnot(nzchar(src))
  file.copy(src, cores, recursive = TRUE)
  rbacon::Bacon("MSB2K", coredir = cores, thick = 5, ssize = 1000, ask = FALSE, suggest = FALSE,
                plot.pdf = FALSE, verbose = FALSE)
})
say("  (rplum and coffee are only load-tested for now; their run tests come later.)")

hdr("8. Summary")
missing <- status$package[is.na(status$after)]
if (length(missing) == 0) {
  say("All packages present. If anything above says FAILED, SKIPPED or FAILS, send the report file to the person who is helping you.")
} else {
  say("Missing packages: ", paste(missing, collapse = ", "), ". Send the report file to the person who is helping you.")
}
say("Report saved to: ", report_file)
say("Session info follows (for troubleshooting).")
try(say(paste(capture.output(sessionInfo()), collapse = "\n")), silent = TRUE)
