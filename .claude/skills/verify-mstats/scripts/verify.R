# Verify mStats the way a user meets it: build, install, test, use, check.
# Usage (from the repository root):
#   Rscript .claude/skills/verify-mstats/scripts/verify.R [quick|full]
# quick = doctor, build, install, test, drive. full (default) adds R CMD check.
# Evidence is written to .verify/<timestamp>/. Exit status 1 on any failure.

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[[1]] else "full"
if (!mode %in% c("quick", "full")) stop("mode must be 'quick' or 'full'")

root <- normalizePath(getwd(), winslash = "/")
skill <- file.path(root, ".claude/skills/verify-mstats")
run <- file.path(root, ".verify",
                 paste0(format(Sys.time(), "%Y%m%d-%H%M%S"), "-", Sys.getpid()))
dir.create(run, recursive = TRUE)
lib <- file.path(tempdir(), "lib")
dir.create(lib)
r <- file.path(R.home("bin"), "R")
rscript <- file.path(R.home("bin"), "Rscript")
summary_file <- file.path(run, "summary.txt")

say <- function(...) {
  line <- paste0(...)
  cat(line, "\n", sep = "")
  cat(line, "\n", sep = "", file = summary_file, append = TRUE)
}

fail <- function(step, log = NULL) {
  say("FAIL ", step)
  if (!is.null(log) && file.exists(log)) {
    say("--- last lines of ", log)
    for (line in utils::tail(readLines(log, warn = FALSE), 40)) say(line)
  }
  say("Evidence: ", run)
  quit(status = 1)
}

step <- function(name, command, arguments) {
  log <- file.path(run, paste0(name, ".log"))
  status <- system2(command, arguments, stdout = log, stderr = log)
  if (status != 0) fail(name, log)
  say("PASS ", name)
  invisible(log)
}

# doctor
if (!file.exists(file.path(root, "DESCRIPTION"))) {
  fail("doctor: run from the repository root (no DESCRIPTION here)")
}
description <- read.dcf(file.path(root, "DESCRIPTION"))
if (description[1, "Package"] != "mStats") fail("doctor: not the mStats package")
version <- description[1, "Version"]
say("PASS doctor (", R.version.string, ", mStats ", version, ", mode ", mode, ")")

# build and install into a throwaway library, never the user's library

# Build from a staged copy: R CMD build copies the whole source directory, which
# would include .verify/ and the log it is writing at that moment.
stage <- file.path(tempdir(), "mStats")
dir.create(stage)
entries <- setdiff(list.files(root, all.files = TRUE, no.. = TRUE),
                   c(".git", ".github", ".claude", ".verify",
                     "benchmarks", "u.pdf"))
copied <- file.copy(file.path(root, entries), stage, recursive = TRUE)
if (!all(copied)) fail(paste("stage:", paste(entries[!copied], collapse = ", ")))
setwd(run)
step("build", r, c("CMD", "build", shQuote(stage)))
tarball <- file.path(run, paste0("mStats_", version, ".tar.gz"))
if (!file.exists(tarball)) fail("build: tarball not found")
step("install", r, c("CMD", "INSTALL", paste0("--library=", shQuote(lib)),
                     shQuote(tarball)))
Sys.setenv(R_LIBS = lib)

# tests against the installed package
# run from tests/ so that files can source harness/helpers.R
for (file in list.files(file.path(root, "tests"), "\\.R$", full.names = TRUE)) {
  name <- tools::file_path_sans_ext(basename(file))
  setwd(file.path(root, "tests"))
  log <- step(name, rscript, shQuote(file))
  setwd(run)
  say("     ", utils::tail(grep("passed", readLines(log), value = TRUE), 1))
}

# drive: user journeys, transcript kept as evidence
drive <- step("drive", rscript, shQuote(file.path(skill, "scripts/drive.R")))
say("     transcript: ", drive)

if (mode == "full") {
  Sys.setenv("_R_CHECK_CRAN_INCOMING_" = "false")
  log <- step("check", r, c("CMD", "check", "--no-manual", shQuote(tarball)))
  lines <- readLines(log, warn = FALSE)
  status <- grep("^Status:", lines, value = TRUE)
  if (!length(status)) fail("check: no status line", log)
  say("     ", status)
  if (any(grepl("ERROR|WARNING", status))) fail("check result", log)
  for (line in grep("NOTE$", lines, value = TRUE)) say("     ", line)
}

say("ALL PASSED")
say("Evidence: ", run)
