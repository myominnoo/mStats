# Reproduces the whole benchmark. From the repository root:
#
#   Rscript benchmarks/run.R            accuracy and speed
#   Rscript benchmarks/run.R accuracy   accuracy only
#
# Downloads and verifies the public data, installs the current source into a
# temporary library, runs every case and writes benchmarks/RESULTS.md and
# benchmarks/results/. Exits with an error if any mismatch is unexplained.

arguments <- commandArgs(TRUE)
if (!file.exists("DESCRIPTION")) stop("run from the repository root")
.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
needed <- c("haven", "survival", "MASS", "nnet", "sandwich", "marginaleffects",
            "flexsurv", "Epi", "dplyr", "bench")
absent <- needed[!vapply(needed, requireNamespace, TRUE, quietly = TRUE)]
if (length(absent)) {
  stop("install these packages first: ", paste(absent, collapse = ", "))
}
source("benchmarks/fetch.R")

library_dir <- file.path(tempdir(), "benchmark-library")
dir.create(library_dir, showWarnings = FALSE)
staged <- file.path(tempdir(), "benchmark-source", "mStats")
unlink(staged, recursive = TRUE)
dir.create(staged, recursive = TRUE)
invisible(file.copy(c("DESCRIPTION", "NAMESPACE", "LICENSE", "R", "man"),
                    staged, recursive = TRUE))
utils::install.packages(staged, repos = NULL, type = "source",
                        lib = library_dir, quiet = TRUE)
library(mStats, lib.loc = library_dir)

source("benchmarks/harness.R")
for (file in sort(list.files("benchmarks/cases", "[.]R$", full.names = TRUE))) {
  cat("running", basename(file), "\n")
  suppressWarnings(source(file))
}
r <- results()

known <- read.csv("benchmarks/known-differences.csv")
r$status <- ifelse(r$pass, "match", "UNEXPLAINED")
r$reason <- ""
for (i in seq_len(nrow(known))) {
  hit <- !r$pass & r$id == known$id[i] & grepl(known$quantity[i], r$quantity)
  r$status[hit] <- "known difference"
  r$reason[hit] <- known$reason[i]
}
dir.create("benchmarks/results", showWarnings = FALSE)
write.csv(r, "benchmarks/results/results.csv", row.names = FALSE)

speed <- NULL
if (!"accuracy" %in% arguments) {
  cat("timing\n")
  source("benchmarks/speed.R")
  speed <- speed_results()
  write.csv(speed, "benchmarks/results/speed.csv", row.names = FALSE)
}
source("benchmarks/report.R")
write_report(r, speed, "benchmarks/RESULTS.md")

cat(sum(r$status == "match"), "match,", sum(r$status == "known difference"),
    "known differences,", sum(r$status == "UNEXPLAINED"), "unexplained, of",
    nrow(r), "checks\n")
if (any(r$status == "UNEXPLAINED")) {
  print(r[r$status == "UNEXPLAINED", c("id", "quantity", "expected",
                                       "actual")], row.names = FALSE)
  quit(status = 1L)
}
