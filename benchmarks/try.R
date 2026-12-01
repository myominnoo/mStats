# Developer shortcut: run chosen case files against the source tree and list
# failures. Usage, from the repo root: Rscript benchmarks/try.R phase3
.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
for (f in list.files("R", full.names = TRUE)) source(f)
source("benchmarks/harness.R")
for (name in commandArgs(TRUE)) {
  source(file.path("benchmarks", "cases", paste0(name, ".R")))
}
r <- results()
cat(sum(r$pass), "of", nrow(r), "checks passed\n")
failed <- r[!r$pass, c("id", "quantity", "expected", "actual")]
if (nrow(failed)) print(failed, row.names = FALSE, right = FALSE)
