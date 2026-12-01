# Downloads every file in sources.csv into benchmarks/cache/ (not committed) and
# stops if any file differs from its recorded SHA-256. Run from the repo root.
if (getRversion() < "4.5") stop("benchmarks need R 4.5 or later")
sources <- read.csv("benchmarks/sources.csv")
bad <- character()
for (i in seq_len(nrow(sources))) {
  file <- file.path("benchmarks", "cache", "data", sources$id[i])
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file)) {
    suppressWarnings(tryCatch(
      download.file(sources$url[i], file, mode = "wb", quiet = TRUE),
      error = function(e) unlink(file)))
    Sys.sleep(1)
  }
  if (!file.exists(file) ||
      unname(tools::sha256sum(file)) != sources$sha256[i]) {
    bad <- c(bad, sources$id[i])
  }
}
if (length(bad)) {
  stop("missing or changed since recorded: ", paste(bad, collapse = ", "))
}
cat(nrow(sources), "source files present and verified\n")
