# Writes sources.csv: every public file the benchmarks use, with its SHA-256.
# Run only to add a source; fetch.R checks files against the committed hashes.
stata <- c(
  "odd1", "even", "capop", "educ3", "citytemp", "auto", "funnyvar", "college",
  "census5", "countxmpl", "states", "census", "dupxmpl", "egenxmpl",
  "egenxmpl2", "egenxmpl1", "egenxmpl3", "states1", "egenxmpl4", "auto3",
  "egenxmpl5", "egenxmpl6", "hbp2", "hbp3", "bobsdata", "hbp4", "tsline2",
  "autosize", "autoexpense", "sforce", "dollars", "overlap1", "overlap2",
  "recodexmpl", "reshape1", "reshape2", "reshapexp1", "reshape6", "reshape3",
  "reshape4", "reshapexp2", "auto2", "hiway", "hiway2", "citytemp2", "dose",
  "birthcat",
  "irxmpl", "irxmpl2", "irxmpl3", "rm", "dollhill3", "csxmpl", "ugdp",
  "ccxmpl", "downs", "bdesop", "bdendo11", "bdendo", "mortality", "1962",
  "hbp", "popkahn", "kahn", "bball", "yield",
  "apple", "systolic", "manuf", "byssin", "census2", "machine", "sewage",
  "reading", "latinsq", "t43", "t77", "t713", "census8", "petri", "petrinone",
  "promo", "promonone", "peas_normdist", "peas_tdist", "census13", "auto1",
  "fuel", "fuel2", "fuel3", "cure", "infection", "pneumoniacrt",
  "lbw", "hospid1", "hospid2", "clogitid", "lowbirth2", "union", "ldose",
  "beetle", "idle2", "airline", "lbw3", "sysdsn1", "margex", "peach",
  "hstandard", "acmemanuf", "estimability", "rod93", "repair", "logitxmpl",
  "fullauto", "newautos", "regsmpl", "census9", "census3", "census4",
  "kva", "drugtr", "stan3", "drugtr2", "mfail", "catheter", "diet", "mfail3",
  "cancer", "hip3", "bc", "drug2", "kva2", "stan2", "stanford", "ocancer",
  "idu",
  "cosmesis",
  "smrchd", "regress", "leukemia", "rate2", "hanley", "ct", "ct2", "page2", "hypoxia")
nist <- c(
  paste0("univ/data/", c("PiDigits", "Lottery", "Lew", "Mavro", "Michelso",
                         "NumAcc1", "NumAcc2", "NumAcc3", "NumAcc4"), ".dat"),
  paste0("lls/data/LINKS/DATA/", c("Norris", "Pontius", "NoInt1", "NoInt2",
                                   "Filip", "Longley", paste0("Wampler", 1:5)),
         ".dat"),
  paste0("anova/", c("SiRstv", "AtmWtAg", sprintf("SmLs%02d", 1:9)), ".dat"))
sources <- rbind(
  data.frame(id = paste0("stata/", stata, ".dta"),
             url = paste0("https://www.stata-press.com/data/r19/", stata,
                          ".dta")),
  data.frame(id = paste0("nist/", basename(nist)),
             url = paste0("https://www.itl.nist.gov/div898/strd/", nist)))
sources$sha256 <- ""
here <- "benchmarks"
for (i in seq_len(nrow(sources))) {
  file <- file.path(here, "cache", "data", sources$id[i])
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file)) {
    # muffle rather than catch warnings: unwinding out of download.file makes
    # later downloads in the same session fail
    ok <- suppressWarnings(tryCatch(
      download.file(sources$url[i], file, mode = "wb", quiet = TRUE) == 0L,
      error = function(e) FALSE))
    Sys.sleep(1)
    if (!ok) { unlink(file); cat("not available:", sources$url[i], "\n") }
  }
  if (file.exists(file)) sources$sha256[i] <- unname(tools::sha256sum(file))
}
sources <- sources[nzchar(sources$sha256), ]
write.csv(sources, file.path(here, "sources.csv"), row.names = FALSE)
cat(nrow(sources), "sources recorded\n")
