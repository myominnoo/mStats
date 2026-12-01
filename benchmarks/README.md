# mStats benchmarks

Latest results: [RESULTS.md](RESULTS.md).

## Reproducing

From the repository root, with R 4.5 or later:

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" -e "install.packages(c('haven','survival','MASS','nnet','sandwich','marginaleffects','flexsurv','Epi','dplyr','tidyselect','rlang','bench'), lib=Sys.getenv('R_LIBS_USER'), repos='https://cloud.r-project.org')"
```

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" benchmarks/run.R
```

Add `accuracy` after the script name to skip the timings. The first run
downloads about 170 small files and needs a network connection. The script
stops if a download differs from the SHA-256 recorded in `sources.csv`, and
exits with an error if any mismatch is unexplained.

## Files

| File | Purpose |
|---|---|
| `run.R` | Runs everything and writes the results |
| `sources.csv` | Every public file used, with its URL and checksum |
| `fetch.R` | Downloads into `cache/` (never committed) and verifies |
| `make-sources.R` | Rebuilds `sources.csv`; only to add a source |
| `harness.R` | The comparison functions and pass rules |
| `cases/` | One file per area; each block names its source |
| `known-differences.csv` | Mismatches that have been explained |
| `speed.R`, `report.R` | Timings and the written report |
| `try.R` | Runs chosen case files against the source tree while developing |

## References

- **Stata documentation.** Values printed in the PDF manuals at
  `https://www.stata.com/manuals/`, using the example datasets at
  `https://www.stata-press.com/data/r19/`. The case files hold only the
  numbers compared and a pointer to the entry. No manual text or dataset is
  copied into the repository.
- **NIST Statistical Reference Datasets.**
  `https://www.itl.nist.gov/div898/strd/`: certified values for summary
  statistics, linear regression and one-way analysis of variance.
- **Independent software.** Base R, `survival`, `MASS`, `nnet`, `sandwich`,
  `marginaleffects`, `flexsurv` and `Epi`.

## Pass rules

Written in `harness.R` before the cases were run.

- **Stata manual:** differ by at most half a unit of the last printed digit.
- **NIST:** at least the stated number of correct significant digits. The
  default is 9. Lower requirements for ill-conditioned sets are written in
  `cases/nist.R`.
- **Other software:** relative difference at most 1e-6 unless a case states
  otherwise.

A mismatch is never passed by widening a tolerance. It is either fixed or
listed in `known-differences.csv` with a reason, and still counted separately
from matches.

## What these results do not show

- **Stata was not run.** Agreement is shown only for the examples, options and
  digits printed in the documentation. Printed layouts were not compared.
- **Development cases are not independent.** Commands were written and
  corrected against them. Two rules were inferred from them, because the
  documentation does not give enough detail: the confidence limits of
  `tabodds` and `mhodds`, and where the Cornfield iteration stops (a step
  below 0.001). Matches on those two show only that the rule reproduces the
  printed values.
- **Held-out cases** (`cases/holdout.R`) use printed examples that were not
  looked at while building the commands. They are the fairer estimate, though
  they come from the same manuals.
- **Case setup.** Some cases repeat what the manual's session did to the data:
  single-precision storage of generated variables, and keeping several
  failures per subject. In one `ir` example the dataset codes exposure the
  other way round from the text, so the case compares with the matching
  printed table.
- **Coverage.** Some commands and many options have no external reference.
  `RESULTS.md` lists the commands.

## Adding a comparison with Stata

If you have Stata, run the commands of a case there, put the printed values in
a new block using `stata()`, and cite the version in the block's source.
