## R CMD check results

* Local source build and `R CMD check --no-manual --as-cran` are run before
  each release candidate. The GitHub Actions matrix checks R release on macOS,
  Windows and Ubuntu, plus Ubuntu devel and oldrel-1.
* The package has no compiled code and no examples that require network access.
* Vignettes use simulated or publicly documented data and are rebuilt during
  package checks.

## Reverse dependencies

There are no known reverse dependencies.

## Submission

This file prepares the package for CRAN review only. The maintainer must run a
fresh win-builder check and decide whether to submit, because submission is
made under the maintainer's CRAN account.
