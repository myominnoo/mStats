---
name: verify-mstats
description: Verify the mStats R package the way a user meets it (build, install into a throwaway library, run tests, call the exported commands, R CMD check). Use after any change to R/, man/, tests/, NAMESPACE or DESCRIPTION, and before saying a command works.
---

# Verify mStats

mStats is an R library, so the surface is its exported functions called from a
fresh R session against an installed package. It needs R plus `rlang`,
`tidyselect`, `survival`, `MASS`, `dplyr` and `tibble`; no Rtools, pandoc or LaTeX.

## Launch

Run from the repository root. There is no server, so each run builds and
installs from scratch and leaves nothing running.

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" .claude/skills/verify-mstats/scripts/verify.R full
```

Elsewhere, replace the path with the local `Rscript`. Use `quick` instead of
`full` while iterating; it skips `R CMD check`. Finish with `full`.

Ready and passing means the last lines are `ALL PASSED` and the evidence path,
with exit status 0.

## Doctor

The first step of the script. It reports the R version and package version, and
stops if the working directory is not the mStats root.

## Drive

The script runs these in order and stops at the first failure:

| Step | What it proves |
|---|---|
| `build` | `R CMD build` succeeds from a staged copy of the repository |
| `install` | The tarball installs into a temporary library |
| `test-*` | Every `tests/*.R` file passes against the installed package |
| `drive` | `scripts/drive.R` runs the journeys in the feature map |
| `check` | `R CMD check --no-manual` reports no ERROR or WARNING |

When a step fails, the script prints the end of its log. Diagnose from that log,
fix the cause, add a failing test first if no test caught it, and rerun. Never
weaken a test or journey to make it pass.

## Evidence

Each run writes `.verify/<timestamp>-<pid>/` (git-ignored): `summary.txt`, one
log per step, the tarball and the `mStats.Rcheck` folder. `drive.log` holds each
command followed by its printed output. Read it: passing assertions do not show
that a report is readable.

Checks in `drive.R` compare results with base R and `survival`, not with mStats
itself. Comparisons with values printed in Stata's manuals and with NIST
certified data live in `benchmarks/` (`Rscript benchmarks/run.R`); run it after
changing a calculation. Stata itself has not been run, so treat layout fidelity
as unverified.

## Cleanup

Nothing to stop. The temporary library and staged copy are in the R session's
temp directory and disappear with it. Keep `.verify/`; delete old runs only when
asked.

## Helpers

- `scripts/verify.R [quick|full]`: the whole run.
- `scripts/drive.R`: user journeys; add one for each new feature.

## Adding a command

1. Write `features/<command>.md` and link it from `features/README.md`.
2. Write `tests/test-<command>.R` and see it fail.
3. Implement `R/<command>.R`, export it in `NAMESPACE`, document it in `man/`.
4. Add journeys to `scripts/drive.R`, then run `full`.
