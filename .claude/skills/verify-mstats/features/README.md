# mStats verification map

The maintained list of user-facing behaviour. Read the matching file before
verifying a command.

## Baseline preconditions

- R 4.1 or later, with `rlang`, `tidyselect`, `survival`, `MASS`, `dplyr` and `tibble`.
- Working directory is the repository root.
- Packages under test come from the temporary library the script installs into.

## Driving conventions

- Call exported functions only, as a user would; never `mStats:::`.
- Use datasets that ship with R, or small data frames built in the script.
- Check results against base R.

## Proof and skip reporting

- `drive.log` shows each command and its output; `summary.txt` shows the result.
- Report anything not driven, including comparison with real Stata output.

## Features

- [describe](./describe.md): overview of a data frame and its variables.
- [codebook](./codebook.md): contents of each variable.
- [phase 1](./phase1.md): summ, inspect, count_obs, list_obs, tab, tabstat.
- [phase 2](./phase2.md): data management commands.
- [phase 3](./phase3.md): epidemiology.
- [phase 4](./phase4.md): statistical tests.
- [phase 5](./phase5.md): regression and post-estimation.
- [phase 6](./phase6.md): survival analysis.
- [meta-analysis](./meta-analysis.md): study-level effect preparation.
- [symmetry](./symmetry.md): paired-category symmetry and marginal homogeneity.
- [proportion](./proportion.md): category proportions and confidence intervals.
- [total](./total.md): unweighted totals and analytic confidence intervals.
- [ratio](./ratio.md): ratios of sample totals and linearized uncertainty.
- [expandcl](./expandcl.md): duplicate whole clusters with unique copy IDs.
- [brier](./brier.md): Brier score and calibration decomposition.
- [makespline](./makespline.md): generate linear spline hinge terms.
- [fp_generate](./fp_generate.md): create fractional-polynomial power terms.
- [pwmean](./pwmean.md): equal-variance pairwise mean comparisons.
