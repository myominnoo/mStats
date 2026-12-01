# mStats plan: Stata-style commands in R

Status: proposed, 30 November 2026.

## Goal

mStats provides opinionated R functions that mimic commonly used Stata commands
for epidemiological and statistical analysis. Someone who knows a Stata command
should be able to type its R twin, use familiar options and read familiar output.

## Basis and limits

The command groupings come from Stata's online help for `codebook` and the
epidemiology tables, plus general knowledge of Stata. Text could not be
extracted from the User's Guide, so its command list has not been checked yet.

## Where `main` stands

Read old code without switching branches, for example
`git show main:R/codebook.R`.

| mStats (`main`) | Stata | Gap |
|---|---|---|
| `codebook()` | `codebook` | Takes only `data`. Stata also has a variable list, `if`/`in`, `tabulate()`, `mv`, `notes`, `problems` and `compact` |
| `tag_duplicates()` | `duplicates` | Covers a report and tags; `list` and `drop` are missing |
| `encode()`, `decode()` | `encode`, `decode` | Stata maps text to labelled numbers and back; `encode()` uses `as.numeric`, which turns ordinary text into `NA` |
| `cut()`, `n_()`, `N_()`, `label()`, `append()` | `egen cut()`, `_n`, `_N`, `label`, `append` | Need an option-by-option review |

## Design rules (to confirm)

- **Names:** use Stata's, except where they clash with base R or dplyr
  (`summarize`, `table`, `merge`). Suggested: `summ()` and `tab()`.
- **Arguments:** data first, bare variable names, Stata options as arguments,
  and `by` for stratifying.
- **Output:** return a result object that prints a Stata-like report and holds
  the numbers as data frames.
- **Tidyverse-compatible (decided):** work in pipes with tibbles, choose
  variables with `tidyselect`, and honour `dplyr::group_by()`, without
  depending on the whole tidyverse. No C++ until a measured need.
- **Correctness:** test against base R, established packages and published
  values, plus Stata reference output where available.
- **Originality:** write our own code and help text; copy no Stata code, manual
  text or datasets; state that mStats is not affiliated with StataCorp.

## Progress (1 December 2026)

Phases 1 to 6 are implemented, tested and benchmarked: see
[benchmarks/RESULTS.md](benchmarks/RESULTS.md). Values were compared with those
printed in Stata's manuals; Stata itself has not been run. Phase 0's command
inventory from the guide is still to do.

Names that differ from Stata, to avoid clashes with R or dplyr: `summ`, `tab`,
`count_obs`, `list_obs`, `recode_vars`, `label_data`, `label_variable`,
`label_define`, `label_values`, `merge_data`, `append_data`, `collapse_data`,
`reshape_long`, `reshape_wide`, `anova_model`, `ci_means`, `ci_proportions`,
`ci_variances`, `poisson_reg`, `glm_reg`, `clogit_reg`, `test_parm`, `sts_list`,
`sts_test`, `sts_graph`.

Not covered yet:

- Weights outside the epidemiology and regression commands, and any weights
  other than frequency weights.
- `tab` with `gamma`, `taub`, `tab1`, `tab2`, `tabi`; some `egen` functions;
  `m:m` merges; several `codebook` and `describe` options.
- Clustered `prtest`; nested and repeated-measures ANOVA.
- `margins` contrasts, elasticities and `over()`; most `estat` commands.
- Smoothed hazards, frailty, ancillary-parameter and generalized gamma models.

## Phases

| Phase | Scope | Commands |
|---|---|---|
| 0 | Foundation | Package skeleton, printing engine, tests, command inventory from the guide |
| 1 | Explore data | `describe`, `codebook`, `summarize`, `inspect`, `count`, `list`, `tabulate`, `tabstat` |
| 2 | Manage data | `egen`, `recode`, `label`, `encode`/`decode`, `duplicates`, `merge`, `append`, `collapse`, `reshape` |
| 3 | Epidemiology | `ir`, `cs`, `cc`, `mcc`, `tabodds`, `mhodds`, immediate forms, standardization |
| 4 | Statistical tests | `ttest`, `prtest`, `ranksum`, `signrank`, `oneway`, `anova`, `correlate`, `ci` |
| 5 | Regression | `regress`, `logistic`, `poisson`, `nbreg`, `ologit`, `mlogit`, `clogit`, `glm`, post-estimation |
| 6 | Survival | `stset`, `sts`, `stcox`, `streg`, `strate`, `stsplit` |
| Later | Advanced | Mixed models, survey, causal inference, meta-analysis, multiple imputation |

Each command follows the same cycle: write a short spec from its help page,
build, test, document and add an example.

## Version target

Stata 19 with the StataNow updates. The latest update found is dated
4 November 2026; no Stata 20 announcement was found. Core commands come first,
and newer additions go under "Later".

## Branch and release

- Build fresh on `dev-3.6.0`.
- Release the rebuild as **4.0.0**, since renaming or removing functions breaks
  existing users.
- First milestone: phases 0 and 1, with `codebook` as the model for the rest.

## Prerequisites

R 4.6.2 is installed. A check did not find `testthat`, `devtools`, `dplyr` or
`pdftools`; phase 0 needs them from CRAN. `pdftools` would allow reading the
guide.

## Sources

- [codebook help](https://www.stata.com/help.cgi?codebook)
- [Epidemiology tables help](https://www.stata.com/help.cgi?epitab)
- [Stata 19 features](https://www.stata.com/new-in-stata/features/)
- [StataNow updates](https://www.stata.com/news/statanow-updates/)
- [Stata 19 release post](https://blog.stata.com/2025/04/08/stata-19-is-released/)
