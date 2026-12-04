# mStats status and handoff

Where the project stands, what changed, and where it goes next. Read
this first when you pick up work. Last updated 4 December 2026, at
release candidate 4.3.0 on `main`; tag `v4.3.0` not yet created.

Related documents:

- [PLAN.md](https://myominnoo.github.io/mStats/PLAN.md): design rules,
  phases and release specs.
- [NEWS.md](https://myominnoo.github.io/mStats/NEWS.md): user-facing
  changes per release.
- [guides/command-inventory.md](https://myominnoo.github.io/mStats/guides/command-inventory.md):
  every entry in Stata’s \[D\], \[R\] and \[ST\] manuals, with its
  status in mStats.
- [benchmarks/RESULTS.md](https://myominnoo.github.io/mStats/benchmarks/RESULTS.md):
  accuracy against Stata’s printed output.
- [AGENTS.md](https://myominnoo.github.io/mStats/AGENTS.md): rules for
  working in this repository.

## Handoff rule

Every completed repository task updates this file in the same commit,
even if the update only records that the task made no roadmap or
architecture change.

The original mStats logo was restored from the historical `gh-pages`
branch in the documentation-assets directory; pkgdown uses it for the
site’s social preview image. Legacy `NEWS.html`, command-inventory and
benchmark-method URLs redirect to their current locations.

On 4 December the R-CMD-check run failed on macOS only, in
`test-tnbreg.R`: weighted and expanded fits differed beyond
`all.equal`’s default tolerance. BFGS on a numerical gradient stopped
short of the optimum, and Windows and Linux passed by chance.
Investigating found a real bug: the
[`tnbreg()`](https://myominnoo.github.io/mStats/reference/tnbreg.md)
score used the wrong mean for truncation points above zero, so robust
and clustered errors were wrong there. The score is fixed, its alpha
term uses a five-point difference, and the fit finishes with `ml_fit()`
Newton steps. A new test checks robust errors against an independent
sandwich (it fails on the old code). The weighted-versus-expanded test
compares variances at `1e-6`, because they are numerical second
derivatives; coefficients and the log likelihood still use the default
tolerance. Two `\usage` lines in `fp_search.Rd` and `mfp.Rd` were
wrapped to clear the Rd line-width NOTE. Verified locally:
`verify.R full` all passed with R CMD check Status OK, and
`benchmarks/run.R accuracy` gave 2017 matches, 36 known differences and
none unexplained; macOS is confirmed only once CI reruns.

Explicit `Author` and `Maintainer` fields supplement `Authors@R` so
current R CMD check versions accept the package metadata on every CI
platform. The measurement help page has one argument entry per
documented interface, so R CMD check no longer reports an Rd usage
warning. The Acock questionnaire vignette calls
[`mStats::alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
explicitly, avoiding a conflicting
[`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
brought in by the vignette-rendering environment. GitHub Actions cancels
superseded same-branch package-check and pkgdown runs, so the latest
commit reaches the CI matrix without waiting behind older pushes. The
survival help pages document every formal argument, and
`cran-comments.md` is excluded from the source package, preventing the R
CMD check warnings identified by the 3 December CI run.

Every vignette now uses a small public package dataset (see
[guides/vignette-datasets.md](https://myominnoo.github.io/mStats/guides/vignette-datasets.md));
none downloads data at build time. `AGENTS.md` now says to commit and
push after a major change, not after small tasks.

The Stata 19 \[META\] command scope and mStats interface are documented
in
[guides/command-inventory.md](https://myominnoo.github.io/mStats/guides/command-inventory.md).
Core effect preparation, pooling, plots, subgroup/meta-regression, and
sensitivity helpers are implemented. Four original meta-analysis
vignettes now cover the supported workflows; local rendering and human
review remain. Specialist methods and direct Stata output comparisons
remain future work. Reporting uses optional ecosystem packages.

The first reporting interoperability task is complete:
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
and
[`report_stats()`](https://myominnoo.github.io/mStats/reference/reporting.md)
expose report data, and optional broom methods provide tidy coefficient
and model-level summaries. Full `verify.R` passed after clearing
unsupported `C.UTF-8` locale variables and adding Positron’s bundled
Pandoc to `PATH`. No console output or document-rendering dependency
changed.

The REML pooling and meta-regression estimates are now regression-tested
against
[`metafor::rma.uni()`](https://wviechtb.github.io/metafor/reference/rma.uni.html)
within a `1e-5` numerical tolerance. The stricter optimizer setting
reduces the remaining numerical difference; quick verification passes.
Direct Stata output comparisons remain future work.

`meta_esize(..., measure = "SMD")` now uses Stata 19’s default
approximate Hedges correction and sampling-variance formula. `metafor`
defaults to an exact correction, so its SMD values can differ slightly
unless configured to use the same convention; direct formula tests cover
the Stata default.

Random-effects `meta_bias(test = "egger")` now fits standard error as a
moderator and re-estimates residual heterogeneity in that model,
matching the Stata regression workflow. Its estimates, standard errors,
and p-value are checked against
[`metafor::regtest()`](https://wviechtb.github.io/metafor/reference/regtest.html);
direct Stata execution remains pending.

The manuscript-tables vignette demonstrates `gt`, `gtsummary`,
`flextable`/`officer` and a reusable ggplot2 ROC figure from model
predictions. It captions and references two tables and the figure. The
rendering packages and `broom.helpers` are in `Suggests`; the full
`verify.R` workflow passes with these dependencies installed.

The command inventory now includes Stata 19’s \[META\] suite. Data
setup, effect-size calculation, pooling, plots,
subgroup/meta-regression, settings, and small-study-effect workflows are
implemented. Advanced multilevel, multivariate, psychometric, and
diagnostic-accuracy commands remain later scope.

The website’s navigation: `vignettes/articles/learn.Rmd` is a
pkgdown-only index of all lessons (excluded from the package build), the
navbar has a “Learn” item, and each lesson ends with a “Next” link along
the main path. Add a new lesson to `learn.Rmd` and to the path.

Four helpers for the Epicalc-based lesson series are in:
[`lrtest()`](https://myominnoo.github.io/mStats/reference/lrtest.md),
[`estat_brant()`](https://myominnoo.github.io/mStats/reference/estat.md),
[`epi_curve()`](https://myominnoo.github.io/mStats/reference/epi_curve.md)
and
[`power_twomeans()`](https://myominnoo.github.io/mStats/reference/power.md)/[`power_twoproportions()`](https://myominnoo.github.io/mStats/reference/power.md)/
[`power_cox()`](https://myominnoo.github.io/mStats/reference/power.md)
(see PLAN.md, “Command work for the Epicalc series”). Tests are in
`tests/test-epi-tools.R`.
[`lrtest()`](https://myominnoo.github.io/mStats/reference/lrtest.md) and
the power commands agree with base R (`anova`, `power.t.test`,
`power.prop.test`); no Stata-manual benchmark exists for them yet.
[`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
already reports the LR test of `alpha = 0`. Lessons must call epiDisplay
data with `data(x, package = "epiDisplay")`, never attach it; a test
enforces this. `nlcom` is deferred.

The 13 “Epidemiology, the R way” lessons (`vignettes/epi-*.Rmd`) are
written and render; they follow the PLAN.md structure (data box, method,
annotated output, interpretation, caveats) and use epiDisplay data via
`data(x, package =)`. They are listed on the Learn page and in
`_pkgdown.yml`. The standard structure has not yet been applied to the
older vignettes (PLAN.md, “Vignette revision”).

AGENTS.md also tells agents to write a “Work in progress” handoff
summary here when they are about to hit the usage limit. No such section
is open.

On 3 December 2026 the full verification ran clean on a machine with
Pandoc 3.14 and the benchmark reference packages installed:
`verify.R full` all passed, `check_pkgdown()` found no problems, and
`benchmarks/run.R` reported 1797 matches, 30 known differences and 0
unexplained, of 1827 checks. The earlier 1775-check total predates the
zero-inflated, censored and `stmh` blocks; the 28 added checks all
match, so nothing regressed. `RESULTS.md` and the results CSVs were
regenerated and committed.

The logo lives in `pkgdown/assets/logo.png` (original) and
`man/figures/logo.png` (240 px, used by the README and pkgdown). The
README header carries badges for R CMD check, pkgdown, release, CRAN,
licence, last commit, issues and lifecycle. The CRAN badge shows the old
3.x version until 4.x is submitted.

[`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md)
gives frequencies, percentages and any `tabstat` statistic by row
category, with a column variable from `group_by()`. The package version
is now `4.2.0.9000` and NEWS has a development section. The pkgdown
theme uses the logo’s navy (`#203864`) as its primary colour and has a
light/dark switch.

The DESCRIPTION `Author` field now equals the one derived from
`Authors@R`, so the CRAN Author NOTE is gone; the only local `--as-cran`
NOTE is the development version number.

[`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md) now
computes Fine and Gray’s variance with the censoring-weight correction
(cumulative-sum implementation in `fine_gray_scores()`), written from
the formulas in Stata’s \[ST\] stcrreg methods; its known difference is
removed.

## Where things stand

|  |  |
|----|----|
| Version | 4.3.0, on `main`; tags `v4.1.0`, `v4.2.0` (and `v4.3.0` once released) |
| Branches | `main` only. `gh-pages` holds the built website; leave it to the pkgdown workflow |
| Website | <https://myominnoo.github.io/mStats/>, rebuilt on every push to `main` |
| CI | `R CMD check` on Windows, macOS and Ubuntu (release, devel, oldrel-1) |
| Accuracy | 1835 benchmark checks: 1809 match, 26 known differences, 0 unexplained |
| CRAN | Not submitted. CRAN still has an old 3.x release |

## What has been done

### 4.0.0: the rebuild

The 3.x package was rebuilt so that each command follows its Stata help
page, with output that reads like Stata’s. Code written for 3.x needs
changes; NEWS lists the renames.

- Data: `describe`, `codebook`, `inspect`, `count_obs`, `list_obs`,
  `duplicates`, `encode`/`decode`, `label_*`, `recode_vars`, `egen`,
  `merge_data`, `append_data`, `collapse_data`,
  `reshape_long`/`reshape_wide`.
- Summaries and tests: `summ`, `tab`, `tabstat`, `correlate`, `pwcorr`,
  `ttest`, `prtest`, `ranksum`, `signrank`, `oneway`, `anova_model`,
  `ci_*`.
- Epidemiology: `cs`, `cc`, `ir`, `mcc` and their immediate forms,
  `tabodds`, `mhodds`, `dstdize`, `istdize`.
- Models: `regress`, `logit`, `logistic`, `poisson_reg`, `nbreg`,
  `glm_reg`, `ologit`, `mlogit`, `clogit_reg`, with `predict`,
  `margins`, `lincom`, `test_parm`.
- Survival: `stset`, `stsplit`, `sts_list`, `sts_test`, `sts_graph`,
  `strate`, `stcox`, `streg`.
- Speed: analytic information matrices made `logit`, `mlogit`, `nbreg`
  and `streg` two to four and a half times faster.
- 22 vignettes follow UCLA OARC’s Stata Learning Modules with tidyverse
  code; pkgdown presents them as one source-led series in UCLA’s
  learning sequence.

### 4.1.0: model checking and Table 1

`estat_gof` (Pearson and Hosmer–Lemeshow), `estat_classification`,
`lroc`, `lsens`, `estat_ic`, `estat_vif`, `estat_phtest`, `dtable`, and
new [`predict()`](https://rdrr.io/r/stats/predict.html) residual types
(Pearson, deviance, Pregibon’s dbeta, Cox–Snell, martingale,
Schoenfeld). Vignette: “Checking a logistic model”.

### 4.2.0: specification, agreement, ROC, survival

`linktest`, `estat_ovtest`, `estat_hettest`, `kap`, `roctab`, `roccomp`,
`stci`, `stcrreg`, `marginsplot`, and `contrast`/`over` in `margins`.
Also the pkgdown site, the command inventory and this document.

Development work adds `probit`, `cloglog` and `oprobit`, sharing the
tested generalized-linear and ordered-response likelihood machinery.
`binreg` provides log-link risk ratios and identity-link risk
differences. `nptrend` adds a tie-adjusted nonparametric trend test for
ordered groups. `sts_generate` returns record-aligned Kaplan–Meier or
Nelson–Aalen values. `zip` and `zinb` add zero-inflated count models
with an intercept-only structural-zero equation. `tobit` and `intreg`
fit censored-normal and interval-normal regressions. `stmh` supplies a
stratified Mantel–Haenszel incidence-rate ratio.

## Decisions to keep

These were settled with the owner; don’t reopen them without asking.

- **Grouping is
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html).**
  Stata’s `by varlist:` becomes grouped data.
  [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) gives
  one-way tables; a two-way table is `group_by(col) |> tab(row)`.
  [`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md)
  takes its columns from the last grouping variable. `by =` stays only
  where it defines a comparison or strata (`ttest`, `prtest`, `ranksum`,
  `cc`, `cs`, `ir`, `dstdize`, `istdize`, `stci`).
- **Post-estimation takes the fit first**: `estat_gof(fit)`, never a
  global “last estimates”, so commands work in pipes. Stata’s `estat x`
  becomes `estat_x()`.
- **Names clash-free**: Stata’s name unless it clashes with base R or
  dplyr (`summ`, `tab`, `poisson_reg`, `merge_data`, …).
- **Match Stata’s numbers**, including its conventions: covariate
  patterns in logistic diagnostics, Stata’s percentiles for
  Hosmer–Lemeshow groups, the approximate-variance PH test,
  Kruskal–Wallis without the ties correction in `dtable`, G/(G−1)
  scaling of robust variances.
- **Vignettes teach the R way** with tidyverse code, never a
  line-by-line translation of the Stata tutorial (see AGENTS.md).
- **Few dependencies**: imports are `graphics`, `rlang`, `stats`,
  `survival`, `tidyselect`, `utils`. Graphs use base graphics. No C++.
- **Originality**: our own code and help text; no Stata manual text,
  code or datasets are copied into the package. Benchmark data are
  downloaded and checked against hashes in `benchmarks/sources.csv`.

## How the code is organised

- `R/`: one file per family. Shared machinery is in `model-core.R`
  (fits, `new_fit`, coefficient tables), `tables.R` (`new_report`,
  `print_report`, `table_lines`, `group_rows`, `by_group`) and
  `utils.R`.
- **Fits** are `mstats_fit` objects made by `new_fit()`; `fit$model`
  holds the design matrix `x`, `y`, weights `w`, estimation `rows`,
  `data` and `terms`. **Reports** are `mstats_report` objects made by
  `new_report()`; they print like Stata and keep numbers in
  `table`/`stats` data frames.
- **Help pages are written by hand** in `man/*.Rd`, and `NAMESPACE` is
  edited by hand. There is no roxygen. A new exported function needs an
  `export()` line, an `S3method(print, ...)` line for its report class,
  an Rd page with examples, and an entry in `_pkgdown.yml`.
- **Tests** are plain R scripts in `tests/test-*.R` using
  `tests/harness/helpers.R`. Each phase has its own file.
- **Benchmarks**: `benchmarks/cases/phase*.R` holds `block()`s comparing
  results with values printed in Stata’s manuals. Explained mismatches
  go in `benchmarks/known-differences.csv`. New datasets go in
  `make-sources.R` and `sources.csv` with their SHA-256.
- **Journeys**: `.claude/skills/verify-mstats/scripts/drive.R` runs each
  command the way a user would.

## How to verify a change

``` sh
Rscript .claude/skills/verify-mstats/scripts/verify.R full   # build, tests, journeys, R CMD check
Rscript benchmarks/run.R                                     # accuracy and speed; rewrites RESULTS.md
Rscript -e 'pkgdown::check_pkgdown()'                        # every help page is in the site index
```

`benchmarks/run.R accuracy` skips the timings but rewrites `RESULTS.md`
without its speed section; run the full form before committing results.

## Known gaps and differences

- [`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md)
  has no delayed entry or weights. Its robust variance includes the
  censoring-distribution correction and matches Stata’s example to 6
  digits.
- [`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md)
  partial sums of squares can differ from Stata’s with an empty cell (it
  warns).
- [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  has no elasticities, contrasts only against the first level, and
  `over` must be a variable in the model.
- Weights other than frequency weights are not supported; many test and
  survival commands take none.
- The PDF manual cannot be built on the owner’s Mac (no LaTeX); check
  with `--no-manual` locally. CI builds it.

## Where we go next

1.  **Release 4.3.0 (in progress).** Code, docs, NEWS,
    `cran-comments.md` and the version are done. GitHub CI and pkgdown
    passed. The 3 December win-builder result had two NOTEs:
    spelling/link checks and `cran-comments.md` in the source archive.
    Added `Stata` and `StataCorp` to `inst/WORDLIST`, changed all 44
    lesson-index links to the published Learn page, and confirmed a
    fresh `R CMD build` omits `cran-comments.md`. A local
    `R CMD check --as-cran --no-manual` now reports `Status: OK`;
    `--no-manual` was needed because this machine has no `pdflatex`.
    Re-run win-builder on the final source before tagging and pushing
    `v4.3.0`; create the GitHub release from the NEWS.md 4.3.0 section.
    CRAN submission is the owner’s decision.

2.  **Human review of vignettes (owner).** All 48 vignettes are
    AI-checked, locally rendered, and await review. Mark approved ones
    with `python3 guides/update-learn-status.py --human-ok SLUG ...`.

3.  **Optional polish.** The new caveat sections quote numbers typed
    from output; convert to inline `r` code if they drift. Power and
    `lrtest` now have printed-output checks in
    `benchmarks/cases/phase9.R`.

4.  **More models and benchmark follow-up**: work through remaining
    [`next`](https://rdrr.io/r/base/Control.html) commands in the
    inventory.
    [`symmetry()`](https://myominnoo.github.io/mStats/reference/symmetry.md)
    implements Bowker and Stuart-Maxwell tests;
    [`proportion()`](https://myominnoo.github.io/mStats/reference/proportion.md)
    reports unweighted categorical estimates and grouped confidence
    intervals;
    [`total()`](https://myominnoo.github.io/mStats/reference/total.md)
    estimates unweighted totals with analytic uncertainty;
    [`ratio()`](https://myominnoo.github.io/mStats/reference/ratio.md)
    estimates a single ratio of totals;
    [`expandcl()`](https://myominnoo.github.io/mStats/reference/expandcl.md)
    duplicates whole clusters;
    [`brier()`](https://myominnoo.github.io/mStats/reference/brier.md)
    scores binary forecasts;
    [`makespline()`](https://myominnoo.github.io/mStats/reference/makespline.md)
    generates linear spline terms;
    [`fp_generate()`](https://myominnoo.github.io/mStats/reference/fp_generate.md)
    creates specified fractional-polynomial terms;
    [`fp_search()`](https://myominnoo.github.io/mStats/reference/fp_search.md)
    searches univariate FP1/FP2 likelihood forms; and
    [`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md)
    applies iterative closed-test selection for supported likelihood
    models. Both support frequency weights; automatic scaling is
    available in
    [`fp_search()`](https://myominnoo.github.io/mStats/reference/fp_search.md)
    and is the
    [`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md)
    default.
    [`pwmean()`](https://myominnoo.github.io/mStats/reference/pwmean.md)
    compares raw group means with pooled-variance inference and selected
    adjustments.
    [`stepwise()`](https://myominnoo.github.io/mStats/reference/stepwise.md)
    now performs forward, backward, and bidirectional term selection
    with explicit criteria for linear, logistic, Poisson, and
    negative-binomial models.
    [`tpoisson()`](https://myominnoo.github.io/mStats/reference/tpoisson.md)
    fits left-truncated Poisson models with fixed or row-specific lower
    limits.
    [`tnbreg()`](https://myominnoo.github.io/mStats/reference/tnbreg.md)
    fits the mean-dispersion truncated negative-binomial model with
    fixed or row-specific lower limits. The benchmark suite now has
    1,991 checks: 1,963 matches, 28 documented differences, and no
    unexplained differences. Eight
    [`next`](https://rdrr.io/r/base/Control.html) commands and six
    partially supported commands remain; their order is in `PLAN.md`.

5.  **Versioning rule**: bump only the patch number from here (4.3.1,
    4.3.2 …).

6.  **Meta-analysis (in progress).** Study-level effect preparation is
    implemented in
    [`meta_set()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    and
    [`meta_esize()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md).
    [`meta_summarize()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    now pools inverse-variance common/fixed or random effects (REML and
    DerSimonian-Laird) and reports heterogeneity, with optional
    prediction intervals. Forest and funnel plots are now implemented
    with optional ggplot2. Meta-regression is available through
    [`meta_regress()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    with common/fixed or random effects.
    [`meta_bias()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    adds Egger and Begg small-study-effect tests;
    [`meta_trimfill()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    wraps `metafor`’s sensitivity analysis.
    [`meta_update()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    and
    [`meta_query()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    manage and inspect model defaults.
    [`meta_subgroup()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
    reports group-specific pooled estimates and a test of subgroup
    differences. Four planned vignettes are now written and rendered;
    owner review is pending. Next: assess remaining lower-priority
    methods and compare outputs with Stata and `metafor` examples.

## Work in progress (handoff for the next session, written 3 December 2026)

- **Doing:** release 4.3.0 follow-up. The win-builder notes are resolved
  in a fresh local source build. The updated source was submitted to
  win-builder’s R-devel service on 3 December; its report is pending in
  the maintainer inbox.
- **Verified:** `R CMD build .` completed with all vignettes. The built
  archive excludes `cran-comments.md` and `guides/`, packages
  `inst/WORDLIST`, and has absolute Learn-page links. MiKTeX 25.12 is
  installed per-user and its `pdflatex` is on `PATH`. A full
  `R CMD check --as-cran` completed with the manual PDF check OK, all
  tests OK and all vignettes rebuilt; it has two local NOTES: HTML
  manual validation skipped because `tidy` is unavailable, and a MiKTeX
  exception file was left in R’s temporary directory. This machine
  needed the suggested packages installed and Pandoc 3.10 on `PATH` to
  build vignettes.
- **Not verified:** the updated source’s win-builder result; the report
  is due by email. The current Computer Use session could not determine
  Chrome’s URL, so the inbox was not inspected.
- **Reference conversion:** `guides/stata-users-guide-r19.md` contains
  searchable text extracted from all 404 pages of the local Stata 19
  User’s Guide PDF. The original PDF was moved to the user’s Downloads
  folder and is no longer in the repository.
- **Left out of commit:** the original PDF and generated check/build
  artifacts.

## Review status of vignettes

Each vignette has one line after its setup chunk with two pill badges,
styled inline so they look the same in the package, on the website and
in dark mode: “AI check · passed ” (green) or “AI check · pending”
(grey), and “Human review · pending” (amber) or “Human review ·
approved” (blue). Passed means the revision is done and each
interpretation was checked against the rendered output. Change them with
the helper, then commit:

    python3 guides/update-learn-status.py --human-ok SLUG ...   # owner approved
    python3 guides/update-learn-status.py --ai-ok SLUG ...      # AI check passed today
    python3 guides/update-learn-status.py                       # only refresh the Learn page

A test in `tests/test-epi-tools.R` fails if a vignette lacks the line or
the Learn page differs. As of 3 December 2026 all 48 vignettes are
AI-checked and awaiting human review.

**Versioning:** from now on bump only the patch number (4.3.0, then
4.3.1, 4.3.2 …), not the middle number, unless the owner says otherwise.

## Acock, the R way vignette series

Six vignettes are written, in the order below, with original prose,
R-first examples and independently available data (R’s built-in datasets
and MASS); no Stata Press data or book text is used:
questionnaire-to-analysis-ready data; adjusted group comparisons
(ANOVA/ANCOVA); regression diagnostics and interactions; introductory
logistic regression; paired and repeated measurements; tables for
categorical outcomes. Repeated-measures ANOVA is not in mStats, so the
paired vignette says so. Multiple imputation and SEM remain deliberately
deferred as larger projects.

The full candidate list is the “next” rows of the [command
inventory](https://myominnoo.github.io/mStats/guides/command-inventory.md).
When something here is done, update this file in the same commit.
