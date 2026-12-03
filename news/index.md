# Changelog

## mStats 4.3.0

- All 31 older vignettes now have a data box, a one-line method summary,
  a “How to read these results, and caveats” section with limits and
  fixes, and a link to a new “Before you trust this result” checklist in
  the getting-help vignette. Interpretations were checked against the
  printed output; this corrected one wrong reading in the adjusted group
  comparisons lesson.

- Every vignette opens with two small badges for its review status (AI
  check and human review), repeated in a Review column on the Learn
  page. `guides/update-learn-status.py` regenerates the column.

- Thirteen new lessons in “Epidemiology, the R way”, based on the topics
  of Chongsuvivatwong’s Epicalc book with original text and code and the
  epiDisplay datasets: outbreak investigation (three lessons), matched
  and unmatched case-control studies, counts and rates, categorical and
  ordinal outcomes, survival, linear models, generalized linear models,
  attitude scales and manuscript tables and sample size. Each has a data
  box, annotated output and caveats.

- [`lrtest()`](https://myominnoo.github.io/mStats/reference/lrtest.md):
  likelihood-ratio test of nested models, with Stata’s layout.

- [`estat_brant()`](https://myominnoo.github.io/mStats/reference/estat.md):
  Brant’s test of the proportional-odds assumption for
  [`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md);
  per-variable statistics match the brant package.

- [`epi_curve()`](https://myominnoo.github.io/mStats/reference/epi_curve.md):
  onsets counted by hour, day, week, month or year, with empty intervals
  listed, for epidemic curves.

- [`power_twomeans()`](https://myominnoo.github.io/mStats/reference/power.md),
  [`power_twoproportions()`](https://myominnoo.github.io/mStats/reference/power.md)
  and
  [`power_cox()`](https://myominnoo.github.io/mStats/reference/power.md):
  power and sample size, solving for either.

- The website has a Learn page that groups every lesson by topic, a
  shorter Articles menu that links to its sections, and “Next” links at
  the end of each lesson. The home page links to Learn and to a first
  lesson.

- All vignettes now use small public epidemiology datasets from R
  packages (Epi, MASS, outbreaks, mice, irr, pROC, ISwR) instead of
  Stata Press and UCLA data files, so they build offline and without
  downloads. The lessons keep their Stata-tutorial structure. The
  packages are in `Suggests`, and each vignette skips its code when one
  is missing.

- Five new Acock, the R way vignettes: adjusted group comparisons,
  regression diagnostics and interactions, introductory logistic
  regression, paired and repeated measurements, and tables for
  categorical outcomes.

- [`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md)
  robust standard errors now include the correction for the estimated
  censoring distribution and match Stata’s printed example.

- [`zip()`](https://myominnoo.github.io/mStats/reference/zero-inflated.md)
  and
  [`zinb()`](https://myominnoo.github.io/mStats/reference/zero-inflated.md)
  take `inflate = ~ vars` for covariates in the inflation equation;
  results agree with
  [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html).

- [`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md):
  statistics for each category of a row variable, with an optional
  column variable from
  [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html).
  It covers frequencies, percentages and every `tabstat` statistic, and
  is the R twin of Stata’s `table`. It is named apart from
  [`base::table`](https://rdrr.io/r/base/table.html).

## mStats 4.2.0

### Development

- [`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md),
  [`icc()`](https://myominnoo.github.io/mStats/reference/measurement.md)
  and
  [`esize()`](https://myominnoo.github.io/mStats/reference/measurement.md):
  Cronbach’s alpha with item diagnostics, intraclass correlation for
  continuous ratings, and Hedges’ g or Cohen’s d for two independent
  groups.
- New Acock, the R way vignette: questionnaire coding, reverse scoring,
  internal consistency and reproducible scale construction.
- [`stdescribe()`](https://myominnoo.github.io/mStats/reference/stsummary.md),
  [`stsum()`](https://myominnoo.github.io/mStats/reference/stsummary.md),
  [`stir()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  and
  [`stptime()`](https://myominnoo.github.io/mStats/reference/stsummary.md):
  describe declared survival data, summarize follow-up and Kaplan–Meier
  quartiles, compare two unadjusted incidence rates, and tabulate
  person-time and incidence rates.
- New vignettes cover agreement and diagnostic accuracy, and
  competing-risks survival analysis.
- [`probit()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`cloglog()`](https://myominnoo.github.io/mStats/reference/regress.md)
  and
  [`oprobit()`](https://myominnoo.github.io/mStats/reference/regress.md):
  binary probit and complementary log-log regression, and ordered probit
  regression.
- [`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md):
  binomial regression with risk-ratio or risk-difference output.
- [`nptrend()`](https://myominnoo.github.io/mStats/reference/ranksum.md):
  Cuzick-style nonparametric trend test across ordered groups.
- [`sts_generate()`](https://myominnoo.github.io/mStats/reference/sts.md):
  record-aligned Kaplan–Meier survival or Nelson–Aalen cumulative-hazard
  estimates after
  [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md).
- [`ltable()`](https://myominnoo.github.io/mStats/reference/stsummary.md):
  interval-based actuarial life tables after
  [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md).
- [`zip()`](https://myominnoo.github.io/mStats/reference/zero-inflated.md)
  and
  [`zinb()`](https://myominnoo.github.io/mStats/reference/zero-inflated.md):
  zero-inflated Poisson and negative-binomial count models with an
  intercept-only structural-zero equation.
- [`tobit()`](https://myominnoo.github.io/mStats/reference/censored-models.md)
  and
  [`intreg()`](https://myominnoo.github.io/mStats/reference/censored-models.md):
  normal regression for one- or two-sided censored outcomes and directly
  observed outcome intervals.
- [`stmh()`](https://myominnoo.github.io/mStats/reference/stsummary.md):
  Mantel–Haenszel summary incidence-rate ratios across strata after
  [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md).

Each addition is benchmarked against examples printed in Stata’s \[R\]
and \[ST\] manuals.

### New commands

- [`linktest()`](https://myominnoo.github.io/mStats/reference/specification.md),
  [`estat_ovtest()`](https://myominnoo.github.io/mStats/reference/specification.md)
  and
  [`estat_hettest()`](https://myominnoo.github.io/mStats/reference/specification.md):
  link test, Ramsey’s RESET test and the Breusch–Pagan/Cook–Weisberg
  test, with `rhs` and multiple-testing adjustments.
- [`kap()`](https://myominnoo.github.io/mStats/reference/kap.md):
  Cohen’s kappa for two raters, with Stata’s `w` and `w2` weights or
  your own matrix.
- [`roctab()`](https://myominnoo.github.io/mStats/reference/roc.md) and
  [`roccomp()`](https://myominnoo.github.io/mStats/reference/roc.md):
  nonparametric ROC area with DeLong standard errors, and the test
  comparing correlated areas.
- [`stci()`](https://myominnoo.github.io/mStats/reference/stci.md):
  percentiles, restricted and extended means of survival time.
- [`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md):
  Fine and Gray’s competing-risks regression.
- [`marginsplot()`](https://myominnoo.github.io/mStats/reference/postestimation.md):
  plot margins and contrasts.

### Changes

- [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  gains `contrast = TRUE` (each level against the first, with a joint
  Wald test, as `margins r.x, contrast` does) and `over =`.

### Documentation

- The README is rewritten for version 4, and the website at
  <https://myominnoo.github.io/mStats/> groups help pages by Stata
  manual.
- `guides/command-inventory.md` lists every entry in Stata’s \[D\],
  \[R\] and \[ST\] manuals and whether mStats, base R or the tidyverse
  covers it.

## mStats 4.1.0

Model checking and a descriptive Table 1. Values are checked against the
examples printed in Stata’s manuals (see `benchmarks/RESULTS.md`).

### New commands

- [`estat_gof()`](https://myominnoo.github.io/mStats/reference/estat.md):
  Pearson goodness of fit over covariate patterns, and the
  Hosmer–Lemeshow test with `group =`, after
  [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md)
  and
  [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md).
- [`estat_classification()`](https://myominnoo.github.io/mStats/reference/estat.md),
  [`lroc()`](https://myominnoo.github.io/mStats/reference/estat.md) and
  [`lsens()`](https://myominnoo.github.io/mStats/reference/estat.md):
  classification table, ROC curve and area, sensitivity and specificity
  by cutoff.
- [`estat_ic()`](https://myominnoo.github.io/mStats/reference/estat.md):
  AIC and BIC for one or several models.
- [`estat_vif()`](https://myominnoo.github.io/mStats/reference/estat.md):
  variance inflation factors after
  [`regress()`](https://myominnoo.github.io/mStats/reference/regress.md).
- [`estat_phtest()`](https://myominnoo.github.io/mStats/reference/estat.md):
  test of proportional hazards after
  [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md),
  with Stata’s approximate-variance chi-squared (which differs from
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)).
- [`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md):
  Table 1, with mean (SD) or n (%) and optional tests; columns come from
  [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html).

All take the fitted model (or data) first, so they work at the end of a
pipe.

### `predict()`

- After
  [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  and
  [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md):
  `"pearson"`, `"deviance"`, `"rstandard"`, `"hat"`, `"dx2"`,
  `"ddeviance"`, `"dbeta"` and `"number"`, computed per covariate
  pattern as Stata does.
- After
  [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  and
  [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md):
  `"pearson"` and `"deviance"`.
- After
  [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md):
  `"csnell"`, `"mgale"` and `"schoenfeld"`.

### Documentation

- New vignette, “Checking a logistic model”.

## mStats 4.0.0

mStats 4.0.0 is a rebuild. Each command now follows its Stata
counterpart’s help page, and its numbers are checked against values
printed in Stata’s manuals (see `benchmarks/RESULTS.md`). Code written
for 3.x will need changes.

### Breaking changes

#### Removed or renamed functions

| 3.x | 4.0.0 |
|----|----|
| [`append()`](https://rdrr.io/r/base/append.html) | [`append_data()`](https://myominnoo.github.io/mStats/reference/append_data.md) |
| `coder()`, [`cut()`](https://rdrr.io/r/base/cut.html) | [`recode_vars()`](https://myominnoo.github.io/mStats/reference/recode_vars.md), or [`egen()`](https://myominnoo.github.io/mStats/reference/egen.md) with [`cut()`](https://rdrr.io/r/base/cut.html) |
| `label()` | [`label_data()`](https://myominnoo.github.io/mStats/reference/labels.md), [`label_variable()`](https://myominnoo.github.io/mStats/reference/labels.md), [`label_define()`](https://myominnoo.github.io/mStats/reference/labels.md), [`label_values()`](https://myominnoo.github.io/mStats/reference/labels.md) |
| `tag_duplicates()` | `duplicates(action = "tag")` |
| `N_()`, `n_()` | [`dplyr::n()`](https://dplyr.tidyverse.org/reference/context.html) and [`dplyr::row_number()`](https://dplyr.tidyverse.org/reference/row_number.html), or `seq_len(nrow(data))` |

#### Grouping uses `dplyr::group_by()`

Work that Stata repeats with `by varlist:` is done on grouped data:

``` r

auto |>
  dplyr::group_by(foreign) |>
  summ(mpg)
```

- [`egen()`](https://myominnoo.github.io/mStats/reference/egen.md),
  [`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md)
  and
  [`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md)
  no longer have a `by` argument. Group the data first. For
  [`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md),
  one grouping variable gives a single table with a section per group
  and a total, as Stata’s [`by()`](https://rdrr.io/r/base/by.html)
  option does.
- `by =` stays where it defines the comparison or the strata of a single
  estimate:
  [`ttest()`](https://myominnoo.github.io/mStats/reference/ttest.md),
  [`prtest()`](https://myominnoo.github.io/mStats/reference/ttest.md),
  [`ranksum()`](https://myominnoo.github.io/mStats/reference/ranksum.md),
  [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`ir()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`dstdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md)
  and
  [`istdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md).

#### `tab()`

- Each variable gets its own one-way table, as with Stata’s `tab1`:
  `tab(auto, rep78, foreign)`.
- For a two-way table, group by the column variable:
  `auto |> dplyr::group_by(foreign) |> tab(rep78)` is Stata’s
  `tabulate rep78 foreign`. Earlier grouping variables split the output
  into separate tables, as `by a: tabulate b c` does.
- `row`, `col`, `cell`, `expected`, `chi2`, `lrchi2`, `V` and `exact`
  need grouped data.
- The result’s `table` has a new `variable` column.

### New commands

- Data:
  [`describe()`](https://myominnoo.github.io/mStats/reference/describe.md),
  [`codebook()`](https://myominnoo.github.io/mStats/reference/codebook.md),
  [`inspect()`](https://myominnoo.github.io/mStats/reference/inspect.md),
  [`count_obs()`](https://myominnoo.github.io/mStats/reference/count_obs.md),
  [`list_obs()`](https://myominnoo.github.io/mStats/reference/list_obs.md),
  [`duplicates()`](https://myominnoo.github.io/mStats/reference/duplicates.md),
  [`encode()`](https://myominnoo.github.io/mStats/reference/encode.md),
  [`decode()`](https://myominnoo.github.io/mStats/reference/encode.md),
  [`merge_data()`](https://myominnoo.github.io/mStats/reference/merge_data.md),
  [`append_data()`](https://myominnoo.github.io/mStats/reference/append_data.md),
  [`reshape_long()`](https://myominnoo.github.io/mStats/reference/reshape.md),
  [`reshape_wide()`](https://myominnoo.github.io/mStats/reference/reshape.md),
  [`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md),
  [`egen()`](https://myominnoo.github.io/mStats/reference/egen.md),
  [`recode_vars()`](https://myominnoo.github.io/mStats/reference/recode_vars.md),
  and the `label_*()` family.
- Summaries and tests:
  [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md),
  [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md),
  [`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md),
  [`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md),
  [`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md),
  [`ttest()`](https://myominnoo.github.io/mStats/reference/ttest.md),
  [`ttesti()`](https://myominnoo.github.io/mStats/reference/ttest.md),
  [`prtest()`](https://myominnoo.github.io/mStats/reference/ttest.md),
  [`prtesti()`](https://myominnoo.github.io/mStats/reference/ttest.md),
  [`ranksum()`](https://myominnoo.github.io/mStats/reference/ranksum.md),
  [`signrank()`](https://myominnoo.github.io/mStats/reference/ranksum.md),
  [`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md),
  [`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md),
  and the `ci_*()` and `cii_*()` confidence intervals.
- Epidemiology:
  [`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`csi()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`cci()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`ir()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`iri()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`mcc()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`mcci()`](https://myominnoo.github.io/mStats/reference/epitab.md),
  [`tabodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md),
  [`mhodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md),
  [`dstdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md),
  [`istdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md).
- Models:
  [`regress()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md),
  with
  [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md),
  [`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  and
  [`test_parm()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  afterwards.
- Survival:
  [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md),
  [`stsplit()`](https://myominnoo.github.io/mStats/reference/stset.md),
  [`sts_list()`](https://myominnoo.github.io/mStats/reference/sts.md),
  [`sts_graph()`](https://myominnoo.github.io/mStats/reference/sts.md),
  [`sts_test()`](https://myominnoo.github.io/mStats/reference/sts.md),
  [`strate()`](https://myominnoo.github.io/mStats/reference/sts.md),
  [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md),
  [`streg()`](https://myominnoo.github.io/mStats/reference/stcox.md).

### Speed

- [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  and
  [`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  compute the information matrix exactly instead of by numerical
  differences;
  [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  does so for its coefficients.
  [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  is about 2.5 times and
  [`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  about 4.5 times faster than before,
  [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  twice as fast.
- [`streg()`](https://myominnoo.github.io/mStats/reference/stcox.md)
  reuses the log times between iterations and skips the delayed-entry
  terms when nothing enters late, which makes it over 3 times faster.

### Documentation

- 22 vignettes follow UCLA OARC’s Stata Learning Modules the R way, with
  tidyverse code: describing data, subsets, missing values, syntax,
  statistical tests, help, reading and saving files, text data, dates,
  labels, creating variables, keeping and dropping, collapsing, working
  across variables, combining data, reshaping both ways, and five on
  graphics with ggplot2.
