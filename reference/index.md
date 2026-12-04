# Package index

## Exploring data

Stata’s \[D\] and \[R\] commands for a first look at a dataset.

- [`describe()`](https://myominnoo.github.io/mStats/reference/describe.md)
  [`print(`*`<mstats_describe>`*`)`](https://myominnoo.github.io/mStats/reference/describe.md)
  [`as.data.frame(`*`<mstats_describe>`*`)`](https://myominnoo.github.io/mStats/reference/describe.md)
  : Describe the variables in a data frame
- [`codebook()`](https://myominnoo.github.io/mStats/reference/codebook.md)
  [`print(`*`<mstats_codebook>`*`)`](https://myominnoo.github.io/mStats/reference/codebook.md)
  [`as.data.frame(`*`<mstats_codebook>`*`)`](https://myominnoo.github.io/mStats/reference/codebook.md)
  : Describe the contents of variables
- [`inspect()`](https://myominnoo.github.io/mStats/reference/inspect.md)
  [`print(`*`<mstats_inspect>`*`)`](https://myominnoo.github.io/mStats/reference/inspect.md)
  : Quick look at numeric variables
- [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md)
  [`print(`*`<mstats_summ>`*`)`](https://myominnoo.github.io/mStats/reference/summ.md)
  [`as.data.frame(`*`<mstats_report>`*`)`](https://myominnoo.github.io/mStats/reference/summ.md)
  : Summary statistics
- [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md)
  [`print(`*`<mstats_tab>`*`)`](https://myominnoo.github.io/mStats/reference/tab.md)
  : One-way and two-way tabulation
- [`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md)
  [`print(`*`<mstats_tabstat>`*`)`](https://myominnoo.github.io/mStats/reference/tabstat.md)
  : Table of chosen statistics
- [`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md)
  [`print(`*`<mstats_table_stat>`*`)`](https://myominnoo.github.io/mStats/reference/table_stat.md)
  : Table of statistics by category
- [`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md)
  [`print(`*`<mstats_dtable>`*`)`](https://myominnoo.github.io/mStats/reference/dtable.md)
  : Table of descriptive statistics (Table 1)
- [`total()`](https://myominnoo.github.io/mStats/reference/total.md) :
  Estimate Unweighted Totals
- [`count_obs()`](https://myominnoo.github.io/mStats/reference/count_obs.md)
  [`print(`*`<mstats_count>`*`)`](https://myominnoo.github.io/mStats/reference/count_obs.md)
  : Count observations
- [`list_obs()`](https://myominnoo.github.io/mStats/reference/list_obs.md)
  [`print(`*`<mstats_list>`*`)`](https://myominnoo.github.io/mStats/reference/list_obs.md)
  : List observations
- [`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md)
  [`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md)
  : Correlations

## Managing data

- [`egen()`](https://myominnoo.github.io/mStats/reference/egen.md) :
  Extensions to generate
- [`recode_vars()`](https://myominnoo.github.io/mStats/reference/recode_vars.md)
  : Recode numeric variables
- [`label_data()`](https://myominnoo.github.io/mStats/reference/labels.md)
  [`label_variable()`](https://myominnoo.github.io/mStats/reference/labels.md)
  [`label_define()`](https://myominnoo.github.io/mStats/reference/labels.md)
  [`label_values()`](https://myominnoo.github.io/mStats/reference/labels.md)
  : Label data, variables and values
- [`encode()`](https://myominnoo.github.io/mStats/reference/encode.md)
  [`decode()`](https://myominnoo.github.io/mStats/reference/encode.md) :
  Convert between text and labelled numbers
- [`duplicates()`](https://myominnoo.github.io/mStats/reference/duplicates.md)
  [`print(`*`<mstats_duplicates>`*`)`](https://myominnoo.github.io/mStats/reference/duplicates.md)
  : Report, tag or drop duplicate observations
- [`merge_data()`](https://myominnoo.github.io/mStats/reference/merge_data.md)
  : Merge two data frames
- [`append_data()`](https://myominnoo.github.io/mStats/reference/append_data.md)
  : Append data frames
- [`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md)
  : Make a dataset of summary statistics
- [`expandcl()`](https://myominnoo.github.io/mStats/reference/expandcl.md)
  : Expand Whole Clusters
- [`reshape_long()`](https://myominnoo.github.io/mStats/reference/reshape.md)
  [`reshape_wide()`](https://myominnoo.github.io/mStats/reference/reshape.md)
  : Reshape between wide and long

## Statistical tests and intervals

- [`ttest()`](https://myominnoo.github.io/mStats/reference/ttest.md)
  [`ttesti()`](https://myominnoo.github.io/mStats/reference/ttest.md)
  [`prtest()`](https://myominnoo.github.io/mStats/reference/ttest.md)
  [`prtesti()`](https://myominnoo.github.io/mStats/reference/ttest.md) :
  Tests of means and proportions
- [`proportion()`](https://myominnoo.github.io/mStats/reference/proportion.md)
  : Estimate Category Proportions
- [`ratio()`](https://myominnoo.github.io/mStats/reference/ratio.md) :
  Estimate a Ratio of Sample Totals
- [`ranksum()`](https://myominnoo.github.io/mStats/reference/ranksum.md)
  [`signrank()`](https://myominnoo.github.io/mStats/reference/ranksum.md)
  [`nptrend()`](https://myominnoo.github.io/mStats/reference/ranksum.md)
  : Rank tests
- [`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md)
  [`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md)
  : Analysis of variance
- [`ci_means()`](https://myominnoo.github.io/mStats/reference/ci.md)
  [`ci_proportions()`](https://myominnoo.github.io/mStats/reference/ci.md)
  [`ci_variances()`](https://myominnoo.github.io/mStats/reference/ci.md)
  [`cii_means()`](https://myominnoo.github.io/mStats/reference/ci.md)
  [`cii_proportions()`](https://myominnoo.github.io/mStats/reference/ci.md)
  [`cii_variances()`](https://myominnoo.github.io/mStats/reference/ci.md)
  : Confidence intervals
- [`kap()`](https://myominnoo.github.io/mStats/reference/kap.md)
  [`print(`*`<mstats_kap>`*`)`](https://myominnoo.github.io/mStats/reference/kap.md)
  : Interrater agreement
- [`symmetry()`](https://myominnoo.github.io/mStats/reference/symmetry.md)
  : Symmetry and Marginal Homogeneity Tests for Paired Categories
- [`roctab()`](https://myominnoo.github.io/mStats/reference/roc.md)
  [`roccomp()`](https://myominnoo.github.io/mStats/reference/roc.md)
  [`print(`*`<mstats_roctab>`*`)`](https://myominnoo.github.io/mStats/reference/roc.md)
  [`print(`*`<mstats_roccomp>`*`)`](https://myominnoo.github.io/mStats/reference/roc.md)
  : Nonparametric ROC analysis

## Power and sample size

Stata’s \[PSS\] commands for planning a study.

- [`power_twomeans()`](https://myominnoo.github.io/mStats/reference/power.md)
  [`power_twoproportions()`](https://myominnoo.github.io/mStats/reference/power.md)
  [`power_cox()`](https://myominnoo.github.io/mStats/reference/power.md)
  [`print(`*`<mstats_power>`*`)`](https://myominnoo.github.io/mStats/reference/power.md)
  : Power and sample size

## Measurement and effect sizes

- [`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
  [`icc()`](https://myominnoo.github.io/mStats/reference/measurement.md)
  [`esize()`](https://myominnoo.github.io/mStats/reference/measurement.md)
  : Scale reliability, intraclass correlation, and standardized mean
  differences

## Meta-analysis

Prepare study-level effect sizes for meta-analysis.

- [`meta_set()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_esize()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_summarize()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_forestplot()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_funnelplot()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_regress()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_bias()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_trimfill()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_update()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_query()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  [`meta_subgroup()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
  : Prepare effect sizes for meta-analysis

## Epidemiology

Stata’s \[Epi\] tables.

- [`regress()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`probit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`cloglog()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`oprobit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  : Regression models
- [`ir()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`iri()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`csi()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`cci()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`mcc()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`mcci()`](https://myominnoo.github.io/mStats/reference/epitab.md)
  [`reri()`](https://myominnoo.github.io/mStats/reference/epitab.md) :
  Tables for epidemiologists
- [`tabodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md)
  [`mhodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md)
  : Odds by exposure level
- [`dstdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md)
  [`istdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md)
  : Direct and indirect standardization
- [`epi_curve()`](https://myominnoo.github.io/mStats/reference/epi_curve.md)
  [`print(`*`<mstats_epi_curve>`*`)`](https://myominnoo.github.io/mStats/reference/epi_curve.md)
  : Onsets by time interval for an epidemic curve

## Regression models

- [`regress()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`probit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`cloglog()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`oprobit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  : Regression models
- [`stepwise()`](https://myominnoo.github.io/mStats/reference/stepwise.md)
  [`print(`*`<mstats_stepwise>`*`)`](https://myominnoo.github.io/mStats/reference/stepwise.md)
  : Stepwise model-term selection
- [`brier()`](https://myominnoo.github.io/mStats/reference/brier.md) :
  Brier Score Decomposition
- [`fp_generate()`](https://myominnoo.github.io/mStats/reference/fp_generate.md)
  : Generate Fractional-Polynomial Terms
- [`fp_search()`](https://myominnoo.github.io/mStats/reference/fp_search.md)
  : Search Fractional-Polynomial Models
- [`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md) :
  Multivariable Fractional-Polynomial Selection
- [`makespline()`](https://myominnoo.github.io/mStats/reference/makespline.md)
  : Generate Linear Spline Basis Columns
- [`tpoisson()`](https://myominnoo.github.io/mStats/reference/tpoisson.md)
  : Truncated Poisson regression
- [`tnbreg()`](https://myominnoo.github.io/mStats/reference/tnbreg.md) :
  Truncated negative-binomial regression
- [`pwmean()`](https://myominnoo.github.io/mStats/reference/pwmean.md) :
  Pairwise Comparisons of Means
- [`pwcompare()`](https://myominnoo.github.io/mStats/reference/pwcompare.md)
  : Pairwise Comparisons of Model Margins
- [`zip()`](https://myominnoo.github.io/mStats/reference/zero-inflated.md)
  [`zinb()`](https://myominnoo.github.io/mStats/reference/zero-inflated.md)
  : Zero-inflated count regression
- [`tobit()`](https://myominnoo.github.io/mStats/reference/censored-models.md)
  [`intreg()`](https://myominnoo.github.io/mStats/reference/censored-models.md)
  : Tobit and interval regression
- [`predict(`*`<mstats_fit>`*`)`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  [`test_parm()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  [`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  [`marginsplot()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  [`print(`*`<mstats_margins_contrast>`*`)`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  : After estimation
- [`estat_gof()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`estat_classification()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`lroc()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`lsens()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`estat_ic()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`estat_vif()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`estat_phtest()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`estat_brant()`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_gof>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_classification>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_lroc>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_lsens>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_ic>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_vif>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_phtest>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  [`print(`*`<mstats_brant>`*`)`](https://myominnoo.github.io/mStats/reference/estat.md)
  : Checking a fitted model
- [`lrtest()`](https://myominnoo.github.io/mStats/reference/lrtest.md)
  [`print(`*`<mstats_lrtest>`*`)`](https://myominnoo.github.io/mStats/reference/lrtest.md)
  : Likelihood-ratio test of nested models
- [`linktest()`](https://myominnoo.github.io/mStats/reference/specification.md)
  [`estat_ovtest()`](https://myominnoo.github.io/mStats/reference/specification.md)
  [`estat_hettest()`](https://myominnoo.github.io/mStats/reference/specification.md)
  [`print(`*`<mstats_ovtest>`*`)`](https://myominnoo.github.io/mStats/reference/specification.md)
  [`print(`*`<mstats_hettest>`*`)`](https://myominnoo.github.io/mStats/reference/specification.md)
  : Specification and heteroskedasticity tests

## Survival analysis

Stata’s \[ST\] commands.

- [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md)
  [`stsplit()`](https://myominnoo.github.io/mStats/reference/stset.md) :
  Declare and split survival-time data
- [`stdescribe()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  [`stsum()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  [`stvary()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  [`stir()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  [`stmh()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  [`ltable()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  [`stptime()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
  : Describe, summarize and compare survival-time data
- [`sts_list()`](https://myominnoo.github.io/mStats/reference/sts.md)
  [`sts_test()`](https://myominnoo.github.io/mStats/reference/sts.md)
  [`sts_graph()`](https://myominnoo.github.io/mStats/reference/sts.md)
  [`sts_generate()`](https://myominnoo.github.io/mStats/reference/sts.md)
  [`strate()`](https://myominnoo.github.io/mStats/reference/sts.md) :
  Survivor functions, tests and rates
- [`stci()`](https://myominnoo.github.io/mStats/reference/stci.md)
  [`print(`*`<mstats_stci>`*`)`](https://myominnoo.github.io/mStats/reference/stci.md)
  : Percentiles and means of survival time
- [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md)
  [`streg()`](https://myominnoo.github.io/mStats/reference/stcox.md)
  [`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md) :
  Survival regression
- [`stintreg()`](https://myominnoo.github.io/mStats/reference/stintreg.md)
  : Parametric Regression for Interval-Censored Event Times
- [`stintcox()`](https://myominnoo.github.io/mStats/reference/stintcox.md)
  : Semiparametric Cox Regression for Interval-Censored Data
- [`stcurve()`](https://myominnoo.github.io/mStats/reference/stcurve.md)
  : Plot survival curves after survival regression
- [`stmc()`](https://myominnoo.github.io/mStats/reference/stmc.md) :
  Mantel-Cox Rate Ratios

## Helpers

- [`reexports`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`all_of`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`any_of`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`contains`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`ends_with`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`everything`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`last_col`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`matches`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`num_range`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`starts_with`](https://myominnoo.github.io/mStats/reference/reexports.md)
  [`where`](https://myominnoo.github.io/mStats/reference/reexports.md) :
  Selection helpers
- [`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
  [`report_stats()`](https://myominnoo.github.io/mStats/reference/reporting.md)
  [`tidy(`*`<mstats_fit>`*`)`](https://myominnoo.github.io/mStats/reference/reporting.md)
  [`glance(`*`<mstats_fit>`*`)`](https://myominnoo.github.io/mStats/reference/reporting.md)
  : Extract model and report data for downstream tools
