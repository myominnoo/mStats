# Heterogeneity and meta-regression

> AI check · passed 3 Dec 2026 Human review · pending

Study-level variation can reflect different populations, settings, and
methods. This lesson summarizes heterogeneity, compares prespecified
groups, and fits a study-level moderator model. The small dataset is
fictional.

## Declare study effects and moderators

``` r

library(mStats)
#> 
#> Attaching package: 'mStats'
#> The following object is masked from 'package:utils':
#> 
#>     zip
studies <- data.frame(
  study = paste("Study", LETTERS[1:10]),
  yi = c(.12, .25, .08, .62, .55, .41, .73, .36, .81, .49),
  sei = c(.12, .16, .11, .18, .15, .14, .21, .13, .20, .17),
  setting = factor(rep(c("Community", "Clinic"), each = 5)),
  dose = c(1, 1, 2, 2, 3, 1, 2, 2, 3, 3)
)
effects <- meta_set(studies, yi, sei, study, measure = "GEN",
                    effect_label = "Generic effect")
```

## Quantify heterogeneity

``` r

pooled <- meta_summarize(effects, model = "random", method = "REML",
                         prediction = TRUE)
report_stats(pooled)
#>   studies  model method       tau2       I2       H2        Q Q_df         Q_p
#> 1      10 random   REML 0.03540969 61.73477 2.613338 23.52005    9 0.005128213
#>   level
#> 1    95
```

`Q` tests whether the observed dispersion exceeds sampling variation
under a common-effect model. `I2` describes the proportion of observed
variation associated with between-study heterogeneity, while `tau2`
estimates the between-study variance. None identifies the source of that
variation.

## Compare prespecified subgroups

``` r

by_setting <- meta_subgroup(effects, setting, model = "random",
                            method = "REML")
by_setting
#> Meta-analysis by subgroup: setting
#> Model: random (REML)
#> Between-subgroup test: Q(1) = 6.565041; p = 0.01040014
#> -------------------------------------------------------------------
#> Group     | Studies   Estimate   Std. err.         [conf. interval]
#> -------------------------------------------------------------------
#> Clinic    |       5  0.5094104  0.08098417   [0.3506843, 0.6681364]
#> Community |       5  0.3012199   0.1092488  [0.08709625, 0.5153435]
#> -------------------------------------------------------------------
report_table(by_setting)
#>       group studies  estimate         se      lower     upper        tau2
#> 1    Clinic       5 0.5094104 0.08098417 0.35068430 0.6681364 0.006119101
#> 2 Community       5 0.3012199 0.10924876 0.08709625 0.5153435 0.039179493
#>           Q       I2
#> 1  5.178194 22.75298
#> 2 11.776811 66.03495
report_stats(by_setting)
#>   groups studies excluded  model method Q_between Q_between_df Q_between_p
#> 1      2      10        0 random   REML  6.565041            1  0.01040014
```

The between-subgroup test compares study groups. It is not a randomized
comparison: setting may be associated with dose, risk of bias, or other
study features.

## Fit a study-level meta-regression

``` r

reg <- meta_regress(effects, ~ dose + setting, model = "random",
                    method = "REML")
reg
#> Meta-regression
#> Model: random (REML)
#> Number of studies = 10
#> Residual heterogeneity: tau-squared = 0.01676615; Q(7) = 6.776228; p = 0.4525451
#> ----------------------------------------------------------------
#> Term             |   Estimate   Std. err.          z       P>|z|
#> ----------------------------------------------------------------
#> (Intercept)      |  0.2144799   0.2012037   1.065984    0.286431
#> dose             |  0.1455803  0.08445997    1.72366  0.08476922
#> settingCommunity | -0.1858217   0.1301999  -1.427203   0.1535213
#> ----------------------------------------------------------------
#> -------------------------------------------
#> Term             |         [conf. interval]
#> -------------------------------------------
#> (Intercept)      |  [-0.1798721, 0.6088319]
#> dose             | [-0.01995822, 0.3111188]
#> settingCommunity | [-0.4410089, 0.06936541]
#> -------------------------------------------
report_table(reg)
#>                              term   estimate         se statistic          p
#> (Intercept)           (Intercept)  0.2144799 0.20120369  1.065984 0.28643099
#> dose                         dose  0.1455803 0.08445997  1.723660 0.08476922
#> settingCommunity settingCommunity -0.1858217 0.13019991 -1.427203 0.15352134
#>                        lower      upper
#> (Intercept)      -0.17987212 0.60883186
#> dose             -0.01995822 0.31111879
#> settingCommunity -0.44100886 0.06936541
```

The coefficients describe associations between study characteristics and
study effects. They do not estimate individual-level treatment
interactions. With few studies, moderator estimates are unstable; keep
the model small and define moderators before examining results.

## Export a coefficient table

``` r

gt::gt(report_table(reg)) |>
  gt::fmt_number(columns = c(estimate, se, lower, upper), decimals = 2) |>
  gt::tab_header(title = "Study-level meta-regression")
```

| Study-level meta-regression |          |      |           |            |       |       |
|-----------------------------|----------|------|-----------|------------|-------|-------|
| term                        | estimate | se   | statistic | p          | lower | upper |
| (Intercept)                 | 0.21     | 0.20 | 1.065984  | 0.28643099 | −0.18 | 0.61  |
| dose                        | 0.15     | 0.08 | 1.723660  | 0.08476922 | −0.02 | 0.31  |
| settingCommunity            | −0.19    | 0.13 | -1.427203 | 0.15352134 | −0.44 | 0.07  |

## Limits to keep in view

Subgroup analyses and meta-regression use aggregate study-level
information and are vulnerable to ecological bias and confounding.
Statistical evidence for heterogeneity does not justify post hoc
searches across many moderators.
