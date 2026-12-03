# Survival regression

Modelled on Stata's `stcox` and `streg`.

## Usage

``` r
stcox(data, ..., ties = "breslow", nohr = FALSE, strata = NULL,
      vce = "default", cluster = NULL, level = 95)
streg(data, ..., distribution = "weibull", time = FALSE, nohr = FALSE,
      vce = "default", cluster = NULL, noconstant = FALSE, level = 95)
```

## Arguments

- data:

  Data declared with
  [`stset`](https://myominnoo.github.io/mStats/reference/stset.md).

- ...:

  Predictors, or a one-sided formula.

- ties:

  `"breslow"` (Stata's default), `"efron"` or `"exactp"`.

- nohr:

  Report coefficients instead of hazard ratios.

- strata:

  Stratifying variable.

- vce, cluster:

  Robust or clustered errors. With an id, robust errors cluster on it.

- distribution:

  `"exponential"`, `"weibull"`, `"gompertz"`, `"lognormal"` or
  `"loglogistic"`.

- time:

  Accelerated failure-time form.

- noconstant:

  Leave out the constant.

- level:

  Confidence level in percent.

## Details

Time-varying covariates by option, frailty, ancillary-parameter models,
generalized gamma and weights are not supported.

## Value

A fit that works with
[`predict.mstats_fit`](https://myominnoo.github.io/mStats/reference/postestimation.md),
`test_parm` and `lincom`.

## Examples

``` r
lung <- survival::lung
lung$dead <- lung$status - 1
s <- stset(lung, time, failure = dead)
stcox(s, age, sex)
#> Cox regression with Breslow method for ties
#> Number of obs = 228
#> LR chi2(2) = 14.08
#> Prob > chi2 = 0.0009
#> Log likelihood = -743.0797
#> ------------------------------------------------------------------
#> Term | Haz. ratio    Std. err.      z  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------
#>  age |   1.017158  0.009380188   1.84  0.065  0.9989388    1.03571
#>  sex |  0.5989574    0.1003026  -3.06  0.002   0.431372  0.8316487
#> ------------------------------------------------------------------
#> Subjects = 228, failures = 165, time at risk = 69593
streg(s, age, sex, distribution = "weibull")
#> Weibull PH regression
#> Number of obs = 228
#> LR chi2(2) = 13.59
#> Prob > chi2 = 0.0011
#> Log likelihood = -272.826
#> Pseudo R2 = 0.0243
#> ---------------------------------------------------------------------
#>        Term |   Haz. ratio     Std. err.       z  P>|.|       [95% CI
#> ---------------------------------------------------------------------
#> (Intercept) | 0.0002432249  0.0001971087  -10.27  0.000  4.968175e-05
#>         age |     1.016388   0.009338606    1.77  0.077     0.9982482
#>         sex |    0.6024745     0.1006531   -3.03  0.002     0.4342418
#>       /ln_p |    0.2822953    0.06188327    4.56  0.000     0.1610064
#>           p |      1.32617    0.08206776                     1.174692
#>         1/p |    0.7540509    0.04666314                    0.6679217
#> ---------------------------------------------------------------------
#> -------------------------
#>        Term |           ]
#> -------------------------
#> (Intercept) | 0.001190746
#>         age |    1.034857
#>         sex |   0.8358833
#>       /ln_p |   0.4035843
#>           p |    1.497181
#>         1/p |   0.8512867
#> -------------------------
#> Subjects = 228, failures = 165, time at risk = 69593
```
