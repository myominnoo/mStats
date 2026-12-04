# Regression models

Modelled on Stata's `regress`, `logit`, `logistic`, `poisson`, `nbreg`,
`ologit`, `oprobit`, `mlogit`, `clogit` and `glm`. `probit` and
`cloglog` fit binary models with their respective links.

## Usage

``` r
regress(data, ..., vce = "default", cluster = NULL, weight = NULL,
        noconstant = FALSE, beta = FALSE, level = 95,
        weight_type = c("frequency", "analytic"))
logit(data, ..., or = FALSE, vce = "default", cluster = NULL, weight = NULL,
      noconstant = FALSE, level = 95)
logistic(data, ..., vce = "default", cluster = NULL, weight = NULL,
         noconstant = FALSE, level = 95)
binreg(data, ..., measure = c("rr", "rd"), vce = "default", cluster = NULL,
       weight = NULL, noconstant = FALSE, level = 95)
probit(data, ..., vce = "default", cluster = NULL, weight = NULL,
       noconstant = FALSE, level = 95)
cloglog(data, ..., vce = "default", cluster = NULL, weight = NULL,
        noconstant = FALSE, level = 95)
poisson_reg(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
            vce = "default", cluster = NULL, weight = NULL,
            noconstant = FALSE, level = 95)
nbreg(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
      vce = "default", cluster = NULL, weight = NULL, noconstant = FALSE,
      level = 95)
ologit(data, ..., or = FALSE, vce = "default", cluster = NULL, weight = NULL,
       level = 95)
oprobit(data, ..., vce = "default", cluster = NULL, weight = NULL,
        level = 95)
mlogit(data, ..., base = NULL, rrr = FALSE, vce = "default", cluster = NULL,
       weight = NULL, noconstant = FALSE, level = 95)
clogit_reg(data, ..., group, or = FALSE, level = 95)
glm_reg(data, ..., family = "gaussian", link = NULL, trials = NULL,
        eform = FALSE, exposure = NULL, offset = NULL, vce = "default",
        cluster = NULL, weight = NULL, noconstant = FALSE, k = 1, level = 95)
```

## Arguments

- data:

  A data frame.

- ...:

  Either a formula, or the outcome followed by predictors. Wrap
  categorical predictors in
  [`factor()`](https://rdrr.io/r/base/factor.html).

- vce:

  `"default"` or `"robust"`.

- cluster:

  A cluster variable.

- weight:

  A frequency- or analytic-weight variable for `regress()`; a
  frequency-weight variable for the other commands.

- weight_type:

  For `regress()`, interpret `weight` as a frequency or analytic weight.

- noconstant:

  Leave out the constant.

- beta:

  Report standardized coefficients.

- or, irr, rrr, eform:

  Report exponentiated coefficients.

- measure:

  For `binreg()`, `"rr"` for risk ratios or `"rd"` for risk differences.

- exposure, offset:

  Exposure time, or an offset.

- base:

  Base outcome; the most frequent by default.

- group:

  Variable identifying matched groups.

- family, link, trials, k:

  Distribution, link, binomial trials and the negative binomial
  constant.

- level:

  Confidence level in percent.

## Details

Value labels are ignored: a labelled number is continuous unless wrapped
in [`factor()`](https://rdrr.io/r/base/factor.html). Collinear
predictors are omitted. Analytic weights are supported by `regress()`
and normalized to sum to the estimation sample size. Other commands
support only frequency weights; `clogit_reg` has neither weights nor
robust errors. Grouped data are not accepted.

## Value

A fit with a coefficient `table` and model `stats`; `coef`, `vcov`,
`nobs`, `logLik` and `predict` work on it.

## Examples

``` r
fit <- regress(mtcars, mpg, wt, factor(cyl))
fit
#> Linear regression
#> Number of obs = 32
#> F(3, 28) = 48.08
#> Prob > F = 0.0000
#> R-squared = 0.8374
#> Adj R-squared = 0.8200
#> Root MSE = 2.556914
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 942.9885   3  314.3295
#> Residual | 183.0586  28  6.537809
#>    Total | 1126.047  31   36.3241
#> ---------------------------------
#> -------------------------------------------------------------------------
#>         Term | Coefficient  Std. err.      t  P>|.|    [95% CI          ]
#> -------------------------------------------------------------------------
#>  (Intercept) |    33.99079   1.887793  18.01  0.000   30.12382   37.85776
#>           wt |   -3.205613  0.7538957  -4.25  0.000  -4.749898  -1.661328
#> factor(cyl)6 |   -4.255582   1.386073  -3.07  0.005  -7.094824  -1.416341
#> factor(cyl)8 |    -6.07086   1.652288  -3.67  0.001  -9.455418  -2.686301
#> -------------------------------------------------------------------------
logistic(mtcars, am ~ wt + hp)
#> Logistic regression
#> Number of obs = 32
#> LR chi2(2) = 33.17
#> Prob > chi2 = 0.0000
#> Log likelihood = -5.029555
#> Pseudo R2 = 0.7673
#> --------------------------------------------------------------------
#>        Term |   Odds ratio     Std. err.      z  P>|.|       [95% CI
#> --------------------------------------------------------------------
#> (Intercept) |    156145484    1162278030   2.53  0.011      72.03789
#>          wt | 0.0003085967  0.0009469832  -2.63  0.008  7.539286e-07
#>          hp |     1.036921    0.01838891   2.04  0.041      1.001498
#> --------------------------------------------------------------------
#> --------------------------
#>        Term |            ]
#> --------------------------
#> (Intercept) | 3.384526e+14
#>          wt |    0.1263143
#>          hp |     1.073596
#> --------------------------
#> Note: _cons (Intercept) estimates baseline odds.
```
