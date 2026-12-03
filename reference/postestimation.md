# After estimation

Modelled on Stata's `predict`, `test`, `lincom` and `margins`.

## Usage

``` r
# S3 method for class 'mstats_fit'
predict(object, newdata = NULL, type = NULL,
        outcome = NULL, ...)
test_parm(fit, ...)
lincom(fit, expression, eform = FALSE, level = 95)
margins(fit, ..., dydx = NULL, at = NULL, atmeans = FALSE, outcome = NULL,
        level = 95)
```

## Arguments

- object, fit:

  A model from an mStats command.

- newdata:

  New data; by default the data used for the fit.

- type:

  For example `"xb"`, `"pr"`, `"n"`, `"residuals"`, `"stdp"`,
  `"leverage"` or `"cooksd"`. After `logit` and `logistic` also
  `"pearson"`, `"deviance"`, `"rstandard"`, `"hat"`, `"dx2"`,
  `"ddeviance"`, `"dbeta"` and `"number"` (covariate pattern), computed
  per covariate pattern; after `poisson_reg` and `glm_reg`, `"pearson"`
  and `"deviance"`; after `stcox`, `"csnell"`, `"mgale"` and
  `"schoenfeld"` (a data frame, one column per covariate, `NA` for
  censored rows). These residual types are for the estimation data only.

- outcome:

  Outcome category of `ologit` or `mlogit`.

- ...:

  For `test_parm`, coefficient names, a term, or equalities as text. For
  `margins`, variables whose levels get predictive margins.

- expression:

  A linear combination of coefficients. Put backticks around names such
  as `` `factor(cyl)6` ``.

- eform:

  Report the exponentiated value.

- dydx:

  Variables for average marginal effects.

- at:

  Named list of values at which to evaluate.

- atmeans:

  Evaluate at the means of the predictors.

- level:

  Confidence level in percent.

## Details

`margins` uses the delta method and covers predictive margins and
marginal effects only; it has no contrasts, elasticities or `over()`.

## Value

A vector from `predict`; otherwise a report with a `table`.

## Examples

``` r
fit <- logit(mtcars, am, wt, hp)
head(predict(fit))
#> [1] 0.842335537 0.404782533 0.970240822 0.041728035 0.069388122 0.004988159
lincom(fit, 2 * wt + hp)
#> ----------------------------------------------------------------------
#> Combination |  Estimate  Std. err.      z  P>|.|    [95% CI          ]
#> ----------------------------------------------------------------------
#> 2 * wt + hp | -16.13069   6.123729  -2.63  0.008  -28.13298  -4.128407
#> ----------------------------------------------------------------------
test_parm(fit, "wt", "hp")
#> Hypothesis: wt
#> Hypothesis: hp
#> chi2(2) = 6.94
#> Prob > chi2 = 0.0311
margins(fit, dydx = "wt")
#> Marginal effects (delta method)
#> -------------------------------------------------------------------
#>   At |      dy/dx   Std. err.      z  P>|.|     [95% CI           ]
#> -------------------------------------------------------------------
#> d wt | -0.3595962  0.05714647  -6.29  0.000  -0.4716012  -0.2475912
#> -------------------------------------------------------------------
```
