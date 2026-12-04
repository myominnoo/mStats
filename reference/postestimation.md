# After estimation

Modelled on Stata's `predict`, `test`, `lincom` and `margins`.

## Usage

``` r
# S3 method for class 'mstats_fit'
predict(object, newdata = NULL, type = NULL,
        outcome = NULL, ...)
test_parm(fit, ...)
lincom(fit, expression, eform = FALSE, level = 95)
margins(fit, ..., dydx = NULL, at = NULL, atmeans = FALSE, over = NULL,
        contrast = FALSE, outcome = NULL, level = 95, asbalanced = FALSE)
marginsplot(x, ...)

# S3 method for class 'mstats_margins_contrast'
print(x, ...)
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
  censored rows). After `stintreg`, `"time"` gives median event time and
  `"xb"` gives the log-time location. After `stintcox`, `"hr"` gives
  hazard ratios and `"xb"` gives log hazard ratios. These residual types
  are for the estimation data only.

- outcome:

  Outcome category of `ologit` or `mlogit`.

- ...:

  For `test_parm`, coefficient names, a term, or equalities as text. For
  `margins`, variables whose levels get predictive margins. For
  `marginsplot`, graphical parameters.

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

- asbalanced:

  Balance factor covariates by averaging equally across their levels.
  Defaults to `FALSE` in `margins()`; Stata's `pwcompare` default is
  balanced.

- over:

  Name of a variable in the model: margins are computed within each of
  its groups, as Stata's `over()` does.

- contrast:

  Compare each level of the variables in `...` with the first, as
  Stata's `margins r.x, contrast` does, with a joint Wald test per
  variable.

- x:

  For `marginsplot`, the result of `margins`.

- level:

  Confidence level in percent.

## Details

`margins` uses the delta method. It covers predictive margins, marginal
effects, reference contrasts and `over()`; it has no elasticities.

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
fit2 <- logit(transform(mtcars, cyl = factor(cyl)), am ~ wt + cyl)
margins(fit2, cyl, contrast = TRUE)
#> Contrasts of predictive margins (delta method)
#> 
#> ----------------------
#>     | df  chi2  P>chi2
#> ----------------------
#> cyl |  2  8.24  0.0162
#> ----------------------
#> 
#> ------------------------------------------------------------
#> Contrast of  |  Contrast   Std. err.   [95% conf.  interval]
#> ------------------------------------------------------------
#> cyl (6 vs 4) | 0.1196151   0.0772999  -0.03188993  0.2711201
#> cyl (8 vs 4) | 0.2530739  0.09000787   0.07666174  0.4294861
#> ------------------------------------------------------------
marginsplot(margins(fit2, cyl))
```
