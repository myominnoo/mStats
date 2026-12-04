# Pairwise Comparisons of Model Margins

Compare margins of factor predictors from a fitted mStats model.

## Usage

``` r
pwcompare(fit, ..., mcompare = "noadjust", level = 95, control = NULL,
  display = "cieffects", sort = FALSE, at = NULL, over = NULL,
  asbalanced = TRUE, eform = FALSE, adjustall = FALSE)
```

## Arguments

- fit:

  A fitted mStats model.

- ...:

  One or more factor predictors in the fitted model.

- mcompare:

  Adjustment method: `noadjust`, `bonferroni`, `sidak`, `tukey`,
  `scheffe`, `snk`, `duncan`, or `dunnett`.

- level:

  Confidence level as a percentage.

- control:

  Optional displayed margin level to use as the Dunnett reference.
  Defaults to the first level.

- display:

  One of `cieffects`, `pveffects`, `effects`, `cimargins`, or
  compact-letter `groups`.

- sort:

  If `TRUE`, sort means or contrasts by their estimate.

- at:

  Optional named grid of predictor values, passed to
  [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md),
  for simple effects and reference settings.

- over:

  Optional model predictor that defines separate comparison sets.

- asbalanced:

  If `TRUE`, average equally over the levels of other factor predictors,
  as Stata's default reference grid does.

- eform:

  If `TRUE`, exponentiate contrast estimates, standard errors by the
  delta method, and confidence limits. Tests remain on the original
  contrast scale.

- adjustall:

  If `TRUE`, adjust Bonferroni or Sidak p-values and confidence limits
  over all comparisons from the requested terms.

## Value

An `mstats_pwcompare` report.
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
returns pairwise contrasts; the `means` component contains model
margins.

## Details

Factor main effects, simple effects at or over other predictors, and
joint cell comparisons using a specification such as `a:b` are
supported. Factor covariates are balanced by default; set
`asbalanced = FALSE` to average over observed covariate rows. Dunnett
comparisons use the optional `mvtnorm` package. Confidence limits for
Dunnett comparisons can differ slightly from Stata because of numerical
multivariate-t integration.

## Examples

``` r
fit <- regress(mtcars, mpg ~ factor(cyl))
pwcompare(fit, cyl, mcompare = "tukey")
#> 
#> -> cyl
#> cyl [tukey]
#> -------------------------------------------------------
#> Contrast | Difference  Std. err.      Lower       Upper
#> -------------------------------------------------------
#> 6 vs 4   |  -6.920779   1.558348  -10.76935   -3.072209
#> 8 vs 4   |  -11.56364   1.298623  -14.77078   -8.356494
#> 8 vs 6   |  -4.642857   1.492005  -8.327583  -0.9581313
#> -------------------------------------------------------
```
