# Search Fractional-Polynomial Models

Search the standard one- and two-term fractional-polynomial forms for
one predictor in a supported likelihood model.

## Usage

``` r
fp_search(data, formula, x,
  powers = c(-2, -1, -0.5, 0, 0.5, 1, 2, 3), dimension = 2,
  scale = NULL, level = 95,
  method = c("regress", "logistic", "probit", "cloglog", "poisson_reg",
             "nbreg", "glm_reg"),
  weight = NULL, zero = FALSE, catzero = FALSE, family = NULL, link = NULL,
  weight_type = c("frequency", "analytic"))
```

## Arguments

- data:

  A data frame.

- formula:

  A two-sided formula containing `x` as an untransformed main effect and
  any additive adjustment terms.

- x:

  One numeric predictor selected with tidyselect syntax.

- powers:

  Unique finite powers to search. A zero means the natural log.

- dimension:

  Maximum fractional-polynomial degree, 1 or 2.

- scale:

  Optional `c(a, b)` transformation `(x + a) / b` passed to
  [`fp_generate()`](https://myominnoo.github.io/mStats/reference/fp_generate.md),
  or `"auto"` for Stata-style positivity and power-of-ten scaling.

- level:

  Confidence level, in percent, stored on the selected fit.

- method:

  Likelihood model: Gaussian
  [`regress()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`probit()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`cloglog()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md),
  [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md),
  or a non-Gaussian
  [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
  family.

- weight:

  Optional frequency- or analytic-weight column.

- weight_type:

  Weight interpretation. Analytic weights currently require
  `method = "regress"`; all other methods use frequency weights.

- family, link:

  For `method = "glm_reg"`, a supported non-Gaussian family and optional
  link, as in
  [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md).

- zero, catzero:

  Set fractional-polynomial terms to zero for nonpositive scaled values;
  `catzero` also includes a nonpositive-value indicator.

## Value

An `mstats_fp_search` report.
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
returns the omitted, linear, best FP1, and best maximum-dimension model
comparisons. The `fit` component is the selected maximum-dimension
regression and `powers` gives its powers.

## Details

The selected form maximizes the likelihood over the requested candidate
powers. Gaussian regressions use the normal deviance and F comparisons;
logistic, probit, complementary log-log, Poisson, negative-binomial, and
other supported non-Gaussian generalized linear models use
likelihood-ratio chi-squared comparisons. This is the univariate `fp`
search, not the closed-test simplification or multivariable selection
performed by
[`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md). The
current implementation supports these model classes; frequency weights
and `zero`/`catzero` are supported. Analytic weights are supported for
Gaussian regression; sampling weights are not supported. Predictor
transformations and interactions are not supported in the formula.

## Examples

``` r
d <- data.frame(x = seq(1, 12, length.out = 80))
d$y <- log(d$x) + rnorm(nrow(d), sd = 0.1)
result <- fp_search(d, y ~ x, x)
result$powers
#> [1] -0.5 -0.5
report_table(result)
#>            model test_df    deviance residual_sd deviance_difference
#> 1        omitted       4  157.270943   0.6507005          288.836224
#> 2         linear       3   -2.676739   0.2409877          128.888543
#> 3          FP1 0       2 -126.117230   0.1114129            5.448052
#> 4 FP2 -0.5, -0.5       0 -131.565282   0.1083801            0.000000
#>              p     powers
#> 1 5.941272e-58           
#> 2 3.616236e-26          1
#> 3 7.778753e-02          0
#> 4           NA -0.5, -0.5
```
