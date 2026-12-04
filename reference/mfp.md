# Multivariable Fractional-Polynomial Selection

Select fractional-polynomial forms for multiple numeric predictors using
a closed-test procedure.

## Usage

``` r
mfp(data, formula, x, powers = c(-2, -1, -0.5, 0, 0.5, 1, 2, 3),
  select = 0.05, alpha = 0.05, cycles = 5, scale = "auto", level = 95,
  method = c("regress", "logistic", "probit", "cloglog", "poisson_reg",
             "nbreg", "glm_reg"),
  weight = NULL, zero = FALSE, catzero = FALSE, family = NULL, link = NULL,
  weight_type = c("frequency", "analytic"))
```

## Arguments

- data:

  A data frame.

- formula:

  A two-sided formula with each selected predictor as an untransformed
  main effect; additional terms remain in the model throughout
  selection.

- x:

  One or more numeric predictors selected with tidyselect syntax.

- powers:

  Unique finite powers to search. Zero represents the natural logarithm.

- select:

  Variable-inclusion significance level, from greater than zero through
  one. A value of one forces selected predictors into the model.

- alpha:

  Significance level for linearity and FP-degree tests, between zero and
  one.

- cycles:

  Maximum number of backfitting cycles.

- scale:

  Default `"auto"` applies Stata-style shift and power-of-ten scaling by
  predictor. Supply `c(a, b)` for common `(x + a) / b` scaling, a named
  list for predictor-specific scaling, or `NULL` to disable scaling. FP
  terms are centered at the scaled mean, weighted when `weight` is
  supplied.

- level:

  Confidence level, in percent, passed to the selected regression fit.

- method:

  Likelihood model:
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

An `mstats_mfp` report.
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
gives the selected form and closed-test p-values for each predictor;
`fit` is the final model fit, and
[`report_stats()`](https://myominnoo.github.io/mStats/reference/reporting.md)
gives the final deviance, sample size, cycle count, and convergence
flag.

## Details

The default maximum FP degree follows the number of distinct nonmissing
values: up to three values are treated as linear, four or five allow
FP1, and six or more allow FP2. The algorithm starts with linear terms,
processes selected predictors in the supplied order, and repeats until
the selected forms stop changing or `cycles` is reached. It tests
inclusion at `select` and model degree at `alpha`.

Gaussian models use F tests based on normal deviance; logistic, probit,
complementary log-log, Poisson, negative-binomial, and other supported
non-Gaussian generalized linear models use likelihood-ratio chi-squared
tests. Other formula terms remain fixed and linear. Predictors with four
or more distinct values must be positive unless `scale` is supplied.
Frequency weights are supported for every implemented method; analytic
weights are supported for Gaussian regression only. Sampling weights,
predictor-specific df/power/selection lists, and sequential selection
are not implemented.

## Examples

``` r
set.seed(4)
d <- data.frame(x = seq(1, 10, length.out = 80))
d$y <- 2 * log(d$x) + rnorm(nrow(d), sd = 0.1)
result <- mfp(d, y ~ x, x)
report_table(result)
#>   predictor max_dimension selected                  form powers  p_inclusion
#> 1         x             2     TRUE fractional polynomial      0 1.124153e-84
#>   p_nonlinearity p_simplification cycle
#> 1   9.845765e-45        0.6528198     2
coef(result$fit)
#>    (Intercept) .mstats_mfp1_1 
#>       3.420786       1.967397 
```
