# Truncated negative-binomial regression

Fits the mean-dispersion negative-binomial model conditional on the
response exceeding a lower truncation point. Modelled on Stata's
`tnbreg`.

## Usage

``` r
tnbreg(data, ..., irr = FALSE, ll = 0, exposure = NULL,
  offset = NULL, vce = "default", cluster = NULL, weight = NULL,
  noconstant = FALSE, level = 95, dispersion = c("mean", "constant"))
```

## Arguments

- data:

  A data frame.

- ...:

  A two-sided model formula, with the count outcome on the left.

- irr:

  Report exponentiated regression coefficients and confidence intervals.

- ll:

  Nonnegative integer lower truncation point, either one number or a
  column with one point per row. The model conditions on `y > ll`.

- exposure:

  Optional positive exposure column; its log is included as an offset.

- offset:

  Optional numeric offset column. Cannot be combined with `exposure`.

- vce:

  Variance estimator: default or robust.

- cluster:

  Optional cluster identifier for cluster-robust variance.

- weight:

  Optional frequency-weight column of nonnegative whole numbers.

- noconstant:

  Omit the intercept.

- level:

  Confidence level.

- dispersion:

  Dispersion parameterization: `"mean"` (Stata default) or `"constant"`.

## Details

By default, the model uses Stata's mean-dispersion parameterization,
with \\\alpha \> 0\\ and dispersion \\1+\alpha\mu_j\\. Set
`dispersion = "constant"` for Stata's constant-dispersion model, where
the negative-binomial size is \\\mu_j/\delta\\ and \\\delta \> 0\\. The
conditional log likelihood subtracts \\\log\Pr(Y_j \> ll_j)\\ from the
negative-binomial log probability at the observed count. The function
supports left truncation, including row-specific lower limits,
offsets/exposure, frequency weights, and robust or clustered standard
errors. Right truncation is not an option in Stata's `tnbreg`; survey
weights are not implemented.
[`predict()`](https://rdrr.io/r/stats/predict.html) supports `n`, `ir`,
`xb`, and `stdp`; `n` is the unconditional negative-binomial mean.

## Value

An `mstats_fit` object with regression coefficients, the log dispersion
parameter, the estimated dispersion `alpha`, log likelihood, and model
statistics.

## Examples

``` r
set.seed(42)
d <- data.frame(x = rnorm(120))
d$y <- pmax(1, MASS::rnegbin(120, mu = exp(.4 + .3 * d$x), theta = 2))
fit <- tnbreg(d, y ~ x)
#> Warning: estimates may not have converged: check for perfect prediction
fit$stats$alpha
#> [1] 5.864382
```
