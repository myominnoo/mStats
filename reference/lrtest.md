# Likelihood-ratio test of nested models

Modelled on Stata's `lrtest`. It compares two models fitted by maximum
likelihood to the same observations, one a restricted version of the
other. The model with fewer estimated parameters is taken as the
restricted one.

## Usage

``` r
lrtest(fit1, fit2)

# S3 method for class 'mstats_lrtest'
print(x, ...)
```

## Arguments

- fit1,fit2:

  Fitted models from an mStats command that reports a log likelihood,
  such as `regress`, `logit`, `poisson_reg`, `ologit` or `glm_reg`.

- x:

  A result object.

- ...:

  Not used.

## Details

The statistic is twice the difference in log likelihoods, compared with
a chi-squared distribution whose degrees of freedom are the difference
in the number of estimated parameters. The test is only valid when the
restricted model is a special case of the other, both use the same
observations, and the standard errors are not robust or clustered; the
command stops when the observation counts differ or clustering was
requested. It cannot check that the models are nested, so choose them
with care. The test needs a likelihood, so it does not accept models
fitted by pseudo-likelihood methods.

## Value

An object with a `table` data frame holding `chi2`, `df` and `p`, and
the log likelihoods in `ll`.

## Examples

``` r
small <- logit(mtcars, am ~ wt)
big <- logit(mtcars, am ~ wt + hp)
lrtest(small, big)
#> Likelihood-ratio test
#> LR chi2(1) = 9.12
#> Prob > chi2 = 0.0025
#> Assumption: small nested within big
```
