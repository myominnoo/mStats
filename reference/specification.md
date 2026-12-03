# Specification and heteroskedasticity tests

Modelled on Stata's `linktest`, `estat ovtest` and `estat hettest`.

## Usage

``` r
linktest(fit)
estat_ovtest(fit)
estat_hettest(fit, ..., rhs = FALSE,
              mtest = c("none", "bonferroni", "holm", "sidak"))

# S3 method for class 'mstats_ovtest'
print(x, ...)
# S3 method for class 'mstats_hettest'
print(x, ...)
```

## Arguments

- fit:

  A fitted model: `linktest` takes `regress`, `logit`, `logistic`,
  `poisson_reg` and `nbreg`; the `estat` tests take `regress`.

- ...:

  For `estat_hettest`, named numeric vectors (one value per estimation
  observation) to test against instead of the fitted values. For the
  print methods, ignored.

- rhs:

  Test against the model's own predictors.

- mtest:

  Adjustment of the p-values when each variable is tested separately.

- x:

  A report.

## Details

`linktest` refits the outcome on the linear prediction and its square; a
significant `_hatsq` suggests a misspecified model. `estat_ovtest` is
Ramsey's RESET test with the second to fourth powers of the fitted
values. `estat_hettest` is the Breusch–Pagan/Cook–Weisberg score test
under normal errors.

## Value

`linktest` returns a fitted model; the others a report with `stats`, and
for `estat_hettest` with separate tests a `table`.

## Examples

``` r
fit <- regress(mtcars, mpg ~ wt + hp)
linktest(fit)
#> Link test: Linear regression
#> Number of obs = 32
#> F(2, 29) = 112.07
#> Prob > F = 0.0000
#> R-squared = 0.8854
#> Adj R-squared = 0.8775
#> Root MSE = 2.109104
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 997.0459   2  498.5229
#> Residual | 129.0013  29  4.448322
#>    Total | 1126.047  31   36.3241
#> ---------------------------------
#> ---------------------------------------------------------------------------
#>        Term | Coefficient   Std. err.      t  P>|.|     [95% CI           ]
#> ---------------------------------------------------------------------------
#> (Intercept) |    15.03509     4.15844   3.62  0.001    6.530123    23.54005
#>        _hat |  -0.6857532   0.4429163  -1.55  0.132   -1.591619   0.2201124
#>      _hatsq |  0.04352109  0.01129466   3.85  0.001  0.02042092  0.06662126
#> ---------------------------------------------------------------------------
estat_ovtest(fit)
#> Ramsey RESET test for omitted variables
#> Omitted: Powers of fitted values of mpg
#> H0: Model has no omitted variables
#> 
#> F(3, 26) = 4.75
#> Prob > F = 0.0090
estat_hettest(fit)
#> Breusch-Pagan/Cook-Weisberg test for heteroskedasticity
#> Assumption: Normal error terms
#> Variable: Fitted values of mpg
#> H0: Constant variance
#> 
#> chi2(1) = 0.70
#> Prob > chi2 = 0.4024
estat_hettest(fit, rhs = TRUE, mtest = "bonferroni")
#> Breusch-Pagan/Cook-Weisberg test for heteroskedasticity
#> Assumption: Normal error terms
#> H0: Constant variance
#> 
#> --------------------------------
#> Variable     | chi2  df        p
#> --------------------------------
#> wt           | 0.39   1  1.0000*
#> hp           | 1.02   1  0.6231*
#> Simultaneous | 1.03   2   0.5985
#> --------------------------------
#> * Bonferroni-adjusted p-values
```
