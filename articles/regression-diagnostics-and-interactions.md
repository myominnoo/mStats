# Regression diagnostics, interactions and curves

A regression is a claim about how the data behave. This lesson, inspired
by the regression chapters of Alan C. Acock’s *A Gentle Introduction to
Stata* (4th ed.), checks that claim and then relaxes it with an
interaction and a curve. Text and code are original; the data are R’s
built-in `mtcars`.

``` r

library(mStats)
library(dplyr)

cars <- mtcars |>
  mutate(am = factor(am, labels = c("automatic", "manual")))
```

## A first model

``` r

fit <- regress(cars, mpg ~ wt + am)
fit
#> Linear regression
#> Number of obs = 32
#> F(2, 29) = 44.17
#> Prob > F = 0.0000
#> R-squared = 0.7528
#> Adj R-squared = 0.7358
#> Root MSE = 3.09794
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 847.7275   2  423.8637
#> Residual | 278.3197  29  9.597231
#>    Total | 1126.047  31   36.3241
#> ---------------------------------
#> ------------------------------------------------------------------------
#>        Term | Coefficient  Std. err.      t  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------------
#> (Intercept) |    37.32155   3.054638  12.22  0.000   31.07411   43.56899
#>          wt |   -5.352811  0.7882438  -6.79  0.000  -6.964951  -3.740672
#>    ammanual | -0.02361522   1.545645  -0.02  0.988  -3.184815   3.137584
#> ------------------------------------------------------------------------
```

## Do the residuals behave?

Three quick checks cover the usual worries.
[`estat_hettest()`](https://myominnoo.github.io/mStats/reference/specification.md)
looks for non-constant variance,
[`linktest()`](https://myominnoo.github.io/mStats/reference/specification.md)
for a misspecified shape, and
[`estat_vif()`](https://myominnoo.github.io/mStats/reference/estat.md)
for predictors that are too alike.

``` r

estat_hettest(fit)
#> Breusch-Pagan/Cook-Weisberg test for heteroskedasticity
#> Assumption: Normal error terms
#> Variable: Fitted values of mpg
#> H0: Constant variance
#> 
#> chi2(1) = 0.04
#> Prob > chi2 = 0.8499
linktest(fit)
#> Link test: Linear regression
#> Number of obs = 32
#> F(2, 29) = 65.75
#> Prob > F = 0.0000
#> R-squared = 0.8193
#> Adj R-squared = 0.8069
#> Root MSE = 2.648678
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 922.5978   2  461.2989
#> Residual | 203.4493  29  7.015495
#>    Total | 1126.047  31   36.3241
#> ---------------------------------
#> ---------------------------------------------------------------------------
#>        Term | Coefficient   Std. err.      t  P>|.|     [95% CI           ]
#> ---------------------------------------------------------------------------
#> (Intercept) |    13.58621    4.566787   2.98  0.006    4.246085    22.92634
#>        _hat |  -0.5550333   0.4846224  -1.15  0.261   -1.546197   0.4361308
#>      _hatsq |  0.04104711  0.01256484   3.27  0.003  0.01534914  0.06674509
#> ---------------------------------------------------------------------------
estat_vif(fit)
#> -------------------------
#> Variable |  VIF     1/VIF
#> -------------------------
#>       wt | 1.92  0.520450
#> ammanual | 1.92  0.520450
#> -------------------------
#> Mean VIF | 1.92          
#> -------------------------
```

A small p-value in the first two is a reason to look harder, not proof
that the model is wrong. High variance inflation factors (above about
10) mean two predictors carry nearly the same information.

## Does the slope depend on the group?

An interaction lets weight have a different slope for automatic and
manual cars.

``` r

inter <- regress(cars, mpg ~ wt * am)
inter
#> Linear regression
#> Number of obs = 32
#> F(3, 28) = 46.57
#> Prob > F = 0.0000
#> R-squared = 0.8330
#> Adj R-squared = 0.8151
#> Root MSE = 2.591247
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 938.0395   3  312.6798
#> Residual | 188.0077  28  6.714559
#>    Total | 1126.047  31   36.3241
#> ---------------------------------
#> ------------------------------------------------------------------------
#>        Term | Coefficient  Std. err.      t  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------------
#> (Intercept) |    31.41606   3.020109  10.40  0.000   25.22964   37.60247
#>          wt |   -3.785908  0.7856478  -4.82  0.000  -5.395234  -2.176581
#>    ammanual |    14.87842   4.264042   3.49  0.002   6.143928   23.61292
#> wt:ammanual |    -5.29836   1.444699  -3.67  0.001  -8.257693  -2.339028
#> ------------------------------------------------------------------------
```

The `wt:ammanual` row is the *difference* in slopes. The slope for
manual cars is the sum of two coefficients, which
[`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
computes with its standard error.

``` r

lincom(inter, "wt + `wt:ammanual`")
#> -----------------------------------------------------------------------------
#>        Combination |  Estimate  Std. err.      t  P>|.|    [95% CI          ]
#> -----------------------------------------------------------------------------
#> wt + `wt:ammanual` | -9.084268     1.2124  -7.49  0.000  -11.56776  -6.600779
#> -----------------------------------------------------------------------------
```

Notice the inflation factors rise when an interaction is added.
Correlation between a variable and its product is expected; centring the
variable first reduces it without changing the fit.

``` r

estat_vif(inter)
#> -----------------------------
#>    Variable |   VIF     1/VIF
#> -----------------------------
#>    ammanual | 20.90  0.047844
#> wt:ammanual | 15.37  0.065075
#>          wt |  2.73  0.366536
#> -----------------------------
#>    Mean VIF | 13.00          
#> -----------------------------
```

## A curve instead of a line

When the link test or a residual plot suggests curvature, add a squared
term with [`I()`](https://rdrr.io/r/base/AsIs.html).

``` r

curve <- regress(cars, mpg ~ wt + I(wt^2))
curve$table
#>          term   estimate        se statistic            p       lower     upper
#> 1 (Intercept)  49.930811 4.2112880 11.856423 1.213142e-12  41.3177599 58.543862
#> 2          wt -13.380337 2.5140052 -5.322319 1.035750e-05 -18.5220551 -8.238619
#> 3     I(wt^2)   1.171087 0.3594456  3.258037 2.859895e-03   0.4359382  1.906236
```

The squared term is clearly non-zero. Predicted values show what that
means.

``` r

grid <- data.frame(wt = c(2, 3, 4, 5))
cbind(grid, mpg_hat = predict(curve, newdata = grid))
#>   wt  mpg_hat
#> 1  2 27.85448
#> 2  3 20.32958
#> 3  4 15.14685
#> 4  5 12.30630
```

Keep the grid inside the observed range of weights: a quadratic can
behave oddly outside it.
