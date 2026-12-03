# Regression diagnostics, interactions and curves

A regression is a claim about how the data behave. This lesson, inspired
by the regression chapters of Alan C. Acock’s *A Gentle Introduction to
Stata* (4th ed.), checks that claim and then relaxes it with an
interaction and a curve. Text and code are original; the data are the
`births` data of the Epi package (500 singleton births).

``` r

library(mStats)
library(dplyr)

data(births, package = "Epi")
births <- births |>
  mutate(sex = factor(sex, levels = 1:2, labels = c("Male", "Female")))
```

## A first model

``` r

fit <- regress(births, bweight ~ gestwks + sex)
fit
#> Linear regression
#> Number of obs = 490
#> F(2, 487) = 273.77
#> Prob > F = 0.0000
#> R-squared = 0.5293
#> Adj R-squared = 0.5273
#> Root MSE = 440.0171
#> -----------------------------------
#>   Source |        SS   df        MS
#> -----------------------------------
#>    Model | 106012024    2  53006012
#> Residual |  94290519  487    193615
#>    Total | 200302543  489  409616.7
#> -----------------------------------
#> -------------------------------------------------------------------------
#>        Term | Coefficient  Std. err.       t  P>|.|    [95% CI          ]
#> -------------------------------------------------------------------------
#> (Intercept) |   -4374.089   334.4113  -13.08  0.000  -5031.156  -3717.021
#>     gestwks |    196.3436   8.599464   22.83  0.000   179.4469   213.2402
#>   sexFemale |   -189.9113    39.8007   -4.77  0.000  -268.1136   -111.709
#> -------------------------------------------------------------------------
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
#> Variable: Fitted values of bweight
#> H0: Constant variance
#> 
#> chi2(1) = 0.00
#> Prob > chi2 = 0.9766
linktest(fit)
#> Link test: Linear regression
#> Number of obs = 490
#> F(2, 487) = 275.09
#> Prob > F = 0.0000
#> R-squared = 0.5305
#> Adj R-squared = 0.5285
#> Root MSE = 439.455
#> -----------------------------------
#>   Source |        SS   df        MS
#> -----------------------------------
#>    Model | 106252761    2  53126381
#> Residual |  94049782  487  193120.7
#>    Total | 200302543  489  409616.7
#> -----------------------------------
#> ----------------------------------------------------------------------
#>        Term |   Coefficient     Std. err.      t  P>|.|        [95% CI
#> ----------------------------------------------------------------------
#> (Intercept) |     -307.0181        306.51  -1.00  0.317      -909.2633
#>        _hat |      1.249241     0.2272782   5.50  0.000      0.8026737
#>      _hatsq | -4.721059e-05  4.228459e-05  -1.12  0.265  -0.0001302933
#> ----------------------------------------------------------------------
#> --------------------------
#>        Term |            ]
#> --------------------------
#> (Intercept) |     295.2271
#>        _hat |     1.695808
#>      _hatsq | 3.587216e-05
#> --------------------------
estat_vif(fit)
#> --------------------------
#>  Variable |  VIF     1/VIF
#> --------------------------
#> sexFemale | 1.00  0.999765
#>   gestwks | 1.00  0.999765
#> --------------------------
#>  Mean VIF | 1.00          
#> --------------------------
```

A small p-value in the first two is a reason to look harder, not proof
that the model is wrong. High variance inflation factors (above about
10) mean two predictors carry nearly the same information.

## Does the slope depend on the group?

An interaction lets birth weight rise at a different rate with gestation
for boys and girls.

``` r

inter <- regress(births, bweight ~ gestwks * sex)
inter
#> Linear regression
#> Number of obs = 490
#> F(3, 486) = 182.48
#> Prob > F = 0.0000
#> R-squared = 0.5297
#> Adj R-squared = 0.5268
#> Root MSE = 440.2511
#> -----------------------------------
#>   Source |        SS   df        MS
#> -----------------------------------
#>    Model | 106105542    3  35368514
#> Residual |  94197001  486    193821
#>    Total | 200302543  489  409616.7
#> -----------------------------------
#> ------------------------------------------------------------------------------
#>              Term | Coefficient  Std. err.      t  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------------------
#>       (Intercept) |   -4645.941   514.8973  -9.02  0.000  -5657.641  -3634.242
#>           gestwks |    203.3581   13.26672  15.33  0.000   177.2909   229.4253
#>         sexFemale |    278.9305   676.1348   0.41  0.680  -1049.578   1607.439
#> gestwks:sexFemale |   -12.10667   17.42919  -0.69  0.488  -46.35255    22.1392
#> ------------------------------------------------------------------------------
```

The `gestwks:sexFemale` row is the *difference* in slopes. The slope for
girls is the sum of two coefficients, which
[`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
computes with its standard error.

``` r

lincom(inter, "gestwks + `gestwks:sexFemale`")
#> ---------------------------------------------------------------------------
#>                   Combination | Estimate  Std. err.      t  P>|.|   [95% CI
#> ---------------------------------------------------------------------------
#> gestwks + `gestwks:sexFemale` | 191.2514   11.30358  16.92  0.000  169.0415
#> ---------------------------------------------------------------------------
#> ----------------------------------------
#>                   Combination |        ]
#> ----------------------------------------
#> gestwks + `gestwks:sexFemale` | 213.4613
#> ----------------------------------------
```

Notice the inflation factors rise when an interaction is added.
Correlation between a variable and its product is expected; centring the
variable first reduces it without changing the fit.

``` r

estat_vif(inter)
#> ------------------------------------
#>          Variable |    VIF     1/VIF
#> ------------------------------------
#> gestwks:sexFemale | 289.12  0.003459
#>         sexFemale | 288.35  0.003468
#>           gestwks |   2.38  0.420509
#> ------------------------------------
#>          Mean VIF | 193.28          
#> ------------------------------------
```

## A curve instead of a line

When the link test or a residual plot suggests curvature, add a squared
term with [`I()`](https://rdrr.io/r/base/AsIs.html).

``` r

curve <- regress(births, bweight ~ gestwks + I(gestwks^2))
curve$table
#>           term     estimate          se statistic            p        lower
#> 1  (Intercept) -8247.693621 2303.735213 -3.580140 0.0003778475 -12774.18108
#> 2      gestwks   406.461711  127.296455  3.193032 0.0014989838    156.34364
#> 3 I(gestwks^2)    -2.893052    1.753789 -1.649601 0.0996694332     -6.33898
#>           upper
#> 1 -3721.2061656
#> 2   656.5797819
#> 3     0.5528757
```

Check whether the squared term is clearly non-zero. Predicted values
show what it means.

``` r

grid <- data.frame(gestwks = c(28, 34, 38, 42))
cbind(grid, bweight_hat = predict(curve, newdata = grid))
#>   gestwks bweight_hat
#> 1      28    865.0815
#> 2      34   2227.6364
#> 3      38   3020.2842
#> 4      42   3720.3544
```

Keep the grid inside the observed range of gestation: a quadratic can
behave oddly outside it.

------------------------------------------------------------------------

Next: [Introductory logistic
regression](https://myominnoo.github.io/mStats/articles/introductory-logistic-regression.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
