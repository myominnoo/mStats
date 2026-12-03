# An overview of statistical tests

A tour of common tests, following UCLA OARC’s module [A statistical
sampler in
Stata](https://stats.oarc.ucla.edu/stata/modules/a-statistical-sampler-in-stata/).

``` r

library(mStats)
library(dplyr)

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")
```

## t-test

Do foreign cars get better mileage? `ttest` with `by` compares the two
groups:

``` r

ttest(auto, mpg, by = foreign)
#> --------------------------------------------------------------------
#> Variable | Obs      Mean  Std. err.  Std. dev.    [95% CI          ]
#> --------------------------------------------------------------------
#> Domestic |  52  19.82692   0.657777   4.743297   18.50638   21.14747
#>  Foreign |  22  24.77273    1.40951   6.611187   21.84149   27.70396
#> Combined |  74   21.2973  0.6725511   5.785503    19.9569   22.63769
#>     diff |                                      -7.661225  -2.230384
#> --------------------------------------------------------------------
#> H0: diff = 0
#> t = -3.6308   Degrees of freedom = 72
#> Pr(T < t) = 0.0003
#> Pr(|T| > |t|) = 0.0005
#> Pr(T > t) = 0.9997
```

Foreign cars average about 24.8 mpg against 19.8 for domestic cars, with
p = 0.0005.

## Chi-squared test

Is the repair record related to where the car was made? Group by the
column variable and ask
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) for the
test:

``` r

auto |>
  group_by(foreign) |>
  tab(rep78, chi2 = TRUE)
#> Columns: foreign
#> --------------------------------
#> rep78 | Domestic  Foreign  Total
#> --------------------------------
#>     1 |        2        0      2
#>     2 |        8        0      8
#>     3 |       27        3     30
#>     4 |        9        9     18
#>     5 |        2        9     11
#> --------------------------------
#> Total |       48       21     69
#> --------------------------------
#> Pearson chi2(4) = 27.2640   Pr = 0.000
```

Several cells hold fewer than five cars, so the chi-squared
approximation is shaky. Fisher’s exact test does not rely on it:

``` r

auto |>
  group_by(foreign) |>
  tab(rep78, chi2 = TRUE, exact = TRUE)
#> Columns: foreign
#> --------------------------------
#> rep78 | Domestic  Foreign  Total
#> --------------------------------
#>     1 |        2        0      2
#>     2 |        8        0      8
#>     3 |       27        3     30
#>     4 |        9        9     18
#>     5 |        2        9     11
#> --------------------------------
#> Total |       48       21     69
#> --------------------------------
#> Pearson chi2(4) = 27.2640   Pr = 0.000
#> Fisher's exact = 0.000
```

## Correlation

[`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md)
uses only cars with every variable recorded, so all correlations rest on
the same 69 cars:

``` r

correlate(auto, price, mpg, weight, rep78)
#> (obs=69)
#> ------------------------------------------
#>        |   price      mpg   weight   rep78
#> ------------------------------------------
#>  price |  1.0000                          
#>    mpg | -0.4559   1.0000                 
#> weight |  0.5478  -0.8055   1.0000        
#>  rep78 |  0.0066   0.4023  -0.4003  1.0000
#> ------------------------------------------
```

[`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md)
uses every pair that is complete, so the numbers of cars differ;
`obs = TRUE` shows them:

``` r

pwcorr(auto, price, mpg, weight, rep78, obs = TRUE)
#> ------------------------------------------
#>        |   price      mpg   weight   rep78
#> ------------------------------------------
#>  price |  1.0000                          
#>        |      74                          
#> ------------------------------------------
#>    mpg | -0.4686   1.0000                 
#>        |      74       74                 
#> ------------------------------------------
#> weight |  0.5386  -0.8072   1.0000        
#>        |      74       74       74        
#> ------------------------------------------
#>  rep78 |  0.0066   0.4023  -0.4003  1.0000
#>        |      69       69       69      69
#> ------------------------------------------
```

## Regression

The UCLA module drops cars with a repair record of 2 or less, or none,
before fitting. In R that is a filter, and it leaves 59 cars. Remember
that [`filter()`](https://dplyr.tidyverse.org/reference/filter.html)
drops missing values by itself:

``` r

good <- auto |> filter(rep78 >= 3)

regress(good, mpg, price, weight)
#> Linear regression
#> Number of obs = 59
#> F(2, 56) = 47.87
#> Prob > F = 0.0000
#> R-squared = 0.6310
#> Adj R-squared = 0.6178
#> Root MSE = 3.790534
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 1375.621   2  687.8105
#> Residual | 804.6163  56  14.36815
#>    Total | 2180.237  58   37.5903
#> ---------------------------------
#> ----------------------------------------------------------------------
#>        Term |   Coefficient     Std. err.      t  P>|.|        [95% CI
#> ----------------------------------------------------------------------
#> (Intercept) |      39.08279      1.855011  21.07  0.000       35.36676
#>       price | -1.391364e-05  0.0002108027  -0.07  0.948  -0.0004362023
#>      weight |  -0.005827991  0.0007301005  -7.98  0.000   -0.007290558
#> ----------------------------------------------------------------------
#> --------------------------
#>        Term |            ]
#> --------------------------
#> (Intercept) |     42.79882
#>       price |  0.000408375
#>      weight | -0.004365424
#> --------------------------
```

Stata makes a dummy variable for each level with `tabulate, generate()`.
In R, [`factor()`](https://rdrr.io/r/base/factor.html) does it inside
the model, using the first level as the base:

``` r

regress(good, mpg, price, weight, factor(rep78))
#> Linear regression
#> Number of obs = 59
#> F(4, 54) = 26.04
#> Prob > F = 0.0000
#> R-squared = 0.6586
#> Adj R-squared = 0.6333
#> Root MSE = 3.712635
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model |  1435.92   4  358.9799
#> Residual | 744.3175  54  13.78366
#>    Total | 2180.237  58   37.5903
#> ---------------------------------
#> ------------------------------------------------------------------------
#>           Term |   Coefficient     Std. err.      t  P>|.|       [95% CI
#> ------------------------------------------------------------------------
#>    (Intercept) |       37.0056      2.282221  16.21  0.000      32.43002
#>          price | -0.0001126282   0.000213326  -0.53  0.600  -0.000540321
#>         weight |  -0.005107049  0.0008236483  -6.20  0.000  -0.006758364
#> factor(rep78)4 |   0.002118564      1.150313   0.00  0.999      -2.30412
#> factor(rep78)5 |      2.886288      1.504639   1.92  0.060    -0.1303314
#> ------------------------------------------------------------------------
#> -----------------------------
#>           Term |            ]
#> -----------------------------
#>    (Intercept) |     41.58118
#>          price | 0.0003150646
#>         weight | -0.003455733
#> factor(rep78)4 |     2.308357
#> factor(rep78)5 |     5.902908
#> -----------------------------
```

## Analysis of variance

[`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md)
compares mean mileage across repair records. `tabulate = TRUE` adds the
group means:

``` r

oneway(good, mpg, rep78, tabulate = TRUE)
#> Summary of mpg
#> ----------------------------------
#> rep78 |     Mean  Std. dev.  Freq.
#> ----------------------------------
#>     3 | 19.43333   4.141325     30
#>     4 | 21.66667    4.93487     18
#>     5 | 27.36364   8.732385     11
#> Total | 21.59322   6.131093     59
#> ----------------------------------
#> Analysis of variance
#> -------------------------------------------------------
#>         Source |       SS  df        MS     F  Prob > F
#> -------------------------------------------------------
#> Between groups | 506.3252   2  253.1626  8.47    0.0006
#>  Within groups | 1673.912  56  29.89129                
#>          Total | 2180.237  58   37.5903                
#> -------------------------------------------------------
#> Bartlett's equal-variances test: chi2(2) = 9.9384  Prob>chi2 = 0.007
```

With covariates, use
[`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md)
with a formula. Name the continuous variables, as Stata’s `c.` prefix
does:

``` r

anova_model(good, mpg ~ rep78 + price + weight,
            continuous = c("price", "weight"))
#> Number of obs = 59   R-squared = 0.6586
#> Root MSE = 3.712635   Adj R-squared = 0.6333
#> --------------------------------------------------
#>   Source | Partial SS  df        MS      F  Prob>F
#> --------------------------------------------------
#>    Model |    1435.92   4  358.9799  26.04  0.0000
#>    rep78 |   60.29879   2  30.14939   2.19  0.1221
#>    price |   3.842123   1  3.842123   0.28  0.5997
#>   weight |   529.9329   1  529.9329  38.45  0.0000
#> Residual |   744.3175  54  13.78366               
#>    Total |   2180.237  58   37.5903               
#> --------------------------------------------------
```

## Quick reference

| Stata | R with mStats |
|----|----|
| `ttest mpg, by(foreign)` | `ttest(auto, mpg, by = foreign)` |
| `tabulate rep78 foreign, chi2 exact` | `auto \|> group_by(foreign) \|> tab(rep78, chi2 = TRUE, exact = TRUE)` |
| `correlate price mpg` | `correlate(auto, price, mpg)` |
| `pwcorr price mpg, obs` | `pwcorr(auto, price, mpg, obs = TRUE)` |
| `regress mpg price weight` | `regress(auto, mpg, price, weight)` |
| `regress mpg i.rep78` | `regress(auto, mpg, factor(rep78))` |
| `oneway mpg rep78, tabulate` | `oneway(auto, mpg, rep78, tabulate = TRUE)` |
| `anova mpg rep78 c.price` | `anova_model(auto, mpg ~ rep78 + price, continuous = "price")` |
