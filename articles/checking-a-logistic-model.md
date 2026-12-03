# Checking a logistic model

Fitting a model is half the job; the other half is asking whether it
fits. This vignette follows one analysis from start to finish: the low
birth weight data that Stata’s manual uses for `logistic`, with each
check done in mStats.

``` r

library(mStats)
library(dplyr)
```

The data hold 189 births; `low` marks a birth weight under 2500 g.

## Describe the sample first

[`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md)
gives the usual “Table 1”. Group by the column variable, here smoking
during pregnancy. Labelled and factor variables get counts and
percentages; numeric ones get mean (SD):

``` r

lbw |>
  group_by(smoke) |>
  dtable(age, lwt, race, ht, factor = ht, test = TRUE)
#> by smoke
#> ---------------------------------------------------------------------
#>         |        Nonsmoker            Smoker             Total   Test
#> ---------------------------------------------------------------------
#> N       |      115 (60.8%)        74 (39.2%)      189 (100.0%)       
#> ---------------------------------------------------------------------
#> age     |   23.426 (5.468)    22.946 (5.047)    23.238 (5.299)  0.545
#> lwt     | 130.904 (28.419)  128.135 (33.787)  129.820 (30.575)  0.545
#> race    |                                                       0.000
#>   White |       44 (38.3%)        52 (70.3%)        96 (50.8%)       
#>   Black |       16 (13.9%)        10 (13.5%)        26 (13.8%)       
#>   Other |       55 (47.8%)        12 (16.2%)        67 (35.4%)       
#> ht      |                                                       0.854
#>   0     |      108 (93.9%)        69 (93.2%)       177 (93.7%)       
#>   1     |         7 (6.1%)          5 (6.8%)         12 (6.3%)       
#> ---------------------------------------------------------------------
```

The test column compares smokers with non-smokers: one-way ANOVA for
numeric variables, Pearson’s chi-squared for categories.

## Fit the model

``` r

fit <- logistic(lbw, low ~ age + lwt + factor(race) + smoke + ptl + ht + ui)
fit
#> Logistic regression
#> Number of obs = 189
#> LR chi2(8) = 33.22
#> Prob > chi2 = 0.0001
#> Log likelihood = -100.724
#> Pseudo R2 = 0.1416
#> ---------------------------------------------------------------------------
#>          Term | Odds ratio    Std. err.      z  P>|.|    [95% CI          ]
#> ---------------------------------------------------------------------------
#>   (Intercept) |   1.586014     1.910496   0.38  0.702  0.1496092    16.8134
#>           age |  0.9732636   0.03547587  -0.74  0.457  0.9061578   1.045339
#>           lwt |  0.9849634  0.006821737  -2.19  0.029  0.9716834  0.9984249
#> factor(race)2 |   3.534767     1.860737   2.40  0.016   1.259736   9.918406
#> factor(race)3 |   2.368079     1.039949   1.96  0.050   1.001356   5.600207
#>         smoke |   2.517698      1.00916   2.30  0.021   1.147676   5.523162
#>           ptl |   1.719161    0.5952579   1.56  0.118  0.8721455   3.388787
#>            ht |   6.249602     4.322408   2.65  0.008   1.611152   24.24199
#>            ui |     2.1351    0.9808153   1.65  0.099  0.8677528     5.2534
#> ---------------------------------------------------------------------------
#> Note: _cons (Intercept) estimates baseline odds.
```

## Goodness of fit

Stata computes Pearson’s statistic over covariate patterns, not single
observations; two mothers with identical covariates share a pattern.

``` r

estat_gof(fit)
#> Goodness-of-fit test after logistic model
#> Variable: low
#> 
#> Number of observations = 189
#> Number of covariate patterns = 182
#> Pearson chi2(173) = 179.24
#> Prob > chi2 = 0.3567
```

With continuous covariates nearly every pattern is unique, so the Hosmer
and Lemeshow version groups observations by predicted risk instead:

``` r

fit |> estat_gof(group = 10, table = TRUE)
#> Goodness-of-fit test after logistic model
#> Variable: low
#> 
#> -------------------------------------------------
#> Group |   Prob  Obs_1  Exp_1  Obs_0  Exp_0  Total
#> -------------------------------------------------
#>     1 | 0.0827      0    1.2     19   17.8     19
#>     2 | 0.1276      2    2.0     17   17.0     19
#>     3 | 0.2015      6    3.2     13   15.8     19
#>     4 | 0.2432      1    4.3     18   14.7     19
#>     5 | 0.2792      7    4.9     12   14.1     19
#>     6 | 0.3138      7    5.6     12   13.4     19
#>     7 | 0.3872      6    6.5     13   12.5     19
#>     8 | 0.4828      7    8.2     12   10.8     19
#>     9 | 0.5941     10   10.3      9    8.7     19
#>    10 | 0.8391     13   12.8      5    5.2     18
#> -------------------------------------------------
#> 
#> Number of observations = 189
#> Number of groups = 10
#> Hosmer-Lemeshow chi2(8) = 9.65
#> Prob > chi2 = 0.2904
```

A large p-value says the observed and expected counts agree within
chance.

## Classification and discrimination

At a cutoff of 0.5:

``` r

estat_classification(fit)
#> Logistic model for low
#> 
#> ---------------------------
#> Classified |  D   ~D  Total
#> ---------------------------
#> +          | 21   12     33
#> -          | 38  118    156
#> ---------------------------
#> Total      | 59  130    189
#> ---------------------------
#> 
#> Classified + if predicted Pr(D) >= 0.5
#> True D defined as low != 0
#> 
#> Sensitivity                   Pr( +| D)  35.59%
#> Specificity                   Pr( -|~D)  90.77%
#> Positive predictive value     Pr( D| +)  63.64%
#> Negative predictive value     Pr(~D| -)  75.64%
#> False + rate for true ~D      Pr( +|~D)   9.23%
#> False - rate for true D       Pr( -| D)  64.41%
#> False + rate for classified + Pr(~D| +)  36.36%
#> False - rate for classified - Pr( D| -)  24.36%
#> Correctly classified                     73.54%
```

Sensitivity is low because few mothers have a predicted risk above 0.5.
[`lsens()`](https://myominnoo.github.io/mStats/reference/estat.md) shows
how sensitivity and specificity trade off as the cutoff moves, and
[`lroc()`](https://myominnoo.github.io/mStats/reference/estat.md)
summarises discrimination over all cutoffs:

``` r

lroc(fit)
```

![](checking-a-logistic-model_files/figure-html/roc-1.png)

## Influential observations

[`predict()`](https://rdrr.io/r/stats/predict.html) gives Pregibon’s
influence statistic and the other diagnostics. Because they live in an
ordinary vector, the tidyverse finds the observations worth a closer
look:

``` r

lbw |>
  mutate(p = predict(fit),
         dbeta = predict(fit, type = "dbeta"),
         dx2 = predict(fit, type = "dx2")) |>
  slice_max(dbeta, n = 5) |>
  select(id, low, age, lwt, race, smoke, p, dbeta, dx2)
#> # A tibble: 5 × 9
#>      id   low   age   lwt race      smoke             p dbeta   dx2
#>   <dbl> <dbl> <dbl> <dbl> <dbl+lbl> <dbl+lbl>     <dbl> <dbl> <dbl>
#> 1   188     0    25    95 1 [White] 1 [Smoker]    0.839 0.891  5.99
#> 2   132     0    18    90 1 [White] 1 [Smoker]    0.572 0.535  3.13
#> 3   133     0    18    90 1 [White] 1 [Smoker]    0.572 0.535  3.13
#> 4    98     0    22    95 3 [Other] 0 [Nonsmoker] 0.754 0.428  3.45
#> 5    28     1    21   200 2 [Black] 0 [Nonsmoker] 0.247 0.386  3.40
```

Unlike Stata, where these become new variables in the data in memory, R
keeps them separate until you add them with
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html); the
data on disk never change.

## Comparing models

[`estat_ic()`](https://myominnoo.github.io/mStats/reference/estat.md)
takes several models at once:

``` r

small <- logistic(lbw, low ~ lwt + factor(race) + smoke + ht)
estat_ic(fit, small)
#> Akaike's information criterion and Bayesian information criterion
#> --------------------------------------------------------
#> Model |   N  ll(null)  ll(model)  df       AIC       BIC
#> --------------------------------------------------------
#> fit   | 189  -117.336  -100.7240   9  219.4480  248.6237
#> small | 189  -117.336  -104.1352   6  220.2705  239.7209
#> --------------------------------------------------------
#> Note: BIC uses N = number of observations.
```

The criteria disagree here: the full model has the lower AIC, the
smaller one the lower BIC, because BIC penalises each extra term more
heavily once there are more than a handful of observations.

## Quick reference

| Stata | mStats |
|----|----|
| `dtable age lwt i.race, by(smoke, tests)` | `group_by(d, smoke) \|> dtable(age, lwt, race, test = TRUE)` |
| `estat gof` | `estat_gof(fit)` |
| `estat gof, group(10) table` | `estat_gof(fit, group = 10, table = TRUE)` |
| `estat classification` | `estat_classification(fit)` |
| `lroc`, `lsens` | `lroc(fit)`, `lsens(fit)` |
| `predict db, dbeta` | `mutate(d, db = predict(fit, type = "dbeta"))` |
| `estat ic` | `estat_ic(fit, other)` |
