# Comparing groups, with and without adjustment

A plain comparison of group means can mislead when the groups differ in
something else that affects the outcome. This R-first lesson is inspired
by the analysis-of-variance chapters of Alan C. Acock’s *A Gentle
Introduction to Stata* (4th ed.). The wording and code are original, and
the data are R’s built-in `mtcars`, not the book’s files.

``` r

library(mStats)
library(dplyr)

cars <- mtcars |>
  mutate(cyl = factor(cyl, labels = c("four", "six", "eight")))
```

## The unadjusted comparison

[`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md)
tests whether fuel economy (`mpg`) differs across the three cylinder
groups.

``` r

oneway(cars, mpg, cyl)
#> Analysis of variance
#> --------------------------------------------------------
#>         Source |       SS  df        MS      F  Prob > F
#> --------------------------------------------------------
#> Between groups | 824.7846   2  412.3923  39.70    0.0000
#>  Within groups | 301.2626  29  10.38837                 
#>          Total | 1126.047  31   36.3241                 
#> --------------------------------------------------------
#> Bartlett's equal-variances test: chi2(2) = 8.3934  Prob>chi2 = 0.015
```

Four-cylinder cars are clearly more economical. But they are also
lighter, so part of that gap may be about weight, not cylinders.

## Adjusting for a covariate

Adding weight to the model makes an analysis of covariance. The formula
lists the factor and the covariate, and `continuous` marks the covariate
so it is not treated as a category.

``` r

anova_model(cars, mpg ~ cyl + wt, continuous = "wt")
#> Number of obs = 32   R-squared = 0.8374
#> Root MSE = 2.556914   Adj R-squared = 0.8200
#> --------------------------------------------------
#>   Source | Partial SS  df        MS      F  Prob>F
#> --------------------------------------------------
#>    Model |   942.9885   3  314.3295  48.08  0.0000
#>      cyl |   95.26329   2  47.63164   7.29  0.0028
#>       wt |   118.2039   1  118.2039  18.08  0.0002
#> Residual |   183.0586  28  6.537809               
#>    Total |   1126.047  31   36.3241               
#> --------------------------------------------------
```

The cylinder term is still significant, but its sum of squares is much
smaller than in the one-way table: weight explains a good share of what
looked like a cylinder effect.

## Adjusted means

Group means that hold weight at its average are easier to interpret than
coefficients. Fit the same model as a regression and ask
[`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
for each group.

``` r

fit <- regress(cars, mpg ~ cyl + wt)
margins(fit, cyl)
#> Margins (delta method)
#> -----------------------------------------------------------------
#>        At |   Margin  Std. err.      t  P>|.|   [95% CI         ]
#> -----------------------------------------------------------------
#>  cyl=four | 23.67753   1.042847  22.70  0.000  21.54136  25.81371
#>   cyl=six | 19.42195   0.969365  20.04  0.000   17.4363  21.40761
#> cyl=eight | 17.60668  0.9025074  19.51  0.000  15.75797  19.45538
#> -----------------------------------------------------------------
```

Compare these with the raw means from
[`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md).
The adjusted gap between four- and eight-cylinder cars is narrower.

``` r

cars |>
  group_by(cyl) |>
  tabstat(mpg, wt, statistics = c("n", "mean"))
#> ---------------------------
#> cyl    |      mpg        wt
#> ---------------------------
#> four   |                   
#>   n    |       11        11
#>   mean | 26.66364  2.285727
#> ---------------------------
#> six    |                   
#>   n    |        7         7
#>   mean | 19.74286  3.117143
#> ---------------------------
#> eight  |                   
#>   n    |       14        14
#>   mean |     15.1  3.999214
#> ---------------------------
#> Total  |                   
#>   n    |       32        32
#>   mean | 20.09062   3.21725
#> ---------------------------
```

## Testing a pair of groups

[`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
estimates any linear combination of the coefficients, such as the
difference between the six- and eight-cylinder adjusted means.

``` r

lincom(fit, "cylsix - cyleight")
#> --------------------------------------------------------------------------
#>       Combination | Estimate  Std. err.     t  P>|.|     [95% CI         ]
#> --------------------------------------------------------------------------
#> cylsix - cyleight | 1.815277   1.357634  1.34  0.192  -0.9657102  4.596265
#> --------------------------------------------------------------------------
```

## What to check

- ANCOVA assumes the covariate has the same slope in every group. Test
  that with an interaction, as the diagnostics lesson shows.
- With unequal group sizes, sums of squares depend on the order of
  terms.
  [`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md)
  reports partial sums of squares unless you ask for
  `sequential = TRUE`.
