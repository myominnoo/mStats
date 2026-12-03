# Tables for categorical outcomes

Counts and percentages answer many research questions before any model
is needed. This lesson, inspired by the cross-tabulation chapters of
Alan C. Acock’s *A Gentle Introduction to Stata* (4th ed.), uses
original text and code. The data are `birthwt` from the MASS package.

``` r

library(mStats)
library(dplyr)

births <- MASS::birthwt |>
  mutate(
    smoke = factor(smoke, labels = c("non-smoker", "smoker")),
    race = factor(race, labels = c("white", "black", "other")),
    low = factor(low, labels = c("normal", "low"))
  )
```

## One variable

``` r

births |> tab(race)
#> ------------------------------
#>  race | Freq.  Percent    Cum.
#> ------------------------------
#> white |    96    50.79   50.79
#> black |    26    13.76   64.55
#> other |    67    35.45  100.00
#> ------------------------------
#> Total |   189   100.00        
#> ------------------------------
```

## Two variables

A two-way table needs a row variable and a column variable. In mStats,
the *column* variable is the grouping variable, which keeps the code a
pipeline. Ask for row percentages to compare groups, and for a
chi-squared test.

``` r

births |>
  group_by(smoke) |>
  tab(low, row = TRUE, chi2 = TRUE)
#> Key: frequency, row percentage
#> Columns: smoke
#> -----------------------------------
#>    low | non-smoker  smoker   Total
#> -----------------------------------
#> normal |         86      44     130
#>        |      66.15   33.85  100.00
#> -----------------------------------
#>    low |         29      30      59
#>        |      49.15   50.85  100.00
#> -----------------------------------
#>  Total |        115      74     189
#>        |      60.85   39.15  100.00
#> -----------------------------------
#> Pearson chi2(1) = 4.9237   Pr = 0.026
```

Percentages should add to 100 in the direction you want to compare. Here
each *row* of the table is a birth-weight group, and the percentages
show the share who smoke within it.

## Three variables

An earlier grouping variable gives separate panels, so you can see
whether the association holds within each race.

``` r

births |>
  group_by(race, smoke) |>
  tab(low, col = TRUE)
#> 
#> -> race = white
#> Key: frequency, column percentage
#> Columns: smoke
#> -----------------------------------
#>    low | non-smoker  smoker   Total
#> -----------------------------------
#> normal |         40      33      73
#>        |      90.91   63.46   76.04
#> -----------------------------------
#>    low |          4      19      23
#>        |       9.09   36.54   23.96
#> -----------------------------------
#>  Total |         44      52      96
#>        |     100.00  100.00  100.00
#> -----------------------------------
#> 
#> -> race = black
#> Key: frequency, column percentage
#> Columns: smoke
#> -----------------------------------
#>    low | non-smoker  smoker   Total
#> -----------------------------------
#> normal |         11       4      15
#>        |      68.75   40.00   57.69
#> -----------------------------------
#>    low |          5       6      11
#>        |      31.25   60.00   42.31
#> -----------------------------------
#>  Total |         16      10      26
#>        |     100.00  100.00  100.00
#> -----------------------------------
#> 
#> -> race = other
#> Key: frequency, column percentage
#> Columns: smoke
#> -----------------------------------
#>    low | non-smoker  smoker   Total
#> -----------------------------------
#> normal |         35       7      42
#>        |      63.64   58.33   62.69
#> -----------------------------------
#>    low |         20       5      25
#>        |      36.36   41.67   37.31
#> -----------------------------------
#>  Total |         55      12      67
#>        |     100.00  100.00  100.00
#> -----------------------------------
```

## Summaries inside the table

[`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md)
puts a statistic of a numeric variable in each cell. This is the mean
mother’s weight (in pounds) for each combination.

``` r

births |>
  group_by(smoke) |>
  table_stat(race, var = lwt, statistic = c("n", "mean"))
#> Key: n, mean
#> Columns: smoke
#> ------------------------------------
#>  race | non-smoker   smoker    Total
#> ------------------------------------
#> white |         44       52       96
#>       |    138.841  126.308  132.052
#> black |         16       10       26
#>       |    149.438  142.600  146.808
#> other |         55       12       67
#>       |    119.145  124.000  120.015
#> ------------------------------------
#> Total |        115       74      189
#>       |    130.896  128.135  129.815
#> ------------------------------------
```

## Measuring the association

A chi-squared test says whether an association exists, not how strong it
is. For a 2 by 2 table,
[`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md) gives
the risk ratio and
[`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) the
odds ratio.

``` r

births |>
  mutate(smoke_yes = smoke == "smoker", low_yes = low == "low") |>
  cc(low_yes, smoke_yes)
#> ---------------------------------------------------
#>          | Exposed  Unexposed  Total  Prop. exposed
#> ---------------------------------------------------
#>    Cases |      30         29     59         0.5085
#> Controls |      44         86    130         0.3385
#>    Total |      74        115    189         0.3915
#> ---------------------------------------------------
#> ----------------------------------------------------------
#>         Measure |  Estimate     [95% CI          ]  Method
#> ----------------------------------------------------------
#>      Odds ratio |  2.021944    1.028778   3.964756   exact
#> Attr. frac. ex. | 0.5054264  0.02797264  0.7477777   exact
#> Attr. frac. pop | 0.2569965                               
#> ----------------------------------------------------------
#> chi2(1) = 4.92  Pr>chi2 = 0.0265
```

------------------------------------------------------------------------

Next: [Comparing groups, with and without
adjustment](https://myominnoo.github.io/mStats/articles/adjusted-group-comparisons.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
