# Missing values

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

How mStats and R treat missing values, and where that differs from
Stata. The examples follow UCLA OARC’s module [Missing
values](https://stats.oarc.ucla.edu/stata/modules/missing-values/).

``` r

library(mStats)
library(dplyr)

# 25 adults from a US health survey; NA marks a missing value.
# age: 1 = 20-39, 2 = 40-59, 3 = 60 or over; bmi in kg/m2; hyp: 1 = no, 2 = yes;
# chl: total serum cholesterol in mg/dL
health <- mice::nhanes |> as_tibble()
health
#> # A tibble: 25 × 4
#>      age   bmi   hyp   chl
#>    <dbl> <dbl> <dbl> <dbl>
#>  1     1  NA      NA    NA
#>  2     2  22.7     1   187
#>  3     1  NA       1   187
#>  4     3  NA      NA    NA
#>  5     1  20.4     1   113
#>  6     3  NA      NA   184
#>  7     1  22.5     1   118
#>  8     1  30.1     1   187
#>  9     2  22       1   238
#> 10     2  NA      NA    NA
#> # ℹ 15 more rows
```

R writes a missing value as `NA`, where Stata uses a dot. Of the 25
people, only 13 have every measurement.

## About the data and the methods

> **Data.**
> [`mice::nhanes`](https://amices.org/mice/reference/nhanes.html): 25
> adults from a US health survey with age group, body mass index
> (`bmi`), hypertension (`hyp`) and total cholesterol (`chl`). Only 13
> of the 25 have every measurement, so it is a good small example of
> missing data.
>
> **Methods.** Counting and summarising with missing values left in. No
> missing-data method such as imputation is used here.

## Summaries use what is there

Each variable is summarised from its own non-missing values, so the
counts differ:

``` r

summ(health, bmi, hyp, chl)
#> -----------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min   Max
#> -----------------------------------------------
#>      bmi |  16   26.5625   4.215191  20.4  35.3
#>      hyp |  17  1.235294  0.4372373     1     2
#>      chl |  15     191.4   45.21504   113   284
#> -----------------------------------------------
```

[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) leaves
missing values out unless you ask for them. With `missing = TRUE` they
get their own row and count towards the percentages:

``` r

tab(health, hyp)
#> ------------------------------
#>   hyp | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |    13    76.47   76.47
#>     2 |     4    23.53  100.00
#> ------------------------------
#> Total |    17   100.00        
#> ------------------------------
tab(health, hyp, missing = TRUE)
#> ------------------------------
#>   hyp | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |    13    52.00   52.00
#>     2 |     4    16.00   68.00
#>     . |     8    32.00  100.00
#> ------------------------------
#> Total |    25   100.00        
#> ------------------------------
```

## Correlations: listwise or pairwise

[`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md)
keeps only rows with every variable present, here 13 of 25.
[`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md)
uses each pair’s complete rows, so each correlation can rest on a
different number:

``` r

correlate(health, bmi, chl)
#> (obs=13)
#> --------------------
#>     |    bmi     chl
#> --------------------
#> bmi | 1.0000        
#> chl | 0.3735  1.0000
#> --------------------
pwcorr(health, bmi, chl, obs = TRUE)
#> --------------------
#>     |    bmi     chl
#> --------------------
#> bmi | 1.0000        
#>     |     16        
#> --------------------
#> chl | 0.3735  1.0000
#>     |     13      15
#> --------------------
```

## Arithmetic with missing values

Any calculation that touches an `NA` is `NA`, in R as in Stata:

``` r

health |>
  mutate(chl_per_bmi = chl / bmi) |>
  select(bmi, chl, chl_per_bmi)
#> # A tibble: 25 × 3
#>      bmi   chl chl_per_bmi
#>    <dbl> <dbl>       <dbl>
#>  1  NA      NA       NA   
#>  2  22.7   187        8.24
#>  3  NA     187       NA   
#>  4  NA      NA       NA   
#>  5  20.4   113        5.54
#>  6  NA     184       NA   
#>  7  22.5   118        5.24
#>  8  30.1   187        6.21
#>  9  22     238       10.8 
#> 10  NA      NA       NA   
#> # ℹ 15 more rows
```

The row functions in
[`egen()`](https://myominnoo.github.io/mStats/reference/egen.md) count
what is missing instead of failing:

``` r

health |>
  egen(miss = rowmiss(bmi, hyp, chl),
       nomiss = rownonmiss(bmi, hyp, chl)) |>
  select(bmi, hyp, chl, miss, nomiss)
#> # A tibble: 25 × 5
#>      bmi   hyp   chl  miss nomiss
#>    <dbl> <dbl> <dbl> <int>  <int>
#>  1  NA      NA    NA     3      0
#>  2  22.7     1   187     0      3
#>  3  NA       1   187     1      2
#>  4  NA      NA    NA     3      0
#>  5  20.4     1   113     0      3
#>  6  NA      NA   184     2      1
#>  7  22.5     1   118     0      3
#>  8  30.1     1   187     0      3
#>  9  22       1   238     0      3
#> 10  NA      NA    NA     3      0
#> # ℹ 15 more rows
```

`rowtotal()` and `rowmean()` skip missing values in the same way, which
is useful for scores built from several items. The same count in plain
dplyr uses [`rowSums()`](https://rdrr.io/r/base/colSums.html) on
[`is.na()`](https://rdrr.io/r/base/NA.html):

``` r

health |>
  mutate(miss = rowSums(is.na(pick(bmi:chl)))) |>
  count(miss)
#> # A tibble: 4 × 2
#>    miss     n
#>   <dbl> <int>
#> 1     0    13
#> 2     1     4
#> 3     2     1
#> 4     3     7
```

## Comparisons: the biggest difference from Stata

Stata treats a missing value as larger than any number, so `bmi >= 30`
is true for people with no BMI, and they would silently be counted as
obese. In R, comparing with `NA` gives `NA`, so the result stays
missing:

``` r

health |>
  mutate(obese = bmi >= 30) |>
  select(bmi, obese) |>
  head(8)
#> # A tibble: 8 × 2
#>     bmi obese
#>   <dbl> <lgl>
#> 1  NA   NA   
#> 2  22.7 FALSE
#> 3  NA   NA   
#> 4  NA   NA   
#> 5  20.4 FALSE
#> 6  NA   NA   
#> 7  22.5 FALSE
#> 8  30.1 TRUE
```

That is usually what you want: the nine people without a BMI are not
obese, they are unknown. To code missing as 0 on purpose, say so:

``` r

health |>
  mutate(obese = if_else(bmi >= 30, 1, 0, missing = 0)) |>
  count(obese)
#> # A tibble: 2 × 2
#>   obese     n
#>   <dbl> <int>
#> 1     0    22
#> 2     1     3
```

Only three people have a BMI of 30 or more. Counting the missing as
obese, as Stata would, would have given twelve.

## How to read these results, and caveats

- **Complete cases are a subset.** Using only the 13 complete people
  throws away over 40% of the data, and those people may differ from the
  rest (for example by age).
- **Pairwise and listwise results differ.** A correlation on all
  available pairs uses different people for each pair; listwise uses one
  common set. State which you used.
- **`NA` spreads.** Arithmetic or a comparison with `NA` gives `NA`. Use
  `na.rm = TRUE`, [`is.na()`](https://rdrr.io/r/base/NA.html) or
  [`coalesce()`](https://dplyr.tidyverse.org/reference/coalesce.html) on
  purpose, never by habit.
- **Missing is not random by default.** If missingness relates to the
  outcome, dropping rows biases the result. Consider multiple imputation
  (the mice package) and report a sensitivity analysis. This vignette
  does not cover it.

See the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result)
before reporting.

## Quick reference

| Stata | R |
|----|----|
| `.` | `NA` |
| `tab1 x y, missing` | `tab(data, x, y, missing = TRUE)` |
| `egen s = rowtotal(a b c)` | `egen(data, s = rowtotal(a, b, c))` |
| `egen s = rowtotal(a b c), missing` | `egen(data, s = rowtotal(a, b, c, missing = TRUE))` |
| `egen m = rowmiss(a b c)` | `egen(data, m = rowmiss(a, b, c))` |
| `gen y = (x >= 30) if x != .` | `mutate(y = x >= 30)` |
| `!missing(x)` | `!is.na(x)` |

------------------------------------------------------------------------

Next: [Reading and saving data
files](https://myominnoo.github.io/mStats/articles/reading-and-saving.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
