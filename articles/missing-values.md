# Missing values

How mStats and R treat missing values, and where that differs from
Stata. The examples follow UCLA OARC’s module [Missing
values](https://stats.oarc.ucla.edu/stata/modules/missing-values/).

``` r

library(mStats)
library(dplyr)

# reaction times in three trials; NA marks a missing value
trials <- tibble::tribble(
  ~id, ~trial1, ~trial2, ~trial3,
    1,     1.5,     1.4,     1.6,
    2,     1.5,      NA,     1.9,
    3,      NA,     2.0,     1.6,
    4,      NA,      NA,     2.2,
    5,     1.9,     2.1,     2.0,
    6,     1.8,     2.0,     1.9,
    7,      NA,      NA,      NA
)
```

R writes a missing value as `NA`, where Stata uses a dot.

## Summaries use what is there

Each variable is summarised from its own non-missing values, so the
counts differ:

``` r

summ(trials, trial1:trial3)
#> ---------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min  Max
#> ---------------------------------------------
#>   trial1 |   4     1.675  0.2061553  1.5  1.9
#>   trial2 |   4     1.875  0.3201562  1.4  2.1
#>   trial3 |   6  1.866667   0.233809  1.6  2.2
#> ---------------------------------------------
```

[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) leaves
missing values out unless you ask for them. With `missing = TRUE` they
get their own row and count towards the percentages:

``` r

tab(trials, trial1:trial3)
#> -------------------------------
#> trial1 | Freq.  Percent    Cum.
#> -------------------------------
#>    1.5 |     2    50.00   50.00
#>    1.8 |     1    25.00   75.00
#>    1.9 |     1    25.00  100.00
#> -------------------------------
#>  Total |     4   100.00        
#> -------------------------------
#> -------------------------------
#> trial2 | Freq.  Percent    Cum.
#> -------------------------------
#>    1.4 |     1    25.00   25.00
#>      2 |     2    50.00   75.00
#>    2.1 |     1    25.00  100.00
#> -------------------------------
#>  Total |     4   100.00        
#> -------------------------------
#> -------------------------------
#> trial3 | Freq.  Percent    Cum.
#> -------------------------------
#>    1.6 |     2    33.33   33.33
#>    1.9 |     2    33.33   66.67
#>      2 |     1    16.67   83.33
#>    2.2 |     1    16.67  100.00
#> -------------------------------
#>  Total |     6   100.00        
#> -------------------------------
tab(trials, trial2, missing = TRUE)
#> -------------------------------
#> trial2 | Freq.  Percent    Cum.
#> -------------------------------
#>    1.4 |     1    14.29   14.29
#>      2 |     2    28.57   42.86
#>    2.1 |     1    14.29   57.14
#>      . |     3    42.86  100.00
#> -------------------------------
#>  Total |     7   100.00        
#> -------------------------------
```

## Correlations: listwise or pairwise

[`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md)
keeps only rows with every variable present, here three of seven.
[`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md)
uses each pair’s complete rows, so each correlation can rest on a
different number:

``` r

correlate(trials, trial1:trial3)
#> (obs=3)
#> -------------------------------
#>        | trial1  trial2  trial3
#> -------------------------------
#> trial1 | 1.0000                
#> trial2 | 0.9939  1.0000        
#> trial3 | 1.0000  0.9939  1.0000
#> -------------------------------
pwcorr(trials, trial1:trial3, obs = TRUE)
#> -------------------------------
#>        | trial1  trial2  trial3
#> -------------------------------
#> trial1 | 1.0000                
#>        |      4                
#> -------------------------------
#> trial2 | 0.9939  1.0000        
#>        |      3       4        
#> -------------------------------
#> trial3 | 0.7001  0.6439  1.0000
#>        |      4       4       6
#> -------------------------------
```

## Arithmetic with missing values

Any sum that touches an `NA` is `NA`, in R as in Stata:

``` r

trials |>
  mutate(sum1 = trial1 + trial2 + trial3,
         avg1 = (trial1 + trial2 + trial3) / 3)
#> # A tibble: 7 × 6
#>      id trial1 trial2 trial3  sum1  avg1
#>   <dbl>  <dbl>  <dbl>  <dbl> <dbl> <dbl>
#> 1     1    1.5    1.4    1.6   4.5   1.5
#> 2     2    1.5   NA      1.9  NA    NA  
#> 3     3   NA      2      1.6  NA    NA  
#> 4     4   NA     NA      2.2  NA    NA  
#> 5     5    1.9    2.1    2     6     2  
#> 6     6    1.8    2      1.9   5.7   1.9
#> 7     7   NA     NA     NA    NA    NA
```

The row functions in
[`egen()`](https://myominnoo.github.io/mStats/reference/egen.md) skip
missing values instead. `rowtotal()` treats a row with nothing at all as
0, unless you set `missing = TRUE`:

``` r

trials |>
  egen(sum2 = rowtotal(trial1, trial2, trial3),
       sum3 = rowtotal(trial1, trial2, trial3, missing = TRUE),
       avg2 = rowmean(trial1, trial2, trial3),
       miss = rowmiss(trial1, trial2, trial3),
       nomiss = rownonmiss(trial1, trial2, trial3))
#> # A tibble: 7 × 9
#>      id trial1 trial2 trial3  sum2  sum3  avg2  miss nomiss
#>   <dbl>  <dbl>  <dbl>  <dbl> <dbl> <dbl> <dbl> <int>  <int>
#> 1     1    1.5    1.4    1.6   4.5   4.5   1.5     0      3
#> 2     2    1.5   NA      1.9   3.4   3.4   1.7     1      2
#> 3     3   NA      2      1.6   3.6   3.6   1.8     1      2
#> 4     4   NA     NA      2.2   2.2   2.2   2.2     2      1
#> 5     5    1.9    2.1    2     6     6     2       0      3
#> 6     6    1.8    2      1.9   5.7   5.7   1.9     0      3
#> 7     7   NA     NA     NA     0    NA    NA       3      0
```

The same in plain dplyr uses
[`rowSums()`](https://rdrr.io/r/base/colSums.html) and
[`rowMeans()`](https://rdrr.io/r/base/colSums.html) with `na.rm = TRUE`:

``` r

trials |>
  mutate(avg2 = rowMeans(pick(trial1:trial3), na.rm = TRUE),
         miss = rowSums(is.na(pick(trial1:trial3))))
#> # A tibble: 7 × 6
#>      id trial1 trial2 trial3  avg2  miss
#>   <dbl>  <dbl>  <dbl>  <dbl> <dbl> <dbl>
#> 1     1    1.5    1.4    1.6   1.5     0
#> 2     2    1.5   NA      1.9   1.7     1
#> 3     3   NA      2      1.6   1.8     1
#> 4     4   NA     NA      2.2   2.2     2
#> 5     5    1.9    2.1    2     2       0
#> 6     6    1.8    2      1.9   1.9     0
#> 7     7   NA     NA     NA   NaN       3
```

[`rowMeans()`](https://rdrr.io/r/base/colSums.html) gives `NaN`, not
`NA`, for a row with no values at all.

## Comparisons: the biggest difference from Stata

Stata treats a missing value as larger than any number, so
`trial2 < 1.5` is false for missing trials and they are silently coded
0. In R, comparing with `NA` gives `NA`, so the result stays missing:

``` r

trials |>
  mutate(fast = trial2 < 1.5) |>
  select(id, trial2, fast)
#> # A tibble: 7 × 3
#>      id trial2 fast 
#>   <dbl>  <dbl> <lgl>
#> 1     1    1.4 TRUE 
#> 2     2   NA   NA   
#> 3     3    2   FALSE
#> 4     4   NA   NA   
#> 5     5    2.1 FALSE
#> 6     6    2   FALSE
#> 7     7   NA   NA
```

That is usually what you want. To code missing as 0 on purpose, say so:

``` r

trials |>
  mutate(fast = if_else(trial2 < 1.5, 1, 0, missing = 0)) |>
  select(id, trial2, fast)
#> # A tibble: 7 × 3
#>      id trial2  fast
#>   <dbl>  <dbl> <dbl>
#> 1     1    1.4     1
#> 2     2   NA       0
#> 3     3    2       0
#> 4     4   NA       0
#> 5     5    2.1     0
#> 6     6    2       0
#> 7     7   NA       0
```

## Quick reference

| Stata | R |
|----|----|
| `.` | `NA` |
| `tab1 x y, missing` | `tab(data, x, y, missing = TRUE)` |
| `egen s = rowtotal(a b c)` | `egen(data, s = rowtotal(a, b, c))` |
| `egen s = rowtotal(a b c), missing` | `egen(data, s = rowtotal(a, b, c, missing = TRUE))` |
| `egen m = rowmiss(a b c)` | `egen(data, m = rowmiss(a, b, c))` |
| `gen y = (x < 1.5) if x != .` | `mutate(y = x < 1.5)` |
| `!missing(x)` | `!is.na(x)` |
