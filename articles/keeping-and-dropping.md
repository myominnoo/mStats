# Keeping and dropping variables and observations

Choosing which columns and rows to work with. This follows UCLA OARC’s
module [Subsetting
data](https://stats.oarc.ucla.edu/stata/modules/ubsetting-data/). The
[Working with subsets of
data](https://myominnoo.github.io/mStats/articles/subsetting.md)
vignette covers conditions in more depth.

``` r

library(mStats)
library(dplyr)

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")
```

## Variables: `select()`

[`select()`](https://dplyr.tidyverse.org/reference/select.html) keeps
the columns you name. A minus sign drops them instead:

``` r

auto |>
  select(make, mpg, price) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 74
#>     Variables:  3
#> Label: 1978 automobile data

auto |>
  select(-displacement, -gear_ratio) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 74
#>     Variables: 10
#> Label: 1978 automobile data
```

Stata changes the data in memory, so the UCLA module saves under a new
name to protect the original. In R, `auto` itself is unchanged unless
you assign the result back to it. Assign to a new name to keep both:

``` r

small <- select(auto, make, mpg, price)
ncol(auto)
#> [1] 12
ncol(small)
#> [1] 3
```

## Observations: `filter()`

[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) keeps
the rows where a condition holds. Stata’s `drop if` is the opposite
condition:

``` r

tab(auto, rep78, missing = TRUE)
#> ------------------------------
#> rep78 | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |     2     2.70    2.70
#>     2 |     8    10.81   13.51
#>     3 |    30    40.54   54.05
#>     4 |    18    24.32   78.38
#>     5 |    11    14.86   93.24
#>     . |     5     6.76  100.00
#> ------------------------------
#> Total |    74   100.00        
#> ------------------------------

auto |>
  filter(!is.na(rep78)) |>
  tab(rep78, missing = TRUE)
#> ------------------------------
#> rep78 | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |     2     2.90    2.90
#>     2 |     8    11.59   14.49
#>     3 |    30    43.48   57.97
#>     4 |    18    26.09   84.06
#>     5 |    11    15.94  100.00
#> ------------------------------
#> Total |    69   100.00        
#> ------------------------------
```

`keep if rep78 <= 3` keeps 40 cars in both Stata and R, but for
different reasons. Stata leaves out the missing values because it treats
them as larger than 3; R’s
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) leaves
out any row where the condition is `NA`:

``` r

auto |>
  filter(rep78 <= 3) |>
  tab(rep78, missing = TRUE)
#> ------------------------------
#> rep78 | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |     2     5.00    5.00
#>     2 |     8    20.00   25.00
#>     3 |    30    75.00  100.00
#> ------------------------------
#> Total |    40   100.00        
#> ------------------------------
```

## Reading only part of a file

Stata’s `use varlist if exp using file` reads just some columns and
rows. haven reads only the columns you name with `col_select`, which
saves memory with big files. Rows are filtered after reading:

``` r

haven::read_dta("https://www.stata-press.com/data/r19/auto.dta",
                col_select = c(make, mpg, price, rep78)) |>
  filter(rep78 <= 3) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 40
#>     Variables:  4
#> Label: 1978 automobile data
```

Unlike Stata, the filter can use any column you read, so there is no
error for filtering on a variable left out of the list, as long as you
read it.

## Quick reference

| Stata | R |
|----|----|
| `keep make mpg price` | `select(make, mpg, price)` |
| `drop displacement gear_ratio` | `select(-displacement, -gear_ratio)` |
| `drop if missing(rep78)` | `filter(!is.na(rep78))` |
| `keep if rep78 <= 3` | `filter(rep78 <= 3)` |
| `use make mpg using auto` | `haven::read_dta("auto.dta", col_select = c(make, mpg))` |
