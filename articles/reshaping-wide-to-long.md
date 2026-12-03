# Reshaping data from wide to long

Turning one row per family with a column per year into one row per
family per year. This follows UCLA OARC’s module [Reshaping data wide to
long](https://stats.oarc.ucla.edu/stata/modules/reshaping-data-wide-to-long/).
The tidyverse tool is
[`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html);
mStats also has
[`reshape_long()`](https://myominnoo.github.io/mStats/reference/reshape.md),
which follows Stata’s `reshape long`.

``` r

library(mStats)
library(dplyr)
library(tidyr)

faminc <- tibble::tribble(
  ~famid, ~faminc96, ~faminc97, ~faminc98,
       3,     75000,     76000,     77000,
       1,     40000,     40500,     41000,
       2,     45000,     45400,     45800
)
```

## One variable

Name the columns to stack, where the new name column goes, and where the
values go. `names_prefix` removes the stem so only the year is left:

``` r

long <- faminc |>
  pivot_longer(starts_with("faminc"), names_to = "year",
               names_prefix = "faminc", names_transform = as.integer,
               values_to = "faminc")
long
#> # A tibble: 9 × 3
#>   famid  year faminc
#>   <dbl> <int>  <dbl>
#> 1     3    96  75000
#> 2     3    97  76000
#> 3     3    98  77000
#> 4     1    96  40000
#> 5     1    97  40500
#> 6     1    98  41000
#> 7     2    96  45000
#> 8     2    97  45400
#> 9     2    98  45800
```

The same with mStats, in Stata’s terms: the stub, the identifier `i` and
the new variable `j`:

``` r

reshape_long(faminc, "faminc", i = famid, j = "year")
#> # A tibble: 9 × 3
#>   famid  year faminc
#>   <dbl> <dbl>  <dbl>
#> 1     1    96  40000
#> 2     1    97  40500
#> 3     1    98  41000
#> 4     2    96  45000
#> 5     2    97  45400
#> 6     2    98  45800
#> 7     3    96  75000
#> 8     3    97  76000
#> 9     3    98  77000
```

## Two variables at once

Each child’s height and weight were measured at ages 1 and 2:

``` r

kidshtwt <- tibble::tribble(
  ~famid, ~birth, ~ht1, ~ht2, ~wt1, ~wt2,
       1,      1,  2.8,  3.4,   19,   28,
       1,      2,  2.9,  3.8,   21,   28,
       1,      3,  2.2,  2.9,   20,   23,
       2,      1,  2.0,  3.2,   25,   30,
       2,      2,  1.8,  2.8,   20,   33,
       2,      3,  1.9,  2.4,   22,   33,
       3,      1,  2.2,  3.3,   22,   28,
       3,      2,  2.3,  3.4,   20,   30,
       3,      3,  2.1,  2.9,   22,   31
)
```

The column names hold two things, the measure and the age.
`names_pattern` splits them, and `".value"` says the first part names
the value columns:

``` r

kidshtwt |>
  pivot_longer(ht1:wt2, names_to = c(".value", "age"),
               names_pattern = "([a-z]+)([0-9])",
               names_transform = list(age = as.integer))
#> # A tibble: 18 × 5
#>    famid birth   age    ht    wt
#>    <dbl> <dbl> <int> <dbl> <dbl>
#>  1     1     1     1   2.8    19
#>  2     1     1     2   3.4    28
#>  3     1     2     1   2.9    21
#>  4     1     2     2   3.8    28
#>  5     1     3     1   2.2    20
#>  6     1     3     2   2.9    23
#>  7     2     1     1   2      25
#>  8     2     1     2   3.2    30
#>  9     2     2     1   1.8    20
#> 10     2     2     2   2.8    33
#> 11     2     3     1   1.9    22
#> 12     2     3     2   2.4    33
#> 13     3     1     1   2.2    22
#> 14     3     1     2   3.3    28
#> 15     3     2     1   2.3    20
#> 16     3     2     2   3.4    30
#> 17     3     3     1   2.1    22
#> 18     3     3     2   2.9    31
```

With mStats, give both stubs. Two identifier variables together pick out
each child, as `i(famid birth)` does:

``` r

reshape_long(kidshtwt, c("ht", "wt"), i = c(famid, birth), j = "age")
#> # A tibble: 18 × 5
#>    famid birth   age    ht    wt
#>    <dbl> <dbl> <dbl> <dbl> <dbl>
#>  1     1     1     1   2.8    19
#>  2     1     1     2   3.4    28
#>  3     1     2     1   2.9    21
#>  4     1     2     2   3.8    28
#>  5     1     3     1   2.2    20
#>  6     1     3     2   2.9    23
#>  7     2     1     1   2      25
#>  8     2     1     2   3.2    30
#>  9     2     2     1   1.8    20
#> 10     2     2     2   2.8    33
#> 11     2     3     1   1.9    22
#> 12     2     3     2   2.4    33
#> 13     3     1     1   2.2    22
#> 14     3     1     2   3.3    28
#> 15     3     2     1   2.3    20
#> 16     3     2     2   3.4    30
#> 17     3     3     1   2.1    22
#> 18     3     3     2   2.9    31
```

## Letters instead of numbers

Here the suffixes are `d` for dad and `m` for mom:

``` r

dadmomw <- tibble::tribble(
  ~famid, ~named, ~incd, ~namem, ~incm,
       1, "Bill", 30000, "Bess", 15000,
       2,  "Art", 22000,  "Amy", 18000,
       3, "Paul", 25000,  "Pat", 50000
)

dadmomw |>
  pivot_longer(-famid, names_to = c(".value", "dadmom"),
               names_pattern = "(name|inc)(d|m)")
#> # A tibble: 6 × 4
#>   famid dadmom name    inc
#>   <dbl> <chr>  <chr> <dbl>
#> 1     1 d      Bill  30000
#> 2     1 m      Bess  15000
#> 3     2 d      Art   22000
#> 4     2 m      Amy   18000
#> 5     3 d      Paul  25000
#> 6     3 m      Pat   50000

reshape_long(dadmomw, c("name", "inc"), i = famid, j = "dadmom",
             string = TRUE)
#> # A tibble: 6 × 4
#>   famid dadmom name    inc
#>   <dbl> <chr>  <chr> <dbl>
#> 1     1 d      Bill  30000
#> 2     1 m      Bess  15000
#> 3     2 d      Art   22000
#> 4     2 m      Amy   18000
#> 5     3 d      Paul  25000
#> 6     3 m      Pat   50000
```

## Checking the result

A long dataset should have one row for each identifier and suffix.
mStats’s
[`duplicates()`](https://myominnoo.github.io/mStats/reference/duplicates.md)
reports any repeats:

``` r

duplicates(long, famid, year)
#> Duplicates in terms of famid year
#> ------------------------------
#> copies | observations  surplus
#> ------------------------------
#>      1 |            9        0
#> ------------------------------
```

## Quick reference

| Stata | tidyr | mStats |
|----|----|----|
| `reshape long faminc, i(famid) j(year)` | `pivot_longer(starts_with("faminc"), names_prefix = "faminc")` | `reshape_long(d, "faminc", i = famid, j = "year")` |
| `reshape long ht wt, i(famid birth) j(age)` | `pivot_longer(names_to = c(".value", "age"), names_pattern = ...)` | `reshape_long(d, c("ht", "wt"), i = c(famid, birth), j = "age")` |
| `..., string` | (any text works) | `string = TRUE` |
