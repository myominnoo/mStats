# Summarising groups into one row each

Turning one row per person into one row per group, as Stata’s `collapse`
does. This follows UCLA OARC’s module [Collapsing data across
observations](https://stats.oarc.ucla.edu/stata/modules/collapsing-data-across-observations/).

``` r

library(mStats)
library(dplyr)

kids <- tibble::tribble(
  ~famid, ~kidname, ~birth, ~age, ~wt, ~sex,
       1,   "Beth",      1,    9,  60,  "f",
       1,    "Bob",      2,    6,  40,  "m",
       1,   "Barb",      3,    3,  20,  "f",
       2,   "Andy",      1,    8,  80,  "m",
       2,     "Al",      2,    6,  50,  "m",
       2,    "Ann",      3,    2,  20,  "f",
       3,   "Pete",      1,    6,  60,  "m",
       3,    "Pam",      2,    4,  40,  "f",
       3,   "Phil",      3,    2,  20,  "m"
)
```

## With dplyr: `group_by()` and `summarise()`

The tidyverse way is to group, then summarise. Each named result becomes
a column, and you get one row per group:

``` r

kids |>
  summarise(avgage = mean(age))
#> # A tibble: 1 × 1
#>   avgage
#>    <dbl>
#> 1   5.11

kids |>
  group_by(famid) |>
  summarise(
    avgage = mean(age),
    avgwt = mean(wt),
    numkids = n(),
    girls = sum(sex == "f"),
    boys = sum(sex == "m")
  )
#> # A tibble: 3 × 6
#>   famid avgage avgwt numkids girls  boys
#>   <dbl>  <dbl> <dbl>   <int> <int> <int>
#> 1     1   6       40       3     2     1
#> 2     2   5.33    50       3     1     2
#> 3     3   4       40       3     1     2
```

Counting girls and boys needs no dummy variables: `sex == "f"` is `TRUE`
or `FALSE`, and [`sum()`](https://rdrr.io/r/base/sum.html) counts the
`TRUE`s. This replaces Stata’s `tabulate sex, generate()` followed by
`collapse (sum)`.

Unlike Stata’s `collapse`,
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
does not replace `kids`. The result is a new object, so there is no need
to reload the data between examples.

## With mStats: `collapse_data()`

[`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md)
gives the same result and knows Stata’s statistic names, such as
[`count()`](https://dplyr.tidyverse.org/reference/count.html) for
non-missing values, `p75()` and `semean()`. A bare variable means its
mean, as in Stata:

``` r

kids |>
  group_by(famid) |>
  collapse_data(age, avgwt = mean(wt), numkids = count(birth))
#> # A tibble: 3 × 4
#>   famid   age avgwt numkids
#>   <dbl> <dbl> <dbl>   <int>
#> 1     1  6       40       3
#> 2     2  5.33    50       3
#> 3     3  4       40       3
```

## Keeping the summary next to each row

To add a group’s summary to every row in it, rather than reducing the
data, use
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) on
grouped data:

``` r

kids |>
  group_by(famid) |>
  mutate(family_mean_age = mean(age)) |>
  ungroup()
#> # A tibble: 9 × 7
#>   famid kidname birth   age    wt sex   family_mean_age
#>   <dbl> <chr>   <dbl> <dbl> <dbl> <chr>           <dbl>
#> 1     1 Beth        1     9    60 f                6   
#> 2     1 Bob         2     6    40 m                6   
#> 3     1 Barb        3     3    20 f                6   
#> 4     2 Andy        1     8    80 m                5.33
#> 5     2 Al          2     6    50 m                5.33
#> 6     2 Ann         3     2    20 f                5.33
#> 7     3 Pete        1     6    60 m                4   
#> 8     3 Pam         2     4    40 f                4   
#> 9     3 Phil        3     2    20 m                4
```

## Quick reference

| Stata | R |
|----|----|
| `collapse age` | `summarise(avgage = mean(age))` |
| `collapse age, by(famid)` | `group_by(famid) \|> summarise(age = mean(age))` |
| `collapse (count) n=birth, by(famid)` | `group_by(famid) \|> summarise(n = sum(!is.na(birth)))` |
| `tab sex, gen(d)` + `collapse (sum)` | `summarise(girls = sum(sex == "f"))` |
| `egen m = mean(age), by(famid)` | `group_by(famid) \|> mutate(m = mean(age))` |
