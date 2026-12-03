# Working across many variables

Doing the same thing to many columns at once, which Stata does with
`foreach` loops. This follows UCLA OARC’s module [Working across
variables using
foreach](https://stats.oarc.ucla.edu/stata/modules/working-across-variables-using-foreach/).
In R you rarely need a loop for this.

``` r

library(mStats)
library(dplyr)
library(tidyr)

income <- tibble::tribble(
  ~famid, ~inc1, ~inc2, ~inc3, ~inc4, ~inc5, ~inc6, ~inc7, ~inc8, ~inc9, ~inc10, ~inc11, ~inc12,
       1,  3281,  3413,  3114,  2500,  2700,  3500,  3114,  3319,  3514,   1282,   2434,   2818,
       2,  4042,  3084,  3108,  3150,  3800,  3100,  1531,  2914,  3819,   4124,   4274,   4471,
       3,  6015,  6123,  6113,  6100,  6100,  6200,  6186,  6132,  3123,   4231,   6039,   6215
)
```

## The same calculation on every column: `across()`

[`across()`](https://dplyr.tidyverse.org/reference/across.html) applies
a function to every column you pick, inside
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) or
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html).
`.names` sets the new names; `{.col}` is the old name:

``` r

income |>
  mutate(across(inc1:inc12, \(x) x * 0.10, .names = "tax{.col}")) |>
  select(famid, starts_with("taxinc"))
#> # A tibble: 3 × 13
#>   famid taxinc1 taxinc2 taxinc3 taxinc4 taxinc5 taxinc6 taxinc7 taxinc8 taxinc9
#>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
#> 1     1    328.    341.    311.     250     270     350    311.    332.    351.
#> 2     2    404.    308.    311.     315     380     310    153.    291.    382.
#> 3     3    602.    612.    611.     610     610     620    619.    613.    312.
#> # ℹ 3 more variables: taxinc10 <dbl>, taxinc11 <dbl>, taxinc12 <dbl>
```

The twelve `generate` lines, or the `foreach` loop, become one line, and
the column range works as Stata’s `inc1-inc12` does.

## Calculations that combine columns: go long first

Quarterly totals mean adding months 1 to 3, 4 to 6, and so on. Working
out the month numbers by hand, as the `foreach` version does, is
error-prone. Instead, reshape so each month is a row; then the quarter
is a simple calculation and the sum is a grouped summary:

``` r

monthly <- income |>
  pivot_longer(inc1:inc12, names_to = "month", names_prefix = "inc",
               names_transform = as.integer, values_to = "inc")

monthly |>
  mutate(quarter = (month - 1) %/% 3 + 1) |>
  group_by(famid, quarter) |>
  summarise(inc = sum(inc), .groups = "drop") |>
  pivot_wider(names_from = quarter, names_prefix = "incqtr",
              values_from = inc)
#> # A tibble: 3 × 5
#>   famid incqtr1 incqtr2 incqtr3 incqtr4
#>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
#> 1     1    9808    8700    9947    6534
#> 2     2   10234   10050    8264   12869
#> 3     3   18251   18400   15441   16485
```

## Comparing each column with the one before

Flagging months when income fell needs each month’s previous value. In
long form,
[`lag()`](https://dplyr.tidyverse.org/reference/lead-lag.html) gives it
within each family:

``` r

monthly |>
  group_by(famid) |>
  mutate(lowinc = as.integer(inc < lag(inc))) |>
  ungroup() |>
  pivot_wider(id_cols = famid, names_from = month, names_prefix = "lowinc",
              values_from = lowinc) |>
  select(-lowinc1)
#> # A tibble: 3 × 12
#>   famid lowinc2 lowinc3 lowinc4 lowinc5 lowinc6 lowinc7 lowinc8 lowinc9 lowinc10
#>   <dbl>   <int>   <int>   <int>   <int>   <int>   <int>   <int>   <int>    <int>
#> 1     1       0       1       1       0       0       1       0       0        1
#> 2     2       1       0       0       0       1       1       0       0        0
#> 3     3       0       1       1       0       0       1       1       1        0
#> # ℹ 2 more variables: lowinc11 <int>, lowinc12 <int>
```

Month 1 has no previous month, so its flag is `NA` and is dropped.
Stata’s loop needed an extra `replace` line to set 0 rather than
missing; here the comparison already gives 0 or 1.

## Summaries across columns with mStats

[`egen()`](https://myominnoo.github.io/mStats/reference/egen.md)’s row
functions take several columns at once:

``` r

income |>
  egen(year_total = rowtotal(inc1, inc2, inc3, inc4, inc5, inc6, inc7, inc8,
                             inc9, inc10, inc11, inc12)) |>
  select(famid, year_total)
#> # A tibble: 3 × 2
#>   famid year_total
#>   <dbl>      <dbl>
#> 1     1      34989
#> 2     2      41417
#> 3     3      68577
```

## When you do need a loop

For work that is not a column calculation, such as fitting a model per
outcome, loop over names with
[`purrr::map()`](https://purrr.tidyverse.org/reference/map.html) or a
plain `for` loop:

``` r

for (v in c("inc1", "inc6", "inc12")) {
  cat(v, "mean:", mean(income[[v]]), "\n")
}
#> inc1 mean: 4446 
#> inc6 mean: 4266.667 
#> inc12 mean: 4501.333
```

## Quick reference

| Stata | R |
|----|----|
| `foreach v of varlist inc1-inc12 { gen tax`v’ = `v' * .1 }` | `mutate(across(inc1:inc12, \(x) x * .1, .names = "tax{.col}"))` |
| `foreach q of numlist 1/4 { ... }` | reshape long, compute, [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) + [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html) |
| `inc`curmon’ \< inc`lastmon'` | `inc < lag(inc)` in long form |
| `forvalues i = 1/12 { ... }` | `for (i in 1:12) { ... }` |
