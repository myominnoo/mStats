# Combining data: appending and merging

Stacking datasets on top of each other, and joining them side by side on
a key. This follows UCLA OARC’s module [Combining
data](https://stats.oarc.ucla.edu/stata/modules/combining-data/).

``` r

library(mStats)
library(dplyr)

dads <- tibble::tribble(
  ~famid, ~name,  ~inc,
       2, "Art",  22000,
       1, "Bill", 30000,
       3, "Paul", 25000
)
moms <- tibble::tribble(
  ~famid, ~name,  ~inc,
       1, "Bess", 15000,
       3, "Pat",  50000,
       2, "Amy",  18000
)
faminc <- tibble::tribble(
  ~famid, ~faminc96, ~faminc97, ~faminc98,
       3,     75000,     76000,     77000,
       1,     40000,     40500,     41000,
       2,     45000,     45400,     45800
)
kids <- tibble::tribble(
  ~famid, ~kidname, ~birth, ~age,
       1,   "Beth",      1,    9,
       1,    "Bob",      2,    6,
       1,   "Barb",      3,    3,
       2,   "Andy",      1,    8,
       2,     "Al",      2,    6,
       2,    "Ann",      3,    2,
       3,   "Pete",      1,    6,
       3,    "Pam",      2,    4,
       3,   "Phil",      3,    2
)
```

## Appending: one dataset under another

[`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
stacks data frames. Naming them with `.id` adds a column that says where
each row came from, so there is no need to add a marker to each file
first, as the UCLA module does:

``` r

parents <- bind_rows(dad = dads, mom = moms, .id = "momdad")
parents
#> # A tibble: 6 × 4
#>   momdad famid name    inc
#>   <chr>  <dbl> <chr> <dbl>
#> 1 dad        2 Art   22000
#> 2 dad        1 Bill  30000
#> 3 dad        3 Paul  25000
#> 4 mom        1 Bess  15000
#> 5 mom        3 Pat   50000
#> 6 mom        2 Amy   18000
```

mStats’s
[`append_data()`](https://myominnoo.github.io/mStats/reference/append_data.md)
behaves like Stata’s `append`, numbering the sources from 0:

``` r

append_data(dads, moms, generate = "source")
#> # A tibble: 6 × 4
#>   famid name    inc source
#>   <dbl> <chr> <dbl>  <int>
#> 1     2 Art   22000      0
#> 2     1 Bill  30000      0
#> 3     3 Paul  25000      0
#> 4     1 Bess  15000      1
#> 5     3 Pat   50000      1
#> 6     2 Amy   18000      1
```

## One-to-one merge

Each family has one dad and one row of income. Stata needs both files
sorted on the key first; R does not.
[`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
keeps every dad and adds the matching income:

``` r

left_join(dads, faminc, by = "famid")
#> # A tibble: 3 × 6
#>   famid name    inc faminc96 faminc97 faminc98
#>   <dbl> <chr> <dbl>    <dbl>    <dbl>    <dbl>
#> 1     2 Art   22000    45000    45400    45800
#> 2     1 Bill  30000    40000    40500    41000
#> 3     3 Paul  25000    75000    76000    77000
```

[`merge_data()`](https://myominnoo.github.io/mStats/reference/merge_data.md)
is mStats’s version of Stata’s `merge`. It adds a `_merge` column and
prints how many rows matched, so mismatches are hard to miss. The `type`
argument says which side must be unique, and it stops with an error if
that is not true:

``` r

merge_data(dads, faminc, by = famid, type = "1:1")
#> not matched, from data           0
#> not matched, from using          0
#> matched                          3
#> # A tibble: 3 × 7
#>   famid name    inc faminc96 faminc97 faminc98 `_merge`
#>   <dbl> <chr> <dbl>    <dbl>    <dbl>    <dbl>    <int>
#> 1     2 Art   22000    45000    45400    45800        3
#> 2     1 Bill  30000    40000    40500    41000        3
#> 3     3 Paul  25000    75000    76000    77000        3
```

## One-to-many merge

Each dad has several children. Joining the dads onto the kids repeats
each dad’s row for each child:

``` r

left_join(kids, dads, by = "famid")
#> # A tibble: 9 × 6
#>   famid kidname birth   age name    inc
#>   <dbl> <chr>   <dbl> <dbl> <chr> <dbl>
#> 1     1 Beth        1     9 Bill  30000
#> 2     1 Bob         2     6 Bill  30000
#> 3     1 Barb        3     3 Bill  30000
#> 4     2 Andy        1     8 Art   22000
#> 5     2 Al          2     6 Art   22000
#> 6     2 Ann         3     2 Art   22000
#> 7     3 Pete        1     6 Paul  25000
#> 8     3 Pam         2     4 Paul  25000
#> 9     3 Phil        3     2 Paul  25000

merge_data(dads, kids, by = famid, type = "1:m")
#> not matched, from data           0
#> not matched, from using          0
#> matched                          9
#> # A tibble: 9 × 7
#>   famid name    inc kidname birth   age `_merge`
#>   <dbl> <chr> <dbl> <chr>   <dbl> <dbl>    <int>
#> 1     2 Art   22000 Andy        1     8        3
#> 2     2 Art   22000 Al          2     6        3
#> 3     2 Art   22000 Ann         3     2        3
#> 4     1 Bill  30000 Beth        1     9        3
#> 5     1 Bill  30000 Bob         2     6        3
#> 6     1 Bill  30000 Barb        3     3        3
#> 7     3 Paul  25000 Pete        1     6        3
#> 8     3 Paul  25000 Pam         2     4        3
#> 9     3 Paul  25000 Phil        3     2        3
```

dplyr checks this too: `relationship = "one-to-many"` makes
[`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
stop if a key repeats on the wrong side.

## Finding rows that do not match

Stata reports unmatched rows in `_merge`. In dplyr,
[`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html)
lists the rows of the first data frame with no partner in the second:

``` r

anti_join(kids, filter(dads, famid != 3), by = "famid")
#> # A tibble: 3 × 4
#>   famid kidname birth   age
#>   <dbl> <chr>   <dbl> <dbl>
#> 1     3 Pete        1     6
#> 2     3 Pam         2     4
#> 3     3 Phil        3     2
```

## Quick reference

| Stata | R |
|----|----|
| `append using moms` | `bind_rows(dads, moms)` |
| `gen momdad = "dad"` before appending | `bind_rows(dad = dads, mom = moms, .id = "momdad")` |
| `merge 1:1 famid using faminc` | `left_join(dads, faminc, by = "famid")` or `merge_data(dads, faminc, by = famid)` |
| `merge 1:m famid using kids` | `merge_data(dads, kids, by = famid, type = "1:m")` |
| `tab _merge` | `tab(merged, "_merge")`, or [`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html) for the misses |
| `sort famid` before merging | not needed |
