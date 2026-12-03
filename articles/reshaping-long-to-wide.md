# Reshaping data from long to wide

Turning one row per child into one row per family with a column per
child. This follows UCLA OARC’s module [Reshaping data long to
wide](https://stats.oarc.ucla.edu/stata/modules/reshaping-data-long-to-wide/).
The tidyverse tool is
[`tidyr::pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html);
mStats also has
[`reshape_wide()`](https://myominnoo.github.io/mStats/reference/reshape.md),
which follows Stata’s `reshape wide`.

``` r

library(mStats)
library(dplyr)
library(tidyr)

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

## One variable

Say which column holds the new column names, and which holds the values:

``` r

kids |>
  pivot_wider(id_cols = famid, names_from = birth, names_prefix = "age",
              values_from = age)
#> # A tibble: 3 × 4
#>   famid  age1  age2  age3
#>   <dbl> <dbl> <dbl> <dbl>
#> 1     1     9     6     3
#> 2     2     8     6     2
#> 3     3     6     4     2

kids |>
  select(famid, birth, age) |>
  reshape_wide("age", i = famid, j = birth)
#> # A tibble: 3 × 4
#>   famid  age1  age2  age3
#>   <dbl> <dbl> <dbl> <dbl>
#> 1     1     9     6     3
#> 2     2     8     6     2
#> 3     3     6     4     2
```

`id_cols` keeps only the family identifier, which does the job of
dropping `kidname`, `sex` and `wt` first.

## Several variables

Give every variable to spread in `values_from`. tidyr names the new
columns `variable_birth`; `names_sep = ""` gives Stata’s `age1` style:

``` r

kids |>
  pivot_wider(id_cols = famid, names_from = birth,
              values_from = c(kidname, age, wt, sex), names_sep = "")
#> # A tibble: 3 × 13
#>   famid kidname1 kidname2 kidname3  age1  age2  age3   wt1   wt2   wt3 sex1 
#>   <dbl> <chr>    <chr>    <chr>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <chr>
#> 1     1 Beth     Bob      Barb         9     6     3    60    40    20 f    
#> 2     2 Andy     Al       Ann          8     6     2    80    50    20 m    
#> 3     3 Pete     Pam      Phil         6     4     2    60    40    20 m    
#> # ℹ 2 more variables: sex2 <chr>, sex3 <chr>

reshape_wide(kids, c("kidname", "age", "wt", "sex"), i = famid, j = birth)
#> # A tibble: 3 × 13
#>   famid kidname1  age1   wt1 sex1  kidname2  age2   wt2 sex2  kidname3  age3
#>   <dbl> <chr>    <dbl> <dbl> <chr> <chr>    <dbl> <dbl> <chr> <chr>    <dbl>
#> 1     1 Beth         9    60 f     Bob          6    40 m     Barb         3
#> 2     2 Andy         8    80 m     Al           6    50 m     Ann          2
#> 3     3 Pete         6    60 m     Pam          4    40 f     Phil         2
#> # ℹ 2 more variables: wt3 <dbl>, sex3 <chr>
```

A family with fewer children gets `NA` in the columns it has no child
for.

## Text suffixes

Here the column names come from text, `dad` and `mom`:

``` r

dadmoml <- tibble::tribble(
  ~famid, ~name,  ~inc,  ~dadmom,
       2, "Art",  22000, "dad",
       1, "Bill", 30000, "dad",
       3, "Paul", 25000, "dad",
       1, "Bess", 15000, "mom",
       3, "Pat",  50000, "mom",
       2, "Amy",  18000, "mom"
)

dadmoml |>
  pivot_wider(names_from = dadmom, values_from = c(name, inc),
              names_sep = "") |>
  arrange(famid)
#> # A tibble: 3 × 5
#>   famid namedad namemom incdad incmom
#>   <dbl> <chr>   <chr>    <dbl>  <dbl>
#> 1     1 Bill    Bess     30000  15000
#> 2     2 Art     Amy      22000  18000
#> 3     3 Paul    Pat      25000  50000

reshape_wide(dadmoml, c("name", "inc"), i = famid, j = dadmom)
#> # A tibble: 3 × 5
#>   famid namedad incdad namemom incmom
#>   <dbl> <chr>    <dbl> <chr>    <dbl>
#> 1     1 Bill     30000 Bess     15000
#> 2     2 Art      22000 Amy      18000
#> 3     3 Paul     25000 Pat      50000
```

## Quick reference

| Stata | tidyr | mStats |
|----|----|----|
| `reshape wide age, i(famid) j(birth)` | `pivot_wider(id_cols = famid, names_from = birth, values_from = age, names_prefix = "age")` | `reshape_wide(d, "age", i = famid, j = birth)` |
| `reshape wide kidname age, i(famid) j(birth)` | `pivot_wider(names_from = birth, values_from = c(kidname, age), names_sep = "")` | `reshape_wide(d, c("kidname", "age"), i = famid, j = birth)` |
| `..., string` | (any text works) | (any text works) |
