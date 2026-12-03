# Creating and recoding variables

Computing new variables and grouping values into categories. This
follows UCLA OARC’s module [Creating and recoding
variables](https://stats.oarc.ucla.edu/stata/modules/creating-and-recoding-variables/).

``` r

library(mStats)
library(dplyr)

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")
```

## Computing new variables

Stata’s `generate` and `replace` are both
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) in R. A
new name creates a variable; an existing name changes it. Several can be
made in one step, and later ones can use earlier ones:

``` r

auto <- auto |>
  mutate(
    len_ft = length / 12,
    length2 = length^2,
    loglen = log(length),
    zlength = (length - mean(length)) / sd(length)
  )

summ(auto, length, len_ft, length2, loglen, zlength)
#> ------------------------------------------------------------
#> Variable | Obs          Mean  Std. dev.        Min       Max
#> ------------------------------------------------------------
#>   length |  74      187.9324   22.26634        142       233
#>   len_ft |  74      15.66104   1.855528   11.83333  19.41667
#>  length2 |  74      35807.69   8364.045      20164     54289
#>   loglen |  74      5.229035  0.1201383   4.955827  5.451038
#>  zlength |  74  5.163872e-16          1  -2.062864  2.024022
#> ------------------------------------------------------------
```

Computing the mean and standard deviation in place, rather than typing
rounded values as the UCLA module does, makes `zlength` exactly 0 on
average with a standard deviation of 1.

## Grouping values into categories

[`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
takes conditions in order and uses the first that holds. It replaces
Stata’s `generate` followed by several `replace ... if` lines:

``` r

auto <- auto |>
  mutate(mpg3 = case_when(
    mpg <= 18 ~ 1,
    mpg <= 23 ~ 2,
    .default = 3
  ))

tab(auto, mpg3)
#> ------------------------------
#>  mpg3 | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |    27    36.49   36.49
#>     2 |    24    32.43   68.92
#>     3 |    23    31.08  100.00
#> ------------------------------
#> Total |    74   100.00        
#> ------------------------------
```

Because the conditions are checked in order, the second line only sees
cars above 18, so there is no need to write `mpg >= 19 & mpg <= 23`.

One trap:
[`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
treats a condition that is `NA` as not met, so a car with no `mpg` would
fall through to `.default` and get 3. `mpg` has no missing values, but
when a variable does, give missing values their own line first, such as
`is.na(mpg) ~ NA`, or write the last condition out in full instead of
using `.default`.

[`cut()`](https://rdrr.io/r/base/cut.html) does the same with break
points, and returns a labelled factor:

``` r

auto |>
  mutate(mpg3 = cut(mpg, breaks = c(-Inf, 18, 23, Inf),
                    labels = c("18 or less", "19 to 23", "24 or more"))) |>
  group_by(foreign) |>
  tab(mpg3, col = TRUE)
#> Key: frequency, column percentage
#> Columns: foreign
#> --------------------------------------
#>       mpg3 | Domestic  Foreign   Total
#> --------------------------------------
#> 18 or less |       22        5      27
#>            |    42.31    22.73   36.49
#> --------------------------------------
#>   19 to 23 |       19        5      24
#>            |    36.54    22.73   32.43
#> --------------------------------------
#> 24 or more |       11       12      23
#>            |    21.15    54.55   31.08
#> --------------------------------------
#>      Total |       52       22      74
#>            |   100.00   100.00  100.00
#> --------------------------------------
```

## Stata’s recode rules

If you prefer Stata’s rule syntax,
[`recode_vars()`](https://myominnoo.github.io/mStats/reference/recode_vars.md)
takes the same rules, with optional value labels:

``` r

auto |>
  recode_vars(mpg, rules = c("min/18 = 1 'low'", "19/23 = 2 'middle'",
                             "24/max = 3 'high'"),
              generate = "mpg3a") |>
  tab(mpg3a)
#> -------------------------------
#>  mpg3a | Freq.  Percent    Cum.
#> -------------------------------
#>    low |    27    36.49   36.49
#> middle |    24    32.43   68.92
#>   high |    23    31.08  100.00
#> -------------------------------
#>  Total |    74   100.00        
#> -------------------------------
```

## Different cut points by group

The UCLA module splits mileage at each group’s median. With
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html), the
median is worked out within each group, so one line does it for both:

``` r

auto |>
  group_by(foreign) |>
  mutate(above_median = as.integer(mpg > median(mpg))) |>
  tab(above_median)
#> Columns: foreign
#> ---------------------------------------
#> above_median | Domestic  Foreign  Total
#> ---------------------------------------
#>            0 |       30       11     41
#>            1 |       22       11     33
#> ---------------------------------------
#>        Total |       52       22     74
#> ---------------------------------------
```

That gives the two-way table of `above_median` by `foreign`, because the
data are still grouped. Call
[`ungroup()`](https://dplyr.tidyverse.org/reference/group_by.html) when
the grouping is no longer needed.

## Quick reference

| Stata | R |
|----|----|
| `generate y = x / 12` | `mutate(y = x / 12)` |
| `replace y = x / 12` | `mutate(y = x / 12)` |
| `generate z = (x - 187.93) / 22.27` | `mutate(z = (x - mean(x)) / sd(x))` |
| `gen c = 1 if x <= 18` + `replace` lines | `mutate(c = case_when(x <= 18 ~ 1, ...))` |
| `recode x (min/18=1) (19/23=2), gen(c)` | `recode_vars(data, x, rules = c("min/18 = 1", "19/23 = 2"), generate = "c")` |
| `by g: ... median` | `group_by(g) \|> mutate(... median(x))` |
