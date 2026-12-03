# Creating and recoding variables

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Computing new variables and grouping values into categories. This
follows UCLA OARC’s module [Creating and recoding
variables](https://stats.oarc.ucla.edu/stata/modules/creating-and-recoding-variables/),
using the `births` data of the Epi package: 500 singleton births, with
birth weight in grams, weeks of gestation, maternal age and the baby’s
sex.

``` r

library(mStats)
library(dplyr)

data(births, package = "Epi")
births <- births |>
  mutate(sex = factor(sex, levels = 1:2, labels = c("Male", "Female")))
```

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> 500 singleton births with birth weight (grams), gestation (weeks),
> maternal age and sex. Ten babies have no gestation.
>
> **Methods.**
> [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
> computes new columns;
> [`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
> and [`cut()`](https://rdrr.io/r/base/cut.html) group values. Grouping
> is arithmetic on the numbers, so the cut points, not the data, decide
> the categories.

## Computing new variables

Stata’s `generate` and `replace` are both
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) in R. A
new name creates a variable; an existing name changes it. Several can be
made in one step, and later ones can use earlier ones:

``` r

births <- births |>
  mutate(
    bw_kg = bweight / 1000,
    bw2 = bweight^2,
    logbw = log(bweight),
    zbw = (bweight - mean(bweight)) / sd(bweight)
  )

summ(births, bweight, bw_kg, bw2, logbw, zbw)
#> -------------------------------------------------------------
#> Variable | Obs           Mean  Std. dev.        Min       Max
#> -------------------------------------------------------------
#>  bweight | 500       3136.884   637.4515        628      4553
#>    bw_kg | 500       3.136884  0.6374515      0.628     4.553
#>      bw2 | 500       10245573    3667483     394384  20729809
#>    logbw | 500       8.023261  0.2593682    6.44254  8.423542
#>      zbw | 500  -2.522526e-17          1  -3.935804  2.221527
#> -------------------------------------------------------------
```

Computing the mean and standard deviation in place, rather than typing
rounded values, makes `zbw` exactly 0 on average with a standard
deviation of 1.

## Grouping values into categories

[`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
takes conditions in order and uses the first that holds. It replaces
Stata’s `generate` followed by several `replace ... if` lines. Here,
gestation is grouped into preterm (under 37 weeks), early term and full
term:

``` r

births <- births |>
  mutate(gest3 = case_when(
    is.na(gestwks) ~ NA,
    gestwks < 37 ~ 1,
    gestwks < 40 ~ 2,
    .default = 3
  ))

tab(births, gest3, missing = TRUE)
#> ------------------------------
#> gest3 | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |    63    12.60   12.60
#>     2 |   290    58.00   70.60
#>     3 |   137    27.40   98.00
#>     . |    10     2.00  100.00
#> ------------------------------
#> Total |   500   100.00        
#> ------------------------------
```

Because the conditions are checked in order, the third line only sees
babies at 37 weeks or more, so there is no need to write
`gestwks >= 37 & gestwks < 40`.

The first line matters.
[`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
treats a condition that is `NA` as not met, so the ten babies with no
recorded gestation would otherwise fall through to `.default` and be
counted as full term. When a variable has missing values, give them
their own line first, as above.

[`cut()`](https://rdrr.io/r/base/cut.html) does the same with break
points, and returns a labelled factor:

``` r

births |>
  mutate(gest3 = cut(gestwks, breaks = c(-Inf, 36.99, 39.99, Inf),
                     labels = c("Preterm", "Early term", "Full term"))) |>
  group_by(sex) |>
  tab(gest3, col = TRUE)
#> Key: frequency, column percentage
#> Columns: sex
#> -----------------------------------
#>      gest3 |   Male  Female   Total
#> -----------------------------------
#>    Preterm |     30      32      62
#>            |  11.72   13.68   12.65
#> -----------------------------------
#> Early term |    158     133     291
#>            |  61.72   56.84   59.39
#> -----------------------------------
#>  Full term |     68      69     137
#>            |  26.56   29.49   27.96
#> -----------------------------------
#>      Total |    256     234     490
#>            | 100.00  100.00  100.00
#> -----------------------------------
```

## Stata’s recode rules

If you prefer Stata’s rule syntax,
[`recode_vars()`](https://myominnoo.github.io/mStats/reference/recode_vars.md)
takes the same rules, with optional value labels:

``` r

births |>
  recode_vars(bweight, rules = c("min/2499 = 1 'low'", "2500/3999 = 2 'normal'",
                                 "4000/max = 3 'high'"),
              generate = "bw3") |>
  tab(bw3)
#> -------------------------------
#>    bw3 | Freq.  Percent    Cum.
#> -------------------------------
#>    low |    60    12.00   12.00
#> normal |   410    82.00   94.00
#>   high |    30     6.00  100.00
#> -------------------------------
#>  Total |   500   100.00        
#> -------------------------------
```

## Different cut points by group

Boys are heavier than girls on average, so one might split birth weight
at each sex’s median. With
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html), the
median is worked out within each group, so one line does it for both:

``` r

births |>
  group_by(sex) |>
  mutate(above_median = as.integer(bweight > median(bweight))) |>
  tab(above_median)
#> Columns: sex
#> ----------------------------------
#> above_median | Male  Female  Total
#> ----------------------------------
#>            0 |  133     118    251
#>            1 |  131     118    249
#> ----------------------------------
#>        Total |  264     236    500
#> ----------------------------------
```

That gives the two-way table of `above_median` by `sex`, because the
data are still grouped. Call
[`ungroup()`](https://dplyr.tidyverse.org/reference/group_by.html) when
the grouping is no longer needed.

## How to read these results, and caveats

- **Missing stays missing.** The gestation groups give `NA` for the ten
  babies with no gestation (the `missing = TRUE` table shows them).
  Without the [`is.na()`](https://rdrr.io/r/base/NA.html) line they
  would fall into the last group.
- **Order of conditions matters** in
  [`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html):
  the first true condition wins.
- **Cut points are choices.** Under 37 weeks is the standard preterm
  definition; the other split at 40 weeks is for illustration. Pick cut
  points before you look at outcomes, and report them.
- **Dichotomising loses information.** Keep the continuous variable for
  models where you can.
- **Check every new variable** with a table of the old against the new
  one.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R |
|----|----|
| `generate y = x / 1000` | `mutate(y = x / 1000)` |
| `replace y = x / 1000` | `mutate(y = x / 1000)` |
| `generate z = (x - 3137) / 637` | `mutate(z = (x - mean(x)) / sd(x))` |
| `gen c = 1 if x < 37` + `replace` lines | `mutate(c = case_when(x < 37 ~ 1, ...))` |
| `recode x (min/2499=1) (2500/3999=2), gen(c)` | `recode_vars(data, x, rules = c("min/2499 = 1", "2500/3999 = 2"), generate = "c")` |
| `by g: ... median` | `group_by(g) \|> mutate(... median(x))` |

------------------------------------------------------------------------

Next: [Keeping and dropping variables and
observations](https://myominnoo.github.io/mStats/articles/keeping-and-dropping.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
