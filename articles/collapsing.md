# Summarising groups into one row each

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Turning one row per person into one row per group, as Stata’s `collapse`
does. This follows UCLA OARC’s module [Collapsing data across
observations](https://stats.oarc.ucla.edu/stata/modules/collapsing-data-across-observations/).

The data are `births` from the Epi package: 500 singleton births in a
London hospital, with birth weight, weeks of gestation, maternal age and
maternal hypertension. Ten babies have no gestation recorded, which
matters when averaging.

``` r

library(mStats)
library(dplyr)

data(births, package = "Epi")
births <- births |>
  mutate(sex = factor(sex, levels = 1:2, labels = c("Male", "Female")))
```

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> 500 singleton births in a London hospital, with birth weight,
> gestation, maternal age and hypertension. Ten babies have no gestation
> recorded.
>
> **Methods.**
> [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
> then
> [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
> (or
> [`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md))
> reduces one row per baby to one row per group. Means, counts and sums
> describe each group; no test is done.

## With dplyr: `group_by()` and `summarise()`

The tidyverse way is to group, then summarise. Each named result becomes
a column, and you get one row per group:

``` r

births |>
  summarise(avgwt = mean(bweight))
#>      avgwt
#> 1 3136.884

births |>
  group_by(sex) |>
  summarise(
    avgwt = mean(bweight),
    avgage = mean(matage),
    babies = n(),
    hypertensive = sum(hyp),
    preterm = sum(preterm, na.rm = TRUE)
  )
#> # A tibble: 2 × 6
#>   sex    avgwt avgage babies hypertensive preterm
#>   <fct>  <dbl>  <dbl>  <int>        <dbl>   <dbl>
#> 1 Male   3230.   34.2    264           43      31
#> 2 Female 3033.   33.9    236           29      32
```

Counting babies of mothers with hypertension needs no dummy variables:
`hyp` is 0 or 1, so [`sum()`](https://rdrr.io/r/base/sum.html) counts
the ones. This replaces Stata’s `tabulate hyp, generate()` followed by
`collapse (sum)`.

Unlike Stata’s `collapse`,
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
does not replace `births`. The result is a new object, so there is no
need to reload the data between examples.

R and Stata differ on missing values. `collapse` skips them, but
[`mean()`](https://rdrr.io/r/base/mean.html) in R returns `NA` if any
value is missing unless you say `na.rm = TRUE`:

``` r

births |>
  group_by(sex) |>
  summarise(avggest = mean(gestwks),
            avggest_complete = mean(gestwks, na.rm = TRUE))
#> # A tibble: 2 × 3
#>   sex    avggest avggest_complete
#>   <fct>    <dbl>            <dbl>
#> 1 Male        NA             38.8
#> 2 Female      NA             38.7
```

## With mStats: `collapse_data()`

[`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md)
gives the same kind of result and knows Stata’s statistic names, such as
[`count()`](https://dplyr.tidyverse.org/reference/count.html) for
non-missing values, `p75()` and `semean()`. Like Stata, it leaves out
missing values, and a bare variable means its mean:

``` r

births |>
  group_by(sex) |>
  collapse_data(gestwks, avgwt = mean(bweight), n = count(gestwks))
#> # A tibble: 2 × 4
#>   sex    gestwks avgwt     n
#>   <fct>    <dbl> <dbl> <int>
#> 1 Male      38.8 3230.   256
#> 2 Female    38.7 3033.   234
```

Here `n` counts the babies with a recorded gestation, so it is smaller
than the number of babies in each sex.

## Keeping the summary next to each row

To add a group’s summary to every row in it, rather than reducing the
data, use
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) on
grouped data:

``` r

births |>
  group_by(sex) |>
  mutate(sex_mean_weight = mean(bweight)) |>
  ungroup() |>
  select(id, sex, bweight, sex_mean_weight) |>
  head()
#> # A tibble: 6 × 4
#>      id sex    bweight sex_mean_weight
#>   <dbl> <fct>    <dbl>           <dbl>
#> 1     1 Female    2974           3033.
#> 2     2 Male      3270           3230.
#> 3     3 Female    2620           3033.
#> 4     4 Male      3751           3230.
#> 5     5 Male      3200           3230.
#> 6     6 Female    3673           3033.
```

## How to read these results, and caveats

- **Collapsing destroys rows.** Keep the original data under its own
  name; you cannot recover the babies from group means.
- **Means hide spread.** Report the SD or counts next to a mean; groups
  with few babies have unstable means.
- **Missing values.** `mean(gestwks)` is `NA` if any value is missing;
  `na.rm = TRUE` averages the 490 who have a value. Say which you used,
  and show `n` of non-missing values.
- **Group differences are not tested.** A difference in mean birth
  weight between sexes needs a t-test or a model before you call it
  real.
- **Keep-next-to-each-row**
  ([`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
  instead of
  [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html))
  keeps all rows and adds the group value, which is safer for later
  steps.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R |
|----|----|
| `collapse bweight` | `summarise(avgwt = mean(bweight))` |
| `collapse bweight, by(sex)` | `group_by(sex) \|> summarise(bweight = mean(bweight))` |
| `collapse (count) n=gestwks, by(sex)` | `group_by(sex) \|> summarise(n = sum(!is.na(gestwks)))` |
| `tab hyp, gen(d)` + `collapse (sum)` | `summarise(hypertensive = sum(hyp))` |
| `egen m = mean(bweight), by(sex)` | `group_by(sex) \|> mutate(m = mean(bweight))` |

------------------------------------------------------------------------

Next: [Combining data: appending and
merging](https://myominnoo.github.io/mStats/articles/combining-data.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
