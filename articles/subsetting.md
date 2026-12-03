# Working with subsets of data

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

In Stata, most commands take an `if` qualifier that limits them to some
of the observations. mStats has no `if` argument. Filter the data with
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
and pipe the result into the command. This vignette covers the ideas in
UCLA OARC’s module [Using if with Stata
commands](https://stats.oarc.ucla.edu/stata/modules/using-if-with-stata-commands/).

The examples use the `births` data of the Epi package: 500 singleton
births, ten of them with no recorded gestation.

``` r

library(mStats)
library(dplyr)

data(births, package = "Epi")
births <- births |>
  select(id, bweight, gestwks, matage, hyp, sex) |>
  mutate(sex = factor(sex, levels = 1:2, labels = c("Male", "Female")))
```

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> 500 singleton births with birth weight, gestation (`gestwks`, weeks),
> maternal age, maternal hypertension (`hyp`) and sex. Ten babies have a
> missing `gestwks`.
>
> **Methods.**
> [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) keeps
> the rows where a condition is `TRUE`; the command then summarises only
> those rows. The tables are counts and percentages, not tests.

## Filter, then run the command

`tabulate hyp sex if gestwks >= 37` becomes a filter, then
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) for
the column variable, then
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md):

``` r

births |>
  filter(gestwks >= 37) |>
  group_by(sex) |>
  tab(hyp)
#> Columns: sex
#> ---------------------------
#>   hyp | Male  Female  Total
#> ---------------------------
#>     0 |  193     182    375
#>     1 |   32      20     52
#> ---------------------------
#> Total |  225     202    427
#> ---------------------------
```

Options work as usual. This adds column percentages and drops the
counts:

``` r

births |>
  filter(gestwks >= 37) |>
  group_by(sex) |>
  tab(hyp, col = TRUE, nofreq = TRUE)
#> Columns: sex
#> ------------------------------
#>   hyp |   Male  Female   Total
#> ------------------------------
#>     0 |  85.78   90.10   87.82
#>     1 |  14.22    9.90   12.18
#> ------------------------------
#> Total | 100.00  100.00  100.00
#> ------------------------------
```

Because the filter is its own step, you can name a subset once and reuse
it:

``` r

term <- births |> filter(gestwks >= 37)

term |> summ(bweight, matage)
#> -----------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min   Max
#> -----------------------------------------------
#>  bweight | 427      3281   482.0946  1546  4553
#>   matage | 427  34.07963    3.88185    23    43
#> -----------------------------------------------
term |> count_obs()
#>   427
```

## Missing values: the main difference from Stata

Stata treats a missing value as larger than any number. So in Stata,
`list if gestwks >= 37` also lists the ten babies with no recorded
gestation, and you have to add `& !missing(gestwks)` to leave them out.

R works the other way. A comparison with `NA` gives `NA`, and
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) keeps
only rows where the condition is `TRUE`. So missing values drop out on
their own:

``` r

births |>
  filter(gestwks >= 37) |>
  count_obs()
#>   427
```

That is the answer Stata only gets with `!missing(gestwks)`.

When you do want the missing rows, ask for them explicitly:

``` r

births |>
  filter(gestwks >= 37 | is.na(gestwks)) |>
  count_obs()
#>   437
```

One case still needs care. `!=` also returns `NA` for missing values, so
`filter(gestwks != 40)` leaves out babies with no recorded gestation.
Add `| is.na(gestwks)` if they belong in the result.

## Combining conditions

Use `|` for “or” and `&` for “and”, as in Stata.
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) also
accepts several conditions separated by commas, which are combined with
“and”.

``` r

births |>
  filter(matage < 20 | matage > 40) |>
  summ(bweight)
#> ----------------------------------------------
#> Variable | Obs     Mean  Std. dev.   Min   Max
#> ----------------------------------------------
#>  bweight |  12  3097.75   640.5431  1741  4057
#> ----------------------------------------------
```

For a list of values, `%in%` is shorter and clearer than a chain of `|`:

``` r

births |>
  filter(round(gestwks) %in% 38:40) |>
  summ(bweight)
#> -----------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min   Max
#> -----------------------------------------------
#>  bweight | 321  3256.174     479.17  1546  4553
#> -----------------------------------------------
```

Stata’s `inrange(matage, 25, 35)` is
[`dplyr::between()`](https://dplyr.tidyverse.org/reference/between.html):

``` r

births |>
  filter(between(matage, 25, 35)) |>
  summ(bweight)
#> ----------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min   Max
#> ----------------------------------------------
#>  bweight | 312  3121.125   657.5355  628  4553
#> ----------------------------------------------
```

Commas combine conditions with “and”:

``` r

births |>
  filter(hyp == 1, bweight < 2500) |>
  list_obs(id, bweight, gestwks, matage)
#> +----------------------------------
#> |    |  id  bweight  gestwks  matage
#> +----------------------------------
#> |  1 |  61     2002    36.48      37
#> |  2 |  62     2213    37.68      39
#> |  3 |  69     1946    37.89      33
#> |  4 |  93     2418    36.37      35
#> |  5 | 118     2092    37.96      31
#> +----------------------------------
#> |  6 | 123     1663    35.14      37
#> |  7 | 162     2428    37.22      37
#> |  8 | 165     1999    36.85      39
#> |  9 | 181     1019    28.04      31
#> | 10 | 214      708    27.33      27
#> +----------------------------------
#> | 11 | 221     2404    36.94      40
#> | 12 | 226      981    27.99      29
#> | 13 | 253      693    30.71      34
#> | 14 | 262     1570    34.02      28
#> | 15 | 272     2090    37.22      31
#> +----------------------------------
#> | 16 | 313     1595    30.52      33
#> | 17 | 370     1541    32.53      31
#> | 18 | 381     1824        .      33
#> | 19 | 429     1874    34.19      30
#> | 20 | 439     1324    31.29      25
#> +----------------------------------
```

## Summaries for each subset

To repeat a summary over every level of a variable, group the data
rather than writing one filter per level:

``` r

births |>
  filter(!is.na(gestwks)) |>
  group_by(sex) |>
  summ(bweight)
#> 
#> -> sex = Male
#> ----------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min   Max
#> ----------------------------------------------
#>  bweight | 256  3235.352   635.4645  693  4553
#> ----------------------------------------------
#> 
#> -> sex = Female
#> ----------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min   Max
#> ----------------------------------------------
#>  bweight | 234  3031.509   629.2233  628  4300
#> ----------------------------------------------
```

## Taking a random sample

Stata’s `sample` command keeps a random share of the rows. In R, use
[`slice_sample()`](https://dplyr.tidyverse.org/reference/slice.html),
and set the seed first so the result can be reproduced:

``` r

set.seed(2026)

births |>
  slice_sample(prop = 0.25) |>
  summ(bweight, matage)
#> ----------------------------------------------
#> Variable | Obs     Mean  Std. dev.   Min   Max
#> ----------------------------------------------
#>  bweight | 125  3169.52   606.4461  1324  4516
#>   matage | 125   33.616   4.157744    23    41
#> ----------------------------------------------
```

## How to read these results, and caveats

- **A filter changes the denominator.** Every percentage above is a
  percentage of the filtered rows, not of all 500 babies. Say which
  subset you used when you report it.
- **`NA` is not kept.** In Stata `gestwks >= 37` is true for a missing
  value, so `if gestwks >= 37` keeps the ten babies with no gestation.
  In R the comparison gives `NA`, and
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) drops
  those rows. This is usually what you want, but count the rows before
  and after to be sure.
- **Subsets are not samples.** Looking only at term babies, or only at
  one sex, can change the picture. Choose a subset for a reason you can
  state before you look.
- **Random samples need a seed.** Call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) before
  [`slice_sample()`](https://dplyr.tidyverse.org/reference/slice.html)
  so the sample can be reproduced.

See the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result)
before reporting.

## Quick reference

| Stata                        | R with mStats                               |
|------------------------------|---------------------------------------------|
| `cmd if x >= 37`             | `data \|> filter(x >= 37) \|> cmd()`        |
| `if x >= 37 & !missing(x)`   | `filter(x >= 37)` (missing values drop out) |
| `if x >= 37` keeping missing | `filter(x >= 37 \| is.na(x))`               |
| `if x == 1 \| x == 2`        | `filter(x %in% c(1, 2))`                    |
| `if inrange(x, 25, 35)`      | `filter(between(x, 25, 35))`                |
| `if a == 1 & b < 2500`       | `filter(a == 1, b < 2500)`                  |
| `by x: cmd`                  | `data \|> group_by(x) \|> cmd()`            |
| `sample 25`                  | `slice_sample(prop = 0.25)`                 |

------------------------------------------------------------------------

Next: [Missing
values](https://myominnoo.github.io/mStats/articles/missing-values.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
