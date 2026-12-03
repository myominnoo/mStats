# Working with subsets of data

In Stata, most commands take an `if` qualifier that limits them to some
of the observations. mStats has no `if` argument. Filter the data with
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
and pipe the result into the command. This vignette covers the ideas in
UCLA OARC’s module [Using if with Stata
commands](https://stats.oarc.ucla.edu/stata/modules/using-if-with-stata-commands/).

``` r

library(mStats)
library(dplyr)

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta") |>
  select(make, price, mpg, rep78, foreign)
```

## Filter, then run the command

`tabulate rep78 foreign if rep78 >= 4` becomes a filter, then
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) for
the column variable, then
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md):

``` r

auto |>
  filter(rep78 >= 4) |>
  group_by(foreign) |>
  tab(rep78)
#> Columns: foreign
#> --------------------------------
#> rep78 | Domestic  Foreign  Total
#> --------------------------------
#>     4 |        9        9     18
#>     5 |        2        9     11
#> --------------------------------
#> Total |       11       18     29
#> --------------------------------
```

Options work as usual. This adds column percentages and drops the
counts:

``` r

auto |>
  filter(rep78 >= 4) |>
  group_by(foreign) |>
  tab(rep78, col = TRUE, nofreq = TRUE)
#> Columns: foreign
#> ---------------------------------
#> rep78 | Domestic  Foreign   Total
#> ---------------------------------
#>     4 |    81.82    50.00   62.07
#>     5 |    18.18    50.00   37.93
#> ---------------------------------
#> Total |   100.00   100.00  100.00
#> ---------------------------------
```

Because the filter is its own step, you can name a subset once and reuse
it:

``` r

reliable <- auto |> filter(rep78 >= 4)

reliable |> summ(price, mpg)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>    price |  29  6011.379   2055.312  3748  11995
#>      mpg |  29  23.82759   7.066364    14     41
#> ------------------------------------------------
reliable |> count_obs()
#>   29
```

## Missing values: the main difference from Stata

Stata treats a missing value as larger than any number. So in Stata,
`list if rep78 >= 4` also lists the five cars with no repair record, and
you have to add `& !missing(rep78)` to leave them out.

R works the other way. A comparison with `NA` gives `NA`, and
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) keeps
only rows where the condition is `TRUE`. So missing values drop out on
their own:

``` r

auto |>
  filter(rep78 >= 4) |>
  count_obs()
#>   29
```

That gives 29 cars, the answer Stata only gets with `!missing(rep78)`.

When you do want the missing rows, ask for them explicitly:

``` r

auto |>
  filter(rep78 >= 4 | is.na(rep78)) |>
  count_obs()
#>   34
```

One case still needs care. `!=` also returns `NA` for missing values, so
`filter(rep78 != 3)` leaves out cars with no record. Add
`| is.na(rep78)` if they belong in the result.

## Combining conditions

Use `|` for “or” and `&` for “and”, as in Stata.
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) also
accepts several conditions separated by commas, which are combined with
“and”.

``` r

auto |>
  filter(rep78 == 1 | rep78 == 2) |>
  summ(price)
#> --------------------------------------------
#> Variable | Obs  Mean  Std. dev.   Min    Max
#> --------------------------------------------
#>    price |  10  5687   3216.375  3667  14500
#> --------------------------------------------
```

For a list of values, `%in%` is shorter and clearer than a chain of `|`:

``` r

auto |>
  filter(rep78 %in% 3:5) |>
  summ(price)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>    price |  59  6223.847   2880.454  3291  15906
#> ------------------------------------------------
```

Stata’s `inrange(rep78, 3, 5)` is
[`dplyr::between()`](https://dplyr.tidyverse.org/reference/between.html):

``` r

auto |>
  filter(between(rep78, 3, 5)) |>
  summ(price)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>    price |  59  6223.847   2880.454  3291  15906
#> ------------------------------------------------
```

All three give the same 59 cars. Commas combine conditions with “and”:

``` r

auto |>
  filter(foreign == 1, price < 6000) |>
  list_obs(make, price, mpg)
#> +-------------------------------
#> |    |           make  price  mpg
#> +-------------------------------
#> |  1 |     Datsun 210   4589   35
#> |  2 |     Datsun 510   5079   24
#> |  3 |    Fiat Strada   4296   21
#> |  4 |   Honda Accord   5799   25
#> |  5 |    Honda Civic   4499   28
#> +-------------------------------
#> |  6 |      Mazda GLC   3995   30
#> |  7 | Renault Le Car   3895   26
#> |  8 |         Subaru   3798   35
#> |  9 |  Toyota Celica   5899   18
#> | 10 | Toyota Corolla   3748   31
#> +-------------------------------
#> | 11 |  Toyota Corona   5719   18
#> | 12 |      VW Diesel   5397   41
#> | 13 |      VW Rabbit   4697   25
#> +-------------------------------
```

## Summaries for each subset

To repeat a summary over every level of a variable, group the data
rather than writing one filter per level:

``` r

auto |>
  filter(!is.na(rep78)) |>
  group_by(rep78) |>
  summ(price)
#> 
#> -> rep78 = 1
#> ---------------------------------------------
#> Variable | Obs    Mean  Std. dev.   Min   Max
#> ---------------------------------------------
#>    price |   2  4564.5   522.5519  4195  4934
#> ---------------------------------------------
#> 
#> -> rep78 = 2
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>    price |   8  5967.625   3579.357  3667  14500
#> ------------------------------------------------
#> 
#> -> rep78 = 3
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>    price |  30  6429.233    3525.14  3291  15906
#> ------------------------------------------------
#> 
#> -> rep78 = 4
#> ---------------------------------------------
#> Variable | Obs    Mean  Std. dev.   Min   Max
#> ---------------------------------------------
#>    price |  18  6071.5   1709.608  3829  9735
#> ---------------------------------------------
#> 
#> -> rep78 = 5
#> --------------------------------------------
#> Variable | Obs  Mean  Std. dev.   Min    Max
#> --------------------------------------------
#>    price |  11  5913   2615.763  3748  11995
#> --------------------------------------------
```

## Taking a random sample

Stata’s `sample` command keeps a random share of the rows. In R, use
[`slice_sample()`](https://dplyr.tidyverse.org/reference/slice.html),
and set the seed first so the result can be reproduced:

``` r

set.seed(2026)

auto |>
  slice_sample(prop = 0.25) |>
  summ(price, mpg)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>    price |  18  5561.944   2520.005  3291  14500
#>      mpg |  18  20.61111   3.987316    14     28
#> ------------------------------------------------
```

## Quick reference

| Stata                       | R with mStats                              |
|-----------------------------|--------------------------------------------|
| `cmd if x >= 4`             | `data \|> filter(x >= 4) \|> cmd()`        |
| `if x >= 4 & !missing(x)`   | `filter(x >= 4)` (missing values drop out) |
| `if x >= 4` keeping missing | `filter(x >= 4 \| is.na(x))`               |
| `if x == 1 \| x == 2`       | `filter(x %in% c(1, 2))`                   |
| `if inrange(x, 3, 5)`       | `filter(between(x, 3, 5))`                 |
| `if a == 1 & b < 6000`      | `filter(a == 1, b < 6000)`                 |
| `by x: cmd`                 | `data \|> group_by(x) \|> cmd()`           |
| `sample 25`                 | `slice_sample(prop = 0.25)`                |
