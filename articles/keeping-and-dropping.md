# Keeping and dropping variables and observations

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Choosing which columns and rows to work with. This follows UCLA OARC’s
module [Subsetting
data](https://stats.oarc.ucla.edu/stata/modules/ubsetting-data/). The
[Working with subsets of
data](https://myominnoo.github.io/mStats/articles/subsetting.md)
vignette covers conditions in more depth. The data are the `births` data
of the Epi package: 500 singleton births, ten of them with no recorded
gestation.

``` r

library(mStats)
library(dplyr)

data(births, package = "Epi")
```

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> 500 singleton births, ten of them with no recorded gestation.
>
> **Methods.**
> [`select()`](https://dplyr.tidyverse.org/reference/select.html)
> chooses columns and
> [`filter()`](https://dplyr.tidyverse.org/reference/filter.html)
> chooses rows. No statistics are involved; the point is what stays in
> the data.

## Variables: `select()`

[`select()`](https://dplyr.tidyverse.org/reference/select.html) keeps
the columns you name. A minus sign drops them instead:

``` r

births |>
  select(id, bweight, gestwks) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 500
#>     Variables:   3

births |>
  select(-lowbw, -preterm) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 500
#>     Variables:   6
```

Stata changes the data in memory, so the UCLA module saves under a new
name to protect the original. In R, `births` itself is unchanged unless
you assign the result back to it. Assign to a new name to keep both:

``` r

small <- select(births, id, bweight, gestwks)
ncol(births)
#> [1] 8
ncol(small)
#> [1] 3
```

## Observations: `filter()`

[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) keeps
the rows where a condition holds. Stata’s `drop if` is the opposite
condition:

``` r

births |>
  summ(gestwks)
#> -------------------------------------------------
#> Variable | Obs      Mean  Std. dev.    Min    Max
#> -------------------------------------------------
#>  gestwks | 490  38.72186   2.314167  24.69  43.16
#> -------------------------------------------------

births |>
  filter(!is.na(gestwks)) |>
  summ(gestwks)
#> -------------------------------------------------
#> Variable | Obs      Mean  Std. dev.    Min    Max
#> -------------------------------------------------
#>  gestwks | 490  38.72186   2.314167  24.69  43.16
#> -------------------------------------------------
```

`keep if gestwks < 37` keeps the preterm babies in both Stata and R, but
for different reasons about the missing values. Stata leaves them out
because it treats a missing value as larger than any number; R’s
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) leaves
out any row where the condition is `NA`:

``` r

births |>
  filter(gestwks < 37) |>
  summ(gestwks)
#> ------------------------------------------------
#> Variable | Obs     Mean  Std. dev.    Min    Max
#> ------------------------------------------------
#>  gestwks |  63  34.1681   2.826944  24.69  36.99
#> ------------------------------------------------
```

The two differ for `keep if gestwks >= 37`. Stata keeps the missing
values because they count as large; R drops them. State the
missing-value rule you want, such as
`filter(is.na(gestwks) | gestwks >= 37)`.

## Reading only part of a file

Stata’s `use varlist if exp using file` reads just some columns and
rows. haven reads only the columns you name with `col_select`, which
saves memory with big files. Rows are filtered after reading. To show
it, the births are first saved as a Stata file in a temporary folder:

``` r

file <- tempfile(fileext = ".dta")
haven::write_dta(births, file)

haven::read_dta(file, col_select = c(id, bweight, gestwks)) |>
  filter(gestwks < 37) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 63
#>     Variables:  3
```

Unlike Stata, the filter can use any column you read, so there is no
error for filtering on a variable left out of the list, as long as you
read it.

## How to read these results, and caveats

- **Missing values and
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html).**
  `filter(gestwks < 37)` leaves out the ten babies with no gestation,
  because the condition is `NA` for them. Stata also leaves them out of
  `keep if gestwks < 37`, but for a different reason: a missing value
  counts as larger than any number. The two rules disagree for
  `gestwks >= 37`, where Stata keeps missing rows and R drops them.
  Compare row counts before and after.
- **Nothing is lost on disk.** Dropping rows or columns changes the
  object in memory only. Keep the original and assign filtered data to a
  new name.
- **Dropping variables can break later steps**; select what you need at
  the point of use, not once at the start.
- **Read part of a file** with the `n_max` or `col_select` arguments for
  very large files, then confirm the part is representative.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R |
|----|----|
| `keep id bweight gestwks` | `select(id, bweight, gestwks)` |
| `drop lowbw preterm` | `select(-lowbw, -preterm)` |
| `drop if missing(gestwks)` | `filter(!is.na(gestwks))` |
| `keep if gestwks < 37` | `filter(gestwks < 37)` |
| `use id bweight using births` | `haven::read_dta("births.dta", col_select = c(id, bweight))` |

------------------------------------------------------------------------

Next: [Working across many
variables](https://myominnoo.github.io/mStats/articles/across-variables.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
