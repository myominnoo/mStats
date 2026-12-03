# Reshaping data from wide to long

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Turning one row per volunteer with a column per sample into one row per
volunteer per sample. This follows UCLA OARC’s module [Reshaping data
wide to
long](https://stats.oarc.ucla.edu/stata/modules/reshaping-data-wide-to-long/).
The tidyverse tool is
[`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html);
mStats also has
[`reshape_long()`](https://myominnoo.github.io/mStats/reference/reshape.md),
which follows Stata’s `reshape long`.

The first two examples use the `Indometh` study in base R: six
volunteers were injected with indomethacin, and the drug’s concentration
in blood (mcg/ml) was measured at timed samples. The last uses `ashina`
from the ISwR package, a crossover trial in which 16 patients with
migraine rated their pain on a visual scale (VAS) after an active drug
and after a placebo. Spreadsheets usually hold such data wide, with one
column per sample or treatment:

``` r

library(mStats)
library(dplyr)
library(tidyr)

# the first four samples, one column per sample
drug <- as_tibble(Indometh) |>
  mutate(Subject = as.integer(as.character(Subject)),
         sample = match(time, unique(time))) |>
  filter(sample <= 4)

conc_wide <- drug |>
  pivot_wider(id_cols = Subject, names_from = sample, names_prefix = "conc",
              values_from = conc)
conc_wide
#> # A tibble: 6 × 5
#>   Subject conc1 conc2 conc3 conc4
#>     <int> <dbl> <dbl> <dbl> <dbl>
#> 1       1  1.5   0.94  0.78  0.48
#> 2       2  2.03  1.63  0.71  0.7 
#> 3       3  2.72  1.49  1.16  0.8 
#> 4       4  1.85  1.39  1.02  0.89
#> 5       5  2.05  1.04  0.81  0.39
#> 6       6  2.31  1.44  1.03  0.84
```

## About the data and the methods

> **Data.**
> [`datasets::Indometh`](https://rdrr.io/r/datasets/Indometh.html)
> (blood concentration of indomethacin in six volunteers at timed
> samples) and
> [`ISwR::ashina`](https://rdrr.io/pkg/ISwR/man/ashina.html) (16
> migraine patients who rated pain on a visual scale after an active
> drug and after a placebo, in a crossover trial).
>
> **Methods.**
> [`pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html)
> (or
> [`reshape_long()`](https://myominnoo.github.io/mStats/reference/reshape.md))
> stacks several columns into one value column plus a name column,
> giving one row per volunteer per sample.

## One variable

Name the columns to stack, where the new name column goes, and where the
values go. `names_prefix` removes the stem so only the sample number is
left:

``` r

long <- conc_wide |>
  pivot_longer(starts_with("conc"), names_to = "sample",
               names_prefix = "conc", names_transform = as.integer,
               values_to = "conc")
long
#> # A tibble: 24 × 3
#>    Subject sample  conc
#>      <int>  <int> <dbl>
#>  1       1      1  1.5 
#>  2       1      2  0.94
#>  3       1      3  0.78
#>  4       1      4  0.48
#>  5       2      1  2.03
#>  6       2      2  1.63
#>  7       2      3  0.71
#>  8       2      4  0.7 
#>  9       3      1  2.72
#> 10       3      2  1.49
#> # ℹ 14 more rows
```

The same with mStats, in Stata’s terms: the stub, the identifier `i` and
the new variable `j`:

``` r

reshape_long(conc_wide, "conc", i = Subject, j = "sample")
#> # A tibble: 24 × 3
#>    Subject sample  conc
#>      <int>  <dbl> <dbl>
#>  1       1      1  1.5 
#>  2       1      2  0.94
#>  3       1      3  0.78
#>  4       1      4  0.48
#>  5       2      1  2.03
#>  6       2      2  1.63
#>  7       2      3  0.71
#>  8       2      4  0.7 
#>  9       3      1  2.72
#> 10       3      2  1.49
#> # ℹ 14 more rows
```

## Two variables at once

Suppose the time of each sample was kept next to its concentration, for
the first two samples:

``` r

both_wide <- drug |>
  filter(sample <= 2) |>
  pivot_wider(id_cols = Subject, names_from = sample,
              values_from = c(time, conc), names_sep = "")
both_wide
#> # A tibble: 6 × 5
#>   Subject time1 time2 conc1 conc2
#>     <int> <dbl> <dbl> <dbl> <dbl>
#> 1       1  0.25   0.5  1.5   0.94
#> 2       2  0.25   0.5  2.03  1.63
#> 3       3  0.25   0.5  2.72  1.49
#> 4       4  0.25   0.5  1.85  1.39
#> 5       5  0.25   0.5  2.05  1.04
#> 6       6  0.25   0.5  2.31  1.44
```

The column names hold two things, the measure and the sample.
`names_pattern` splits them, and `".value"` says the first part names
the value columns:

``` r

both_wide |>
  pivot_longer(time1:conc2, names_to = c(".value", "sample"),
               names_pattern = "([a-z]+)([0-9])",
               names_transform = list(sample = as.integer))
#> # A tibble: 12 × 4
#>    Subject sample  time  conc
#>      <int>  <int> <dbl> <dbl>
#>  1       1      1  0.25  1.5 
#>  2       1      2  0.5   0.94
#>  3       2      1  0.25  2.03
#>  4       2      2  0.5   1.63
#>  5       3      1  0.25  2.72
#>  6       3      2  0.5   1.49
#>  7       4      1  0.25  1.85
#>  8       4      2  0.5   1.39
#>  9       5      1  0.25  2.05
#> 10       5      2  0.5   1.04
#> 11       6      1  0.25  2.31
#> 12       6      2  0.5   1.44
```

With mStats, give both stubs:

``` r

reshape_long(both_wide, c("time", "conc"), i = Subject, j = "sample")
#> # A tibble: 12 × 4
#>    Subject sample  time  conc
#>      <int>  <dbl> <dbl> <dbl>
#>  1       1      1  0.25  1.5 
#>  2       1      2  0.5   0.94
#>  3       2      1  0.25  2.03
#>  4       2      2  0.5   1.63
#>  5       3      1  0.25  2.72
#>  6       3      2  0.5   1.49
#>  7       4      1  0.25  1.85
#>  8       4      2  0.5   1.39
#>  9       5      1  0.25  2.05
#> 10       5      2  0.5   1.04
#> 11       6      1  0.25  2.31
#> 12       6      2  0.5   1.44
```

Several identifier variables together can pick out each row, as
`i(famid birth)` does in Stata: `i = c(var1, var2)`.

## Text instead of numbers

Here the column suffixes are words, `active` and `plac`, for the two
treatments:

``` r

pain <- ISwR::ashina |>
  as_tibble() |>
  mutate(patient = row_number()) |>
  select(patient, vas.active, vas.plac)

pain |>
  pivot_longer(-patient, names_to = "treatment", names_prefix = "vas.",
               values_to = "vas")
#> # A tibble: 32 × 3
#>    patient treatment   vas
#>      <int> <chr>     <int>
#>  1       1 active     -167
#>  2       1 plac       -102
#>  3       2 active     -127
#>  4       2 plac        -39
#>  5       3 active      -58
#>  6       3 plac         32
#>  7       4 active     -103
#>  8       4 plac         28
#>  9       5 active      -35
#> 10       5 plac         16
#> # ℹ 22 more rows

reshape_long(pain, "vas.", i = patient, j = "treatment", string = TRUE)
#> # A tibble: 32 × 3
#>    patient treatment  vas.
#>      <int> <chr>     <int>
#>  1       1 active     -167
#>  2       1 plac       -102
#>  3       2 active     -127
#>  4       2 plac        -39
#>  5       3 active      -58
#>  6       3 plac         32
#>  7       4 active     -103
#>  8       4 plac         28
#>  9       5 active      -35
#> 10       5 plac         16
#> # ℹ 22 more rows
```

## Checking the result

A long dataset should have one row for each identifier and suffix.
mStats’s
[`duplicates()`](https://myominnoo.github.io/mStats/reference/duplicates.md)
reports any repeats:

``` r

duplicates(long, Subject, sample)
#> Duplicates in terms of Subject sample
#> ------------------------------
#> copies | observations  surplus
#> ------------------------------
#>      1 |           24        0
#> ------------------------------
```

## How to read these results, and caveats

- **Check the row count:** long rows = wide rows x number of columns
  stacked. A different number means a column was missed or included by
  mistake.
- **Names carry information.** The column names become values (sample
  number, treatment); strip prefixes with `names_prefix` and convert the
  type (`names_transform`) so they sort correctly.
- **Long data repeat identifiers.** Several rows per person are not
  independent; use paired or repeated-measures methods, not a plain
  t-test on all rows.
- **Wide `NA`s become `NA` rows.** Use `values_drop_na = TRUE` only if
  missing really means not measured.
- **Crossover caveat (`ashina`).** Order of treatment and carry-over
  affect crossover trials; the long form should keep the period so you
  can model it.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | tidyr | mStats |
|----|----|----|
| `reshape long conc, i(Subject) j(sample)` | `pivot_longer(starts_with("conc"), names_prefix = "conc")` | `reshape_long(d, "conc", i = Subject, j = "sample")` |
| `reshape long time conc, i(Subject) j(sample)` | `pivot_longer(names_to = c(".value", "sample"), names_pattern = ...)` | `reshape_long(d, c("time", "conc"), i = Subject, j = "sample")` |
| `..., string` | (any text works) | `string = TRUE` |

------------------------------------------------------------------------

Next: [Reshaping data from long to
wide](https://myominnoo.github.io/mStats/articles/reshaping-long-to-wide.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
