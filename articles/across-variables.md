# Working across many variables

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Doing the same thing to many columns at once, which Stata does with
`foreach` loops. This follows UCLA OARC’s module [Working across
variables using
foreach](https://stats.oarc.ucla.edu/stata/modules/working-across-variables-using-foreach/).
In R you rarely need a loop for this.

The data are the `Indometh` study in base R: six volunteers were given
an injection of indomethacin, and the drug’s concentration in their
blood (mcg/ml) was measured at eleven times after the dose, from 15
minutes to eight hours. One row per volunteer and one column per sample
is the wide layout the UCLA module starts from.

``` r

library(mStats)
library(dplyr)
library(tidyr)

times <- c(0.25, 0.5, 0.75, 1, 1.25, 2, 3, 4, 5, 6, 8)  # hours after the dose

drug <- as_tibble(Indometh) |>
  mutate(Subject = as.integer(as.character(Subject)),
         sample = match(time, times)) |>
  select(-time) |>
  pivot_wider(names_from = sample, names_prefix = "conc", values_from = conc)

drug
#> # A tibble: 6 × 12
#>   Subject conc1 conc2 conc3 conc4 conc5 conc6 conc7 conc8 conc9 conc10 conc11
#>     <int> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl>
#> 1       1  1.5   0.94  0.78  0.48  0.37  0.19  0.12  0.11  0.08   0.07   0.05
#> 2       2  2.03  1.63  0.71  0.7   0.64  0.36  0.32  0.2   0.25   0.12   0.08
#> 3       3  2.72  1.49  1.16  0.8   0.8   0.39  0.22  0.12  0.11   0.08   0.08
#> 4       4  1.85  1.39  1.02  0.89  0.59  0.4   0.16  0.11  0.1    0.07   0.07
#> 5       5  2.05  1.04  0.81  0.39  0.3   0.23  0.13  0.11  0.08   0.1    0.06
#> 6       6  2.31  1.44  1.03  0.84  0.64  0.42  0.24  0.17  0.13   0.1    0.09
```

## About the data and the methods

> **Data.**
> [`datasets::Indometh`](https://rdrr.io/r/datasets/Indometh.html): six
> volunteers given indomethacin, with blood concentration (mcg/ml)
> measured at 11 times from 15 minutes to 8 hours. It is reshaped to one
> row per volunteer and one column per sample.
>
> **Methods.**
> [`across()`](https://dplyr.tidyverse.org/reference/across.html)
> applies one function to many columns. Concentrations are
> log-transformed because drug levels fall roughly exponentially.
> Comparing each column with the one before shows the change between
> samples.

## The same calculation on every column: `across()`

[`across()`](https://dplyr.tidyverse.org/reference/across.html) applies
a function to every column you pick, inside
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) or
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html).
`.names` sets the new names; `{.col}` is the old name. Drug
concentrations are usually analysed on the log scale:

``` r

drug |>
  mutate(across(conc1:conc11, log, .names = "log_{.col}")) |>
  select(Subject, log_conc1:log_conc4)
#> # A tibble: 6 × 5
#>   Subject log_conc1 log_conc2 log_conc3 log_conc4
#>     <int>     <dbl>     <dbl>     <dbl>     <dbl>
#> 1       1     0.405   -0.0619   -0.248     -0.734
#> 2       2     0.708    0.489    -0.342     -0.357
#> 3       3     1.00     0.399     0.148     -0.223
#> 4       4     0.615    0.329     0.0198    -0.117
#> 5       5     0.718    0.0392   -0.211     -0.942
#> 6       6     0.837    0.365     0.0296    -0.174
```

Eleven `generate` lines, or the `foreach` loop, become one line, and the
column range works as Stata’s `conc1-conc11` does.

## Calculations that combine columns: go long first

Averaging the early, middle and late samples means adding columns 1 to
4, 5 to 8 and 9 to 11. Working out the sample numbers by hand, as the
`foreach` version does, is error-prone. Instead, reshape so each sample
is a row; then the phase is a simple calculation and the mean is a
grouped summary:

``` r

long <- drug |>
  pivot_longer(conc1:conc11, names_to = "sample", names_prefix = "conc",
               names_transform = as.integer, values_to = "conc")

long |>
  mutate(phase = (sample - 1) %/% 4 + 1) |>
  group_by(Subject, phase) |>
  summarise(conc = mean(conc), .groups = "drop") |>
  pivot_wider(names_from = phase, names_prefix = "phase",
              values_from = conc)
#> # A tibble: 6 × 4
#>   Subject phase1 phase2 phase3
#>     <int>  <dbl>  <dbl>  <dbl>
#> 1       1  0.925  0.198 0.0667
#> 2       2  1.27   0.38  0.15  
#> 3       3  1.54   0.382 0.09  
#> 4       4  1.29   0.315 0.08  
#> 5       5  1.07   0.192 0.08  
#> 6       6  1.40   0.368 0.107
```

## Comparing each column with the one before

Flagging samples where the concentration fell needs each sample’s
previous value. In long form,
[`lag()`](https://dplyr.tidyverse.org/reference/lead-lag.html) gives it
within each volunteer:

``` r

long |>
  group_by(Subject) |>
  mutate(fell = as.integer(conc < lag(conc))) |>
  ungroup() |>
  pivot_wider(id_cols = Subject, names_from = sample, names_prefix = "fell",
              values_from = fell) |>
  select(-fell1)
#> # A tibble: 6 × 11
#>   Subject fell2 fell3 fell4 fell5 fell6 fell7 fell8 fell9 fell10 fell11
#>     <int> <int> <int> <int> <int> <int> <int> <int> <int>  <int>  <int>
#> 1       1     1     1     1     1     1     1     1     1      1      1
#> 2       2     1     1     1     1     1     1     1     0      1      1
#> 3       3     1     1     1     0     1     1     1     1      1      0
#> 4       4     1     1     1     1     1     1     1     1      1      0
#> 5       5     1     1     1     1     1     1     1     1      0      1
#> 6       6     1     1     1     1     1     1     1     1      1      1
```

Sample 1 has no previous sample, so its flag is `NA` and is dropped.
Stata’s loop needed an extra `replace` line to set 0 rather than
missing; here the comparison already gives 0 or 1.

## Summaries across columns with mStats

[`egen()`](https://myominnoo.github.io/mStats/reference/egen.md)’s row
functions take several columns at once:

``` r

drug |>
  egen(mean_conc = rowmean(conc1, conc2, conc3, conc4, conc5, conc6, conc7,
                           conc8, conc9, conc10, conc11)) |>
  select(Subject, mean_conc)
#> # A tibble: 6 × 2
#>   Subject mean_conc
#>     <int>     <dbl>
#> 1       1     0.426
#> 2       2     0.64 
#> 3       3     0.725
#> 4       4     0.605
#> 5       5     0.482
#> 6       6     0.674
```

## When you do need a loop

For work that is not a column calculation, such as fitting a model per
outcome, loop over names with
[`purrr::map()`](https://purrr.tidyverse.org/reference/map.html) or a
plain `for` loop:

``` r

for (v in c("conc1", "conc6", "conc11")) {
  cat(v, "mean:", mean(drug[[v]]), "\n")
}
#> conc1 mean: 2.076667 
#> conc6 mean: 0.3316667 
#> conc11 mean: 0.07166667
```

## How to read these results, and caveats

- **Six volunteers is a tiny sample.** Row-wise summaries describe these
  six people; do not generalise them.
- **Logs need positive values.**
  [`log()`](https://rdrr.io/r/base/Log.html) of zero or a negative gives
  `-Inf` or `NaN`. Check the minimum before transforming.
- **Wide layouts make “the previous column” depend on column order.** If
  the order is wrong, so is every difference. Going long first (see the
  reshaping vignettes) is safer.
- **`NA` in any column** makes a row total `NA`; use `na.rm = TRUE`
  deliberately and report how many values were missing.
- **A loop is rarely needed**, but when you use one, check the result
  against a single hand-calculated row.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R |
|----|----|
| `foreach v of varlist conc1-conc11 { gen log`v’ = ln(`v') }` | `mutate(across(conc1:conc11, log, .names = "log_{.col}"))` |
| `foreach q of numlist 1/3 { ... }` | reshape long, compute, [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) + [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html) |
| `conc`cur’ \< conc`last'` | `conc < lag(conc)` in long form |
| `forvalues i = 1/11 { ... }` | `for (i in 1:11) { ... }` |

------------------------------------------------------------------------

Next: [Summarising groups into one row
each](https://myominnoo.github.io/mStats/articles/collapsing.md). [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).
