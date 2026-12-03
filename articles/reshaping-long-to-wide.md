# Reshaping data from long to wide

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Turning one row per volunteer per sample into one row per volunteer with
a column per sample. This follows UCLA OARC’s module [Reshaping data
long to
wide](https://stats.oarc.ucla.edu/stata/modules/reshaping-data-long-to-wide/).
The tidyverse tool is
[`tidyr::pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html);
mStats also has
[`reshape_wide()`](https://myominnoo.github.io/mStats/reference/reshape.md),
which follows Stata’s `reshape wide`.

The data are the `Indometh` study in base R: six volunteers were
injected with indomethacin, and the drug’s concentration in blood
(mcg/ml) was measured at timed samples. It is already long, one row per
volunteer and sample. The first four samples are enough to see the idea:

``` r

library(mStats)
library(dplyr)
library(tidyr)

drug <- as_tibble(Indometh) |>
  mutate(Subject = as.integer(as.character(Subject)),
         sample = match(time, unique(time))) |>
  filter(sample <= 4)

drug
#> # A tibble: 24 × 4
#>    Subject  time  conc sample
#>      <int> <dbl> <dbl>  <int>
#>  1       1  0.25  1.5       1
#>  2       1  0.5   0.94      2
#>  3       1  0.75  0.78      3
#>  4       1  1     0.48      4
#>  5       2  0.25  2.03      1
#>  6       2  0.5   1.63      2
#>  7       2  0.75  0.71      3
#>  8       2  1     0.7       4
#>  9       3  0.25  2.72      1
#> 10       3  0.5   1.49      2
#> # ℹ 14 more rows
```

## About the data and the methods

> **Data.**
> [`datasets::Indometh`](https://rdrr.io/r/datasets/Indometh.html): six
> volunteers given indomethacin, with blood concentration (mcg/ml) at
> timed samples. It is already long; the first four samples are used.
>
> **Methods.**
> [`pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html)
> (or
> [`reshape_wide()`](https://myominnoo.github.io/mStats/reference/reshape.md))
> spreads a name column into new columns, giving one row per volunteer
> with a column per sample.

## One variable

Say which column holds the new column names, and which holds the values:

``` r

drug |>
  pivot_wider(id_cols = Subject, names_from = sample, names_prefix = "conc",
              values_from = conc)
#> # A tibble: 6 × 5
#>   Subject conc1 conc2 conc3 conc4
#>     <int> <dbl> <dbl> <dbl> <dbl>
#> 1       1  1.5   0.94  0.78  0.48
#> 2       2  2.03  1.63  0.71  0.7 
#> 3       3  2.72  1.49  1.16  0.8 
#> 4       4  1.85  1.39  1.02  0.89
#> 5       5  2.05  1.04  0.81  0.39
#> 6       6  2.31  1.44  1.03  0.84

drug |>
  select(Subject, sample, conc) |>
  reshape_wide("conc", i = Subject, j = sample)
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

`id_cols` keeps only the volunteer identifier, which does the job of
dropping `time` first.

## Several variables

Give every variable to spread in `values_from`. tidyr names the new
columns `variable_sample`; `names_sep = ""` gives Stata’s `conc1` style:

``` r

drug |>
  pivot_wider(id_cols = Subject, names_from = sample,
              values_from = c(time, conc), names_sep = "")
#> # A tibble: 6 × 9
#>   Subject time1 time2 time3 time4 conc1 conc2 conc3 conc4
#>     <int> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1       1  0.25   0.5  0.75     1  1.5   0.94  0.78  0.48
#> 2       2  0.25   0.5  0.75     1  2.03  1.63  0.71  0.7 
#> 3       3  0.25   0.5  0.75     1  2.72  1.49  1.16  0.8 
#> 4       4  0.25   0.5  0.75     1  1.85  1.39  1.02  0.89
#> 5       5  0.25   0.5  0.75     1  2.05  1.04  0.81  0.39
#> 6       6  0.25   0.5  0.75     1  2.31  1.44  1.03  0.84

reshape_wide(drug, c("time", "conc"), i = Subject, j = sample)
#> # A tibble: 6 × 9
#>   Subject time1 conc1 time2 conc2 time3 conc3 time4 conc4
#>     <int> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1       1  0.25  1.5    0.5  0.94  0.75  0.78     1  0.48
#> 2       2  0.25  2.03   0.5  1.63  0.75  0.71     1  0.7 
#> 3       3  0.25  2.72   0.5  1.49  0.75  1.16     1  0.8 
#> 4       4  0.25  1.85   0.5  1.39  0.75  1.02     1  0.89
#> 5       5  0.25  2.05   0.5  1.04  0.75  0.81     1  0.39
#> 6       6  0.25  2.31   0.5  1.44  0.75  1.03     1  0.84
```

A volunteer with fewer samples would get `NA` in the columns they have
no sample for.

## Text suffixes

Here the column names come from text, `active` and `plac`. The pain
scores of the `ashina` crossover trial (ISwR package) are stacked into
long form first:

``` r

pain <- ISwR::ashina |>
  as_tibble() |>
  mutate(patient = row_number()) |>
  pivot_longer(c(vas.active, vas.plac), names_to = "treatment",
               names_prefix = "vas.", values_to = "vas") |>
  select(patient, treatment, vas)

pain |>
  pivot_wider(names_from = treatment, values_from = vas, names_sep = "")
#> # A tibble: 16 × 3
#>    patient active  plac
#>      <int>  <int> <int>
#>  1       1   -167  -102
#>  2       2   -127   -39
#>  3       3    -58    32
#>  4       4   -103    28
#>  5       5    -35    16
#>  6       6   -164   -42
#>  7       7     -3   -27
#>  8       8     25   -30
#>  9       9    -61   -47
#> 10      10    -45     8
#> 11      11    -38    12
#> 12      12     29    11
#> 13      13      2    -9
#> 14      14    -18    -1
#> 15      15    -74     3
#> 16      16    -72   -36

reshape_wide(pain, "vas", i = patient, j = treatment)
#> # A tibble: 16 × 3
#>    patient vasactive vasplac
#>      <int>     <int>   <int>
#>  1       1      -167    -102
#>  2       2      -127     -39
#>  3       3       -58      32
#>  4       4      -103      28
#>  5       5       -35      16
#>  6       6      -164     -42
#>  7       7        -3     -27
#>  8       8        25     -30
#>  9       9       -61     -47
#> 10      10       -45       8
#> 11      11       -38      12
#> 12      12        29      11
#> 13      13         2      -9
#> 14      14       -18      -1
#> 15      15       -74       3
#> 16      16       -72     -36
```

## How to read these results, and caveats

- **The identifier must be unique within a sample.** Duplicates give a
  list-column and a warning, not a wrong number; read the warning.
- **Drop columns that vary within a person** (such as `time` here)
  before spreading, or use `id_cols`, or each combination becomes its
  own row.
- **Missing combinations become `NA`.** A volunteer without a sample 3
  gets an `NA` cell; do not read it as zero.
- **Wide is for display and some tests;** keep a long copy for plotting
  and repeated-measures models.
- **Column names** from numbers are not valid R names without a prefix;
  use `names_prefix` as shown.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | tidyr | mStats |
|----|----|----|
| `reshape wide conc, i(Subject) j(sample)` | `pivot_wider(id_cols = Subject, names_from = sample, values_from = conc, names_prefix = "conc")` | `reshape_wide(d, "conc", i = Subject, j = sample)` |
| `reshape wide time conc, i(Subject) j(sample)` | `pivot_wider(names_from = sample, values_from = c(time, conc), names_sep = "")` | `reshape_wide(d, c("time", "conc"), i = Subject, j = sample)` |
| `..., string` | (any text works) | (any text works) |

------------------------------------------------------------------------

Next: [An overview of statistical
tests](https://myominnoo.github.io/mStats/articles/statistical-tests.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
