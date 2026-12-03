# Reading text data files

Reading comma-separated, space-separated and fixed-column text files
with readr, the tidyverse package for text data. This follows UCLA
OARC’s module [Inputting raw data files into
Stata](https://stats.oarc.ucla.edu/stata/modules/inputting-your-data-into-stata/).

``` r

library(mStats)
library(readr)
```

The examples write small files to a temporary folder first, so the
vignette runs anywhere. With your own data, give the path to your file
instead.

## Typing data in

Stata’s data editor has a counterpart in
[`tibble::tribble()`](https://tibble.tidyverse.org/reference/tribble.html),
which lays the values out row by row in code. That keeps small datasets
reproducible:

``` r

cars <- tibble::tribble(
  ~make,           ~mpg, ~weight, ~price,
  "AMC Concord",     22,    2930,   4099,
  "AMC Pacer",       17,    3350,   4749,
  "AMC Spirit",      22,    2640,   3799,
  "Buick Century",   20,    3250,   4816,
  "Buick Electra",   15,    4080,   7827
)
```

## Comma-separated files with names on the first line

``` r

path <- file.path(tempdir(), "auto2.csv")
write_lines(c("make, mpg, weight, price",
              "AMC Concord, 22, 2930, 4099",
              "AMC Pacer, 17, 3350, 4749",
              "AMC Spirit, 22, 2640, 3799",
              "Buick Century, 20, 3250, 4816",
              "Buick Electra, 15, 4080, 7827"), path)

auto2 <- read_csv(path, show_col_types = FALSE)
auto2
#> # A tibble: 5 × 4
#>   make            mpg weight price
#>   <chr>         <dbl>  <dbl> <dbl>
#> 1 AMC Concord      22   2930  4099
#> 2 AMC Pacer        17   3350  4749
#> 3 AMC Spirit       22   2640  3799
#> 4 Buick Century    20   3250  4816
#> 5 Buick Electra    15   4080  7827
```

[`read_csv()`](https://readr.tidyverse.org/reference/read_delim.html)
works out the type of each column and reports it. Check the result with
[`describe()`](https://myominnoo.github.io/mStats/reference/describe.md):

``` r

describe(auto2)
#> Contains data
#>  Observations: 5
#>     Variables: 4
#> --------------------------------------------------------------------------------
#> Variable  Storage  Value
#> name      type     labels  Variable label
#> --------------------------------------------------------------------------------
#> make      str13
#> mpg       double
#> weight    double
#> price     double
#> --------------------------------------------------------------------------------
```

For tab-separated files use
[`read_tsv()`](https://readr.tidyverse.org/reference/read_delim.html),
and for other separators
[`read_delim()`](https://readr.tidyverse.org/reference/read_delim.html).

## Without names on the first line

Without a header, set `col_names = FALSE` and readr names the columns
`X1`, `X2` and so on, as Stata uses `v1`, `v2`. Better to name them as
you read:

``` r

path <- file.path(tempdir(), "auto3.csv")
write_lines(c("AMC Concord, 22, 2930, 4099",
              "AMC Pacer, 17, 3350, 4749",
              "AMC Spirit, 22, 2640, 3799"), path)

read_csv(path, col_names = c("make", "mpg", "weight", "price"),
         show_col_types = FALSE)
#> # A tibble: 3 × 4
#>   make          mpg weight price
#>   <chr>       <dbl>  <dbl> <dbl>
#> 1 AMC Concord    22   2930  4099
#> 2 AMC Pacer      17   3350  4749
#> 3 AMC Spirit     22   2640  3799
```

## Space-separated files

Values separated by spaces, with text that contains spaces in quotes,
are read by
[`read_table()`](https://readr.tidyverse.org/reference/read_table.html).
Unlike Stata’s `infile`, there is no need to say how long the text
column is:

``` r

path <- file.path(tempdir(), "auto4.txt")
write_lines(c('"AMC Concord" 22 2930 4099',
              '"AMC Pacer" 17 3350 4749',
              '"AMC Spirit" 22 2640 3799'), path)

read_delim(path, delim = " ", col_names = c("make", "mpg", "weight", "price"),
           show_col_types = FALSE)
#> # A tibble: 3 × 4
#>   make          mpg weight price
#>   <chr>       <dbl>  <dbl> <dbl>
#> 1 AMC Concord    22   2930  4099
#> 2 AMC Pacer      17   3350  4749
#> 3 AMC Spirit     22   2640  3799
```

## Fixed-column files

In a fixed-format file each variable sits in the same columns on every
line.
[`read_fwf()`](https://readr.tidyverse.org/reference/read_fwf.html)
takes the start and end column of each, as Stata’s `infix` does:

``` r

path <- file.path(tempdir(), "auto5.txt")
write_lines(c("AMC Concord   22 2930 4099",
              "AMC Pacer     17 3350 4749",
              "AMC Spirit    22 2640 3799"), path)

read_fwf(path, fwf_cols(make = c(1, 13), mpg = c(15, 16),
                        weight = c(18, 21), price = c(23, 26)),
         show_col_types = FALSE)
#> # A tibble: 3 × 4
#>   make          mpg weight price
#>   <chr>       <dbl>  <dbl> <dbl>
#> 1 AMC Concord    22   2930  4099
#> 2 AMC Pacer      17   3350  4749
#> 3 AMC Spirit     22   2640  3799
```

## Other formats

- Stata, SPSS and SAS files:
  [`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html),
  `read_sav()`, `read_sas()`.
- Excel: `readxl::read_excel()`.
- Very large text files: `data.table::fread()` or the arrow package.

## Quick reference

| Stata | R |
|----|----|
| `edit` (typing data) | [`tibble::tribble()`](https://tibble.tidyverse.org/reference/tribble.html) |
| `insheet using f.csv` | `read_csv("f.csv")` |
| `insheet a b c using f.csv` | `read_csv("f.csv", col_names = c("a", "b", "c"))` |
| `infile str13 make mpg using f.raw` | `read_delim("f.raw", delim = " ")` or [`read_table()`](https://readr.tidyverse.org/reference/read_table.html) |
| `infix str make 1-13 mpg 15-16 using f.raw` | `read_fwf("f.raw", fwf_cols(make = c(1, 13), mpg = c(15, 16)))` |
