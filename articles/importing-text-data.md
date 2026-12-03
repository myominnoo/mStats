# Reading text data files

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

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

## About the data and the methods

> **Data.** Four babies from
> [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html) (gestation,
> birth weight, maternal age), with invented ward names, written to
> small text files in a temporary folder. The numbers are only there to
> give the files something to read.
>
> **Methods.** `readr` reads text files
> ([`read_csv()`](https://readr.tidyverse.org/reference/read_delim.html),
> [`read_delim()`](https://readr.tidyverse.org/reference/read_delim.html),
> [`read_fwf()`](https://readr.tidyverse.org/reference/read_fwf.html)).
> It guesses each column’s type from the first rows and reports its
> guess.

## Typing data in

Stata’s data editor has a counterpart in
[`tibble::tribble()`](https://tibble.tidyverse.org/reference/tribble.html),
which lays the values out row by row in code. That keeps small datasets
reproducible. The four babies below are the first four with a recorded
gestation in the `births` data of the Epi package, with gestation
rounded to one decimal; the ward names are invented for this example, to
give a text column that contains spaces:

``` r

babies <- tibble::tribble(
  ~ward,         ~gestwks, ~bweight, ~matage,
  "Labour ward",     38.5,     2974,      34,
  "Labour ward",     38.2,     2620,      35,
  "Postnatal",       39.8,     3751,      31,
  "Postnatal",       38.9,     3200,      33
)
```

## Comma-separated files with names on the first line

``` r

path <- file.path(tempdir(), "babies2.csv")
write_lines(c("ward, gestwks, bweight, matage",
              "Labour ward, 38.5, 2974, 34",
              "Labour ward, 38.2, 2620, 35",
              "Postnatal, 39.8, 3751, 31",
              "Postnatal, 38.9, 3200, 33"), path)

babies2 <- read_csv(path, show_col_types = FALSE)
babies2
#> # A tibble: 4 × 4
#>   ward        gestwks bweight matage
#>   <chr>         <dbl>   <dbl>  <dbl>
#> 1 Labour ward    38.5    2974     34
#> 2 Labour ward    38.2    2620     35
#> 3 Postnatal      39.8    3751     31
#> 4 Postnatal      38.9    3200     33
```

[`read_csv()`](https://readr.tidyverse.org/reference/read_delim.html)
works out the type of each column and reports it. Check the result with
[`describe()`](https://myominnoo.github.io/mStats/reference/describe.md):

``` r

describe(babies2)
#> Contains data
#>  Observations: 4
#>     Variables: 4
#> --------------------------------------------------------------------------------
#> Variable  Storage  Value
#> name      type     labels  Variable label
#> --------------------------------------------------------------------------------
#> ward      str11
#> gestwks   double
#> bweight   double
#> matage    double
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

path <- file.path(tempdir(), "babies3.csv")
write_lines(c("Labour ward, 38.5, 2974, 34",
              "Labour ward, 38.2, 2620, 35",
              "Postnatal, 39.8, 3751, 31"), path)

read_csv(path, col_names = c("ward", "gestwks", "bweight", "matage"),
         show_col_types = FALSE)
#> # A tibble: 3 × 4
#>   ward        gestwks bweight matage
#>   <chr>         <dbl>   <dbl>  <dbl>
#> 1 Labour ward    38.5    2974     34
#> 2 Labour ward    38.2    2620     35
#> 3 Postnatal      39.8    3751     31
```

## Space-separated files

Values separated by spaces, with text that contains spaces in quotes,
are read by
[`read_table()`](https://readr.tidyverse.org/reference/read_table.html).
Unlike Stata’s `infile`, there is no need to say how long the text
column is:

``` r

path <- file.path(tempdir(), "babies4.txt")
write_lines(c('"Labour ward" 38.5 2974 34',
              '"Labour ward" 38.2 2620 35',
              '"Postnatal" 39.8 3751 31'), path)

read_delim(path, delim = " ",
           col_names = c("ward", "gestwks", "bweight", "matage"),
           show_col_types = FALSE)
#> # A tibble: 3 × 4
#>   ward        gestwks bweight matage
#>   <chr>         <dbl>   <dbl>  <dbl>
#> 1 Labour ward    38.5    2974     34
#> 2 Labour ward    38.2    2620     35
#> 3 Postnatal      39.8    3751     31
```

## Fixed-column files

In a fixed-format file each variable sits in the same columns on every
line.
[`read_fwf()`](https://readr.tidyverse.org/reference/read_fwf.html)
takes the start and end column of each, as Stata’s `infix` does:

``` r

path <- file.path(tempdir(), "babies5.txt")
write_lines(c("Labour ward   38.5 2974 34",
              "Labour ward   38.2 2620 35",
              "Postnatal     39.8 3751 31"), path)

read_fwf(path, fwf_cols(ward = c(1, 13), gestwks = c(15, 18),
                        bweight = c(20, 23), matage = c(25, 26)),
         show_col_types = FALSE)
#> # A tibble: 3 × 4
#>   ward        gestwks bweight matage
#>   <chr>         <dbl>   <dbl>  <dbl>
#> 1 Labour ward    38.5    2974     34
#> 2 Labour ward    38.2    2620     35
#> 3 Postnatal      39.8    3751     31
```

## Other formats

- Stata, SPSS and SAS files:
  [`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html),
  `read_sav()`, `read_sas()`.
- Excel: `readxl::read_excel()`.
- Very large text files:
  [`data.table::fread()`](https://rdrr.io/pkg/data.table/man/fread.html)
  or the arrow package.

## How to read these results, and caveats

- **Read the type message.**
  [`read_csv()`](https://readr.tidyverse.org/reference/read_delim.html)
  prints the types it chose. A column read as text when you expected
  numbers usually has a stray character such as `NA` or `,` in it.
- **Guessing can be wrong.** A code such as `007` is read as the
  number 7. Set `col_types =` for IDs, dates and codes.
- **Missing codes.** Values such as `-9` or `999` are numbers to R. Say
  so with `na =` when reading, or recode afterwards.
- **Encoding and decimal commas.** Accented text may need
  `locale = locale(encoding = ...)`; European files may need
  `locale(decimal_mark = ",")`.
- **Fixed-width files** depend on exact column positions: check with
  [`describe()`](https://myominnoo.github.io/mStats/reference/describe.md)
  that no value was cut off.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R |
|----|----|
| `edit` (typing data) | [`tibble::tribble()`](https://tibble.tidyverse.org/reference/tribble.html) |
| `insheet using f.csv` | `read_csv("f.csv")` |
| `insheet a b c using f.csv` | `read_csv("f.csv", col_names = c("a", "b", "c"))` |
| `infile str13 ward gestwks using f.raw` | `read_delim("f.raw", delim = " ")` or [`read_table()`](https://readr.tidyverse.org/reference/read_table.html) |
| `infix str ward 1-13 gestwks 15-18 using f.raw` | `read_fwf("f.raw", fwf_cols(ward = c(1, 13), gestwks = c(15, 18)))` |

------------------------------------------------------------------------

Next: [Working with
dates](https://myominnoo.github.io/mStats/articles/dates.md). [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).
