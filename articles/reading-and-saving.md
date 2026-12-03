# Reading and saving data files

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Opening, changing and saving a Stata data file from R. This follows UCLA
OARC’s module [Using and saving files in
Stata](https://stats.oarc.ucla.edu/stata/modules/using-and-saving-files-in-stata/).

``` r

library(mStats)
library(dplyr)
```

## About the data and the methods

> **Data.**
> [`MASS::birthwt`](https://rdrr.io/pkg/MASS/man/birthwt.html), 189
> births with low birth weight (`low`, under 2,500 g), mother’s age,
> weight, smoking and other risk factors. It is written to a temporary
> Stata file and read back, so the example runs anywhere.
>
> **Methods.**
> [`haven::write_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
> and `read_dta()` move data between R and Stata files. They keep
> variable and value labels. No statistics are computed.

## Reading a Stata file

[`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
reads a `.dta` file from disk or from a web address. It keeps variable
labels and value labels, which mStats shows. To have a file to read,
this vignette first writes the `birthwt` data (a study of low birth
weight in 189 babies) to a temporary `.dta`, as a stand-in for a file
you already have:

``` r

file <- file.path(tempdir(), "birthwt.dta")
haven::write_dta(MASS::birthwt, file)
```

Now read it back:

``` r

births <- haven::read_dta(file)
describe(births)
#> Contains data
#>  Observations: 189
#>     Variables:  10
#> --------------------------------------------------------------------------------
#> Variable  Storage  Value
#> name      type     labels  Variable label
#> --------------------------------------------------------------------------------
#> low       double
#> age       double
#> lwt       double
#> race      double
#> smoke     double
#> ptl       double
#> ht        double
#> ui        double
#> ftv       double
#> bwt       double
#> --------------------------------------------------------------------------------
```

## Data live in objects

Stata holds one dataset in memory, so it refuses to load another until
you save or `clear`. R has no such limit: each dataset is an object with
a name, and you can keep as many as you like. Changing one leaves the
file on disk alone:

``` r

births2 <- births |>
  mutate(bwt_kg = bwt / 1000)

describe(births2, short = TRUE)
#> Contains data
#>  Observations: 189
#>     Variables:  11
```

`births` is still as it was read, so there is no need for `clear` to get
the original back.

## Saving

[`haven::write_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
writes a Stata file that keeps the labels. Unlike Stata’s `save`, it
overwrites an existing file without asking, so pick the name with care.
This vignette writes to a temporary folder:

``` r

path <- file.path(tempdir(), "births2.dta")
haven::write_dta(births2, path)

haven::read_dta(path) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 189
#>     Variables:  11
```

For files only R will read,
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) and
[`readRDS()`](https://rdrr.io/r/base/readRDS.html) keep every R
attribute exactly. For sharing with other software, CSV is the plain
choice:

``` r

saveRDS(births2, file.path(tempdir(), "births2.rds"))
readr_ok <- requireNamespace("readr", quietly = TRUE)
if (readr_ok) readr::write_csv(births2, file.path(tempdir(), "births2.csv"))
```

## Memory

Old versions of Stata needed `set memory` before loading big files. R
grows as needed, limited only by the computer’s memory. To check how
much an object takes:

``` r

format(object.size(births), units = "Kb")
#> [1] "34.8 Kb"
```

## How to read these results, and caveats

- **Check the round trip.** After reading a file, compare
  [`describe()`](https://myominnoo.github.io/mStats/reference/describe.md)
  with what you expect: the number of rows, the column types and the
  labels.
- **Overwriting is silent.** `write_dta()` replaces an existing file
  without asking. Write to a new name, or keep the raw file untouched
  and save changes under another name.
- **Labelled columns are not factors.** `haven` stores value labels on
  numbers. Convert with
  [`haven::as_factor()`](https://forcats.tidyverse.org/reference/as_factor.html)
  when another R package needs a factor.
- **Stata limits.** Stata files restrict variable names (32 characters,
  no spaces) and string lengths. Rename columns before saving a file
  that Stata users will open.
- **Version.** `write_dta()` writes a Stata 14 file by default; older
  Stata versions cannot read it. Set `version =` for them.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata                   | R                                          |
|-------------------------|--------------------------------------------|
| `use births`            | `births <- haven::read_dta("births.dta")`  |
| `save births2, replace` | `haven::write_dta(births2, "births2.dta")` |
| `use births, clear`     | read it again into the same name           |
| `clear`                 | `rm(births)`                               |
| `describe`              | `describe(births)`                         |

------------------------------------------------------------------------

Next: [Reading text data
files](https://myominnoo.github.io/mStats/articles/importing-text-data.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
