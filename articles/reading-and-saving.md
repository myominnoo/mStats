# Reading and saving data files

Opening, changing and saving a Stata data file from R. This follows UCLA
OARC’s module [Using and saving files in
Stata](https://stats.oarc.ucla.edu/stata/modules/using-and-saving-files-in-stata/).

``` r

library(mStats)
library(dplyr)
```

## Reading a Stata file

[`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
reads a `.dta` file from disk or from a web address. It keeps variable
labels and value labels, which mStats shows:

``` r

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")
describe(auto)
#> Contains data
#>  Observations: 74
#>     Variables: 12
#> Label: 1978 automobile data
#> --------------------------------------------------------------------------------
#> Variable      Storage  Value
#> name          type     labels  Variable label
#> --------------------------------------------------------------------------------
#> make          str17            Make and model
#> price         double           Price
#> mpg           double           Mileage (mpg)
#> rep78         double           Repair record 1978
#> headroom      double           Headroom (in.)
#> trunk         double           Trunk space (cu. ft.)
#> weight        double           Weight (lbs.)
#> length        double           Length (in.)
#> turn          double           Turn circle (ft.)
#> displacement  double           Displacement (cu. in.)
#> gear_ratio    double           Gear ratio
#> foreign       double   2       Car origin
#> --------------------------------------------------------------------------------
```

## Data live in objects

Stata holds one dataset in memory, so it refuses to load another until
you save or `clear`. R has no such limit: each dataset is an object with
a name, and you can keep as many as you like. Changing one leaves the
file on disk alone:

``` r

auto2 <- auto |>
  mutate(price2 = 2 * price)

describe(auto2, short = TRUE)
#> Contains data
#>  Observations: 74
#>     Variables: 13
#> Label: 1978 automobile data
```

`auto` is still as it was read, so there is no need for `clear` to get
the original back.

## Saving

[`haven::write_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
writes a Stata file that keeps the labels. Unlike Stata’s `save`, it
overwrites an existing file without asking, so pick the name with care.
This vignette writes to a temporary folder:

``` r

path <- file.path(tempdir(), "auto2.dta")
haven::write_dta(auto2, path)

haven::read_dta(path) |>
  describe(short = TRUE)
#> Contains data
#>  Observations: 74
#>     Variables: 13
#> Label: 1978 automobile data
```

For files only R will read,
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) and
[`readRDS()`](https://rdrr.io/r/base/readRDS.html) keep every R
attribute exactly. For sharing with other software, CSV is the plain
choice:

``` r

saveRDS(auto2, file.path(tempdir(), "auto2.rds"))
readr_ok <- requireNamespace("readr", quietly = TRUE)
if (readr_ok) readr::write_csv(auto2, file.path(tempdir(), "auto2.csv"))
```

## Memory

Old versions of Stata needed `set memory` before loading big files. R
grows as needed, limited only by the computer’s memory. To check how
much an object takes:

``` r

format(object.size(auto), units = "Kb")
#> [1] "38.9 Kb"
```

## Quick reference

| Stata                 | R                                      |
|-----------------------|----------------------------------------|
| `use auto`            | `auto <- haven::read_dta("auto.dta")`  |
| `save auto2, replace` | `haven::write_dta(auto2, "auto2.dta")` |
| `use auto, clear`     | read it again into the same name       |
| `clear`               | `rm(auto)`                             |
| `describe`            | `describe(auto)`                       |
