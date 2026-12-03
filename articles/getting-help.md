# Getting help

This vignette covers the ideas in UCLA OARC’s module [Getting help using
Stata](https://stats.oarc.ucla.edu/stata/modules/getting-help-using-stata/),
the R way.

## Help for one command

Stata’s `help summarize` shows a command’s syntax, options and examples.
In R, put `?` in front of a function name, or call
[`help()`](https://rdrr.io/r/utils/help.html):

``` r

?summ
help("tab", package = "mStats")
```

Every mStats help page ends with examples. Run them all with
[`example()`](https://rdrr.io/r/utils/example.html):

``` r

example("tab", package = "mStats")
```

## Searching for a topic

Stata’s `search memory` looks for a word across its manuals. In R,
[`help.search()`](https://rdrr.io/r/utils/help.search.html), or `??` for
short, searches every installed package:

``` r

??"cross-tabulation"
help.search("odds ratio", package = "mStats")
```

To see every command in mStats, list the package index:

``` r

help(package = "mStats")
```

## Vignettes

Longer, worked examples like this one are vignettes. List the ones in
mStats, or open one by name:

``` r

browseVignettes("mStats")
vignette("subsetting", package = "mStats")
```

## Example data

Stata ships sample data that `sysuse auto` loads, and `sysuse dir`
lists. R does the same with
[`data()`](https://rdrr.io/r/utils/data.html). Base R’s datasets are
always available:

``` r

head(mtcars)
#>                    mpg cyl disp  hp drat    wt  qsec vs am gear carb
#> Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
#> Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
#> Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
#> Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
#> Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2
#> Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1
```

``` r

data()                         # every dataset in the loaded packages
data(package = "datasets")     # just base R's
```

The mStats vignettes use Stata’s own example files, read straight from
Stata Press with haven:

``` r

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")
```

## Help on the web

- The [mStats website](https://myominnoo.github.io/mStats/) has every
  help page and vignette.
- For R in general, [R for Data Science](https://r4ds.hadley.nz/) is a
  free book built on the tidyverse.
- Searching an error message in quotes, together with “R”, usually finds
  the answer on Stack Overflow or Posit Community.

## Quick reference

| Stata | R |
|----|----|
| `help summarize` | [`?summ`](https://myominnoo.github.io/mStats/reference/summ.md) |
| `search memory` | `??memory` |
| `sysuse dir` | [`data()`](https://rdrr.io/r/utils/data.html) |
| `sysuse auto` | `haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")` |
