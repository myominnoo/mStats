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
always available, and the MASS package that comes with R holds many
more. The mStats vignettes use small epidemiology datasets such as
`birthwt`, a study of low birth weight:

``` r

head(MASS::birthwt)
#>    low age lwt race smoke ptl ht ui ftv  bwt
#> 85   0  19 182    2     0   0  0  1   0 2523
#> 86   0  33 155    3     0   0  0  0   3 2551
#> 87   0  20 105    1     1   0  0  0   1 2557
#> 88   0  21 108    1     1   0  0  1   2 2594
#> 89   0  18 107    1     1   0  0  1   0 2600
#> 91   0  21 124    3     0   0  0  0   0 2622
```

``` r

data()                         # every dataset in the loaded packages
data(package = "datasets")     # just base R's
data(package = "MASS")         # the MASS package's
```

Each dataset has a help page of its own that names its source:

``` r

?MASS::birthwt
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
| `sysuse auto` | `data(birthwt, package = "MASS")` (any packaged dataset) |

------------------------------------------------------------------------

Next: [How mStats commands are
written](https://myominnoo.github.io/mStats/articles/syntax.md). [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).
