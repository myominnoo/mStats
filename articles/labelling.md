# Labelling data, variables and values

Labels for the dataset, its variables and their values, which mStats
shows in its output. This follows UCLA OARC’s module [Labeling data,
variables and
values](https://stats.oarc.ucla.edu/stata/modules/labeling-data/).

``` r

library(mStats)
library(dplyr)

# start from a copy with no labels, as the UCLA module does
auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta") |>
  haven::zap_labels() |>
  haven::zap_label()
```

## The dataset label

``` r

auto <- label_data(auto, "Auto data for the year 1978")
describe(auto, short = TRUE)
#> Contains data
#>  Observations: 74
#>     Variables: 12
#> Label: Auto data for the year 1978
```

## Variable labels

[`label_variable()`](https://myominnoo.github.io/mStats/reference/labels.md)
takes `variable = "text"` pairs, so several can be set in one call:

``` r

auto <- auto |>
  label_variable(
    rep78 = "Repair record in 1978",
    price = "Price of the car in 1978",
    mpg = "Miles per gallon",
    foreign = "Origin of the car, foreign or domestic"
  )

describe(auto, rep78, price, mpg, foreign)
#> --------------------------------------------------------------------------------
#> Variable  Storage  Value
#> name      type     labels  Variable label
#> --------------------------------------------------------------------------------
#> rep78     double           Repair record in 1978
#> price     double           Price of the car in 1978
#> mpg       double           Miles per gallon
#> foreign   double           Origin of the car, foreign or domestic
#> --------------------------------------------------------------------------------
```

## Value labels

As in Stata, value labels take two steps: define a set, then attach it
to one or more variables:

``` r

origin <- label_define(`Domestic car` = 0, `Foreign car` = 1)
auto <- label_values(auto, foreign, labels = origin)
```

From then on, mStats commands show the labels:

``` r

tab(auto, foreign)
#> -------------------------------------
#>      foreign | Freq.  Percent    Cum.
#> -------------------------------------
#> Domestic car |    52    70.27   70.27
#>  Foreign car |    22    29.73  100.00
#> -------------------------------------
#>        Total |    74   100.00        
#> -------------------------------------
ttest(auto, mpg, by = foreign)
#> ------------------------------------------------------------------------
#>     Variable | Obs      Mean  Std. err.  Std. dev.    [95% CI          ]
#> ------------------------------------------------------------------------
#> Domestic car |  52  19.82692   0.657777   4.743297   18.50638   21.14747
#>  Foreign car |  22  24.77273    1.40951   6.611187   21.84149   27.70396
#>     Combined |  74   21.2973  0.6725511   5.785503    19.9569   22.63769
#>         diff |                                      -7.661225  -2.230384
#> ------------------------------------------------------------------------
#> H0: diff = 0
#> t = -3.6308   Degrees of freedom = 72
#> Pr(T < t) = 0.0003
#> Pr(|T| > |t|) = 0.0005
#> Pr(T > t) = 0.9997
```

`nolabel = TRUE` shows the codes instead:

``` r

tab(auto, foreign, nolabel = TRUE)
#> --------------------------------
#> foreign | Freq.  Percent    Cum.
#> --------------------------------
#>       0 |    52    70.27   70.27
#>       1 |    22    29.73  100.00
#> --------------------------------
#>   Total |    74   100.00        
#> --------------------------------
```

## Labels and other R packages

mStats stores labels the way haven does, so they survive
[`haven::write_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
and come back from
[`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html).
Most R functions ignore them, though. For plots and models outside
mStats, turn a labelled variable into a factor:

``` r

auto |>
  mutate(foreign = haven::as_factor(foreign)) |>
  count(foreign)
#> # A tibble: 2 × 2
#>   foreign     n
#>   <fct>   <int>
#> 1 0          52
#> 2 1          22
```

## Quick reference

| Stata | mStats |
|----|----|
| `label data "text"` | `label_data(data, "text")` |
| `label variable mpg "text"` | `label_variable(data, mpg = "text")` |
| `label define yn 0 "no" 1 "yes"` | `yn <- label_define(no = 0, yes = 1)` |
| `label values foreign yn` | `label_values(data, foreign, labels = yn)` |
| `tabulate foreign, nolabel` | `tab(data, foreign, nolabel = TRUE)` |
