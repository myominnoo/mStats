# Labelling data, variables and values

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Labels for the dataset, its variables and their values, which mStats
shows in its output. This follows UCLA OARC’s module [Labeling data,
variables and
values](https://stats.oarc.ucla.edu/stata/modules/labeling-data/).

``` r

library(mStats)
library(dplyr)

# birthwt arrives with no labels, as the UCLA module's starting file does
births <- MASS::birthwt
```

## About the data and the methods

> **Data.**
> [`MASS::birthwt`](https://rdrr.io/pkg/MASS/man/birthwt.html), 189
> births. The data arrive with no labels, as the UCLA module’s starting
> file does; the vignette adds a dataset label, variable labels and
> value labels.
>
> **Methods.**
> [`label_data()`](https://myominnoo.github.io/mStats/reference/labels.md),
> [`label_variable()`](https://myominnoo.github.io/mStats/reference/labels.md)
> and
> [`label_values()`](https://myominnoo.github.io/mStats/reference/labels.md)
> store labels as attributes. mStats commands print them. A
> [`ttest()`](https://myominnoo.github.io/mStats/reference/ttest.md) on
> the labelled data compares birth weight by smoking.

## The dataset label

``` r

births <- label_data(births, "Risk factors for low birth weight, 189 births")
describe(births, short = TRUE)
#> Contains data
#>  Observations: 189
#>     Variables:  10
#> Label: Risk factors for low birth weight, 189 births
```

## Variable labels

[`label_variable()`](https://myominnoo.github.io/mStats/reference/labels.md)
takes `variable = "text"` pairs, so several can be set in one call:

``` r

births <- births |>
  label_variable(
    low = "Birth weight under 2500 g",
    age = "Mother's age in years",
    lwt = "Mother's weight at last period, pounds",
    smoke = "Mother smoked during pregnancy",
    bwt = "Birth weight in grams"
  )

describe(births, low, age, lwt, smoke, bwt)
#> --------------------------------------------------------------------------------
#> Variable  Storage  Value
#> name      type     labels  Variable label
#> --------------------------------------------------------------------------------
#> low       int              Birth weight under 2500 g
#> age       int              Mother's age in years
#> lwt       int              Mother's weight at last period, pounds
#> smoke     int              Mother smoked during pregnancy
#> bwt       int              Birth weight in grams
#> --------------------------------------------------------------------------------
```

## Value labels

As in Stata, value labels take two steps: define a set, then attach it
to one or more variables:

``` r

smoking <- label_define(`Non-smoker` = 0, Smoker = 1)
births <- label_values(births, smoke, labels = smoking)
```

From then on, mStats commands show the labels:

``` r

tab(births, smoke)
#> -----------------------------------
#>      smoke | Freq.  Percent    Cum.
#> -----------------------------------
#> Non-smoker |   115    60.85   60.85
#>     Smoker |    74    39.15  100.00
#> -----------------------------------
#>      Total |   189   100.00        
#> -----------------------------------
ttest(births, bwt, by = smoke)
#> --------------------------------------------------------------------
#>   Variable | Obs      Mean  Std. err.  Std. dev.   [95% CI         ]
#> --------------------------------------------------------------------
#> Non-smoker | 115  3055.696   70.18559   752.6566  2916.659  3194.733
#>     Smoker |  74  2771.919     76.681   659.6349  2619.094  2924.744
#>   Combined | 189  2944.587   53.04254   729.2143  2839.952  3049.222
#>       diff |                                      72.75612  494.7973
#> --------------------------------------------------------------------
#> H0: diff = 0
#> t = 2.6529   Degrees of freedom = 187
#> Pr(T < t) = 0.9957
#> Pr(|T| > |t|) = 0.0087
#> Pr(T > t) = 0.0043
```

`nolabel = TRUE` shows the codes instead:

``` r

tab(births, smoke, nolabel = TRUE)
#> ------------------------------
#> smoke | Freq.  Percent    Cum.
#> ------------------------------
#>     0 |   115    60.85   60.85
#>     1 |    74    39.15  100.00
#> ------------------------------
#> Total |   189   100.00        
#> ------------------------------
```

## Labels and other R packages

mStats stores labels the way haven does, so they survive
[`haven::write_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
and come back from
[`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html).
Most R functions ignore them, though. For plots and models outside
mStats, turn a labelled variable into a factor:

``` r

births |>
  mutate(smoke = haven::as_factor(smoke)) |>
  count(smoke)
#>   smoke   n
#> 1     0 115
#> 2     1  74
```

## How to read these results, and caveats

- **Labels are attributes, not data.** Many R functions drop them (for
  example
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) keeps
  them, but some reshaping and joins may not). Check with
  [`describe()`](https://myominnoo.github.io/mStats/reference/describe.md)
  after a long pipeline.
- **A label changes the display, not the value.** `smoke` is still 0 and
  1 underneath; use `nolabel = TRUE` to see the codes.
- **Read the t-test with care.** The comparison of birth weight in
  smokers and non-smokers is crude: smoking is related to age, weight
  and race here, so the difference is not adjusted. Use the adjusted
  comparisons vignette for that.
- **Fix:** keep a short data dictionary (a script that sets all labels)
  so labels can be rebuilt after any step that loses them.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata                            | mStats                                   |
|----------------------------------|------------------------------------------|
| `label data "text"`              | `label_data(data, "text")`               |
| `label variable bwt "text"`      | `label_variable(data, bwt = "text")`     |
| `label define yn 0 "no" 1 "yes"` | `yn <- label_define(no = 0, yes = 1)`    |
| `label values smoke yn`          | `label_values(data, smoke, labels = yn)` |
| `tabulate smoke, nolabel`        | `tab(data, smoke, nolabel = TRUE)`       |

------------------------------------------------------------------------

Next: [Creating and recoding
variables](https://myominnoo.github.io/mStats/articles/creating-variables.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
