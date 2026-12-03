# From questionnaire to analysis-ready data

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Questionnaire data need a documented coding plan before modelling
starts. This R-first workflow is inspired by the data-preparation and
scale chapters of Alan C. Acock’s *A Gentle Introduction to Stata* (4th
ed.). The examples and wording here are original; they use a small
simulated questionnaire rather than the book’s data.

``` r

library(mStats)
library(dplyr)
```

## About the data and the methods

> **Data.** A small simulated questionnaire of eight participants: two
> programmes (standard, enhanced), three support items on a one-to-five
> scale, the third worded in the opposite direction. One answer is
> missing. No real data are used.
>
> **Methods.** Reverse-code the negatively worded item (6 minus the
> response), check each item, estimate internal consistency with
> Cronbach’s alpha, then build a scale score. The workflow is the point;
> eight people are too few for a real scale.

## Start with a coding plan

Each row is a participant. The three items use a one-to-five response
scale; the third is worded in the opposite direction. Missing is
recorded as `NA`, not as a sixth response category.

``` r

survey <- data.frame(
  id = 1:8,
  programme = c("standard", "standard", "standard", "standard",
                "enhanced", "enhanced", "enhanced", "enhanced"),
  support_1 = c(4, 3, 5, 2, 4, 5, 3, 4),
  support_2 = c(4, 2, 5, 2, 5, 4, NA, 4),
  support_3_negative = c(2, 3, 1, 4, 1, 2, 3, 2)
)
```

[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) makes
both the reverse-scoring rule and the intended analysis variable
visible. The original response is retained: this makes later checking
possible and avoids overwriting raw data.

``` r

analysis_data <- survey |>
  mutate(
    programme = factor(programme),
    support_3 = 6 - support_3_negative
  )

analysis_data |>
  select(id, programme, support_1, support_2, support_3)
#>   id programme support_1 support_2 support_3
#> 1  1  standard         4         4         4
#> 2  2  standard         3         2         3
#> 3  3  standard         5         5         5
#> 4  4  standard         2         2         2
#> 5  5  enhanced         4         5         5
#> 6  6  enhanced         5         4         4
#> 7  7  enhanced         3        NA         3
#> 8  8  enhanced         4         4         4
```

For a different response range, write the rule from its endpoints: a
one-to- seven item is reversed with `8 - item`, not with a copied
one-to-five rule.

## Check the items before combining them

Look at every item, including the missing count, before calculating a
scale. [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) is
useful for discrete responses;
[`summ()`](https://myominnoo.github.io/mStats/reference/summ.md) gives a
compact numerical check.

``` r

analysis_data |>
  tab(support_1, support_2, support_3, missing = TRUE)
#> ----------------------------------
#> support_1 | Freq.  Percent    Cum.
#> ----------------------------------
#>         2 |     1    12.50   12.50
#>         3 |     2    25.00   37.50
#>         4 |     3    37.50   75.00
#>         5 |     2    25.00  100.00
#> ----------------------------------
#>     Total |     8   100.00        
#> ----------------------------------
#> ----------------------------------
#> support_2 | Freq.  Percent    Cum.
#> ----------------------------------
#>         2 |     2    25.00   25.00
#>         4 |     3    37.50   62.50
#>         5 |     2    25.00   87.50
#>         . |     1    12.50  100.00
#> ----------------------------------
#>     Total |     8   100.00        
#> ----------------------------------
#> ----------------------------------
#> support_3 | Freq.  Percent    Cum.
#> ----------------------------------
#>         2 |     1    12.50   12.50
#>         3 |     2    25.00   37.50
#>         4 |     3    37.50   75.00
#>         5 |     2    25.00  100.00
#> ----------------------------------
#>     Total |     8   100.00        
#> ----------------------------------

summ(analysis_data, support_1, support_2, support_3)
#> ----------------------------------------------
#>  Variable | Obs      Mean  Std. dev.  Min  Max
#> ----------------------------------------------
#> support_1 |   8      3.75   1.035098    2    5
#> support_2 |   7  3.714286   1.253566    2    5
#> support_3 |   8      3.75   1.035098    2    5
#> ----------------------------------------------
```

## Assess internal consistency

Cronbach’s alpha describes whether the items move together in this
sample. It does not establish that they measure the intended construct,
nor does a large value justify combining clearly different questions.
`item = TRUE` reports an item-rest correlation and the alpha that would
result if an item were removed.

``` r

mStats::alpha(analysis_data, support_1, support_2, support_3, item = TRUE)
#> Scale reliability coefficient: Cronbach's alpha
#> Number of items = 3   Number of observations = 7
#> Alpha = 0.9552   Average interitem correlation = 0.8829
#> 
#> ---------------------------------------
#> Item      | Item-rest  Alpha if dropped
#> ---------------------------------------
#> support_1 |    0.8525            0.9730
#> support_2 |    0.9318            0.9213
#> support_3 |    0.9508            0.9038
#> ---------------------------------------
```

[`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
uses complete records, so its observation count is a useful audit check.
Decide a missing-item policy before examining results. Here the scale
requires all three answers; another study might pre-specify a minimum
number of answered items and record that decision explicitly.

## Construct the analysis scale

`egen(rowmean())` calculates a row-wise mean while ignoring missing
items. Because this example requires complete scales, use
[`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html) to
make that policy explicit rather than silently averaging two answers.

``` r

analysis_data <- analysis_data |>
  mutate(
    answered = rowSums(!is.na(pick(support_1, support_2, support_3))),
    support_score = if_else(
      answered == 3,
      egen(data.frame(support_1, support_2, support_3),
           score = rowmean(support_1, support_2, support_3))$score,
      NA_real_
    )
  )
summ(analysis_data, support_score)
#> -------------------------------------------------
#>     Variable | Obs      Mean  Std. dev.  Min  Max
#> -------------------------------------------------
#> support_sc~e |   7  3.809524   1.086229    2    5
#> -------------------------------------------------
```

This keeps scale construction in the analysis script and leaves the
three source items available for inspection. It also makes the
missing-data rule reviewable when the analysis is repeated.

## How to read these results, and caveats

- **Keep the raw item.** The reversed item is stored under a new name so
  the original answer stays in the data.
- **Reverse with the right constant** (maximum plus minimum: 6 for a 1
  to 5 scale, 8 for 1 to 7).
- **Alpha from eight people is not trustworthy.** Use at least 50 to 100
  respondents before reporting an alpha, and report its confidence
  interval. A high alpha does not show the items measure one construct,
  and a low one can come from few items.
- **Missing items.** One person missed an item; the scale is built from
  available items, which assumes the missing item would have been
  answered like the rest. State your rule (for example at least two of
  three items) and count how many people it affects.
- **Ordinal data.** One-to-five responses are ordered categories, not
  measurements; check that a mean score is a sensible summary, or use an
  ordinal method.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata idea | R with mStats and dplyr |
|----|----|
| `replace reverse = 6 - negative_item` | `mutate(reverse = 6 - negative_item)` |
| `alpha item1 item2 item3, item` | `alpha(d, item1, item2, item3, item = TRUE)` |
| `egen score = rowmean(item1 item2 item3)` | `egen(d, score = rowmean(item1, item2, item3))` |
| keep raw and derived variables | make new columns with [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) |

------------------------------------------------------------------------

[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
