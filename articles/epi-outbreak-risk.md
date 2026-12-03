# Outbreak investigation: comparing risk

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Once an outbreak is described, the next question is which exposure is
responsible. This lesson compares the risk of illness between people who
did and did not eat each food, then checks whether risk climbs with the
amount eaten. It continues [the previous
lesson](https://myominnoo.github.io/mStats/articles/epi-outbreak-time-person.md)
and follows chapter 8 of Chongsuvivatwong’s [*Analysis of
Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

The same sports-day food-poisoning data (`Outbreak` in epiDisplay; 1094
people). The exposures are four items eaten at the meal: beef curry,
salted egg, eclairs (a count, from none to many) and water. The outcome
is illness under the case definition from the previous lesson. Load the
data with `data(..., package = )` and not
[`library(epiDisplay)`](https://rdrr.io/r/base/library.html), which
would hide mStats commands.

``` r

library(mStats)
library(dplyr)
library(ggplot2)

data(Outbreak, package = "epiDisplay")

outbreak <- Outbreak |>
  as_tibble() |>
  mutate(
    sex = factor(sex, levels = 0:1, labels = c("Female", "Male")),
    across(c(beefcurry, saltegg, water), \(x) na_if(x, 9)),
    eclair = na_if(eclair, 90),
    ate_eclair = as.integer(eclair > 0),
    case = as.integer(nausea + vomiting + abdpain + diarrhea > 0)
  )
```

Unknown food codes (9, and 90 for eclairs) become `NA` first. R would
otherwise count them as amounts eaten.

## Method: risk ratio and attributable fraction

[`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md) is
mStats’s version of Stata’s `cs`, for a cohort or cross-sectional
survey. It gives the **risk ratio** (risk in the exposed divided by risk
in the unexposed), the **risk difference**, and two attributable
fractions: the share of cases among the exposed, and in the whole group,
that the exposure explains if the link is causal.

``` r

cs(outbreak, case, ate_eclair)
#> -------------------------------------------
#>          |   Exposed   Unexposed      Total
#> -------------------------------------------
#>    Cases |       383          15        398
#> Noncases |       300         279        579
#>    Total |       683         294        977
#>     Risk | 0.5607613  0.05102041  0.4073695
#> -------------------------------------------
#> ---------------------------------------------------------
#>         Measure |  Estimate    [95% CI          ]  Method
#> ---------------------------------------------------------
#> Risk difference | 0.5097409  0.4648192  0.5546627        
#>      Risk ratio |  10.99092   6.683486   18.07446        
#> Attr. frac. ex. | 0.9090158  0.8503775  0.9446733        
#> Attr. frac. pop | 0.8747564                              
#> ---------------------------------------------------------
#> chi2(1) = 221.21  Pr>chi2 = 0.0000
```

**How to read this.** The box at the top is the two-by-two table with
each group’s risk. The risk ratio is 11 (95% CI 6.7 to 18.1): people who
ate an eclair were about 11 times as likely to fall ill as those who did
not. The attributable fraction among the exposed is 91%, so 91% of
illness in eclair eaters would be avoided without the exposure, if the
link is causal. The chi-squared test at the bottom asks whether the two
risks could be equal; here the evidence against is strong.

## One exposure at a time

Eclairs are not the only food. Applying the same command to each food
shows how they compare. A short function gathers the risk ratio and its
interval into one table:

``` r

risk_ratio <- function(food) {
  x <- cs(outbreak, case, all_of(food))
  t <- x$table[x$table$measure == "Risk ratio", ]
  data.frame(food = food, risk_ratio = t$estimate, lower = t$lower,
             upper = t$upper, p = x$stats$p)
}

bind_rows(lapply(c("ate_eclair", "beefcurry", "saltegg", "water"), risk_ratio))
#>         food risk_ratio     lower     upper            p
#> 1 ate_eclair  10.990922 6.6834860 18.074456 4.931560e-50
#> 2  beefcurry   1.852660 1.2792764  2.683039 1.437224e-04
#> 3    saltegg   1.852295 1.2681952  2.705418 2.014469e-04
#> 4      water   1.077140 0.6631674  1.749529 7.580704e-01
```

**Reading the table.** Eclairs stand far apart, with a risk ratio near
11. Beef curry and salted egg also have ratios above 1 (about 1.9), with
intervals that exclude 1. But almost everyone ate them (over 95%), so
the unexposed group is tiny and the two foods may simply travel with
eclairs. Water has a ratio near 1 with a wide interval, so there is no
sign of a link. A ratio of 1 means no difference in risk; an interval
that includes 1 means the data are compatible with no difference.

## Dose-response

If a food causes illness, more of it should usually mean more risk.
Group the number of eclairs, then look at the risk in each group:

``` r

dose <- outbreak |>
  filter(!is.na(eclair)) |>
  mutate(eclairs = cut(eclair, c(-1, 0, 0.5, 1, 2, Inf),
                       labels = c("none", "half", "1", "2", "3 or more")))

dose |>
  group_by(eclairs) |>
  summarise(people = n(), cases = sum(case), risk = mean(case))
#> # A tibble: 5 × 4
#>   eclairs   people cases   risk
#>   <fct>      <int> <int>  <dbl>
#> 1 none         294    15 0.0510
#> 2 half          15    10 0.667 
#> 3 1             90    41 0.456 
#> 4 2            446   243 0.545 
#> 5 3 or more    132    89 0.674
```

``` r

dose |>
  group_by(eclairs) |>
  summarise(risk = mean(case)) |>
  ggplot(aes(eclairs, risk)) +
  geom_col() +
  labs(x = "Eclairs eaten", y = "Attack rate")
```

![](epi-outbreak-risk_files/figure-html/dose-plot-1.png)

[`nptrend()`](https://myominnoo.github.io/mStats/reference/ranksum.md)
tests for a trend across the ordered groups:

``` r

dose |>
  mutate(group = as.integer(eclairs)) |>
  nptrend(case, by = group)
#> -----------------------------
#> Group | Obs  Rank sum   Score
#> -----------------------------
#>     1 | 294   92587.5  147.50
#>     2 |  15      9235  302.00
#>     3 |  90   46128.5  354.50
#>     4 | 446  248045.5  622.50
#>     5 | 132   81756.5  911.50
#> -----------------------------
#> z = 14.205
#> Prob > z = 0.0000
```

**Reading the trend.** Risk is lowest in people who ate none (about 5%)
and rises with amount from one eclair upwards: about 46% for one, 55%
for two and 67% for three or more. The “half” group has only 15 people,
so its high risk is not reliable. The trend test (`Prob > z` near 0) is
a test for a monotone pattern, so it says that risk tends to rise with
amount. It does not say that every step is higher. The step from none to
some is by far the largest.

## Caveats and what to do

- **Many exposures were tested.** Looking at four foods makes a chance
  finding likelier. Name the foods you looked at in advance, or adjust
  the threshold (for example, divide 0.05 by the number tested).
- **Foods are eaten together.** An association for one food can reflect
  another eaten alongside it. Compare risk within each level of a second
  food, as the next lesson does with stratified tables.
- **Missing amounts cost data.** Over a hundred people have an unknown
  eclair count and drop from the dose-response tables. Check that their
  attack rate is similar to the rest; if it is not, the results could be
  biased.
- **Recall.** Who remembers eating what is imperfect, and people who
  feel ill may remember differently from those who do not. Where records
  exist, such as a menu list, prefer them.
- **Risk ratios need a defined population.** Here everyone at the event
  was surveyed, so risks are attack rates. In a sample of an unknown
  population the same numbers would not be risks, and odds ratios would
  be the safer choice.

## Quick reference

| Task | mStats |
|----|----|
| Risk ratio, risk difference, attributable fractions | `cs(data, outcome, exposure)` |
| Same, for several exposures | a short function over [`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md) |
| Risk by exposure level | `group_by(level) \|> summarise(risk = mean(case))` |
| Trend across ordered groups | `nptrend(data, outcome, by = group)` |

Next: [Odds ratios, confounding and effect
modification](https://myominnoo.github.io/mStats/articles/epi-confounding.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
