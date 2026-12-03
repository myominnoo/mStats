# Outbreak investigation: describing time and person

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

The first job in an outbreak is to describe it: who fell ill, and when.
This lesson follows the ordering of chapters 7 and 8 of
Chongsuvivatwong’s [*Analysis of Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf) and
rebuilds the analysis with mStats and tidyverse code. The next lesson
compares risks.

## The data

`Outbreak` comes from the epiDisplay package: a food-poisoning outbreak
after a school sports day in Thailand in 1990, with one row for each of
1094 people. It records sex, age, the time the person ate and, for those
who fell ill, the time symptoms began, plus four symptoms and the foods
eaten (beef curry, salted egg, eclairs and water). This is a
cross-sectional survey of everyone present, so it can give attack rates
but not a sample of the wider population.

Load it with `data(..., package = )` rather than
[`library(epiDisplay)`](https://rdrr.io/r/base/library.html): attaching
epiDisplay would hide mStats commands such as
[`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md),
[`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md) and
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md).

``` r

library(mStats)
library(dplyr)
library(ggplot2)

data(Outbreak, package = "epiDisplay")
```

## Cleaning the codes

The data use codes that R would otherwise treat as real values: 9 and 99
mean “unknown” for the foods and for age, and 90 means unknown for the
number of eclairs. Times are stored as text like `25330825180000`. The
year is in the Buddhist calendar, which is 543 years ahead of the
Gregorian one, so 2533 is 1990. Turn each of these into a proper R value
once, at the start:

``` r

stamp <- function(x) {
  x <- as.character(x)
  year <- as.integer(substr(x, 1, 4)) - 543
  as.POSIXct(paste0(year, substr(x, 5, 14)), format = "%Y%m%d%H%M%S", tz = "UTC")
}

outbreak <- Outbreak |>
  as_tibble() |>
  mutate(
    sex = factor(sex, levels = 0:1, labels = c("Female", "Male")),
    age = na_if(age, 99),
    across(c(beefcurry, saltegg, water), \(x) na_if(x, 9)),
    eclair = na_if(eclair, 90),
    ate = stamp(exptime),
    onset = stamp(onset)
  )
```

## Case definition

An outbreak case needs a definition that can be applied the same way to
everyone. Here, a case is anyone with at least one of nausea, vomiting,
abdominal pain or diarrhoea:

``` r

outbreak <- outbreak |>
  mutate(case = as.integer(nausea + vomiting + abdpain + diarrhea > 0))

tab(outbreak, case)
#> ------------------------------
#>  case | Freq.  Percent    Cum.
#> ------------------------------
#>     0 |   625    57.13   57.13
#>     1 |   469    42.87  100.00
#> ------------------------------
#> Total |  1094   100.00        
#> ------------------------------
```

**How to read this.** `Freq.` is the number of people, and `Percent` the
share of everyone surveyed. The second row is the **attack rate**: cases
divided by people at risk.

By this definition 469 of 1094 people were ill, an attack rate of 42.9%.
The definition and the onset time do not agree perfectly: 7 cases have
no recorded onset, and 3 people with no symptom have one. Both are
small, and a sensible rule is to state the definition and report the
counts under each version.

## Person: sex and age

Attack rates by group show who was affected.
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
makes [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md)
give a two-way table, with column percentages:

``` r

outbreak |>
  group_by(sex) |>
  tab(case, col = TRUE)
#> Key: frequency, column percentage
#> Columns: sex
#> ------------------------------
#>  case | Female    Male   Total
#> ------------------------------
#>     0 |    236     389     625
#>       |  63.27   53.95   57.13
#> ------------------------------
#>     1 |    137     332     469
#>       |  36.73   46.05   42.87
#> ------------------------------
#> Total |    373     721    1094
#>       | 100.00  100.00  100.00
#> ------------------------------
```

``` r

outbreak |>
  filter(!is.na(age)) |>
  mutate(age_group = cut(age, c(0, 14, 19, Inf),
                         labels = c("under 15", "15 to 19", "20 and over"))) |>
  group_by(age_group) |>
  summarise(people = n(), cases = sum(case), attack_rate = mean(case))
#> # A tibble: 3 × 4
#>   age_group   people cases attack_rate
#>   <fct>        <int> <int>       <dbl>
#> 1 under 15       298   131       0.440
#> 2 15 to 19       353   165       0.467
#> 3 20 and over    383   161       0.420
```

**Reading the tables.** Males had a higher attack rate (46%) than
females (37%). Attack rates by age group are close, so age alone does
not explain who became ill. Whether the sex difference is real or due to
what each sex ate is a question for the next lesson.

## Time: the epidemic curve

[`epi_curve()`](https://myominnoo.github.io/mStats/reference/epi_curve.md)
counts onsets by interval and fills the empty ones, so the table plots
directly:

``` r

curve <- outbreak |>
  filter(!is.na(onset)) |>
  epi_curve(onset, "hour")

ggplot(curve$table, aes(period, cases)) +
  geom_col(width = 3000) +
  labs(x = "Hour of onset", y = "Cases",
       title = "Onsets of illness after the sports-day meal")
```

![](epi-outbreak-time-person_files/figure-html/curve-1.png)

**Reading the curve.** Onsets rise sharply and fall again within a few
hours, peaking at 21:00 with 248 cases. A single sharp peak followed by
a short tail points to one meal, a single point source. The incubation
period is the time from eating to onset:

``` r

outbreak |>
  mutate(hours = as.numeric(difftime(onset, ate, units = "hours"))) |>
  summ(hours, detail = TRUE)
#> 
#> hours
#> ---------------------------------------------------
#>      Percentiles  Smallest
#>  1%          1.5         1
#>  5%            2         1
#> 10%          2.5  1.333333      Obs             465
#> 25%            3  1.333333      Sum        1698.483
#> 50%          3.5                Mean       3.652652
#>                    Largest      Std. dev.  1.343296
#> 75%            4        11
#> 90%            5        13      Variance   1.804445
#> 95%          5.5        14      Skewness   3.403829
#> 99%            7      14.5      Kurtosis   24.89359
#> ---------------------------------------------------
```

The median incubation is the 50% point in the output. A short and tight
incubation period suggests a preformed toxin or a similar fast-acting
agent, rather than an infection that must multiply in the body. The data
cannot say which agent; that needs laboratory results.

## Caveats and what to do

- **The case definition shapes every count.** A looser definition adds
  mild or unrelated illness; a stricter one misses real cases. Report
  counts under the main definition and one alternative, here symptoms
  against recorded onset.
- **Unknown codes can masquerade as data.** A 99 for age or a 9 for a
  food would be averaged or counted if left in. Recode unknowns to `NA`
  first and count them
  ([`count_obs()`](https://myominnoo.github.io/mStats/reference/count_obs.md)
  or `tab(..., missing = TRUE)`).
- **Onset times are recalled, not measured.** Rounding to the hour or
  half hour makes the curve look steadier than events were. Use wide
  intervals (hours here) rather than minutes.
- **An attack rate is not the whole story.** Rates by sex or age
  describe who was ill, not why. Comparing the risk by food is the next
  lesson, and it needs care about foods eaten together.

## Quick reference

| Task | mStats and tidyverse |
|----|----|
| Recode an unknown code | `mutate(x = na_if(x, 9))` |
| Define a case | `mutate(case = as.integer(a + b + c > 0))` |
| Attack rate by group | `group_by(g) \|> tab(case, col = TRUE)` |
| Epidemic curve data | `epi_curve(data, onset, "hour")` |
| Incubation period | `summ(hours, detail = TRUE)` after [`difftime()`](https://rdrr.io/r/base/difftime.html) |

Next: [Outbreak investigation: comparing
risk](https://myominnoo.github.io/mStats/articles/epi-outbreak-risk.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
