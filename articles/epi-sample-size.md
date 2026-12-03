# Sample size and power

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

How many people does a study need? Too few and a real effect is missed;
too many waste time and expose people to the study needlessly. This
lesson plans three studies: comparing two means, comparing two
proportions and comparing survival. The planning figures (a standard
deviation of blood pressure, the proportion who die and a hazard ratio)
are taken from results in the earlier lessons, which is how planning
usually works: borrow numbers from earlier studies. It follows chapter
24 of Chongsuvivatwong’s [*Analysis of Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## Method: what power means

**Power** is the probability that a study detects an effect of a given
size if it really exists. Planning fixes the significance level
(`alpha`, usually 0.05) and the target power (often 0.8 or 0.9), and
then finds the sample size, or fixes the sample size and finds the
power. The effect to detect should be the smallest difference that would
matter in practice, not the largest one hoped for.

All three commands take either the total sample size `n` or the target
`power`, and return the other. `ratio` is the size of group 2 relative
to group 1.

``` r

library(mStats)
```

## Comparing two means

Suppose a trial compares systolic blood pressure between two groups, and
a difference of 10 mmHg is the smallest that matters. The
[linear-regression
lesson](https://myominnoo.github.io/mStats/articles/epi-linear-regression.md)
found a standard deviation of about 39 mmHg. How many people are needed
for 80% power?

``` r

power_twomeans(0, 10, sd = 39.3, power = 0.8)
#> Estimated sample sizes and power for a two-sample means test
#> t test assuming sd1 = sd2 = sd
#> Ho: m2 = m1  versus  Ha: m2 != m1
#> 
#> alpha = 0.0500
#> power = 0.8009
#>     N = 488
#>    N1 = 244
#>    N2 = 244
#> N2/N1 = 1.0000
#> delta = 10.0000
#>    m1 = 0.0000
#>    m2 = 10.0000
#>    sd = 39.3000
```

**How to read this.** `N1` and `N2` are the group sizes (244 each) and
`N` the total (488). The two means are set at 0 and 10 only because the
difference is what matters. A higher target power costs more people:

``` r

power_twomeans(0, 10, sd = 39.3, power = 0.9)
#> Estimated sample sizes and power for a two-sample means test
#> t test assuming sd1 = sd2 = sd
#> Ho: m2 = m1  versus  Ha: m2 != m1
#> 
#> alpha = 0.0500
#> power = 0.9004
#>     N = 652
#>    N1 = 326
#>    N2 = 326
#> N2/N1 = 1.0000
#> delta = 10.0000
#>    m1 = 0.0000
#>    m2 = 10.0000
#>    sd = 39.3000
```

For 90% power, 326 per group are needed. Conversely, with a fixed budget
of 200 people in total, `power_twomeans(0, 10, sd = 39.3, n = 200)`
gives the power achieved. Halving the difference to detect (5 mmHg)
roughly quadruples the sample size, because the required size depends on
the square of the difference.

## Comparing two proportions

In the [survival lesson’s
data](https://myominnoo.github.io/mStats/articles/epi-manuscript-tables.md),
41% of public-hospital patients and 24% of private-hospital patients
died. To plan a study of a new intervention expected to cut death from
41% to 24%:

``` r

power_twoproportions(0.41, 0.24, power = 0.8)
#> Estimated sample sizes and power for a two-sample proportions test
#> Pearson's chi-squared test
#> Ho: p2 = p1  versus  Ha: p2 != p1
#> 
#> alpha = 0.0500
#> power = 0.8001
#>     N = 236
#>    N1 = 118
#>    N2 = 118
#> N2/N1 = 1.0000
#> delta = 0.1700
#>    p1 = 0.4100
#>    p2 = 0.2400
```

About 118 people per group. If the new treatment were harder to deliver,
so that you can only enrol half as many treated as untreated, set
`ratio` to give the second group:

``` r

power_twoproportions(0.41, 0.24, power = 0.8, ratio = 2)
#> Estimated sample sizes and power for a two-sample proportions test
#> Pearson's chi-squared test
#> Ho: p2 = p1  versus  Ha: p2 != p1
#> 
#> alpha = 0.0500
#> power = 0.8017
#>     N = 261
#>    N1 = 87
#>    N2 = 174
#> N2/N1 = 2.0000
#> delta = 0.1700
#>    p1 = 0.4100
#>    p2 = 0.2400
```

Unequal groups cost more in total: 261 people against 236, because most
of the information comes from the smaller group. Checking a fixed
sample, 100 per group gives only 73% power:

``` r

power_twoproportions(0.41, 0.24, n = 200)
#> Estimated sample sizes and power for a two-sample proportions test
#> Pearson's chi-squared test
#> Ho: p2 = p1  versus  Ha: p2 != p1
#> 
#> alpha = 0.0500
#> power = 0.7313
#>     N = 200
#>    N1 = 100
#>    N2 = 100
#> N2/N1 = 1.0000
#> delta = 0.1700
#>    p1 = 0.4100
#>    p2 = 0.2400
```

## Comparing survival

For time-to-event outcomes the information comes from the number of
**events** (deaths), not from the number of people. Schoenfeld’s formula
gives the events needed to detect a hazard ratio. With a hazard ratio of
0.66, the value found for private against public hospitals in the
survival lesson, and equal group sizes:

``` r

power_cox(0.66, power = 0.8, prob_event = 0.37)
#> Estimated power and events for a Cox proportional hazards model
#> Schoenfeld's log-rank approximation
#> Ho: HR = 1  versus  Ha: HR != 1
#> 
#>         alpha = 0.0500
#>         power = 0.8003
#>        Events = 182
#>             N = 492
#>  Hazard ratio = 0.6600
#> Share exposed = 0.5000
```

About 182 deaths are needed. If a third of patients die during follow-up
(the 37% observed), that means enrolling 492 people. The sample size
depends on how long follow-up lasts, since a longer study sees more
events in the same people.

## Caveats and what to do

- **The inputs are guesses.** The standard deviation, the baseline
  proportion and the hazard ratio come from earlier studies that have
  their own error. Try a range of values (a table of sample sizes for
  several standard deviations is easy to build with
  [`lapply()`](https://rdrr.io/r/base/lapply.html) or
  [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html)), and
  plan for the pessimistic end.
- **Choose a meaningful effect, not a convenient one.** A study sized to
  detect a huge effect will miss a moderate one. Base the effect on
  clinical or public-health importance.
- **Allow for losses.** These commands give the number who complete the
  study. Inflate it for dropout: for 15% attrition, divide by 0.85.
- **Complex designs need more.** The formulas assume simple random
  samples and independent people. Cluster designs (schools, villages),
  matched designs and adjusted analyses need larger samples. Multiply by
  a design effect for clusters or ask a statistician.
- **Power is planned before the study, not computed after it.**
  “Post-hoc power” from an observed result adds nothing beyond the
  confidence interval.
- **Several outcomes or comparisons.** Testing many outcomes raises the
  chance of a false finding; plan for the main one and lower alpha if
  others are formal tests.

## Quick reference

| Task                      | mStats                                         |
|---------------------------|------------------------------------------------|
| Sample size, two means    | `power_twomeans(m1, m2, sd = s, power = 0.8)`  |
| Power for a fixed sample  | `power_twomeans(m1, m2, sd = s, n = 200)`      |
| Two proportions           | `power_twoproportions(p1, p2, power = 0.8)`    |
| Unequal groups            | add `ratio = 2`                                |
| Events for a hazard ratio | `power_cox(hr, power = 0.8, prob_event = 0.4)` |
| One-sided test            | add `sided = 1`                                |

[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
