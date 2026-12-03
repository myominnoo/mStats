# Odds ratios, confounding and effect modification

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

When people are interviewed after they fall ill, the odds ratio is the
natural measure of association, and a second exposure can distort it.
This lesson uses a small food-poisoning outbreak to show the odds ratio,
how an apparent effect disappears when you look within levels of another
exposure (confounding), and what to do when strata are too thin to
judge. It follows chapter 9 of Chongsuvivatwong’s [*Analysis of
Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

`Oswego` (epiDisplay) describes 75 people who ate at a shared supper in
the United States. Each has an age, sex, whether they became ill and
whether they ate each of 14 foods. Illness is the outcome; every food is
a possible exposure. With only 75 people, many tables have small cells,
which matters below. Load it with `data(..., package = )`, not
[`library(epiDisplay)`](https://rdrr.io/r/base/library.html), which
would hide mStats commands.

``` r

library(mStats)
library(dplyr)

data(Oswego, package = "epiDisplay")
oswego <- Oswego |>
  as_tibble() |>
  mutate(sex = as.character(sex), across(where(is.logical), as.integer))
```

The foods are stored as `TRUE`/`FALSE`; converting them to 1 and 0 makes
tables read as “exposed” and “unexposed”.

## Method: the odds ratio

The **odds** of illness are cases divided by non-cases. The **odds
ratio** compares the odds in the exposed with the odds in the unexposed.
It estimates the risk ratio when the illness is rare, but with a high
attack rate such as here it overstates it.
[`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) is
mStats’s version of Stata’s `cc`.

``` r

cc(oswego, ill, vanilla)
#> ---------------------------------------------------
#>          | Exposed  Unexposed  Total  Prop. exposed
#> ---------------------------------------------------
#>    Cases |      43          3     46         0.9348
#> Controls |      11         18     29         0.3793
#>    Total |      54         21     75         0.7200
#> ---------------------------------------------------
#> ---------------------------------------------------------
#>         Measure |  Estimate    [95% CI          ]  Method
#> ---------------------------------------------------------
#>      Odds ratio |  23.45455   5.215283   138.3935   exact
#> Attr. frac. ex. | 0.9573643  0.8082559  0.9927742   exact
#> Attr. frac. pop | 0.8949275                              
#> ---------------------------------------------------------
#> chi2(1) = 27.22  Pr>chi2 = 0.0000
```

**How to read this.** The upper block is the two-by-two table. About 93%
of cases ate vanilla ice cream, against 38% of non-cases. The odds ratio
is 23.5 with an exact 95% interval from 5.2 to 138. The interval is wide
because the sample is small, but even its lower end is far above 1. The
attributable fractions say how much illness would be avoided if the
exposure were removed and the link is causal.

## Screening all the foods

The same command over every food shows which one stands out:

``` r

foods <- c("bakedham", "spinach", "mashedpota", "cabbagesal", "jello", "rolls",
           "brownbread", "milk", "coffee", "water", "cakes", "vanilla",
           "chocolate", "fruitsalad")

odds_ratio <- function(food) {
  x <- cc(oswego, ill, all_of(food))
  t <- x$table[x$table$measure == "Odds ratio", ]
  data.frame(food = food, odds_ratio = t$estimate, lower = t$lower,
             upper = t$upper, p = x$stats$p)
}

bind_rows(lapply(foods, odds_ratio))
#>          food odds_ratio      lower      upper            p
#> 1    bakedham  1.2041522 0.41525843   3.445657 7.017014e-01
#> 2     spinach  0.9176471 0.32028954   2.594212 8.579544e-01
#> 3  mashedpota  1.0000000 0.35222861   2.839065 1.000000e+00
#> 4  cabbagesal  1.2214286 0.42057545   3.646098 6.852983e-01
#> 5       jello  1.6761905 0.53347687   5.644679 3.302609e-01
#> 6       rolls  0.6825000 0.24136947   1.918148 4.219232e-01
#> 7  brownbread  1.4285714 0.48390064   4.379074 4.768769e-01
#> 8        milk  0.6136364 0.04246565   8.984973 6.323802e-01
#> 9      coffee  0.9969136 0.35159407   2.865124 9.948775e-01
#> 10      water  0.6446281 0.21547652   1.956731 3.819645e-01
#> 11      cakes  1.7489879 0.61901795   4.967442 2.410532e-01
#> 12    vanilla 23.4545455 5.21528333 138.393479 1.813314e-07
#> 13  chocolate  0.3977273 0.11987041   1.231892 7.648809e-02
#> 14 fruitsalad  1.2857143 0.16998995  15.086221 7.797218e-01
```

**Reading the table.** Vanilla ice cream has an odds ratio over 20; all
the other foods have intervals that include 1. Chocolate ice cream has
an odds ratio of about 0.4, which looks protective, though its interval
includes 1. Screening 14 foods means about one in 20 would show a
“significant” result by chance, so look for a large, consistent effect
rather than one small p-value.

## Confounding

Is chocolate really protective? A confounder is linked to both the
exposure and the outcome. People who ate chocolate ice cream may have
been less likely to eat vanilla, and vanilla made people ill:

``` r

oswego |>
  group_by(vanilla) |>
  tab(chocolate, col = TRUE)
#> Key: frequency, column percentage
#> Columns: vanilla
#> ----------------------------------
#> chocolate |      0       1   Total
#> ----------------------------------
#>         0 |      2      25      27
#>           |   9.52   47.17   36.49
#> ----------------------------------
#>         1 |     19      28      47
#>           |  90.48   52.83   63.51
#> ----------------------------------
#>     Total |     21      53      74
#>           | 100.00  100.00  100.00
#> ----------------------------------
```

Stratified analysis compares chocolate with illness inside each level of
vanilla and combines the strata with the Mantel-Haenszel method:

``` r

mhodds(oswego, ill, chocolate, by = vanilla)
#> ---------------------------------------------------------
#> chocolate | Odds ratio  chi2  P>chi2    [95% CI         ]
#> ---------------------------------------------------------
#>         0 |        Inf  0.35  0.5536          .         .
#>         1 |  0.9166667  0.02  0.8991  0.2387488  3.519506
#>  Combined |   1.042857  0.00  0.9505  0.2769375  3.927063
#> ---------------------------------------------------------
#> Approximate test of homogeneity of odds ratios: chi2(0) = 0.00  Pr>chi2 = 0.0000
```

**Reading the result.** The crude odds ratio for chocolate is 0.4. After
controlling for vanilla, the combined Mantel-Haenszel odds ratio is
close to 1. The apparent protection came from the fact that chocolate
eaters tended to avoid vanilla. This is **confounding**: the crude and
adjusted ratios differ, and the adjusted one is the better estimate of
the chocolate effect if vanilla is the only confounder.

For vanilla itself, the adjusted ratio stays high whatever the second
dessert (see `mhodds(oswego, ill, vanilla, by = chocolate)`), so vanilla
is not explained away.

## Effect modification

A different situation is **effect modification** (interaction): the odds
ratio genuinely differs between strata, for example between men and
women. The stratified output ends with a homogeneity test for that.

``` r

mhodds(oswego, ill, vanilla, by = sex)
#> --------------------------------------------------------
#>  vanilla | Odds ratio   chi2  P>chi2   [95% CI         ]
#> --------------------------------------------------------
#>        F |       22.5  16.91  0.0000  2.593979  195.1635
#>        M |        Inf  11.13  0.0008         .         .
#> Combined |   37.63978  28.01  0.0000  4.122183  343.6901
#> --------------------------------------------------------
#> Approximate test of homogeneity of odds ratios: chi2(0) = 0.00  Pr>chi2 = 1.0000
```

**Reading this.** The ratio for women is about 22. For men it is
infinite because no man who avoided vanilla was ill. The homogeneity
test has no degrees of freedom (`chi2(0)`) and cannot be read, because
only one stratum has a finite estimate. With 75 people the data are too
thin to say whether the effect differs by sex.

## Caveats and what to do

- **Sparse cells.** Zero cells give infinite odds ratios and degenerate
  tests. Use exact intervals, as
  [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) does
  for small tables; combine or coarsen strata (for example, age bands
  rather than single years); and avoid stratifying on more than one or
  two variables in a sample this small.
- **Mantel-Haenszel assumes one common odds ratio.** If strata differ, a
  single combined ratio hides that. Check the homogeneity test where it
  can be computed, and report the stratum-specific ratios when they
  differ.
- **Stratifying controls only what you stratify on.** Adjusting for
  vanilla does not remove confounding by something unmeasured. For
  several confounders at once, use logistic regression (see the
  [case-control
  lesson](https://myominnoo.github.io/mStats/articles/epi-case-control-logistic.md)).
- **Screening many foods.** With 14 foods, one or two apparent links are
  expected by chance. State which exposures you looked at.
- **Odds ratios exaggerate risk ratios when illness is common.** About
  60% of people here were ill, so read the ratio as an odds ratio, not
  as “times as likely”.

## Quick reference

| Task | mStats |
|----|----|
| Odds ratio, exact interval | `cc(data, outcome, exposure)` |
| Stratified (Mantel-Haenszel) odds ratio | `mhodds(data, outcome, exposure, by = z)` |
| Odds across exposure levels, trend | `tabodds(data, outcome, exposure)` |
| Compare crude and adjusted | [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) and [`mhodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md) on the same pair |

Next: [Matched case-control
studies](https://myominnoo.github.io/mStats/articles/epi-matched-case-control.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
