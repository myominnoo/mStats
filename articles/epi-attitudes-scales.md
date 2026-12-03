# Attitudes and scales for surveys

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Attitude surveys ask many questions that are meant to measure one
underlying idea. Before adding the answers into a score you should check
that they belong together. This lesson builds and checks a job-attitude
scale: it reverses negatively worded items, measures internal
consistency with Cronbach’s alpha, drops items that do not fit, and
compares the resulting score between groups. It follows chapter 23 of
Chongsuvivatwong’s [*Analysis of Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf); see
also [From questionnaire to analysis-ready
data](https://myominnoo.github.io/mStats/articles/questionnaire-to-analysis-ready-data.md)
for a longer treatment. The code and wording are original.

## The data

`Attitudes` (epiDisplay) has answers from 136 hospital staff to 18
statements about giving service to clients. Each answer is on a
five-point scale from 1 (strongly disagree) to 5 (strongly agree). It
also records sex and department. Statements such as “I have pride in my
job” (`qa1`) are positive; some, such as “I would change my job if I had
the chance” (`qa6`), are negative. A few answers are missing. The sample
is small and drawn from one hospital, so it describes those staff, not
hospital staff in general. Load the data with `data(..., package = )`
and do not attach epiDisplay, which would hide mStats commands.

``` r

library(mStats)
library(dplyr)

data(Attitudes, package = "epiDisplay")
attitudes <- as_tibble(Attitudes)
items <- paste0("qa", 1:18)

colSums(is.na(attitudes[items]))[colSums(is.na(attitudes[items])) > 0]
#>  qa6 qa12 qa15 qa16 qa17 
#>    1    1    1    2    1
```

Five items have one or two missing answers. They matter below, because
several commands drop any respondent with a gap.

## Reversing negative items

Cronbach’s alpha assumes that a higher answer always means more of the
same thing. If some statements are worded the other way, their scores
must be reversed first. On a 1 to 5 scale, the reversed score is 6 minus
the answer. Which items to reverse is a judgement about wording: here,
`qa3` (“I feel difficulty in giving service”), `qa6` (would change job)
and `qa16` (clients who expect smiles put pressure on us).

``` r

scored <- attitudes |>
  mutate(across(c(qa3, qa6, qa16), \(x) 6 - x))
```

## Method: Cronbach’s alpha and item diagnostics

Alpha summarises how strongly the items move together: near 0 means
unrelated, near 1 means highly consistent.
[`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
with `item = TRUE` also shows, for each item, its correlation with the
sum of the other items (**item-rest** correlation) and what alpha would
be if that item were dropped. First on the raw, unreversed answers:

``` r

alpha(attitudes, all_of(items))
#> Scale reliability coefficient: Cronbach's alpha
#> Number of items = 18   Number of observations = 130
#> Alpha = 0.4793   Average interitem correlation = 0.0719
```

Then with the three negative items reversed:

``` r

alpha(scored, all_of(items), item = TRUE)
#> Scale reliability coefficient: Cronbach's alpha
#> Number of items = 18   Number of observations = 130
#> Alpha = 0.6466   Average interitem correlation = 0.1262
#> 
#> ----------------------------------
#> Item | Item-rest  Alpha if dropped
#> ----------------------------------
#> qa1  |    0.4581            0.6155
#> qa2  |    0.5667            0.5985
#> qa3  |    0.2043            0.6417
#> qa4  |    0.4885            0.6155
#> qa5  |    0.3492            0.6242
#> qa6  |    0.2475            0.6340
#> qa7  |    0.4661            0.6108
#> qa8  |    0.4576            0.6064
#> qa9  |    0.4338            0.6201
#> qa10 |    0.2611            0.6318
#> qa11 |    0.1240            0.6524
#> qa12 |    0.0671            0.6577
#> qa13 |   -0.1540            0.6941
#> qa14 |    0.3239            0.6233
#> qa15 |    0.4003            0.6189
#> qa16 |    0.2356            0.6365
#> qa17 |    0.0137            0.6688
#> qa18 |    0.2269            0.6354
#> ----------------------------------
```

**How to read this.** Alpha is 0.48 before reversing and 0.65 after:
treating the negative items as negative improves consistency a lot. Look
at the item-rest column. Items 1, 2, 4, 7, 8 and 9 correlate 0.43 to
0.57 with the rest, so they measure the shared idea well. But `qa12`,
`qa13` and `qa17` correlate with the rest near zero (or, for `qa13`,
negatively): they ask about how to treat clients who break rules or are
self-centred, which may be a different idea from pride and satisfaction
in work. The “alpha if dropped” column agrees: dropping any of those
three raises alpha.

## Dropping weak items

Remove the three poorly fitting items and recompute:

``` r

keep <- paste0("qa", setdiff(1:18, c(12, 13, 17)))
alpha(scored, all_of(keep), item = TRUE)
#> Scale reliability coefficient: Cronbach's alpha
#> Number of items = 15   Number of observations = 132
#> Alpha = 0.7403   Average interitem correlation = 0.1940
#> 
#> ----------------------------------
#> Item | Item-rest  Alpha if dropped
#> ----------------------------------
#> qa1  |    0.4973            0.7167
#> qa2  |    0.6144            0.7026
#> qa3  |    0.2530            0.7428
#> qa4  |    0.5276            0.7164
#> qa5  |    0.3781            0.7249
#> qa6  |    0.3557            0.7274
#> qa7  |    0.5549            0.7090
#> qa8  |    0.5047            0.7099
#> qa9  |    0.4514            0.7218
#> qa10 |    0.2139            0.7381
#> qa11 |    0.0666            0.7625
#> qa14 |    0.2360            0.7373
#> qa15 |    0.4403            0.7195
#> qa16 |    0.2960            0.7368
#> qa18 |    0.2800            0.7325
#> ----------------------------------
```

Alpha rises to about 0.74. A value of 0.7 or more is often called
acceptable for a research scale, but that is a convention, not a law.
Note that `qa11` still has a low item-rest correlation (0.07); one could
drop it as well.

## Forming the score and comparing groups

Average the answers across the kept items for each person.
[`rowwise()`](https://dplyr.tidyverse.org/reference/rowwise.html)
computes one mean per row, and `na.rm = TRUE` lets people with one gap
keep a score from their remaining answers:

``` r

scored <- scored |>
  rowwise() |>
  mutate(score = mean(c_across(all_of(keep)), na.rm = TRUE)) |>
  ungroup()

summ(scored, score)
#> -----------------------------------------------------
#> Variable | Obs    Mean  Std. dev.       Min       Max
#> -----------------------------------------------------
#>    score | 136  4.0257     0.3797  2.733333  4.866667
#> -----------------------------------------------------
```

The average score is about 4.0 on the 1 to 5 scale: attitudes are
positive overall. Compare men and women, and the five departments:

``` r

ttest(scored, score, by = sex)
#> ----------------------------------------------------------------------
#> Variable | Obs      Mean   Std. err.  Std. dev.     [95% CI          ]
#> ----------------------------------------------------------------------
#>   female |  94  4.032523  0.04134438  0.4008486    3.950421   4.114625
#>     male |  42  4.010431  0.05115314  0.3315103    3.907125   4.113737
#> Combined | 136    4.0257  0.03255901     0.3797    3.961309   4.090092
#>     diff |                                       -0.1177591  0.1619431
#> ----------------------------------------------------------------------
#> H0: diff = 0
#> t = 0.3124   Degrees of freedom = 134
#> Pr(T < t) = 0.6224
#> Pr(|T| > |t|) = 0.7552
#> Pr(T > t) = 0.3776
oneway(scored, score, dep)
#> Analysis of variance
#> ----------------------------------------------------------
#>         Source |        SS   df         MS     F  Prob > F
#> ----------------------------------------------------------
#> Between groups | 0.6021175    4  0.1505294  1.05    0.3864
#>  Within groups |  18.86112  131   0.143978                
#>          Total |  19.46323  135  0.1441721                
#> ----------------------------------------------------------
#> Bartlett's equal-variances test: chi2(4) = 7.2976  Prob>chi2 = 0.121
```

**Reading the tests.** The mean score differs by only about 0.02 between
women and men (p about 0.75), and the departments differ little (p about
0.39). There is no evidence of a difference in attitude by sex or
department. The departments are small, though (6 to 74 people), so a
real difference of moderate size could be missed.

## Caveats and what to do

- **Alpha is not validity.** A high alpha shows the items agree with
  each other, not that they measure what you intend. It also rises with
  more items. Use alpha with content review and, where possible,
  comparison with an outside measure.
- **Choosing items by their alpha flatters the scale.** Dropping items
  to raise alpha fits the sample at hand, so the figure will be lower in
  new data. Decide the scale in advance, or confirm on a second sample.
- **Reversal is a judgement.** Check the wording of each item, and
  compare alpha with and without each reversal, as above. A wrong
  reversal lowers alpha.
- **One dimension is assumed.** If the items form two or more groups
  (for example, job pride and views on clients), a single alpha hides
  it. Factor analysis would look for this and is not in mStats; see the
  psych package.
- **Missing answers.**
  [`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
  uses only respondents with every item (132 of 136 here). Averaging
  available items, as in the score above, keeps more people, but assumes
  a missing answer would have been like the others. Report how many
  responses were missing.
- **Ordinal answers.** A five-point rating is ordered, not truly
  numeric. Means and t-tests are routine but approximate;
  [`ranksum()`](https://myominnoo.github.io/mStats/reference/ranksum.md)
  or
  [`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md)
  on ranks is a cautious alternative.

## Quick reference

| Task | mStats and tidyverse |
|----|----|
| Reverse a 1 to 5 item | `mutate(x = 6 - x)` |
| Cronbach’s alpha | `alpha(data, all_of(items))` |
| Item-rest and alpha-if-dropped | `alpha(data, all_of(items), item = TRUE)` |
| Score per person | `rowwise() \|> mutate(score = mean(c_across(...)))` |
| Compare groups | `ttest(data, score, by = g)`, `oneway(data, score, g)` |

Next: [Tables for a
manuscript](https://myominnoo.github.io/mStats/articles/epi-manuscript-tables.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
