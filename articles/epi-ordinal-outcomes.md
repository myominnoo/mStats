# Categorical and ordinal outcomes

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Some outcomes have several categories, with or without a natural order.
This lesson models an ordered outcome (number of living children) with
ordinal logistic regression, tests its main assumption, and compares it
with multinomial logistic regression, which ignores the order. It
follows chapters 17 and 18 of Chongsuvivatwong’s [*Analysis of
Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

`Bang` (epiDisplay) is a subsample of 1934 women from the 1988
Bangladesh Fertility Survey, living in 60 districts. The outcome,
`living.children`, has four ordered categories (none, one, two, three or
more). The predictors are the woman’s age (`age_mean`, in years, centred
at the sample mean), whether she lives in an urban area (`urban`) and
whether she uses contraception (`user`). Because the survey is
cross-sectional, associations describe who has how many children now,
not what causes what. Load the data with `data(..., package = )` and do
not attach epiDisplay, which would hide mStats commands.

``` r

library(mStats)
library(dplyr)

data(Bang, package = "epiDisplay")
bang <- as_tibble(Bang) |>
  mutate(children = factor(living.children, 1:4,
                           c("none", "one", "two", "three or more")))

tab(bang, children)
#> --------------------------------------
#>      children | Freq.  Percent    Cum.
#> --------------------------------------
#>          none |   530    27.40   27.40
#>           one |   356    18.41   45.81
#>           two |   305    15.77   61.58
#> three or more |   743    38.42  100.00
#> --------------------------------------
#>         Total |  1934   100.00        
#> --------------------------------------
```

## Method: the ordinal logistic model

[`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md) is
mStats’s version of Stata’s `ologit`. It fits one coefficient for each
predictor, and a set of cut-points that split the underlying scale into
the outcome categories. A coefficient above zero (an odds ratio above 1)
means higher values of the predictor go with higher categories, here
more children. Each odds ratio is the same whichever cut-point you look
at: “more than none” or “three or more versus fewer”.

``` r

ordinal <- ologit(bang, living.children ~ age_mean + urban + user, or = TRUE)
ordinal
#> Ordered logistic regression
#> Number of obs = 1934
#> LR chi2(3) = 1275.72
#> Prob > chi2 = 0.0000
#> Log likelihood = -1924.842
#> Pseudo R2 = 0.2489
#> ------------------------------------------------------------------------
#>     Term | Odds ratio    Std. err.      z  P>|.|     [95% CI           ]
#> ------------------------------------------------------------------------
#> age_mean |   1.245251  0.009711414  28.12  0.000    1.226362    1.264431
#>    urban |  0.7023051   0.07342704  -3.38  0.001   0.5721783   0.8620257
#>     user |     1.6672    0.1608579   5.30  0.000    1.379941    2.014257
#>    /cut1 |  -1.667709   0.08593597                  -1.83614   -1.499278
#>    /cut2 | -0.3370862   0.07754529                -0.4890722  -0.1851002
#>    /cut3 |  0.7962713   0.07767903                 0.6440232   0.9485194
#> ------------------------------------------------------------------------
```

**How to read this.** `age_mean` has an odds ratio of about 1.25 per
year of age: each extra year multiplies the odds of being in a higher
category by about 1.25, which is large, as women have more children as
they age. Urban women have lower odds of being in a higher category
(odds ratio about 0.7), and contraceptive users have higher odds (about
1.7). The `/cut` rows are the cut-points, which are not usually
interpreted.

The contraceptive result sounds odd at first: users have more children.
It makes sense if women adopt contraception after they have the children
they want. That is a reason to distrust a single odds ratio here, as the
next section shows.

## Checking the proportional-odds assumption

The model forces each predictor to have one odds ratio across all
cut-points.
[`estat_brant()`](https://myominnoo.github.io/mStats/reference/estat.md)
fits a separate binary logit at each cut-point and tests whether the
coefficients agree:

``` r

estat_brant(ordinal)
#> Brant test of parallel regression assumption
#> ----------------------------
#> Variable |  chi2  P>chi2  df
#> ----------------------------
#> All      | 18.93   0.004   6
#> age_mean |  3.90   0.142   2
#> urban    |  2.41   0.300   2
#> user     | 13.69   0.001   2
#> ----------------------------
#> A significant test statistic indicates that the parallel regression
#> assumption is violated for that variable.
```

**How to read this.** The first row tests all predictors together; each
other row tests one predictor. A small p-value means that the effect
differs across cut-points. Age and urban residence pass (p above 0.1).
Contraceptive use fails clearly (p near 0.001): its effect is not the
same for “any children” as for “three or more”. The overall test also
rejects.

## A model without the ordering

When the assumption fails, one option is multinomial logistic
regression, which estimates a separate set of coefficients for each
outcome category against a reference (here, three or more children):

``` r

mlogit(bang, children ~ age_mean + urban + user, rrr = TRUE)
#> Multinomial logistic regression
#> Number of obs = 1934
#> LR chi2(9) = 1271.63
#> Prob > chi2 = 0.0000
#> Log likelihood = -1926.89
#> Pseudo R2 = 0.2481
#> ------------------------------------------------------------------------------
#>             Term |       RRR    Std. err.       z  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------------------
#> none:(Intercept) | 0.5094657   0.06655887   -5.16  0.000  0.3943757  0.6581421
#>    none:age_mean | 0.7070723   0.01092268  -22.44  0.000  0.6859851  0.7288078
#>       none:urban |   2.06055    0.3695105    4.03  0.000   1.449908   2.928369
#>        none:user | 0.3695538   0.06244874   -5.89  0.000  0.2653616  0.5146563
#>  one:(Intercept) | 0.5880675   0.06894653   -4.53  0.000   0.467337  0.7399872
#>     one:age_mean | 0.8031262      0.01006  -17.50  0.000  0.7836491  0.8230875
#>        one:urban |   1.54602    0.2616062    2.57  0.010   1.109637   2.154017
#>         one:user | 0.8756844    0.1362147   -0.85  0.393   0.645567   1.187829
#>  two:(Intercept) | 0.6333662    0.0703418   -4.11  0.000  0.5094719  0.7873893
#>     two:age_mean | 0.8836187  0.009156468  -11.94  0.000  0.8658533  0.9017485
#>        two:urban |  1.076813    0.1785437    0.45  0.655  0.7780447   1.490308
#>         two:user | 0.9964942    0.1478378   -0.02  0.981  0.7450618   1.332776
#> ------------------------------------------------------------------------------
#> Base outcome: three or more
```

**Reading the contrasts.** The rows are relative-risk ratios against the
reference group. For contraceptive use, the ratio is about 0.37 for
“none” against “three or more”, 0.88 for “one” and 1.0 for “two”:
relative to women with three or more children, users are about a third
as likely to have none, and equally likely to have two. This is the
pattern the ordinal model smoothed into a single number of 1.7. The cost
of the multinomial model is more parameters (nine rather than three) and
a less compact summary.

Whether the ordinal assumption is a reasonable simplification can also
be judged by comparing the two models’ fit. For the two predictors that
satisfy the assumption the ordinal model is simpler and enough; for
`user` it is not.

## Clustered data

Women in the same district share local conditions, so they are not
independent. `cluster` makes the standard errors allow for this:

``` r

clustered <- ologit(bang, living.children ~ age_mean + urban + user,
                    or = TRUE, cluster = district)
clustered$table[1:3, c("term", "estimate", "se", "lower", "upper")]
#>       term  estimate         se     lower     upper
#> 1 age_mean 1.2452512 0.01346807 1.2191321 1.2719299
#> 2    urban 0.7023051 0.08935837 0.5472962 0.9012165
#> 3     user 1.6672000 0.17500267 1.3571841 2.0480315
```

The odds ratios are unchanged, but the standard errors are larger: about
39% for age, 22% for urban residence and 9% for contraceptive use.
Intervals are wider, but the urban effect remains clear of 1.

## Caveats and what to do

- **Proportional odds is an assumption.** Test it, as above, and do not
  report a single odds ratio for a predictor that fails. Options: fit a
  multinomial model, collapse the outcome to two categories, or allow
  separate coefficients for the offending predictor (not available in
  mStats; the VGAM package can do it).
- **Clustering.** Ignoring the grouping of women within districts
  overstates precision. Use `cluster = district` as here. A multilevel
  model is the fuller answer, and mStats does not have one; see the lme4
  package.
- **Cross-sectional data.** Contraceptive use and number of children may
  influence each other in both directions, so the odds ratio for `user`
  is not an effect of contraception.
- **Collapsed top category.** “Three or more” hides differences among
  large families. Interpret the top category as “at least”.
- **Small categories.** If a category has few women, its cut-point and
  multinomial estimates are unstable. Combine adjacent categories before
  fitting.

## Quick reference

| Task                        | mStats                                  |
|-----------------------------|-----------------------------------------|
| Ordinal logistic regression | `ologit(data, y ~ x1 + x2, or = TRUE)`  |
| Test proportional odds      | `estat_brant(fit)`                      |
| Unordered categories        | `mlogit(data, y ~ x1 + x2, rrr = TRUE)` |
| Allow for clustering        | add `cluster = group`                   |
| Compare nested models       | `lrtest(small, big)`                    |

Next: [Survival: from Kaplan-Meier to Cox
regression](https://myominnoo.github.io/mStats/articles/epi-survival.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
