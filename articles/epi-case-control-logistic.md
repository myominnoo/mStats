# Case-control study with a risk factor

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

A case-control study starts from people with the disease and compares
them with people without it. This lesson asks whether a history of
induced abortion is a risk factor for ectopic pregnancy. It shows the
crude odds ratio, adjusts for a second variable with logistic
regression, tests whether the effect differs between groups, and uses
the study to show how the choice of controls can change the answer.
Topics follow chapter 15 of Chongsuvivatwong’s [*Analysis of
Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

`Ectopic` (epiDisplay) has 723 women in three groups by pregnancy
outcome: 241 with an ectopic pregnancy (the cases), 241 who came for an
induced abortion (IA) and 241 admitted for a full-term delivery. The
last two groups are two possible control series. For each woman it
records `hia`, whether she has ever had an induced abortion before (the
exposure), and `gravi`, the number of pregnancies so far. Load the data
with `data(..., package = )` and do not attach epiDisplay, which would
hide mStats commands.

``` r

library(mStats)
library(dplyr)

data(Ectopic, package = "epiDisplay")
ectopic <- Ectopic |>
  as_tibble() |>
  mutate(
    ep = as.integer(outc == "EP"),
    prior_ia = as.integer(hia == "ever IA"),
    gravi = factor(as.character(gravi), levels = c("1-2", "3-4", ">4"))
  )

tab(ectopic, outc)
#> ------------------------------
#>  outc | Freq.  Percent    Cum.
#> ------------------------------
#>    EP |   241    33.33   33.33
#>    IA |   241    33.33   66.67
#>  Deli |   241    33.33  100.00
#> ------------------------------
#> Total |   723   100.00        
#> ------------------------------
```

## The crude odds ratio

Take the delivery group as the controls, since these women were not
selected because of anything related to abortion:

``` r

delivery <- filter(ectopic, outc != "IA")
cc(delivery, ep, prior_ia)
#> ---------------------------------------------------
#>          | Exposed  Unexposed  Total  Prop. exposed
#> ---------------------------------------------------
#>    Cases |     180         61    241         0.7469
#> Controls |      83        158    241         0.3444
#>    Total |     263        219    482         0.5456
#> ---------------------------------------------------
#> ---------------------------------------------------------
#>         Measure |  Estimate    [95% CI          ]  Method
#> ---------------------------------------------------------
#>      Odds ratio |  5.617223   3.720594   8.494542   exact
#> Attr. frac. ex. | 0.8219761  0.7312257  0.8822774   exact
#> Attr. frac. pop | 0.6139241                              
#> ---------------------------------------------------------
#> chi2(1) = 78.74  Pr>chi2 = 0.0000
```

**How to read this.** About 75% of cases and 34% of controls had a
previous induced abortion. The odds ratio is 5.6, with an exact 95%
interval well above 1. In a case-control study the odds ratio is the
appropriate measure: the study fixes how many cases and controls there
are, so risks cannot be estimated. It approximates the risk ratio only
when the outcome is rare in the source population.

## Adjusting with logistic regression

Women with more pregnancies have had more chances for both an abortion
and an ectopic pregnancy, so gravidity could confound the comparison.
Logistic regression adjusts for it:

``` r

fit <- logistic(delivery, ep ~ prior_ia + gravi)
fit
#> Logistic regression
#> Number of obs = 482
#> LR chi2(3) = 85.40
#> Prob > chi2 = 0.0000
#> Log likelihood = -291.3974
#> Pseudo R2 = 0.1278
#> ------------------------------------------------------------------------
#>        Term | Odds ratio   Std. err.      z  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------------
#> (Intercept) |  0.3668728  0.05650611  -6.51  0.000  0.2712767  0.4961561
#>    prior_ia |    4.48034    1.014256   6.62  0.000    2.87486   6.982409
#>    gravi3-4 |   1.511924   0.3745271   1.67  0.095  0.9304098   2.456891
#>     gravi>4 |   1.863824   0.6935401   1.67  0.094  0.8988095   3.864934
#> ------------------------------------------------------------------------
#> Note: _cons (Intercept) estimates baseline odds.
```

**How to read this.** Each row is an odds ratio holding the other
variable fixed. The odds ratio for prior abortion drops from 5.6 to
about 4.5 after adjusting for gravidity, so part of the crude
association came from gravidity. The interval stays well above 1.

## Does the effect differ by gravidity?

An interaction model lets the odds ratio for prior abortion vary between
gravidity groups. With the three groups, one cell has no controls with
prior abortion, so the model cannot estimate it (mStats warns about
“perfect prediction”). Combining the upper two groups gives a model that
fits:

``` r

delivery <- mutate(delivery,
  parity = factor(if_else(gravi == "1-2", "1-2", "3 or more")))

main <- logistic(delivery, ep ~ prior_ia + parity)
inter <- logistic(delivery, ep ~ prior_ia * parity)
lrtest(main, inter)
#> Likelihood-ratio test
#> LR chi2(1) = 0.39
#> Prob > chi2 = 0.5348
#> Assumption: main nested within inter
```

The likelihood-ratio test asks whether adding the interaction improves
the fit. A large p-value (about 0.5) gives no evidence that the effect
differs. To see the odds ratio for prior abortion among women with three
or more pregnancies, combine the two coefficients:

``` r

lincom(inter, "prior_ia + `prior_ia:parity3 or more`", eform = TRUE)
#> ------------------------------------------------------------------------
#>                           Combination | Estimate  Std. err.     z  P>|.|
#> ------------------------------------------------------------------------
#> prior_ia + `prior_ia:parity3 or more` | 3.546667   1.595695  2.81  0.005
#> ------------------------------------------------------------------------
#> ----------------------------------------------------------
#>                           Combination |  [95% CI         ]
#> ----------------------------------------------------------
#> prior_ia + `prior_ia:parity3 or more` | 1.468428  8.566195
#> ----------------------------------------------------------
```

The odds ratio is similar in both groups (about 4.9 and 3.5), with wider
uncertainty in the smaller group. The test could not detect a difference
of this size with 482 women, so “no evidence of a difference” is not
proof that there is none.

## The choice of controls

The same cases compared with the induced-abortion group give a different
answer:

``` r

abortion_controls <- filter(ectopic, outc != "Deli")
cc(abortion_controls, ep, prior_ia)
#> ---------------------------------------------------
#>          | Exposed  Unexposed  Total  Prop. exposed
#> ---------------------------------------------------
#>    Cases |     180         61    241         0.7469
#> Controls |     131        110    241         0.5436
#>    Total |     311        171    482         0.6452
#> ---------------------------------------------------
#> --------------------------------------------------------
#>         Measure |  Estimate   [95% CI          ]  Method
#> --------------------------------------------------------
#>      Odds ratio |  2.477788  1.656221   3.715903   exact
#> Attr. frac. ex. | 0.5964141  0.396216  0.7308864   exact
#> Attr. frac. pop | 0.4454545                             
#> --------------------------------------------------------
#> chi2(1) = 21.76  Pr>chi2 = 0.0000
```

The odds ratio falls to about 2.5. This is expected: women who came for
an induced abortion are, as a group, much more likely to have had one
before, so they are a poor reference for “usual” exposure. The delivery
group better represents the population the cases come from. When two
control series give different answers, report both and explain why one
is preferred.

## Caveats and what to do

- **Control selection decides the result.** Controls should represent
  the people who would have been cases had they developed the disease.
  If they were chosen in a way related to the exposure, as the abortion
  group was, the odds ratio is biased. Choose the series on design
  grounds, before looking at results.
- **Odds ratios are not risk ratios.** In a case-control study they
  cannot be converted to risk without outside information on how common
  the disease is. Do not describe them as “times as likely” unless the
  disease is rare.
- **Recall bias.** A woman with an ectopic pregnancy may report past
  abortions differently from a woman delivering a baby, and a
  stigmatised history may be under-reported by both. Use records where
  they exist.
- **Sparse cells.** The interaction model failed for three gravidity
  groups because one cell was empty. Combine categories, and keep the
  model small relative to the number of cases.
- **Adjustment covers only what was measured.** Other factors, such as
  pelvic infection or smoking, could still confound. Record them in the
  design.

## Quick reference

| Task | mStats |
|----|----|
| Crude odds ratio, exact interval | `cc(data, case, exposure)` |
| Adjusted odds ratios | `logistic(data, case ~ exposure + z)` |
| Test an interaction | `lrtest(model_without, model_with)` |
| Effect inside a subgroup | `lincom(fit, "x +`x:z`", eform = TRUE)` |
| Compare control series | repeat [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) on each subset |

Next: [Counts and rates: Poisson and negative binomial
regression](https://myominnoo.github.io/mStats/articles/epi-counts-and-rates.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
