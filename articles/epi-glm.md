# Generalized linear models: choosing a link

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Linear, logistic and Poisson regression are special cases of one family:
the generalized linear model (GLM). A GLM has three choices: the
distribution of the outcome (family), the link that connects the average
outcome to the predictors, and the form in which each predictor enters.
This lesson fits the same question under several choices to show which
ones matter. It follows chapter 14 of Chongsuvivatwong’s [*Analysis of
Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

`Decay` (epiDisplay) has 436 schoolchildren from southern Thailand. For
each child it gives whether any tooth was decayed (`decay`, 1 = yes) and
the amount of the decay-causing bacterium *Streptococcus mutans* in the
saliva (`strep`, colony-forming units, here on a scale from 0.5 to
152.5). The question: does more bacteria go with more decay? Because the
outcome is yes or no, the binomial family is natural. Load the data with
`data(..., package = )` and do not attach epiDisplay, which would hide
mStats commands.

``` r

library(mStats)
library(dplyr)

data(Decay, package = "epiDisplay")
decay <- as_tibble(Decay) |>
  mutate(strep10 = strep / 10)

decay |>
  mutate(level = cut(strep, c(0, 25, 50, 100, 150, Inf))) |>
  group_by(level) |>
  summarise(children = n(), proportion_decayed = mean(decay))
#> # A tibble: 5 × 3
#>   level     children proportion_decayed
#>   <fct>        <int>              <dbl>
#> 1 (0,25]          60              0.333
#> 2 (25,50]         66              0.530
#> 3 (50,100]        88              0.625
#> 4 (100,150]      221              0.742
#> 5 (150,Inf]        1              1
```

**Reading the table.** The share of children with decay rises with the
bacterial count: about a third in the lowest group and three quarters in
the highest main group. It rises quickly at first and then flattens,
which hints that a straight line on the usual scale will not be the best
form. (The last group has one child.)

## Method: family, link and scale

For a yes/no outcome, the **link** maps probabilities (between 0 and 1)
onto a scale where a straight line makes sense:

- **logit**: log odds. Coefficients are log odds ratios.
- **probit**: the normal quantile. Similar to logit in practice.
- **complementary log-log**: asymmetric. Often used for rare events and
  for grouped survival data.
- **identity**: the probability itself. This is a linear probability
  model, which can predict values below 0 or above 1.

[`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
fits any of these. With `eform = TRUE` the coefficients are
exponentiated, which for the logit link gives odds ratios. Bacterial
count is in tens, so each unit of `strep10` is ten colony-forming units:

``` r

logit_fit <- glm_reg(decay, decay ~ strep10, family = "binomial",
                     link = "logit", eform = TRUE)
logit_fit
#> Generalized linear model (binomial, logit link)
#> Number of obs = 436
#> Log likelihood = -270.7291
#> Residual df = 434
#> Deviance = 541.4582
#> Pearson = 438.7017
#> Scale parameter = 1
#> AIC = 1.251051
#> BIC = -2096.239
#> ----------------------------------------------------------------------
#>        Term |    exp(b)  Std. err.      z  P>|.|    [95% CI          ]
#> ----------------------------------------------------------------------
#> (Intercept) | 0.6334852  0.1265124  -2.29  0.022  0.4282962  0.9369765
#>     strep10 |  1.114464  0.0216318   5.58  0.000   1.072862   1.157678
#> ----------------------------------------------------------------------
```

**How to read this.** `exp(b)` for `strep10` is about 1.11: for every
extra 10 units of bacteria, the odds of decay are multiplied by about
1.11 (95% CI about 1.07 to 1.16). The intercept is the odds at zero
bacteria.

## Does the link matter?

Fit the same model with the other links and compare them with
information criteria (lower is better):

``` r

probit_fit <- glm_reg(decay, decay ~ strep10, family = "binomial", link = "probit")
cloglog_fit <- glm_reg(decay, decay ~ strep10, family = "binomial", link = "cloglog")
estat_ic(logit_fit, probit_fit, cloglog_fit)
#> Akaike's information criterion and Bayesian information criterion
#> --------------------------------------------------------------
#> Model       |   N  ll(null)  ll(model)  df       AIC       BIC
#> --------------------------------------------------------------
#> logit_fit   | 436         .  -270.7291   2  545.4582  553.6135
#> probit_fit  | 436         .  -270.8543   2  545.7085  553.8638
#> cloglog_fit | 436         .  -271.4720   2  546.9440  555.0993
#> --------------------------------------------------------------
#> Note: BIC uses N = number of observations.
```

The three links give almost the same fit: AIC differs by only about 1.5
points between them. For a binary outcome with a modest range of
predictor values the link usually matters little. The more important
choice is the odds ratio you want to report, and the form of the
predictor.

## Does the scale of the predictor matter?

The grouped table showed risk flattening at high counts. Compare the
straight-line logit model with one using the logarithm of the count, and
with one that adds a squared term:

``` r

log_fit <- glm_reg(decay, decay ~ log(strep), family = "binomial",
                   link = "logit", eform = TRUE)
quad_fit <- glm_reg(decay, decay ~ strep10 + I(strep10^2), family = "binomial",
                    link = "logit")
estat_ic(logit_fit, log_fit, quad_fit)
#> Akaike's information criterion and Bayesian information criterion
#> ------------------------------------------------------------
#> Model     |   N  ll(null)  ll(model)  df       AIC       BIC
#> ------------------------------------------------------------
#> logit_fit | 436         .  -270.7291   2  545.4582  553.6135
#> log_fit   | 436         .  -265.9130   2  535.8260  543.9813
#> quad_fit  | 436         .  -266.4761   3  538.9522  551.1852
#> ------------------------------------------------------------
#> Note: BIC uses N = number of observations.
lrtest(logit_fit, quad_fit)
#> Likelihood-ratio test
#> LR chi2(1) = 8.51
#> Prob > chi2 = 0.0035
#> Assumption: logit_fit nested within quad_fit
```

**Reading the comparison.** The model on the log scale has an AIC about
10 points lower than the straight-line model, a large improvement. The
squared term is also clearly worthwhile (likelihood-ratio p about
0.004). Both say that the effect of bacteria is not linear on the
log-odds scale. On the log scale the exponentiated coefficient (about
2.1) is the odds ratio for a one-unit rise in the natural log of the
count, that is, for multiplying the count by about 2.7. For a doubling,
raise it to the power of log 2: 2.1^0.69, about 1.7. The odds of decay
rise by roughly two thirds each time the count doubles.

``` r

log_fit$table[2, c("term", "estimate", "lower", "upper")]
#>         term estimate    lower    upper
#> 2 log(strep) 2.075033 1.640036 2.625406
```

## Other quantities from the same data

The odds ratio is not the only possible summary. With the binomial
family, other links give other measures.
[`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
fits risk ratios (log link) or risk differences (identity link):

``` r

binreg(decay, decay ~ strep10, measure = "rr")$table[, c("term", "estimate", "lower", "upper")]
#>          term  estimate    lower     upper
#> 1 (Intercept) 0.4360435 0.362608 0.5243512
#> 2     strep10 1.0372518 1.022723 1.0519866
binreg(decay, decay ~ strep10, measure = "rd")$table[, c("term", "estimate", "lower", "upper")]
#>          term   estimate      lower      upper
#> 1 (Intercept) 0.39908969 0.30281971 0.49535967
#> 2     strep10 0.02398429 0.01579433 0.03217426
```

The risk ratio of about 1.04 per 10 units is much smaller than the odds
ratio of 1.11 because decay is common (63%), and the odds ratio then
exaggerates the risk ratio. The risk difference says that decay is about
2.4 percentage points more likely per 10 units.

## Caveats and what to do

- **Report the measure that answers the question.** Odds ratios are
  standard but not risk ratios. When the outcome is common, as here, say
  so, or fit
  [`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md).
- **Check the form of continuous predictors.** The link rarely matters;
  the scale does. Use grouped proportions, a log transform or a squared
  term, and compare with information criteria or
  [`lrtest()`](https://myominnoo.github.io/mStats/reference/lrtest.md).
- **Risk models can fail.** Log-binomial and identity-link models can
  predict probabilities outside 0 to 1 and may not converge. If so, use
  the logit model or a Poisson model with robust errors
  (`poisson_reg(..., vce = "robust")`).
- **AIC compares fits, not truth.** A lower AIC says one model describes
  this sample better, not that it is correct. Do not choose among many
  forms and then report only the winner’s p-value.
- **Check goodness of fit.** `estat_gof(logistic(...), group = 10)`
  gives the Hosmer-Lemeshow test; a large p-value is reassuring but has
  low power with small samples.

## Quick reference

| Task | mStats |
|----|----|
| Any GLM | `glm_reg(data, y ~ x, family = "binomial", link = "logit")` |
| Odds ratios | add `eform = TRUE` |
| Compare links or forms | `estat_ic(fit1, fit2, fit3)` |
| Nested comparison | `lrtest(small, big)` |
| Risk ratio or risk difference | `binreg(data, y ~ x, measure = "rr")` or `"rd"` |
| Goodness of fit | `estat_gof(logistic(data, y ~ x), group = 10)` |

Next: [Attitudes and scales for
surveys](https://myominnoo.github.io/mStats/articles/epi-attitudes-scales.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).
