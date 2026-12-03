\name{estat}
\alias{estat_gof}
\alias{estat_classification}
\alias{lroc}
\alias{lsens}
\alias{estat_ic}
\alias{estat_vif}
\alias{estat_phtest}
\alias{estat_brant}
\alias{print.mstats_gof}
\alias{print.mstats_classification}
\alias{print.mstats_lroc}
\alias{print.mstats_lsens}
\alias{print.mstats_ic}
\alias{print.mstats_vif}
\alias{print.mstats_phtest}
\alias{print.mstats_brant}
\title{Checking a fitted model}
\description{
Modelled on Stata's \code{estat gof}, \code{estat classification},
\code{lroc}, \code{lsens}, \code{estat ic}, \code{estat vif} and
\code{estat phtest}, plus a Brant test of the proportional-odds assumption
for \code{ologit} models (as in the user-written Stata \code{brant}). Each takes the fitted model as its first argument, so it
works at the end of a pipe.
}
\usage{
estat_gof(fit, group = NULL, table = FALSE)
estat_classification(fit, cutoff = 0.5)
lroc(fit, nograph = FALSE)
lsens(fit, nograph = FALSE)
estat_ic(fit, ..., all = FALSE, n = NULL)
estat_vif(fit, uncentered = FALSE)
estat_phtest(fit, detail = FALSE,
             time = c("identity", "log", "km", "rank"))
estat_brant(fit)

\method{print}{mstats_gof}(x, ...)
\method{print}{mstats_classification}(x, ...)
\method{print}{mstats_lroc}(x, ...)
\method{print}{mstats_lsens}(x, ...)
\method{print}{mstats_ic}(x, ...)
\method{print}{mstats_vif}(x, ...)
\method{print}{mstats_phtest}(x, ...)
\method{print}{mstats_brant}(x, ...)
}
\arguments{
  \item{fit}{A fitted model. \code{estat_gof} takes \code{logit},
    \code{logistic} and \code{poisson_reg}; \code{estat_classification},
    \code{lroc} and \code{lsens} take \code{logit} and \code{logistic};
    \code{estat_ic} takes any likelihood model; \code{estat_vif} takes
    \code{regress}; \code{estat_phtest} takes \code{stcox}; \code{estat_brant} takes
    \code{ologit}.}
  \item{group}{Number of quantile groups for the Hosmer--Lemeshow test. By
    default the Pearson test over covariate patterns.}
  \item{table}{List observed and expected counts per group.}
  \item{cutoff}{Predicted probability at or above which an observation is
    classified positive.}
  \item{nograph}{Return the numbers without drawing.}
  \item{...}{For \code{estat_ic}, more fitted models to compare. For the
    print methods, ignored.}
  \item{all}{Kept for Stata compatibility; all models are always shown.}
  \item{n}{Number of observations to use in BIC.}
  \item{uncentered}{Uncentered VIFs, for a model without a constant.}
  \item{detail}{Add a test for each covariate.}
  \item{time}{Time scale: analysis time, its log, Kaplan--Meier or rank.}
  \item{x}{A report.}
}
\details{
Logistic statistics are computed per covariate pattern, as Stata does.
Hosmer--Lemeshow groups are cut at Stata's weighted percentiles, so groups
match Stata's even with ties. The area under the ROC curve equals the
Mann--Whitney statistic. \code{estat_phtest} uses Grambsch and Therneau's
tests on scaled Schoenfeld residuals with the approximate variance, as Stata
does; \code{survival::cox.zph()} (version 3 and later) uses an exact variance
and so gives somewhat different chi-squared values.

\code{estat_brant} fits one binary logit for each cutpoint of the ordered
outcome and tests whether each predictor's slopes are equal across them,
using the joint covariance of the separate fits (Brant 1990). It reports an
all-variable test and one test per predictor. The per-variable statistics
match the \pkg{brant} package; its all-variable statistic can differ in the
second or third digit.
}
\value{A report holding its numbers: \code{table} and \code{stats} data
frames, or for \code{lroc} also \code{area}.}
\examples{
fit <- logistic(mtcars, am ~ wt + hp)
estat_gof(fit)
estat_gof(fit, group = 4)
estat_classification(fit)
lroc(fit, nograph = TRUE)
estat_ic(fit, logistic(mtcars, am ~ wt))
estat_vif(regress(mtcars, mpg ~ wt + hp + disp))
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
estat_phtest(stcox(s, age, sex), detail = TRUE)
gear <- ologit(mtcars, gear ~ mpg + wt)
estat_brant(gear)
}
