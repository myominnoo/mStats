\name{regress}
\alias{regress}
\alias{logit}
\alias{logistic}
\alias{binreg}
\alias{probit}
\alias{cloglog}
\alias{poisson_reg}
\alias{nbreg}
\alias{ologit}
\alias{oprobit}
\alias{mlogit}
\alias{clogit_reg}
\alias{glm_reg}
\title{Regression models}
\description{
Modelled on Stata's \code{regress}, \code{logit}, \code{logistic},
\code{poisson}, \code{nbreg}, \code{ologit}, \code{oprobit}, \code{mlogit},
\code{clogit} and \code{glm}. \code{probit} and \code{cloglog} fit binary
models with their respective links.
}
\usage{
regress(data, ..., vce = "default", cluster = NULL, weight = NULL,
        noconstant = FALSE, beta = FALSE, level = 95,
        weight_type = c("frequency", "analytic"))
logit(data, ..., or = FALSE, vce = "default", cluster = NULL, weight = NULL,
      noconstant = FALSE, level = 95)
logistic(data, ..., vce = "default", cluster = NULL, weight = NULL,
         noconstant = FALSE, level = 95)
binreg(data, ..., measure = c("rr", "rd"), vce = "default", cluster = NULL,
       weight = NULL, noconstant = FALSE, level = 95)
probit(data, ..., vce = "default", cluster = NULL, weight = NULL,
       noconstant = FALSE, level = 95)
cloglog(data, ..., vce = "default", cluster = NULL, weight = NULL,
        noconstant = FALSE, level = 95)
poisson_reg(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
            vce = "default", cluster = NULL, weight = NULL,
            noconstant = FALSE, level = 95)
nbreg(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
      vce = "default", cluster = NULL, weight = NULL, noconstant = FALSE,
      level = 95)
ologit(data, ..., or = FALSE, vce = "default", cluster = NULL, weight = NULL,
       level = 95)
oprobit(data, ..., vce = "default", cluster = NULL, weight = NULL,
        level = 95)
mlogit(data, ..., base = NULL, rrr = FALSE, vce = "default", cluster = NULL,
       weight = NULL, noconstant = FALSE, level = 95)
clogit_reg(data, ..., group, or = FALSE, level = 95)
glm_reg(data, ..., family = "gaussian", link = NULL, trials = NULL,
        eform = FALSE, exposure = NULL, offset = NULL, vce = "default",
        cluster = NULL, weight = NULL, noconstant = FALSE, k = 1, level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Either a formula, or the outcome followed by predictors. Wrap
    categorical predictors in \code{factor()}.}
  \item{vce}{\code{"default"} or \code{"robust"}.}
  \item{cluster}{A cluster variable.}
  \item{weight}{A frequency- or analytic-weight variable for \code{regress()};
  a frequency-weight variable for the other commands.}
  \item{weight_type}{For \code{regress()}, interpret \code{weight} as a
  frequency or analytic weight.}
  \item{noconstant}{Leave out the constant.}
  \item{beta}{Report standardized coefficients.}
  \item{or, irr, rrr, eform}{Report exponentiated coefficients.}
  \item{measure}{For \code{binreg()}, \code{"rr"} for risk ratios or
    \code{"rd"} for risk differences.}
  \item{exposure, offset}{Exposure time, or an offset.}
  \item{base}{Base outcome; the most frequent by default.}
  \item{group}{Variable identifying matched groups.}
  \item{family, link, trials, k}{Distribution, link, binomial trials and the
    negative binomial constant.}
  \item{level}{Confidence level in percent.}
}
\details{
Value labels are ignored: a labelled number is continuous unless wrapped in
\code{factor()}. Collinear predictors are omitted. Analytic weights are
supported by \code{regress()} and normalized to sum to the estimation sample
size. Other commands support only frequency weights; \code{clogit_reg} has
neither weights nor robust errors. Grouped data are not accepted.
}
\value{
A fit with a coefficient \code{table} and model \code{stats}; \code{coef},
\code{vcov}, \code{nobs}, \code{logLik} and \code{predict} work on it.
}
\examples{
fit <- regress(mtcars, mpg, wt, factor(cyl))
fit
logistic(mtcars, am ~ wt + hp)
}
