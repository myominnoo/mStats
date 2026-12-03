\name{censored-models}
\alias{tobit}
\alias{intreg}
\title{Tobit and interval regression}
\description{Fits normal regression models with censored or interval-valued
outcomes, modelled on Stata's \code{tobit} and \code{intreg}.}
\usage{
tobit(data, ..., ll = -Inf, ul = Inf, vce = "default", cluster = NULL,
      weight = NULL, noconstant = FALSE, level = 95)
intreg(data, lower, upper, ..., vce = "default", cluster = NULL,
       weight = NULL, noconstant = FALSE, level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{For \code{tobit()}, an outcome then predictors or an outcome
    formula. For \code{intreg()}, predictors after the bounds.}
  \item{ll, ul}{Lower and upper censoring limits for \code{tobit()}.}
  \item{lower, upper}{Numeric columns containing lower and upper interval
    bounds. Equal finite bounds record an exact observation; use \code{-Inf}
    or \code{Inf} for one-sided censoring.}
  \item{vce}{\code{"default"} or \code{"robust"}.}
  \item{cluster}{A variable defining clusters for robust standard errors.}
  \item{weight}{Frequency weights.}
  \item{noconstant}{Omit the intercept.}
  \item{level}{Confidence level in percent.}
}
\value{An \code{mstats_fit} object. The coefficient table includes
\code{/lnsigma}; \code{stats$sigma} is the estimated residual standard
deviation.}
\examples{
d <- data.frame(y = pmax(rnorm(80), 0), x = rnorm(80))
tobit(d, y, x, ll = 0)
intreg(transform(d, lo = y, hi = y), lo, hi, x)
}
