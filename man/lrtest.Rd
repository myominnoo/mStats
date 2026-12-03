\name{lrtest}
\alias{lrtest}
\alias{print.mstats_lrtest}
\title{Likelihood-ratio test of nested models}
\description{Modelled on Stata's \code{lrtest}. It compares two models fitted
  by maximum likelihood to the same observations, one a restricted version of
  the other. The model with fewer estimated parameters is taken as the
  restricted one.}
\usage{
lrtest(fit1, fit2)

\method{print}{mstats_lrtest}(x, ...)
}
\arguments{
  \item{fit1,fit2}{Fitted models from an mStats command that reports a
    log likelihood, such as \code{regress}, \code{logit}, \code{poisson_reg},
    \code{ologit} or \code{glm_reg}.}
  \item{x}{A result object.}
  \item{...}{Not used.}
}
\details{
The statistic is twice the difference in log likelihoods, compared with a
chi-squared distribution whose degrees of freedom are the difference in the
number of estimated parameters. The test is only valid when the restricted
model is a special case of the other, both use the same observations, and the
standard errors are not robust or clustered; the command stops when the
observation counts differ or clustering was requested. It cannot check that the
models are nested, so choose them with care. The test needs a likelihood, so it
does not accept models fitted by pseudo-likelihood methods.
}
\value{An object with a \code{table} data frame holding \code{chi2}, \code{df}
  and \code{p}, and the log likelihoods in \code{ll}.}
\examples{
small <- logit(mtcars, am ~ wt)
big <- logit(mtcars, am ~ wt + hp)
lrtest(small, big)
}
