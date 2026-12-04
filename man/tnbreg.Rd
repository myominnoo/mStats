\name{tnbreg}
\alias{tnbreg}
\title{Truncated negative-binomial regression}
\description{Fits the mean-dispersion negative-binomial model conditional
  on the response exceeding a lower truncation point. Modelled on Stata's
  \code{tnbreg}.}
\usage{
tnbreg(data, ..., irr = FALSE, ll = 0, exposure = NULL,
  offset = NULL, vce = "default", cluster = NULL, weight = NULL,
  noconstant = FALSE, level = 95, dispersion = c("mean", "constant"))
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{A two-sided model formula, with the count outcome on the left.}
  \item{irr}{Report exponentiated regression coefficients and confidence
    intervals.}
  \item{ll}{Nonnegative integer lower truncation point, either one number or a
    column with one point per row. The model conditions on \code{y > ll}.}
  \item{exposure}{Optional positive exposure column; its log is included as an
    offset.}
  \item{offset}{Optional numeric offset column. Cannot be combined with
    \code{exposure}.}
  \item{vce}{Variance estimator: default or robust.}
  \item{cluster}{Optional cluster identifier for cluster-robust variance.}
  \item{weight}{Optional frequency-weight column of nonnegative whole
    numbers.}
  \item{noconstant}{Omit the intercept.}
  \item{level}{Confidence level.}
  \item{dispersion}{Dispersion parameterization: \code{"mean"} (Stata default)
    or \code{"constant"}.}
}
\details{
By default, the model uses Stata's mean-dispersion parameterization, with
\eqn{\alpha > 0} and dispersion \eqn{1+\alpha\mu_j}. Set
\code{dispersion = "constant"} for Stata's constant-dispersion model, where
the negative-binomial size is \eqn{\mu_j/\delta} and \eqn{\delta > 0}. The conditional
log likelihood subtracts \eqn{\log\Pr(Y_j > ll_j)} from the negative-binomial
log probability at the observed count. The function supports left truncation,
including row-specific lower limits, offsets/exposure, frequency weights, and
robust or clustered standard errors. Right truncation is not an option in
Stata's \code{tnbreg}; survey weights are not implemented.
\code{predict()} supports
\code{n}, \code{ir}, \code{xb}, and \code{stdp}; \code{n} is the
unconditional negative-binomial mean.
}
\value{An \code{mstats_fit} object with regression coefficients, the log
dispersion parameter, the estimated dispersion \code{alpha}, log likelihood,
and model statistics.}
\examples{
set.seed(42)
d <- data.frame(x = rnorm(120))
d$y <- pmax(1, MASS::rnegbin(120, mu = exp(.4 + .3 * d$x), theta = 2))
fit <- tnbreg(d, y ~ x)
fit$stats$alpha
}
