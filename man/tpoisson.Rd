\name{tpoisson}
\alias{tpoisson}
\title{Truncated Poisson regression}
\description{Fits a Poisson regression conditional on the response exceeding
  specified lower and/or upper truncation points. Modelled on Stata's
  \code{tpoisson}.}
\usage{
tpoisson(data, ..., irr = FALSE, ll = 0, exposure = NULL, ul = Inf,
  offset = NULL, vce = "default", cluster = NULL, weight = NULL,
  noconstant = FALSE, level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{A two-sided model formula, with the count outcome on the left.}
  \item{irr}{Report exponentiated coefficients and confidence intervals.}
  \item{ll}{Nonnegative integer lower truncation point, either one number or
    a column with a point for each row. The model conditions on \code{y > ll}.}
  \item{ul}{Upper truncation point, either \code{Inf}, one nonnegative integer,
    or a column with a point for each row. The model conditions on
    \code{y < ul}.}
  \item{exposure}{Optional positive exposure column; its log is included as an
    offset.}
  \item{offset}{Optional numeric offset column. Cannot be combined with
    \code{exposure}.}
  \item{vce}{Variance estimator: default or robust.}
  \item{cluster}{Optional cluster identifier for a cluster-robust variance.}
  \item{weight}{Optional frequency-weight column of nonnegative whole
    numbers.}
  \item{noconstant}{Omit the intercept.}
  \item{level}{Confidence level.}
}
\details{
The conditional log likelihood for observation \eqn{j} is the Poisson log
probability at the observed count minus
\eqn{\log\Pr(ll_j < Y_j < ul_j)}. Set \code{ul = Inf} for left
truncation only. The function supports scalar or row-specific truncation
limits, offsets, exposure, frequency weights, and robust or clustered standard
errors. Survey weights are not implemented. Counts must be whole numbers
strictly between the truncation limits. \code{predict()} supports
\code{n}, \code{ir}, \code{xb}, and \code{stdp}; \code{n} is the
unconditional Poisson mean, and \code{ir} excludes the offset.
}
\value{An \code{mstats_fit} object with coefficient estimates, the
log likelihood, truncation information, and model statistics.}
\examples{
set.seed(21)
d <- data.frame(x = rnorm(100))
d$y <- pmax(1, rpois(100, exp(-.2 + .4 * d$x)))
fit <- tpoisson(d, y ~ x)
predict(fit, type = "n")
}
