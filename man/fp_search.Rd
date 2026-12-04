\name{fp_search}
\alias{fp_search}
\alias{print.mstats_fp_search}
\title{Search Fractional-Polynomial Models}
\description{
Search the standard one- and two-term fractional-polynomial forms for one
predictor in a supported likelihood model.
}
\usage{
fp_search(data, formula, x,
  powers = c(-2, -1, -0.5, 0, 0.5, 1, 2, 3), dimension = 2,
  scale = NULL, level = 95,
  method = c("regress", "logistic", "probit", "cloglog", "poisson_reg",
             "nbreg", "glm_reg"),
  weight = NULL, zero = FALSE, catzero = FALSE, family = NULL, link = NULL,
  weight_type = c("frequency", "analytic"))
}
\arguments{
  \item{data}{A data frame.}
  \item{formula}{A two-sided formula containing \code{x} as an untransformed
  main effect and any additive adjustment terms.}
  \item{x}{One numeric predictor selected with tidyselect syntax.}
  \item{powers}{Unique finite powers to search. A zero means the natural log.}
  \item{dimension}{Maximum fractional-polynomial degree, 1 or 2.}
  \item{scale}{Optional \code{c(a, b)} transformation \code{(x + a) / b}
  passed to \code{fp_generate()}, or \code{"auto"} for Stata-style
  positivity and power-of-ten scaling.}
  \item{level}{Confidence level, in percent, stored on the selected fit.}
  \item{method}{Likelihood model: Gaussian \code{regress()},
  \code{logistic()}, \code{probit()}, \code{cloglog()},
  \code{poisson_reg()}, \code{nbreg()}, or a non-Gaussian
  \code{glm_reg()} family.}
  \item{weight}{Optional frequency- or analytic-weight column.}
  \item{weight_type}{Weight interpretation. Analytic weights currently require
  \code{method = "regress"}; all other methods use frequency weights.}
  \item{family, link}{For \code{method = "glm_reg"}, a supported
  non-Gaussian family and optional link, as in \code{glm_reg()}.}
  \item{zero, catzero}{Set fractional-polynomial terms to zero for nonpositive
  scaled values; \code{catzero} also includes a nonpositive-value indicator.}
}
\value{
An \code{mstats_fp_search} report. \code{report_table()} returns the
omitted, linear, best FP1, and best maximum-dimension model comparisons.
The \code{fit} component is the selected maximum-dimension regression and
\code{powers} gives its powers.
}
\details{
The selected form maximizes the likelihood over the requested candidate
powers. Gaussian regressions use the normal deviance and F comparisons;
logistic, probit, complementary log-log, Poisson, negative-binomial, and other
supported non-Gaussian generalized linear models use likelihood-ratio
chi-squared comparisons. This is the univariate
\code{fp} search, not the closed-test simplification or multivariable
selection performed by \code{mfp()}. The current implementation supports
these model classes; frequency weights and \code{zero}/\code{catzero} are
supported. Analytic weights are supported for Gaussian regression; sampling
weights are not supported. Predictor
transformations and interactions are not supported in the formula.
}
\examples{
d <- data.frame(x = seq(1, 12, length.out = 80))
d$y <- log(d$x) + rnorm(nrow(d), sd = 0.1)
result <- fp_search(d, y ~ x, x)
result$powers
report_table(result)
}
