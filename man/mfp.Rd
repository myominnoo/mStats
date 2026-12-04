\name{mfp}
\alias{mfp}
\alias{print.mstats_mfp}
\title{Multivariable Fractional-Polynomial Selection}
\description{
Select fractional-polynomial forms for multiple numeric predictors using a closed-test procedure.
}
\usage{
mfp(data, formula, x, powers = c(-2, -1, -0.5, 0, 0.5, 1, 2, 3),
  select = 0.05, alpha = 0.05, cycles = 5, scale = "auto", level = 95,
  method = c("regress", "logistic", "probit", "cloglog", "poisson_reg",
             "nbreg", "glm_reg"),
  weight = NULL, zero = FALSE, catzero = FALSE, family = NULL, link = NULL,
  weight_type = c("frequency", "analytic"))
}
\arguments{
  \item{data}{A data frame.}
  \item{formula}{A two-sided formula with each selected predictor as an untransformed main effect; additional terms remain in the model throughout selection.}
  \item{x}{One or more numeric predictors selected with tidyselect syntax.}
  \item{powers}{Unique finite powers to search. Zero represents the natural logarithm.}
  \item{select}{Variable-inclusion significance level, from greater than zero through one. A value of one forces selected predictors into the model.}
  \item{alpha}{Significance level for linearity and FP-degree tests, between zero and one.}
  \item{cycles}{Maximum number of backfitting cycles.}
  \item{scale}{Default \code{"auto"} applies Stata-style shift and
  power-of-ten scaling by predictor. Supply \code{c(a, b)} for common
  \code{(x + a) / b} scaling, a named list for predictor-specific scaling,
  or \code{NULL} to disable scaling. FP terms are centered at the scaled
  mean, weighted when \code{weight} is supplied.}
  \item{level}{Confidence level, in percent, passed to the selected regression fit.}
  \item{method}{Likelihood model: \code{regress()},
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
An \code{mstats_mfp} report. \code{report_table()} gives the selected form and closed-test p-values for each predictor; \code{fit} is the final model fit, and \code{report_stats()} gives the final deviance, sample size, cycle count, and convergence flag.
}
\details{
The default maximum FP degree follows the number of distinct nonmissing values: up to three values are treated as linear, four or five allow FP1, and six or more allow FP2. The algorithm starts with linear terms, processes selected predictors in the supplied order, and repeats until the selected forms stop changing or \code{cycles} is reached. It tests inclusion at \code{select} and model degree at \code{alpha}.

Gaussian models use F tests based on normal deviance; logistic, probit,
complementary log-log, Poisson, negative-binomial, and other supported
non-Gaussian generalized linear models use likelihood-ratio chi-squared tests.
Other formula
terms remain fixed and linear. Predictors with four or more distinct
values must be positive unless \code{scale} is supplied. Frequency weights
are supported for every implemented method; analytic weights are supported
for Gaussian regression only. Sampling weights, predictor-specific
df/power/selection lists, and sequential selection are not implemented.
}
\examples{
set.seed(4)
d <- data.frame(x = seq(1, 10, length.out = 80))
d$y <- 2 * log(d$x) + rnorm(nrow(d), sd = 0.1)
result <- mfp(d, y ~ x, x)
report_table(result)
coef(result$fit)
}
