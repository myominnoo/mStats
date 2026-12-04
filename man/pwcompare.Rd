\name{pwcompare}
\alias{pwcompare}
\alias{print.mstats_pwcompare}
\title{Pairwise Comparisons of Model Margins}
\description{
Compare margins of factor predictors from a fitted mStats model.
}
\usage{
pwcompare(fit, ..., mcompare = "noadjust", level = 95, control = NULL,
  display = "cieffects", sort = FALSE, at = NULL, over = NULL,
  asbalanced = TRUE, eform = FALSE, adjustall = FALSE)
}
\arguments{
  \item{fit}{A fitted mStats model.}
  \item{...}{One or more factor predictors in the fitted model.}
  \item{mcompare}{Adjustment method: \code{noadjust}, \code{bonferroni},
  \code{sidak}, \code{tukey}, \code{scheffe}, \code{snk}, \code{duncan},
  or \code{dunnett}.}
  \item{level}{Confidence level as a percentage.}
  \item{control}{Optional displayed margin level to use as the Dunnett
  reference. Defaults to the first level.}
  \item{display}{One of \code{cieffects}, \code{pveffects}, \code{effects},
  \code{cimargins}, or compact-letter \code{groups}.}
  \item{sort}{If \code{TRUE}, sort means or contrasts by their estimate.}
  \item{at}{Optional named grid of predictor values, passed to
  \code{margins()}, for simple effects and reference settings.}
  \item{over}{Optional model predictor that defines separate comparison sets.}
  \item{asbalanced}{If \code{TRUE}, average equally over the levels of other
  factor predictors, as Stata's default reference grid does.}
  \item{eform}{If \code{TRUE}, exponentiate contrast estimates, standard
  errors by the delta method, and confidence limits. Tests remain on the
  original contrast scale.}
  \item{adjustall}{If \code{TRUE}, adjust Bonferroni or Sidak p-values and
  confidence limits over all comparisons from the requested terms.}
}
\value{
An \code{mstats_pwcompare} report. \code{report_table()} returns pairwise
contrasts; the \code{means} component contains model margins.
}
\details{
Factor main effects, simple effects at or over other predictors, and joint
cell comparisons using a specification such as \code{a:b} are supported.
Factor covariates are balanced by default; set \code{asbalanced = FALSE} to
average over observed covariate rows. Dunnett comparisons use
the optional \code{mvtnorm} package. Confidence limits for Dunnett comparisons
can differ slightly from Stata because of numerical multivariate-t integration.
}
\examples{
fit <- regress(mtcars, mpg ~ factor(cyl))
pwcompare(fit, cyl, mcompare = "tukey")
}
