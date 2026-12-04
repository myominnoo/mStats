\name{pwcompare}
\alias{pwcompare}
\alias{print.mstats_pwcompare}
\title{Pairwise Comparisons of Model Margins}
\description{
Compare margins of factor predictors from a fitted mStats model.
}
\usage{
pwcompare(fit, ..., mcompare = "noadjust", level = 95, control = NULL,
  display = "cieffects", sort = FALSE, at = NULL, over = NULL)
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
}
\value{
An \code{mstats_pwcompare} report. \code{report_table()} returns pairwise
contrasts; the \code{means} component contains model margins.
}
\details{
Factor main effects and simple effects at or over other predictors are
supported. Joint comparisons of interaction cells are not yet available.
Margins are averaged over the observed covariate rows. Dunnett comparisons use
the optional \code{mvtnorm} package. Confidence limits for Dunnett comparisons
can differ slightly from Stata because of numerical multivariate-t integration.
}
\examples{
fit <- regress(mtcars, mpg ~ factor(cyl))
pwcompare(fit, cyl, mcompare = "tukey")
}
