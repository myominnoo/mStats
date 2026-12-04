\name{pwmean}
\alias{pwmean}
\alias{print.mstats_pwmean}
\title{Pairwise Comparisons of Means}
\description{
Compare means across the levels of one or more grouping variables under a
common-variance assumption.
}
\usage{
pwmean(data, outcome, ..., mcompare = "noadjust", level = 95,
  control = NULL, display = "cieffects", sort = FALSE)
}
\arguments{
  \item{data}{A data frame, optionally grouped with dplyr.}
  \item{outcome}{A numeric outcome column.}
  \item{...}{One or more comparison columns selected with tidyselect syntax.}
  \item{mcompare}{Adjustment method: \code{noadjust}, \code{bonferroni},
  \code{sidak}, \code{tukey}, \code{scheffe}, \code{snk}, \code{duncan},
  or \code{dunnett}.}
  \item{level}{Confidence level as a percentage.}
  \item{control}{Optional displayed group label to use as the Dunnett
  reference group. Defaults to the first group.}
  \item{display}{Result view: \code{cieffects} (default), \code{pveffects},
  \code{effects}, \code{cimeans}, or compact-letter \code{groups}.}
  \item{sort}{If \code{TRUE}, sort means or contrasts by their displayed
  estimate.}
}
\value{
An \code{mstats_pwmean} report. \code{report_table()} returns the pairwise
contrasts; the \code{means} component contains group means and confidence
intervals.
}
\details{
Pairwise standard errors use the pooled within-group variance. Missing outcome
and grouping values are omitted. This function compares raw means; adjusted
estimated marginal means after a regression model are outside its scope.
}
\examples{
pwmean(PlantGrowth, weight, group, mcompare = "tukey")
pwmean(PlantGrowth, weight, group, mcompare = "dunnett", control = "ctrl")
pwmean(PlantGrowth, weight, group, display = "groups", sort = TRUE)
}
