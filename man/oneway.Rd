\name{oneway}
\alias{oneway}
\alias{anova_model}
\title{Analysis of variance}
\description{Modelled on Stata's \code{oneway} and \code{anova}.}
\usage{
oneway(data, response, factor, tabulate = FALSE, bonferroni = FALSE,
       scheffe = FALSE, sidak = FALSE)
anova_model(data, formula, continuous = NULL, sequential = FALSE)
}
\arguments{
  \item{data}{A data frame.}
  \item{response, factor}{Outcome and grouping variable.}
  \item{tabulate}{Show group summaries.}
  \item{bonferroni, scheffe, sidak}{Pairwise comparisons.}
  \item{formula}{Such as \code{y ~ a * b}. As in Stata, variables are
    categorical unless named in \code{continuous}.}
  \item{continuous}{Names of continuous covariates.}
  \item{sequential}{Sequential rather than partial sums of squares.}
}
\details{
Nested and repeated-measures designs are not supported. With empty cells,
partial sums of squares may differ from Stata's, and a warning is given.
}
\value{A report whose \code{table} is the ANOVA table.}
\examples{
oneway(PlantGrowth, weight, group, bonferroni = TRUE)
anova_model(warpbreaks, breaks ~ wool * tension)
}
