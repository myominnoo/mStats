\name{dtable}
\alias{dtable}
\alias{print.mstats_dtable}
\title{Table of descriptive statistics (Table 1)}
\description{Modelled on Stata's \code{dtable}.}
\usage{
dtable(data, ..., factor = NULL, test = FALSE,
       continuous_test = c("regress", "kwallis"),
       factor_test = c("pearson", "fisher"),
       total = TRUE, nolabel = FALSE, digits = 3L)

\method{print}{mstats_dtable}(x, ...)
}
\arguments{
  \item{data}{A data frame. Group it by one variable, as with Stata's
    \code{by()} option, for a column per group.}
  \item{...}{Variables to describe; all when empty.}
  \item{factor}{Numeric variables to show as categories.}
  \item{test}{Add a column of p-values comparing the groups.}
  \item{continuous_test}{One-way ANOVA (\code{"regress"}) or Kruskal--Wallis
    (\code{"kwallis"}, without the correction for ties, as Stata reports it).}
  \item{factor_test}{Pearson chi-squared or Fisher's exact test.}
  \item{total}{Add a Total column.}
  \item{nolabel}{Show values, not value labels.}
  \item{digits}{Decimal places for means and SDs; percentages get one.}
  \item{x}{A report.}
}
\details{
Continuous variables show mean (SD). Factors, text, logical and labelled
variables show n (\%) of the column's non-missing values. The first row gives
each column's sample size and its share of the whole.
}
\value{A report with \code{table}, one row per variable, level and column,
and \code{tests} when \code{test = TRUE}.}
\examples{
d <- transform(mtcars, cyl = factor(cyl))
dtable(d, mpg, wt, cyl)
if (requireNamespace("dplyr", quietly = TRUE)) {
  d |> dplyr::group_by(am) |> dtable(mpg, wt, cyl, test = TRUE)
}
}
