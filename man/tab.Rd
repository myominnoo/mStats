\name{tab}
\alias{tab}
\alias{print.mstats_tab}
\title{One-way and two-way tabulation}
\description{Modelled on Stata's \code{tabulate}.}
\usage{
tab(data, ..., missing = FALSE, sort = FALSE, nolabel = FALSE, row = FALSE,
    col = FALSE, cell = FALSE, expected = FALSE, nofreq = FALSE,
    chi2 = FALSE, lrchi2 = FALSE, V = FALSE, exact = FALSE)

\method{print}{mstats_tab}(x, ...)
}
\arguments{
  \item{data}{A data frame; may be grouped.}
  \item{...}{One or two variables.}
  \item{missing}{Treat missing values as a category.}
  \item{sort}{One-way: most frequent first.}
  \item{nolabel}{Show codes instead of value labels.}
  \item{row, col, cell}{Two-way: percentages.}
  \item{expected}{Two-way: expected frequencies.}
  \item{nofreq}{Hide frequencies.}
  \item{chi2, lrchi2}{Pearson and likelihood-ratio chi-squared tests.}
  \item{V}{Cramer's V, signed for a 2 by 2 table.}
  \item{exact}{Fisher's exact test; the one-sided value, for 2 by 2 tables, is
    the smaller tail.}
  \item{x}{A result object.}
}
\details{Not covered: \code{gamma}, \code{taub}, weights, \code{tab1},
\code{tab2} and \code{tabi}.}
\value{An object with a long-format \code{table} data frame and, for two-way
tables, a \code{stats} data frame.}
\examples{
tab(mtcars, cyl)
tab(mtcars, am, gear, row = TRUE, chi2 = TRUE, exact = TRUE)
}
