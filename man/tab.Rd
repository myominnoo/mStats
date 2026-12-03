\name{tab}
\alias{tab}
\alias{print.mstats_tab}
\title{One-way and two-way tabulation}
\description{Modelled on Stata's \code{tabulate}. Each variable gets its own
one-way table, as with Stata's \code{tab1}. For a two-way table, group the
data with \code{dplyr::group_by()} first: the tabulated variable runs down the
rows and the last grouping variable across the columns. Any earlier grouping
variables split the output into separate tables, as \code{by a: tabulate b c}
does.}
\usage{
tab(data, ..., missing = FALSE, sort = FALSE, nolabel = FALSE, row = FALSE,
    col = FALSE, cell = FALSE, expected = FALSE, nofreq = FALSE,
    chi2 = FALSE, lrchi2 = FALSE, V = FALSE, exact = FALSE)

\method{print}{mstats_tab}(x, ...)
}
\arguments{
  \item{data}{A data frame. Group it for two-way tables.}
  \item{...}{One or more variables; each gets its own table.}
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
\details{Not covered: \code{gamma}, \code{taub}, weights, \code{tab2} and
\code{tabi}.}
\value{An object with a long-format \code{table} data frame, with a
\code{variable} column naming the tabulated variable, and, for two-way tables,
a \code{stats} data frame.}
\examples{
tab(mtcars, cyl)
tab(mtcars, cyl, gear)

# two-way: am down the rows, gear across the columns
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(gear) |>
    tab(am, row = TRUE, chi2 = TRUE, exact = TRUE)
}
}
