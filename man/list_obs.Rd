\name{list_obs}
\alias{list_obs}
\alias{print.mstats_list}
\title{List observations}
\description{Modelled on Stata's \code{list}.}
\usage{
list_obs(data, ..., rows = NULL, noobs = FALSE, nolabel = FALSE,
         abbreviate = 8, string = NULL, separator = 5, sum = FALSE,
         mean = FALSE, N = FALSE, max_rows = 100)

\method{print}{mstats_list}(x, ...)
}
\arguments{
  \item{data}{A data frame; may be grouped.}
  \item{...}{Variables, using \pkg{tidyselect} syntax. All when empty.}
  \item{rows}{Row numbers to list, like Stata's \code{in}.}
  \item{noobs}{Hide observation numbers.}
  \item{nolabel}{Show codes instead of value labels.}
  \item{abbreviate}{Shorten variable names to this length; 0 for none.}
  \item{string}{Cut strings to this many characters.}
  \item{separator}{Draw a line after this many rows; 0 for none.}
  \item{sum, mean, N}{Add a summary line.}
  \item{max_rows}{Most rows to print; \code{Inf} for all.}
  \item{x}{A result object.}
}
\details{To filter by a condition (Stata's \code{if}), filter the data first.}
\value{An object whose \code{data} element holds the listed rows.}
\examples{
list_obs(mtcars, mpg, wt, rows = 1:8)
list_obs(mtcars, mpg, rows = 1:3, mean = TRUE)
}
