\name{codebook}
\alias{codebook}
\alias{print.mstats_codebook}
\alias{as.data.frame.mstats_codebook}
\title{Describe the contents of variables}
\description{
Modelled on Stata's \code{codebook}. Reports each variable's type, range,
units, unique and missing values, and then summary statistics, a tabulation or
examples.
}
\usage{
codebook(data, ..., tabulate = 9, header = FALSE, compact = FALSE,
         problems = FALSE)

\method{print}{mstats_codebook}(x, ...)

\method{as.data.frame}{mstats_codebook}(x, row.names = NULL,
              optional = FALSE, ...)
}
\arguments{
  \item{data}{A data frame or tibble. Data grouped with
    \code{dplyr::group_by} is reported group by group, like Stata's
    \code{bysort}.}
  \item{...}{For \code{codebook}, variables to report, using
    \pkg{tidyselect} syntax such as bare names, strings or
    \code{starts_with()}. All variables when empty. Otherwise ignored.}
  \item{tabulate}{A variable with at most this many unique non-missing values
    is tabulated.}
  \item{header}{Also print the dataset name, label and size.}
  \item{compact}{Print one line per variable. Cannot be combined with
    \code{header} or \code{problems}.}
  \item{problems}{Print potential problems in place of the detailed report.}
  \item{x}{A result from \code{codebook}.}
  \item{row.names, optional}{Ignored.}
}
\details{
Percentiles use \code{quantile} type 2, Stata's default definition. Empty
strings count as missing, as in Stata. For a factor, values are the level
codes and labels are the level names.

Problems checked: constant or all-missing variables, incompletely
value-labelled variables, strings with leading, trailing or embedded blanks,
and non-integer dates.

To restrict observations (Stata's \code{if} and \code{in}), filter the data
first. Not covered: \code{all}, \code{notes}, \code{mv}, \code{detail},
\code{dots} and \code{languages()}.

mStats is not affiliated with or endorsed by StataCorp.
}
\value{
An object of class \code{mstats_codebook}. \code{variables} is a data frame
with one row per variable and group; \code{values} holds tabulations and
examples; \code{problems} lists potential problems. The other elements control
printing. \code{as.data.frame} returns \code{variables}.
}
\examples{
codebook(airquality, Ozone, Month)
codebook(iris, compact = TRUE)
codebook(mtcars, starts_with("d"), header = TRUE)
codebook(airquality, problems = TRUE)

result <- codebook(mtcars)
head(result$variables)
}
