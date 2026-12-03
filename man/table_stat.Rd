\name{table_stat}
\alias{table_stat}
\alias{print.mstats_table_stat}
\title{Table of statistics by category}
\description{Modelled on Stata's \code{table}. It gives one or more statistics
  for each category of a row variable, optionally split by a second variable
  across the columns. The name differs from \code{base::table} on purpose.}
\usage{
table_stat(data, row, var = NULL, statistic = "freq", total = TRUE,
           missing = FALSE)

\method{print}{mstats_table_stat}(x, ...)
}
\arguments{
  \item{data}{A data frame. Group it with \code{dplyr::group_by()} to put the
    last grouping variable across the columns; earlier grouping variables
    give separate panels.}
  \item{row}{The variable whose categories run down the rows.}
  \item{var}{A numeric variable to summarise. Needed for any statistic other
    than \code{freq} and \code{percent}.}
  \item{statistic}{One or more of \code{freq}, \code{percent}, and any of the
    statistics \code{tabstat} accepts, such as \code{mean}, \code{sd} or
    \code{median}.}
  \item{total}{Add a total row and, with a column variable, a total column.}
  \item{missing}{Keep missing categories.}
  \item{x}{A result object.}
  \item{...}{Not used.}
}
\value{An object with a long-format \code{table} data frame: one row per cell,
  with the category values and labels, then one column per statistic.}
\examples{
table_stat(mtcars, cyl)
table_stat(mtcars, cyl, var = mpg, statistic = c("freq", "mean", "sd"))
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(am) |>
    table_stat(cyl, var = mpg, statistic = "mean")
}
}
