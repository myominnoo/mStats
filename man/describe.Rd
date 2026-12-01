\name{describe}
\alias{describe}
\alias{print.mstats_describe}
\alias{as.data.frame.mstats_describe}
\title{Describe the variables in a data frame}
\description{
Modelled on Stata's \code{describe} for data in memory. Reports the number of
observations and variables, and each variable's storage type, number of value
labels and variable label.
}
\usage{
describe(data, ..., short = FALSE, simple = FALSE,
         numbers = FALSE, fullnames = FALSE)

\method{print}{mstats_describe}(x, ...)

\method{as.data.frame}{mstats_describe}(x, row.names = NULL,
              optional = FALSE, ...)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{For \code{describe}, variables to report, in the order wanted,
    using \pkg{tidyselect} syntax such as bare names, strings or
    \code{starts_with()}. All variables when empty. Otherwise ignored.}
  \item{row.names, optional}{Ignored.}
  \item{short}{Print only the number of observations and variables, and the
    dataset label.}
  \item{simple}{Print only variable names. Cannot be combined with other
    options.}
  \item{numbers}{Show each variable's position and cut names to 8 characters.
    Cannot be combined with \code{fullnames}.}
  \item{fullnames}{Keep names longer than 15 characters whole.}
  \item{x}{A result from \code{describe}.}
}
\details{
As in Stata, naming variables prints their table without the dataset header.
Storage types are those of R. A character variable is shown as \code{str}
followed by the length in bytes of its longest value. The \dQuote{Value labels}
column counts factor levels or \code{labels} attribute entries.

Not covered: \code{describe using}, \code{replace}, sort order, display
formats.

mStats is not affiliated with or endorsed by StataCorp.
}
\value{
An object of class \code{mstats_describe}: a list with the number of
observations \code{n}, the number of variables in \code{data} \code{k}, the
dataset label \code{label}, and a data frame \code{variables} with columns
\code{position}, \code{name}, \code{type}, \code{value_labels} and
\code{label}. Two further elements, \code{varlist} and \code{options}, control
printing. The \code{print} method returns \code{x} invisibly.
}
\examples{
describe(airquality)
describe(iris, Species, Sepal.Length)
describe(mtcars, short = TRUE)
describe(mtcars, simple = TRUE)

result <- describe(CO2, numbers = TRUE)
result$variables
}
