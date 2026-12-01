\name{labels}
\alias{label_data}
\alias{label_variable}
\alias{label_define}
\alias{label_values}
\title{Label data, variables and values}
\description{Modelled on Stata's \code{label}.}
\usage{
label_data(data, label)
label_variable(data, ...)
label_define(...)
label_values(data, ..., labels)
}
\arguments{
  \item{data}{A data frame.}
  \item{label}{The dataset label; \code{NULL} or \code{""} removes it.}
  \item{...}{For \code{label_variable}, \code{variable = "text"}. For
    \code{label_define}, \code{text = value}. For \code{label_values},
    variables.}
  \item{labels}{A set from \code{label_define}, or \code{NULL} to detach.}
}
\details{R has no registry of value labels, so keep a defined set in an object
and attach it with \code{label_values}. Labels are stored as \code{haven} and
\code{labelled} store them.}
\value{The data frame, or for \code{label_define} a named numeric vector.}
\examples{
yesno <- label_define(no = 0, yes = 1)
d <- label_values(mtcars, am, vs, labels = yesno)
d <- label_variable(d, am = "Manual transmission")
tab(d, am)
}
