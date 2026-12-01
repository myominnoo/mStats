\name{append_data}
\alias{append_data}
\title{Append data frames}
\description{Modelled on Stata's \code{append}.}
\usage{
append_data(data, ..., generate = NULL, keep = NULL, force = FALSE)
}
\arguments{
  \item{data}{The first data frame.}
  \item{...}{Data frames to add underneath.}
  \item{generate}{A new variable numbering the source: 0 for \code{data}.}
  \item{keep}{Variables to keep.}
  \item{force}{Allow differing types, setting the mismatched values to
    missing.}
}
\value{The stacked data frame.}
\examples{
append_data(mtcars[1:2, 1:3], mtcars[3:4, 2:4], generate = "source")
}
