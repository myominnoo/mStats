\name{encode}
\alias{encode}
\alias{decode}
\title{Convert between text and labelled numbers}
\description{Modelled on Stata's \code{encode} and \code{decode}.}
\usage{
encode(data, var, generate, labels = NULL, noextend = FALSE)
decode(data, var, generate)
}
\arguments{
  \item{data}{A data frame.}
  \item{var}{One variable.}
  \item{generate}{Name of the new variable.}
  \item{labels}{Existing value labels to use.}
  \item{noextend}{Do not add values missing from \code{labels}.}
}
\details{\code{encode} numbers text in sorted (character code) order. Empty
text is missing. \code{decode} gives \code{NA} for missing or unlabelled
values.}
\value{The data frame with the new variable.}
\examples{
d <- encode(data.frame(s = c("pear", "apple", "pear")), s, generate = "n")
decode(d, n, generate = "back")
}
