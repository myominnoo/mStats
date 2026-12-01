\name{merge_data}
\alias{merge_data}
\title{Merge two data frames}
\description{Modelled on Stata's \code{merge}.}
\usage{
merge_data(data, using, by, type = c("1:1", "m:1", "1:m"), keep = NULL,
           keepusing = NULL, generate = "_merge", nogenerate = FALSE,
           update = FALSE, replace = FALSE, assert = NULL, report = TRUE)
}
\arguments{
  \item{data}{The data in memory (Stata's master).}
  \item{using}{The data to merge in.}
  \item{by}{Key variables.}
  \item{type}{Which side must be unique on the keys. \code{m:m} is not
    supported.}
  \item{keep, assert}{Merge results to keep, or the only ones allowed:
    \code{"master"}, \code{"using"}, \code{"match"}, \code{"match_update"},
    \code{"match_conflict"} or 1 to 5.}
  \item{keepusing}{Variables to take from \code{using}.}
  \item{generate, nogenerate}{The merge result variable.}
  \item{update}{Fill missing values from \code{using}.}
  \item{replace}{With \code{update}, also overwrite differing values.}
  \item{report}{Print a match summary as a message.}
}
\details{Rows keep the order of \code{data}, followed by unmatched rows of
\code{using}; Stata sorts by the keys. Absent values are \code{NA}. Values of
\code{data} win on shared variables.}
\value{The merged data frame.}
\examples{
a <- data.frame(id = 1:3, x = c(5, NA, 7))
b <- data.frame(id = 2:4, x = c(6, 7, 8), y = 1:3)
merge_data(a, b, by = id)
merge_data(a, b, by = id, update = TRUE, keep = c("master", "match",
           "match_update"))
}
