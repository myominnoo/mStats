\name{expandcl}
\alias{expandcl}
\title{Expand Whole Clusters}
\description{
Duplicate clusters of rows a requested number of times and create an identifier
for each resulting cluster copy.
}
\usage{
expandcl(data, times, cluster, generate = "cluster_copy")
}
\arguments{
  \item{data}{A data frame.}
  \item{times}{A numeric constant or an expression yielding one count per row.}
  \item{cluster}{One or more columns that identify clusters.}
  \item{generate}{Name of the new cluster-copy identifier column.}
}
\value{
A data frame with each cluster repeated the requested number of times and a
new integer identifier that distinguishes every copied cluster.
}
\details{
The count must be constant within each cluster and is rounded to the nearest
integer. Counts below one and missing counts are treated as one, so no original
cluster is removed. The returned rows are ordered by the order in which cluster
values first appear; rows within each copy retain their input order.
}
\examples{
d <- data.frame(cluster = c(1, 1, 2, 2), x = 1:4, copies = c(2, 2, 1, 1))
expandcl(d, copies, cluster)
}
