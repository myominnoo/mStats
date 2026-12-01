\name{egen}
\alias{egen}
\title{Extensions to generate}
\description{Modelled on Stata's \code{egen}: add variables computed with
Stata's egen functions.}
\usage{
egen(data, ..., by = NULL)
}
\arguments{
  \item{data}{A data frame; \code{dplyr} groups act like \code{by}.}
  \item{...}{Named expressions, such as \code{avg = mean(x)}.}
  \item{by}{Variables defining groups.}
}
\details{
Inside \code{egen} these names have Stata's meaning and take precedence over
base R. Within group: \code{mean}, \code{median}, \code{sd}, \code{max},
\code{min}, \code{total(x, missing)}, \code{count}, \code{pctile(x, p)},
\code{iqr}, \code{skew}, \code{kurt}, \code{mode}, \code{pc(x, prop)},
\code{std(x, mean, sd)}, \code{seq(from, to, block)},
\code{rank(x, field, track, unique)}, \code{cut(x, at, icodes)},
\code{group(..., missing)} and \code{tag(..., missing)}. Row by row:
\code{rowtotal(..., missing)}, \code{rowmean}, \code{rowmedian},
\code{rowmin}, \code{rowmax}, \code{rowsd}, \code{rowfirst}, \code{rowlast},
\code{rowmiss}, \code{rownonmiss}, \code{anycount(..., values)},
\code{anymatch(..., values)} and \code{concat(..., punct)}.

\code{group} and \code{tag} number or mark combinations within each
\code{by} group. Missing values are ignored; \code{total} treats them as zero.
}
\value{\code{data} with the new variables added.}
\examples{
head(egen(mtcars, avg = mean(mpg), rk = rank(mpg), by = cyl))
head(egen(airquality, tot = rowtotal(Ozone, Solar.R)))
}
