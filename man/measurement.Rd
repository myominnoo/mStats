\name{alpha}
\alias{alpha}
\alias{icc}
\alias{esize}
\alias{print.mstats_alpha}
\alias{print.mstats_icc}
\alias{print.mstats_esize}
\title{Scale reliability, intraclass correlation, and standardized mean differences}
\description{Measures internal consistency, continuous-rating agreement, and a two-group standardized mean difference.}
\usage{
alpha(data, ..., standardize = FALSE, item = FALSE)

icc(data, ..., model = c("oneway", "twoway"),
    type = c("agreement", "consistency"), unit = c("single", "average"))

esize(data, outcome, by, hedges = TRUE)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Bare numeric item or rater variables. Missing records are omitted consistently across those variables.}
  \item{standardize}{For \code{alpha()}, report standardized alpha rather than raw-score alpha.}
  \item{item}{For \code{alpha()}, print item-rest correlations and alpha after dropping each item.}
  \item{model}{For \code{icc()}, \code{"oneway"} for one-way random effects or \code{"twoway"} for two-way effects.}
  \item{type}{For two-way \code{icc()}, whether rater effects count as disagreement (\code{"agreement"}) or are ignored (\code{"consistency"}).}
  \item{unit}{Report reliability for one rating or the mean of all raters.}
  \item{outcome}{A bare numeric outcome variable.}
  \item{by}{A bare two-level grouping variable.}
  \item{hedges}{Apply Hedges' small-sample correction; otherwise report Cohen's d.}
  \item{x}{A report.}
  \item{...}{Ignored.}
}
\details{
\code{alpha()} uses complete records and reports raw and standardized Cronbach's alpha.
\code{icc()} expects one row per subject and one numeric column per rater; it implements
ICC(1), ICC(2), and ICC(3) forms. \code{esize()} uses the pooled standard deviation and
a normal-approximation confidence interval.
}
\value{Each function returns an \code{mstats_report}. \code{alpha()} has \code{stats} and an item table; \code{icc()} has \code{stats}; \code{esize()} has group \code{table} and \code{stats}.}
\examples{
d <- data.frame(item1 = c(1, 2, 3, 4), item2 = c(1, 2, 4, 4),
                item3 = c(1, 3, 3, 4), group = c("A", "A", "B", "B"))
alpha(d, item1, item2, item3, item = TRUE)
icc(d, item1, item2, item3)
esize(d, item1, by = group)
}
