\name{kap}
\alias{kap}
\alias{print.mstats_kap}
\title{Interrater agreement}
\description{Modelled on Stata's \code{kap} for two raters.}
\usage{
kap(data, rater1, rater2, wgt = NULL, weight = NULL, absolute = FALSE,
    tab = FALSE)

\method{print}{mstats_kap}(x, ...)
}
\arguments{
  \item{data}{A data frame with one row per subject.}
  \item{rater1, rater2}{The two raters' ratings.}
  \item{wgt}{Agreement weights: \code{"w"} (1 - |i - j| / (k - 1)),
    \code{"w2"} (1 - ((i - j) / (k - 1))^2), or a symmetric matrix with 1s on
    the diagonal, as Stata's \code{kapwgt} defines.}
  \item{weight}{Frequency weights.}
  \item{absolute}{Use the rating values themselves, not their order, for the
    weights, and include unused values between the smallest and largest.}
  \item{tab}{Show the table of ratings.}
  \item{x}{A report.}
  \item{...}{Ignored.}
}
\details{The standard error is computed under the null hypothesis of no
agreement beyond chance (Fleiss, Cohen and Everitt 1969).}
\value{A report with \code{stats} (agreement, expected agreement, kappa,
standard error, z and p) and \code{counts}.}
\examples{
d <- data.frame(a = c(1, 2, 2, 3, 3, 3, 1, 2), b = c(1, 2, 3, 3, 2, 3, 1, 1))
kap(d, a, b)
kap(d, a, b, wgt = "w", tab = TRUE)
}
