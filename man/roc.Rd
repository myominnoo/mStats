\name{roc}
\alias{roctab}
\alias{roccomp}
\alias{print.mstats_roctab}
\alias{print.mstats_roccomp}
\title{Nonparametric ROC analysis}
\description{Modelled on Stata's \code{roctab} and \code{roccomp}.}
\usage{
roctab(data, reference, classifier, detail = FALSE, graph = FALSE,
       weight = NULL, level = 95)
roccomp(data, reference, ..., contrast = NULL, graph = FALSE,
        weight = NULL, level = 95)

\method{print}{mstats_roctab}(x, ...)
\method{print}{mstats_roccomp}(x, ...)
}
\arguments{
  \item{data}{A data frame.}
  \item{reference}{True status: 0 for normal, anything else for abnormal.}
  \item{classifier}{A rating or score; higher values suggest abnormal.}
  \item{...}{Two or more classification variables measured on the same
    subjects.}
  \item{detail}{Show sensitivity, specificity and likelihood ratios at each
    cutpoint.}
  \item{graph}{Draw the ROC curves.}
  \item{contrast}{A matrix (or vector) whose rows each add to zero; by
    default, all areas equal.}
  \item{weight}{Frequency weights.}
  \item{level}{Confidence level in percent.}
  \item{x}{A report.}
}
\details{The area is the Mann--Whitney statistic. Standard errors, and the
test comparing correlated areas, follow DeLong, DeLong and Clarke-Pearson
(1988).}
\value{A report: \code{stats} and the cutpoint \code{table} for
\code{roctab}; for \code{roccomp}, a \code{table} of areas, their
\code{vcov} and the test in \code{stats}.}
\examples{
d <- data.frame(y = mtcars$am, wt = -mtcars$wt, qsec = mtcars$qsec)
roctab(d, y, wt, detail = TRUE)
roccomp(d, y, wt, qsec)
}
