\name{specification}
\alias{linktest}
\alias{estat_ovtest}
\alias{estat_hettest}
\alias{print.mstats_ovtest}
\alias{print.mstats_hettest}
\title{Specification and heteroskedasticity tests}
\description{
Modelled on Stata's \code{linktest}, \code{estat ovtest} and
\code{estat hettest}.
}
\usage{
linktest(fit)
estat_ovtest(fit)
estat_hettest(fit, ..., rhs = FALSE,
              mtest = c("none", "bonferroni", "holm", "sidak"))

\method{print}{mstats_ovtest}(x, ...)
\method{print}{mstats_hettest}(x, ...)
}
\arguments{
  \item{fit}{A fitted model: \code{linktest} takes \code{regress},
    \code{logit}, \code{logistic}, \code{poisson_reg} and \code{nbreg};
    the \code{estat} tests take \code{regress}.}
  \item{...}{For \code{estat_hettest}, named numeric vectors (one value per
    estimation observation) to test against instead of the fitted values.
    For the print methods, ignored.}
  \item{rhs}{Test against the model's own predictors.}
  \item{mtest}{Adjustment of the p-values when each variable is tested
    separately.}
  \item{x}{A report.}
}
\details{
\code{linktest} refits the outcome on the linear prediction and its square;
a significant \code{_hatsq} suggests a misspecified model. \code{estat_ovtest}
is Ramsey's RESET test with the second to fourth powers of the fitted
values. \code{estat_hettest} is the Breusch--Pagan/Cook--Weisberg score test
under normal errors.
}
\value{\code{linktest} returns a fitted model; the others a report with
\code{stats}, and for \code{estat_hettest} with separate tests a
\code{table}.}
\examples{
fit <- regress(mtcars, mpg ~ wt + hp)
linktest(fit)
estat_ovtest(fit)
estat_hettest(fit)
estat_hettest(fit, rhs = TRUE, mtest = "bonferroni")
}
