\name{stepwise}
\alias{stepwise}
\alias{print.mstats_stepwise}
\title{Stepwise model-term selection}
\description{Selects formula terms by explicit entry and removal p-value
  criteria, following Stata's \code{stepwise}. The final fitted model, selected
  terms, and selection history are returned for inspection.}
\usage{
stepwise(data, formula, pe = NULL, pr = NULL, forward = FALSE,
  lockterm1 = FALSE, lr = FALSE,
  method = c("regress", "logit", "logistic", "poisson_reg", "nbreg"),
  weight = NULL, level = 95)

\method{print}{mstats_stepwise}(x, ...)
}
\arguments{
  \item{data}{A data frame.}
  \item{formula}{A two-sided model formula. Terms are selected as groups; a
    factor term or interaction is entered or removed as a whole.}
  \item{pe}{Entry p-value threshold in (0, 1). A term enters when its test
    p-value is below this threshold.}
  \item{pr}{Removal p-value threshold in (0, 1). A term is removed when its
    test p-value is at least this threshold.}
  \item{forward}{If both criteria are supplied, start from the first locked
    term (or intercept only) and perform forward stepwise selection. Otherwise,
    selection direction follows which criteria are supplied.}
  \item{lockterm1}{Keep the first formula term in every model.}
  \item{lr}{Use likelihood-ratio tests instead of Wald tests. This option is
    unavailable for linear regression.}
  \item{method}{Model family: linear regression, logistic regression, Poisson,
    or negative binomial.}
  \item{weight}{Optional frequency-weight column.}
  \item{level}{Confidence level passed to the final model fit.}
  \item{x}{A stepwise report.}
  \item{...}{Not used.}
}
\details{
The function requires at least one explicit criterion. Supplying only \code{pe}
performs forward selection; supplying only \code{pr} performs backward
elimination. Supplying both performs backward stepwise selection by default;
set \code{forward = TRUE} to start with forward selection and allow removal.
The default term test is a joint Wald test (an F test for \code{regress}, and
chi-squared tests for likelihood models). With \code{lr = TRUE}, nested
likelihood-ratio tests are used. All candidate models use the analysis sample
of the full model. Clustered or robust variance estimates are not available.
}
\value{An \code{mstats_stepwise} report. \code{report_table()} contains the
selected terms, their p-values, degrees of freedom and locked status;
\code{fit} is the final \code{mstats_fit}; \code{history} records each entry
or removal in order.}
\examples{
set.seed(12)
d <- data.frame(x = rnorm(100), z = rnorm(100))
d$y <- 2 * d$x + rnorm(100)
selected <- stepwise(d, y ~ x + z, pe = 0.05)
selected$selected
selected$fit
}
