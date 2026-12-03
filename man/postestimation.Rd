\name{postestimation}
\alias{predict.mstats_fit}
\alias{test_parm}
\alias{lincom}
\alias{margins}
\title{After estimation}
\description{
Modelled on Stata's \code{predict}, \code{test}, \code{lincom} and
\code{margins}.
}
\usage{
\method{predict}{mstats_fit}(object, newdata = NULL, type = NULL,
        outcome = NULL, ...)
test_parm(fit, ...)
lincom(fit, expression, eform = FALSE, level = 95)
margins(fit, ..., dydx = NULL, at = NULL, atmeans = FALSE, outcome = NULL,
        level = 95)
}
\arguments{
  \item{object, fit}{A model from an mStats command.}
  \item{newdata}{New data; by default the data used for the fit.}
  \item{type}{For example \code{"xb"}, \code{"pr"}, \code{"n"},
    \code{"residuals"}, \code{"stdp"}, \code{"leverage"} or \code{"cooksd"}.
    After \code{logit} and \code{logistic} also \code{"pearson"},
    \code{"deviance"}, \code{"rstandard"}, \code{"hat"}, \code{"dx2"},
    \code{"ddeviance"}, \code{"dbeta"} and \code{"number"} (covariate
    pattern), computed per covariate pattern; after \code{poisson_reg} and
    \code{glm_reg}, \code{"pearson"} and \code{"deviance"}; after
    \code{stcox}, \code{"csnell"}, \code{"mgale"} and \code{"schoenfeld"}
    (a data frame, one column per covariate, \code{NA} for censored rows).
    These residual types are for the estimation data only.}
  \item{outcome}{Outcome category of \code{ologit} or \code{mlogit}.}
  \item{...}{For \code{test_parm}, coefficient names, a term, or equalities as
    text. For \code{margins}, variables whose levels get predictive margins.}
  \item{expression}{A linear combination of coefficients. Put backticks
    around names such as \code{`factor(cyl)6`}.}
  \item{eform}{Report the exponentiated value.}
  \item{dydx}{Variables for average marginal effects.}
  \item{at}{Named list of values at which to evaluate.}
  \item{atmeans}{Evaluate at the means of the predictors.}
  \item{level}{Confidence level in percent.}
}
\details{
\code{margins} uses the delta method and covers predictive margins and marginal
effects only; it has no contrasts, elasticities or \code{over()}.
}
\value{A vector from \code{predict}; otherwise a report with a \code{table}.}
\examples{
fit <- logit(mtcars, am, wt, hp)
head(predict(fit))
lincom(fit, 2 * wt + hp)
test_parm(fit, "wt", "hp")
margins(fit, dydx = "wt")
}
