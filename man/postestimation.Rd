\name{postestimation}
\alias{predict.mstats_fit}
\alias{test_parm}
\alias{lincom}
\alias{margins}
\alias{marginsplot}
\alias{print.mstats_margins_contrast}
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
margins(fit, ..., dydx = NULL, at = NULL, atmeans = FALSE, over = NULL,
        contrast = FALSE, outcome = NULL, level = 95, asbalanced = FALSE)
marginsplot(x, ...)

\method{print}{mstats_margins_contrast}(x, ...)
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
    After \code{stintreg}, \code{"time"} gives median event time and
    \code{"xb"} gives the log-time location. After \code{stintcox},
    \code{"hr"} gives hazard ratios and \code{"xb"} gives log hazard ratios.
    These residual types are for the estimation data only.}
  \item{outcome}{Outcome category of \code{ologit} or \code{mlogit}.}
  \item{...}{For \code{test_parm}, coefficient names, a term, or equalities as
    text. For \code{margins}, variables whose levels get predictive margins.
    For \code{marginsplot}, graphical parameters.}
  \item{expression}{A linear combination of coefficients. Put backticks
    around names such as \code{`factor(cyl)6`}.}
  \item{eform}{Report the exponentiated value.}
  \item{dydx}{Variables for average marginal effects.}
  \item{at}{Named list of values at which to evaluate.}
  \item{atmeans}{Evaluate at the means of the predictors.}
  \item{asbalanced}{Balance factor covariates by averaging equally across
    their levels. Defaults to \code{FALSE} in \code{margins()}; Stata's
    \code{pwcompare} default is balanced.}
  \item{over}{Name of a variable in the model: margins are computed within
    each of its groups, as Stata's \code{over()} does.}
  \item{contrast}{Compare each level of the variables in \code{...} with the
    first, as Stata's \code{margins r.x, contrast} does, with a joint Wald
    test per variable.}
  \item{x}{For \code{marginsplot}, the result of \code{margins}.}
  \item{level}{Confidence level in percent.}
}
\details{
\code{margins} uses the delta method. It covers predictive margins, marginal
effects, reference contrasts and \code{over()}; it has no elasticities.
}
\value{A vector from \code{predict}; otherwise a report with a \code{table}.}
\examples{
fit <- logit(mtcars, am, wt, hp)
head(predict(fit))
lincom(fit, 2 * wt + hp)
test_parm(fit, "wt", "hp")
margins(fit, dydx = "wt")
fit2 <- logit(transform(mtcars, cyl = factor(cyl)), am ~ wt + cyl)
margins(fit2, cyl, contrast = TRUE)
marginsplot(margins(fit2, cyl))
}
