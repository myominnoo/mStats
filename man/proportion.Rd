\name{proportion}
\alias{proportion}
\alias{print.mstats_proportion}
\title{Estimate Category Proportions}
\description{
Estimate the proportion of observations in each category of one or more
variables, optionally within subgroups.
}
\usage{
proportion(data, ..., by = NULL, missing = FALSE,
  citype = c("logit", "agresti", "exact", "jeffreys", "normal", "wald",
             "wilson"), level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Categorical columns selected with tidyselect syntax.}
  \item{by}{Optional column or columns defining subgroups.}
  \item{missing}{Whether missing values in selected columns form a category.}
  \item{citype}{Confidence interval method: logit (the default), Agresti-Coull,
  exact, Jeffreys, normal/Wald, or Wilson.}
  \item{level}{Confidence level as a percentage.}
}
\value{
An \code{mstats_proportion} report. Its table contains the variable, category,
subgroup, denominator, estimated proportion, standard error, and confidence
limits. Use \code{report_table()} to obtain the table.
}
\details{
The default logit interval uses a t critical value with the estimation-sample
degrees of freedom. Empty categories and boundary proportions have undefined
logit intervals. Missing subgroup values are excluded. Category values must be
discrete; numeric categories must be nonnegative integers.

Sampling weights, cluster-robust standard errors, standardization, and Stata's
postestimation commands are not implemented.
}
\examples{
d <- data.frame(rating = factor(c("fair", "good", "good", NA)),
                group = c("a", "a", "b", "b"))
proportion(d, rating, by = group, missing = TRUE)
}
