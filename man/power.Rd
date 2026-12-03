\name{power}
\alias{power_twomeans}
\alias{power_twoproportions}
\alias{power_cox}
\alias{print.mstats_power}
\title{Power and sample size}
\description{Modelled on Stata's \code{power twomeans},
  \code{power twoproportions} and \code{power cox}. Give the sample size to
  find the power, or the power to find the smallest sample size that reaches
  it.}
\usage{
power_twomeans(mean1, mean2, sd = 1, n = NULL, power = NULL, alpha = 0.05,
               ratio = 1, sided = 2)
power_twoproportions(p1, p2, n = NULL, power = NULL, alpha = 0.05,
                     ratio = 1, sided = 2)
power_cox(hr, events = NULL, power = NULL, alpha = 0.05, p_exposed = 0.5,
          prob_event = NULL, sided = 2)

\method{print}{mstats_power}(x, ...)
}
\arguments{
  \item{mean1,mean2}{The two group means.}
  \item{sd}{The common standard deviation.}
  \item{p1,p2}{The two group proportions.}
  \item{hr}{The hazard ratio to detect.}
  \item{n}{Total sample size over both groups. Give this or \code{power}.}
  \item{events}{Number of events, for \code{power_cox}.}
  \item{power}{Target power.}
  \item{alpha}{Significance level.}
  \item{ratio}{Size of group 2 divided by size of group 1.}
  \item{sided}{1 or 2 for a one- or two-sided test.}
  \item{p_exposed}{Share of the sample in the exposed group.}
  \item{prob_event}{Probability that a subject has the event during
    follow-up; with it, \code{power_cox} also reports the total sample size.}
  \item{x}{A result object.}
  \item{...}{Not used.}
}
\details{
\code{power_twomeans} uses the exact noncentral t distribution for a
two-sample t test with equal variances. \code{power_twoproportions} uses the
normal approximation for Pearson's chi-squared test with the null variance
from the pooled proportion. \code{power_cox} uses Schoenfeld's formula: the
number of events needed depends on the hazard ratio, the share exposed and
the significance level, not on the baseline hazard. Sample sizes are whole
numbers: group 1 is rounded up, and group 2 is \code{ratio} times group 1,
rounded up.

Results match \code{power.t.test()} and \code{power.prop.test()} for the sample
size. Their power can differ in the sixth decimal because those functions
leave out the opposite tail of a two-sided test, which is kept here.
}
\value{An object with a one-row \code{table} data frame holding the inputs, the
  power, and the sample sizes (or events).}
\examples{
power_twomeans(0, 10, sd = 15, power = 0.8)
power_twomeans(0, 10, sd = 15, n = 60)
power_twoproportions(0.25, 0.15, power = 0.8)
power_cox(0.5, power = 0.8, prob_event = 0.4)
}
