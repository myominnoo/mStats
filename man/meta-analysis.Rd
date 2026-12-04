\name{meta-analysis}
\alias{meta_set}
\alias{meta_esize}
\alias{meta_summarize}
\alias{meta_forestplot}
\alias{meta_funnelplot}
\alias{meta_regress}
\alias{meta_bias}
\alias{meta_trimfill}
\alias{meta_update}
\alias{meta_query}
\alias{meta_subgroup}
\alias{print.mstats_meta_settings}
\alias{print.mstats_meta_data}
\alias{print.mstats_meta_summary}
\title{Prepare effect sizes for meta-analysis}
\description{
Create a study-level effect-size data set from estimates and standard errors,
or calculate effects from two-group binary or continuous summary data.
}
\usage{
meta_set(data, yi, sei, study = NULL, measure = "GEN", scale = NULL,
  effect_label = NULL, level = 95)

meta_esize(data, measure = c("RR", "OR", "RD", "MD", "SMD"),
  study = NULL, event1 = NULL, n1 = NULL, event0 = NULL, n0 = NULL,
  mean1 = NULL, sd1 = NULL, mean0 = NULL, sd0 = NULL,
  correction = 0.5, level = 95)

meta_summarize(x, model = NULL, method = NULL, level = NULL,
  prediction = FALSE)

meta_forestplot(x, model = NULL, method = NULL, level = NULL,
  prediction = FALSE,
  exponentiate = FALSE, show_overall = TRUE)

meta_funnelplot(x, contours = FALSE)

meta_regress(x, formula, model = NULL, method = NULL, level = NULL)

meta_bias(x, test = c("egger", "begg"),
  model = NULL, tau_method = NULL)

meta_trimfill(x, model = NULL,
  estimator = c("L0", "R0", "Q0"), side = NULL, maxiter = 100L)

meta_update(x, model = NULL, method = NULL, level = NULL,
  effect_label = NULL)

meta_query(x)

meta_subgroup(x, subgroup, model = NULL, method = NULL, level = NULL)
}
\arguments{
  \item{data}{A data frame with one row per study.}
  \item{yi, sei}{Column names for the study effect and its standard error.}
  \item{study}{Optional column identifying each study. If omitted, rows are named Study 1, Study 2, and so on.}
  \item{measure}{Effect measure. \code{meta_set()} accepts a descriptive label; \code{meta_esize()} supports risk ratio (RR), odds ratio (OR), risk difference (RD), mean difference (MD), and standardized mean difference (SMD).}
  \item{scale}{Effect scale, either \code{"identity"} or \code{"log"}. Ratios default to the log scale.}
  \item{effect_label}{Optional display label for the effect measure.}
  \item{level}{Confidence level as a percentage, between 0 and 100.}
  \item{event1, n1, event0, n0}{Events and sample sizes for the two groups. Group 1 is the treatment/exposed group.}
  \item{mean1, sd1, mean0, sd0}{Means and standard deviations for the two groups.}
  \item{correction}{Continuity correction applied to all four cells in studies with a zero cell when calculating RR or OR. Set to zero to reject studies with zero cells.}
  \item{x}{An effect data set returned by \code{meta_set()} or \code{meta_esize()}.}
  \item{model}{Pooling model: random effects, common effect, or fixed effects. Common and fixed use inverse-variance weighting.}
  \item{method}{Between-study variance estimator for the random-effects model: restricted maximum likelihood (REML) or DerSimonian-Laird (DL).}
  \item{prediction}{Include a prediction interval when a random-effects model has at least three studies.}
  \item{exponentiate}{Exponentiate estimates and intervals for log-scale measures in the forest plot.}
  \item{show_overall}{Add the pooled estimate and confidence interval to the forest plot.}
  \item{contours}{Add 90\%, 95\%, and 99\% significance contours to the funnel plot.}
  \item{formula}{A one-sided formula specifying study-level moderators, such as \code{~ age + region}.}
  \item{subgroup}{Column defining the study subgroups.}
  \item{test}{Small-study-effect test: Egger weighted regression or Begg rank correlation.}
  \item{tau_method}{Estimator of between-study variance in the random-effects Egger meta-regression.}
  \item{estimator}{Trim-and-fill estimator of the number of missing studies, passed to \pkg{metafor}.}
  \item{side}{Optional funnel-plot side on which studies are imputed: \code{"left"} or \code{"right"}.}
  \item{maxiter}{Maximum iterations for the trim-and-fill algorithm.}
}
\details{
Missing study identifiers or incomplete effect estimates are excluded. The
returned object inherits from \code{mstats_report}; use \code{report_table()}
and \code{report_stats()} to access its components. RR and OR estimates are
stored on the log scale. Risk differences and continuous effects use the
identity scale. Double-zero or double-all-event studies are omitted for RR and
OR. The SMD estimator is Hedges' g.

These functions do not account for clustering, multi-arm dependence, or
continuity-correction sensitivity. \code{meta_summarize()} uses
inverse-variance pooling and the
normal approximation for pooled-effect confidence intervals. The Q statistic
and I-squared are based on common-effect weights. Prediction intervals use a
Student t critical value with \eqn{k-2} degrees of freedom and are unavailable
for fewer than three studies. Results remain on the declared effect scale; for
RR and OR this is the log scale. \code{meta_forestplot()} and
\code{meta_funnelplot()} return ggplot objects that can be extended with
additional layers. Their plotted data are available in the returned object's
\code{data} component. The optional \pkg{ggplot2} package is required only
when creating plots. Funnel contours are centered on the null effect and
describe two-sided significance regions; they are not a test for publication
bias.
\code{meta_regress()} fits inverse-variance weighted meta-regression. Random
effects use REML or a generalized DerSimonian-Laird moment estimator. Inference
uses normal critical values. Moderators must be complete and finite for all
included studies, and the model must have more studies than coefficients.
\code{meta_bias()} implements Egger's inverse-variance weighted regression of
study effects on their standard errors and Begg's rank correlation test of
standardized effects against sampling variances. In the random-effects Egger
test, between-study variance is re-estimated in the meta-regression that
includes standard error as a moderator. These tests can be misleading
when study effects are heterogeneous and have low power when few studies are
available. A significant result does not establish publication bias.
\code{meta_trimfill()} requires the optional \pkg{metafor} package and delegates
the rank-based trim-and-fill algorithm to it. This is a sensitivity analysis
under one selection mechanism; imputed studies are hypothetical and should not
be interpreted as recovered observations.
\code{meta_update()} returns a copy of the effect data with updated default
model, estimator, confidence level, or display label. These settings are used
when later commands omit their corresponding arguments. It does not recalculate
effects or change their scale. \code{meta_query()} returns a printable data
frame of the current settings.
\code{meta_subgroup()} pools each subgroup separately and tests the
between-subgroup difference using a common-effect Q statistic. Subgroup
analyses are observational comparisons across studies and can be confounded by
other study-level differences.
}
\value{
An \code{mstats_meta_data} report with a \code{table} containing study,
effect size (\code{yi}) and standard error (\code{sei}) columns, and a
\code{stats} summary with included and excluded study counts. For
\code{meta_summarize()}, an \code{mstats_meta_summary} report with pooled
estimates in \code{table}, model and heterogeneity statistics in \code{stats},
and per-study estimates, intervals and relative weights in \code{studies}.
The plot functions return ggplot objects.
\code{meta_regress()} returns an \code{mstats_meta_regression} report with
coefficient estimates in \code{table} and residual heterogeneity statistics
in \code{stats}. \code{meta_bias()} returns an \code{mstats_meta_bias} report
with the test result in \code{table} and \code{stats}. \code{meta_trimfill()}
returns an \code{mstats_meta_trimfill} report with an adjusted estimate and
observed/imputed study rows. \code{meta_query()} returns a settings data frame.
\code{meta_subgroup()} returns an \code{mstats_meta_subgroup} report with
group-specific estimates in \code{table} and the between-group test in
\code{stats}.
}
\examples{
studies <- data.frame(study = c("A", "B", "C"),
  event_t = c(12, 8, 15), n_t = c(100, 90, 110),
  event_c = c(20, 14, 18), n_c = c(100, 95, 105))
effects <- meta_esize(studies, "RR", study, event_t, n_t, event_c, n_c)
report_table(effects)

published <- data.frame(study = c("A", "B"), yi = c(-0.2, 0.1),
  se = c(0.08, 0.12))
meta_set(published, yi, se, study, measure = "GEN")
}
