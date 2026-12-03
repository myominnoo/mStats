\name{epitab}
\alias{ir}
\alias{iri}
\alias{cs}
\alias{csi}
\alias{cc}
\alias{cci}
\alias{mcc}
\alias{mcci}
\alias{reri}
\title{Tables for epidemiologists}
\description{
Modelled on Stata's \code{ir}, \code{cs}, \code{cc} and \code{mcc} and their
immediate forms.
}
\usage{
ir(data, case, exposed, time, by = NULL, weight = NULL, standard = NULL,
   ird = FALSE, pool = FALSE, exact = FALSE, level = 95)
iri(a, b, n1, n0, exact = FALSE, level = 95)
cs(data, case, exposed, by = NULL, weight = NULL, or = FALSE, woolf = FALSE,
   exact = FALSE, rd = FALSE, standard = NULL, pool = FALSE, level = 95)
csi(a, b, c, d, or = FALSE, woolf = FALSE, exact = FALSE, level = 95)
cc(data, case, exposed, by = NULL, weight = NULL, woolf = FALSE,
   cornfield = FALSE, exact = FALSE, bd = FALSE, tarone = FALSE,
   standard = NULL, pool = FALSE, level = 95)
cci(a, b, c, d, woolf = FALSE, cornfield = FALSE, exact = FALSE, level = 95)
mcc(data, case_exposed, control_exposed, weight = NULL, level = 95)
mcci(a, b, c, d, level = 95)
reri(data, outcome, exposure1, exposure2)
}
\arguments{
  \item{data}{A data frame; may be grouped with \code{dplyr::group_by()}.}
  \item{case, exposed, time}{Variables: case indicator (or number of cases),
    exposure indicator (0 or not 0) and person-time.}
  \item{by}{Stratifying variables.}
  \item{weight}{A frequency-weight variable.}
  \item{a, b, c, d}{Cells: exposed cases, unexposed cases, exposed noncases,
    unexposed noncases. For \code{mcci}, matched pairs by row (case) and
    column (control).}
  \item{n1, n0}{Exposed and unexposed person-time.}
  \item{case_exposed, control_exposed}{Exposure of the case and of its
    matched control, one pair per row.}
  \item{outcome}{Binary outcome for \code{reri()}.}
  \item{exposure1, exposure2}{The two binary exposures for \code{reri()}.}
  \item{standard}{\code{"istandard"}, \code{"estandard"} or the name of a
    weight variable.}
  \item{ird, rd}{Standardize rate or risk differences instead of ratios.}
  \item{pool}{Add the directly pooled estimate.}
  \item{or}{Report odds ratios.}
  \item{woolf, cornfield}{Choose the odds-ratio interval.}
  \item{exact}{Exact p-values.}
  \item{bd, tarone}{Breslow-Day and Tarone tests of homogeneity.}
  \item{level}{Confidence level in percent.}
}
\value{
A report whose \code{table} holds estimates and limits and whose \code{stats}
holds tests.
}
\examples{
csi(7, 12, 9, 2, exact = TRUE)
cci(4, 386, 4, 1250, level = 90)
mcci(8, 8, 3, 8)
}
