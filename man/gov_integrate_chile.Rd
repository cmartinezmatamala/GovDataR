\name{gov_integrate_chile}
\alias{gov_integrate_chile}
\title{Integrate reference-scoped RSH and DEIS communal aggregates}
\usage{
gov_integrate_chile(rsh, deis, reference, reference_id, rsh_period, deis_snapshot)
}
\arguments{
  \item{rsh}{Data frame with period, codigo_comuna and total_rsh.}
  \item{deis}{Data frame with codigo_comuna and n_unidades_deis.}
  \item{reference}{Versioned caller reference; optional logical en_bcn flag.}
  \item{reference_id}{Reference version identifier.}
  \item{rsh_period}{One RSH month in YYYY-MM or YYYYMM.}
  \item{deis_snapshot}{DEIS snapshot label as YYYY-MM-DD.}
}
\value{A gov_integration object containing the reference-scoped table and audit.}
\description{Join unique keys against the supplied reference. Report coverage only with respect to that reference, preserve NA for absent values, and retain the separate source periods. Do not certify national coverage or synchronous observations.}
\examples{
ref <- data.frame(codigo_comuna="01101", comuna="Example", codigo_region="01")
r <- data.frame(period="2026-09", codigo_comuna="01101", total_rsh=10)
d <- data.frame(codigo_comuna="01101", n_unidades_deis=2)
gov_integrate_chile(r, d, ref, "synthetic", "2026-09", "2026-12-15")$audit
}
