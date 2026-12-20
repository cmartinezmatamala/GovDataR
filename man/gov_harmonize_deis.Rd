\name{gov_harmonize_deis}
\alias{gov_harmonize_deis}
\title{Validate and aggregate original DEIS institutional keys}
\usage{
gov_harmonize_deis(data, reference, reference_id,
  mode = c("strict", "homologate", "exploratory"))
}
\arguments{
  \item{data}{Original projected fields EstablecimientoCodigo, ComunaCodigo, ComunaGlosa and RegionCodigo.}
  \item{reference}{Caller-supplied territorial reference with the three required columns.}
  \item{reference_id}{Reference version identifier.}
  \item{mode}{Strict, explicit homologation or exploratory.}
}
\value{A gov_harmonization object with aggregate data or NULL, row audit, status and summary audit.}
\description{Require unique valid institutional IDs. Strict and homologate modes return no aggregate if any row remains unresolved. Exploratory mode counts only original valid rows. A repaired derived dataset does not approve the original source.}
\examples{
ref <- data.frame(codigo_comuna="01101", comuna="Example", codigo_region="01")
x <- data.frame(EstablecimientoCodigo="1", ComunaCodigo=NA_character_,
  ComunaGlosa="Example", RegionCodigo="01")
gov_harmonize_deis(x, ref, "synthetic", "homologate")$audit
}
