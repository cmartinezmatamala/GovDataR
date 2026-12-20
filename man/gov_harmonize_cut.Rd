\name{gov_harmonize_cut}
\alias{gov_harmonize_cut}
\title{Resolve territorial keys against a versioned reference}
\usage{
gov_harmonize_cut(data, reference, reference_id,
  code = "codigo_comuna", name = "comuna", region = "codigo_region",
  mode = c("strict", "homologate", "exploratory"))
}
\arguments{
  \item{data}{Data frame with original fields.}
  \item{reference}{Caller-supplied data frame with unique codigo_comuna, comuna and codigo_region.}
  \item{reference_id}{Explicit identifier of the reference version.}
  \item{code}{Name of original commune code column.}
  \item{name}{Name of original commune name column.}
  \item{region}{Name of original region code column.}
  \item{mode}{Strict, explicit homologation or exploratory.}
}
\value{A gov_harmonization object containing unchanged input, row audit and summary audit.}
\description{Require reference membership and region consistency for original code keys. Only homologate mode may resolve a missing or malformed code through an exact normalized name and exact region with one candidate. Unknown syntactically valid codes, conflicting regions and ambiguous names are never recoded. Reference authority is not independently certified.}
\examples{
ref <- data.frame(codigo_comuna="01101", comuna="Example", codigo_region="01")
x <- data.frame(codigo_comuna=NA_character_, comuna="Example", codigo_region="01")
gov_harmonize_cut(x, ref, "synthetic", mode="homologate")$audit
}
