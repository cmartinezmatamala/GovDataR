\name{gov_fetch_deis}
\alias{gov_fetch_deis}
\title{Explicitly retrieve and validate a pinned DEIS snapshot}
\usage{
gov_fetch_deis(reference, reference_id, expected_md5,
  mode = c("strict", "homologate", "exploratory"),
  accept_terms = FALSE, timeout = 90L)
}
\arguments{
  \item{reference}{Versioned caller-supplied territorial reference.}
  \item{reference_id}{Reference version identifier.}
  \item{expected_md5}{Lower-case 32-character MD5 of the expected downloaded CSV.}
  \item{mode}{Strict, explicit homologation or exploratory.}
  \item{accept_terms}{Explicit opt-in after source and resource terms review.}
  \item{timeout}{Per-attempt timeout, 5 to 120 seconds.}
}
\value{A gov_download object with aggregate data or NULL, row audit and retrieval metadata.}
\description{Retrieve only the existing fixed DEIS resource and verify the declared licence and expected snapshot fingerprint. A changed snapshot produces FAILED rather than applying a historical correction. This separate function does not change the original gov_fetch behaviour. No remote retrieval occurs in examples.}
\examples{
gov_adapters()
}
