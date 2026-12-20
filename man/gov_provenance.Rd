\name{gov_provenance}
\alias{gov_provenance}
\title{Record caller-declared source provenance}
\usage{
gov_provenance(source_id, resource,
  mode = c("synthetic", "external"), observed_at = Sys.time())
}
\arguments{
  \item{source_id}{A registered source identifier.}
  \item{resource}{A credential-free resource identifier without a query string or fragment.}
  \item{mode}{Synthetic or external, as declared by the caller.}
  \item{observed_at}{A single valid POSIXt timestamp.}
}
\value{A list of class gov_provenance.}
\description{Record source, resource, date and catalogue licence metadata as caller declarations. No source is queried, and the declaration does not certify the resource or licence.}
\examples{
gov_provenance("int_worldbank", "synthetic_fixture")
}
