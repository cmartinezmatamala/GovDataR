\name{gov_contracts}
\alias{gov_contracts}
\title{Inspect planned adapter contracts}
\usage{
gov_contracts(source_id = NULL)
}
\arguments{
  \item{source_id}{Optional character vector of registered source identifiers.}
}
\value{A data frame of draft contracts.}
\description{List local design contracts and known limitations. The catalogue distinguishes planned contracts from implemented restricted adapters; status reflects the latest bounded probe, not guaranteed availability.}
\examples{
gov_contracts("int_worldbank")
}
