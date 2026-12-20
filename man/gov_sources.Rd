\name{gov_sources}
\alias{gov_sources}
\title{List public-data source candidates}
\usage{
gov_sources(country = NULL, source_id = NULL,
  verification_status = NULL)
}
\arguments{
  \item{country}{Optional character vector of three-letter catalogue codes (CHL or INT).}
  \item{source_id}{Optional character vector of registered source identifiers.}
  \item{verification_status}{Optional character vector of catalogue verification labels.}
}
\value{A data frame of source metadata, including logical network flags.}
\description{Query the local catalogue of candidate sources. Historical pilot observations are not assurances of current availability, legal permission or source-wide quality. No network requests are made.}
\examples{
gov_sources("CHL")
}
