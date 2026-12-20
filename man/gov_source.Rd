\name{gov_source}
\alias{gov_source}
\title{Inspect one source candidate}
\usage{
gov_source(source_id)
}
\arguments{
  \item{source_id}{A single registered source identifier.}
}
\value{A one-row data frame.}
\description{Return metadata for a known source; unknown identifiers generate an error.}
\examples{
gov_source("cl_minsal_deis")
}
