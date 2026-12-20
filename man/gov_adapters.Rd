\name{gov_adapters}
\alias{gov_adapters}
\title{Inspect implemented and enabled remote adapters}
\usage{
gov_adapters(enabled_only = FALSE)
}
\arguments{
  \item{enabled_only}{Logical; return only adapters enabled following the
  last bounded live probe.}
}
\value{A local data frame with source identifiers, documentary status, implementation and network flags, and terms URLs.}
\description{Inspect adapter scope without network access. Implemented but disabled adapters are distinguished from planned adapters. Network status is a recorded development decision, not a guarantee of present availability, substantive data quality or permission to redistribute.}
\examples{
gov_adapters()
}
