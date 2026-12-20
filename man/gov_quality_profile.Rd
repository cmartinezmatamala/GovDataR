\name{gov_quality_profile}
\alias{gov_quality_profile}
\title{Profile column completeness without returning values}
\usage{gov_quality_profile(data)}
\arguments{
\item{data}{Data frame or a GovDataR integration, harmonization or download
result containing tabular data.}
}
\value{A data frame with column name, storage class, row count, missing count,
observed count, distinct observed count and completeness proportion.}
\description{Treat NA, blank strings and nonfinite numeric values as missing.
Unsupported column representations and empty denominators produce unavailable
metrics. No input values are returned. Use non-sensitive column names.}
\examples{
gov_quality_profile(data.frame(id = c("A", "B"), n = c(1, NA_real_)))
}
