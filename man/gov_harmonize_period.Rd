\name{gov_harmonize_period}
\alias{gov_harmonize_period}
\title{Harmonize annual and monthly period keys}
\usage{
gov_harmonize_period(x, frequency = c("year", "month"))
}
\arguments{
  \item{x}{Character or numeric vector of period keys.}
  \item{frequency}{Annual or monthly grain.}
}
\value{Character vector; invalid values become NA.}
\description{Accept exact YYYY for annual keys and YYYY-MM or YYYYMM for monthly keys. Do not collapse dates or mix frequencies.}
\examples{
gov_harmonize_period(c("202601", "2026-02", "2026-13"), "month")
}
