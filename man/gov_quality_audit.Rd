\name{gov_quality_audit}
\alias{gov_quality_audit}
\title{Evaluate explicit data quality rules}
\usage{gov_quality_audit(data, rules, scope)}
\arguments{
\item{data}{Data frame or eligible GovDataR result containing tabular data.}
\item{rules}{Nonempty list of gov_quality_rule objects with unique identifiers.}
\item{scope}{Non-sensitive caller-declared description of the data and scope.}
}
\value{A gov_quality_audit object with checks, profile, decision metadata and
in-memory nonpassing indices. Indices for reference coverage refer to the
reference rows; other row rules refer to input rows. Structural column checks
do not return indices.}
\description{Evaluate passed counts and denominators against defined thresholds.
All blocking rules must pass for approval within the scope. Warnings are
reported separately. No blocking rules means no approval decision. Empty
evaluated denominators and incompatible types are not evaluated. A rule
definition fingerprint identifies serialized settings, including reference
keys and allowed values, without exporting those values. The fingerprint
is not a certificate of authenticity. Approval does not certify the provider.}
\examples{
d <- data.frame(id = c("A", "B"), n = c(1, 2))
gov_quality_audit(d, list(gov_quality_rule("keys", "unique_key", "id")),
                  scope = "Synthetic")
}
