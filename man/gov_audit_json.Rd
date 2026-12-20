\name{gov_audit_json}
\alias{gov_audit_json}
\title{Serialize audit metadata to JSON}
\usage{
gov_audit_json(x, pretty = TRUE)
}
\arguments{
  \item{x}{A gov_validation, gov_integration, gov_provenance, gov_download, gov_harmonization or gov_quality_audit object returned by GovDataR.}
  \item{pretty}{Whether to indent the resulting JSON.}
}
\value{A character string containing JSON.}
\description{Serialize audit metadata instead of input observations or integrated data. Do not put sensitive information in identifiers or column names.}
\examples{
gov_audit_json(gov_validate(data.frame(id = "A"), "id"))
}
