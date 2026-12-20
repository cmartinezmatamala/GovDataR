\name{gov_quality_export}
\alias{gov_quality_export}
\title{Export quality audit metadata and file hashes}
\usage{gov_quality_export(audit, directory, prefix = "gov_quality")}
\arguments{
\item{audit}{A gov_quality_audit object.}
\item{directory}{Output directory, created if necessary.}
\item{prefix}{Safe file-name prefix. Existing files are not overwritten.}
}
\value{Invisibly, a data frame of the generated file names, paths and MD5 hashes.}
\description{Write checks and profile as CSV, audit metadata as JSON and a
manifest of these files. No observations, reference values, allowed values or
nonpassing row indices are exported. This is not a disclosure-control
mechanism; select non-sensitive labels and review aggregate metadata before
sharing. MD5 identifies file changes, not authenticity.}
\examples{
d <- data.frame(id = c("X", "Y"))
a <- gov_quality_audit(d, list(gov_quality_rule("keys", "unique_key", "id")),
                       "Synthetic")
out <- tempfile()
gov_quality_export(a, out)
unlink(out, recursive = TRUE)
}
