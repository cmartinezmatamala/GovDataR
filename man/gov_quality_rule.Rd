\name{gov_quality_rule}
\alias{gov_quality_rule}
\title{Define a scoped data quality rule}
\usage{
gov_quality_rule(id, type, columns, threshold = 1,
  severity = c("error", "warning"), expected_type = NULL,
  lower = NULL, upper = NULL, allowed = NULL, reference = NULL,
  reference_id = NULL, allow_missing = FALSE)
}
\arguments{
\item{id}{Unique rule identifier, without sensitive information.}
\item{type}{One of required, complete, unique_key, type, range, allowed,
reference_key, reference_coverage, presence_flag or equal_columns.}
\item{columns}{Character vector of unique column names. For presence_flag,
name the observed value then its logical flag.}
\item{threshold}{Minimum passing proportion in the interval zero to one.}
\item{severity}{Blocking error or advisory warning.}
\item{expected_type}{For type rules: character, numeric, integer, logical, Date or POSIXct.}
\item{lower,upper}{Inclusive finite numeric bounds for range rules. At least one is required.}
\item{allowed}{Unique comparable nonmissing allowed values for allowed rules.}
\item{reference}{Data frame with nonmissing unique keys for reference rules.}
\item{reference_id}{Non-sensitive identifier for the version and scope of the reference.}
\item{allow_missing}{For range, allowed and equal_columns, exclude true NA from
the evaluated denominator. Nonfinite observations do not pass.}
}
\value{A gov_quality_rule object.}
\description{Construct a rule without evaluating arbitrary user code. Thresholds
and scope are selected by the caller. Key coverage divides observed distinct
reference matches by the reference size. Uniqueness fails every member of a
duplicate group, and missing keys fail. Missing inputs and empty denominators
are not automatically approved. Structural column checks use columns as the
denominator, not rows.}
\examples{
gov_quality_rule("id", "unique_key", "id")
gov_quality_rule("count", "range", "n", lower = 0)
}
