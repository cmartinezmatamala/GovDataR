\name{gov_validate}
\alias{gov_validate}
\title{Validate structural keys of a data frame}
\usage{
gov_validate(data, keys, required = keys, allow_empty = FALSE)
}
\arguments{
  \item{data}{A data frame.}
  \item{keys}{Unique nonempty names of key columns.}
  \item{required}{Names of required columns. Key columns are always required.}
  \item{allow_empty}{Whether an empty data frame may pass.}
}
\value{A list of class gov_validation with checks, row counts and local row indices of incomplete or duplicate keys.}
\description{Check names, required columns, nonempty input, key type, missing or nonfinite keys and key uniqueness. Character, numeric, logical, Date and POSIXct keys are supported. This does not verify substantive data accuracy.}
\examples{
gov_validate(data.frame(id = c("A", "B")), "id")
}
