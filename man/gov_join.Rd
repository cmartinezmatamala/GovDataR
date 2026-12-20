\name{gov_join}
\alias{gov_join}
\title{Integrate two data frames with audited one-to-one keys}
\usage{
gov_join(x, y, by, join = c("full", "inner", "left"))
}
\arguments{
  \item{x}{Left data frame.}
  \item{y}{Right data frame.}
  \item{by}{Character vector of key column names shared by both frames.}
  \item{join}{Join type: full, inner or left.}
}
\value{A list of class gov_integration containing data and an audit of match counts and coverage.}
\description{Require complete and unique keys of compatible types. Coverage uses original input rows as denominators and is NA for an empty input. Unmatched values remain missing. No geographical, temporal or semantic compatibility is inferred. Inputs retain left order and then unmatched right order in a full join.}
\examples{
x <- data.frame(id = c("A", "B"), a = 1:2)
y <- data.frame(id = c("B", "C"), b = 3:4)
gov_join(x, y, "id")$audit
}
