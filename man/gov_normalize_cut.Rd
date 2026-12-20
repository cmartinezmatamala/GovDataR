\name{gov_normalize_cut}
\alias{gov_normalize_cut}
\title{Normalize the syntax of Chilean territorial keys}
\usage{
gov_normalize_cut(x, reference = NULL)
}
\arguments{
  \item{x}{Character or numeric vector of candidate CUT codes.}
  \item{reference}{Optional unique vector of admissible codes, supplied by the caller.}
}
\value{A character vector of five-digit codes or NA for invalid candidates.}
\description{Normalize the formatting of numeric codes in the syntactic range 01000 to 16999. Without a reference, this function does not establish that a code is a real comuna or valid at a particular date. It never repairs ambiguous territorial identifiers.}
\examples{
gov_normalize_cut(c("1101", "bad"), reference = "01101")
}
