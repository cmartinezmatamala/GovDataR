\name{gov_integrate_international}
\alias{gov_integrate_international}
\title{Integrate World Bank population and Eurostat expenditure}
\usage{
gov_integrate_international(worldbank, eurostat, mapping)
}
\arguments{
  \item{worldbank}{World Bank response-form data frame for SP.POP.TOTL in persons.}
  \item{eurostat}{Eurostat response-form data frame for A/S13/TE/PC_GDP, including flag.}
  \item{mapping}{Explicit one-to-one crosswalk with geo and country_iso3 columns.}
}
\value{A gov_integration object with a full country-year join and coverage audit.}
\description{Validate series scope, units, annual keys and explicit geographic crosswalk. Retain population and expenditure percentage as distinct measures. Preserve missing and unmatched records; no unit conversion or causal comparison is inferred.}
\examples{
w <- data.frame(country_iso3="AAA", year=2022, indicator="SP.POP.TOTL", value=10, unit="persons")
e <- data.frame(geo="ZZ", year=2022, freq="A", unit="PC_GDP", sector="S13",
  na_item="TE", value=20, flag=NA_character_)
gov_integrate_international(w, e, data.frame(geo="ZZ", country_iso3="AAA"))$audit
}
