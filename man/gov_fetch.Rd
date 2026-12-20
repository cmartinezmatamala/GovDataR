\name{gov_fetch}
\alias{gov_fetch}
\title{Retrieve a bounded public-source resource from its official endpoint}
\usage{
gov_fetch(source_id, params = list(), accept_terms = FALSE, timeout = 60L)
}
\arguments{
  \item{source_id}{A registered, implemented and network-enabled source ID.}
  \item{params}{Named list of source-specific parameters. No arbitrary URLs,
  credentials or personally identifying search terms should be supplied.}
  \item{accept_terms}{Explicit request opt-in after reviewing the applicable
  source and resource conditions. Defaults to FALSE.}
  \item{timeout}{Per-attempt timeout in seconds, between 5 and 120.}
}
\value{A list of class gov_download with source_id, status, data (or NULL),
diagnostics, request metadata and provenance. Failed retrieval or source-quality
alerts do not imply an approved observation set.}
\description{Perform bounded HTTPS GET requests without credentials, redirects
or persistent data caching. An explicit opt-in is required. The connector
validates the scoped response contract, not comprehensive source accuracy,
territorial membership, semantic comparability or redistribution rights.}
\details{
Implemented adapter scopes:
\itemize{
  \item cl_datosgob: CKAN catalogue page, parameters query (ASCII letters,
  digits, underscores, spaces or hyphens) and limit (1--20). No dataset download.
  \item int_worldbank: SP.POP.TOTL, country (three uppercase letters) and years
  (up to five contiguous years).
  \item int_eurostat: gov_10a_main, annual general-government total expenditure
  in percent of GDP; geo (two uppercase letters), years (up to three contiguous
  years). Eurostat geographic codes are not converted to ISO3 here.
  \item int_oecd: DSD_NAAG@DF_NAAG, the fixed annual LES1M_FD4 series scope;
  country and years (up to three contiguous years). Dimensions are retained;
  no semantic harmonization is inferred.
  \item cl_mdsf_bidat: the previously audited September 2026 RSH resource;
  no parameters, one total per commune, duplicate equal totals are not summed.
  \item cl_minsal_deis: the fixed catalogue resource of health establishments;
  no parameters. Original invalid keys, duplicates or region conflicts yield
  an alert and no data. No historical correction is automatically applied.
}
A successful structural response is not proof of national coverage. Missing
numeric observations remain missing. The CKAN licence declaration is checked
against the audited declaration before CSV acquisition; the user must review
current resource-specific terms. No real datasets are distributed with this package.
Use gov_audit_json on the returned object to serialize metadata rather than
observations. A failed network or parsing attempt returns FAILED; invalid
arguments or disabled adapters raise an error.
}
\examples{
gov_adapters(enabled_only = TRUE)
# A remote request requires explicit opt-in; not executed in examples.
\dontrun{
gov_fetch("int_worldbank",
          params = list(country = "ESP", years = 2022:2023),
          accept_terms = TRUE)
}
}
