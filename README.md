# GovDataR <img src="man/figures/logo.png" align="right" alt="GovDataR logo" width="150"/>

**Public-sector data integration and validation in R**

Development version 0.0.4.9000; not a CRAN release. GovDataR provides a
catalogue of 18 Chilean and international source candidates, structural key
validation, territorial-key formatting, audited one-to-one joins, provenance
and bounded remote retrieval. Six restricted adapter implementations cover
CKAN catalogue metadata, one BIDAT/RSH resource, one DEIS resource, World Bank,
Eurostat and OECD. Only adapters whose bounded live probe met its gate are
network-enabled. Check their current recorded status with `gov_adapters()`.
The remaining sources stay disabled.

## Local illustration

```r
library(GovDataR)
gov_sources("CHL")
gov_adapters()
x <- data.frame(id = c("A", "B"), value_a = c(10, 20))
y <- data.frame(id = c("B", "C"), value_b = c(7, 9))
result <- gov_join(x, y, "id")
gov_audit_json(result)
```

After reviewing applicable source and resource terms, explicitly opt in to a
bounded live request (the example is conditional on recorded enablement):

```r
if (gov_source("int_worldbank")$network_enabled) {
  r <- gov_fetch("int_worldbank",
                 params = list(country = "ESP", years = 2022:2023),
                 accept_terms = TRUE)
  gov_audit_json(r)
}
```

No request occurs when loading the package, inspecting the local catalogue or
running its synthetic tests. API availability can change. HTTP success does
not prove data quality, complete coverage, substantive validity or legal
permission. DEIS original keys failed strict validation in the preceding pilot;
no snapshot-specific correction is automatically applied by the connector.

## Reference-scoped harmonization

Supply a versioned territorial reference with columns `codigo_comuna`,
`comuna` and `codigo_region`. No reference data are bundled. Use
`gov_harmonize_cut()` for exact normalized place-name and region matching,
`gov_harmonize_deis()` for explicit strict, homologation or exploratory modes,
and `gov_fetch_deis()` only after reviewing terms and pinning an expected
snapshot MD5. The ordinary DEIS connector still reports original-source alerts.
Use `gov_integrate_chile()` for reference-scoped communal integration and
`gov_integrate_international()` with a caller-provided geographic crosswalk.
Missing values and distinct snapshot dates remain explicit. Neither a derived
validation nor a successful join certifies a source, official-reference authority,
national coverage or semantic equivalence.

## Licence and data

MIT applies to the project's own code. The logo is project identity artwork.
Data are subject to source-specific terms and attribution. The package bundles
no third-party observations. It downloads a bounded response only on explicit
request, does not persist raw source data, and records response fingerprints
in the audit metadata. Revalidate the final dependency graph and source terms
before public release.

## Rule-based quality audits

Define the scope and thresholds explicitly. A failed or unevaluable blocking
rule prevents approval. Advisory rules can produce warnings. Reference
coverage measures unique observed keys against the caller's reference, not
national or institutional completeness.

```r
d <- data.frame(id = c("A", "B"), count = c(10, 20))
rules <- list(
  gov_quality_rule("keys", "unique_key", "id"),
  gov_quality_rule("counts", "range", "count", lower = 0)
)
audit <- gov_quality_audit(d, rules, scope = "Synthetic illustration")
audit$checks
gov_audit_json(audit)
```

Use `gov_quality_export()` to create checks, a column profile, audit JSON
and file hashes without copying input observations or failing row indices.
The audit does not independently certify a provider, semantic truth,
redistribution rights or future data quality. Use nonsensitive names and
scope labels. DEIS's original-source alert remains in force.

<!-- CMM-SWH-v0.1.0 -->
## Software Heritage
[![Software Heritage](https://archive.softwareheritage.org/badge/swh:1:rev:1e60553b804ee8a0b20b842da4fa3ae91017c495/)](https://archive.softwareheritage.org/swh:1:rev:1e60553b804ee8a0b20b842da4fa3ae91017c495)
Preserved source revision: version 0.1.0.
<!-- /CMM-SWH-v0.1.0 -->
