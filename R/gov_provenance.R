.gov_scalar_text <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x) ||
      !nzchar(trimws(x)))
    stop(sprintf("%s must be one non-empty string.", name), call. = FALSE)
  x
}

gov_provenance <- function(source_id, resource, mode = c("synthetic", "external"),
                           observed_at = Sys.time()) {
  mode <- match.arg(mode)
  source <- gov_source(source_id)
  resource <- .gov_scalar_text(resource, "resource")
  # Do not put URLs with credentials, queries or fragments in provenance.
  if (grepl("[?#]|://[^/]*@", resource))
    stop("Use a credential-free resource identifier without query or fragment.",
         call. = FALSE)
  if (!inherits(observed_at, "POSIXt") || length(observed_at) != 1L ||
      is.na(observed_at) || !is.finite(as.numeric(observed_at)))
    stop("observed_at must be a single valid POSIXt time.", call. = FALSE)
  ans <- list(source_id = source$source_id, resource = resource, mode = mode,
              timestamp_utc = format(as.POSIXct(observed_at), tz = "UTC",
                                     format = "%Y-%m-%dT%H:%M:%SZ"),
              organization = source$organization,
              license_summary = source$license_summary,
              terms_url = source$terms_url,
              license_review = source$license_review,
              evidence = "CALLER_DECLARATION_NOT_REMOTE_VERIFICATION")
  class(ans) <- "gov_provenance"
  ans
}

gov_audit_json <- function(x, pretty = TRUE) {
  if (!is.logical(pretty) || length(pretty) != 1L || is.na(pretty))
    stop("pretty must be TRUE or FALSE.", call. = FALSE)
  payload <- if (inherits(x, "gov_validation")) {
    list(kind = "structural_validation", ok = x$ok, keys = x$keys,
         checks = x$checks, counts = x$counts,
         missing_columns = x$missing_columns)
  } else if (inherits(x, "gov_integration")) {
    list(kind = "one_to_one_integration", audit = x$audit)
  } else if (inherits(x, "gov_provenance")) {
    # Explicit allowlist; no arbitrary payload, data or credentials.
    list(kind = "declared_provenance", source_id = x$source_id,
         resource = x$resource, mode = x$mode, timestamp_utc = x$timestamp_utc,
         organization = x$organization, license_summary = x$license_summary,
         license_review = x$license_review, terms_url = x$terms_url,
         evidence = x$evidence)
  } else if (inherits(x, "gov_harmonization")) {
    list(kind = "territorial_harmonization", audit = x$audit)
  } else if (inherits(x, "gov_download")) {
    list(kind = "bounded_remote_retrieval", source_id = x$source_id,
         status = x$status, diagnostics = x$diagnostics,
         requests = x$requests, provenance = x$provenance)
  } else if (inherits(x, "gov_quality_audit")) {
    list(kind = "rule_based_quality_audit", audit = x$audit,
         checks = x$checks, profile = x$profile)
  } else stop("Unsupported audit object.", call. = FALSE)
  as.character(jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = pretty,
                                na = "null", dataframe = "rows", null = "null"))
}

gov_runtime <- function() {
  local <- curl::curl_version()
  list(package_version = as.character(utils::packageVersion("GovDataR")),
       R_version = paste(R.version$major, R.version$minor, sep = "."),
       curl_package = as.character(utils::packageVersion("curl")),
       libcurl = local$version,
       jsonlite = as.character(utils::packageVersion("jsonlite")),
       adapters_enabled = sum(gov_sources()$network_enabled),
       network_performed = FALSE)
}
