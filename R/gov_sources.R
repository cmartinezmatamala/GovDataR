.gov_extdata <- function(filename) {
  path <- system.file("extdata", filename, package = "GovDataR")
  if (!nzchar(path) || !file.exists(path))
    stop("GovDataR catalogue file not found.", call. = FALSE)
  path
}

.gov_read_catalogue <- function(filename, required, key = "source_id") {
  x <- utils::read.csv(.gov_extdata(filename), colClasses = "character",
                      stringsAsFactors = FALSE, check.names = FALSE,
                      fileEncoding = "UTF-8", na.strings = character())
  if (!identical(names(x), required) || nrow(x) != 18L ||
      anyNA(x[[key]]) || any(!nzchar(x[[key]])) ||
      anyDuplicated(x[[key]])) {
    stop("Invalid GovDataR catalogue.", call. = FALSE)
  }
  x
}

.gov_source_id <- function(source_id) {
  if (!is.character(source_id) || length(source_id) != 1L ||
      is.na(source_id) || !nzchar(source_id))
    stop("source_id must be one non-empty character string.", call. = FALSE)
  source_id
}

gov_sources <- function(country = NULL, source_id = NULL,
                        verification_status = NULL) {
  fields <- c("source_id", "country", "organization", "topic", "reference_url",
              "access_candidate", "verification_status", "license_summary",
              "license_review", "terms_url", "decision_v1",
              "adapter_status", "network_enabled")
  x <- .gov_read_catalogue("source_registry.csv", fields)
  if (any(!x$network_enabled %in% c("TRUE", "FALSE")) ||
      any(!x$country %in% c("CHL", "INT")))
    stop("Invalid catalogue flags.", call. = FALSE)
  x$network_enabled <- x$network_enabled == "TRUE"
  if (!is.null(country)) {
    if (!is.character(country) || !length(country) || anyNA(country) ||
        any(!grepl("^[A-Za-z]{3}$", country))) {
      stop("country must contain three-letter codes, e.g. CHL or INT.",
           call. = FALSE)
    }
    x <- x[x$country %in% toupper(country), , drop = FALSE]
  }
  if (!is.null(source_id)) {
    if (!is.character(source_id) || !length(source_id) ||
        anyNA(source_id) || any(!nzchar(source_id)))
      stop("source_id must contain non-empty character strings.", call. = FALSE)
    x <- x[x$source_id %in% source_id, , drop = FALSE]
  }
  if (!is.null(verification_status)) {
    if (!is.character(verification_status) || !length(verification_status) ||
        anyNA(verification_status) || any(!nzchar(verification_status)))
      stop("verification_status must contain non-empty strings.", call. = FALSE)
    x <- x[x$verification_status %in% verification_status, , drop = FALSE]
  }
  rownames(x) <- NULL
  x
}

gov_source <- function(source_id) {
  x <- gov_sources(source_id = .gov_source_id(source_id))
  if (nrow(x) != 1L) stop("Unknown source_id.", call. = FALSE)
  x
}

gov_contracts <- function(source_id = NULL) {
  fields <- c("source_id", "transport", "unit", "planned_keys",
              "expected_fields", "contract_status", "adapter_status",
              "implementation_stage", "limitations")
  x <- .gov_read_catalogue("adapter_contracts.csv", fields)
  if (!setequal(x$source_id, gov_sources()$source_id))
    stop("Source and adapter catalogues disagree.", call. = FALSE)
  if (!is.null(source_id)) {
    ids <- gov_sources(source_id = source_id)$source_id
    x <- x[x$source_id %in% ids, , drop = FALSE]
  }
  rownames(x) <- NULL
  x
}

.gov_require_adapter <- function(source_id) {
  x <- gov_source(source_id)
  if (!isTRUE(x$network_enabled))
    stop("This source is not enabled for network access.",
         call. = FALSE)
  invisible(x)
}
