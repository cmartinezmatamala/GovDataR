.gov_cut <- function(x) {
  if (!(is.character(x) || is.numeric(x)) || is.object(x))
    stop("x must be a character or numeric vector.", call. = FALSE)
  # Explicitly reject signs, scientific notation, fractions, and non-CUT text.
  z <- trimws(as.character(x))
  ok <- !is.na(z) & grepl("^[0-9]{4,5}(\\.0+)?$", z)
  n <- suppressWarnings(as.numeric(z))
  ok <- ok & is.finite(n) & n >= 1000 & n <= 16999
  ans <- rep(NA_character_, length(z))
  ans[ok] <- sprintf("%05d", as.integer(n[ok]))
  ans
}

gov_normalize_cut <- function(x, reference = NULL) {
  ans <- .gov_cut(x)
  if (!is.null(reference)) {
    ref <- .gov_cut(reference)
    if (!length(ref) || anyNA(ref) || anyDuplicated(ref))
      stop("reference must contain unique, valid, non-missing CUTs.",
           call. = FALSE)
    ans[!is.na(ans) & !ans %in% ref] <- NA_character_
  }
  ans
}

.gov_columns <- function(x, name) {
  if (!is.character(x) || !length(x) || anyNA(x) ||
      any(!nzchar(x)) || anyDuplicated(x))
    stop(sprintf("%s must contain unique non-empty column names.", name),
         call. = FALSE)
  x
}

.gov_key_kind <- function(x) {
  if (is.factor(x) || is.matrix(x) || !is.atomic(x)) return("unsupported")
  if (inherits(x, "Date")) return("Date")
  if (inherits(x, "POSIXct")) return("POSIXct")
  if (is.object(x)) return("unsupported")
  if (is.character(x)) return("character")
  if (is.numeric(x) && !is.complex(x)) return("numeric")
  if (is.logical(x)) return("logical")
  "unsupported"
}

gov_validate <- function(data, keys, required = keys, allow_empty = FALSE) {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  keys <- .gov_columns(keys, "keys")
  required <- .gov_columns(required, "required")
  required <- union(required, keys)
  if (!is.logical(allow_empty) || length(allow_empty) != 1L ||
      is.na(allow_empty)) stop("allow_empty must be TRUE or FALSE.", call. = FALSE)

  unique_names <- !anyDuplicated(names(data)) &&
    !anyNA(names(data)) && all(nzchar(names(data)))
  missing_columns <- setdiff(required, names(data))
  structure_ok <- unique_names && !length(missing_columns)
  nr <- nrow(data)
  invalid <- duplicate <- integer()
  types_ok <- FALSE
  complete_ok <- unique_ok <- FALSE
  if (structure_ok) {
    k <- data[, keys, drop = FALSE]
    types_ok <- all(vapply(k, function(z) {
      .gov_key_kind(z) != "unsupported"
    }, logical(1)))
    if (types_ok) {
      bad <- rep(FALSE, nr)
      for (z in k) {
        miss <- is.na(z)
        if (is.character(z)) miss <- miss | !nzchar(trimws(z))
        if (is.numeric(z) || inherits(z, c("Date", "POSIXct")))
          miss <- miss | !is.finite(as.numeric(z))
        bad <- bad | miss
      }
      invalid <- which(bad)
      keep <- which(!bad)
      if (length(keep)) {
        kk <- k[keep, , drop = FALSE]
        duplicate <- keep[duplicated(kk) | duplicated(kk, fromLast = TRUE)]
      }
      complete_ok <- !length(invalid)
      unique_ok <- !length(duplicate)
    }
  }
  checks <- data.frame(
    check = c("unique_column_names", "required_columns", "nonempty_data",
              "supported_key_types", "complete_keys", "unique_keys"),
    passed = c(unique_names, !length(missing_columns), allow_empty || nr > 0L,
               types_ok, complete_ok, unique_ok),
    stringsAsFactors = FALSE
  )
  ans <- list(ok = all(checks$passed), keys = keys, required = required,
              checks = checks,
              counts = list(rows = nr, columns = ncol(data),
                            invalid_key_rows = length(invalid),
                            duplicate_key_rows = length(duplicate)),
              missing_columns = missing_columns,
              invalid_key_rows = invalid, duplicate_key_rows = duplicate)
  class(ans) <- "gov_validation"
  ans
}
