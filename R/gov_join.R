.gov_join_tokens <- function(x, by) {
  parts <- lapply(x[, by, drop = FALSE], function(z) {
    kind <- .gov_key_kind(z)
    val <- if (kind %in% c("numeric", "Date", "POSIXct")) {
      n <- as.double(z)
      n[n == 0] <- 0
      sprintf("%.17g", n)
    } else if (kind == "character") enc2utf8(z) else as.character(z)
    paste0(nchar(val, type = "bytes"), ":", val)
  })
  if (!nrow(x)) return(character())
  Reduce(function(a, b) paste0(a, b), parts)
}

gov_join <- function(x, y, by, join = c("full", "inner", "left")) {
  join <- match.arg(join)
  by <- .gov_columns(by, "by")
  vx <- gov_validate(x, by, allow_empty = TRUE)
  vy <- gov_validate(y, by, allow_empty = TRUE)
  if (!vx$ok || !vy$ok)
    stop("Join requires complete, unique, supported keys in both inputs.",
         call. = FALSE)
  kx <- vapply(x[, by, drop = FALSE], .gov_key_kind, character(1))
  ky <- vapply(y[, by, drop = FALSE], .gov_key_kind, character(1))
  if (!identical(unname(kx), unname(ky)))
    stop("Key types differ; harmonize explicitly before joining.", call. = FALSE)
  tx <- .gov_join_tokens(x, by)
  ty <- .gov_join_tokens(y, by)
  if (anyDuplicated(tx) || anyDuplicated(ty))
    stop("Encoded join keys are not unique.", call. = FALSE)
  xy <- match(tx, ty)
  yx <- match(ty, tx)
  n_match <- sum(!is.na(xy))
  nx <- nrow(x)
  ny <- nrow(y)
  ix <- seq_len(nx)
  if (join == "inner") ix <- ix[!is.na(xy)]
  iy <- xy[ix]
  if (join == "full") {
    extra <- which(is.na(yx))
    ix <- c(ix, rep(NA_integer_, length(extra)))
    iy <- c(iy, extra)
  }
  keys <- x[ix, by, drop = FALSE]
  extra <- is.na(ix)
  if (any(extra)) for (key in by) keys[[key]][extra] <- y[[key]][iy[extra]]
  xc <- setdiff(names(x), by)
  yc <- setdiff(names(y), by)
  left <- x[ix, xc, drop = FALSE]
  right <- y[iy, yc, drop = FALSE]
  shared <- intersect(xc, yc)
  names(left)[names(left) %in% shared] <- paste0(xc[xc %in% shared], ".left")
  names(right)[names(right) %in% shared] <- paste0(yc[yc %in% shared], ".right")
  rownames(keys) <- rownames(left) <- rownames(right) <- NULL
  merged <- cbind(keys, left, right)
  expected <- switch(join, full = nx + ny - n_match,
                     inner = n_match, left = nx)
  if (nrow(merged) != expected || anyDuplicated(names(merged)) ||
      !gov_validate(merged, by, allow_empty = TRUE)$ok)
    stop("Join cardinality or output schema is inconsistent.", call. = FALSE)
  audit <- list(join = join, relationship = "one-to-one", keys = by,
                rows_left = nx, rows_right = ny, matched = n_match,
                unmatched_left = nx - n_match, unmatched_right = ny - n_match,
                rows_output = nrow(merged),
                coverage_left = if (nx) n_match / nx else NA_real_,
                coverage_right = if (ny) n_match / ny else NA_real_)
  ans <- list(data = merged, audit = audit)
  class(ans) <- "gov_integration"
  ans
}
