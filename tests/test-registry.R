library(GovDataR)
err <- function(x) inherits(try(force(x), silent = TRUE), "try-error")

# All catalogue operations are local.
s <- gov_sources()
stopifnot(is.data.frame(s), nrow(s) == 18L, anyDuplicated(s$source_id) == 0L,
          sum(s$country == "CHL") == 12L, sum(s$country == "INT") == 6L,
          sum(s$license_review == "DOCUMENTED") == 8L,
          all(!s$network_enabled[s$license_review == "PENDING"]),
          all(s$source_id[s$network_enabled] %in% names(GovDataR:::.gov_adapter_hosts)),
          nrow(gov_sources("ZZZ")) == 0L,
          identical(gov_sources("CHL"), gov_sources("chl")),
          nrow(gov_sources(source_id = c("cl_mdsf_bidat", "int_oecd"))) == 2L,
          err(gov_sources(123)), err(gov_source("unknown")),
          nrow(gov_source("cl_minsal_deis")) == 1L,
          grepl("ORIGINAL_FAILED", gov_source("cl_minsal_deis")$verification_status),
          nrow(gov_contracts()) == 18L, nrow(gov_contracts("cl_mdsf_bidat")) == 1L,
          err(GovDataR:::.gov_require_adapter("cl_chilecompra")))

# Synthetic inputs only; territorial keys are syntax examples, not a real dataset.
stopifnot(identical(gov_normalize_cut(c("1101", "01107", "bad", "17001", "12202")),
                    c("01101", "01107", NA_character_, NA_character_, "12202")),
          identical(gov_normalize_cut(c(1101, 1107.5)), c("01101", NA_character_)),
          identical(gov_normalize_cut(c("1101", "1107"), c("01101")),
                    c("01101", NA_character_)),
          err(gov_normalize_cut("1101", c("01101", "1101"))))

x <- data.frame(id = c("A", "B"), period = c(1L, 1L),
                left_value = c(10, 20))
y <- data.frame(id = c("B", "C"), period = c(1L, 1L),
                right_value = c(7, 9))
k <- c("id", "period")
v <- gov_validate(x, k)
stopifnot(v$ok, inherits(v, "gov_validation"),
          !gov_validate(rbind(x, x[1, ]), k)$ok,
          !gov_validate(data.frame(id = c("", "A")), "id")$ok,
          !gov_validate(data.frame(id = c(NA_character_, "A")), "id")$ok,
          !gov_validate(data.frame(id = c(Inf, 1)), "id")$ok,
          !gov_validate(x, k, required = c("id", "missing"))$ok,
          !gov_validate(x[FALSE, ], k)$ok,
          gov_validate(x[FALSE, ], k, allow_empty = TRUE)$ok,
          !gov_validate(data.frame(id = factor("A")), "id")$ok,
          err(gov_validate(x, c("id", "id"))))
full <- gov_join(x, y, k)
inner <- gov_join(x, y, k, "inner")
left <- gov_join(x, y, k, "left")
stopifnot(nrow(full$data) == 3L, full$audit$matched == 1L,
          full$audit$unmatched_left == 1L, full$audit$unmatched_right == 1L,
          full$audit$coverage_left == 0.5, full$audit$coverage_right == 0.5,
          nrow(inner$data) == 1L, nrow(left$data) == 2L,
          is.na(full$data$right_value[full$data$id == "A"]),
          is.na(full$data$left_value[full$data$id == "C"]),
          err(gov_join(rbind(x, x[1, ]), y, k)),
          err(gov_join(x, transform(y, period = as.character(period)), k)))
# Empty inputs and composite-key delimiter collisions must not create false matches.
stopifnot(nrow(gov_join(x[FALSE, ], y, k)$data) == 2L,
          nrow(gov_join(x[FALSE, ], y[FALSE, ], k)$data) == 0L,
          nrow(gov_join(x, y[FALSE, ], k, "inner")$data) == 0L,
          gov_join(data.frame(a = "A\rB", b = "C"),
                   data.frame(a = "A", b = "B\rC"), c("a", "b"))$audit$matched == 0L)
p <- gov_provenance("cl_mdsf_bidat", "synthetic_fixture",
                    observed_at = as.POSIXct("2026-01-01", tz = "UTC"))
stopifnot(p$mode == "synthetic",
          p$timestamp_utc == "2026-01-01T00:00:00Z",
          err(gov_provenance("cl_mdsf_bidat", "https://example.org/a?token=test")),
          jsonlite::validate(gov_audit_json(v)),
          jsonlite::validate(gov_audit_json(full)),
          jsonlite::validate(gov_audit_json(p)),
          !grepl("left_value", gov_audit_json(full), fixed = TRUE),
          gov_runtime()$adapters_enabled == sum(s$network_enabled), !gov_runtime()$network_performed)
cat("GOVDATAR_STAGE03_REGRESSION_OK\n")
