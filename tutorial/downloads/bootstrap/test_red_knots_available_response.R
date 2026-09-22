#!/usr/bin/env Rscript
root <- normalizePath(getwd(), mustWork = TRUE)
status <- system2("Rscript", shQuote(file.path(root, "analysis", "01_freeze_data.R")))
if (!identical(status, 0L)) stop("The red-knot freeze script failed.", call. = FALSE)
knots <- readRDS(file.path(root, "analysis", "cache", "red_knots_analysis.rds"))
receipt <- readRDS(file.path(root, "analysis", "cache", "red_knots_response_mask.rds"))
traits <- c("mass", "gizzard", "BMR_W", "exploration")
counts <- vapply(traits, function(x) sum(!is.na(knots[[x]])), integer(1))
stopifnot(nrow(knots) == 464L, nlevels(knots$individual) == 58L,
          nlevels(knots$occasion) == 464L,
          identical(unname(counts), c(464L, 464L, 387L, 464L)),
          sum(counts) == 1779L,
          length(receipt$mask_sha256) == 1L,
          nrow(receipt$mask) == 1856L,
          all(table(receipt$mask$trait) == 464L),
          sum(!receipt$mask$observed & receipt$mask$trait == "BMR_W") == 77L,
          all(tapply(!is.na(knots$BMR_W), knots$individual, sum) > 0L))
cat("RED_KNOT_AVAILABLE_RESPONSE_PASS\n")
