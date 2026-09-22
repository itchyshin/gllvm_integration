#!/usr/bin/env Rscript

# One bounded gllvmTMB point-fit implementation check of a glmmTMB finalist.
# This compares reconstructed B/W covariance matrices, not loading signs.
args <- commandArgs(trailingOnly = TRUE)
if (!(length(args) %in% c(4L, 5L))) stop("Usage: gllvm_point_check.R grid-dir d_B d_W output-dir [nlminb|BFGS]")
grid <- args[[1L]]
d_B <- as.integer(args[[2L]])
d_W <- as.integer(args[[3L]])
out <- args[[4L]]
optimizer <- if (length(args) == 5L) args[[5L]] else "nlminb"
if (!optimizer %in% c("nlminb", "BFGS")) stop("Unknown optimizer.")
if (is.na(d_B) || is.na(d_W) || d_B < 1 || d_W < 1 || d_B > 3 || d_W > 3) {
  stop("This paired point check requires ranks 1 through 3 at both levels.")
}
dir.create(out, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages(library(gllvmTMB))
label <- sprintf("B%d_W%d", d_B, d_W)
primary <- readRDS(file.path(grid, paste0(label, ".fit.rds")))
long <- primary$fit$frame
if (nrow(long) != 12600L || !all(c("individual", "occasion", "trait",
                                    "year_in_study", "value") %in% names(long))) {
  stop("Matched primary design was not recovered.")
}
form <- stats::as.formula(sprintf(
  "value ~ 0 + trait + trait:year_in_study + latent(0 + trait | individual, d = %d, unique = TRUE) + latent(0 + trait | occasion, d = %d, unique = TRUE)",
  d_B, d_W
))
warnings <- character()
start <- Sys.time()
fit <- withCallingHandlers(
  tryCatch(gllvmTMB::gllvmTMB(
    form, data = long, trait = "trait", unit = "individual", unit_obs = "occasion",
    family = stats::gaussian(), REML = FALSE,
    control = if (optimizer == "nlminb") gllvmTMB::gllvmTMBcontrol(
      optimizer = "nlminb", n_init = 1L, init_jitter = 0,
      start_method = list(method = "indep"),
      optArgs = list(control = list(iter.max = 1500L, eval.max = 2000L))
    ) else gllvmTMB::gllvmTMBcontrol(
      optimizer = "optim", n_init = 1L, init_jitter = 0,
      start_method = list(method = "indep"),
      optArgs = list(method = "BFGS", control = list(maxit = 3000L, reltol = 1e-12))
    )
  ), error = function(e) e),
  warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }
)
seconds <- as.numeric(difftime(Sys.time(), start, units = "secs"))
receipt <- list(label = label, d_B = d_B, d_W = d_W, seconds = seconds,
                optimizer = optimizer,
                glmm_fit_md5 = unname(tools::md5sum(file.path(grid, paste0(label, ".fit.rds")))),
                input_rows = nrow(long), gllvmTMB_version = as.character(utils::packageVersion("gllvmTMB")),
                warnings = unique(warnings))
if (inherits(fit, "error")) {
  receipt$status <- "fit_error"
  receipt$error <- conditionMessage(fit)
  saveRDS(receipt, file.path(out, "receipt.rds"))
  stop(receipt$error)
}
receipt$status <- "fitted"
receipt$health <- fit$fit_health
tiers <- c(B = "unit", W = "unit_obs")
sigma <- lapply(tiers, function(level) {
  total <- gllvmTMB::extract_Sigma(fit, level = level, part = "total",
                                  link_residual = "none")$Sigma
  shared <- gllvmTMB::extract_Sigma(fit, level = level, part = "shared",
                                   link_residual = "none")$Sigma
  unique <- gllvmTMB::extract_Sigma(fit, level = level, part = "unique",
                                   link_residual = "none")$Sigma
  if (is.null(unique)) unique <- total - shared
  list(total = total, shared = shared, unique = unique)
})
traits <- base::levels(long$trait)
align <- function(x) {
  x <- as.matrix(x)
  nm <- sub("^trait", "", rownames(x))
  if (is.null(nm) || !setequal(nm, traits)) stop("gllvm covariance labels differ from primary.")
  x[match(traits, nm), match(traits, nm), drop = FALSE]
}
diffs <- do.call(rbind, lapply(names(tiers), function(tier) {
  g <- sigma[[tier]]
  p <- primary$matrices
  data.frame(tier = tier, part = c("total", "shared", "unique"),
             max_abs_difference = c(
               max(abs(align(g$total) - p[[tier]])),
               max(abs(align(g$shared) - p[[paste0(tier, "_shared")]])),
               max(abs(align(g$unique) - p[[paste0(tier, "_unique")]]))
             ))
}))
utils::write.csv(diffs, file.path(out, "covariance_differences.csv"), row.names = FALSE)
saveRDS(fit, file.path(out, "fit.rds"))
saveRDS(receipt, file.path(out, "receipt.rds"))
cat(sprintf("gllvmTMB %s point fit in %.2f sec, convergence %s, gradient %s; maximum B/W matrix difference %.6g\n",
            label, seconds, fit$fit_health$converged, fit$fit_health$max_gradient,
            max(diffs$max_abs_difference)))
