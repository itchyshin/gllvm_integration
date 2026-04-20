
rm(list = ls())
library('data.table')
library('MASS')
library('glmmTMB')
library('broom.mixed')


recover_uniqueness_from_Sigma_and_Lambda <- function(Sigma_hat, Lambda_hat, trait_names) {
  if (is.null(Sigma_hat)) return(NULL)
  
  if (is.null(Lambda_hat) || ncol(Lambda_hat) == 0) {
    uniq <- diag(Sigma_hat)
  } else {
    shared_hat <- Lambda_hat %*% t(Lambda_hat)
    uniq <- diag(Sigma_hat - shared_hat)
  }
  
  ## guard against tiny negative values from numerical noise
  uniq[!is.finite(uniq)] <- NA_real_
  uniq <- pmax(uniq, 0)
  
  S_mat <- diag(uniq, nrow = length(trait_names))
  rownames(S_mat) <- trait_names
  colnames(S_mat) <- trait_names
  S_mat
}


# >>> Summary and tidy functions -----------------------------------------------------
#' [I'm tempted that the extraction phase should occur after models have been fitted and saved. Because errors within MC will mean MC needs to be rerun]
#' [Time consuming part is the fitting and selection of the best model]
summary.glmmLV <- function(fit,
                           bootstrap_CIs = FALSE){ 
  # Want repeatability
  # within_correlation
  # between_correlation
  # commonality
  
}


# Maybe a wrapper that calls summary and produces tidy tibbles or data.tables:
tidy.glmmLV <- function(fit,
                        bootstrap_CIs = FALSE){
  
}


# Test functions ----------------------------------------------------------
fit <- readRDS("models/round1_scenario_10.dB_2.dW_1.iter_518.Rds")
fit
summary(fit)
x <- tidy(fit) |> setDT()
x
View(x)
unique(x$term)
# This might be pretty good actually.
# I think we can wrap around this to make things nicer?

# Need to talk to shinichi
