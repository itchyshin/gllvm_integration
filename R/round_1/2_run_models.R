# Environment: Cluster, batch session
#
#
#

rm(list = ls())
library('data.table')
library('MASS')
library('glmmTMB')
library("doParallel") 
library("foreach") 

# Functions ------------------------------------------------------------------------
# >>> Helper functions --------------------------------------------------------

# Convert covariance matrix to a correlation matrix
cov2cor_safe <- function(Sigma) {
  if (is.null(Sigma)) return(NULL)
  if (!is.matrix(Sigma)) return(NULL)
  if (nrow(Sigma) != ncol(Sigma)) return(NULL)
  
  sd_vec <- sqrt(diag(Sigma))
  if (any(!is.finite(sd_vec)) || any(sd_vec <= 0)) return(NULL)
  
  Dinv <- diag(1 / sd_vec, nrow = length(sd_vec))
  R <- Dinv %*% Sigma %*% Dinv
  diag(R) <- 1
  
  if(!is.null(colnames(Sigma))){
    colnames(R) <- colnames(Sigma)
    rownames(R) <- colnames(Sigma)
  }
  R
}

# pDHess is indicative of overfitting
extract_pdHess <- function(fit) {
  tryCatch(
    {
      if (!is.null(fit$sdr) && !is.null(fit$sdr$pdHess)) {
        as.logical(fit$sdr$pdHess)
      } else {
        NA
      }
    },
    error = function(e) NA
  )
}

# >>> Generate data functions -----------------------------------------------------------

#' [Written by AI by Shinichi. Interpreting/reworking]
get_loading_sds <- function(
    d,
    commonality = NULL,
    level_variance = 0.5,
    profile = c("flat", "moderate", "steep", "none")
) {
  profile <- match.arg(profile)
  
  if (d == 0 || commonality == 0) return(numeric(0))
  
  total_shared_var <- level_variance * commonality
  
  # THis is for the weights per axis:
  weights <- switch(
    profile,
    flat = rep(1, d),# 1:1 variance explained by axis 1 versus 2 versus 3
    moderate = seq(from = d, to = 1, length.out = d), # see commented out explanation below
    steep = exp(seq(from = 0, to = -1.25, length.out = d)),
    none = rep(1, d) # This is 1 because d==1 
  )
  # To explain the seq() calls above. These specify the variance between axis1 : d
  # d <- 3
  # seq(from = d, to = 1, length.out = d)
  # exp(seq(from = 0, to = -1.25, length.out = d))
  weights <- weights / sum(weights)
  
  ## If loadings are N(0, sd_k^2), expected shared variance per trait
  ## from axis k is approximately sd_k^2.
  sqrt(total_shared_var * weights)
}

# get_loading_sds(d = scenarios[10812, ]$dB_axes,
#                 commonality = scenarios[10812, ]$commonality_B,
#                 level_variance = .75,#scenarios[10812, ]$between_var,
#                 profile = scenarios[10812, ]$profile_B)
# 
# get_loading_sds(d = scenarios[10812, ]$dW_axes,
#                 commonality = scenarios[10812, ]$commonality_W,
#                 level_variance = .25, #scenarios[10812, ]$within_var,
#                 profile = scenarios[10812, ]$profile_W)

#' [My understanding gets shakier here.]
#' [Lambda = ^^t. The double mountain]
#' [Commonality = ^^ / S]

# DEBUGGING:
# n_traits <- scenario$n_traits
# d <- scenario$dB_axes
# loading_sds <- get_loading_sds(d = scenario$dB_axes, 
#                                commonality = scenario$commonality_B,
#                                level_variance = scenario$between_var,
#                                profile = scenario$profile_B)
# var <- scenario$between_var
# min_uniqueness <- 0.2

build_truth_elements <- function(n_traits, 
                                 d, # number of axes. Can get from length of loadings? Nope. can't.
                                 loading_sds, # the sds produced by get_loading_sds
                                 var,
                                 min_uniqueness
){
  
  if(d == 0){
    Lambda <- matrix(0, nrow = n_traits, ncol = 0) 
    shared <- rep(0, n_traits)
    uniq <- pmax(var, min_uniqueness)
    Sigma <- diag(uniq, nrow = n_traits)
  }else{
    Lambda <- matrix(rnorm(n_traits * d), nrow = n_traits, ncol = d)
    Lambda <- sweep(Lambda, 2, loading_sds, `*`) # I don't understand this call
    
    # The shared variance implied by raw loadings..
    shared_raw <- rowSums(Lambda^2)
    
    ## rescale traitwise if shared variance exceeds available target variance
    ## this preserves direction of loadings within each trait row
    scale_row <- rep(1, n_traits)
    too_large <- shared_raw > (var - min_uniqueness)
    
    #' *If Sigma is negative, then scale so that diagonal is still 1*
    if(any(too_large)) {
      scale_row[too_large] <- sqrt((var[too_large] - min_uniqueness) / shared_raw[too_large])
      scale_row[!is.finite(scale_row)] <- 1
      Lambda <- Lambda * scale_row
    }
    
    shared <- rowSums(Lambda^2)
    
    ## extract residual uniqueness, bounded below by min_uniqueness
    uniq <- pmax((var - shared), min_uniqueness)
    
    Sigma <- Lambda %*% t(Lambda) + diag(uniq, nrow = n_traits)
  }
  
  trait_names <- paste0("trait_", seq(1:nrow(Lambda)))
  rownames(Lambda) <- trait_names
  rownames(Sigma) <- colnames(Sigma) <- trait_names
  
  S_mat <- diag(uniq, nrow = n_traits)
  rownames(S_mat) <- trait_names
  colnames(S_mat) <- trait_names
  
  list(
    Lambda = Lambda,
    shared = shared,
    uniq = uniq,
    S = S_mat,
    Sigma = Sigma,
    Sigma_cor = cov2cor_safe(Sigma)
  )
}

#
repeatability <- function(Sigma_B, Sigma_W){
  diag(Sigma_B) / (diag(Sigma_B) + diag(Sigma_W))
}


#
communality <- function(Lambda_hat, Sigma_hat) {
  if (is.null(Sigma_hat)) return(NULL)
  if (is.null(Lambda_hat) || ncol(Lambda_hat) == 0) return(rep(0, nrow(Sigma_hat)))
  rowSums(Lambda_hat^2) / diag(Sigma_hat)
}


# Generate data based on the number of axes, their relative importance, and so on
generate_data <- function(scenario, 
                          min_uniqueness = 0.2){
  # Get SDs for between & within
  sds_B <- get_loading_sds(d = scenario$true_dB_axes, 
                           commonality = scenario$true_commonality_B,
                           level_variance = scenario$true_between_var,
                           profile = scenario$profile_B)
  sds_W <- get_loading_sds(d = scenario$true_dW_axes, 
                           commonality = scenario$true_commonality_W,
                           level_variance = scenario$true_within_var,
                           profile = scenario$profile_W)
  
  #
  B_truth_elements <- build_truth_elements(d = scenario$true_dB_axes,
                                           n_traits = scenario$n_traits,
                                           loading_sds = sds_B,
                                           var = scenario$true_between_var,
                                           min_uniqueness = min_uniqueness)
  
  W_truth_elements <- build_truth_elements(d = scenario$true_dW_axes,
                                           n_traits = scenario$n_traits,
                                           loading_sds = sds_W,
                                           var = scenario$true_within_var,
                                           min_uniqueness = min_uniqueness)
  names(B_truth_elements)
  # Create dataset
  
  U <- MASS::mvrnorm(n = scenario$n_individuals, 
                     mu = rep(scenario$trait_mean, scenario$n_traits), 
                     Sigma = B_truth_elements$Sigma_cor)
  
  N_obs <- (scenario$n_individuals * scenario$n_repeat_measurements)
  E <- MASS::mvrnorm(n = N_obs, 
                     mu = rep(scenario$trait_mean, scenario$n_traits), 
                     Sigma = W_truth_elements$Sigma_cor)
  
  id_vec        <- rep(seq_len(scenario$n_individuals), 
                       each = scenario$n_repeat_measurements)
  repeat_id_vec <- rep(seq_len(scenario$n_repeat_measurements), 
                       times = scenario$n_individuals)
  obs_id_vec    <- seq_len(N_obs)
  
  U_expanded <- U[id_vec, , drop = FALSE]
  
  # I don't fuilly understand this step.
  Y <- sweep((U_expanded + E), 
             2, 
             rep(scenario$trait_mean, scenario$n_traits),
             `+`)
  nrow(Y); ncol(Y)
  ncol(U_expanded); nrow(U_expanded)
  ncol(E); nrow(E)
  
  colnames(Y) <- colnames(B_truth_elements$Sigma_cor)
  
  dat_wide <- data.table(
    ID        = factor(id_vec),
    repeat_id = repeat_id_vec,
    obs_ID    = factor(obs_id_vec),
    Y,
    check.names = FALSE
  )
  
  dat_long <- melt(dat_wide,
                   id.vars = c("ID", "repeat_id", "obs_ID"),
                   variable.name = "trait",
                   value.name = "value")
  dat_long[, repeat_id := factor(repeat_id)]
  
  return(dat_long)
  
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ ---------------------------------------

# Load scenarios -----------------------------------------------------------------------
local <- FALSE
if(local){
  setwd("remote_mirrors/round_1")
  index <- 100

}else{
  
  # class(args)
  # length(args)
  # print(args)
  
  args <- commandArgs(trailingOnly = F)
  index <- as.numeric(args[length(args)])
  print(index)
}


if(!file.exists("data/finished")) dir.create("data/finished")
if(!file.exists("models")) dir.create("models")
if(!file.exists("summaries")) dir.create("summaries")
if(!file.exists("model_diagnostics")) dir.create("model_diagnostics")
if(!file.exists("final_models")) dir.create("final_models")

print(getwd())


path <- list.files("data/to_run/", full.names = T)
head(path)

path <- path[index]
path

scenarios <- readRDS(path)
# scenarios

scenarios <- scenarios[!file.exists(model_path), ]
scenarios <- scenarios[!file.exists(model_diagnostics_path), ]

# scenarios
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ -----------------------------------------
# Simulation --------------------------------------------------------------
#
dat <- c()
grid_diagnostics <- c() # collect cpu time from proc.time() + failure rate. A quick dataset for some of the more immediate results. This is for each plausible model
fit <- c()
i <- 1

# Set up parallel:
nodeslist = unlist(strsplit(Sys.getenv("NODESLIST"), split=" "))
cl = makeCluster(nodeslist, type = "PSOCK")
registerDoParallel(cl)

# ncores = Sys.getenv("SLURM_CPUS_PER_TASK")
# 
# registerDoParallel(cores=ncores)# Shows the number of Parallel Workers to be used
# print(ncores) # this how many cores are available, and how many you have requested.
# getDoParWorkers()# you can compare with the number of actual workers

success <- foreach(i = 1:nrow(scenarios), .errorhandling = "pass", .packages = c("data.table", "glmmTMB")) %do% {
# for(i in 1:nrow(scenarios)){                  
  set.seed(scenarios[i, ]$seed)
  
  # 1. Generate data ------------------------------------------------------------------
  dat <- generate_data(scenarios[i, ], min_uniqueness = 0.2)
  
  # 2. Fit model i --------------------------------------------------------------------
  t0 <- Sys.time() # Record start time
  mem <- sum(.Internal(gc(FALSE, TRUE, TRUE))[13:14]) # A hack for memory usage
  
  fit <- try(
    glmmTMB(as.formula(scenarios[i, ]$formula),
            data = dat,
            REML = TRUE,  # since we're not changing fixed effects we can do model comparisons with REML
            dispformula = ~ 0,
            # start_method = list(method = "res", jitter.sd = 0.2),
            control = glmmTMBControl(optCtrl = list(iter.max = 1e5, eval.max = 1e5))
    ),
    silent = TRUE
  )
  #' [Will need to run the 'best' model swith REML = TRUE in a secondary round after selection of best candidate models]
  t1 <- Sys.time() # Record end time
  mem_used <- sum(.Internal(gc(FALSE, FALSE, TRUE))[13:14]) - mem # Determine MB used
  
  # Record model k information in our grid:
  grid_diagnostics <- data.table(scenarios[i, ],
                                  elapsed_seconds = t1-t0 |> as.numeric(),
                                  mem_used_MB = mem_used)
  
  # Record model success / fit stats:
  if(inherits(fit, "try-error")){
    grid_diagnostics[, `:=` (success = FALSE,
                              message = paste(as.character(fit),
                                              collapse = "; "))]
  }else{ # If the model succeeded
    #' [@Shinichi - pdHess of TRUE but glmmTMB outputted did not converge]
    
    grid_diagnostics[, `:=` (success = TRUE,
                                  AIC = AIC(fit),
                                  BIC = BIC(fit),
                                  logLik = logLik(fit) |> as.numeric(),
                                  pdHess = extract_pdHess(fit),
                                  message = "")]
  }

# 3. Save objects ---------------------------------------------------------
  saveRDS(fit, scenarios[i, ]$model_path)
  saveRDS(grid_diagnostics, scenarios[i, ]$model_diagnostics_path)
  
# 4. Reset holders (just in case) -----------------------------------------
  fit <- c()
  grid_diagnostics <- c()
  
}

# If the entire scenario finished, write a quick log file:
# writeLines("Scenario complete", unique(paste0("scenario_completion_logs/", scenarios$scenario_id, ".txt")))
file.rename(path,
            gsub("to_run", "finished", path))

# file.rename(gsub("to_run", "finished", path),
#             path
#             )
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ ----------------------------------------


# TESTING -----------------------------------------------------------------

testing <- FALSE

if(testing){
  
  dat_test <- c()
  problems <- list()
  scenarios
  
  i <- 1
  for(i in 1:nrow(scenarios)){ # across all scenarios
    
    dat_test <- try(generate_data(scenarios[i, ], min_uniqueness = 0.2))
    
    if(inherits(dat_test,  "try-error")){
      problems[[i]] <- paste(as.character(dat_test), collapse = "; ")
    }
    
    cat(i, "/", nrow(scenarios), "\r")
  }
  
  scenario <- scenarios[i, ]  
}


