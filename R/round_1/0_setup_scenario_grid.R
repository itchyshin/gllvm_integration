# Environment: Cluster, interactive session
#
# March 10th, 2026
#
#
# Setup scenario grid
#
#
# There are several big challenges with the design for this simulation.
# 1. Each scenario has several candidate models.
# 2. Some models (but not all) take hours to fit. Ideally, we'd generate data and fit all 5-6 candidate models in one iteration
# 3. However, this will just be computationally unworkable.
# 4. A second ideal would be to create a long guide, 1 row per iteration and model, with an ID that links to already generated data.
# 5. however, this long guide is too big to even create (1000 x scenario x number of candidate models) and won't be syncable on github
# 
# Current plan:
# 1. Go for the long guide but save it as a bunch of pieces. 
# 2. Generate the data for each scenario at i and save with a unique path
# 3. On the cluster, load and rbindlist all of the guide pieces into a new scenario guide? which we can then use in teh cluster script?
# But how to manage chunks? Not doable...Going to try one more time to produce
#
# Option 2:
# 1. Keep guide agnostic to iteration, 1 row per scenario and candidate model combination
# 2. Iterate through and generate all data, with unique filename that can be loaded based on paste(scenario_id + i .Rds)
# 3. Make cluster script parallelizable, so we don't have to expand guide to 1000
# Parallelization on the cluster is not easy though.
#

#' [Going to do this in parallel. Can't even create full grid on the cluster]

# Set up environment ------------------------------------------------------

local <- FALSE # for how we save things

rm(list = ls())
library("data.table")
library("MASS")
library("matrixcalc")

# For adding chunks for cluster. 
dynoChunker <- function(total_len, no_per_chunk = 50){
  
  chunks <- rep(seq(1:ceiling(total_len/no_per_chunk)), 
                no_per_chunk)
  
  chunks <- chunks[1:total_len]
  #guide[, .(n = .N), by = chunk]
  
  return(chunks)
}

# Create grid of all plausible axes for model selection
d_grid <- function(max_rank = 3,
                   d_B_true,
                   d_W_true){
  max_rank <- 3
  d_B_candidates <- sort(unique(pmax(0, pmin(max_rank, c(d_B_true - 1, d_B_true, d_B_true + 1))))) #' [Make sure this is right]
  d_W_candidates <- sort(unique(pmax(0, pmin(max_rank, c(d_W_true - 1, d_W_true, d_W_true + 1)))))
  
  CJ(
    d_B = d_B_candidates,
    d_W = d_W_candidates
  )
}


# This creates formulas based on plausible number of axes
make_formula <- function(d_B, d_W) {
  fixed_part <- "value ~ 0 + trait"
  
  re_B <- if(d_B == 0) {
    "diag(0 + trait | ID)"
  } else {
    paste0("rr(0 + trait | ID, d = ", d_B, ") + diag(0 + trait | ID)")
  }
  
  re_W <- if(d_W == 0) {
    "diag(0 + trait | obs_ID)"
  } else {
    paste0("rr(0 + trait | obs_ID, d = ", d_W, ") + diag(0 + trait | obs_ID)")
  }
  
  paste(fixed_part, "+", re_B, "+", re_W)
}


# >>> Functions for extracting truth --------------------------------------


# helper function to convert covariance to correlation, with checks for positive diagonal
cov2cor_safe <- function(Sigma) {
  if (!is.matrix(Sigma)) Sigma <- as.matrix(Sigma)
  sd_vec <- sqrt(diag(Sigma))
  if (any(sd_vec <= 0) || any(!is.finite(sd_vec))) {
    stop("Cannot convert covariance matrix to correlation matrix: non-positive diagonal.")
  }
  D_inv <- diag(1 / sd_vec, nrow = length(sd_vec))
  D_inv %*% Sigma %*% D_inv
}

# the main function
get_true_corr_comm <- function(Lambda, S) {
  # ------------------------------!
  # checks
  # ------------------------------!
  if (is.null(dim(Lambda))) {
    stop("Lambda must be a matrix.")
  }
  Lambda <- as.matrix(Lambda)
  
  T_traits <- nrow(Lambda)
  
  # ------------------------------!
  # convert S to diagonal matrix
  # ------------------------------!
  if (is.vector(S) || (is.matrix(S) && any(dim(S) == 1))) {
    S <- as.numeric(S)
    if (length(S) != T_traits) {
      stop("If S is a vector, its length must equal nrow(Lambda).")
    }
    if (any(S < 0)) {
      stop("Unique variances in S must be non-negative.")
    }
    S_mat <- diag(S, nrow = T_traits)
  } else {
    S_mat <- as.matrix(S)
    if (!all(dim(S_mat) == c(T_traits, T_traits))) {
      stop("If S is a matrix, it must be nrow(Lambda) x nrow(Lambda).")
    }
    if (!isTRUE(all.equal(S_mat, diag(diag(S_mat)), tolerance = 1e-10))) {
      warning("S is not diagonal; using it as supplied.")
    }
    if (any(diag(S_mat) < 0)) {
      stop("Diagonal elements of S must be non-negative.")
    }
  }
  
  # ------------------------------!
  # shared and total covariance
  # ------------------------------!
  shared_cov <- Lambda %*% t(Lambda)
  Sigma <- shared_cov + S_mat
  
  # ------------------------------!
  # implied correlations
  # ------------------------------!
  R <- cov2cor_safe(Sigma)
  R_shared <- cov2cor_safe(shared_cov + diag(1e-12, T_traits))  # optional
  
  # ------------------------------!
  # trait-level variance decomposition
  # ------------------------------!
  shared_var <- diag(shared_cov)
  unique_var <- diag(S_mat)
  total_var  <- diag(Sigma)
  
  communality <- shared_var / total_var
  uniqueness  <- unique_var / total_var
  
  names(communality) <- rownames(Lambda)
  names(uniqueness)  <- rownames(Lambda)
  
  # ------------------------------!
  # output
  # ------------------------------!
  out <- list(
    Lambda = Lambda,
    S = S_mat,
    shared_cov = shared_cov,
    Sigma = Sigma,
    R = R,
    R_shared = R_shared,
    shared_var = shared_var,
    unique_var = unique_var,
    total_var = total_var,
    communality = communality,
    uniqueness = uniqueness
  )
  
  return(out)
}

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

# I think we should change the weights:
profile <- "moderate"
moderate_weights <- switch(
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

moderate_weights <- moderate_weights / sum(moderate_weights)


profile <- "steep"
steep_weights <- switch(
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

steep_weights <- steep_weights / sum(steep_weights)

moderate_weights
steep_weights


these#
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


# Setup a grid of scenarios----------------------------------------------------------------
#
# n individuals and repeats does not coontrol number of true axes but the *detectability* of those axes
#
#
scaffold <- CJ(n_traits = c(5, 10, 50, 100), 
                n_individuals = c(5, 10, 50, 1000),
                n_repeat_measurements = c(3, 5, 10, 100),
                trait_mean = 0,
                true_between_var = c(0.5), # This is repeatability
                true_total_var = 1,
                signal_B = c("weak", "moderate", "strong"), # These detrmine commonality
                signal_W = c("weak", "moderate", "strong"),
                profile_B = c("moderate", "steep"), #"flat", # The relative explanatory power of the different axes
                profile_W = c("moderate", "steep") #"flat", 
                ) 
scaffold
scaffold[, true_within_var := true_total_var-true_between_var]

nrow(scaffold)

# >>> Set up plausible axis options for each scenario ---------------------

# n_traits 5 = db and dw: 0, 1
# 10 = 1, 2
# 50 = 2, 3, 
# 100 = 3

axes <- rbind(CJ(n_traits = c(5, 5),
                   true_dB_axes = c(0, 1),
                 true_dW_axes = c(0, 1)),
              CJ(n_traits = c(10, 10),
                 true_dB_axes = c(1, 2),
                 true_dW_axes = c(1, 2)),
              CJ(n_traits = c(50, 50),
                 true_dB_axes = c(2, 3),
                 true_dW_axes = c(2, 3)),
              CJ(n_traits = c(100),
                 true_dB_axes = c(3),
                 true_dW_axes = c(3)))

scenarios <- merge(scaffold,
                   axes,
                   all.x = T,
                   all.y = T,
                   allow.cartesian = TRUE,
                   by = "n_traits")
scenarios

# Set signal and profile to "none" for certain axis combinations
scenarios[true_dB_axes == 0, `:=` (signal_B = "none", profile_B = "none")]
scenarios[true_dB_axes == 1, `:=` (profile_B = "none")]

scenarios[true_dW_axes == 0, `:=` (signal_W = "none", profile_W = "none")]
scenarios[true_dW_axes == 1, `:=` (profile_W = "none")]
scenarios
scenarios <- unique(scenarios)
scenarios

# >>> Assign commonality --------------------------------------------------

scenarios[, true_commonality_B := fcase(signal_B == "weak", 0.1,
                                         signal_B == "moderate", 0.5,
                                         signal_B == "strong", 0.9,
                                         signal_B == "none", 0)]


scenarios[, true_commonality_W := fcase(signal_W == "weak", 0.1,
                                         signal_W == "moderate", 0.5,
                                         signal_W == "strong", 0.9,
                                         signal_W == "none", 0)]

scenarios

# >>> Establish scenario id --------------------------------------

scenarios[, scenario_id := paste0("round1_scenario_", seq(1:.N))]

scenarios

# >>> Extract true correlations to check values ---------------------------
scenario <- scenarios[4, ]
min_uniq <- 0.2

# This is a hacky little helper function
get_truth_summaries <- function(scenario,
                                min_uniq){
  
  # B:
  if(scenario$signal_B != "none"){
    sds_B <- get_loading_sds(d = scenario$true_dB_axes, 
                             commonality = scenario$true_commonality_B,
                             level_variance = scenario$true_between_var,
                             profile = scenario$profile_B)
    B_truth_elements <- build_truth_elements(d = scenario$true_dB_axes,
                                             n_traits = scenario$n_traits,
                                             loading_sds = sds_B,
                                             var = scenario$true_between_var,
                                             min_uniqueness = min_uniq)
    B_out <- get_true_corr_comm(B_truth_elements$Lambda, diag(B_truth_elements$S))
    #
    # B_out$Lambda
    Lambda <- as.data.frame(B_out$Lambda)
    setDT(Lambda)
    names(Lambda) <- paste0("dB_", 1:ncol(Lambda))
    Lambda$id <- "id"
    Lambda <- melt(Lambda, id.vars = "id")
    mean_Lambda <- Lambda[, .(mean_Lambda = mean(abs(value))),
                          by = .(id, variable)]
    mean_Lambda <- dcast(mean_Lambda,
                         id ~ variable, value.var = "mean_Lambda")
    mean_Lambda$id <- NULL
    setnames(mean_Lambda, names(mean_Lambda), paste0(names(mean_Lambda), ".mean_Lambda"))
    scenario <- data.table(scenario, mean_Lambda)
    
    scenario[, mean_B_correlation := mean(abs(B_out$R[lower.tri(B_out$R)]))]
     #' [This is correlation, record]
    
  }
  
  if(scenario$signal_W != "none"){
    sds_W <- get_loading_sds(d = scenario$true_dW_axes, 
                             commonality = scenario$true_commonality_W,
                             level_variance = scenario$true_within_var,
                             profile = scenario$profile_W)
    W_truth_elements <- build_truth_elements(d = scenario$true_dW_axes,
                                             n_traits = scenario$n_traits,
                                             loading_sds = sds_W,
                                             var = scenario$true_within_var,
                                             min_uniqueness = 0.2)
    W_out <- get_true_corr_comm(W_truth_elements$Lambda, diag(W_truth_elements$S))
    #
    Lambda <- as.data.frame(W_out$Lambda)
    setDT(Lambda)
    names(Lambda) <- paste0("dW_", 1:ncol(Lambda))
    Lambda$id <- "id"
    Lambda <- melt(Lambda, id.vars = "id")
    mean_Lambda <- Lambda[, .(mean_Lambda = mean(abs(value))),
                          by = .(id, variable)]
    mean_Lambda <- dcast(mean_Lambda,
                         id ~ variable, value.var = "mean_Lambda")
    mean_Lambda$id <- NULL
    setnames(mean_Lambda, names(mean_Lambda), paste0(names(mean_Lambda), ".mean_Lambda"))
    
    scenario <- data.table(scenario, mean_Lambda)
    #
    scenario[, mean_W_correlation := mean(abs(W_out$R[lower.tri(W_out$R)]))]
    
  }
  
  return(scenario)
  #
}


min_uniqueness <- 0.2
scenarios

# Too annoying to do in an lapply. For loop it is.
# scenarios.truth <- lapply(1:5,
#                           function(x) get_truth_summaries(scenarios[x, ], min_uniqueness))
scenarios.truth <- list()

#' [There was a cryptic warning that I couldn't debug. The options(warn = 2) should break loop. But warning hasn't reappeared]
assign("last.warning", NULL, envir = baseenv())
options(warn = 2) # This makes warnings error out 

# warnings <- c()
for(i in 1:nrow(scenarios)){
  # tryCatch({scenarios.truth[[i]] <- get_truth_summaries(scenarios[i, ], min_uniqueness)}, 
  #          warning=function(w) print(i))
  scenarios.truth[[i]] <- get_truth_summaries(scenarios[i, ], min_uniqueness)
  cat(i, "/", nrow(scenarios), "\r")
}
# nrow(scenarios)
warnings()
options(warn = 0) # return to default.

scenarios.truth <- rbindlist(scenarios.truth, fill = T)
scenarios.truth

scenarios.truth[is.na(dB_1.mean_Lambda) & signal_B != "none", ]
scenarios.truth[is.na(dW_1.mean_Lambda) & signal_W != "none", ]

# >>> Plots ---------------------------------------------------------------
library("ggplot2")
library("patchwork")

# First mean lambda
scenarios.truth.plot <- melt(scenarios.truth[, .(scenario_id, signal_B, signal_W, profile_B, profile_W,
                                                 dW_1.mean_Lambda, dW_2.mean_Lambda, dW_3.mean_Lambda,
                                                 dB_1.mean_Lambda, dB_2.mean_Lambda, dB_3.mean_Lambda)],
                            measure.vars = patterns("mean_Lambda"))
scenarios.truth.plot[, c("axis", "measure") := tstrsplit(variable, "[.]")]
scenarios.truth.plot[, c("type", "num") := tstrsplit(axis, "_")]
scenarios.truth.plot[, num := as.numeric(num)]

lambdaB <- ggplot(data = scenarios.truth.plot[type == "dB" & signal_B != "none"], 
       aes(x = num, y = value, group = scenario_id))+
  geom_path(lwd = .1, color = "grey50")+
  geom_point()+
  xlab("Axis")+
  ylab("Mean absolute Lambda")+
  ggtitle("B")+
  facet_grid(profile_B~signal_B)

#
lambdaW <- ggplot(data = scenarios.truth.plot[type == "dW" & signal_W != "none"], 
       aes(x = num, y = value, group = scenario_id))+
  geom_path(lwd = .1, color = "grey50")+
  geom_point()+
  xlab("Axis")+
  ylab("Mean absolute Lambda")+
  ggtitle("W")+
  facet_grid(profile_W~signal_W)

lambdaB + lambdaW

# Now mean correlation
scenarios.truth$signal_B <- factor(scenarios.truth$signal_B,
                                   levels = c("none", "weak", "moderate", "strong"))
scenarios.truth$profile_B <- factor(scenarios.truth$profile_B,
                                   levels = c("none", "moderate", "steep"))
scenarios.truth$signal_W <- factor(scenarios.truth$signal_W,
                                   levels = c("none", "weak", "moderate", "strong"))
scenarios.truth$profile_W <- factor(scenarios.truth$profile_W,
                                    levels = c("none", "moderate", "steep"))

corrB <- ggplot(data = scenarios.truth[signal_B != "none", ], 
       aes(x = signal_B, y = mean_B_correlation))+
  geom_jitter()+
  geom_boxplot()+
  ylab("Mean abs correlation")+
  ggtitle("B")+
  facet_wrap(~profile_B)

corrW <- ggplot(data = scenarios.truth[signal_W != "none", ], 
                aes(x = signal_W, y = mean_W_correlation))+
  geom_jitter()+
  geom_boxplot()+
  ylab("Mean abs correlation")+
  ggtitle("W")+
  facet_wrap(~profile_B)

corrB + corrW

# >>> Save ----------------------------------------------------------------

saveRDS(scenarios, "remote_mirrors/round_1/data/unique_scenarios/scenarios.Rds")
