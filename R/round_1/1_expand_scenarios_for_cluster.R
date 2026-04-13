# Environment: Cluster, interactive session OR local (but many files to transfer on git)
#
# April 9th, 2026
#
#
# Expand scenario grid to manage on cluster in separate threads
#
scenarios <- readRDS("remote_mirrors/round_1/data/unique_scenarios/scenarios.Rds")

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ --------------------------------------
# Create guide for model runs ---------------------------------------------

# >>> Expand to 1000 per scenario ---------------------------------------
# scenarios

scenarios.expanded <- scenarios[rep(1:nrow(scenarios), 1000), ]
scenarios.expanded[scenario_id == "scenario_round1_1", ]

scenarios.expanded[, iteration := 1:.N, by = .(scenario_id)]
scenarios.expanded
# 
scenarios.expanded[, seed := seq(1:.N)]

scenarios.expanded

# >>> Add dataset path and id ---------------------------------------------
# scenarios.expanded[, dataset_path := paste0("generated_data/", scenario_id, ".iter_", iteration, ".Rds")]
# scenarios.expanded

# >>> Expand by all grid combinations for model selection step ------------
library("pbapply")
library("parallel")
n_cores_use <- suppressWarnings(as.integer(Sys.getenv("N_CORES", "")))
if (is.na(n_cores_use) || n_cores_use <= 0) n_cores_use <- max(1L, detectCores()/2)

pbop <- pbapply::pboptions(type = "txt")

#' [This is time consuming]
scenarios.models <- pbapply::pblapply(1:nrow(scenarios),
                                      function(x){
                                        grid <- d_grid(max_rank = 3,
                                                       d_B_true = scenarios$true_dB_axes[x],
                                                       d_W_true = scenarios$true_dW_axes[x])
                                        
                                        data.table(scenarios[x, ], grid)
                                      }, cl = n_cores_use) |>  rbindlist()

scenarios.models
setnames(scenarios.models, c("d_B", "d_W"), c("model_dB", "model_dW"))
scenarios.models

scenarios.models[, model_id := paste0(scenario_id, ".dB_", model_dB, ".dW_", model_dW)]
scenarios.models

# >>> Add formula ---------------------------------------------------------
any(duplicated(scenarios.models$model_id))
# Must be FALSE

scenarios.models[, formula := make_formula(d_B = model_dB,
                                           d_W = model_dW),
                 by = .(model_id)]
scenarios.models

# >>> Merge together the i expansion with the candidate model expansion --------
scenarios.expanded.final <- merge(scenarios.expanded,
                                  scenarios.models[, .(scenario_id, model_dB, model_dW, model_id, formula)],
                                  by = "scenario_id",
                                  allow.cartesian = TRUE)

nrow(scenarios.expanded.final)
# 30 million models to fit. Oh boy.

scenarios.expanded.final[, model_id := paste0(model_id, ".iter_", iteration)]
scenarios.expanded.final

# >>> Add output paths ----------------------------------------------------
scenarios.expanded.final[, model_diagnostics_path := paste0("model_diagnostics/", model_id, ".Rds")]

# scenarios.expanded.final[, dataset_path := paste0("generated_data/", scenario_id, ".iter_", iteration, ".Rds")]
scenarios.expanded.final

length(unique(scenarios.expanded.final$dataset_path)) == length(unique(scenarios.expanded.final$scenario_id)) * 1000
# Must be TRUE

# So we have a dataset per iteration and per scenario (but not per model)


# >>> Add a chunk variable ----------------------------------------------------
# scenarios.expanded[, chunk_id := xxxx]
# But I can't figure out how to do this yet...

scenarios.expanded.final[, chunk := dynoChunker(total_len = .N, no_per_chunk = 10000)]

scenarios.expanded.final

# We can reset the chunk on each round.

# Save --------------------------------------------------------------------
scenarios.expanded.final[, summary_path := paste0("summaries/", model_id, ".Rds")]
scenarios.expanded.final[, model_path := paste0("models/", model_id, ".Rds")]

scenarios.expanded.final

setcolorder(scenarios.expanded.final, c("scenario_id", 
                                        "n_traits", "n_individuals", "n_repeat_measurements", # the 3 sample sizes
                                        "trait_mean", # mean of value of trait is 0, as if the variable were scaled
                                        "true_total_var",  "true_between_var", "true_within_var", # total variance, the variance between traits, and the variance between measurements within an individual
                                        "true_dB_axes", "true_dW_axes", # the number of axes to explain variance between traits. The number of axes to explain variance between individuals
                                        "signal_B", "signal_W", # how much variation is explained by the axes (sum across axes)
                                        "true_commonality_B", "true_commonality_W", #These are constants synonymous with signalB and signalW
                                        "profile_B", "profile_W", # the ratio of explanation across the multiple axes. E.g., PC1 explained 90% and PC2 explained 10% versus 50 and 50
                                        "model_dB", "model_dW",
                                        "model_id", "seed", #"dataset_path",
                                        "model_diagnostics_path", "model_path", "summary_path", "chunk"
                                        
))

# i think i have to save as several pieces and load and bind on cluster. Too big to save this file remotely. I wonder if we should even use a chunk or just do this scenario at a time...in parallel.
scenario_ids <- unique(scenarios$scenario_id)
n_cores_use <- suppressWarnings(as.integer(Sys.getenv("N_CORES", "")))
if (is.na(n_cores_use) || n_cores_use <= 0) n_cores_use <- max(1L, detectCores()/2)

pbop <- pbapply::pboptions(type = "txt")

# pbapply(scenario_ids, function(x) 
pbapply::pblapply(scenario_ids, 
                  function(x){
                    saveRDS(scenarios.expanded.final[scenario_id == x],
                            paste0("data/scenario_pieces/", x, ".Rds"))
                  }, cl = n_cores_use) 

# NOTES -------------------------------------------------------------------


#' [Need to decide what true d is in the beginning in order to construct matrix]
#' Start with all traits having a variance of 1 and a mu of 0

# Make repeatability 0.3 - 0.7 (start with 0.5)


# Create a variance budget (variance_all == 1) which is the sum of variance_between and variance_within 


#' [Look at Shinichi's code at gllvm_integration/scripts/sim1.R & sim2.R]
# sim2 is doing bias. These should work (written by AI)
# No bootstrapping just a single iteration


# if a combination doesn't run, then let's not keep trying
# if we set true dimensions at 3 but AIC says 2 is best, then we should report that.

# repeatability of 0.3, 0.5, 0.7
# VarB = repeatability
# VarW = 1-R
# (TotalVar = 1)

# Strength/signal = relative % explained by d1 vs d2 (steep, moderate, flat)
# Profile = Sum of % explained (moderate, weak, strong)

#' [EJL notes:]
#' d=0, no strength or profile
#' d=1, strength but no profile
#' d=2-3 then strength+profile
#' 
#' repeatability = 0.5
#' repeatability is partitioned 

# Focus on generate_truth, build_one_level, and simualte_dataset functions

