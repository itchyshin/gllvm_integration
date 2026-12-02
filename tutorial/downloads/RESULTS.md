# Empirical example results

These are reproducible ML Gaussian point fits from `analysis/SPEC.md`. They report adjusted between-individual (B) and within-period/occasion (W) covariance; they do not estimate random slopes, establish calibrated uncertainty, or support causal interpretation.

## Numerical acceptance and paired agreement

A fit is accepted only when its optimizer reports convergence, its Hessian is positive definite, and its raw maximum gradient is at most 0.01. `accepted = FALSE` retains a useful failed attempt, not a result for substantive comparison.

```text
   dataset   engine accepted optimizer_code optimizer_converged pd_hessian
 red_knots  glmmTMB     TRUE              0                TRUE       TRUE
 red_knots gllvmTMB     TRUE             NA                TRUE       TRUE
      dogs  glmmTMB     TRUE              0                TRUE       TRUE
      dogs gllvmTMB     TRUE             NA                TRUE       TRUE
 raw_max_gradient             boundary_note          selected_attempt
     0.0024415049 near-zero unique variance              glmmTMB_BFGS
     0.0007736028            near_zero_sd_B               gllvmTMB_ml
     0.0015846760                      none glmmTMB_W_dispersion_BFGS
     0.0028247532                      none             gllvmTMB_BFGS
                       run_id                          fit_md5
 20260921T182251.433916-96603 5a53708b3ad6a64d4c7cbbfbefed96da
 20260921T182251.433916-96603 0ac4750cf4dbc6914a804d7d19ea36ea
 20260921T182251.433916-96603 45195e41adcfda90dfca5789123d2c1b
 20260921T182251.433916-96603 835acb2f43f088c097d206cac470a5e3
```

```text
   dataset           glmmTMB_attempt gllvmTMB_attempt glmmTMB_logLik
 red_knots              glmmTMB_BFGS      gllvmTMB_ml      -2051.100
      dogs glmmTMB_W_dispersion_BFGS    gllvmTMB_BFGS      -3919.809
 gllvmTMB_logLik glmmTMB_objective gllvmTMB_objective
       -2051.100          2051.100           2051.100
       -3919.809          3919.809           3919.809
 max_abs_covariance_difference_B max_abs_covariance_difference_W
                    3.442847e-06                    5.552226e-06
                    1.541801e-06                    2.815594e-06
```

The main matched teaching examples are red knots and dogs. 
red_knots: objective difference 9.94e-07; maximum total-covariance differences B 3.44e-06 and W 5.55e-06.
 
dogs: objective difference 8.32e-08; maximum total-covariance differences B 1.54e-06 and W 2.82e-06.
 The dogs glmmTMB fit uses trait-specific Gaussian dispersion as the W diagonal and an `rr()` W component; this is the same marginal rank-one-plus-diagonal W covariance target as `unique = TRUE` in gllvmTMB, adopted after the observation-level diagonal representation produced a near-zero-noise numerical problem. Comparisons use B/W latent-plus-unique components and exclude gllvmTMB's separate tiny Gaussian epsilon residual; a maximum covariance difference below `1e-4` is the declared numerical agreement tolerance.

## Frozen data decisions

```text
   dataset                     item value
 red_knots           source_periods   464
 red_knots         retained_periods   464
 red_knots              individuals    58
 red_knots                occasions   464
 red_knots observed_response_values  1779
 red_knots     response_mask_sha256    NA
 red_knots               source_md5    NA
 red_knots            mass_observed   464
 red_knots             mass_missing     0
 red_knots         gizzard_observed   464
 red_knots          gizzard_missing     0
 red_knots           BMR_W_observed   387
 red_knots            BMR_W_missing    77
 red_knots     exploration_observed   464
 red_knots      exploration_missing     0
                                                           detail
                                                    knot_data.csv
   available-response analysis; no period removed for missing BMR
                                                              RNR
                                               RNR:year:replicate
                                                  all four traits
 27ad9117932f8b6728424544d8fcc73512b199863115e13e77fd7e3985077154
                                 e916833b1f80f6fb8669394988d909ce
                                               available response
                                                      not imputed
                                               available response
                                                      not imputed
                                               available response
                                                      not imputed
                                               available response
                                                      not imputed
```

```text
 dataset                                          item value
    dogs                                   source_rows   900
    dogs                        retained_complete_rows   900
    dogs                                   individuals   100
    dogs                                     occasions   900
    dogs                                         years     9
    dogs                 exact_zero_score_trainability     0
    dogs                      exact_zero_score_chasing    25
    dogs                 exact_zero_score_excitability    14
    dogs exact_zero_score_attachment_attention_seeking     2
                                                                                                                                     detail
 Morris Animal Foundation modified extract; sha256=28d226dfc29dc88ceca644ba5570b32789c3df98835fabf7698be91ebd7664c1; path=dogs-modified.csv
                                                                                                                          four score traits
                                                                                                                          randomized dog_id
                                                                                                                          dog_id:study_year
                                                                                                                                0 through 8
                                                                                                                         score_trainability
                                                                                                                              score_chasing
                                                                                                                         score_excitability
                                                                                                         score_attachment_attention_seeking
```

Red knots use mass, gizzard mass, BMR, and exploration. The period key is `RNR:year:replicate`; BMR is measured separately from the exploration observation, so W is within-period covariance, not an assertion that all traits are simultaneous. Dogs use four supplied C-BARQ scores on all 900 repeated records (100 dogs by nine annual observations), with score-specific linear year trends.

## Outputs for the manuscript and tutorial

- covariance.csv: B/W total, shared, and unique covariance matrices.
- repeatability.csv: trait-level point repeatability.
- communalities.csv: shared variance divided by total variance at each tier.
- acceptance.csv: the numerical gate and selected-attempt provenance.
- engine_comparison.csv: likelihood/objective and B/W covariance agreement checks.
- *_correlation_matrix_B_upper_W_lower.png and *_repeatability.png: point-summary figures.
- fit_attempts.csv and dogs_*attempt*.csv: retained optimizer and warning history.
