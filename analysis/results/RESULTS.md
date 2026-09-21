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
     0.0029530364 near-zero unique variance                glmmTMB_ml
     0.0008221625            near_zero_sd_B               gllvmTMB_ml
     0.0016045096                      none glmmTMB_W_dispersion_BFGS
     0.0053994563                      none             gllvmTMB_BFGS
                      run_id                          fit_md5
 20260907T222753.521558-5508 ba1473d0f4e2d243bca303f29ace535e
 20260907T222753.521558-5508 4a898905b092229fe90f78d8e51422d1
 20260907T222753.521558-5508 9a15233394adc17cce40aed758a5f42d
 20260907T222753.521558-5508 415b30c53a5b7fad46b7065aa2719a4d
```

```text
   dataset           glmmTMB_attempt gllvmTMB_attempt glmmTMB_logLik
 red_knots                glmmTMB_ml      gllvmTMB_ml      -1803.354
      dogs glmmTMB_W_dispersion_BFGS    gllvmTMB_BFGS      -3919.809
 gllvmTMB_logLik glmmTMB_objective gllvmTMB_objective
       -1803.354          1803.354           1803.354
       -3919.809          3919.809           3919.809
 max_abs_covariance_difference_B max_abs_covariance_difference_W
                    3.570746e-06                    4.479115e-06
                    3.572817e-06                    1.555085e-06
```

The main matched teaching examples are red knots and dogs. 
red_knots: objective difference 1.68e-07; maximum total-covariance differences B 3.57e-06 and W 4.48e-06.
 
dogs: objective difference 8.31e-08; maximum total-covariance differences B 3.57e-06 and W 1.56e-06.
 The dogs glmmTMB fit uses trait-specific Gaussian dispersion as the W diagonal and an `rr()` W component; this is the same marginal rank-one-plus-diagonal W covariance target as `unique = TRUE` in gllvmTMB, adopted after the observation-level diagonal representation produced a near-zero-noise numerical problem. Comparisons use B/W latent-plus-unique components and exclude gllvmTMB's separate tiny Gaussian epsilon residual; a maximum covariance difference below `1e-4` is the declared numerical agreement tolerance.

## Frozen data decisions

```text
   dataset                   item value                            detail
 red_knots            source_rows   464                     knot_data.csv
 red_knots retained_complete_rows   387 mass, gizzard, BMR_W, exploration
 red_knots            individuals    58                               RNR
 red_knots              occasions   387                RNR:year:replicate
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
 Santi supplied extract; sha256=6990e9aa38751a0e19836bfdc3192579685de51d56fcda1dac3c2b8fe3fbecac; path=dogs.csv
                                                                                              four score traits
                                                                                                     subject_id
                                                                                       subject_id:year_in_study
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
