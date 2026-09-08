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
     charr  glmmTMB     TRUE              0                TRUE       TRUE
     charr gllvmTMB     TRUE             NA                TRUE       TRUE
 raw_max_gradient                 boundary_note            selected_attempt
     0.0029530364 near-zero covariance variance                  glmmTMB_ml
     0.0008221625                near_zero_sd_B                 gllvmTMB_ml
     0.0016045096                          none   glmmTMB_W_dispersion_BFGS
     0.0053994563                          none               gllvmTMB_BFGS
     0.0037096672                          none        glmmTMB_W_dispersion
     0.0037604098                          none gllvmTMB_nlminb_multistart3
                       run_id                          fit_md5
 20260906T200152.290915-94041 a8f112be0b57586f7b44d8de98ed12db
 20260906T200152.290915-94041 d4fb0713e141f2d5c265807cad731578
 20260906T200152.290915-94041 57085e081b830793f7bc34f7dee172cd
 20260906T200152.290915-94041 d675b807555df7a06e86dc805ca24d18
 20260906T200152.290915-94041 7e884db6d2f37caa9773da9bd3b4d115
 20260906T200152.290915-94041 eb610a59d1d862edc6ae08cf0eb05241
```

```text
   dataset           glmmTMB_attempt            gllvmTMB_attempt glmmTMB_logLik
 red_knots                glmmTMB_ml                 gllvmTMB_ml      -1803.354
      dogs glmmTMB_W_dispersion_BFGS               gllvmTMB_BFGS      -3919.809
     charr      glmmTMB_W_dispersion gllvmTMB_nlminb_multistart3      -7861.601
 gllvmTMB_logLik glmmTMB_objective gllvmTMB_objective
       -1803.354          1803.354           1803.354
       -3919.809          3919.809           3919.809
       -7861.601          7861.601           7861.601
 max_abs_covariance_difference_B max_abs_covariance_difference_W
                    3.570746e-06                    4.479115e-06
                    3.572817e-06                    1.555085e-06
                    3.763725e-06                    2.841540e-06
```

The main matched teaching examples are red knots and dogs. 
red_knots: objective difference 1.68e-07; maximum total-covariance differences B 3.57e-06 and W 4.48e-06.
 
dogs: objective difference 8.31e-08; maximum total-covariance differences B 3.57e-06 and W 1.56e-06.
 The dogs glmmTMB fit uses trait-specific Gaussian dispersion as the W diagonal and an `rr()` W component; this is the same marginal rank-one-plus-diagonal W covariance target as `unique = TRUE` in gllvmTMB, adopted after the observation-level diagonal representation produced a near-zero-noise numerical problem. Comparisons use B/W latent-plus-unique components and exclude gllvmTMB's separate tiny Gaussian epsilon residual; a maximum covariance difference below `1e-4` is the declared numerical agreement tolerance.

Charr is an additional accepted, matched tutorial example under the equivalent trait-specific W-dispersion parameterization. Its local composite identity is still pending source-owner confirmation before publication; the earlier failed, non-positive-Hessian, and bad-local-optimum candidates remain in the retained attempt files.
 
charr: objective difference 1.41e-07; maximum total-covariance differences B 3.76e-06 and W 2.84e-06.

## Frozen data decisions

```text
   dataset                        item       value
 red_knots                 source_rows  464.000000
 red_knots      retained_complete_rows  387.000000
 red_knots                 individuals   58.000000
 red_knots                   occasions  387.000000
     charr                 source_rows 2370.000000
     charr              composite_keys 1185.000000
     charr            keys_one_A_one_B 1185.000000
     charr      retained_complete_rows 2312.000000
     charr       temperature_transform    1.000000
     charr                 individuals 1184.000000
     charr                   occasions 2312.000000
     charr   Dtot_Velocity_correlation    0.962139
     charr  Center_duration_exact_zero  502.000000
     charr Shelter_duration_exact_1200   49.000000
                                               detail
                                        knot_data.csv
                    mass, gizzard, BMR_W, exploration
                                                  RNR
                                   RNR:year:replicate
                                            Data.xlsx
                           Indiv:Treatment:Morph:Tank
                                verified raw workbook
               log1p_Velocity, Exit.time, log_Ang.vel
 Tmean centered and scaled after complete-case filter
                 Indiv:Treatment:Morph:Tank composite
                              composite key:Replicate
                                            raw scale
                                    excluded response
                                    excluded response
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

Red knots use mass, gizzard mass, BMR, and exploration. The period key is `RNR:year:replicate`; BMR is measured separately from the exploration observation, so W is within-period covariance, not an assertion that all traits are simultaneous. Dogs use four supplied C-BARQ scores on all 900 repeated records (100 dogs by nine annual observations), with score-specific linear year trends. Charr uses the verified local composite `Indiv:Treatment:Morph:Tank` as the analysis identity because raw `Indiv` labels recur across composites. Its three responses are log1p velocity, raw exit time, and log angular velocity, with standardized temperature in the fixed design. The composite identity needs source-owner confirmation before publication.

## Outputs for the manuscript and tutorial

- covariance.csv: B/W total, shared, and unique covariance matrices.
- repeatability.csv: trait-level point repeatability.
- communalities.csv: shared variance divided by total variance at each tier.
- acceptance.csv: the numerical gate and selected-attempt provenance.
- engine_comparison.csv: likelihood/objective and B/W covariance agreement checks.
- *_correlation_matrix_B_upper_W_lower.png and *_repeatability.png: point-summary figures.
- fit_attempts.csv, charr_repair_attempts.csv, and dogs_*attempt*.csv: retained optimizer and warning history.

## House sparrow descriptive caution

No model was fitted to the house-sparrow workbook. The source is Kimball and Lattin (2023), *Behavioural Processes* 210:104913, DOI 10.1016/j.beproc.2023.104913. The audit makes the censoring/nonresponse issue concrete:

```text
 section                   measure value
  object                      rows   115
  object               individuals    23
  object trials_per_individual_min     5
  object trials_per_individual_max     5
  object  approach_time_exact_3600    25
  object      feed_time_exact_3600    33
  object               status_zero    33
 spatial                      rows    46
 spatial               individuals    23
 spatial trials_per_individual_min     2
 spatial trials_per_individual_max     2
                                             detail
                                   source worksheet
                                            HOSP_ID
                                   Object worksheet
                                   Object worksheet
 maximum observation window / nonresponse candidate
 maximum observation window / nonresponse candidate
          do not treat as ordinary continuous times
                                   source worksheet
                                            HOSP_ID
                                  Spatial worksheet
                                  Spatial worksheet
```

Approach and feeding times recorded at 3,600 seconds, and `Status = 0`, should not be silently treated as ordinary uncensored continuous response values.
