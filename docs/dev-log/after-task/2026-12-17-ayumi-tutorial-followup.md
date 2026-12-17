# Ayumi’s tutorial review

## 1. Goal

Address the findings in issue 17 in a private candidate.

## 2. Implemented

Red knots now compares the intercept-only model with a diet-adjusted model on the same observations. Charr introduces the terms needed for the six-panel figure, and Dogs shows its formula next to the fit command. Both lessons use a shared fit reader. The own-data lesson shows how to scale a predictor, check either package and retry a glmmTMB fit. The bundle includes three codebooks.

## 3a. Decisions and Rejected Alternatives

Keep the intercept-only Red knots fit as the teaching example with its existing intervals. Present the diet comparison as a sensitivity check about the mean model.

## 4. Files Touched

Tutorial lessons, navigation, data documentation, the shared fit reader, the Dogs and Charr fit scripts, the diet comparison script and the bundle builder.

## 5. Checks Run

Both Red knots models passed on 2,101 measured responses. The clean ZIP prepared all three datasets and recalculated 50 Charr and 175 Dogs intervals. The fresh Dogs mapped-start glmmTMB fit passed with a maximum absolute gradient of 0.00317. The independent start failed the gradient screen at 0.03728. The shared reader reproduced the archived energy repeatability within 0.000001. Chrome checked the revised routes at 390 and 1,440 pixels. A fresh ZIP redrew Figures 2–4. The colour check matched all 110 estimate and interval pairs. A separate geometry check found no leader crossings in the six Figure 4 projections. Site links and the public bundle policy passed. The private manuscript rebuilt to 33 pages. The three figure files matched the tutorial PDFs byte for byte, and the compiled figure pages 13, 17 and 19 were inspected.

## 6. Tests of the Tests

On a simulated own-data example, the first optimizer returned false convergence. The documented BFGS retry passed with a positive Hessian, a maximum absolute gradient of 0.00259 and the same 1,200 observations. Forcing a second nonzero convergence code also exercised the retry. Running the Dogs comparison before fitting stopped and gave the commands required to make a fresh receipt.

## 7a. Issue Ledger

| Finding | Revision |
|---|---|
| Charr correlation and trial length | The earlier five-trait revision covers both points. |
| Red knots diet | Define H and T and show the two within-bird correlations from both models. |
| Lesson order and navigation | Define terms on the route. Add rank and ordination links and show the Dogs formula. |
| Own-data checks | Use a common scale, co-locate the two package checks and show the numerical screen in the rank grid. |
| Data definitions | Give codes, units and an observation key for each example. |
| Figures | Explain sample sizes and visual keys. Match interval fills to their estimates in Figures 2 and 3. Reposition the Figure 4 labels. |

## 8. Consistency Audit

The Red knots diagram and intervals still refer to the intercept-only model. The revised captions identify the estimates and clarify what colours and asterisks encode.

## 9. What Did Not Go Smoothly

The own-data example triggered a false convergence warning in the first optimizer. It provided a direct test of the retry shown to readers.

## 10. Known Residuals

The diet comparison provides point estimates. The tutorial Figure 4 separates leaders in all six projections. After Shinichi approved the preview, the private manuscript adopted the same three figure PDFs. The captions explain the matched colours and label lines. The top menu still provides shortcuts.

## 11. Team Learning

A small reproduction check can reveal where a reader needs a retry and where they need to stop.

## 12. Cross-Product Coverage

This preview does NOT cover native Windows, spoken screen-reader output, repeated simulation of success rates or interval coverage for the diet-adjusted model.
