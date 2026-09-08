# Approved JAE completion plan

Deadline 2026-09-06 20:30 MDT; implementation began 18:09. Final checks start 19:45.

> **Historical scope record.** This approved snapshot specified nine tutorial
> chapters. Later user steering added the dog lesson and a clearly labelled,
> single-realisation random-slope teaching lesson; the implemented site
> therefore has eleven lessons. See `COMPLETION.md` and `tutorial/index.qmd`
> for the current scope. The original plan remains below unchanged.
>
> **Later methods-disclosure decision (2026-09-08).** The manuscript now names
> `glmmTMB` and its `rr()` covariance parameterisation once in the Worked
> Examples orientation, with citations, and points readers to a matched
> `gllvmTMB` implementation in the companion. Code, API instruction and
> package comparison remain in the tutorial.

Complete existing LaTeX paper in Shinichi voice: numbered summary, ecological rationale, prerequisites, Figure 1 from Desktop, theory, two empirical instructional examples (red knots/dogs), pitfalls and future simulation evaluation. No software teaching in manuscript. All manuscript sources/outputs/private reports stay ignored MS/.

Build nine chapter Quarto local tutorial: start; theory; preparation; red knots paired glmmTMB/gllvmTMB; charr paired; house sparrow censoring/suitability lesson; model complexity; diagnostics/interpretation; reproducibility/reporting. Shared explanations with package tabs, actual retained outputs, accessible plots. No package development. No simulation campaign.

Data: source-read red knots; charr key Indiv+Treatment+Morph+Tank with exact A/B verification. Freeze preparation and model specification, explicit matched ranks/ML-REML/rows/fixed designs/residual conventions, check censored and redundant traits, retain failed fits. Descriptive claims only without justified interval evidence.

Ownership: analysis specialist owns analysis/; editor owns MS/revision/ except parent may create initial supplied files; tutorial engineer owns tutorial/. Root owns checks and coordination. All working in this checkout, no reverting another agent changes. No push, deploy, Overleaf changes, or submission.

Phases: data/spec/time first fits; parallel paper/site; results integration; independent review/render/privacy checks; report. No new material after19:45. Finished claims require actual passed gates.

## User steering during implementation

The user reiterated that the manuscript must preserve its existing structure and most coauthor-reviewed prose. Keep its two simple worked examples; extended random-slope theory belongs in supporting information. Compile the LaTeX to PDF. Record the measured journal-length issue rather than forcing a broad rewrite.

The paper pair is now red knots and dogs, following the user's subsequent suggestion. The dog extract was located in Santi's `GLLVM_overview` repository: 100 dogs with nine annual records. Charr remains an additional companion lesson. Freeze a four-score dog specification before fitting and preserve repeated records.

Tutorials require full copyable code from data to figures, visually informative results and explanations, not chapter outlines or scripts alone. The user additionally authorized a clearly labelled simulated random-slope lesson in the companion. It is a single deterministic teaching illustration, not a recovery exercise, and cannot establish universal sample-size recommendations.
