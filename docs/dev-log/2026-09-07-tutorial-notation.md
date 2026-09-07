# Tutorial notation and explanation revision

## 1. Scope
Clarify unique variance notation and make the opening explanations more accessible to biologists.

## 2. Outcome
Uppercase Psi denotes unique-variance matrices; lowercase psi denotes the unique variance fraction. A numerical example makes the difference explicit.

## 3. Changes
Revised the framework, dogs lesson and homepage. The homepage begins with concrete between- and within-bird questions and explains the Gaussian assumption in plain language.

## 4. Evidence
Checked source equations, figure-producing scripts and text from ten tutorial PDFs. No obsolete unique-matrix S notation was present in the public tutorial.

## 5. Verification
Quarto render passed. Site and privacy verifiers passed. Browser results are recorded in jae-completion/browser-audit.json.

## 6. Review
An independent editor checked the notation and biological explanations. Computational S variables denoting total covariance were retained.

## 7. Scientific limits
No fits were rerun or results changed. Agreement across implementations does not constitute independent biological evidence.

## 8. Consistency
The unique variance and its proportion are explicitly distinguished throughout the revised explanations.

## 9. Execution notes
Local Quarto rendering requires access to the host architecture check. Browser verification uses installed Chrome with the bundled Playwright runtime.

## 10. Remaining work
This is a focused explanation pass, not a new review of every analytical lesson or data provenance claim.

## 11. Learning
Define a quantity with its units and a numerical example before interpreting it biologically. Preserve the distinction between variance and proportion even when both are called uniqueness.
