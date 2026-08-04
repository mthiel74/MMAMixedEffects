# MMAMixedEffects 1.2.1 release verification

Verified on 3 August 2026 with Wolfram Language 15.0.1 for macOS ARM.

## Release gates

- Native Wolfram tests: **275 passed, 0 failed**.
- Core live R/Python comparisons: **18 passed, 0 failed**.
- Generalized/residual-structure comparisons: **6 passed, 0 failed**.
- Satterthwaite/Kenward-Roger quantities: **8 passed, 0 failed**.
- Additional documentation-derived models: **18 passed, 0 failed**:
  six Gaussian, six generalized, and six nonlinear.
- Built-paclet smoke: version 1.2.1 loaded from `Release/PacletFinal`; Gaussian,
  generalized, and nonlinear fits returned fitted objects, predictions, and
  convergence reports.
- Documentation structure: all six symbol pages passed the official-style
  section/style audit and the guide was built into the paclet.
- Demo notebook: version 1.2.1, 15 feature examples, 42 validation examples,
  34 input cells, 29 stored output cells, and 81 stored graphics boxes.
- Community post audit: all 20 educational/story/visual checks passed; the
  evaluated notebook contains 61 graphics and 25 stored outputs.

## PDF and notebook inspection

Nine final PDFs were exported from the evaluated notebooks: the Community
post, demo, guide, and six symbol pages. All 48 pages were rasterized and
inspected. A second automated pass found no blank pages. Extracted PDF text was
scanned for `$Failed`, evaluation messages, missing-key failures, stale version
labels, encoding corruption, and literal Greek placeholders such as
`[CapitalLambda]`, `[Theta]`, `[Beta]`, and `[Epsilon]`; none were present.

The section 9 validation graphic is a labelled horizontal scorecard with five
release gates and exact passed/total counts. The numerical-architecture figure
uses a bounded native flow diagram with no clipped nodes or runaway edges.
Frame labels and tick labels were enlarged consistently in the Community post,
demo, and generated Documentation Center examples.

## External-reference interpretation

The Gaussian and generalized checks compare the same objective and parameter
convention wherever the external package exposes one. Incompatible additive
likelihood constants are excluded explicitly rather than presented as equal.

The six additional nonlinear examples are labelled `QUALIFIED_PASS`: R
`nlme` uses PNLS, whereas MMAMixedEffects uses a normalized marginal
first-order Laplace objective. Their convergence, fitted curves, residual
scale, likelihood, fixed effects, and covariance components meet the declared
estimator-aware gates. This is strong independent evidence, but it is not a
claim that two different estimators must reproduce every parameter bit for bit.

## Scope that remains explicit

- Zero-inflated and hurdle constructors currently accept a fixed structural
  probability. They do not fit a separate zero-part regression, so the release
  does not claim full `glmmTMB` zero-model parity.
- Dense residual covariance blocks remain appropriate for small and medium
  models; blocks above the documented threshold produce an explicit diagnostic.
- Adaptive Gauss-Hermite quadrature is subject to an explicit tensor-size
  budget. Higher-dimensional nonlinear integration normally uses Laplace.
- Progress reporting is notebook-native and may be disabled with
  `ProgressReporting -> False`; monitor hooks remain available independently.

R and Python are optional validation tools only. The paclet itself is native,
local, and requires no API, server, network connection, or external-language
runtime.

## Process hygiene

Final Wolfram notebook builds were serialized and limited to one processor.
After the release smoke test, the process audit showed no `wolframscript`, test
kernel, or Wolfram subkernel left running; only the user's pre-existing
interactive notebook kernel remained.
