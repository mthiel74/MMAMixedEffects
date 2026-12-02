# MMAMixedEffects 1.2.5

Released 2 December 2026.

The fitting engines are unchanged between 1.2.2 and 1.2.4, so comparisons below
apply to every earlier 1.2.x release. On a 16-model before/after suite the
estimates agree with 1.2.4 to within optimizer tolerance, with the two
exceptions listed under "Result changes" below. The 295 existing checks pass
(277 computed verification tests plus 18 status checks on the stored
reference-comparison table), as do 47 new tests in `Tests/HardeningTests.wlt`,
which compare each fast path with the reference path it replaces and pin the
bug fixes below. An independent adversarial
review compared the original and changed kernels on edge-case inputs; its
findings are addressed in this change set.

## Result changes relative to 1.2.4

- Grouping labels that are lists containing another label (for example the
  labels `{1, 2}` and `1` in the same factor) were assigned to the wrong
  residual blocks in 1.2.4 and earlier, giving a wrong likelihood. Blocks now partition the
  rows correctly, so fits with such labels change.
- `{"AR1", Automatic}`-style list specifications previously failed and now fit.
- `"SingularFit"` is now `True` when a diagonal element of the relative
  Cholesky factor of a random-effect covariance is at most 10^-4 (the tolerance
  of `lme4::isSingular`) instead of 10^-7. With the old value a fit whose
  estimated random-effect correlation was 1 - 2*10^-10 was reported as not
  singular. Estimates are unaffected; only the flag changes for boundary fits.
- An adaptive Gauss-Hermite fit whose grid exceeds `MaxQuadraturePoints`
  previously returned an unconverged model object holding the starting values,
  without a message. It now issues `::quadpts` and returns `$Failed`, as the
  option's documentation always said.

## Performance

- Independent residuals (`ResidualCorrelation -> None`, the default) no longer
  build, validate, and factor a dense residual block per group on every
  objective evaluation. The residual covariance is kept diagonal and whitening
  is an elementwise division, so fitting cost is linear in the number of
  observations instead of quadratic. A random-intercept fit with 2,000 rows and
  20 groups went from about 130 s to about 1 s; 100,000 rows fit in about 23 s.
- Array validation uses one packing attempt instead of an elementwise predicate
  in all engines; arrays that do not pack fall back to the original test.
- Generalized models evaluate the five core family log-likelihoods as whole
  vectors, with the elementwise definition as reference and fallback.
- Nonlinear models built only from listable numeric functions are evaluated for
  all observations in one pass; other models keep the per-observation path.
- Sparse whitening for correlated residual blocks assembles its result from
  sparse pieces instead of pattern-matched array rules.

## Bug fixes

- `NonlinearMixedEffectsModelFit` could terminate the Wolfram kernel. The
  engine multiplied a dense gradient vector into a sparse design matrix once
  per observation, about 600,000 times in a small fit. In Wolfram 15.0.1 the
  kernel routine behind `Dot[denseVector, sparseMatrix]` checks its result for
  overflow starting one element before the result buffer; when that buffer
  begins a memory page the read is invalid and the kernel exits ("The product
  exited for an unknown reason"). It reproduced as two adaptive-quadrature
  fits in one session. The exposure exists in every earlier release; whether
  it strikes depends on memory layout. The random-effect Jacobian is now one
  sparse-sparse product for all observations, and a test asserts that no
  engine performs a dense-vector times sparse-matrix product.
- The documented short forms `ResidualCorrelation -> {"AR1", Automatic}` and
  `VarianceFunction -> {"Power", Automatic}` failed with
  `MixedEffectsModelFit::opt`; they are now estimated like the Association
  forms. An AR(1) correlation of exactly zero no longer evaluates `0.^0`.
- A user abort during optimization is no longer absorbed and followed by the
  next optimization start; it stops the fit.
- Fits no longer leave `mixedParameter…` and `residualBlockFailure…` symbols in
  the caller's context, and loading the package no longer creates about 160
  helper symbols there (the inference engine lacked a private `Begin`).
- `SingularValueList::arh` no longer reaches the user for larger random-effect
  dimensions.
- `ExponentialFamily -> MixedEffectsFamily["Poisson"]` failed with `::family`,
  because the resolved family's link function was read as a link name. A
  resolved core-family Association is now accepted, as documented.
- Prediction options were rejected after positional values:
  `model[x1, x2, IncludeRandomEffects -> False]` and
  `model[x1, x2, NewGroupAction -> "Fail"]` gave `MixedEffectsModel::point`
  and only the list and Association forms worked. Both forms now work.
- `NonlinearMixedEffectsModelFit` with an `Automatic` residual-correlation or
  variance-function parameter failed with the generic `::opt` message. These
  parameters are not estimated in nonlinear fits; the new `::resauto` message
  says so. The reference page previously claimed they were estimated jointly.

## Input handling

- New messages: `::varval` when a model variable already has a value,
  `::vardup` for duplicate variables, `::args` when a call matches no
  definition, and `::wprec` when `WorkingPrecision` other than
  `MachinePrecision`, `$MachinePrecision` or `Automatic` is requested (the
  option is still not implemented).

## Reference pages

- The six reference pages are rebuilt so that every example is self-contained
  and genuinely evaluated. Previously most examples referred to data that the
  page never defined (`data`, `machines`, `oats`, ...), the Applications
  sections depended on external data sets that the paclet does not ship, the
  "outputs" were descriptive sentences or numbers typed into the build script,
  and the plots were drawn from hard-coded values.
- `Documentation/DocumentationExamples.wl` now holds the examples as held
  expressions. `Documentation/BuildDocumentation.wls` evaluates them in order
  with the paclet loaded from the source tree and stores each input with the
  output and messages it produced: 126 inputs on six pages. All data are
  generated deterministically by inputs shown on the page.
- The build fails if an example issues an unexpected message, returns a
  failure, or leaves a fit unconverged; if a documented option does not exist,
  has a different default, or an option is undocumented; or if a documented
  property is not available from a fit. These audits found and corrected:
  `MaxIterations` of `GeneralizedMixedEffectsModelFit` documented as 600
  (it is 500); `"ResidualParameterEstimates"` listed for generalized and
  nonlinear fits, where it does not exist; and the kernel defects listed above.
- `Documentation/CheckDocumentationExamples.wls` re-evaluates every Input cell
  of the built pages in a fresh kernel and compares with the stored outputs.

## Demonstration notebook

- `Demo/MMAMixedEffectsDemo.nb` is rebuilt so that it is self-contained and
  genuinely evaluated. Previously its Input cells referred to datasets that
  were defined only in the build script, so no fit could be re-evaluated; the
  nested and binomial "fits" were hand-written model objects with invented
  estimates; several plots were drawn from hard-coded numbers; and some Output
  cells did not belong to the Input cell above them.
- Every dataset is now defined in the notebook, every Output cell is the value
  its Input cell returned during the build, and the build fails if any cell
  emits a message. The two validation tables are labelled as copied from the
  comparison files and show every recorded row with its status.
- `Demo/CheckDemoNotebook.wls` re-evaluates all 66 Input cells in a fresh kernel
  and fails on any message, failure value, unevaluated or unconverged fit, or
  number that differs from the stored output.
- Twelve preview images of the old figures were removed.

## Known limitations carried forward

- Satterthwaite and Kenward-Roger inference still build dense n-by-n matrices.
- Fitted models still embed the data rows and stored `Function` objects.
- Response families beyond the five core families differentiate their log
  density numerically: a 48-row negative binomial or zero-inflated fit takes
  tens of seconds where a core-family fit takes about one.
- `GeneralizedMixedEffectsModelFit` with the Gaussian family and estimated
  dispersion can stop unconverged (reported as such, with a warning) when the
  response is far from zero; `MixedEffectsModelFit` is the reliable path.
- A binomial probit fit is roughly ten times slower than the logit fit.
- `MissingDataMethod -> "Fail"` reports incomplete rows with the general
  `::data` message.
# MMAMixedEffects 1.2.4

Released 7 August 2026.

## Adversarially reviewed treatment-by-time follow-up

- Corrected the separate Community follow-up so a fresh evaluation loads the
  checked-out source before the first fit and never installs an older online
  paclet.
- Expanded the live R/Python gate to check the data hash, software versions,
  all four fixed effects, the complete fixed-effect covariance matrix, both
  variance components, REML likelihood, interaction uncertainty, and every
  visit-specific contrast and standard error.
- Added direct Satterthwaite and Kenward-Roger validation against R
  `lmerTest`/`pbkrtest`, including degrees of freedom, intervals and p-values.
- Added 10 further native robustness tests, bringing the full gate to 295.
- Added a repeatable 96-test spot-check runner for the original public
  Gaussian, generalized, nonlinear, and inference interfaces.
- Replaced Section 5's unevaluated recommendations with converged categorical-
  visit and random-slope sensitivity fits, while distinguishing these LMMs
  from a residual-only regulatory MMRM.
- Removed redundant refits from contrast inference and removed unrelated
  `LinearModelFit` initialization from the headless validation path.

The original Community notebook remains unchanged. No fitting-engine code was
changed; 1.2.4 strengthens the example, validation, tests, reproducibility and
release evidence.

# MMAMixedEffects 1.2.3

Released 7 August 2026.

## Longitudinal treatment follow-up

- Added a separate evaluated Wolfram Community follow-up showing a
  treatment-by-time interaction, seeded IID Gaussian observation errors, and
  patient-level random-intercept dependence. The original Community notebook
  is unchanged.
- Added visit-specific treatment contrasts with covariance-propagated standard
  errors and a direct comparison with a row-independent calculation. The
  example distinguishes the interaction, the time-zero treatment coefficient,
  and the illustrative visit-5 estimand.
- Added live reference fits of the exact same CSV with R `lme4::lmer` and
  Python `statsmodels.MixedLM`. Both comparisons pass fixed-effect, variance,
  REML likelihood, contrast, and contrast-standard-error tolerances.
- Added 10 native Wolfram regression tests for this example and expanded the
  release gate to 285 tests.
- Updated the official-style `MixedEffectsModelFit` page with the interaction
  model, IID data generation, fitted trajectories, and the visit-5 comparison.

No fitting engine was changed in 1.2.3. The version is released only after the
existing implementation reproduced both independent reference fits and the
complete native suite passed.

# MMAMixedEffects 1.2.2

Released 5 August 2026.

## Upgrade note for existing installers

- If you installed 1.2.1 from the Wolfram Paclet Repository, run
  `PacletUninstall["MarcoThiel/MMAMixedEffects"]` and then
  `PacletInstall["MarcoThiel/MMAMixedEffects"]` to install the published 1.2.2 update —
  the PacletManager does not replace a locally installed broken version
  automatically when `Needs` is evaluated.

## Bug fixes

- Fixed `Needs` failing to load the paclet installed from the Wolfram Paclet
  Repository (`Needs::nocont` after `Get::noopen`).  The repository rewrites
  the kernel context to the publisher-prefixed
  `` MarcoThiel`MMAMixedEffects` ``, so the legacy `Kernel/init.m` fallback
  (which only applies when the context equals the paclet name) stopped
  working and no context-mapped file existed.  The paclet now ships
  `Kernel/MMAMixedEffects.wl` as the context-mapped entry point, and the
  release smoke test asserts its presence.
- Fixed every resource-page example being inert: `PopulateResourceDefinition.wls`
  emitted example Input cells wrapped in `HoldForm` boxes, so evaluating them
  returned the input unchanged.  The generator now emits plain code boxes and
  aborts if any populated Input cell still contains a `HoldForm` `TagBox`.
- Made all resource-page examples self-contained and verified: the nested,
  crossed, generalized, and nonlinear examples previously referenced undefined
  variables and failed with `::data` errors; each now generates its own data
  and carries an output cell matching the actual evaluated result.  Added the
  Satterthwaite small-sample inference example promised by the example plan.
- Removed dead documentation cross-links on all six reference pages (a
  "Mixed-Effects Model Theory" tutorial that was never authored, and a guide
  link whose URI contained a stray space).
- Fixed `Examples/QuickStart.wls` querying the nonexistent property
  `"RandomEffectCovariance"` (correct name: `"RandomEffectCovariances"`).

# MMAMixedEffects 1.2.1

Released 3 August 2026.

## Presentation corrections

- Replaced literal `[Beta]`, `[Epsilon]`, `[CapitalLambda]`, `[Theta]`, and
  `[Tilde]` placeholders with genuine typeset Greek symbols and distribution
  notation in the evaluated Community and demo notebooks.
- Replaced the unlabelled vertical validation bars with a readable horizontal
  release-gate scorecard showing five validation layers and their passed/total
  counts.
- Increased axis labels, frame labels, tick labels, and dark-theme figure text
  throughout the Community post, demonstration, and Documentation Center
  examples.
- Re-exported and visually rechecked all notebook PDFs after these changes.

## Highlights

- Genuine Documentation Center pages generated with Wolfram's installed
  `FunctionPageStylesExt` authoring template and `PacletDocumentationBuild`.
- Six symbol pages and one guide with usage forms, details, options, properties,
  evaluated examples, plots, cross-links, history, and searchable metadata.
- A fully evaluated demo notebook covering more than 15 capabilities, 23 core
  model configurations, and 18 additional documentation-derived reference
  fits; plus a case-led educational Wolfram Community post with native
  Wolfram graphics.
- Notebook-native progress reporting plus `EvaluationMonitor` and
  `StepMonitor` hooks for long fits.
- Automatic quasi-Newton optimization with deterministic Nelder-Mead fallback
  for Gaussian and generalized models. Generalized live cases improved by
  approximately 20-40%; the difficult Wafer nested Gaussian reference reached
  the strict gradient gate and improved from about 722 to 417 seconds.

## Validation

- 275 of 275 native Wolfram verification tests passed.
- 18 of 18 Gaussian and nonlinear external comparisons passed.
- 6 of 6 generalized and residual-structure comparisons passed.
- 8 of 8 Satterthwaite and Kenward-Roger comparison quantities passed.
- 18 of 18 additional documentation-derived models passed their declared
  gates: six Gaussian, six generalized, and six nonlinear. The nonlinear rows
  are explicitly labelled qualified estimator agreement because `nlme` PNLS
  and normalized marginal Laplace are not identical estimators.

R and Python are optional validation dependencies only. Fitting, prediction,
documentation, and progress reporting do not require a server, web API, API
key, R installation, Python installation, or network connection.
